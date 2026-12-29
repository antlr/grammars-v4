"""
Removes what Oracle handles before the PL/SQL compiler sees the text:
SQL*Plus commands (SET, PROMPT, SPOOL, EXEC, &name, ...) and conditional
compilation ($IF, $ERROR). PlSqlLexerBase runs it before the first token.

The removed text becomes spaces and line breaks stay, so positions do not
change. Of "exec p.x" the call stays, "&name" becomes the name "xname". A
condition is evaluated like in Oracle: a flag without a value is NULL,
DBMS_DB_VERSION is the latest version unless it is set.

The same class exists for every target. Keep them alike.
"""

import re
from operator import eq, ge, gt, le, lt, ne


class Problem:
    """An error that the parser cannot see."""

    def __init__(self, line, column, message):
        self.line = line
        self.column = column
        self.message = message


def withAbbreviations(commands):
    spellings = set()
    for command in commands.split(" "):
        name = command.replace("|", "")
        shortest = command.index("|") if "|" in command else len(name)
        for length in range(shortest, len(name) + 1):
            spellings.add(name[:length])
    return spellings


# '|' stands after the shortest abbreviation. Editing commands and one-letter ones are left out: too close to PL/SQL.
COMMANDS = withAbbreviations(
    "acc|ept archive attribute bre|ak bti|tle cl|ear col|umn comp|ute conn|ect copy def|ine desc|ribe disc|onnect exit get help"
    " ho|st list passw|ord pau|se pri|nt pro|mpt quit recover rem|ark repf|ooter reph|eader run sav|e set sho|w shutdown spo|ol"
    " sta|rt startup store timi|ng tti|tle undef|ine var|iable whenever xquery")
COMMAND_SIGNS = "@!?"
EXECUTE = {"exec", "execute"}
COMMAND_LIKE_STATEMENTS = {"exit when", "set transaction", "set constraint", "set constraints", "execute immediate"}
NOT_CALLS = {"if", "while", "case", "null"}
CALL = re.compile(r"[^\s(;:='/-]+\s*(-\s*)?([(;]|--|/\*|$)")

CREATE_OPTIONS = {"create", "or", "replace", "editionable", "noneditionable"}
STORED_UNITS = {"function", "procedure", "package", "trigger", "type", "library"}
BLOCK_STARTS = {"declare", "begin"}
STATEMENT_STARTS = {"select", "insert", "update", "delete", "merge", "create", "alter", "drop", "declare", "begin"}
UNIT_END = "end"
TERMINATORS = "/."  # of a unit, alone on a line
WITH = "with"
CODE_AFTER_WITH = {"function", "procedure"}
AS = "as"

IF = "$if"
THEN = "$then"
ELSIF = "$elsif"
ELSE = "$else"
END = "$end"
ERROR = "$error"
DIRECTIVES = {IF, THEN, ELSIF, ELSE, END, ERROR}
BRANCH_ENDS = {ELSIF, ELSE, END}

QUOTE_OPERATORS = {"q", "nq"}  # q'[it's]'
OPENING_BRACKETS = "[({<"
CLOSING_BRACKETS = "])}>"

WHITE_SPACE = re.compile(r"\s+")
NONE = -1

# the rest of a word; one that starts with a digit has no '$' in it
WORD = re.compile(r"[\w$#]*")
NUMBER_WORD = re.compile(r"[\w#]*")
# blanks up to the end of the line, the byte order mark is one too
BLANKS = re.compile(r"(?:[^\S\n]|\ufeff)*")
# blanks, line breaks and comments; a comment without '*/' goes to the end of the text
TRIVIA = re.compile(r"(?:[\s\ufeff]|--.*|/\*[\s\S]*?(?:\*/|\Z))*")


class PlSqlPreprocessor:

    def __init__(self):
        self.flags = {}
        self.problems = []
        self.text = ""
        self.output = []
        # The start of an EXECUTE line whose call has no ';' yet.
        self.openCall = NONE

    def setCcflags(self, ccflags):
        """Values for conditions in the format of PLSQL_CCFLAGS, package constants too: "debug:true, level:2, dbms_db_version.version:19"."""
        self.flags.clear()
        for flag in WHITE_SPACE.sub("", ccflags.lower()).split(","):
            nameAndValue = flag.split(":", 1)
            if len(nameAndValue) == 2:
                self.flags[nameAndValue[0]] = Condition.literal(nameAndValue[1])

    def getProblems(self):
        return self.problems

    def process(self, input):
        self.problems = []
        self.openCall = NONE
        self.text = input
        self.output = list(input)
        self.removeCommands()
        if "$" in input:
            self.text = "".join(self.output)
            self.removeDirectives()
        return "".join(self.output)

    # --- SQL*Plus ---

    def removeCommands(self):
        end = 0
        start = self.skipTrivia(0)
        while start < len(self.text):
            isFirst = self.startsLine(start, end)
            if isFirst and self.isCommand(start, end):
                end = self.joinLines(start)
                self.removePart(start, end)
            elif isFirst and self.isCommandWord(EXECUTE, start):
                end = self.joinLines(start)
                self.removeExecute(start, end)
            else:
                self.dropOpenCall(end)
                end = self.codeEnd(start, end)
                self.adaptCode(start, end)
            start = self.skipTrivia(end)

    def isCommand(self, pos, previousEnd):
        return (self.isSign(COMMAND_SIGNS, pos) or self.text.startswith("$ ", pos)
                or self.isTerminator(pos, previousEnd)  # it ends nothing here, so it means "run it again"
                or self.isCommandWord(COMMANDS, pos))

    def isCommandWord(self, words, pos):
        """Not in EXIT WHEN, run := 1, save(1), list.x and get%type: they begin like a command but are code."""
        end = self.wordEnd(pos)
        return (self.isOneOf(words, pos) and self.wordAt(pos) + " " + self.wordAt(self.next(pos)) not in COMMAND_LIKE_STATEMENTS
                and not self.text.startswith(":=", self.skipTrivia(end)) and not self.isSign("(.%", end))

    def joinLines(self, start):
        """Removes the hyphens that join the lines of a command and returns its end."""
        if self.isSign(TERMINATORS, start):
            return start + 1
        end = self.nextLine(start)
        pos = start
        while pos < end:
            if self.isContinuation(pos):
                self.output[pos] = " "
                end = self.nextLine(end)
            pos += 1
        return end

    def isContinuation(self, pos):
        """'-' at the end of a line joins the next line to a command. So does a row of dashes, but nobody means it."""
        return self.text[pos] == "-" and self.isLastOnLine(pos) and (pos == 0 or self.text[pos - 1] != "-")

    def removePart(self, start, end):
        """The parser wants a ';' after a call. The next removed part has a place for it."""
        self.blank(start, end)
        if self.openCall != NONE:
            self.output[start] = ";"
            self.openCall = NONE

    def dropOpenCall(self, end):
        """Code follows at once: no place for the ';'. The call goes, or the parser would not understand the code."""
        if self.openCall != NONE:
            self.blank(self.openCall + 1, end)  # the first character may be the ';' of the call before it
            self.openCall = NONE

    def removeExecute(self, start, end):
        """A block or a call stays without its EXECUTE. The parser knows no other statements outside of a unit."""
        call = self.skipBlanks(self.wordEnd(start))
        isCall = not self.isOneOf(NOT_CALLS, call) and CALL.match(self.text[call:end]) is not None
        stays = isCall or self.isOneOf(BLOCK_STARTS, call)
        self.removePart(start, call if stays else end)
        if stays and self.adaptCode(call, end) != ";":
            self.openCall = start

    def codeEnd(self, start, previousEnd):
        """The end of a statement or a unit. Strings, quoted names and comments hide the terminators. Reports a misplaced '/'."""
        isInUnit = self.isUnit(start)
        endsAtSemicolon = not isInUnit
        beforeLast = start
        last = start
        end = previousEnd
        pos = start
        while pos < len(self.text):
            sign = self.text[pos]
            if self.isTerminator(pos, end):
                if isInUnit and (self.isWord(UNIT_END, last) or self.isWord(UNIT_END, beforeLast) and self.isName(last)):
                    self.report(pos, "missing ';' at '" + sign + "'")
                return pos + 1 if sign == "/" else end  # '.' is a command of its own
            if sign == ";" and endsAtSemicolon:
                return pos + 1
            if sign == "/" and self.isMisplaced(pos, end):
                self.report(pos, "'/' is not alone on its line")
            if self.isWord(WITH, pos) and self.isOneOf(CODE_AFTER_WITH, self.next(pos)) and not self.isWord(AS, self.next(self.next(pos))):
                endsAtSemicolon = False
            beforeLast = last
            last = pos
            end = self.tokenEnd(pos)
            pos = self.skipTrivia(end)
        return len(self.text)

    def isUnit(self, start):
        """A unit holds semicolons and ends at '/'. The text of ALL_SOURCE starts without CREATE."""
        kind = start
        while self.isOneOf(CREATE_OPTIONS, kind):
            kind = self.next(kind)
        return self.isOneOf(STORED_UNITS, kind) or self.isOneOf(BLOCK_STARTS, start) or self.text.startswith("<<", start)

    def isTerminator(self, pos, previousEnd):
        """'/' or '.' without other code on its line."""
        return self.isSign(TERMINATORS, pos) and self.endsLine(pos) and self.startsLine(pos, previousEnd)

    def isMisplaced(self, slash, previousEnd):
        """A '/' that divides nothing: it follows a ';', or a statement follows on its line."""
        if self.endsLine(slash):
            return self.text[previousEnd - 1] == ";"
        return self.startsLine(slash, previousEnd) and self.isOneOf(STATEMENT_STARTS, self.skipBlanks(slash + 1))

    def adaptCode(self, start, end):
        """Replaces substitution variables, removes hyphens that join lines. Returns the first character of the last token."""
        last = " "
        pos = self.skipTrivia(start)
        while pos < end:
            last = self.text[pos]
            if last == "&":
                self.replaceVariable(pos)
            elif self.isContinuation(pos) and self.isSign(",);", self.skipTrivia(pos + 1)):
                self.output[pos] = " "  # no minus can stand here, so it joins two lines
            pos = self.skipTrivia(self.tokenEnd(pos))
        return last

    def replaceVariable(self, pos):
        """&name, &&name. and &1 become names of the same length."""
        name = pos + 1
        if self.skipTrivia(name) > name:
            return
        self.output[pos] = "x"
        dot = self.wordEnd(name)
        if dot > name and self.text.startswith(".", dot):  # it ends the name: &schema..table, &prefix._log
            self.output[dot] = "_" if self.isName(dot + 1) else " "

    # --- conditional compilation ---

    def removeDirectives(self):
        pos = self.processBranch(0, True)
        while pos < len(self.text):
            pos = self.processBranch(self.removeUnexpected(pos), True)

    def processBranch(self, start, isActive):
        """Removes the directives inside a branch. Returns the position of the directive that ends it."""
        pos = self.skipTrivia(start)
        while pos < len(self.text) and not self.isOneOf(BRANCH_ENDS, pos):
            pos = self.skipTrivia(self.removeDirective(pos, isActive))
        return pos

    def removeDirective(self, pos, isActive):
        """Returns the end of the directive, or of the token if it is none."""
        word = self.wordAt(pos)
        if word == IF:
            return self.removeSelection(pos, isActive)
        if word == ERROR:
            return self.removeError(pos, isActive)
        if word == THEN:
            return self.removeUnexpected(pos)
        return self.tokenEnd(pos)

    def removeSelection(self, start, isActive):
        """$IF ... $END: at most one branch stays."""
        isSearching = isActive
        removed = start  # from here to the next kept branch everything goes
        branch = start
        pos = start
        while pos < len(self.text) and not self.isWord(END, pos):
            isElse = self.isWord(ELSE, pos)
            headEnd = pos if isElse else self.nextDirective(self.wordEnd(pos))  # the $ELSE itself or the $THEN
            isComplete = isElse or self.isWord(THEN, headEnd)
            if not isComplete:
                self.reportMissing(pos, THEN)
            isTaken = isSearching and isComplete and (isElse or self.isTrue(self.wordEnd(pos), headEnd))
            branch = self.wordEnd(headEnd) if isComplete else headEnd
            pos = self.processBranch(branch, isTaken)
            if isTaken:
                self.blank(removed, branch)
                removed = pos
                isSearching = False
            if isElse and pos < len(self.text) and not self.isWord(END, pos):
                self.reportUnexpected(pos)
        if pos == len(self.text):
            self.reportMissing(start, END)
        self.blank(removed, self.wordEnd(pos) if self.isWord(END, pos) else branch)  # without $END the last branch stays
        return self.wordEnd(pos)

    def isTrue(self, start, end):
        """Evaluates a condition. Reports a name with only one '$': it is no flag."""
        pos = self.skipTrivia(start)
        while pos < end:
            if self.isSign("$", pos) and not self.text.startswith("$$", pos):
                self.reportUnexpected(pos)
            pos = self.skipTrivia(self.tokenEnd(pos))
        return Condition(self.text[start:end], self.flags).isTrue()

    def nextDirective(self, start):
        pos = self.skipTrivia(start)
        while pos < len(self.text) and not self.isOneOf(DIRECTIVES, pos):
            pos = self.skipTrivia(self.tokenEnd(pos))
        return pos

    def removeError(self, start, isActive):
        messageEnd = self.nextDirective(self.wordEnd(start))
        if not self.isWord(END, messageEnd):
            self.reportMissing(start, END)
            return self.blank(start, self.nextLine(start))
        if isActive:
            self.report(start, self.text[start:messageEnd].strip())
        return self.blank(start, self.wordEnd(messageEnd))

    def removeUnexpected(self, pos):
        self.reportUnexpected(pos)
        return self.blank(pos, self.wordEnd(pos))

    def reportUnexpected(self, pos):
        self.report(pos, "unexpected '" + self.wordAt(pos) + "'")

    def reportMissing(self, pos, partner):
        self.report(pos, "'" + self.wordAt(pos) + "' without '" + partner + "'")

    # --- words, tokens and lines ---

    def isWord(self, word, pos):
        return self.wordAt(pos) == word

    def isOneOf(self, words, pos):
        return self.wordAt(pos) in words

    def wordAt(self, pos):
        """In lower case; empty if there is no word."""
        return self.text[pos:self.wordEnd(pos)].lower()

    def next(self, pos):
        """The position of the token after the word."""
        return self.skipTrivia(self.wordEnd(pos))

    def wordEnd(self, start):
        """v$end is one word, 1$end are two."""
        isNumber = start < len(self.text) and self.text[start].isdecimal()
        return (NUMBER_WORD if isNumber else WORD).match(self.text, start).end()

    def isName(self, pos):
        return self.wordEnd(pos) > pos or self.text.startswith('"', pos)

    def isSign(self, signs, pos):
        return pos < len(self.text) and self.text[pos] in signs

    def tokenEnd(self, start):
        """The end of a word, of a string, of a quoted name or of a single other character."""
        if self.isSign("'\"", start):
            return self.quotedEnd(start)
        end = self.wordEnd(start)
        if self.text.startswith("'", end) and end + 2 < len(self.text) and self.isOneOf(QUOTE_OPERATORS, start):
            opening = self.text[end + 1]
            bracket = OPENING_BRACKETS.find(opening)
            closing = opening if bracket < 0 else CLOSING_BRACKETS[bracket]
            found = self.text.find(closing + "'", end + 2)
            return end if found < 0 else found + 2
        return max(end, start + 1)

    def quotedEnd(self, start):
        """it''s are two strings side by side. A quote without a partner is a single character, a name does not leave its line."""
        quote = self.text[start]
        close = self.text.find(quote, start + 1)
        isClosed = close >= 0 and (quote == "'" or not self.hasLineBreak(start, close))
        return close + 1 if isClosed else start + 1

    def skipTrivia(self, start):
        """Skips blanks, line breaks and comments."""
        return TRIVIA.match(self.text, start).end()

    def skipBlanks(self, start):
        """Skips blanks up to the end of the line."""
        return BLANKS.match(self.text, start).end()

    def startsLine(self, pos, previousEnd):
        """No code stands before the position on its line; previousEnd is the end of the code before it."""
        return previousEnd == 0 or self.hasLineBreak(previousEnd - 1, pos)  # a removed command ends after its line break

    def endsLine(self, pos):
        """No code stands after the character on its line."""
        following = self.skipTrivia(pos + 1)
        return following == len(self.text) or self.hasLineBreak(pos, following)

    def isLastOnLine(self, pos):
        """Not even a comment stands after the character on its line."""
        following = self.skipBlanks(pos + 1)
        return following == len(self.text) or self.text[following] == "\n"

    def hasLineBreak(self, start, end):
        return self.text.find("\n", start, end) >= 0

    def nextLine(self, pos):
        end = self.text.find("\n", pos)
        return len(self.text) if end < 0 else end + 1

    def blank(self, start, end):
        """Returns the end."""
        for pos in range(start, end):
            if self.output[pos] != "\n" and self.output[pos] != "\r":
                self.output[pos] = " "
        return end

    def report(self, pos, message):
        lines = self.text[:pos].split("\n")
        self.problems.append(Problem(len(lines), len(lines[-1]), message))  # ANTLR counts code points too


class Condition:
    """
    A condition of $IF. Every method reads one level of it, from OR down to a single value. A value is a bool, an int, or
    None for NULL and for everything that is not allowed in a condition.
    """

    # A comment, or in the group a word, a number or a sign.
    TOKEN = re.compile(r"--.*|/\*[\s\S]*?\*/|([\w$#.]+|[<>!^~]=|<>|\S)")
    WORD = re.compile(r"[\w$#.]+")
    NUMBER = re.compile(r"-?[0-9]{1,10}")  # PLS_INTEGER ends at 2147483647
    END_OF_CONDITION = ""

    OR = "or"
    AND = "and"
    NOT = "not"
    IS = "is"
    NULL = "null"
    TRUE = "true"
    FALSE = "false"

    # What an operator says about its two operands.
    COMPARISONS = {
        "=": eq,
        "<>": ne,
        "!=": ne,
        "^=": ne,
        "~=": ne,
        "<": lt,
        "<=": le,
        ">": gt,
        ">=": ge,
    }

    FLAG_PREFIX = "$$"
    OWNER_PREFIX = "sys."
    VERSION = "dbms_db_version.version"
    VERSION_LIMIT = "dbms_db_version.ver_le_"
    LATEST_VERSION = 23

    def __init__(self, text, flags):
        self.flags = flags
        self.tokens = []
        self.current = 0
        for match in self.TOKEN.finditer(text.lower()):
            if match.group(1) is not None:
                self.tokens.append(match.group(1))
        self.tokens.append(self.END_OF_CONDITION)

    def isTrue(self):
        value = self.disjunction()
        return self.accept(self.END_OF_CONDITION) and value is True

    def disjunction(self):
        value = self.conjunction()
        while self.accept(self.OR):
            value = self.combine(value, self.conjunction(), True)
        return value

    def conjunction(self):
        value = self.negation()
        while self.accept(self.AND):
            value = self.combine(value, self.negation(), False)
        return value

    @staticmethod
    def combine(left, right, decisive):
        """One decisive value is enough, even if the other one is NULL: TRUE for OR, FALSE for AND."""
        if left is decisive or right is decisive:
            return decisive
        return not decisive if isinstance(left, bool) and isinstance(right, bool) else None

    def negation(self):
        if self.accept(self.NOT):
            value = self.negation()
            return not value if isinstance(value, bool) else None
        return self.comparison()

    def comparison(self):
        left = self.operand()
        if self.accept(self.IS):
            isNegated = self.accept(self.NOT)
            return (left is None) != isNegated if self.accept(self.NULL) else None
        operator = self.tokens[self.current]
        if operator in self.COMPARISONS:
            self.current += 1
            return self.compare(left, operator, self.operand())
        return left

    @classmethod
    def compare(cls, left, operator, right):
        # a bool is an int in Python, so the types have to be the same
        if left is not None and type(left) is type(right):
            return cls.COMPARISONS[operator](left, right)
        return None

    def operand(self):
        if self.accept("("):
            value = self.disjunction()
            return value if self.accept(")") else None
        sign = "-" if self.accept("-") else ""
        word = self.tokens[self.current]
        if not self.WORD.fullmatch(word):
            return None  # the token stays, so the condition is not true
        self.current += 1
        return self.valueOf(sign + word)

    def valueOf(self, word):
        """The value of a flag, of a constant of a package or of a literal."""
        name = word.removeprefix(self.FLAG_PREFIX).removeprefix(self.OWNER_PREFIX)
        version = self.flags.get(self.VERSION, self.LATEST_VERSION)
        if name == self.VERSION:
            return version
        if name.startswith(self.VERSION_LIMIT):  # VER_LE_12_1 is true up to version 12
            limit = name.removeprefix(self.VERSION_LIMIT).split("_", 1)[0]
            return self.compare(version, "<=", self.literal(limit))
        return self.flags.get(name, self.literal(name))

    @classmethod
    def literal(cls, word):
        if word == cls.TRUE or word == cls.FALSE:
            return word == cls.TRUE
        return int(word) if cls.NUMBER.fullmatch(word) else None

    def accept(self, token):
        if self.tokens[self.current] != token:
            return False
        self.current += 1
        return True
