using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using System.Text.RegularExpressions;

/// <summary>
/// Removes what Oracle handles before the PL/SQL compiler sees the text:
/// SQL*Plus commands (SET, PROMPT, SPOOL, EXEC, &amp;name, ...) and conditional
/// compilation ($IF, $ERROR). PlSqlLexerBase runs it before the first token.
///
/// The removed text becomes spaces and line breaks stay, so positions do not
/// change. Of "exec p.x" the call stays, "&amp;name" becomes the name "xname". A
/// condition is evaluated like in Oracle: a flag without a value is NULL,
/// DBMS_DB_VERSION is the latest version unless it is set.
///
/// The same class exists for every target. Keep them alike.
/// </summary>
public class PlSqlPreprocessor
{
    /// <summary>An error that the parser cannot see.</summary>
    public class Problem
    {
        public readonly int Line;
        public readonly int Column;
        public readonly string Message;

        internal Problem(int line, int column, string message)
        {
            Line = line;
            Column = column;
            Message = message;
        }
    }

    /// <summary>'|' stands after the shortest abbreviation. Editing commands and one-letter ones are left out: too close to PL/SQL.</summary>
    private static readonly HashSet<string> COMMANDS = WithAbbreviations(
            "acc|ept archive attribute bre|ak bti|tle cl|ear col|umn comp|ute conn|ect copy def|ine desc|ribe disc|onnect exit get help"
            + " ho|st list passw|ord pau|se pri|nt pro|mpt quit recover rem|ark repf|ooter reph|eader run sav|e set sho|w shutdown spo|ol"
            + " sta|rt startup store timi|ng tti|tle undef|ine var|iable whenever xquery");
    private const string COMMAND_SIGNS = "@!?";
    private static readonly HashSet<string> EXECUTE = new HashSet<string> {"exec", "execute"};
    private static readonly HashSet<string> COMMAND_LIKE_STATEMENTS =
            new HashSet<string> {"exit when", "set transaction", "set constraint", "set constraints", "execute immediate"};
    private static readonly HashSet<string> NOT_CALLS = new HashSet<string> {"if", "while", "case", "null"};
    private static readonly Regex CALL = new Regex(@"^[^\s(;:='/-]+\s*(-\s*)?([(;]|--|/\*|$)");

    private static readonly HashSet<string> CREATE_OPTIONS =
            new HashSet<string> {"create", "or", "replace", "editionable", "noneditionable"};
    private static readonly HashSet<string> STORED_UNITS =
            new HashSet<string> {"function", "procedure", "package", "trigger", "type", "library"};
    private static readonly HashSet<string> BLOCK_STARTS = new HashSet<string> {"declare", "begin"};
    private static readonly HashSet<string> STATEMENT_STARTS =
            new HashSet<string> {"select", "insert", "update", "delete", "merge", "create", "alter", "drop", "declare", "begin"};
    private const string UNIT_END = "end";
    private const string TERMINATORS = "/."; // of a unit, alone on a line
    private const string WITH = "with";
    private static readonly HashSet<string> CODE_AFTER_WITH = new HashSet<string> {"function", "procedure"};
    private const string AS = "as";

    private const string IF = "$if";
    private const string THEN = "$then";
    private const string ELSIF = "$elsif";
    private const string ELSE = "$else";
    private const string END = "$end";
    private const string ERROR = "$error";
    private static readonly HashSet<string> DIRECTIVES = new HashSet<string> {IF, THEN, ELSIF, ELSE, END, ERROR};
    private static readonly HashSet<string> BRANCH_ENDS = new HashSet<string> {ELSIF, ELSE, END};

    private static readonly HashSet<string> QUOTE_OPERATORS = new HashSet<string> {"q", "nq"}; // q'[it's]'
    private const string OPENING_BRACKETS = "[({<";
    private const string CLOSING_BRACKETS = "])}>";

    private static readonly Regex WHITE_SPACE = new Regex(@"\s+");
    private const int NONE = -1;

    private readonly Dictionary<string, object> flags = new Dictionary<string, object>();
    private readonly List<Problem> problems = new List<Problem>();
    private string text;
    private char[] output;

    /// <summary>The start of an EXECUTE line whose call has no ';' yet.</summary>
    private int openCall;

    /// <summary>Values for conditions in the format of PLSQL_CCFLAGS, package constants too: "debug:true, level:2, dbms_db_version.version:19".</summary>
    public void SetCcflags(string ccflags)
    {
        flags.Clear();
        foreach (string flag in WHITE_SPACE.Replace(ccflags.ToLowerInvariant(), "").Split(','))
        {
            string[] nameAndValue = flag.Split(':', 2);
            if (nameAndValue.Length == 2)
            {
                flags[nameAndValue[0]] = Condition.Literal(nameAndValue[1]);
            }
        }
    }

    public IList<Problem> GetProblems()
    {
        return problems;
    }

    public string Process(string input)
    {
        problems.Clear();
        openCall = NONE;
        text = input;
        output = input.ToCharArray();
        RemoveCommands();
        if (input.IndexOf('$') >= 0)
        {
            text = new string(output);
            RemoveDirectives();
        }
        return new string(output);
    }

    // --- SQL*Plus ---

    private static HashSet<string> WithAbbreviations(string commands)
    {
        var spellings = new HashSet<string>();
        foreach (string command in commands.Split(' '))
        {
            string name = command.Replace("|", "");
            int shortest = command.Contains("|") ? command.IndexOf('|') : name.Length;
            for (int length = shortest; length <= name.Length; length++)
            {
                spellings.Add(name.Substring(0, length));
            }
        }
        return spellings;
    }

    private void RemoveCommands()
    {
        int end = 0;
        for (int start = SkipTrivia(0); start < text.Length; start = SkipTrivia(end))
        {
            bool isFirst = StartsLine(start, end);
            if (isFirst && IsCommand(start, end))
            {
                end = JoinLines(start);
                RemovePart(start, end);
            }
            else if (isFirst && IsCommandWord(EXECUTE, start))
            {
                end = JoinLines(start);
                RemoveExecute(start, end);
            }
            else
            {
                DropOpenCall(end);
                end = CodeEnd(start, end);
                AdaptCode(start, end);
            }
        }
    }

    private bool IsCommand(int pos, int previousEnd)
    {
        return IsSign(COMMAND_SIGNS, pos) || StartsWith("$ ", pos)
                || IsTerminator(pos, previousEnd) // it ends nothing here, so it means "run it again"
                || IsCommandWord(COMMANDS, pos);
    }

    /// <summary>Not in EXIT WHEN, run := 1, save(1), list.x and get%type: they begin like a command but are code.</summary>
    private bool IsCommandWord(HashSet<string> words, int pos)
    {
        int end = WordEnd(pos);
        return IsOneOf(words, pos) && !COMMAND_LIKE_STATEMENTS.Contains(WordAt(pos) + " " + WordAt(Next(pos)))
                && !StartsWith(":=", SkipTrivia(end)) && !IsSign("(.%", end);
    }

    /// <summary>Removes the hyphens that join the lines of a command and returns its end.</summary>
    private int JoinLines(int start)
    {
        if (IsSign(TERMINATORS, start))
        {
            return start + 1;
        }
        int end = NextLine(start);
        for (int pos = start; pos < end; pos++)
        {
            if (IsContinuation(pos))
            {
                output[pos] = ' ';
                end = NextLine(end);
            }
        }
        return end;
    }

    /// <summary>'-' at the end of a line joins the next line to a command. So does a row of dashes, but nobody means it.</summary>
    private bool IsContinuation(int pos)
    {
        return text[pos] == '-' && IsLastOnLine(pos) && (pos == 0 || text[pos - 1] != '-');
    }

    /// <summary>The parser wants a ';' after a call. The next removed part has a place for it.</summary>
    private void RemovePart(int start, int end)
    {
        Blank(start, end);
        if (openCall != NONE)
        {
            output[start] = ';';
            openCall = NONE;
        }
    }

    /// <summary>Code follows at once: no place for the ';'. The call goes, or the parser would not understand the code.</summary>
    private void DropOpenCall(int end)
    {
        if (openCall != NONE)
        {
            Blank(openCall + 1, end); // the first character may be the ';' of the call before it
            openCall = NONE;
        }
    }

    /// <summary>A block or a call stays without its EXECUTE. The parser knows no other statements outside of a unit.</summary>
    private void RemoveExecute(int start, int end)
    {
        int call = SkipBlanks(WordEnd(start));
        bool isCall = !IsOneOf(NOT_CALLS, call) && CALL.IsMatch(text.Substring(call, end - call));
        bool stays = isCall || IsOneOf(BLOCK_STARTS, call);
        RemovePart(start, stays ? call : end);
        if (stays && AdaptCode(call, end) != ';')
        {
            openCall = start;
        }
    }

    /// <summary>The end of a statement or a unit. Strings, quoted names and comments hide the terminators. Reports a misplaced '/'.</summary>
    private int CodeEnd(int start, int previousEnd)
    {
        bool isInUnit = IsUnit(start);
        bool endsAtSemicolon = !isInUnit;
        int beforeLast = start;
        int last = start;
        int end = previousEnd;
        for (int pos = start; pos < text.Length; pos = SkipTrivia(end))
        {
            char sign = text[pos];
            if (IsTerminator(pos, end))
            {
                if (isInUnit && (IsWord(UNIT_END, last) || IsWord(UNIT_END, beforeLast) && IsName(last)))
                {
                    Report(pos, "missing ';' at '" + sign + "'");
                }
                return sign == '/' ? pos + 1 : end; // '.' is a command of its own
            }
            if (sign == ';' && endsAtSemicolon)
            {
                return pos + 1;
            }
            if (sign == '/' && IsMisplaced(pos, end))
            {
                Report(pos, "'/' is not alone on its line");
            }
            if (IsWord(WITH, pos) && IsOneOf(CODE_AFTER_WITH, Next(pos)) && !IsWord(AS, Next(Next(pos))))
            {
                endsAtSemicolon = false;
            }
            beforeLast = last;
            last = pos;
            end = TokenEnd(pos);
        }
        return text.Length;
    }

    /// <summary>A unit holds semicolons and ends at '/'. The text of ALL_SOURCE starts without CREATE.</summary>
    private bool IsUnit(int start)
    {
        int kind = start;
        while (IsOneOf(CREATE_OPTIONS, kind))
        {
            kind = Next(kind);
        }
        return IsOneOf(STORED_UNITS, kind) || IsOneOf(BLOCK_STARTS, start) || StartsWith("<<", start);
    }

    /// <summary>'/' or '.' without other code on its line.</summary>
    private bool IsTerminator(int pos, int previousEnd)
    {
        return IsSign(TERMINATORS, pos) && EndsLine(pos) && StartsLine(pos, previousEnd);
    }

    /// <summary>A '/' that divides nothing: it follows a ';', or a statement follows on its line.</summary>
    private bool IsMisplaced(int slash, int previousEnd)
    {
        if (EndsLine(slash))
        {
            return text[previousEnd - 1] == ';';
        }
        return StartsLine(slash, previousEnd) && IsOneOf(STATEMENT_STARTS, SkipBlanks(slash + 1));
    }

    /// <summary>Replaces substitution variables, removes hyphens that join lines. Returns the first character of the last token.</summary>
    private char AdaptCode(int start, int end)
    {
        char last = ' ';
        for (int pos = SkipTrivia(start); pos < end; pos = SkipTrivia(TokenEnd(pos)))
        {
            last = text[pos];
            if (last == '&')
            {
                ReplaceVariable(pos);
            }
            else if (IsContinuation(pos) && IsSign(",);", SkipTrivia(pos + 1)))
            {
                output[pos] = ' '; // no minus can stand here, so it joins two lines
            }
        }
        return last;
    }

    /// <summary>&amp;name, &amp;&amp;name. and &amp;1 become names of the same length.</summary>
    private void ReplaceVariable(int pos)
    {
        int name = pos + 1;
        if (SkipTrivia(name) > name)
        {
            return;
        }
        output[pos] = 'x';
        int dot = WordEnd(name);
        if (dot > name && StartsWith(".", dot)) // it ends the name: &schema..table, &prefix._log
        {
            output[dot] = IsName(dot + 1) ? '_' : ' ';
        }
    }

    // --- conditional compilation ---

    private void RemoveDirectives()
    {
        int pos = ProcessBranch(0, true);
        while (pos < text.Length)
        {
            pos = ProcessBranch(RemoveUnexpected(pos), true);
        }
    }

    /// <summary>Removes the directives inside a branch. Returns the position of the directive that ends it.</summary>
    private int ProcessBranch(int start, bool isActive)
    {
        int pos = SkipTrivia(start);
        while (pos < text.Length && !IsOneOf(BRANCH_ENDS, pos))
        {
            pos = SkipTrivia(RemoveDirective(pos, isActive));
        }
        return pos;
    }

    /// <summary>Returns the end of the directive, or of the token if it is none.</summary>
    private int RemoveDirective(int pos, bool isActive)
    {
        switch (WordAt(pos))
        {
            case IF:
                return RemoveSelection(pos, isActive);
            case ERROR:
                return RemoveError(pos, isActive);
            case THEN:
                return RemoveUnexpected(pos);
            default:
                return TokenEnd(pos);
        }
    }

    /// <summary>$IF ... $END: at most one branch stays.</summary>
    private int RemoveSelection(int start, bool isActive)
    {
        bool isSearching = isActive;
        int removed = start; // from here to the next kept branch everything goes
        int branch = start;
        int pos = start;
        while (pos < text.Length && !IsWord(END, pos))
        {
            bool isElse = IsWord(ELSE, pos);
            int headEnd = isElse ? pos : NextDirective(WordEnd(pos)); // the $ELSE itself or the $THEN
            bool isComplete = isElse || IsWord(THEN, headEnd);
            if (!isComplete)
            {
                ReportMissing(pos, THEN);
            }
            bool isTaken = isSearching && isComplete && (isElse || IsTrue(WordEnd(pos), headEnd));
            branch = isComplete ? WordEnd(headEnd) : headEnd;
            pos = ProcessBranch(branch, isTaken);
            if (isTaken)
            {
                Blank(removed, branch);
                removed = pos;
                isSearching = false;
            }
            if (isElse && pos < text.Length && !IsWord(END, pos))
            {
                ReportUnexpected(pos);
            }
        }
        if (pos == text.Length)
        {
            ReportMissing(start, END);
        }
        Blank(removed, IsWord(END, pos) ? WordEnd(pos) : branch); // without $END the last branch stays
        return WordEnd(pos);
    }

    /// <summary>Evaluates a condition. Reports a name with only one '$': it is no flag.</summary>
    private bool IsTrue(int start, int end)
    {
        for (int pos = SkipTrivia(start); pos < end; pos = SkipTrivia(TokenEnd(pos)))
        {
            if (IsSign("$", pos) && !StartsWith("$$", pos))
            {
                ReportUnexpected(pos);
            }
        }
        return new Condition(text.Substring(start, end - start), flags).IsTrue();
    }

    private int NextDirective(int start)
    {
        int pos = SkipTrivia(start);
        while (pos < text.Length && !IsOneOf(DIRECTIVES, pos))
        {
            pos = SkipTrivia(TokenEnd(pos));
        }
        return pos;
    }

    private int RemoveError(int start, bool isActive)
    {
        int messageEnd = NextDirective(WordEnd(start));
        if (!IsWord(END, messageEnd))
        {
            ReportMissing(start, END);
            return Blank(start, NextLine(start));
        }
        if (isActive)
        {
            Report(start, text.Substring(start, messageEnd - start).Trim());
        }
        return Blank(start, WordEnd(messageEnd));
    }

    private int RemoveUnexpected(int pos)
    {
        ReportUnexpected(pos);
        return Blank(pos, WordEnd(pos));
    }

    private void ReportUnexpected(int pos)
    {
        Report(pos, "unexpected '" + WordAt(pos) + "'");
    }

    private void ReportMissing(int pos, string partner)
    {
        Report(pos, "'" + WordAt(pos) + "' without '" + partner + "'");
    }

    // --- words, tokens and lines ---

    private bool IsWord(string word, int pos)
    {
        return WordAt(pos) == word;
    }

    private bool IsOneOf(HashSet<string> words, int pos)
    {
        return words.Contains(WordAt(pos));
    }

    /// <summary>In lower case; empty if there is no word.</summary>
    private string WordAt(int pos)
    {
        return text.Substring(pos, WordEnd(pos) - pos).ToLowerInvariant();
    }

    /// <summary>The position of the token after the word.</summary>
    private int Next(int pos)
    {
        return SkipTrivia(WordEnd(pos));
    }

    /// <summary>v$end is one word, 1$end are two.</summary>
    private int WordEnd(int start)
    {
        bool isNumber = start < text.Length && char.IsDigit(text[start]);
        string signs = isNumber ? "_#" : "_#$";
        int end = start;
        while (end < text.Length && (char.IsLetterOrDigit(text[end]) || signs.IndexOf(text[end]) >= 0))
        {
            end++;
        }
        return end;
    }

    private bool IsName(int pos)
    {
        return WordEnd(pos) > pos || StartsWith("\"", pos);
    }

    private bool IsSign(string signs, int pos)
    {
        return pos < text.Length && signs.IndexOf(text[pos]) >= 0;
    }

    private bool StartsWith(string prefix, int pos)
    {
        return pos <= text.Length - prefix.Length && string.CompareOrdinal(text, pos, prefix, 0, prefix.Length) == 0;
    }

    /// <summary>The end of a word, of a string, of a quoted name or of a single other character.</summary>
    private int TokenEnd(int start)
    {
        if (IsSign("'\"", start))
        {
            return QuotedEnd(start);
        }
        int end = WordEnd(start);
        if (IsOneOf(QUOTE_OPERATORS, start) && StartsWith("'", end) && end + 2 < text.Length)
        {
            char opening = text[end + 1];
            int bracket = OPENING_BRACKETS.IndexOf(opening);
            char closing = bracket < 0 ? opening : CLOSING_BRACKETS[bracket];
            int found = text.IndexOf(closing + "'", end + 2, StringComparison.Ordinal);
            return found < 0 ? end : found + 2;
        }
        return Math.Max(end, start + 1);
    }

    /// <summary>it''s are two strings side by side. A quote without a partner is a single character, a name does not leave its line.</summary>
    private int QuotedEnd(int start)
    {
        char quote = text[start];
        int close = text.IndexOf(quote, start + 1);
        bool isClosed = close >= 0 && (quote == '\'' || !HasLineBreak(start, close));
        return isClosed ? close + 1 : start + 1;
    }

    /// <summary>Skips blanks, line breaks and comments.</summary>
    private int SkipTrivia(int start)
    {
        int pos = start;
        while (pos < text.Length)
        {
            if (IsBlank(text[pos]))
            {
                pos++;
            }
            else if (StartsWith("--", pos))
            {
                pos = NextLine(pos);
            }
            else if (StartsWith("/*", pos))
            {
                int close = text.IndexOf("*/", pos + 2, StringComparison.Ordinal);
                pos = close < 0 ? text.Length : close + 2;
            }
            else
            {
                break;
            }
        }
        return pos;
    }

    /// <summary>Skips blanks up to the end of the line.</summary>
    private int SkipBlanks(int start)
    {
        int pos = start;
        while (pos < text.Length && text[pos] != '\n' && IsBlank(text[pos]))
        {
            pos++;
        }
        return pos;
    }

    /// <summary>The byte order mark is a blank too.</summary>
    private static bool IsBlank(char c)
    {
        return char.IsWhiteSpace(c) || c == '\uFEFF';
    }

    /// <summary>No code stands before the position on its line; previousEnd is the end of the code before it.</summary>
    private bool StartsLine(int pos, int previousEnd)
    {
        return previousEnd == 0 || HasLineBreak(previousEnd - 1, pos); // a removed command ends after its line break
    }

    /// <summary>No code stands after the character on its line.</summary>
    private bool EndsLine(int pos)
    {
        int following = SkipTrivia(pos + 1);
        return following == text.Length || HasLineBreak(pos, following);
    }

    /// <summary>Not even a comment stands after the character on its line.</summary>
    private bool IsLastOnLine(int pos)
    {
        int following = SkipBlanks(pos + 1);
        return following == text.Length || text[following] == '\n';
    }

    private bool HasLineBreak(int start, int end)
    {
        return text.IndexOf('\n', start, end - start) >= 0;
    }

    private int NextLine(int pos)
    {
        int end = text.IndexOf('\n', pos);
        return end < 0 ? text.Length : end + 1;
    }

    /// <summary>Returns the end.</summary>
    private int Blank(int start, int end)
    {
        for (int pos = start; pos < end; pos++)
        {
            if (output[pos] != '\n' && output[pos] != '\r')
            {
                output[pos] = ' ';
            }
        }
        return end;
    }

    private void Report(int pos, string message)
    {
        string[] lines = text.Substring(0, pos).Split('\n');
        string last = lines[lines.Length - 1];
        problems.Add(new Problem(lines.Length, last.Length - last.Count(char.IsLowSurrogate), message)); // ANTLR counts code points too
    }

    /// <summary>
    /// A condition of $IF. Every method reads one level of it, from OR down to a single value. A value is a bool, a long, or
    /// null for NULL and for everything that is not allowed in a condition.
    /// </summary>
    private class Condition
    {
        /// <summary>A comment, or in the group a word, a number or a sign.</summary>
        private static readonly Regex TOKEN = new Regex(@"--.*|/\*[\s\S]*?\*/|([\p{L}\p{Nd}_$#.]+|[<>!^~]=|<>|\S)");
        private static readonly Regex WORD = new Regex(@"^[\p{L}\p{Nd}_$#.]+$");
        private static readonly Regex NUMBER = new Regex(@"^-?[0-9]{1,10}$"); // PLS_INTEGER ends at 2147483647
        private const string END_OF_CONDITION = "";

        private const string OR = "or";
        private const string AND = "and";
        private const string NOT = "not";
        private const string IS = "is";
        private const string NULL = "null";
        private const string TRUE = "true";
        private const string FALSE = "false";

        /// <summary>What an operator says about the order of its operands.</summary>
        private static readonly Dictionary<string, Func<int, bool>> COMPARISONS = new Dictionary<string, Func<int, bool>>
        {
            {"=", order => order == 0},
            {"<>", order => order != 0},
            {"!=", order => order != 0},
            {"^=", order => order != 0},
            {"~=", order => order != 0},
            {"<", order => order < 0},
            {"<=", order => order <= 0},
            {">", order => order > 0},
            {">=", order => order >= 0}
        };

        private const string FLAG_PREFIX = "$$";
        private const string OWNER_PREFIX = "sys.";
        private const string VERSION = "dbms_db_version.version";
        private const string VERSION_LIMIT = "dbms_db_version.ver_le_";
        private const long LATEST_VERSION = 23L;

        private readonly Dictionary<string, object> flags;
        private readonly List<string> tokens = new List<string>();
        private int current;

        internal Condition(string text, Dictionary<string, object> flags)
        {
            this.flags = flags;
            foreach (Match match in TOKEN.Matches(text.ToLowerInvariant()))
            {
                if (match.Groups[1].Success)
                {
                    tokens.Add(match.Groups[1].Value);
                }
            }
            tokens.Add(END_OF_CONDITION);
        }

        internal bool IsTrue()
        {
            object value = Disjunction();
            return Accept(END_OF_CONDITION) && true.Equals(value);
        }

        private object Disjunction()
        {
            object value = Conjunction();
            while (Accept(OR))
            {
                value = Combine(value, Conjunction(), true);
            }
            return value;
        }

        private object Conjunction()
        {
            object value = Negation();
            while (Accept(AND))
            {
                value = Combine(value, Negation(), false);
            }
            return value;
        }

        /// <summary>One decisive value is enough, even if the other one is NULL: TRUE for OR, FALSE for AND.</summary>
        private static bool? Combine(object left, object right, bool decisive)
        {
            if (decisive.Equals(left) || decisive.Equals(right))
            {
                return decisive;
            }
            return left is bool && right is bool ? !decisive : (bool?)null;
        }

        private object Negation()
        {
            if (Accept(NOT))
            {
                object value = Negation();
                return value is bool ? !(bool)value : (bool?)null;
            }
            return Comparison();
        }

        private object Comparison()
        {
            object left = Operand();
            if (Accept(IS))
            {
                bool isNegated = Accept(NOT);
                return Accept(NULL) ? (left == null) != isNegated : (bool?)null;
            }
            string op = tokens[current];
            if (COMPARISONS.ContainsKey(op))
            {
                current++;
                return Compare(left, op, Operand());
            }
            return left;
        }

        private static bool? Compare(object left, string op, object right)
        {
            if (left is bool && right is bool)
            {
                return COMPARISONS[op](((bool)left).CompareTo((bool)right));
            }
            if (left is long && right is long)
            {
                return COMPARISONS[op](((long)left).CompareTo((long)right));
            }
            return null;
        }

        private object Operand()
        {
            if (Accept("("))
            {
                object value = Disjunction();
                return Accept(")") ? value : null;
            }
            string sign = Accept("-") ? "-" : "";
            string word = tokens[current];
            if (!WORD.IsMatch(word))
            {
                return null; // the token stays, so the condition is not true
            }
            current++;
            return ValueOf(sign + word);
        }

        /// <summary>The value of a flag, of a constant of a package or of a literal.</summary>
        private object ValueOf(string word)
        {
            string name = WithoutPrefix(WithoutPrefix(word, FLAG_PREFIX), OWNER_PREFIX);
            object version = flags.GetValueOrDefault(VERSION, LATEST_VERSION);
            if (name == VERSION)
            {
                return version;
            }
            if (name.StartsWith(VERSION_LIMIT, StringComparison.Ordinal)) // VER_LE_12_1 is true up to version 12
            {
                string limit = WithoutPrefix(name, VERSION_LIMIT).Split('_')[0];
                return Compare(version, "<=", Literal(limit));
            }
            return flags.GetValueOrDefault(name, Literal(name));
        }

        private static string WithoutPrefix(string word, string prefix)
        {
            return word.StartsWith(prefix, StringComparison.Ordinal) ? word.Substring(prefix.Length) : word;
        }

        internal static object Literal(string word)
        {
            if (word == TRUE || word == FALSE)
            {
                return bool.Parse(word);
            }
            return NUMBER.IsMatch(word) ? long.Parse(word, CultureInfo.InvariantCulture) : (object)null;
        }

        private bool Accept(string token)
        {
            if (tokens[current] != token)
            {
                return false;
            }
            current++;
            return true;
        }
    }
}
