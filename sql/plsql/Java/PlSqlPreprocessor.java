///{packageLine}
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.function.IntPredicate;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Removes what Oracle handles before the PL/SQL compiler sees the text:
 * SQL*Plus commands (SET, PROMPT, SPOOL, EXEC, &name, ...) and conditional
 * compilation ($IF, $ERROR). PlSqlLexerBase runs it before the first token.
 *
 * The removed text becomes spaces and line breaks stay, so positions do not
 * change. Of "exec p.x" the call stays, "&name" becomes the name "xname". A
 * condition is evaluated like in Oracle: a flag without a value is NULL,
 * DBMS_DB_VERSION is the latest version unless it is set.
 *
 * The same class exists for every target. Keep them alike.
 */
public class PlSqlPreprocessor {

    /** An error that the parser cannot see. */
    public static class Problem {
        public final int line;
        public final int column;
        public final String message;

        Problem(int line, int column, String message) {
            this.line = line;
            this.column = column;
            this.message = message;
        }
    }

    /** '|' stands after the shortest abbreviation. Editing commands and one-letter ones are left out: too close to PL/SQL. */
    private static final Set<String> COMMANDS = withAbbreviations(
            "acc|ept archive attribute bre|ak bti|tle cl|ear col|umn comp|ute conn|ect copy def|ine desc|ribe disc|onnect exit get help"
            + " ho|st list passw|ord pau|se pri|nt pro|mpt quit recover rem|ark repf|ooter reph|eader run sav|e set sho|w shutdown spo|ol"
            + " sta|rt startup store timi|ng tti|tle undef|ine var|iable whenever xquery");
    private static final String COMMAND_SIGNS = "@!?";
    private static final Set<String> EXECUTE = Set.of("exec", "execute");
    private static final Set<String> COMMAND_LIKE_STATEMENTS =
            Set.of("exit when", "set transaction", "set constraint", "set constraints", "execute immediate");
    private static final Set<String> NOT_CALLS = Set.of("if", "while", "case", "null");
    private static final Pattern CALL = Pattern.compile("[^\\s(;:='/-]+\\s*(-\\s*)?([(;]|--|/\\*|$)");

    private static final Set<String> CREATE_OPTIONS = Set.of("create", "or", "replace", "editionable", "noneditionable");
    private static final Set<String> STORED_UNITS = Set.of("function", "procedure", "package", "trigger", "type", "library");
    private static final Set<String> BLOCK_STARTS = Set.of("declare", "begin");
    private static final Set<String> STATEMENT_STARTS =
            Set.of("select", "insert", "update", "delete", "merge", "create", "alter", "drop", "declare", "begin");
    private static final String UNIT_END = "end";
    private static final String TERMINATORS = "/."; // of a unit, alone on a line
    private static final String WITH = "with";
    private static final Set<String> CODE_AFTER_WITH = Set.of("function", "procedure");
    private static final String AS = "as";

    private static final String IF = "$if";
    private static final String THEN = "$then";
    private static final String ELSIF = "$elsif";
    private static final String ELSE = "$else";
    private static final String END = "$end";
    private static final String ERROR = "$error";
    private static final Set<String> DIRECTIVES = Set.of(IF, THEN, ELSIF, ELSE, END, ERROR);
    private static final Set<String> BRANCH_ENDS = Set.of(ELSIF, ELSE, END);

    private static final Set<String> QUOTE_OPERATORS = Set.of("q", "nq"); // q'[it's]'
    private static final String OPENING_BRACKETS = "[({<";
    private static final String CLOSING_BRACKETS = "])}>";

    private static final Pattern WHITE_SPACE = Pattern.compile("\\s+");
    private static final int NONE = -1;

    private final Map<String, Object> flags = new HashMap<>();
    private final List<Problem> problems = new ArrayList<>();
    private String text;
    private char[] output;

    /** The start of an EXECUTE line whose call has no ';' yet. */
    private int openCall;

    /** Values for conditions in the format of PLSQL_CCFLAGS, package constants too: "debug:true, level:2, dbms_db_version.version:19". */
    public void setCcflags(String ccflags) {
        flags.clear();
        for (String flag : WHITE_SPACE.matcher(ccflags.toLowerCase(Locale.ROOT)).replaceAll("").split(",")) {
            String[] nameAndValue = flag.split(":", 2);
            if (nameAndValue.length == 2) {
                flags.put(nameAndValue[0], Condition.literal(nameAndValue[1]));
            }
        }
    }

    public List<Problem> getProblems() {
        return problems;
    }

    public String process(String input) {
        problems.clear();
        openCall = NONE;
        text = input;
        output = input.toCharArray();
        removeCommands();
        if (input.indexOf('$') >= 0) {
            text = new String(output);
            removeDirectives();
        }
        return new String(output);
    }

    // --- SQL*Plus ---

    private static Set<String> withAbbreviations(String commands) {
        Set<String> spellings = new HashSet<>();
        for (String command : commands.split(" ")) {
            String name = command.replace("|", "");
            int shortest = command.contains("|") ? command.indexOf('|') : name.length();
            for (int length = shortest; length <= name.length(); length++) {
                spellings.add(name.substring(0, length));
            }
        }
        return spellings;
    }

    private void removeCommands() {
        int end = 0;
        for (int start = skipTrivia(0); start < text.length(); start = skipTrivia(end)) {
            boolean isFirst = startsLine(start, end);
            if (isFirst && isCommand(start, end)) {
                end = joinLines(start);
                removePart(start, end);
            } else if (isFirst && isCommandWord(EXECUTE, start)) {
                end = joinLines(start);
                removeExecute(start, end);
            } else {
                dropOpenCall(end);
                end = codeEnd(start, end);
                adaptCode(start, end);
            }
        }
    }

    private boolean isCommand(int pos, int previousEnd) {
        return isSign(COMMAND_SIGNS, pos) || text.startsWith("$ ", pos)
                || isTerminator(pos, previousEnd) // it ends nothing here, so it means "run it again"
                || isCommandWord(COMMANDS, pos);
    }

    /** Not in EXIT WHEN, run := 1, save(1), list.x and get%type: they begin like a command but are code. */
    private boolean isCommandWord(Set<String> words, int pos) {
        int end = wordEnd(pos);
        return isOneOf(words, pos) && !COMMAND_LIKE_STATEMENTS.contains(wordAt(pos) + " " + wordAt(next(pos)))
                && !text.startsWith(":=", skipTrivia(end)) && !isSign("(.%", end);
    }

    /** Removes the hyphens that join the lines of a command and returns its end. */
    private int joinLines(int start) {
        if (isSign(TERMINATORS, start)) {
            return start + 1;
        }
        int end = nextLine(start);
        for (int pos = start; pos < end; pos++) {
            if (isContinuation(pos)) {
                output[pos] = ' ';
                end = nextLine(end);
            }
        }
        return end;
    }

    /** '-' at the end of a line joins the next line to a command. So does a row of dashes, but nobody means it. */
    private boolean isContinuation(int pos) {
        return text.charAt(pos) == '-' && isLastOnLine(pos) && (pos == 0 || text.charAt(pos - 1) != '-');
    }

    /** The parser wants a ';' after a call. The next removed part has a place for it. */
    private void removePart(int start, int end) {
        blank(start, end);
        if (openCall != NONE) {
            output[start] = ';';
            openCall = NONE;
        }
    }

    /** Code follows at once: no place for the ';'. The call goes, or the parser would not understand the code. */
    private void dropOpenCall(int end) {
        if (openCall != NONE) {
            blank(openCall + 1, end); // the first character may be the ';' of the call before it
            openCall = NONE;
        }
    }

    /** A block or a call stays without its EXECUTE. The parser knows no other statements outside of a unit. */
    private void removeExecute(int start, int end) {
        int call = skipBlanks(wordEnd(start));
        boolean isCall = !isOneOf(NOT_CALLS, call) && CALL.matcher(text.substring(call, end)).lookingAt();
        boolean stays = isCall || isOneOf(BLOCK_STARTS, call);
        removePart(start, stays ? call : end);
        if (stays && adaptCode(call, end) != ';') {
            openCall = start;
        }
    }

    /** The end of a statement or a unit. Strings, quoted names and comments hide the terminators. Reports a misplaced '/'. */
    private int codeEnd(int start, int previousEnd) {
        boolean isInUnit = isUnit(start);
        boolean endsAtSemicolon = !isInUnit;
        int beforeLast = start;
        int last = start;
        int end = previousEnd;
        for (int pos = start; pos < text.length(); pos = skipTrivia(end)) {
            char sign = text.charAt(pos);
            if (isTerminator(pos, end)) {
                if (isInUnit && (isWord(UNIT_END, last) || isWord(UNIT_END, beforeLast) && isName(last))) {
                    report(pos, "missing ';' at '" + sign + "'");
                }
                return sign == '/' ? pos + 1 : end; // '.' is a command of its own
            }
            if (sign == ';' && endsAtSemicolon) {
                return pos + 1;
            }
            if (sign == '/' && isMisplaced(pos, end)) {
                report(pos, "'/' is not alone on its line");
            }
            if (isWord(WITH, pos) && isOneOf(CODE_AFTER_WITH, next(pos)) && !isWord(AS, next(next(pos)))) {
                endsAtSemicolon = false;
            }
            beforeLast = last;
            last = pos;
            end = tokenEnd(pos);
        }
        return text.length();
    }

    /** A unit holds semicolons and ends at '/'. The text of ALL_SOURCE starts without CREATE. */
    private boolean isUnit(int start) {
        int kind = start;
        while (isOneOf(CREATE_OPTIONS, kind)) {
            kind = next(kind);
        }
        return isOneOf(STORED_UNITS, kind) || isOneOf(BLOCK_STARTS, start) || text.startsWith("<<", start);
    }

    /** '/' or '.' without other code on its line. */
    private boolean isTerminator(int pos, int previousEnd) {
        return isSign(TERMINATORS, pos) && endsLine(pos) && startsLine(pos, previousEnd);
    }

    /** A '/' that divides nothing: it follows a ';', or a statement follows on its line. */
    private boolean isMisplaced(int slash, int previousEnd) {
        if (endsLine(slash)) {
            return text.charAt(previousEnd - 1) == ';';
        }
        return startsLine(slash, previousEnd) && isOneOf(STATEMENT_STARTS, skipBlanks(slash + 1));
    }

    /** Replaces substitution variables, removes hyphens that join lines. Returns the first character of the last token. */
    private char adaptCode(int start, int end) {
        char last = ' ';
        for (int pos = skipTrivia(start); pos < end; pos = skipTrivia(tokenEnd(pos))) {
            last = text.charAt(pos);
            if (last == '&') {
                replaceVariable(pos);
            } else if (isContinuation(pos) && isSign(",);", skipTrivia(pos + 1))) {
                output[pos] = ' '; // no minus can stand here, so it joins two lines
            }
        }
        return last;
    }

    /** &name, &&name. and &1 become names of the same length. */
    private void replaceVariable(int pos) {
        int name = pos + 1;
        if (skipTrivia(name) > name) {
            return;
        }
        output[pos] = 'x';
        int dot = wordEnd(name);
        if (dot > name && text.startsWith(".", dot)) { // it ends the name: &schema..table, &prefix._log
            output[dot] = isName(dot + 1) ? '_' : ' ';
        }
    }

    // --- conditional compilation ---

    private void removeDirectives() {
        int pos = processBranch(0, true);
        while (pos < text.length()) {
            pos = processBranch(removeUnexpected(pos), true);
        }
    }

    /** Removes the directives inside a branch. Returns the position of the directive that ends it. */
    private int processBranch(int start, boolean isActive) {
        int pos = skipTrivia(start);
        while (pos < text.length() && !isOneOf(BRANCH_ENDS, pos)) {
            pos = skipTrivia(removeDirective(pos, isActive));
        }
        return pos;
    }

    /** Returns the end of the directive, or of the token if it is none. */
    private int removeDirective(int pos, boolean isActive) {
        switch (wordAt(pos)) {
            case IF:
                return removeSelection(pos, isActive);
            case ERROR:
                return removeError(pos, isActive);
            case THEN:
                return removeUnexpected(pos);
            default:
                return tokenEnd(pos);
        }
    }

    /** $IF ... $END: at most one branch stays. */
    private int removeSelection(int start, boolean isActive) {
        boolean isSearching = isActive;
        int removed = start; // from here to the next kept branch everything goes
        int branch = start;
        int pos = start;
        while (pos < text.length() && !isWord(END, pos)) {
            boolean isElse = isWord(ELSE, pos);
            int headEnd = isElse ? pos : nextDirective(wordEnd(pos)); // the $ELSE itself or the $THEN
            boolean isComplete = isElse || isWord(THEN, headEnd);
            if (!isComplete) {
                reportMissing(pos, THEN);
            }
            boolean isTaken = isSearching && isComplete && (isElse || isTrue(wordEnd(pos), headEnd));
            branch = isComplete ? wordEnd(headEnd) : headEnd;
            pos = processBranch(branch, isTaken);
            if (isTaken) {
                blank(removed, branch);
                removed = pos;
                isSearching = false;
            }
            if (isElse && pos < text.length() && !isWord(END, pos)) {
                reportUnexpected(pos);
            }
        }
        if (pos == text.length()) {
            reportMissing(start, END);
        }
        blank(removed, isWord(END, pos) ? wordEnd(pos) : branch); // without $END the last branch stays
        return wordEnd(pos);
    }

    /** Evaluates a condition. Reports a name with only one '$': it is no flag. */
    private boolean isTrue(int start, int end) {
        for (int pos = skipTrivia(start); pos < end; pos = skipTrivia(tokenEnd(pos))) {
            if (isSign("$", pos) && !text.startsWith("$$", pos)) {
                reportUnexpected(pos);
            }
        }
        return new Condition(text.substring(start, end), flags).isTrue();
    }

    private int nextDirective(int start) {
        int pos = skipTrivia(start);
        while (pos < text.length() && !isOneOf(DIRECTIVES, pos)) {
            pos = skipTrivia(tokenEnd(pos));
        }
        return pos;
    }

    private int removeError(int start, boolean isActive) {
        int messageEnd = nextDirective(wordEnd(start));
        if (!isWord(END, messageEnd)) {
            reportMissing(start, END);
            return blank(start, nextLine(start));
        }
        if (isActive) {
            report(start, text.substring(start, messageEnd).strip());
        }
        return blank(start, wordEnd(messageEnd));
    }

    private int removeUnexpected(int pos) {
        reportUnexpected(pos);
        return blank(pos, wordEnd(pos));
    }

    private void reportUnexpected(int pos) {
        report(pos, "unexpected '" + wordAt(pos) + "'");
    }

    private void reportMissing(int pos, String partner) {
        report(pos, "'" + wordAt(pos) + "' without '" + partner + "'");
    }

    // --- words, tokens and lines ---

    private boolean isWord(String word, int pos) {
        return wordAt(pos).equals(word);
    }

    private boolean isOneOf(Set<String> words, int pos) {
        return words.contains(wordAt(pos));
    }

    /** In lower case; empty if there is no word. */
    private String wordAt(int pos) {
        return text.substring(pos, wordEnd(pos)).toLowerCase(Locale.ROOT);
    }

    /** The position of the token after the word. */
    private int next(int pos) {
        return skipTrivia(wordEnd(pos));
    }

    /** v$end is one word, 1$end are two. */
    private int wordEnd(int start) {
        boolean isNumber = start < text.length() && Character.isDigit(text.charAt(start));
        String signs = isNumber ? "_#" : "_#$";
        int end = start;
        while (end < text.length() && (Character.isLetterOrDigit(text.charAt(end)) || signs.indexOf(text.charAt(end)) >= 0)) {
            end++;
        }
        return end;
    }

    private boolean isName(int pos) {
        return wordEnd(pos) > pos || text.startsWith("\"", pos);
    }

    private boolean isSign(String signs, int pos) {
        return pos < text.length() && signs.indexOf(text.charAt(pos)) >= 0;
    }

    /** The end of a word, of a string, of a quoted name or of a single other character. */
    private int tokenEnd(int start) {
        if (isSign("'\"", start)) {
            return quotedEnd(start);
        }
        int end = wordEnd(start);
        if (isOneOf(QUOTE_OPERATORS, start) && text.startsWith("'", end) && end + 2 < text.length()) {
            char opening = text.charAt(end + 1);
            int bracket = OPENING_BRACKETS.indexOf(opening);
            char closing = bracket < 0 ? opening : CLOSING_BRACKETS.charAt(bracket);
            int found = text.indexOf(closing + "'", end + 2);
            return found < 0 ? end : found + 2;
        }
        return Math.max(end, start + 1);
    }

    /** it''s are two strings side by side. A quote without a partner is a single character, a name does not leave its line. */
    private int quotedEnd(int start) {
        char quote = text.charAt(start);
        int close = text.indexOf(quote, start + 1);
        boolean isClosed = close >= 0 && (quote == '\'' || !hasLineBreak(start, close));
        return isClosed ? close + 1 : start + 1;
    }

    /** Skips blanks, line breaks and comments. */
    private int skipTrivia(int start) {
        int pos = start;
        while (pos < text.length()) {
            if (isBlank(text.charAt(pos))) {
                pos++;
            } else if (text.startsWith("--", pos)) {
                pos = nextLine(pos);
            } else if (text.startsWith("/*", pos)) {
                int close = text.indexOf("*/", pos + 2);
                pos = close < 0 ? text.length() : close + 2;
            } else {
                break;
            }
        }
        return pos;
    }

    /** Skips blanks up to the end of the line. */
    private int skipBlanks(int start) {
        int pos = start;
        while (pos < text.length() && text.charAt(pos) != '\n' && isBlank(text.charAt(pos))) {
            pos++;
        }
        return pos;
    }

    /** The byte order mark is a blank too. */
    private static boolean isBlank(char c) {
        return Character.isWhitespace(c) || Character.isSpaceChar(c) || c == '\uFEFF';
    }

    /** No code stands before the position on its line; previousEnd is the end of the code before it. */
    private boolean startsLine(int pos, int previousEnd) {
        return previousEnd == 0 || hasLineBreak(previousEnd - 1, pos); // a removed command ends after its line break
    }

    /** No code stands after the character on its line. */
    private boolean endsLine(int pos) {
        int following = skipTrivia(pos + 1);
        return following == text.length() || hasLineBreak(pos, following);
    }

    /** Not even a comment stands after the character on its line. */
    private boolean isLastOnLine(int pos) {
        int following = skipBlanks(pos + 1);
        return following == text.length() || text.charAt(following) == '\n';
    }

    private boolean hasLineBreak(int start, int end) {
        return text.substring(start, end).contains("\n");
    }

    private int nextLine(int pos) {
        int end = text.indexOf('\n', pos);
        return end < 0 ? text.length() : end + 1;
    }

    /** Returns the end. */
    private int blank(int start, int end) {
        for (int pos = start; pos < end; pos++) {
            if (output[pos] != '\n' && output[pos] != '\r') {
                output[pos] = ' ';
            }
        }
        return end;
    }

    private void report(int pos, String message) {
        String[] lines = text.substring(0, pos).split("\n", -1);
        String last = lines[lines.length - 1];
        problems.add(new Problem(lines.length, last.codePointCount(0, last.length()), message)); // ANTLR counts code points too
    }

    /**
     * A condition of $IF. Every method reads one level of it, from OR down to a single value. A value is a Boolean, a Long, or
     * null for NULL and for everything that is not allowed in a condition.
     */
    private static class Condition {

        /** A comment, or in the group a word, a number or a sign. */
        private static final Pattern TOKEN = Pattern.compile("--.*|/\\*[\\s\\S]*?\\*/|([\\p{L}\\p{Nd}_$#.]+|[<>!^~]=|<>|[^\\s\\p{Z}])");
        private static final Pattern WORD = Pattern.compile("[\\p{L}\\p{Nd}_$#.]+");
        private static final Pattern NUMBER = Pattern.compile("-?[0-9]{1,10}"); // PLS_INTEGER ends at 2147483647
        private static final String END_OF_CONDITION = "";

        private static final String OR = "or";
        private static final String AND = "and";
        private static final String NOT = "not";
        private static final String IS = "is";
        private static final String NULL = "null";
        private static final String TRUE = "true";
        private static final String FALSE = "false";

        /** What an operator says about the order of its operands. */
        private static final Map<String, IntPredicate> COMPARISONS = Map.of(
                "=", order -> order == 0,
                "<>", order -> order != 0,
                "!=", order -> order != 0,
                "^=", order -> order != 0,
                "~=", order -> order != 0,
                "<", order -> order < 0,
                "<=", order -> order <= 0,
                ">", order -> order > 0,
                ">=", order -> order >= 0);

        private static final String FLAG_PREFIX = "$$";
        private static final String OWNER_PREFIX = "sys.";
        private static final String VERSION = "dbms_db_version.version";
        private static final String VERSION_LIMIT = "dbms_db_version.ver_le_";
        private static final Long LATEST_VERSION = 23L;

        private final Map<String, Object> flags;
        private final List<String> tokens = new ArrayList<>();
        private int current;

        Condition(String text, Map<String, Object> flags) {
            this.flags = flags;
            Matcher matcher = TOKEN.matcher(text.toLowerCase(Locale.ROOT));
            while (matcher.find()) {
                if (matcher.group(1) != null) {
                    tokens.add(matcher.group(1));
                }
            }
            tokens.add(END_OF_CONDITION);
        }

        boolean isTrue() {
            Object value = disjunction();
            return accept(END_OF_CONDITION) && Boolean.TRUE.equals(value);
        }

        private Object disjunction() {
            Object value = conjunction();
            while (accept(OR)) {
                value = combine(value, conjunction(), true);
            }
            return value;
        }

        private Object conjunction() {
            Object value = negation();
            while (accept(AND)) {
                value = combine(value, negation(), false);
            }
            return value;
        }

        /** One decisive value is enough, even if the other one is NULL: TRUE for OR, FALSE for AND. */
        private static Boolean combine(Object left, Object right, Boolean decisive) {
            if (decisive.equals(left) || decisive.equals(right)) {
                return decisive;
            }
            return left instanceof Boolean && right instanceof Boolean ? !decisive : null;
        }

        private Object negation() {
            if (accept(NOT)) {
                Object value = negation();
                return value instanceof Boolean ? !(Boolean) value : null;
            }
            return comparison();
        }

        private Object comparison() {
            Object left = operand();
            if (accept(IS)) {
                boolean isNegated = accept(NOT);
                return accept(NULL) ? (left == null) != isNegated : null;
            }
            String operator = tokens.get(current);
            if (COMPARISONS.containsKey(operator)) {
                current++;
                return compare(left, operator, operand());
            }
            return left;
        }

        private static Boolean compare(Object left, String operator, Object right) {
            if (left instanceof Boolean && right instanceof Boolean) {
                return COMPARISONS.get(operator).test(((Boolean) left).compareTo((Boolean) right));
            }
            if (left instanceof Long && right instanceof Long) {
                return COMPARISONS.get(operator).test(((Long) left).compareTo((Long) right));
            }
            return null;
        }

        private Object operand() {
            if (accept("(")) {
                Object value = disjunction();
                return accept(")") ? value : null;
            }
            String sign = accept("-") ? "-" : "";
            String word = tokens.get(current);
            if (!WORD.matcher(word).matches()) {
                return null; // the token stays, so the condition is not true
            }
            current++;
            return valueOf(sign + word);
        }

        /** The value of a flag, of a constant of a package or of a literal. */
        private Object valueOf(String word) {
            String name = withoutPrefix(withoutPrefix(word, FLAG_PREFIX), OWNER_PREFIX);
            Object version = flags.getOrDefault(VERSION, LATEST_VERSION);
            if (name.equals(VERSION)) {
                return version;
            }
            if (name.startsWith(VERSION_LIMIT)) { // VER_LE_12_1 is true up to version 12
                String limit = withoutPrefix(name, VERSION_LIMIT).split("_", 2)[0];
                return compare(version, "<=", literal(limit));
            }
            return flags.getOrDefault(name, literal(name));
        }

        private static String withoutPrefix(String word, String prefix) {
            return word.startsWith(prefix) ? word.substring(prefix.length()) : word;
        }

        static Object literal(String word) {
            if (word.equals(TRUE) || word.equals(FALSE)) {
                return Boolean.valueOf(word);
            }
            return NUMBER.matcher(word).matches() ? Long.valueOf(word) : null;
        }

        private boolean accept(String token) {
            if (!tokens.get(current).equals(token)) {
                return false;
            }
            current++;
            return true;
        }
    }
}
