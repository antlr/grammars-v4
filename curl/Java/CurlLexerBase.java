import java.util.ArrayDeque;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Set;
import org.antlr.v4.runtime.*;
import org.antlr.v4.runtime.misc.Interval;

/**
 * The parts of the Curl lexer that rules alone cannot express: switching
 * between text and code by the head of a curly expression, keywords that
 * depend on their position, and tagged or counted comments and verbatim
 * strings. See the comment at the top of CurlLexer.g4.
 */
public abstract class CurlLexerBase extends Lexer
{
    /**
     * Heads whose body is text, and the number of leading code arguments
     * ({parameter x, description}). Names defined in the same file with
     * {define-text-proc {name ...} ...} are added to these.
     */
    private static final Map<String, Integer> TEXT_HEADS = new HashMap<>();

    static {
        for (String name : new String[] {
            "text", "bold", "italic", "big", "small", "tiny", "huge", "smaller", "larger", "underline",
            "subscript", "superscript", "monospace", "emphasis", "center", "pre", "title", "heading",
            "paragraph", "itemize", "enumerate", "item", "link", "hlmessage", "lmessage", "message",
            // API documentation (inside doc-next)
            "purpose", "details", "notes", "return-vals", "param", "override", "note", "since",
            "for-example", "example", "chapter", "bullet", "cell", "usage", "no-break", "em",
            // The API documentation of the next definition: {purpose ...} and so on, with text between them
            "doc-next",
        }) {
            TEXT_HEADS.put(name, 0);
        }
        TEXT_HEADS.put("parameter", 1);
        TEXT_HEADS.put("throws", 1);
        TEXT_HEADS.put("exception", 1);
    }

    /**
     * Heads whose body is not interpreted at all (the braces inside are text too).
     * The body is a source fragment that is not necessarily valid Curl.
     */
    private static final Set<String> RAW_HEADS = Set.of("stringify", "curl-code", "ctext", "code", "quote", "pattern");

    /** Heads that are keywords only right after '{'. */
    private static final Map<String, Integer> HEAD_KEYWORDS = new HashMap<>();

    /** Heads whose first '{' (at depth 0) is a signature, in which the head is an ordinary name. */
    private static final Set<String> DEFINER_HEADS = Set.of(
        "define-proc", "proc", "define-macro", "define-text-proc", "define-syntax",
        "method", "getter", "setter", "constructor", "factory", "proc-type");

    /** Words that are keywords anywhere except right after '.'. */
    private static final Map<String, Integer> WORDS = new HashMap<>();

    static {
        HEAD_KEYWORDS.put("define-proc", CurlLexer.DEFINE_PROC);
        HEAD_KEYWORDS.put("proc", CurlLexer.PROC);
        HEAD_KEYWORDS.put("define-class", CurlLexer.DEFINE_CLASS);
        HEAD_KEYWORDS.put("define-macro", CurlLexer.DEFINE_MACRO);
        HEAD_KEYWORDS.put("method", CurlLexer.METHOD);
        HEAD_KEYWORDS.put("getter", CurlLexer.GETTER);
        HEAD_KEYWORDS.put("setter", CurlLexer.SETTER);
        HEAD_KEYWORDS.put("constructor", CurlLexer.CONSTRUCTOR);
        HEAD_KEYWORDS.put("factory", CurlLexer.FACTORY);
        HEAD_KEYWORDS.put("inherits", CurlLexer.INHERITS);
        HEAD_KEYWORDS.put("if", CurlLexer.IF);
        HEAD_KEYWORDS.put("if-non-null", CurlLexer.IF_NON_NULL);
        HEAD_KEYWORDS.put("unless", CurlLexer.UNLESS);
        HEAD_KEYWORDS.put("switch", CurlLexer.SWITCH);
        HEAD_KEYWORDS.put("type-switch", CurlLexer.TYPE_SWITCH);
        HEAD_KEYWORDS.put("for", CurlLexer.FOR);
        HEAD_KEYWORDS.put("while", CurlLexer.WHILE);
        HEAD_KEYWORDS.put("until", CurlLexer.UNTIL);
        HEAD_KEYWORDS.put("try", CurlLexer.TRY);
        HEAD_KEYWORDS.put("on", CurlLexer.ON);
        HEAD_KEYWORDS.put("value", CurlLexer.VALUE);
        HEAD_KEYWORDS.put("proc-type", CurlLexer.PROC_TYPE);

        // Reserved words (they end a code block, so they cannot be names)
        WORDS.put("then", CurlLexer.THEN);
        WORDS.put("else", CurlLexer.ELSE);
        WORDS.put("elseif", CurlLexer.ELSEIF);
        WORDS.put("do", CurlLexer.DO);
        WORDS.put("catch", CurlLexer.CATCH);
        WORDS.put("finally", CurlLexer.FINALLY);
        WORDS.put("case", CurlLexer.CASE);
        // Word operators
        WORDS.put("and", CurlLexer.AND);
        WORDS.put("or", CurlLexer.OR);
        WORDS.put("not", CurlLexer.NOT);
        WORDS.put("div", CurlLexer.DIV);
        WORDS.put("mod", CurlLexer.MOD);
        WORDS.put("rem", CurlLexer.REM);
        WORDS.put("asa", CurlLexer.ASA);
        WORDS.put("isa", CurlLexer.ISA);
        // Statement starters (written without braces inside a code block)
        WORDS.put("let", CurlLexer.LET);
        WORDS.put("set", CurlLexer.SET);
        WORDS.put("def", CurlLexer.DEF);
        WORDS.put("field", CurlLexer.FIELD);
        // Contextual words (the parser also accepts them as names)
        WORDS.put("in", CurlLexer.IN);
        WORDS.put("to", CurlLexer.TO);
        WORDS.put("below", CurlLexer.BELOW);
        WORDS.put("above", CurlLexer.ABOVE);
        WORDS.put("downto", CurlLexer.DOWNTO);
        WORDS.put("step", CurlLexer.STEP);
        WORDS.put("key", CurlLexer.KEY);
        WORDS.put("at", CurlLexer.AT);
        WORDS.put("from", CurlLexer.FROM);
        WORDS.put("using", CurlLexer.USING);
        WORDS.put("complete", CurlLexer.COMPLETE);
        WORDS.put("of", CurlLexer.OF);
    }

    /** The state of one open '{' (and of the top level). The mode itself is the lexer's mode. */
    private static final class Frame
    {
        /** Depth of '(' and '[' (in RAW, the depth of nested '{'). */
        int depth;
        /** Right after '{', before the head. */
        boolean awaitHead;
        /** This '{' is a signature (its head is an ordinary name). */
        boolean signature;
        /** A definer head was read, so the next '{' at depth 0 is a signature. */
        boolean expectSignature;
        /** Reading the leading arguments of a text-taking head: the number of code arguments left. */
        Integer textPrefix;
        int openLine;
        int openColumn;
    }

    private final Deque<Frame> frames = new ArrayDeque<>();
    /** Type of the previous default-channel token. */
    private int lastDefault;
    private Map<String, Integer> textHeads;
    private boolean eofChecked;

    protected CurlLexerBase(CharStream input)
    {
        super(input);
        init();
    }

    private void init()
    {
        frames.clear();
        frames.push(new Frame());
        lastDefault = Token.INVALID_TYPE;
        textHeads = null;
        eofChecked = false;
    }

    @Override
    public void reset()
    {
        super.reset();
        init();
    }

    @Override
    public Token nextToken()
    {
        Token t = super.nextToken();
        if (t.getType() == Token.EOF) {
            reportUnclosedBraces();
        } else if (t.getChannel() == Token.DEFAULT_CHANNEL) {
            lastDefault = t.getType();
            // The head is only the first token after '{'. openBrace() already handled the outer frame.
            if (t.getType() != CurlLexer.LBRACE) {
                frames.peek().awaitHead = false;
            }
        }
        return t;
    }

    // -----------------------------------------------------------------------
    // Braces, groups and commas
    // -----------------------------------------------------------------------

    protected void openBrace()
    {
        Frame outer = frames.peek();
        // The first '{' at depth 0 after a definer head is its signature
        boolean signature = _mode == CurlLexer.CODE && outer.expectSignature && outer.depth == 0;
        if (signature) {
            outer.expectSignature = false;
        }
        outer.awaitHead = false;
        Frame f = new Frame();
        f.awaitHead = true;
        f.signature = signature;
        f.openLine = _tokenStartLine;
        f.openColumn = _tokenStartCharPositionInLine;
        frames.push(f);
        setType(CurlLexer.LBRACE);
        pushMode(CurlLexer.CODE);
    }

    protected void closeBrace()
    {
        if (frames.size() > 1) {
            frames.pop();
            popMode();
            setType(CurlLexer.RBRACE);
        } else {
            reportError("'}' without a matching '{' (write \\} in text)");
            setType(CurlLexer.OTHER);
        }
    }

    protected void rawOpen()
    {
        frames.peek().depth++;
        setType(CurlLexer.TEXT);
    }

    protected void rawClose()
    {
        Frame f = frames.peek();
        if (f.depth == 0) {
            closeBrace();
        } else {
            f.depth--;
            setType(CurlLexer.TEXT);
        }
    }

    protected void enterGroup()
    {
        frames.peek().depth++;
    }

    protected void leaveGroup()
    {
        Frame f = frames.peek();
        f.depth = Math.max(0, f.depth - 1);
    }

    protected void onComma()
    {
        Frame f = frames.peek();
        if (f.depth == 0 && f.textPrefix != null) {
            f.textPrefix = Math.max(0, f.textPrefix - 1);
            decideTextMode();
        }
    }

    /**
     * After a text-taking head (or one of its leading arguments): stay in code
     * while code arguments remain or "name =" follows, otherwise switch the
     * current curly expression to text.
     */
    private void decideTextMode()
    {
        Frame f = frames.peek();
        if (f.textPrefix == null || f.textPrefix > 0 || keywordArgumentFollows()) {
            return;
        }
        f.textPrefix = null;
        mode(CurlLexer.DEFAULT_MODE);
    }

    /**
     * Whether "name =" (not "==") follows, after white space and comments.
     * The name must be ASCII, so that "name=value" in a description written in
     * another script is not taken for a keyword argument (keyword argument
     * names are ASCII in real code).
     */
    private boolean keywordArgumentFollows()
    {
        int k = 1;
        while (true) {
            while (isWhiteSpace(la(k))) {
                k++;
            }
            if (la(k) == '|' && la(k + 1) == '|') {
                k += 2;
                while (la(k) != IntStream.EOF && la(k) != '\n') {
                    k++;
                }
            } else if (la(k) == '|' && la(k + 1) == '#') {
                k += 2;
                while (la(k) != IntStream.EOF && !(la(k) == '#' && la(k + 1) == '|')) {
                    k++;
                }
                if (la(k) == IntStream.EOF) {
                    return false;
                }
                k += 2;
            } else {
                break;
            }
        }
        if (!(la(k) < 128 && isIdentStart(la(k)))) {
            return false;
        }
        while (la(k) < 128 && isIdentChar(la(k))) {
            k++;
        }
        k = skipSpacesAndTabs(k);
        return la(k) == '=' && la(k + 1) != '=';
    }

    // -----------------------------------------------------------------------
    // Identifiers and keywords
    // -----------------------------------------------------------------------

    protected void classifyIdentifier()
    {
        // After '.', always a name (x.if, w.value)
        if (lastDefault == CurlLexer.DOT) {
            return;
        }
        String word = getText();
        Frame f = frames.peek();
        if (f.awaitHead) {
            classifyHead(word, f);
            return;
        }
        Integer kind = WORDS.get(word);
        if (kind == null) {
            return;
        }
        boolean statementWord = kind == CurlLexer.LET || kind == CurlLexer.SET
            || kind == CurlLexer.DEF || kind == CurlLexer.FIELD;
        if (statementWord && !startsStatement()) {
            return;
        }
        setType(kind);
    }

    private void classifyHead(String word, Frame f)
    {
        boolean followedByDot = la(1) == '.' && !(la(2) == '.' && la(3) == '.');
        // Followed by ':' (a type annotation), a keyword spelling is a name ({proc-type {value:String}})
        boolean annotated = la(skipSpacesAndTabs(1)) == ':';
        if (f.signature || followedByDot || annotated) {
            return;
        }
        if (RAW_HEADS.contains(word)) {
            setType(CurlLexer.TEXT_HEAD);
            mode(CurlLexer.RAW);
            return;
        }
        Integer codeArgs = textHeads().get(word);
        if (codeArgs != null) {
            setType(CurlLexer.TEXT_HEAD);
            f.textPrefix = codeArgs;
            decideTextMode();
            return;
        }
        if (DEFINER_HEADS.contains(word)) {
            f.expectSignature = true;
        }
        Integer kind = HEAD_KEYWORDS.get(word);
        if (kind == null) {
            kind = WORDS.get(word);
        }
        if (kind != null) {
            setType(kind);
        }
    }

    /**
     * LET / SET / DEF / FIELD are keywords only when a name, '(' or '{' follows.
     * In "field:String", "field = x", "field.nullable?" and "{get-index field}"
     * the word is a variable. Before a keyword ("{for field in ...}") it is a
     * name too, unless that keyword is itself followed by '=' or ':'
     * ("set key = 3", "let to:int").
     */
    private boolean startsStatement()
    {
        int k = 1;
        while (isWhiteSpace(la(k))) {
            k++;
        }
        int start = k;
        int first = la(start);
        StringBuilder following = new StringBuilder();
        while (isIdentChar(la(k))) {
            following.appendCodePoint(la(k));
            k++;
        }
        int next = la(skipSpacesAndTabs(k));
        boolean bindsFollowing = next == '=' || next == ':';
        // A macro template variable (?target in "set ?target.value = ...") is a name too
        boolean macroVar = first == '?' && isIdentStart(la(start + 1));
        return (isIdentStart(first) && (bindsFollowing || !WORDS.containsKey(following.toString())))
            || macroVar
            || first == '('
            || first == '{';
    }

    private Map<String, Integer> textHeads()
    {
        if (textHeads == null) {
            textHeads = new HashMap<>(TEXT_HEADS);
            String src = _input.getText(Interval.of(0, _input.size() - 1));
            String marker = "define-text-proc";
            int i = src.indexOf(marker);
            while (i >= 0) {
                int rest = i + marker.length();
                int open = src.indexOf('{', rest);
                if (open >= 0) {
                    int j = open + 1;
                    while (j < src.length() && isIdentChar(src.codePointAt(j))) {
                        j += Character.charCount(src.codePointAt(j));
                    }
                    if (j > open + 1) {
                        textHeads.putIfAbsent(src.substring(open + 1, j), 0);
                    }
                }
                i = src.indexOf(marker, rest);
            }
        }
        return textHeads;
    }

    // -----------------------------------------------------------------------
    // Literals
    // -----------------------------------------------------------------------

    /** Right of white space (or the end of input): binary minus. Otherwise unary. */
    protected boolean isBinaryMinus()
    {
        int c = la(1);
        return c == IntStream.EOF || isWhiteSpace(c);
    }

    /** NUMBER becomes QUANTITY when it has a unit (10pt, 50%, 5(m^2)); u, f and i are number suffixes. */
    protected void classifyNumber()
    {
        String t = getText();
        int n = t.length();
        int i;
        if (t.startsWith("0x") || t.startsWith("0X")) {
            i = 2;
            while (i < n && Character.digit(t.charAt(i), 16) >= 0) {
                i++;
            }
        } else {
            i = digits(t, 0);
            if (i + 1 < n && t.charAt(i) == '.' && isDigit(t.charAt(i + 1))) {
                i = digits(t, i + 1);
            }
            if (i < n && (t.charAt(i) == 'e' || t.charAt(i) == 'E')) {
                int sign = i + 1 < n && t.charAt(i + 1) == '-' ? 1 : 0;
                if (i + 1 + sign < n && isDigit(t.charAt(i + 1 + sign))) {
                    i = digits(t, i + 1 + sign);
                }
            }
        }
        int j = i;
        while (j < n && (isAsciiLetterOrDigit(t.charAt(j)) || t.charAt(j) == '_')) {
            j++;
        }
        String suffix = t.substring(i, j);
        boolean unit = !suffix.isEmpty() && !suffix.equals("u") && !suffix.equals("f") && !suffix.equals("i");
        // What remains is '%' or a unit in parentheses
        if (unit || j < n) {
            setType(CurlLexer.QUANTITY);
        }
    }

    protected void checkStringClosed()
    {
        String t = getText();
        int i = 1;
        while (i < t.length()) {
            char c = t.charAt(i);
            if (c == '\\') {
                i += 2;
            } else if (c == '"') {
                return;
            } else {
                i++;
            }
        }
        reportError("unterminated string literal; add the closing \"");
    }

    /**
     * After |tag# or |tag" : read the body up to #tag| or "tag|. With a tag
     * of digits (|20# ... #20|) the body is exactly that many characters.
     */
    protected void readBarBody()
    {
        String t = getText();
        char quote = t.charAt(t.length() - 1);
        String tag = t.substring(1, t.length() - 1);
        boolean comment = quote == '#';
        String what = comment ? "comment" : "verbatim string";
        if (comment) {
            setType(CurlLexer.COMMENT);
            setChannel(Token.HIDDEN_CHANNEL);
        } else {
            setType(CurlLexer.VERBATIM);
        }
        int[] closer = (quote + tag + "|").codePoints().toArray();
        if (!tag.isEmpty() && tag.chars().allMatch(c -> c >= '0' && c <= '9')) {
            long count = tag.length() > 18 ? Long.MAX_VALUE : Long.parseLong(tag);
            long remaining = _input.size() - _input.index();
            if (count <= remaining && matchesAt((int) count + 1, closer)) {
                consume((int) count + closer.length);
                return;
            }
            reportError("the length of the counted " + what + " does not match (no "
                + new String(closer, 0, closer.length) + " after " + tag + " characters)");
        }
        int k = 1;
        while (la(k) != IntStream.EOF) {
            if (matchesAt(k, closer)) {
                consume(k - 1 + closer.length);
                return;
            }
            k++;
        }
        reportError("unterminated " + what + "; add " + new String(closer, 0, closer.length));
        consume(k - 1);
    }

    // -----------------------------------------------------------------------
    // Helpers
    // -----------------------------------------------------------------------

    private int la(int k)
    {
        return _input.LA(k);
    }

    /** Extends the current token by n characters (keeping line and column up to date). */
    private void consume(int n)
    {
        for (int i = 0; i < n; i++) {
            getInterpreter().consume(_input);
        }
    }

    private boolean matchesAt(int k, int[] s)
    {
        for (int i = 0; i < s.length; i++) {
            if (la(k + i) != s[i]) {
                return false;
            }
        }
        return true;
    }

    private int skipSpacesAndTabs(int k)
    {
        while (la(k) == ' ' || la(k) == '\t') {
            k++;
        }
        return k;
    }

    private void reportUnclosedBraces()
    {
        if (eofChecked) {
            return;
        }
        eofChecked = true;
        for (Frame f : frames) {
            if (f != frames.peekLast()) {
                getErrorListenerDispatch().syntaxError(this, null, f.openLine, f.openColumn,
                    "unclosed '{' (line " + f.openLine + "); add the matching '}'", null);
            }
        }
    }

    protected void reportError(String message)
    {
        getErrorListenerDispatch().syntaxError(this, null, _tokenStartLine, _tokenStartCharPositionInLine, message, null);
    }

    private static int digits(String t, int from)
    {
        while (from < t.length() && isDigit(t.charAt(from))) {
            from++;
        }
        return from;
    }

    private static boolean isDigit(char c)
    {
        return c >= '0' && c <= '9';
    }

    private static boolean isAsciiLetterOrDigit(char c)
    {
        return isDigit(c) || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z');
    }

    /** The Unicode White_Space property (the same set as \p{White_Space} in the grammar). */
    private static boolean isWhiteSpace(int c)
    {
        return (c >= 0x09 && c <= 0x0D) || c == 0x20 || c == 0x85 || c == 0xA0 || c == 0x1680
            || (c >= 0x2000 && c <= 0x200A) || c == 0x2028 || c == 0x2029 || c == 0x202F
            || c == 0x205F || c == 0x3000;
    }

    private static boolean isIdentStart(int c)
    {
        return c >= 0 && (Character.isAlphabetic(c) || c == '_' || c == '@');
    }

    private static boolean isIdentChar(int c)
    {
        if (c < 0) {
            return false;
        }
        int type = Character.getType(c);
        return Character.isAlphabetic(c)
            || type == Character.DECIMAL_DIGIT_NUMBER
            || type == Character.LETTER_NUMBER
            || type == Character.OTHER_NUMBER
            || c == '_' || c == '-' || c == '?';
    }
}
