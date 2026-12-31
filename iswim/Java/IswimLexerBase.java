import org.antlr.v4.runtime.*;

import java.util.ArrayDeque;
import java.util.Deque;

// Implements Landin's "offside rule" (Section 3 of "The Next 700
// Programming Languages"): once a layout phrase starts at some column,
// everything belonging to it must stay at or to the right of that
// column; a line that returns to, or left of, that column ends the
// phrase. This is the same mechanism as Python's / Haskell's layout
// rule, so this class is adapted from this repository's
// Python3LexerBase.java / GDScriptLexerBase.java (see gdscript/Java),
// which already implement that mechanism for their own languages.
abstract class IswimLexerBase extends Lexer {
    protected IswimLexerBase(CharStream input) {
        super(input);
    }

    // A queue where extra tokens are pushed on (see the NEWLINE lexer rule).
    private java.util.LinkedList<Token> tokens = new java.util.LinkedList<>();
    // The stack that keeps track of the indentation level.
    private Deque<Integer> indents = new ArrayDeque<>();
    // The amount of opened parentheses.
    private int opened = 0;
    // The most recently produced token.
    private Token lastToken = null;

    @Override
    public void emit(Token t) {
        super.setToken(t);
        tokens.offer(t);
    }

    @Override
    public Token nextToken() {
        // Check if the end-of-file is ahead and there are still some DEDENTS expected.
        if (_input.LA(1) == EOF && !this.indents.isEmpty()) {
            // Remove any trailing EOF tokens from our buffer.
            for (int i = tokens.size() - 1; i >= 0; i--) {
                if (tokens.get(i).getType() == EOF) {
                    tokens.remove(i);
                }
            }

            // First emit an extra line break that serves as the end of the phrase.
            this.emit(commonToken(IswimLexer.NEWLINE, "\n"));

            // Now emit as much DEDENT tokens as needed.
            while (!indents.isEmpty()) {
                this.emit(createDedent());
                indents.pop();
            }

            // Put the EOF back on the token stream.
            this.emit(commonToken(IswimLexer.EOF, "<EOF>"));
        }

        Token next = super.nextToken();

        if (next.getChannel() == Token.DEFAULT_CHANNEL) {
            // Keep track of the last token on the default channel.
            this.lastToken = next;
        }

        return tokens.isEmpty() ? next : tokens.poll();
    }

    private Token createDedent() {
        CommonToken dedent = commonToken(IswimLexer.DEDENT, "");
        dedent.setLine(this.lastToken.getLine());
        return dedent;
    }

    private CommonToken commonToken(int type, String text) {
        int stop = this.getCharIndex() - 1;
        int start = text.isEmpty() ? stop : stop - text.length() + 1;
        return new CommonToken(this._tokenFactorySourcePair, type, DEFAULT_TOKEN_CHANNEL, start, stop);
    }

    // Tabs are treated as advancing to the next multiple of 8, matching
    // the convention most indentation-sensitive languages (and this
    // repo's other offside-rule grammars) use; the paper itself does not
    // specify a tab-handling rule since it never committed to a fixed
    // physical representation.
    static int getIndentationCount(String spaces) {
        int count = 0;
        for (char ch : spaces.toCharArray()) {
            switch (ch) {
                case '\t':
                    count += 8 - (count % 8);
                    break;
                default:
                    count++;
            }
        }
        return count;
    }

    boolean atStartOfInput() {
        return super.getCharPositionInLine() == 0 && super.getLine() == 1;
    }

    void openBrace() {
        this.opened++;
    }

    void closeBrace() {
        this.opened--;
    }

    void onNewLine() {
        String newLine = getText().replaceAll("[^\r\n]+", "");
        String spaces = getText().replaceAll("[\r\n]+", "");

        int next = _input.LA(1);
        if (opened > 0 || next == '\r' || next == '\n' || next == -1) {
            // Inside an open parenthesis, or on a blank line, or right
            // before EOF: ignore all indents, dedents and line breaks --
            // a bracketed subsegment is explicitly exempted from the
            // offside rule by the paper ("except possibly for bracketed
            // subsegments").
            skip();
        } else {
            if (lastToken != null) {
                emit(commonToken(IswimLexer.NEWLINE, newLine));
            }
            int indent = getIndentationCount(spaces);
            int previous = indents.isEmpty() ? 0 : indents.peek();
            if (indent == previous) {
                // Same column as the current phrase: no INDENT/DEDENT,
                // just the NEWLINE already emitted above.
                skip();
            } else if (indent > previous) {
                indents.push(indent);
                emit(commonToken(IswimLexer.INDENT, spaces));
            } else {
                // Possibly emit more than one DEDENT token.
                while (!indents.isEmpty() && indents.peek() > indent) {
                    this.emit(createDedent());
                    indents.pop();
                }
            }
        }
    }

    @Override
    public void reset() {
        tokens = new java.util.LinkedList<>();
        indents = new ArrayDeque<>();
        opened = 0;
        lastToken = null;
        super.reset();
    }
}
