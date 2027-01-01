import org.antlr.v4.runtime.CharStream;
import org.antlr.v4.runtime.CommonToken;
import org.antlr.v4.runtime.Lexer;
import org.antlr.v4.runtime.Token;

import java.util.ArrayDeque;
import java.util.Deque;
import java.util.LinkedList;

// Base class for the generated abcLangLexer that synthesizes INDENT and
// DEDENT tokens from ABC's indentation-based block layout, mirroring
// python/python3's Python3LexerBase for Python.
public abstract class abcLangLexerBase extends Lexer {
    private LinkedList<Token> pendingTokens = new LinkedList<>();
    private Deque<Integer> indents = new ArrayDeque<>();
    private int opened = 0;
    private Token lastToken = null;

    public abcLangLexerBase(CharStream input) {
        super(input);
    }

    @Override
    public void emit(Token token) {
        super.setToken(token);
        pendingTokens.addLast(token);
    }

    private CommonToken makeToken(int type, String text) {
        int stop = getCharIndex() - 1;
        int start = text.length() == 0 ? stop : stop - text.length() + 1;
        return new CommonToken(this._tokenFactorySourcePair, type, Token.DEFAULT_CHANNEL, start, stop);
    }

    private Token createDedent() {
        CommonToken dedent = makeToken(abcLangParser.DEDENT, "");
        dedent.setLine(lastToken.getLine());
        return dedent;
    }

    @Override
    public Token nextToken() {
        if (((CharStream) getInputStream()).LA(1) == Token.EOF && !indents.isEmpty()) {
            pendingTokens.removeIf(t -> t.getType() == Token.EOF);

            emit(makeToken(abcLangParser.NEWLINE, "\n"));

            while (!indents.isEmpty()) {
                emit(createDedent());
                indents.pop();
            }

            emit(makeToken(abcLangParser.EOF, "<EOF>"));
        }

        Token next = super.nextToken();
        if (next.getChannel() == Token.DEFAULT_CHANNEL) {
            lastToken = next;
        }

        if (pendingTokens.isEmpty()) {
            return next;
        }
        return pendingTokens.removeFirst();
    }

    private static int getIndentationCount(String spaces) {
        int count = 0;
        for (int i = 0; i < spaces.length(); i++) {
            char ch = spaces.charAt(i);
            count += ch == '\t' ? 8 - (count % 8) : 1;
        }
        return count;
    }

    public boolean atStartOfInput() {
        return getCharPositionInLine() == 0 && getLine() == 1;
    }

    public void openBrace() {
        opened++;
    }

    public void closeBrace() {
        opened--;
    }

    public void onNewLine() {
        String raw = getText();
        int firstBreak = 0;
        while (firstBreak < raw.length() && raw.charAt(firstBreak) != '\r' && raw.charAt(firstBreak) != '\n') {
            firstBreak++;
        }
        String spacesBefore = raw.substring(0, firstBreak);
        int afterBreak = firstBreak;
        while (afterBreak < raw.length() && (raw.charAt(afterBreak) == '\r' || raw.charAt(afterBreak) == '\n')) {
            afterBreak++;
        }
        String spaces = raw.substring(afterBreak);

        int next = ((CharStream) getInputStream()).LA(1);
        int nextnext = ((CharStream) getInputStream()).LA(2);

        if (opened > 0 || (nextnext != -1 && (next == '\r' || next == '\n' || next == '\\'))) {
            skip();
        } else if (atStartOfInput()) {
            skip();
        } else {
            emit(makeToken(abcLangParser.NEWLINE, spacesBefore));
            int indent = getIndentationCount(spaces);
            int previous = indents.isEmpty() ? 0 : indents.peek();
            if (indent == previous) {
                // no change
            } else if (indent > previous) {
                indents.push(indent);
                emit(makeToken(abcLangParser.INDENT, spaces));
            } else {
                while (!indents.isEmpty() && indents.peek() > indent) {
                    emit(createDedent());
                    indents.pop();
                }
            }
        }
    }

    @Override
    public void reset() {
        pendingTokens = new LinkedList<>();
        indents = new ArrayDeque<>();
        opened = 0;
        lastToken = null;
        super.reset();
    }
}
