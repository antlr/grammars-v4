///{packageLine}

import org.antlr.v4.runtime.*;
import org.antlr.v4.runtime.misc.Interval;

public abstract class PlSqlLexerBase extends Lexer
{
    private final PlSqlPreprocessor preprocessor = new PlSqlPreprocessor();
    /** The input stream that the preprocessor has seen. */
    private CharStream preprocessed;
    private boolean reported;

    public PlSqlLexerBase(CharStream input)
    {
        super(input);
    }

    /** Values for conditional compilation, "debug:true, level:2"; to be set before the first token is read. */
    public void setPlsqlCcflags(String ccflags)
    {
        preprocessor.setCcflags(ccflags);
    }

    @Override
    public void reset()
    {
        reported = false;
        super.reset();
    }

    /** SQL*Plus commands and conditional compilation go before the first token is read. */
    @Override
    public Token nextToken()
    {
        if (_input != preprocessed) {
            String text = _input.size() == 0 ? "" : _input.getText(Interval.of(0, _input.size() - 1));
            String code = preprocessor.process(text);
            if (!code.equals(text)) {
                int line = getLine();
                int column = getCharPositionInLine();
                setInputStream(CharStreams.fromString(code, _input.getSourceName()));
                setLine(line);
                setCharPositionInLine(column);
            }
            preprocessed = _input;
        }
        if (!reported) {
            reported = true;
            for (PlSqlPreprocessor.Problem problem : preprocessor.getProblems()) {
                getErrorListenerDispatch().syntaxError(this, null, getLine() + problem.line - 1, problem.column, problem.message, null);
            }
        }
        return super.nextToken();
    }

    protected boolean IsQQuoteDelimiter()
    {
        int openingOffset = _tokenStartCharIndex + 2 - _input.index();
        int opening = _input.LA(openingOffset);
        int closing = _input.LA(-2);
        if (Character.isHighSurrogate((char) opening)) {
            opening = Character.toCodePoint((char) opening, (char) _input.LA(openingOffset + 1));
        }
        if (Character.isLowSurrogate((char) closing)) {
            closing = Character.toCodePoint((char) _input.LA(-3), (char) closing);
        }
        switch (opening) {
            case '[': return closing == ']';
            case '{': return closing == '}';
            case '<': return closing == '>';
            case '(': return closing == ')';
            default: return closing == opening;
        }
    }
}
