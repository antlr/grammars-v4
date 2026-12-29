import java.util.List;
import org.antlr.v4.runtime.*;

/**
 * All parser methods that used in grammar (p, prev, notLineTerminator, etc.)
 * should start with lower case char similar to parser rules.
 */
public abstract class DatabankParserBase extends Parser
{
    protected DatabankParserBase(TokenStream input) {
        super(input);
    }


    /**
     * Returns true if the upcoming (not-yet-consumed) token is one of the
     * known datatype/frequency codes (-1 annual, -4 quarterly, -12 monthly).
     * Checked via LT(1) (lookahead), not LT(-1), so this predicate is the
     * first element of the `datatype` alternative and can be hoisted by
     * ANTLR's ALL(*) prediction to disambiguate datedseries vs undatedseries
     * -- a predicate placed after consuming a token is not reliably hoisted
     * and surfaces a hard FailedPredicateException instead of falling back
     * to the other alternative.
     */
    protected boolean isdatatype()
    {
	String text = _input.LT(1).getText();
	return text.equals("-1") || text.equals("-4") || text.equals("-12");
    }
}
