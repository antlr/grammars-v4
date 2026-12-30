import org.antlr.v4.runtime.*;

public abstract class RattleParserBase extends Parser {
    public RattleParserBase(TokenStream input){
        super(input);
    }

    public boolean NextGT() {
        return _input.LA(1) == RattleParser.GT;
    }

    public boolean NextLT() {
        return _input.LA(1) == RattleParser.LT;
    }
}