using Antlr4.Runtime;
using System.IO;

public abstract class RattleLexerBase : Lexer {
    private readonly ICharStream _input;

    protected RattleLexerBase(ICharStream input, TextWriter output, TextWriter errorOutput)
        : base(input, output, errorOutput) {
            _input = input;
    }

    IToken lt1;
    IToken lt2;

    public override IToken NextToken()
    {
        // Get the next token.
        IToken next = base.NextToken();

        if (next.Channel == DefaultTokenChannel)
        {
            // Keep track of the last token on the default channel.
            lt2 = lt1;
            lt1 = next;
        }

        return next;
    }

    public bool SOF(){
        return _input.LA(-1) <=0;
    }

    public bool FloatDotPossible(){
        int next = _input.LA(1);
        // only block . _ identifier after float
        if (next == '.' || next =='_') {
            return false;
        }
        if (next == 'f') {
            // 1.f32
            if (_input.LA(2)=='3'&&_input.LA(3)=='2')
            {
                return true;
            }
            //1.f64
            if (_input.LA(2)=='6'&&_input.LA(3)=='4')
            {
                return true;
            }
            return false;
        }
        if (next>='a'&&next<='z')
        {
            return false;
        }
        if (next>='A'&&next<='Z')
        {
            return false;
        }
        return true;
    }

    public bool FloatLiteralPossible()
    {
        if (lt1 == null || lt2 == null)
        {
            return true;
        }
        if (lt1.Type != RattleLexer.DOT) {
            return true;
        }
        switch (lt2.Type) {
            case RattleLexer.CHAR_LITERAL:
            case RattleLexer.STRING_LITERAL:
            case RattleLexer.RAW_STRING_LITERAL:
            case RattleLexer.BYTE_LITERAL:
            case RattleLexer.BYTE_STRING_LITERAL:
            case RattleLexer.RAW_BYTE_STRING_LITERAL:
            case RattleLexer.INTEGER_LITERAL:
            case RattleLexer.DEC_LITERAL:
            case RattleLexer.HEX_LITERAL:
            case RattleLexer.OCT_LITERAL:
            case RattleLexer.BIN_LITERAL:
            case RattleLexer.KW_SUPER:
            case RattleLexer.KW_SELFVALUE:
            case RattleLexer.KW_SELFTYPE:
            case RattleLexer.KW_CRATE:
            case RattleLexer.KW_DOLLARCRATE:
            case RattleLexer.GT:
            case RattleLexer.RCURLYBRACE:
            case RattleLexer.RSQUAREBRACKET:
            case RattleLexer.RPAREN:
            case RattleLexer.KW_AWAIT:
            case RattleLexer.NON_KEYWORD_IDENTIFIER:
            case RattleLexer.RAW_IDENTIFIER:
            case RattleLexer.KW_MACRORULES:
                return false;
            default:
                return true;
        }
    }
}
