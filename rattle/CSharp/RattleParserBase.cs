using Antlr4.Runtime;
using System.IO;

public abstract class RattleParserBase : Parser {
    private readonly ITokenStream _input;

    protected RattleParserBase(ITokenStream input, TextWriter output, TextWriter errorOutput)
        : base(input, output, errorOutput) {
        _input = input;
    }

    public bool NextGT() {
        return _input.LA(1) == RattleParser.GT;
    }

    public bool NextLT() {
        return _input.LA(1) == RattleParser.LT;
    }
}