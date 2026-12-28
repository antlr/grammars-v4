using System;
using System.IO;
using System.Reflection;
using Antlr4.Runtime;
using Antlr4.Runtime.Misc;

public class PlSqlLexerBase : Lexer
{
    ICharStream myinput;
    private readonly PlSqlPreprocessor preprocessor = new PlSqlPreprocessor();
    // The input stream that the preprocessor has seen.
    private ICharStream preprocessed;
    private bool reported;

    public override string[] RuleNames => throw new NotImplementedException();

    public override IVocabulary Vocabulary => throw new NotImplementedException();

    public override string GrammarFileName => throw new NotImplementedException();

    protected PlSqlLexerBase(ICharStream input, TextWriter output, TextWriter errorOutput)
        : base(input, output, errorOutput)
    {
        myinput = input;
    }

    public PlSqlLexerBase(ICharStream input)
        : base(input)
    {
        myinput = input;
    }

    // Values for conditional compilation, "debug:true, level:2"; to be set before the first token is read.
    public void SetPlsqlCcflags(string ccflags)
    {
        preprocessor.SetCcflags(ccflags);
    }

    public override void Reset()
    {
        reported = false;
        base.Reset();
    }

    public override void SetInputStream(ICharStream input)
    {
        myinput = input;
        base.SetInputStream(input);
    }

    // SQL*Plus commands and conditional compilation go before the first token is read.
    public override IToken NextToken()
    {
        if (myinput != preprocessed) {
            string text = myinput.Size == 0 ? "" : myinput.GetText(Interval.Of(0, myinput.Size - 1));
            string code = preprocessor.Process(text);
            if (code != text) {
                int line = Line;
                int column = Column;
                CodePointCharStream replaced = (CodePointCharStream)CharStreams.fromString(code);
                replaced.name = myinput.SourceName;
                SetInputStream(replaced);
                Line = line;
                Column = column;
            }
            preprocessed = myinput;
        }
        if (!reported) {
            reported = true;
            foreach (PlSqlPreprocessor.Problem problem in preprocessor.GetProblems()) {
                ErrorListenerDispatch.SyntaxError(ErrorOutput, this, 0, Line + problem.Line - 1, problem.Column, problem.Message, null);
            }
        }
        return base.NextToken();
    }

    public bool IsQQuoteDelimiter()
    {
        int openingOffset = TokenStartCharIndex + 2 - myinput.Index;
        int opening = myinput.LA(openingOffset);
        int closing = myinput.LA(-2);
        if (Char.IsHighSurrogate((char)opening)) {
            int openingLow = myinput.LA(openingOffset + 1);
            if (Char.IsLowSurrogate((char)openingLow)) {
                opening = Char.ConvertToUtf32((char)opening, (char)openingLow);
            }
        }
        if (Char.IsLowSurrogate((char)closing)) {
            int closingHigh = myinput.LA(-3);
            if (Char.IsHighSurrogate((char)closingHigh)) {
                closing = Char.ConvertToUtf32((char)closingHigh, (char)closing);
            }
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
