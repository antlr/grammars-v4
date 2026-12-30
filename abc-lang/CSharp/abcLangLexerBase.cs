using Antlr4.Runtime;
using System;
using System.Collections.Generic;
using System.IO;

// Base class for the generated abcLangLexer that synthesizes INDENT and
// DEDENT tokens from ABC's indentation-based block layout, the same way
// python/python3's Python3LexerBase does for Python.
public abstract class abcLangLexerBase : Lexer
{
    // Extra tokens queued up by the NEWLINE rule (NEWLINE itself, plus any
    // INDENT/DEDENT tokens it decides to synthesize).
    private LinkedList<IToken> PendingTokens = new LinkedList<IToken>();

    // Stack of indentation levels seen so far.
    private Stack<int> Indents = new Stack<int>();

    // Depth of currently-open (), [] and {} so that newlines inside a
    // bracketed expression don't trigger INDENT/DEDENT processing.
    private int Opened = 0;

    // Most recently emitted token on the default channel.
    private IToken LastToken = null;

    public abcLangLexerBase(ICharStream input)
        : base(input)
    {
    }

    public abcLangLexerBase(ICharStream input, TextWriter output, TextWriter errorOutput)
        : base(input, output, errorOutput)
    {
    }

    public override void Emit(IToken token)
    {
        base.Token = token;
        PendingTokens.AddLast(token);
    }

    private CommonToken MakeToken(int type, string text)
    {
        int stop = CharIndex - 1;
        int start = text.Length == 0 ? stop : stop - text.Length + 1;
        return new CommonToken(Tuple.Create((ITokenSource)this, (ICharStream)InputStream), type, DefaultTokenChannel, start, stop);
    }

    private IToken CreateDedent()
    {
        var dedent = MakeToken(abcLangParser.DEDENT, "");
        dedent.Line = LastToken.Line;
        return dedent;
    }

    public override IToken NextToken()
    {
        if (((ICharStream)InputStream).LA(1) == Eof && Indents.Count != 0)
        {
            for (var node = PendingTokens.First; node != null;)
            {
                var next = node.Next;
                if (node.Value.Type == Eof)
                {
                    PendingTokens.Remove(node);
                }
                node = next;
            }

            Emit(MakeToken(abcLangParser.NEWLINE, "\n"));

            while (Indents.Count != 0)
            {
                Emit(CreateDedent());
                Indents.Pop();
            }

            Emit(MakeToken(abcLangParser.Eof, "<EOF>"));
        }

        var next2 = base.NextToken();
        if (next2.Channel == DefaultTokenChannel)
        {
            LastToken = next2;
        }

        if (PendingTokens.Count == 0)
        {
            return next2;
        }

        var x = PendingTokens.First.Value;
        PendingTokens.RemoveFirst();
        return x;
    }

    private static int GetIndentationCount(string spaces)
    {
        int count = 0;
        foreach (char ch in spaces)
        {
            count += ch == '\t' ? 8 - (count % 8) : 1;
        }
        return count;
    }

    public bool atStartOfInput()
    {
        return Column == 0 && Line == 1;
    }

    public void openBrace()
    {
        Opened++;
    }

    public void closeBrace()
    {
        Opened--;
    }

    public void onNewLine()
    {
        string raw = Text;
        int firstBreak = 0;
        while (firstBreak < raw.Length && raw[firstBreak] != '\r' && raw[firstBreak] != '\n')
        {
            firstBreak++;
        }
        string spacesBefore = raw.Substring(0, firstBreak);
        int afterBreak = firstBreak;
        while (afterBreak < raw.Length && (raw[afterBreak] == '\r' || raw[afterBreak] == '\n'))
        {
            afterBreak++;
        }
        string spaces = raw.Substring(afterBreak);

        int next = ((ICharStream)InputStream).LA(1);
        int nextnext = ((ICharStream)InputStream).LA(2);

        if (Opened > 0 || (nextnext != -1 && (next == '\r' || next == '\n' || next == '\\')))
        {
            // Inside brackets, or on a blank/comment-only line: no
            // NEWLINE/INDENT/DEDENT should be produced.
            Skip();
        }
        else if (atStartOfInput())
        {
            // Leading whitespace before the very first token: not significant.
            Skip();
        }
        else
        {
            Emit(MakeToken(abcLangParser.NEWLINE, spacesBefore));
            int indent = GetIndentationCount(spaces);
            int previous = Indents.Count == 0 ? 0 : Indents.Peek();
            if (indent == previous)
            {
                // no change in indentation level
            }
            else if (indent > previous)
            {
                Indents.Push(indent);
                Emit(MakeToken(abcLangParser.INDENT, spaces));
            }
            else
            {
                while (Indents.Count != 0 && Indents.Peek() > indent)
                {
                    Emit(CreateDedent());
                    Indents.Pop();
                }
            }
        }
    }

    public override void Reset()
    {
        PendingTokens = new LinkedList<IToken>();
        Indents = new Stack<int>();
        Opened = 0;
        LastToken = null;
        base.Reset();
    }
}
