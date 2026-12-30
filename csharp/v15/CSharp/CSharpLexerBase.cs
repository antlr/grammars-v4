using Antlr4.Runtime;
using System;
using System.Collections.Generic;
using System.IO;
using System.Text;

public abstract class CSharpLexerBase : Lexer
{
    public CSharpLexerBase(ICharStream input)
        : base(input) { InitPreprocessor(); }

    public CSharpLexerBase(ICharStream input, TextWriter output, TextWriter errorOutput)
        : base(input, output, errorOutput) { InitPreprocessor(); }

    // -------------------------------------------------------------------------
    // Strings that rules alone cannot express
    //
    // Interpolated strings ($"...", $@"...", @$"...", $"""...""", $$"""...""") and raw
    // string literals ("""...""") are scanned here, the way Roslyn's lexer does:
    //
    // - The lexer rule INTERPOLATED_STRING_START matches the opening ('$' characters,
    //   '@', quotes) and pushes a frame. While a frame is on top, NextToken produces
    //   INTERPOLATED_TEXT tokens for the text between holes, INTERPOLATION_OPEN for the
    //   brace(s) that open a hole, and INTERPOLATED_STRING_END for the closing quote(s).
    // - Inside a hole the ordinary rules apply. The frame counts (), [] and {} so that
    //   a ':' or '}' only ends the hole at depth 0 (a ':' followed by ':' is '::').
    //   A ':' at depth 0 starts the format, which is INTERPOLATION_FORMAT up to the
    //   '}'. The '}' (or, in a raw string, as many '}' as there are '$') is
    //   INTERPOLATION_CLOSE.
    // - A raw string has as many '$' as braces needed to open a hole: with $$, "{" is
    //   text and "{{" opens a hole; in a run of more braces the extra ones are text.
    // - RAW_STRING ("""...""") is matched up to the opening quotes by the lexer rule;
    //   OnRawStringStart consumes the rest, so the token covers the whole literal.
    //
    // Errors (an unterminated string, a lone '}' in a non-raw string, a bad escape,
    // a newline in a regular string) are reported to the error listeners.
    // -------------------------------------------------------------------------

    private enum Part { Text, Hole, Format }

    private sealed class Frame
    {
        public int Dollars;     // number of '$'
        public bool Verbatim;   // $@"..." or @$"..."
        public int Quotes;      // number of quotes of a raw string; 0 if not raw
        public bool MultiLine;  // raw string whose opening quotes end the line
        public Part Part = Part.Text;
        public int Depth;       // nesting of (), [] and {} inside the current hole
        public bool Raw => Quotes > 0;
    }

    private readonly Stack<Frame> _frames = new Stack<Frame>();

    protected void OnInterpolatedStringStart()
    {
        var text = Text;
        var frame = new Frame();
        foreach (var c in text)
        {
            if (c == '$') frame.Dollars++;
            else if (c == '@') frame.Verbatim = true;
            else if (c == '"') frame.Quotes++;
        }
        if (frame.Quotes < 3) frame.Quotes = 0;
        if (frame.Raw) frame.MultiLine = RestOfLineIsBlank();
        _frames.Push(frame);
    }

    protected void OnRawStringStart()
    {
        int quotes = Text.Length;
        bool multiLine = RestOfLineIsBlank();
        while (true)
        {
            int c = InputStream.LA(1);
            if (c == IntStreamConstants.EOF) { Error("Unterminated raw string literal."); return; }
            if (!multiLine && IsNewLine(c)) { Error("Newline in a single-line raw string literal."); return; }
            if (c == '"')
            {
                int n = Run('"');
                if (n >= quotes)
                {
                    if (n > quotes) Error("The raw string literal has more closing quotes than opening quotes.");
                    ConsumeChars(n);
                    if ((InputStream.LA(1) == 'u' || InputStream.LA(1) == 'U') && InputStream.LA(2) == '8') ConsumeChars(2);
                    return;
                }
                ConsumeChars(n);
                continue;
            }
            ConsumeChars(1);
        }
    }

    private bool RestOfLineIsBlank()
    {
        for (int i = 1; ; i++)
        {
            int c = InputStream.LA(i);
            if (c == IntStreamConstants.EOF || IsNewLine(c)) return true;
            if (c != ' ' && c != '\t' && c != '\v' && c != '\f') return false;
        }
    }

    private static bool IsNewLine(int c) => c == '\r' || c == '\n' || c == 0x85 || c == 0x2028 || c == 0x2029;

    private int Run(int c)
    {
        int n = 0;
        while (InputStream.LA(n + 1) == c) n++;
        return n;
    }

    private void ConsumeChars(int n)
    {
        for (int i = 0; i < n; i++) Interpreter.Consume((ICharStream)InputStream);
    }

    private void Error(string message)
    {
        ErrorListenerDispatch.SyntaxError(ErrorOutput, this, 0, Line, Column, message, null);
    }

    // Tokens are made through the token factory, which every ANTLR runtime has in the same shape.
    private IToken MakeToken(int type, int start, int line, int column, int channel = TokenConstants.DefaultChannel)
    {
        return TokenFactory.Create(Tuple.Create((ITokenSource)this, (ICharStream)InputStream), type, null, channel,
            start, InputStream.Index - 1, line, column);
    }

    // Called by NextToken while a frame is on top. Returns null when the ordinary rules
    // should produce the next token (inside a hole).
    private IToken NextInString(Frame frame)
    {
        switch (frame.Part)
        {
            case Part.Text:
                return ScanText(frame);
            case Part.Format:
                return ScanFormat(frame);
        }
        if (frame.Depth > 0) return null;
        int c = InputStream.LA(1);
        if (c == '}')
        {
            int start = InputStream.Index, line = Line, column = Column;
            int need = frame.Raw ? frame.Dollars : 1;
            int n = Run('}');
            if (n < need) Error("The interpolation is closed by too few '}'.");
            ConsumeChars(Math.Min(n, need));
            frame.Part = Part.Text;
            return MakeToken(CSharpLexer.INTERPOLATION_CLOSE, start, line, column);
        }
        if (c == ':' && InputStream.LA(2) != ':')
        {
            int start = InputStream.Index, line = Line, column = Column;
            ConsumeChars(1);
            frame.Part = Part.Format;
            return MakeToken(CSharpLexer.COLON, start, line, column);
        }
        return null;
    }

    private IToken ScanText(Frame frame)
    {
        int start = InputStream.Index, line = Line, column = Column;
        while (true)
        {
            int c = InputStream.LA(1);
            bool empty = InputStream.Index == start;
            if (c == IntStreamConstants.EOF)
            {
                if (!empty) return MakeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                Error("Unterminated interpolated string.");
                _frames.Pop();
                return MakeToken(CSharpLexer.INTERPOLATED_STRING_END, start, line, column);
            }
            if (frame.Raw)
            {
                if (c == '"')
                {
                    int n = Run('"');
                    if (n < frame.Quotes) { ConsumeChars(n); continue; }
                    if (!empty) return MakeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                    if (n > frame.Quotes) Error("The raw string literal has more closing quotes than opening quotes.");
                    ConsumeChars(n);
                    _frames.Pop();
                    return MakeToken(CSharpLexer.INTERPOLATED_STRING_END, start, line, column);
                }
                if (c == '{')
                {
                    int n = Run('{');
                    if (n < frame.Dollars) { ConsumeChars(n); continue; }
                    if (n - frame.Dollars >= frame.Dollars) Error("Too many '{' for the number of '$' in the raw string literal.");
                    if (n > frame.Dollars) { ConsumeChars(n - frame.Dollars); continue; }
                    if (!empty) return MakeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                    ConsumeChars(n);
                    frame.Part = Part.Hole;
                    frame.Depth = 0;
                    return MakeToken(CSharpLexer.INTERPOLATION_OPEN, start, line, column);
                }
                if (c == '}')
                {
                    int n = Run('}');
                    if (n >= frame.Dollars) Error("Too many '}' for the number of '$' in the raw string literal.");
                    ConsumeChars(n);
                    continue;
                }
                if (!frame.MultiLine && IsNewLine(c)) { Error("Newline in a single-line raw string literal."); return EndAfterError(frame, start, line, column); }
                ConsumeChars(1);
                continue;
            }
            if (c == '"')
            {
                if (frame.Verbatim && InputStream.LA(2) == '"') { ConsumeChars(2); continue; }
                if (!empty) return MakeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                ConsumeChars(1);
                _frames.Pop();
                return MakeToken(CSharpLexer.INTERPOLATED_STRING_END, start, line, column);
            }
            if (c == '{')
            {
                if (InputStream.LA(2) == '{') { ConsumeChars(2); continue; }
                if (!empty) return MakeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                ConsumeChars(1);
                frame.Part = Part.Hole;
                frame.Depth = 0;
                return MakeToken(CSharpLexer.INTERPOLATION_OPEN, start, line, column);
            }
            if (c == '}')
            {
                if (InputStream.LA(2) != '}') Error("A '}' in an interpolated string must be doubled.");
                ConsumeChars(InputStream.LA(2) == '}' ? 2 : 1);
                continue;
            }
            if (!frame.Verbatim && c == '\\') { ConsumeEscape(); continue; }
            if (!frame.Verbatim && IsNewLine(c)) { Error("Newline in an interpolated string."); return EndAfterError(frame, start, line, column); }
            ConsumeChars(1);
        }
    }

    // After an error that ends the string, return what was read and drop the frame.
    private IToken EndAfterError(Frame frame, int start, int line, int column)
    {
        _frames.Pop();
        return MakeToken(InputStream.Index == start ? CSharpLexer.INTERPOLATED_STRING_END : CSharpLexer.INTERPOLATED_TEXT, start, line, column);
    }

    private IToken ScanFormat(Frame frame)
    {
        int start = InputStream.Index, line = Line, column = Column;
        while (true)
        {
            int c = InputStream.LA(1);
            if (c == IntStreamConstants.EOF || c == '}') break;
            if (!frame.Raw && !frame.Verbatim && IsNewLine(c)) break;
            if (!frame.Raw && c == '{') Error("A '{' is not allowed in the format of an interpolation.");
            if (!frame.Raw && c == '"' && !(frame.Verbatim && InputStream.LA(2) == '"')) break;
            ConsumeChars(c == '"' && frame.Verbatim && !frame.Raw ? 2 : 1);
        }
        frame.Part = Part.Hole;
        frame.Depth = 0;
        if (InputStream.Index == start) return NextToken();
        return MakeToken(CSharpLexer.INTERPOLATION_FORMAT, start, line, column);
    }

    // An escape sequence in a regular (non-verbatim, non-raw) interpolated string.
    private void ConsumeEscape()
    {
        int c = InputStream.LA(2);
        if (c < 0x80 && "'\"\\0abefnrtv".IndexOf((char)c) >= 0) { ConsumeChars(2); return; }
        if (c == 'x')
        {
            ConsumeChars(2);
            int n = 0;
            while (n < 4 && IsHex(InputStream.LA(1))) { ConsumeChars(1); n++; }
            if (n == 0) Error("Invalid escape sequence.");
            return;
        }
        if (c == 'u' || c == 'U')
        {
            int want = c == 'u' ? 4 : 8;
            ConsumeChars(2);
            for (int i = 0; i < want; i++)
            {
                if (!IsHex(InputStream.LA(1))) { Error("Invalid escape sequence."); return; }
                ConsumeChars(1);
            }
            return;
        }
        Error("Invalid escape sequence.");
        ConsumeChars(c == IntStreamConstants.EOF ? 1 : 2);
    }

    private static bool IsHex(int c) => (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F');

    // Inside a hole, keep the nesting of brackets so that ':' and '}' only end the hole at depth 0.
    private void TrackDepth(IToken token)
    {
        if (_frames.Count == 0) return;
        var frame = _frames.Peek();
        if (frame.Part != Part.Hole) return;
        switch (token.Type)
        {
            case CSharpLexer.OPEN_PARENS:
            case CSharpLexer.OPEN_BRACKET:
            case CSharpLexer.OPEN_BRACE:
                frame.Depth++;
                break;
            case CSharpLexer.CLOSE_PARENS:
            case CSharpLexer.CLOSE_BRACKET:
            case CSharpLexer.CLOSE_BRACE:
                if (frame.Depth > 0) frame.Depth--;
                break;
        }
    }

    // -------------------------------------------------------------------------
    // Preprocessor state
    // -------------------------------------------------------------------------
    private readonly Queue<IToken>   _pending   = new Queue<IToken>();
    private readonly HashSet<string> _symbols   = new HashSet<string>(StringComparer.Ordinal);
    private readonly Stack<bool>     _condition = new Stack<bool>(); // is current section active?
    private readonly Stack<bool>     _taken     = new Stack<bool>(); // was any branch taken at this level?

    // Expression evaluator cursor (reused per Evaluate call)
    private IList<IToken> _expr = Array.Empty<IToken>();
    private int           _epos;

    private void InitPreprocessor()
    {
        // Pre-populate from --DSYM or --DSYM;SYM2 command-line arguments (mirrors csc /define:)
        foreach (var arg in Environment.GetCommandLineArgs())
        {
            if (arg.StartsWith("--D", StringComparison.Ordinal))
            {
                foreach (var sym in arg.Substring(3).Split(';'))
                    if (sym.Length > 0) _symbols.Add(sym);
            }
        }
    }

    private bool IsActive() => _condition.Count == 0 || _condition.Peek();

    // -------------------------------------------------------------------------
    // NextToken override — scans the text of strings, intercepts DIRECTIVE-channel tokens
    // -------------------------------------------------------------------------
    public override IToken NextToken()
    {
        if (_pending.Count > 0) return _pending.Dequeue();

        if (_frames.Count > 0)
        {
            IToken inString = NextInString(_frames.Peek());
            if (inString != null) return inString;
        }

        IToken tok = base.NextToken();
        TrackDepth(tok);

        if (tok.Channel == CSharpLexer.DIRECTIVE)
        {
            IToken skipped = null;
            switch (tok.Type)
            {
                case CSharpLexer.DEFINE: HandleDefine(); break;
                case CSharpLexer.UNDEF:  HandleUndef();  break;
                case CSharpLexer.IF:     skipped = HandleIf();   break;
                case CSharpLexer.ELIF:   skipped = HandleElif(); break;
                case CSharpLexer.ELSE:   skipped = HandleElse(); break;
                case CSharpLexer.ENDIF:  HandleEndif();  break;
            }
            if (skipped != null) _pending.Enqueue(skipped);
        }

        return tok;
    }

    // -------------------------------------------------------------------------
    // Directive handlers
    // -------------------------------------------------------------------------
    private void HandleDefine()
    {
        var line = CollectLine();
        string sym = SymbolFromLine(line);
        if (IsActive() && sym != null) _symbols.Add(sym);
    }

    private void HandleUndef()
    {
        var line = CollectLine();
        string sym = SymbolFromLine(line);
        if (IsActive() && sym != null) _symbols.Remove(sym);
    }

    private IToken HandleIf()
    {
        var line = CollectLine();
        bool outer = IsActive();
        bool result = outer && Evaluate(line);
        _condition.Push(result);
        _taken.Push(result);
        return result ? null : SkipFalseBlock();
    }

    private IToken HandleElif()
    {
        var line = CollectLine();
        bool alreadyTaken = _taken.Count > 0 ? _taken.Pop() : false;
        if (_condition.Count > 0) _condition.Pop();
        bool outer = IsActive();
        bool result = !alreadyTaken && outer && Evaluate(line);
        _condition.Push(result);
        _taken.Push(alreadyTaken || result);
        return result ? null : SkipFalseBlock();
    }

    private IToken HandleElse()
    {
        CollectLine(); // consume trailing whitespace / newline; no expression
        bool alreadyTaken = _taken.Count > 0 ? _taken.Pop() : false;
        if (_condition.Count > 0) _condition.Pop();
        bool outer = IsActive();
        bool result = !alreadyTaken && outer;
        _condition.Push(result);
        _taken.Push(true); // #else is always the final branch at this level
        return result ? null : SkipFalseBlock();
    }

    private void HandleEndif()
    {
        CollectLine(); // consume trailing whitespace / newline
        if (_condition.Count > 0) _condition.Pop();
        if (_taken.Count > 0)    _taken.Pop();
    }

    // -------------------------------------------------------------------------
    // CollectLine — drain DIRECTIVE_MODE tokens up to and including DIRECTIVE_NEW_LINE
    // -------------------------------------------------------------------------
    private IList<IToken> CollectLine()
    {
        var tokens = new List<IToken>();
        IToken t;
        do
        {
            t = base.NextToken();
            // Drop hidden-channel whitespace (DIRECTIVE_WHITESPACES) and comments
            if (t.Channel != Lexer.Hidden && t.Channel != CSharpLexer.COMMENTS_CHANNEL)
                tokens.Add(t);
        }
        while (t.Type != CSharpLexer.DIRECTIVE_NEW_LINE && t.Type != TokenConstants.EOF);
        return tokens;
    }

    private static string SymbolFromLine(IList<IToken> line)
    {
        foreach (var t in line)
            if (t.Type == CSharpLexer.CONDITIONAL_SYMBOL) return t.Text;
        return null;
    }

    // -------------------------------------------------------------------------
    // SkipFalseBlock — scan char stream, return SKIPPED_SECTION on HIDDEN channel
    // -------------------------------------------------------------------------
    // The characters are consumed through the lexer (ConsumeChars), so that the line and column of the
    // tokens after the section stay right, and the token's text comes from the stream.
    private IToken SkipFalseBlock()
    {
        var stream     = (ICharStream)InputStream;
        int depth      = 1;   // nesting depth; we start inside the false #if (depth 1)
        bool atLineStart = true;
        int start      = stream.Index;
        int startLine  = Line;
        int startColumn = Column;

        while (true)
        {
            int c = stream.LA(1);
            if (c == IntStreamConstants.EOF) break;

            // Newline — reset line-start flag
            if (IsNewLine(c))
            {
                ConsumeChars(c == '\r' && stream.LA(2) == '\n' ? 2 : 1); // \r\n is one newline
                atLineStart = true;
                continue;
            }

            // Leading whitespace on a fresh line — keep atLineStart true
            if (atLineStart && (c == ' ' || c == '\t'))
            {
                ConsumeChars(1);
                continue;
            }

            // Potential preprocessor directive
            if (atLineStart && c == '#')
            {
                string kw = PeekKeyword(stream);
                if (kw == "if")
                {
                    depth++;
                }
                else if (kw == "endif")
                {
                    if (--depth == 0)
                        break; // leave '#' in stream; HandleEndif pops the stacks
                }
                else if ((kw == "else" || kw == "elif") && depth == 1)
                {
                    break; // leave '#' in stream; HandleElse/HandleElif will handle
                }
                // else: nested #else/#elif inside a deeper #if — consume normally
            }

            atLineStart = false;
            ConsumeChars(1);
        }

        return MakeToken(CSharpLexer.SKIPPED_SECTION, start, startLine, startColumn, Lexer.Hidden);
    }

    // Peek at the directive keyword after '#' at LA(1) without consuming.
    private static string PeekKeyword(ICharStream stream)
    {
        int i = 2; // LA(1) is '#'
        while (stream.LA(i) == ' ' || stream.LA(i) == '\t') i++;
        var sb = new StringBuilder();
        int c;
        while ((c = stream.LA(i)) != -1 && ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')))
        {
            sb.Append((char)c);
            i++;
        }
        return sb.ToString();
    }

    // -------------------------------------------------------------------------
    // Recursive-descent expression evaluator over DIRECTIVE_MODE token list
    // -------------------------------------------------------------------------
    private bool Evaluate(IList<IToken> tokens)
    {
        _expr = tokens;
        _epos = 0;
        return ParseOr();
    }

    private int PeekType()
    {
        if (_epos < _expr.Count)
        {
            int t = _expr[_epos].Type;
            if (t != CSharpLexer.DIRECTIVE_NEW_LINE && t != TokenConstants.EOF) return t;
        }
        return -1;
    }

    private IToken EConsume() => _expr[_epos++];

    private bool ParseOr()
    {
        bool v = ParseAnd();
        while (PeekType() == CSharpLexer.OP_OR)  { EConsume(); v = ParseAnd() || v; }
        return v;
    }

    private bool ParseAnd()
    {
        bool v = ParseEq();
        while (PeekType() == CSharpLexer.OP_AND) { EConsume(); v = ParseEq() && v; }
        return v;
    }

    private bool ParseEq()
    {
        bool v = ParseUnary();
        if      (PeekType() == CSharpLexer.OP_EQ) { EConsume(); return v == ParseUnary(); }
        else if (PeekType() == CSharpLexer.OP_NE) { EConsume(); return v != ParseUnary(); }
        return v;
    }

    private bool ParseUnary()
    {
        if (PeekType() == CSharpLexer.BANG) { EConsume(); return !ParseUnary(); }
        return ParsePrimary();
    }

    private bool ParsePrimary()
    {
        int t = PeekType();
        if (t == CSharpLexer.TRUE)               { EConsume(); return true; }
        if (t == CSharpLexer.FALSE)              { EConsume(); return false; }
        if (t == CSharpLexer.CONDITIONAL_SYMBOL) { return _symbols.Contains(EConsume().Text); }
        if (t == CSharpLexer.OPEN_PARENS)
        {
            EConsume();
            bool v = ParseOr();
            if (PeekType() == CSharpLexer.CLOSE_PARENS) EConsume();
            return v;
        }
        return false; // malformed expression
    }
}
