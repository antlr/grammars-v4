// A port of CSharp/CSharpLexerBase.cs. Keep the two in step: change both, in the same way.
// The comments that explain the scanning are in the C# version.

import org.antlr.v4.runtime.*;
import org.antlr.v4.runtime.misc.Pair;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

public abstract class CSharpLexerBase extends Lexer
{
    protected CSharpLexerBase(CharStream input)
    {
        super(input);
        InitPreprocessor();
    }

    // -------------------------------------------------------------------------
    // Strings that rules alone cannot express (see the C# version)
    // -------------------------------------------------------------------------

    private enum Part { Text, Hole, Format }

    private static final class Frame
    {
        int Dollars;
        boolean Verbatim;
        int Quotes;
        boolean MultiLine;
        Part Part = CSharpLexerBase.Part.Text;
        int Depth;
        boolean Raw() { return Quotes > 0; }
    }

    private final Deque<Frame> _frames = new ArrayDeque<>();

    protected void OnInterpolatedStringStart()
    {
        String text = getText();
        Frame frame = new Frame();
        for (int i = 0; i < text.length(); i++)
        {
            char c = text.charAt(i);
            if (c == '$') frame.Dollars++;
            else if (c == '@') frame.Verbatim = true;
            else if (c == '"') frame.Quotes++;
        }
        if (frame.Quotes < 3) frame.Quotes = 0;
        if (frame.Raw()) frame.MultiLine = RestOfLineIsBlank();
        _frames.push(frame);
    }

    protected void OnRawStringStart()
    {
        int quotes = getText().length();
        boolean multiLine = RestOfLineIsBlank();
        while (true)
        {
            int c = _input.LA(1);
            if (c == IntStream.EOF) { Error("Unterminated raw string literal."); return; }
            if (!multiLine && IsNewLine(c)) { Error("Newline in a single-line raw string literal."); return; }
            if (c == '"')
            {
                int n = Run('"');
                if (n >= quotes)
                {
                    if (n > quotes) Error("The raw string literal has more closing quotes than opening quotes.");
                    ConsumeChars(n);
                    if ((_input.LA(1) == 'u' || _input.LA(1) == 'U') && _input.LA(2) == '8') ConsumeChars(2);
                    return;
                }
                ConsumeChars(n);
                continue;
            }
            ConsumeChars(1);
        }
    }

    private boolean RestOfLineIsBlank()
    {
        for (int i = 1; ; i++)
        {
            int c = _input.LA(i);
            if (c == IntStream.EOF || IsNewLine(c)) return true;
            if (c != ' ' && c != '\t' && c != 0x0B && c != '\f') return false;
        }
    }

    private static boolean IsNewLine(int c) { return c == '\r' || c == '\n' || c == 0x85 || c == 0x2028 || c == 0x2029; }

    private int Run(int c)
    {
        int n = 0;
        while (_input.LA(n + 1) == c) n++;
        return n;
    }

    private void ConsumeChars(int n)
    {
        for (int i = 0; i < n; i++) getInterpreter().consume(_input);
    }

    private void Error(String message)
    {
        getErrorListenerDispatch().syntaxError(this, null, getLine(), getCharPositionInLine(), message, null);
    }

    private Token MakeToken(int type, int start, int line, int column)
    {
        return MakeToken(type, start, line, column, Token.DEFAULT_CHANNEL);
    }

    private Token MakeToken(int type, int start, int line, int column, int channel)
    {
        return _factory.create(new Pair<TokenSource, CharStream>(this, _input), type, null, channel,
            start, _input.index() - 1, line, column);
    }

    private Token NextInString(Frame frame)
    {
        switch (frame.Part)
        {
            case Text:
                return ScanText(frame);
            case Format:
                return ScanFormat(frame);
            default:
                break;
        }
        if (frame.Depth > 0) return null;
        int c = _input.LA(1);
        if (c == '}')
        {
            int start = _input.index(), line = getLine(), column = getCharPositionInLine();
            int need = frame.Raw() ? frame.Dollars : 1;
            int n = Run('}');
            if (n < need) Error("The interpolation is closed by too few '}'.");
            ConsumeChars(Math.min(n, need));
            frame.Part = Part.Text;
            return MakeToken(CSharpLexer.INTERPOLATION_CLOSE, start, line, column);
        }
        if (c == ':' && _input.LA(2) != ':')
        {
            int start = _input.index(), line = getLine(), column = getCharPositionInLine();
            ConsumeChars(1);
            frame.Part = Part.Format;
            return MakeToken(CSharpLexer.COLON, start, line, column);
        }
        return null;
    }

    private Token ScanText(Frame frame)
    {
        int start = _input.index(), line = getLine(), column = getCharPositionInLine();
        while (true)
        {
            int c = _input.LA(1);
            boolean empty = _input.index() == start;
            if (c == IntStream.EOF)
            {
                if (!empty) return MakeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                Error("Unterminated interpolated string.");
                _frames.pop();
                return MakeToken(CSharpLexer.INTERPOLATED_STRING_END, start, line, column);
            }
            if (frame.Raw())
            {
                if (c == '"')
                {
                    int n = Run('"');
                    if (n < frame.Quotes) { ConsumeChars(n); continue; }
                    if (!empty) return MakeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                    if (n > frame.Quotes) Error("The raw string literal has more closing quotes than opening quotes.");
                    ConsumeChars(n);
                    _frames.pop();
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
                if (frame.Verbatim && _input.LA(2) == '"') { ConsumeChars(2); continue; }
                if (!empty) return MakeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                ConsumeChars(1);
                _frames.pop();
                return MakeToken(CSharpLexer.INTERPOLATED_STRING_END, start, line, column);
            }
            if (c == '{')
            {
                if (_input.LA(2) == '{') { ConsumeChars(2); continue; }
                if (!empty) return MakeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                ConsumeChars(1);
                frame.Part = Part.Hole;
                frame.Depth = 0;
                return MakeToken(CSharpLexer.INTERPOLATION_OPEN, start, line, column);
            }
            if (c == '}')
            {
                if (_input.LA(2) != '}') Error("A '}' in an interpolated string must be doubled.");
                ConsumeChars(_input.LA(2) == '}' ? 2 : 1);
                continue;
            }
            if (!frame.Verbatim && c == '\\') { ConsumeEscape(); continue; }
            if (!frame.Verbatim && IsNewLine(c)) { Error("Newline in an interpolated string."); return EndAfterError(frame, start, line, column); }
            ConsumeChars(1);
        }
    }

    private Token EndAfterError(Frame frame, int start, int line, int column)
    {
        _frames.pop();
        return MakeToken(_input.index() == start ? CSharpLexer.INTERPOLATED_STRING_END : CSharpLexer.INTERPOLATED_TEXT, start, line, column);
    }

    private Token ScanFormat(Frame frame)
    {
        int start = _input.index(), line = getLine(), column = getCharPositionInLine();
        while (true)
        {
            int c = _input.LA(1);
            if (c == IntStream.EOF || c == '}') break;
            if (!frame.Raw() && !frame.Verbatim && IsNewLine(c)) break;
            if (!frame.Raw() && c == '{') Error("A '{' is not allowed in the format of an interpolation.");
            if (!frame.Raw() && c == '"' && !(frame.Verbatim && _input.LA(2) == '"')) break;
            ConsumeChars(c == '"' && frame.Verbatim && !frame.Raw() ? 2 : 1);
        }
        frame.Part = Part.Hole;
        frame.Depth = 0;
        if (_input.index() == start) return nextToken();
        return MakeToken(CSharpLexer.INTERPOLATION_FORMAT, start, line, column);
    }

    private void ConsumeEscape()
    {
        int c = _input.LA(2);
        if (c < 0x80 && "'\"\\0abefnrtv".indexOf((char)c) >= 0) { ConsumeChars(2); return; }
        if (c == 'x')
        {
            ConsumeChars(2);
            int n = 0;
            while (n < 4 && IsHex(_input.LA(1))) { ConsumeChars(1); n++; }
            if (n == 0) Error("Invalid escape sequence.");
            return;
        }
        if (c == 'u' || c == 'U')
        {
            int want = c == 'u' ? 4 : 8;
            ConsumeChars(2);
            for (int i = 0; i < want; i++)
            {
                if (!IsHex(_input.LA(1))) { Error("Invalid escape sequence."); return; }
                ConsumeChars(1);
            }
            return;
        }
        Error("Invalid escape sequence.");
        ConsumeChars(c == IntStream.EOF ? 1 : 2);
    }

    private static boolean IsHex(int c) { return (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F'); }

    private void TrackDepth(Token token)
    {
        if (_frames.isEmpty()) return;
        Frame frame = _frames.peek();
        if (frame.Part != Part.Hole) return;
        switch (token.getType())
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
    private final Deque<Token>   _pending   = new ArrayDeque<>();
    private final Set<String>    _symbols   = new HashSet<>();
    private final Deque<Boolean> _condition = new ArrayDeque<>();
    private final Deque<Boolean> _taken     = new ArrayDeque<>();

    private List<Token> _expr = new ArrayList<>();
    private int _epos;

    private void InitPreprocessor()
    {
        // --DSYM or --DSYM;SYM2 among the program's arguments (mirrors csc /define:)
        for (String arg : System.getProperty("sun.java.command", "").split(" "))
        {
            if (arg.startsWith("--D"))
            {
                for (String sym : arg.substring(3).split(";"))
                    if (!sym.isEmpty()) _symbols.add(sym);
            }
        }
    }

    private boolean IsActive() { return _condition.isEmpty() || _condition.peek(); }

    @Override
    public Token nextToken()
    {
        if (!_pending.isEmpty()) return _pending.poll();

        if (!_frames.isEmpty())
        {
            Token inString = NextInString(_frames.peek());
            if (inString != null) return inString;
        }

        Token tok = super.nextToken();
        TrackDepth(tok);

        if (tok.getChannel() == CSharpLexer.DIRECTIVE)
        {
            Token skipped = null;
            switch (tok.getType())
            {
                case CSharpLexer.DEFINE: HandleDefine(); break;
                case CSharpLexer.UNDEF:  HandleUndef();  break;
                case CSharpLexer.IF:     skipped = HandleIf();   break;
                case CSharpLexer.ELIF:   skipped = HandleElif(); break;
                case CSharpLexer.ELSE:   skipped = HandleElse(); break;
                case CSharpLexer.ENDIF:  HandleEndif();  break;
            }
            if (skipped != null) _pending.add(skipped);
        }

        return tok;
    }

    private void HandleDefine()
    {
        List<Token> line = CollectLine();
        String sym = SymbolFromLine(line);
        if (IsActive() && sym != null) _symbols.add(sym);
    }

    private void HandleUndef()
    {
        List<Token> line = CollectLine();
        String sym = SymbolFromLine(line);
        if (IsActive() && sym != null) _symbols.remove(sym);
    }

    private Token HandleIf()
    {
        List<Token> line = CollectLine();
        boolean outer = IsActive();
        boolean result = outer && Evaluate(line);
        _condition.push(result);
        _taken.push(result);
        return result ? null : SkipFalseBlock();
    }

    private Token HandleElif()
    {
        List<Token> line = CollectLine();
        boolean alreadyTaken = !_taken.isEmpty() ? _taken.pop() : false;
        if (!_condition.isEmpty()) _condition.pop();
        boolean outer = IsActive();
        boolean result = !alreadyTaken && outer && Evaluate(line);
        _condition.push(result);
        _taken.push(alreadyTaken || result);
        return result ? null : SkipFalseBlock();
    }

    private Token HandleElse()
    {
        CollectLine();
        boolean alreadyTaken = !_taken.isEmpty() ? _taken.pop() : false;
        if (!_condition.isEmpty()) _condition.pop();
        boolean outer = IsActive();
        boolean result = !alreadyTaken && outer;
        _condition.push(result);
        _taken.push(true);
        return result ? null : SkipFalseBlock();
    }

    private void HandleEndif()
    {
        CollectLine();
        if (!_condition.isEmpty()) _condition.pop();
        if (!_taken.isEmpty())     _taken.pop();
    }

    private List<Token> CollectLine()
    {
        List<Token> tokens = new ArrayList<>();
        Token t;
        do
        {
            t = super.nextToken();
            if (t.getChannel() != Lexer.HIDDEN && t.getChannel() != CSharpLexer.COMMENTS_CHANNEL)
                tokens.add(t);
        }
        while (t.getType() != CSharpLexer.DIRECTIVE_NEW_LINE && t.getType() != Token.EOF);
        return tokens;
    }

    private static String SymbolFromLine(List<Token> line)
    {
        for (Token t : line)
            if (t.getType() == CSharpLexer.CONDITIONAL_SYMBOL) return t.getText();
        return null;
    }

    private Token SkipFalseBlock()
    {
        int depth = 1;
        boolean atLineStart = true;
        int start = _input.index();
        int startLine = getLine();
        int startColumn = getCharPositionInLine();

        while (true)
        {
            int c = _input.LA(1);
            if (c == IntStream.EOF) break;

            if (IsNewLine(c))
            {
                ConsumeChars(c == '\r' && _input.LA(2) == '\n' ? 2 : 1);
                atLineStart = true;
                continue;
            }

            if (atLineStart && (c == ' ' || c == '\t'))
            {
                ConsumeChars(1);
                continue;
            }

            if (atLineStart && c == '#')
            {
                String kw = PeekKeyword();
                if (kw.equals("if"))
                {
                    depth++;
                }
                else if (kw.equals("endif"))
                {
                    if (--depth == 0)
                        break;
                }
                else if ((kw.equals("else") || kw.equals("elif")) && depth == 1)
                {
                    break;
                }
            }

            atLineStart = false;
            ConsumeChars(1);
        }

        return MakeToken(CSharpLexer.SKIPPED_SECTION, start, startLine, startColumn, Lexer.HIDDEN);
    }

    private String PeekKeyword()
    {
        int i = 2;
        while (_input.LA(i) == ' ' || _input.LA(i) == '\t') i++;
        StringBuilder sb = new StringBuilder();
        int c;
        while ((c = _input.LA(i)) != -1 && ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')))
        {
            sb.append((char)c);
            i++;
        }
        return sb.toString();
    }

    private boolean Evaluate(List<Token> tokens)
    {
        _expr = tokens;
        _epos = 0;
        return ParseOr();
    }

    private int PeekType()
    {
        if (_epos < _expr.size())
        {
            int t = _expr.get(_epos).getType();
            if (t != CSharpLexer.DIRECTIVE_NEW_LINE && t != Token.EOF) return t;
        }
        return -1;
    }

    private Token EConsume() { return _expr.get(_epos++); }

    private boolean ParseOr()
    {
        boolean v = ParseAnd();
        while (PeekType() == CSharpLexer.OP_OR)  { EConsume(); v = ParseAnd() || v; }
        return v;
    }

    private boolean ParseAnd()
    {
        boolean v = ParseEq();
        while (PeekType() == CSharpLexer.OP_AND) { EConsume(); v = ParseEq() && v; }
        return v;
    }

    private boolean ParseEq()
    {
        boolean v = ParseUnary();
        if      (PeekType() == CSharpLexer.OP_EQ) { EConsume(); return v == ParseUnary(); }
        else if (PeekType() == CSharpLexer.OP_NE) { EConsume(); return v != ParseUnary(); }
        return v;
    }

    private boolean ParseUnary()
    {
        if (PeekType() == CSharpLexer.BANG) { EConsume(); return !ParseUnary(); }
        return ParsePrimary();
    }

    private boolean ParsePrimary()
    {
        int t = PeekType();
        if (t == CSharpLexer.TRUE)               { EConsume(); return true; }
        if (t == CSharpLexer.FALSE)              { EConsume(); return false; }
        if (t == CSharpLexer.CONDITIONAL_SYMBOL) { return _symbols.contains(EConsume().getText()); }
        if (t == CSharpLexer.OPEN_PARENS)
        {
            EConsume();
            boolean v = ParseOr();
            if (PeekType() == CSharpLexer.CLOSE_PARENS) EConsume();
            return v;
        }
        return false;
    }
}
