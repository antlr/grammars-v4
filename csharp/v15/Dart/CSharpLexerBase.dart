// A port of CSharp/CSharpLexerBase.cs. Keep the two in step: change both, in the same way.
// The comments that explain the scanning are in the C# version.

import 'dart:io';
import 'dart:math';
import 'package:antlr4/antlr4.dart';
import 'CSharpLexer.dart';

const _TEXT = 0, _HOLE = 1, _FORMAT = 2;

class _Frame {
    int dollars = 0;
    bool verbatim = false;
    int quotes = 0;
    bool multiLine = false;
    int part = _TEXT;
    int depth = 0;
    bool get raw => quotes > 0;
}

bool _isNewLine(int c) {
    return c == 0x0D || c == 0x0A || c == 0x85 || c == 0x2028 || c == 0x2029;
}

bool _isHex(int c) {
    return (c >= 0x30 && c <= 0x39) || (c >= 0x61 && c <= 0x66) || (c >= 0x41 && c <= 0x46);
}

final _ESCAPES = "'\"\\0abefnrtv".codeUnits.toSet();

abstract class CSharpLexerBase extends Lexer {
    final List<_Frame> _frames = [];

    // Preprocessor state
    final List<Token> _pending = [];
    final Set<String> _symbols = {};
    final List<bool> _condition = [];
    final List<bool> _taken = [];
    List<Token> _expr = [];
    var _epos = 0;

    CSharpLexerBase(CharStream input) : super(input) {
        // --DSYM or --DSYM;SYM2 among the program's arguments (mirrors csc /define:)
        for (final arg in Platform.executableArguments) {
            if (arg.startsWith("--D")) {
                for (final sym in arg.substring(3).split(";")) {
                    if (sym.length > 0) this._symbols.add(sym);
                }
            }
        }
    }

    // -------------------------------------------------------------------------
    // Strings that rules alone cannot express (see the C# version)
    // -------------------------------------------------------------------------

    void OnInterpolatedStringStart() {
        final frame = new _Frame();
        for (final c in this.text.split('')) {
            if (c == "\$") frame.dollars++;
            else if (c == "@") frame.verbatim = true;
            else if (c == '"') frame.quotes++;
        }
        if (frame.quotes < 3) frame.quotes = 0;
        if (frame.raw) frame.multiLine = this._restOfLineIsBlank();
        this._frames.add(frame);
    }

    void OnRawStringStart() {
        final quotes = this.text.length;
        final multiLine = this._restOfLineIsBlank();
        final input = this.inputStream;
        while (true) {
            final c = input.LA(1)!;
            if (c == Token.EOF) { this._error("Unterminated raw string literal."); return; }
            if (!multiLine && _isNewLine(c)) { this._error("Newline in a single-line raw string literal."); return; }
            if (c == 0x22) {
                final n = this._run(0x22);
                if (n >= quotes) {
                    if (n > quotes) this._error("The raw string literal has more closing quotes than opening quotes.");
                    this._consumeChars(n);
                    if ((input.LA(1)! == 0x75 || input.LA(1)! == 0x55) && input.LA(2)! == 0x38) this._consumeChars(2);
                    return;
                }
                this._consumeChars(n);
                continue;
            }
            this._consumeChars(1);
        }
    }

    bool _restOfLineIsBlank() {
        for (var i = 1; ; i++) {
            final c = this.inputStream.LA(i)!;
            if (c == Token.EOF || _isNewLine(c)) return true;
            if (c != 0x20 && c != 0x09 && c != 0x0B && c != 0x0C) return false;
        }
    }

    int _run(int c) {
        var n = 0;
        while (this.inputStream.LA(n + 1)! == c) n++;
        return n;
    }

    void _consumeChars(int n) {
        for (var i = 0; i < n; i++) this.interpreter!.consume(this.inputStream);
    }

    void _error(String message) {
        this.errorListenerDispatch.syntaxError(this, null, this.line, this.charPositionInLine, message, null);
    }

    Token _makeToken(int type, int start, int line, int column, [int channel = Token.DEFAULT_CHANNEL]) {
        return this.tokenFactory.create(type, null, Pair(this, this.inputStream), channel, start, this.inputStream.index - 1, line, column);
    }

    Token? _nextInString(_Frame frame) {
        if (frame.part == _TEXT) return this._scanText(frame);
        if (frame.part == _FORMAT) return this._scanFormat(frame);
        if (frame.depth > 0) return null;
        final input = this.inputStream;
        final c = input.LA(1)!;
        if (c == 0x7D) {
            final start = input.index, line = this.line, column = this.charPositionInLine;
            final need = frame.raw ? frame.dollars : 1;
            final n = this._run(0x7D);
            if (n < need) this._error("The interpolation is closed by too few '}'.");
            this._consumeChars(min(n, need));
            frame.part = _TEXT;
            return this._makeToken(CSharpLexer.TOKEN_INTERPOLATION_CLOSE, start, line, column);
        }
        if (c == 0x3A && input.LA(2)! != 0x3A) {
            final start = input.index, line = this.line, column = this.charPositionInLine;
            this._consumeChars(1);
            frame.part = _FORMAT;
            return this._makeToken(CSharpLexer.TOKEN_COLON, start, line, column);
        }
        return null;
    }

    Token _scanText(_Frame frame) {
        final input = this.inputStream;
        final start = input.index, line = this.line, column = this.charPositionInLine;
        while (true) {
            final c = input.LA(1)!;
            final empty = input.index == start;
            if (c == Token.EOF) {
                if (!empty) return this._makeToken(CSharpLexer.TOKEN_INTERPOLATED_TEXT, start, line, column);
                this._error("Unterminated interpolated string.");
                this._frames.removeLast();
                return this._makeToken(CSharpLexer.TOKEN_INTERPOLATED_STRING_END, start, line, column);
            }
            if (frame.raw) {
                if (c == 0x22) {
                    final n = this._run(0x22);
                    if (n < frame.quotes) { this._consumeChars(n); continue; }
                    if (!empty) return this._makeToken(CSharpLexer.TOKEN_INTERPOLATED_TEXT, start, line, column);
                    if (n > frame.quotes) this._error("The raw string literal has more closing quotes than opening quotes.");
                    this._consumeChars(n);
                    this._frames.removeLast();
                    return this._makeToken(CSharpLexer.TOKEN_INTERPOLATED_STRING_END, start, line, column);
                }
                if (c == 0x7B) {
                    final n = this._run(0x7B);
                    if (n < frame.dollars) { this._consumeChars(n); continue; }
                    if (n - frame.dollars >= frame.dollars) this._error("Too many '{' for the number of '\$' in the raw string literal.");
                    if (n > frame.dollars) { this._consumeChars(n - frame.dollars); continue; }
                    if (!empty) return this._makeToken(CSharpLexer.TOKEN_INTERPOLATED_TEXT, start, line, column);
                    this._consumeChars(n);
                    frame.part = _HOLE;
                    frame.depth = 0;
                    return this._makeToken(CSharpLexer.TOKEN_INTERPOLATION_OPEN, start, line, column);
                }
                if (c == 0x7D) {
                    final n = this._run(0x7D);
                    if (n >= frame.dollars) this._error("Too many '}' for the number of '\$' in the raw string literal.");
                    this._consumeChars(n);
                    continue;
                }
                if (!frame.multiLine && _isNewLine(c)) {
                    this._error("Newline in a single-line raw string literal.");
                    return this._endAfterError(start, line, column);
                }
                this._consumeChars(1);
                continue;
            }
            if (c == 0x22) {
                if (frame.verbatim && input.LA(2)! == 0x22) { this._consumeChars(2); continue; }
                if (!empty) return this._makeToken(CSharpLexer.TOKEN_INTERPOLATED_TEXT, start, line, column);
                this._consumeChars(1);
                this._frames.removeLast();
                return this._makeToken(CSharpLexer.TOKEN_INTERPOLATED_STRING_END, start, line, column);
            }
            if (c == 0x7B) {
                if (input.LA(2)! == 0x7B) { this._consumeChars(2); continue; }
                if (!empty) return this._makeToken(CSharpLexer.TOKEN_INTERPOLATED_TEXT, start, line, column);
                this._consumeChars(1);
                frame.part = _HOLE;
                frame.depth = 0;
                return this._makeToken(CSharpLexer.TOKEN_INTERPOLATION_OPEN, start, line, column);
            }
            if (c == 0x7D) {
                if (input.LA(2)! != 0x7D) this._error("A '}' in an interpolated string must be doubled.");
                this._consumeChars(input.LA(2)! == 0x7D ? 2 : 1);
                continue;
            }
            if (!frame.verbatim && c == 0x5C) { this._consumeEscape(); continue; }
            if (!frame.verbatim && _isNewLine(c)) {
                this._error("Newline in an interpolated string.");
                return this._endAfterError(start, line, column);
            }
            this._consumeChars(1);
        }
    }

    Token _endAfterError(int start, int line, int column) {
        this._frames.removeLast();
        return this._makeToken(this.inputStream.index == start ? CSharpLexer.TOKEN_INTERPOLATED_STRING_END : CSharpLexer.TOKEN_INTERPOLATED_TEXT, start, line, column);
    }

    Token _scanFormat(_Frame frame) {
        final input = this.inputStream;
        final start = input.index, line = this.line, column = this.charPositionInLine;
        while (true) {
            final c = input.LA(1)!;
            if (c == Token.EOF || c == 0x7D) break;
            if (!frame.raw && !frame.verbatim && _isNewLine(c)) break;
            if (!frame.raw && c == 0x7B) this._error("A '{' is not allowed in the format of an interpolation.");
            if (!frame.raw && c == 0x22 && !(frame.verbatim && input.LA(2)! == 0x22)) break;
            this._consumeChars(c == 0x22 && frame.verbatim && !frame.raw ? 2 : 1);
        }
        frame.part = _HOLE;
        frame.depth = 0;
        if (input.index == start) return this.nextToken();
        return this._makeToken(CSharpLexer.TOKEN_INTERPOLATION_FORMAT, start, line, column);
    }

    void _consumeEscape() {
        final input = this.inputStream;
        final c = input.LA(2)!;
        if (_ESCAPES.contains(c)) { this._consumeChars(2); return; }
        if (c == 0x78) {
            this._consumeChars(2);
            var n = 0;
            while (n < 4 && _isHex(input.LA(1)!)) { this._consumeChars(1); n++; }
            if (n == 0) this._error("Invalid escape sequence.");
            return;
        }
        if (c == 0x75 || c == 0x55) {
            final want = c == 0x75 ? 4 : 8;
            this._consumeChars(2);
            for (var i = 0; i < want; i++) {
                if (!_isHex(input.LA(1)!)) { this._error("Invalid escape sequence."); return; }
                this._consumeChars(1);
            }
            return;
        }
        this._error("Invalid escape sequence.");
        this._consumeChars(c == Token.EOF ? 1 : 2);
    }

    void _trackDepth(Token token) {
        if (this._frames.length == 0) return;
        final frame = this._frames[this._frames.length - 1];
        if (frame.part != _HOLE) return;
        switch (token.type) {
            case CSharpLexer.TOKEN_OPEN_PARENS:
            case CSharpLexer.TOKEN_OPEN_BRACKET:
            case CSharpLexer.TOKEN_OPEN_BRACE:
                frame.depth++;
                break;
            case CSharpLexer.TOKEN_CLOSE_PARENS:
            case CSharpLexer.TOKEN_CLOSE_BRACKET:
            case CSharpLexer.TOKEN_CLOSE_BRACE:
                if (frame.depth > 0) frame.depth--;
                break;
        }
    }

    // -------------------------------------------------------------------------
    // Preprocessor
    // -------------------------------------------------------------------------

    bool _isActive() {
        return this._condition.length == 0 || this._condition[this._condition.length - 1];
    }

    @override
    Token nextToken() {
        if (this._pending.length > 0) return this._pending.removeAt(0);

        if (this._frames.length > 0) {
            final inString = this._nextInString(this._frames[this._frames.length - 1]);
            if (inString != null) return inString;
        }

        final tok = super.nextToken();
        this._trackDepth(tok);

        if (tok.channel == CSharpLexer.DIRECTIVE) {
            Token? skipped = null;
            switch (tok.type) {
                case CSharpLexer.TOKEN_DEFINE: this._handleDefine(); break;
                case CSharpLexer.TOKEN_UNDEF: this._handleUndef(); break;
                case CSharpLexer.TOKEN_IF: skipped = this._handleIf(); break;
                case CSharpLexer.TOKEN_ELIF: skipped = this._handleElif(); break;
                case CSharpLexer.TOKEN_ELSE: skipped = this._handleElse(); break;
                case CSharpLexer.TOKEN_ENDIF: this._handleEndif(); break;
            }
            if (skipped != null) this._pending.add(skipped);
        }

        return tok;
    }

    void _handleDefine() {
        final sym = this._symbolFromLine(this._collectLine());
        if (this._isActive() && sym != null) this._symbols.add(sym);
    }

    void _handleUndef() {
        final sym = this._symbolFromLine(this._collectLine());
        if (this._isActive() && sym != null) this._symbols.remove(sym);
    }

    Token? _handleIf() {
        final line = this._collectLine();
        final result = this._isActive() && this._evaluate(line);
        this._condition.add(result);
        this._taken.add(result);
        return result ? null : this._skipFalseBlock();
    }

    Token? _handleElif() {
        final line = this._collectLine();
        final alreadyTaken = this._taken.length > 0 ? this._taken.removeLast() : false;
        if (this._condition.length > 0) this._condition.removeLast();
        final result = !alreadyTaken && this._isActive() && this._evaluate(line);
        this._condition.add(result);
        this._taken.add(alreadyTaken || result);
        return result ? null : this._skipFalseBlock();
    }

    Token? _handleElse() {
        this._collectLine();
        final alreadyTaken = this._taken.length > 0 ? this._taken.removeLast() : false;
        if (this._condition.length > 0) this._condition.removeLast();
        final result = !alreadyTaken && this._isActive();
        this._condition.add(result);
        this._taken.add(true);
        return result ? null : this._skipFalseBlock();
    }

    void _handleEndif() {
        this._collectLine();
        if (this._condition.length > 0) this._condition.removeLast();
        if (this._taken.length > 0) this._taken.removeLast();
    }

    List<Token> _collectLine() {
        final List<Token> tokens = [];
        late Token t;
        do {
            t = super.nextToken();
            if (t.channel != Token.HIDDEN_CHANNEL && t.channel != CSharpLexer.COMMENTS_CHANNEL) tokens.add(t);
        } while (t.type != CSharpLexer.TOKEN_DIRECTIVE_NEW_LINE && t.type != Token.EOF);
        return tokens;
    }

    String? _symbolFromLine(List<Token> line) {
        for (final t in line) {
            if (t.type == CSharpLexer.TOKEN_CONDITIONAL_SYMBOL) return t.text;
        }
        return null;
    }

    Token _skipFalseBlock() {
        final input = this.inputStream;
        var depth = 1;
        var atLineStart = true;
        final start = input.index, startLine = this.line, startColumn = this.charPositionInLine;
        while (true) {
            final c = input.LA(1)!;
            if (c == Token.EOF) break;
            if (_isNewLine(c)) {
                this._consumeChars(c == 0x0D && input.LA(2)! == 0x0A ? 2 : 1);
                atLineStart = true;
                continue;
            }
            if (atLineStart && (c == 0x20 || c == 0x09)) { this._consumeChars(1); continue; }
            if (atLineStart && c == 0x23) {
                final kw = this._peekKeyword();
                if (kw == "if") {
                    depth++;
                } else if (kw == "endif") {
                    if (--depth == 0) break;
                } else if ((kw == "else" || kw == "elif") && depth == 1) {
                    break;
                }
            }
            atLineStart = false;
            this._consumeChars(1);
        }
        return this._makeToken(CSharpLexer.TOKEN_SKIPPED_SECTION, start, startLine, startColumn, Token.HIDDEN_CHANNEL);
    }

    String _peekKeyword() {
        final input = this.inputStream;
        var i = 2;
        while (input.LA(i)! == 0x20 || input.LA(i)! == 0x09) i++;
        var s = "";
        late int c;
        while (((c = input.LA(i)!) >= 0x61 && c <= 0x7A) || (c >= 0x41 && c <= 0x5A)) {
            s += String.fromCharCode(c);
            i++;
        }
        return s;
    }

    bool _evaluate(List<Token> tokens) {
        this._expr = tokens;
        this._epos = 0;
        return this._parseOr();
    }

    int _peekType() {
        if (this._epos < this._expr.length) {
            final t = this._expr[this._epos].type;
            if (t != CSharpLexer.TOKEN_DIRECTIVE_NEW_LINE && t != Token.EOF) return t;
        }
        return -1;
    }

    Token _eConsume() { return this._expr[this._epos++]; }

    bool _parseOr() {
        var v = this._parseAnd();
        while (this._peekType() == CSharpLexer.TOKEN_OP_OR) { this._eConsume(); final r = this._parseAnd(); v = r || v; }
        return v;
    }

    bool _parseAnd() {
        var v = this._parseEq();
        while (this._peekType() == CSharpLexer.TOKEN_OP_AND) { this._eConsume(); final r = this._parseEq(); v = r && v; }
        return v;
    }

    bool _parseEq() {
        final v = this._parseUnary();
        if (this._peekType() == CSharpLexer.TOKEN_OP_EQ) { this._eConsume(); return v == this._parseUnary(); }
        if (this._peekType() == CSharpLexer.TOKEN_OP_NE) { this._eConsume(); return v != this._parseUnary(); }
        return v;
    }

    bool _parseUnary() {
        if (this._peekType() == CSharpLexer.TOKEN_BANG) { this._eConsume(); return !this._parseUnary(); }
        return this._parsePrimary();
    }

    bool _parsePrimary() {
        final t = this._peekType();
        if (t == CSharpLexer.TOKEN_TRUE) { this._eConsume(); return true; }
        if (t == CSharpLexer.TOKEN_FALSE) { this._eConsume(); return false; }
        if (t == CSharpLexer.TOKEN_CONDITIONAL_SYMBOL) return this._symbols.contains(this._eConsume().text);
        if (t == CSharpLexer.TOKEN_OPEN_PARENS) {
            this._eConsume();
            final v = this._parseOr();
            if (this._peekType() == CSharpLexer.TOKEN_CLOSE_PARENS) this._eConsume();
            return v;
        }
        return false;
    }
}
