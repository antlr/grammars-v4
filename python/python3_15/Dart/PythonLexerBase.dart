/*
The MIT License (MIT)
Copyright (c) 2021 Robert Einhorn

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:
The above copyright notice and this permission notice shall be included in
all copies or substantial portions of the Software.
THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
THE SOFTWARE.
 */

/*
 *
 * Project : A helper class for an ANTLR4 Python lexer grammar that assists in tokenizing indentation,
 *           interpolated strings, and encoding declaration.
 *
 * Developed by : Robert Einhorn, robert.einhorn.hu@gmail.com
 *
 */

import 'dart:collection';
import 'package:antlr4/antlr4.dart';
import 'PythonLexer.dart';
import 'PythonParser.dart';

abstract class PythonLexerBase extends Lexer {
    // The default encoding for Python 3 source files without an encoding declaration (PEP 3120)
    static const String DEFAULT_ENCODING = "utf-8";

    static const int _TAB_LENGTH = 8;
    static const String _ERR_TXT = " ERROR: ";
    static const Map<String, int> _LEXER_MODES_FOR_ISTRING_START = {
        // f-strings
        "f'": PythonLexer.SQ1__FSTRING_MODE,
        "rf'": PythonLexer.SQ1R_FSTRING_MODE,
        "fr'": PythonLexer.SQ1R_FSTRING_MODE,
        "f\"": PythonLexer.DQ1__FSTRING_MODE,
        "rf\"": PythonLexer.DQ1R_FSTRING_MODE,
        "fr\"": PythonLexer.DQ1R_FSTRING_MODE,
        "f'''": PythonLexer.SQ3__FSTRING_MODE,
        "rf'''": PythonLexer.SQ3R_FSTRING_MODE,
        "fr'''": PythonLexer.SQ3R_FSTRING_MODE,
        "f\"\"\"": PythonLexer.DQ3__FSTRING_MODE,
        "rf\"\"\"": PythonLexer.DQ3R_FSTRING_MODE,
        "fr\"\"\"": PythonLexer.DQ3R_FSTRING_MODE,

        // t-strings
        "t'": PythonLexer.SQ1__TSTRING_MODE,
        "rt'": PythonLexer.SQ1R_TSTRING_MODE,
        "tr'": PythonLexer.SQ1R_TSTRING_MODE,
        "t\"": PythonLexer.DQ1__TSTRING_MODE,
        "rt\"": PythonLexer.DQ1R_TSTRING_MODE,
        "tr\"": PythonLexer.DQ1R_TSTRING_MODE,
        "t'''": PythonLexer.SQ3__TSTRING_MODE,
        "rt'''": PythonLexer.SQ3R_TSTRING_MODE,
        "tr'''": PythonLexer.SQ3R_TSTRING_MODE,
        "t\"\"\"": PythonLexer.DQ3__TSTRING_MODE,
        "rt\"\"\"": PythonLexer.DQ3R_TSTRING_MODE,
        "tr\"\"\"": PythonLexer.DQ3R_TSTRING_MODE,
    };

    String _sourceEncoding = "";

    // Indentation handling
    late List<int> _indentationLengthStack;

    // Queued tokens waiting to be emitted to the token stream
    late Queue<Token> _pendingTokenQueue;
    late int _previousPendingTokenType;
    late int _lastPendingTokenTypeFromDefaultChannel;

    // Parenthesis / bracket / brace counts
    late int _openParenBracketBraceCount;
    late List<int> _parenOrBracketOpenedStack;
    late List<String> _braceExpressionStack;
    late String _lastClosedBraceExpression;

    // Current interpolated STRING_MIDDLE token type (FSTRING_MIDDLE or TSTRING_MIDDLE)
    late int _activeInterpolatedStringMiddleTokenType;

    // We reimplement mode/modeStack because not all runtimes expose _mode/_modeStack
    late int _currentLexerMode;
    late List<int> _lexerModeStack;

    // Current / lookahead tokens
    late Token _curToken;
    Token? _lookaheadToken;
    Token get _laToken => _lookaheadToken!;
    set _laToken(Token value) => _lookaheadToken = value;

    PythonLexerBase(CharStream input) : super(input) {
        _init();
    }

    @override
    void reset([bool resetInput = false]) {
        super.reset(resetInput);
        _init();
    }

    void _init() {
        _sourceEncoding = "";
        _indentationLengthStack = [];
        _pendingTokenQueue = Queue<Token>();
        _previousPendingTokenType = 0;
        _lastPendingTokenTypeFromDefaultChannel = 0;
        _openParenBracketBraceCount = 0;
        _parenOrBracketOpenedStack = [];
        _braceExpressionStack = [];
        _lastClosedBraceExpression = "";
        _activeInterpolatedStringMiddleTokenType = 0;
        _currentLexerMode = Lexer.DEFAULT_MODE;
        _lexerModeStack = [];

        _lookaheadToken = null;
    }

    /**
     * Sets the encoding to emit an ENCODING token at the start of the token stream.
     * Leave empty if not needed (e.g., when parsing from string).
     *
     * @param encoding the encoding (e.g., "utf-8"), or empty string to disable ENCODING token
     */
    void setEncoding(String encoding) {
        _sourceEncoding = encoding;
    }

    @override
    Token nextToken() { // Reading the input stream until EOF is reached
        _processCurrentToken();
        return _pendingTokenQueue.removeFirst(); // Add the queued token to the token stream
    }

    void _processCurrentToken() {
        if (_previousPendingTokenType == Token.EOF) {
            return;
        }

        _setCurrentAndLookAheadTokens();
        if (_indentationLengthStack.isEmpty) { // We're at the first token
            _handleStartOfInput();
        }

        switch (_curToken.type) {
            case PythonLexer.TOKEN_NEWLINE:
                _handleNEWLINEtoken();
                break;
            case PythonLexer.TOKEN_LPAR:
            case PythonLexer.TOKEN_LSQB:
            case PythonLexer.TOKEN_LBRACE:
                _openParenBracketBraceCount++;
                _addPendingToken(_curToken);
                break;
            case PythonLexer.TOKEN_RPAR:
            case PythonLexer.TOKEN_RSQB:
            case PythonLexer.TOKEN_RBRACE:
                _openParenBracketBraceCount--;
                _addPendingToken(_curToken);
                break;
            case PythonLexer.TOKEN_FSTRING_MIDDLE:
            case PythonLexer.TOKEN_TSTRING_MIDDLE:
                _handleISTRING_MIDDLEtokenWithDoubleBrace(); // does not affect the opened field
                _addPendingToken(_curToken);
                break;
            case PythonLexer.TOKEN_COLONEQUAL:
                _handleCOLONEQUALtokenInIString();
                break;
            case PythonLexer.TOKEN_ERRORTOKEN:
                _reportLexerError("token recognition error at: '" + _curToken.text! + "'");
                _addPendingToken(_curToken);
                break;
            case Token.EOF:
                _handleEOFtoken();
                break;
            default:
                _addPendingToken(_curToken);
                break;
        }
        _handleFORMAT_SPECIFICATION_MODE();
    }

    void _setCurrentAndLookAheadTokens() {
        _curToken = _lookaheadToken ?? super.nextToken();

        _normalizeCurToken(); // Do not use _laToken in this method or any of its submethods — it hasn't been set yet!

        _laToken = _curToken.type == Token.EOF
                     ? _curToken
                     : super.nextToken();

    }

    // ===================== Leading‑Token Preprocessing =====================
    // Handles BOM skipping, ENCODING token insertion, suppression of leading
    // NEWLINE tokens, and validation of the first INDENT before normal token
    // processing begins.

    void _handleStartOfInput() {
        // - initialize indent stack with a default 0 indentation length
        // - skip BOM token
        // - insert ENCODING token (if any)
        // - hide leading NEWLINE(s)
        // - insert leading INDENT if first statement is indented

        // The initial indentation length is never popped.
        _indentationLengthStack.add(0);

        if (_curToken.type == PythonLexer.TOKEN_BOM) {
            _setCurrentAndLookAheadTokens();
        }
        _insertENCODINGtoken();

        while (_curToken.type != Token.EOF) {
            if (_curToken.channel == Token.DEFAULT_CHANNEL) {
                if (_curToken.type == PythonLexer.TOKEN_NEWLINE) {
                    // all the NEWLINE tokens must be ignored before the first statement
                    _hideAndAddPendingToken(_curToken);
                } else { // We're at the first statement
                    _insertLeadingIndentToken();
                    return; // continue the processing of the current token with _processCurrentToken()
                }
            } else {
                _addPendingToken(_curToken); // it can be WS, EXPLICIT_LINE_JOINING or COMMENT token
            }
            _setCurrentAndLookAheadTokens();
        }
        // continue the processing of the EOF token with _processCurrentToken()
    }

    void _insertENCODINGtoken() { // https://peps.python.org/pep-0263/
        if (_sourceEncoding.isEmpty) {
            return;
        }

        final CommonToken encodingToken = CommonToken.copy(_curToken);
        encodingToken.type = PythonLexer.TOKEN_ENCODING;
        encodingToken.channel = Token.HIDDEN_CHANNEL;
        encodingToken.startIndex = 0;
        encodingToken.stopIndex = 0;
        encodingToken.text = _sourceEncoding;
        encodingToken.line = 0;
        encodingToken.charPositionInLine = -1;
        _addPendingToken(encodingToken);
    }

    void _insertLeadingIndentToken() {
        if (_previousPendingTokenType == PythonLexer.TOKEN_WS) {
            Token prevToken = _pendingTokenQueue.last; // WS token
            if (_getIndentationLength(prevToken.text!) != 0) { // there is an "indentation" before the first statement
                final String errMsg = "first statement indented";
                _reportLexerError(errMsg);
                // insert an INDENT token before the first statement to trigger an 'unexpected indent' error later in the parser
                _createAndAddPendingToken(_curToken, PythonLexer.TOKEN_INDENT, _ERR_TXT + errMsg);
            }
        }
    }

    // ===================== Indentation Handling =====================
    // Processes NEWLINE tokens, computes indentation length from leading
    // whitespace, manages the INDENT/DEDENT stack, emits the appropriate
    // indentation tokens, and detects inconsistent mixing of tabs and spaces

    void _handleNEWLINEtoken() {
        if (!_lexerModeStack.isEmpty) { // for multi line f/t-string literals
            _addPendingToken(_curToken);
            return;
        }

        if (_openParenBracketBraceCount > 0) { // We're in an implicit line joining, ignore the current NEWLINE token
            _hideAndAddPendingToken(_curToken);
            return;
        }

        final Token nlToken = CommonToken.copy(_curToken); // save the current NEWLINE token
        final bool isLookingAhead = _laToken.type == PythonLexer.TOKEN_WS;
        if (isLookingAhead) {
            _setCurrentAndLookAheadTokens(); // set the next two tokens
        }

        switch (_laToken.type) {
            case PythonLexer.TOKEN_NEWLINE: // We're before a blank line
            case PythonLexer.TOKEN_COMMENT: // We're before a comment
                _hideAndAddPendingToken(nlToken);
                if (isLookingAhead) {
                    _addPendingToken(_curToken); // WS token
                }
                break;
            default:
                _addPendingToken(nlToken);
                if (isLookingAhead) { // We're on a whitespace(s) followed by a statement
                    _addPendingToken(_curToken); // WS token
                    final int indentationLength = _getIndentationLength(_curToken.text!);
                    _insertIndentOrDedentToken(indentationLength); // may insert INDENT token or DEDENT token(s)
                } else { // We're at a newline followed by a statement (there is no whitespace before the statement)
                    _insertIndentOrDedentToken(0); // may insert DEDENT token(s)
                }
                break;
        }
    }

    void _insertIndentOrDedentToken(int indentLength) {
        int prevIndentLength = _indentationLengthStack.last;
        if (indentLength > prevIndentLength) {
            _createAndAddPendingToken(_laToken, PythonLexer.TOKEN_INDENT, null);
            _indentationLengthStack.add(indentLength);
            return;
        }

        while (indentLength < prevIndentLength) { // more than 1 DEDENT token may be inserted to the token stream
            _indentationLengthStack.removeLast();
            prevIndentLength = _indentationLengthStack.last;
            if (indentLength <= prevIndentLength) {
                _createAndAddPendingToken(_laToken, PythonLexer.TOKEN_DEDENT, null);
            } else {
                _reportError("inconsistent dedent");
            }
        }
    }

    int _getIndentationLength(String indentText) { // the indentText may contain spaces, tabs or form feeds
        int length = 0;
        if (_laToken.type != Token.EOF) {
            for (final ch in indentText.codeUnits) {
                switch (ch) {
                    case 0x20: // space
                        length++;
                        break;

                    case 0x09: // tab
                        length += PythonLexerBase._TAB_LENGTH - (length % PythonLexerBase._TAB_LENGTH);
                        break;

                    case 0x0C: // form feed
                        length = 0;
                        break;
                }
            }
        }
        return length;
    }

    // ===================== IString Processing =====================
    // Handles f- and t-string interpolation, including prefix detection,
    // ISTRING_MIDDLE token rewriting, escaped brace handling ({{ and }}),
    // quote+brace boundary cases, format-specifier mode transitions,
    // and brace-expression accumulation inside interpolated segments.

    void _normalizeCurToken() {
        switch (_curToken.type) {
            case PythonLexer.TOKEN_FSTRING_START:
                _activeInterpolatedStringMiddleTokenType = PythonLexer.TOKEN_FSTRING_MIDDLE;
                _setLexerModeByISTRING_STARTtoken();
                return;
            case PythonLexer.TOKEN_TSTRING_START:
                _activeInterpolatedStringMiddleTokenType = PythonLexer.TOKEN_TSTRING_MIDDLE;
                _setLexerModeByISTRING_STARTtoken();
                return;
            case PythonLexer.TOKEN_FSTRING_MIDDLE:
            case PythonLexer.TOKEN_TSTRING_MIDDLE:
                _handleISTRING_MIDDLEtokenWithQuoteAndLBrace(); // affect the opened field
                switch (_curToken.type) {
                    case PythonLexer.TOKEN_FSTRING_MIDDLE:
                    case PythonLexer.TOKEN_TSTRING_MIDDLE:
                        return; // No _curToken exchange happened
                }
                break;
            case PythonLexer.TOKEN_FSTRING_END:
            case PythonLexer.TOKEN_TSTRING_END:
                _popLexerMode();
                return;
            default:
                if (_lexerModeStack.isEmpty) {
                    return; // Not in f/t-string mode
                }
                break;
        }
        _processBraceExpression();
    }

    void _processBraceExpression() {
        switch (_curToken.type) { // the following tokens can only come from default mode (after an LBRACE in f/t-string)
            case PythonLexer.TOKEN_NEWLINE:
                // append the current brace expression with the current newline
                _appendToBraceExpression(_curToken.text!);
                final CommonToken nlToken = CommonToken.copy(_curToken);
                nlToken.channel = Token.HIDDEN_CHANNEL;
                _curToken = nlToken;
                break;
            case PythonLexer.TOKEN_LBRACE:
                // the outermost brace expression cannot be a dictionary comprehension or a set comprehension
                _braceExpressionStack.add("{");
                _parenOrBracketOpenedStack.add(0);
                _pushLexerMode(Lexer.DEFAULT_MODE);
                break;
            case PythonLexer.TOKEN_LPAR:
            case PythonLexer.TOKEN_LSQB:
                // append the current brace expression with a "(" or a "["
                _appendToBraceExpression(_curToken.text!);
                // https://peps.python.org/pep-0498/#lambdas-inside-expressions
                _incrementBraceDepth();
                break;
            case PythonLexer.TOKEN_RPAR:
            case PythonLexer.TOKEN_RSQB:
                // append the current brace expression with a ")" or a "]"
                _appendToBraceExpression(_curToken.text!);
                _decrementBraceDepth();
                break;
            case PythonLexer.TOKEN_COLON:
            case PythonLexer.TOKEN_COLONEQUAL:
                // append the current brace expression with a ":" or a ":="
                _appendToBraceExpression(_curToken.text!);
                _setLexerModeByCOLONorCOLONEQUALtoken();
                break;
            case PythonLexer.TOKEN_RBRACE:
                _setLexerModeAfterRBRACEtoken();
                break;
            default:
                // append the current brace expression with the current token text
                _appendToBraceExpression(_curToken.text!);
                break;
        }
    }

    void _appendToBraceExpression(String text) {
        if (_braceExpressionStack.isEmpty) { throw StateError("Cannot append to brace expression: stack is empty. (detected at line " + _curToken.line.toString() + ")"); }

        final String top = _braceExpressionStack.removeLast();
        _braceExpressionStack.add(top + text);
    }

    void _incrementBraceDepth() { // increment the last element
        if (_parenOrBracketOpenedStack.isEmpty) { throw StateError("Cannot increment brace depth. (detected at line " + _curToken.line.toString() + ")"); }

        _parenOrBracketOpenedStack.add(_parenOrBracketOpenedStack.removeLast() + 1);
    }

    void _decrementBraceDepth() { // decrement the last element
        if (_parenOrBracketOpenedStack.isEmpty) { throw StateError("Cannot decrement brace depth: stack is empty. (detected at line " + _curToken.line.toString() + ")"); }

        final int top = _parenOrBracketOpenedStack.removeLast();
        if (top <= 0) { throw StateError("Cannot decrement brace depth: depth is already zero. (detected at line " + _curToken.line.toString() + ")"); }

        _parenOrBracketOpenedStack.add(top - 1);
    }

    void _setLexerModeAfterRBRACEtoken() {
        switch (_currentLexerMode) {
            case 0: // Lexer.DEFAULT_MODE is not a compile-time constant in the Dart runtime.
                _popLexerMode();
                _popByBRACE();
                break;
            case PythonLexer.SQ1__FSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.SQ1__TSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.SQ1R_FSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.SQ1R_TSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.DQ1__FSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.DQ1__TSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.DQ1R_FSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.DQ1R_TSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.SQ3__FSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.SQ3__TSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.SQ3R_FSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.SQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.DQ3__FSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.DQ3__TSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.DQ3R_FSTRING_FORMAT_SPECIFICATION_MODE:
            case PythonLexer.DQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
                _popLexerMode();
                _popLexerMode();
                _popByBRACE();
                break;
            default:
                _reportLexerError("f-string: single '}' is not allowed");
                break;
        }
    }

    void _setLexerModeByISTRING_STARTtoken() { // ISTRING = interpolated string (FSTRING or TSTRING)
        final String interpolatedStringPrefix = _curToken.text!.toLowerCase();
        final int? newLexerMode = _LEXER_MODES_FOR_ISTRING_START[interpolatedStringPrefix];
        if (newLexerMode != null) {
            _pushLexerMode(newLexerMode);
        } else {
            _reportLexerError("internal error: unknown interpolated string literal prefix: " + _curToken.text!);
        }
    }

    void _setLexerModeByCOLONorCOLONEQUALtoken() {
        if (_parenOrBracketOpenedStack.isEmpty) { throw StateError("Cannot peek brace depth: stack is empty. (detected at line " + _curToken.line.toString() + ")"); }

        // Exit early when the current lexer mode indicates an open parenthesis/bracket
        final bool opened = _parenOrBracketOpenedStack.last != 0;
        if (opened) {
            return;
        }

        if (_lexerModeStack.isEmpty) { throw StateError("Cannot peek lexer mode: stack is empty. (detected at line " + _curToken.line.toString() + ")"); }

        // COLONEQUAL token will be replaced with a COLON token in _processCurrentToken()
        final int prevLexerMode = _lexerModeStack.last;
        switch (prevLexerMode) { // check the previous lexer mode (the current is DEFAULT_MODE)
            case PythonLexer.SQ1__FSTRING_MODE:
            case PythonLexer.SQ1__FSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.SQ1__FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.SQ1__TSTRING_MODE:
            case PythonLexer.SQ1__TSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.SQ1__TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.SQ1R_FSTRING_MODE:
            case PythonLexer.SQ1R_FSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.SQ1R_FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.SQ1R_TSTRING_MODE:
            case PythonLexer.SQ1R_TSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.SQ1R_TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.DQ1__FSTRING_MODE:
            case PythonLexer.DQ1__FSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.DQ1__FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.DQ1__TSTRING_MODE:
            case PythonLexer.DQ1__TSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.DQ1__TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.DQ1R_FSTRING_MODE:
            case PythonLexer.DQ1R_FSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.DQ1R_FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.DQ1R_TSTRING_MODE:
            case PythonLexer.DQ1R_TSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.DQ1R_TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.SQ3__FSTRING_MODE:
            case PythonLexer.SQ3__FSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.SQ3__FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.SQ3__TSTRING_MODE:
            case PythonLexer.SQ3__TSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.SQ3__TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.SQ3R_FSTRING_MODE:
            case PythonLexer.SQ3R_FSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.SQ3R_FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.SQ3R_TSTRING_MODE:
            case PythonLexer.SQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.SQ3R_TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.DQ3__FSTRING_MODE:
            case PythonLexer.DQ3__FSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.DQ3__FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.DQ3__TSTRING_MODE:
            case PythonLexer.DQ3__TSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.DQ3__TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.DQ3R_FSTRING_MODE:
            case PythonLexer.DQ3R_FSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.DQ3R_FSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
            case PythonLexer.DQ3R_TSTRING_MODE:
            case PythonLexer.DQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
                _pushLexerMode(PythonLexer.DQ3R_TSTRING_FORMAT_SPECIFICATION_MODE); // continue in format spec. mode
                break;
        }
    }

    void _popByBRACE() {
        if (_parenOrBracketOpenedStack.isEmpty) { throw StateError("Cannot pop brace depth: stack is empty. (detected at line " + _curToken.line.toString() + ")"); }
        _parenOrBracketOpenedStack.removeLast();

        if (_braceExpressionStack.isEmpty) { throw StateError("Cannot pop brace expression: stack is empty. (detected at line " + _curToken.line.toString() + ")"); }
        String parentBraceExpression = _braceExpressionStack.removeLast();

        _lastClosedBraceExpression = parentBraceExpression + "}";
        if (!_braceExpressionStack.isEmpty) {
            // Extend the current brace expression by adding the previous expression
            parentBraceExpression = _braceExpressionStack.removeLast();
            _braceExpressionStack.add(parentBraceExpression + _lastClosedBraceExpression);
        }
    }

    void _handleISTRING_MIDDLEtokenWithDoubleBrace() { // ISTRING = interpolated string (FSTRING or TSTRING)
        // replace the trailing double brace with a single brace and insert a hidden brace token
        final String lastTwoChars = _getLastTwoCharsOfTheCurTokenText();
        switch (lastTwoChars) {
            case "{{":
                _trimLastCharAddPendingTokenSetCurToken(PythonLexer.TOKEN_LBRACE, "{", Token.HIDDEN_CHANNEL);
                break;
            case "}}":
                _trimLastCharAddPendingTokenSetCurToken(PythonLexer.TOKEN_RBRACE, "}", Token.HIDDEN_CHANNEL);
                break;
        }
    }

    void _handleISTRING_MIDDLEtokenWithQuoteAndLBrace() { // ISTRING = interpolated string (FSTRING or TSTRING)
        // replace the trailing     quote + left_brace with a quote     and insert an LBRACE token
        // replace the trailing backslash + left_brace with a backslash and insert an LBRACE token
        final String lastTwoChars = _getLastTwoCharsOfTheCurTokenText();
        switch (lastTwoChars) {
            case "\"{":
            case "'{":
            case "\\{":
                _trimLastCharAddPendingTokenSetCurToken(PythonLexer.TOKEN_LBRACE, "{", Token.DEFAULT_CHANNEL);
                break;
        }
    }

    String _getLastTwoCharsOfTheCurTokenText() {
        final String text = _curToken.text!;
        return text.length >= 2 ? text.substring(text.length - 2) : text;
    }

    void _trimLastCharAddPendingTokenSetCurToken(int tokenType, String tokenText, int channel) {
        // trim the last char and add the modified _curToken to the _pendingTokenQueue
        final String curTokenText = _curToken.text!;
        final String tokenTextWithoutLastChar = curTokenText.substring(0, curTokenText.length - 1);
        final CommonToken token = CommonToken.copy(_curToken);
        token.text = tokenTextWithoutLastChar;
        token.stopIndex = token.stopIndex - 1;
        _addPendingToken(token);

        _createNewCurrentTokenInstance(tokenType, tokenText, channel); // set _curToken
    }

    void _handleCOLONEQUALtokenInIString() { // ISTRING = interpolated string (FSTRING or TSTRING)
        if (!_lexerModeStack.isEmpty &&
            _parenOrBracketOpenedStack.last == 0) {

            // In an f/t-string, the walrus operator (:=) is only allowed inside parentheses.
            // If used outside, split the COLONEQUAL token into a COLON
            // (used as a format specifier instead of a walrus operator),
            // and move the equal sign to the beginning of the next token (FSTRING_MIDDLE or TSTRING_MIDDLE).
            CommonToken colonequalToken = CommonToken.copy(_curToken);
            colonequalToken.type = PythonLexer.TOKEN_COLON;
            colonequalToken.text = ":";
            colonequalToken.stopIndex = colonequalToken.startIndex;
            _curToken = colonequalToken;

            switch (_laToken.type) {
                case PythonLexer.TOKEN_FSTRING_MIDDLE:
                case PythonLexer.TOKEN_TSTRING_MIDDLE:
                    colonequalToken = CommonToken.copy(_laToken);
                    colonequalToken.text = "=" + colonequalToken.text!;
                    colonequalToken.startIndex = colonequalToken.startIndex - 1;
                    colonequalToken.charPositionInLine = colonequalToken.charPositionInLine - 1;
                    _laToken = colonequalToken;
                    break;
                default:
                    _addPendingToken(_curToken);
                    _createNewCurrentTokenInstance(_activeInterpolatedStringMiddleTokenType, "=", Token.DEFAULT_CHANNEL);
                    break;
            }
        }
        _addPendingToken(_curToken);
    }

    void _createNewCurrentTokenInstance(int tokenType, String tokenText, int channel) {
        final CommonToken token = CommonToken.copy(_curToken);
        token.type = tokenType;
        token.text = tokenText;
        token.channel = channel;
        token.charPositionInLine = token.charPositionInLine + 1;
        token.startIndex = token.startIndex + 1;
        token.stopIndex = token.startIndex;
        _curToken = token;
    }

    // ===================== Lexer‑Mode Management =====================
    // Manages the custom lexer mode stack used for interpolated strings.
    // Provides controlled push/pop operations independent of ANTLR’s
    // internal mode stack to ensure correct behavior in complex IString flows.

    void _pushLexerMode(int mode) {
        pushMode(mode);
        _lexerModeStack.add(_currentLexerMode);
        _currentLexerMode = mode;
    }

    void _popLexerMode() {
        if (_lexerModeStack.isEmpty) { throw StateError("Cannot pop lexer mode: stack is empty. (detected at line " + _curToken.line.toString() + ")"); }

        popMode();
        _currentLexerMode = _lexerModeStack.removeLast();
    }

    // ===================== Format‑Specifier Handling =====================

    void _handleFORMAT_SPECIFICATION_MODE() {
        if (_lexerModeStack.isEmpty || _laToken.type != PythonLexer.TOKEN_RBRACE) {
            return;
        }

        // insert an empty FSTRING_MIDDLE or TSTRING_MIDDLE token instead of the missing format specification
        switch (_curToken.type) {
            case PythonLexer.TOKEN_COLON:
                _createAndAddPendingToken(_laToken, _activeInterpolatedStringMiddleTokenType, "");
                break;
            case PythonLexer.TOKEN_RBRACE:
                // only when the previous brace expression is not a dictionary comprehension or set comprehension
                if (!_isValid_DictionaryOr_SetComprehension_Expression(_lastClosedBraceExpression)) {
                    _createAndAddPendingToken(_laToken, _activeInterpolatedStringMiddleTokenType, "");
                }
                break;
            default:
                break;
        }
    }

    // Determines whether the collected brace expression forms a dictionary or set
    // comprehension. Used to enforce Python’s rule that outermost f-string brace
    // expressions cannot be comprehensions.
    static bool _isValid_DictionaryOr_SetComprehension_Expression(String code) {
        final CharStream inputStream = InputStream.fromString(code);
        final PythonLexer lexer = PythonLexer(inputStream);
        final CommonTokenStream tokenStream = CommonTokenStream(lexer);
        PythonParser parser = PythonParser(tokenStream);

        // Disable error listeners to suppress console output
        lexer.removeErrorListeners();
        parser.removeErrorListeners();

        parser.dictcomp(); // Try parsing as dictionary comprehension
        if (parser.numberOfSyntaxErrors == 0) {
            return true;
        }

        tokenStream.seek(0);
        parser = PythonParser(tokenStream);
        parser.removeErrorListeners();
        parser.setcomp(); // Try parsing as set comprehension
        return parser.numberOfSyntaxErrors == 0;
    }

    // ===================== Trailing‑Token Finalization =====================
    // Handles end-of-input cleanup, including emission of remaining DEDENT tokens,
    // final NEWLINE normalization, and generation of the EOF token to properly
    // terminate the logical token stream.

    void _insertTrailingTokens() {
        switch (_lastPendingTokenTypeFromDefaultChannel) {
            case PythonLexer.TOKEN_NEWLINE:
            case PythonLexer.TOKEN_DEDENT:
                break; // no trailing NEWLINE token is needed
            default: // insert an extra trailing NEWLINE token that serves as the end of the last statement
                _createAndAddPendingToken(_laToken, PythonLexer.TOKEN_NEWLINE, null); // _laToken is EOF
                break;
        }
        _insertIndentOrDedentToken(0); // Now insert as much trailing DEDENT tokens as needed
    }

    void _handleEOFtoken() {
        if (_lastPendingTokenTypeFromDefaultChannel > 0) {
            // there was a statement in the input (leading NEWLINE tokens are hidden)
            _insertTrailingTokens();
        }
        _addPendingToken(_curToken);
    }

    // ===================== Pending‑Token Management =====================
    // Manages the queue of pending tokens, including emission of normal and hidden
    // tokens, preserving correct output order for the token stream.

    void _hideAndAddPendingToken(Token originalToken)
    {
        final CommonToken token = CommonToken.copy(originalToken);
        token.channel = Token.HIDDEN_CHANNEL;
        _addPendingToken(token);
    }

    void _createAndAddPendingToken(Token originalToken, int tokenType, String? tokenText)
    {
        final CommonToken token = CommonToken.copy(originalToken);
        token.type = tokenType;
        token.channel = Token.DEFAULT_CHANNEL;
        token.stopIndex = originalToken.startIndex - 1;
        token.text = tokenText ?? "<${vocabulary.getSymbolicName(tokenType)}>";

        _addPendingToken(token);
    }

    void _addPendingToken(Token token) {
        // save the last pending token type because the _pendingTokenQueue can be empty by the nextToken()
        _previousPendingTokenType = token.type;
        if (token.channel == Token.DEFAULT_CHANNEL) {
            _lastPendingTokenTypeFromDefaultChannel = _previousPendingTokenType;
        }
        _pendingTokenQueue.addLast(token);
    }

    // ===================== Error Reporting & Diagnostics =====================
    // Provides consistent lexer-level error reporting, including generation of
    // ERRORTOKEN instances, construction of human-readable diagnostic messages,
    // and insertion of error markers into the token stream to ensure that the
    // parser receives accurate context for recovery.

    void _reportLexerError(String errMsg) {
        errorListenerDispatch.syntaxError(this, _curToken.type, _curToken.line, _curToken.charPositionInLine, " LEXER" + _ERR_TXT + errMsg, null);
    }

    void _reportError(String errMsg) {
        _reportLexerError(errMsg);
        _createAndAddPendingToken(_laToken, PythonLexer.TOKEN_ERRORTOKEN, _ERR_TXT + errMsg);
        // the ERRORTOKEN also triggers a parser error
    }
}
