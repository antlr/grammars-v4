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
 * Project      : A helper class for an ANTLR4 Python 2 lexer grammar that assists with indentation handling and print tokenization.
 *
 * Developed by : Robert Einhorn, robert.einhorn.hu@gmail.com
 *
 */

import 'dart:collection';

import 'package:antlr4/antlr4.dart';

import 'PythonLexer.dart';

abstract class PythonLexerBase extends Lexer {
    // The default encoding for Python 2 source files without an encoding declaration (PEP 263)
    static const String DEFAULT_ENCODING = 'ASCII';

    static const int _TAB_LENGTH = 8;
    static const String _ERR_TXT = ' ERROR: ';

    String _sourceEncoding = '';

    // Indentation handling
    final List<int> _indentationLengthStack = [];

    // Queued tokens waiting to be emitted to the token stream
    final Queue<Token> _pendingTokenQueue = Queue<Token>();
    int _previousPendingTokenType = 0;
    int _lastPendingTokenTypeFromDefaultChannel = 0;

    // Parenthesis / bracket / brace counts
    int _openParenBracketBraceCount = 0;

    // State flags for tracking a "from __future__ import ..." statement.
    bool _is_from = false;
    bool _is_from_future = false;
    bool _is_from_future_import = false;
    bool _has_from_future_import_print_function = false;

    // Current / lookahead tokens
    late Token _curToken;
    Token? _laToken;

    PythonLexerBase(CharStream input) : super(input);

    @override
    void reset([bool resetInput = false]) {
        super.reset(resetInput);
        _init();
    }

    void _init() {
        _sourceEncoding = '';
        _indentationLengthStack.clear();
        _pendingTokenQueue.clear();
        _previousPendingTokenType = 0;
        _lastPendingTokenTypeFromDefaultChannel = 0;
        _openParenBracketBraceCount = 0;
        _is_from = false;
        _is_from_future = false;
        _is_from_future_import = false;
        _has_from_future_import_print_function = false;
        _laToken = null;
    }

    /// Sets the encoding to emit an ENCODING token at the start of the token stream.
    /// Leave empty if not needed (e.g., when parsing from string).
    ///
    /// [encoding] The encoding (e.g., "utf-8"), or empty string to disable ENCODING token.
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
            case PythonLexer.TOKEN_NAME:
                if (_is_from_future_import &&
                    _curToken.text == 'print_function') {
                    _has_from_future_import_print_function = true;
                } else if (_is_from &&
                           _curToken.text == '__future__') {
                    _is_from_future = true;
                }
                _addPendingToken(_curToken);
                break;
            case PythonLexer.TOKEN_PRINT:
                _normalizePrintToken();
                break;
            case PythonLexer.TOKEN_FROM:
                if (!_has_from_future_import_print_function) {
                    _is_from = true;
                }
                _addPendingToken(_curToken);
                break;
            case PythonLexer.TOKEN_IMPORT:
                if (_is_from_future) {
                    _is_from_future_import = true;
                }
                _addPendingToken(_curToken);
                break;
            case PythonLexer.TOKEN_SEMI:
                _processEndOfFromStatement();
                _addPendingToken(_curToken);
                break;
            case PythonLexer.TOKEN_ERRORTOKEN:
                _reportLexerError(
                    "token recognition error at: '${_curToken.text}'"
                );
                _addPendingToken(_curToken);
                break;
            case Token.EOF:
                _handleEOFtoken();
                break;
            default:
                _addPendingToken(_curToken);
        }
    }

    void _setCurrentAndLookAheadTokens() {
        _curToken = _laToken ?? super.nextToken();

        _laToken = _curToken.type == Token.EOF
            ? _curToken
            : super.nextToken();
    }

    // ===================== Leading-Token Preprocessing =====================
    // Handles BOM skipping, ENCODING token insertion, suppression of leading
    // NEWLINE tokens, and validation of the first INDENT before normal token
    // processing begins.

    void _handleStartOfInput() {
        // - initialize indent stack with a default 0 indentation length
        // - skip BOM token
        // - insert ENCODING token (if any)
        // - hide leading NEWLINE(s)
        // - insert leading INDENT if first statement is indented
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
            final Token prevToken = _pendingTokenQueue.last;

            if (_getIndentationLength(prevToken.text!) != 0) { // there is an "indentation" before the first statement
                const String errMsg = 'first statement indented';
                _reportLexerError(errMsg);

                // insert an INDENT token before the first statement to trigger an 'unexpected indent' error later in the parser
                _createAndAddPendingToken(
                    _curToken,
                    PythonLexer.TOKEN_INDENT,
                    _ERR_TXT + errMsg
                );
            }
        }
    }

    void _processEndOfFromStatement() {
        if (_is_from) {
            _is_from = false;
            _is_from_future = false;
            _is_from_future_import = false;
        }
    }

    void _normalizePrintToken() {
        if (_has_from_future_import_print_function) {
            // Replace the PRINT token with a NAME token so "print" can be parsed as a function call
            _createAndAddPendingToken(
                _curToken,
                PythonLexer.TOKEN_NAME,
                'print'
            );
        } else {
            _addPendingToken(_curToken); // the PRINT token is kept as is
        }
    }

    // ===================== Indentation Handling =====================
    // Processes NEWLINE tokens, computes indentation length from leading
    // whitespace, manages the INDENT/DEDENT stack, emits the appropriate
    // indentation tokens, and detects inconsistent mixing of tabs and spaces

    void _handleNEWLINEtoken() {
        if (_openParenBracketBraceCount == 0) {
            _processEndOfFromStatement();
        } else if (_openParenBracketBraceCount > 0) {
            // We're in an implicit line joining, ignore the current NEWLINE token
            _hideAndAddPendingToken(_curToken);
            return;
        }

        final Token nlToken = CommonToken.copy(_curToken); // save the current NEWLINE token
        final bool isLookingAhead =
            _laToken!.type == PythonLexer.TOKEN_WS;

        if (isLookingAhead) {
            _setCurrentAndLookAheadTokens(); // set the next two tokens
        }

        switch (_laToken!.type) {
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

                    final int indentationLength =
                        _getIndentationLength(_curToken.text!);

                    _insertIndentOrDedentToken(indentationLength); // may insert INDENT token or DEDENT token(s)
                } else { // We're at a newline followed by a statement (there is no whitespace before the statement)
                    _insertIndentOrDedentToken(0); // may insert DEDENT token(s)
                }
        }
    }

    void _insertIndentOrDedentToken(int indentLength) {
        int prevIndentLength = _indentationLengthStack.last;

        if (indentLength > prevIndentLength) {
            _createAndAddPendingToken(
                _laToken!,
                PythonLexer.TOKEN_INDENT,
                null
            );

            _indentationLengthStack.add(indentLength);
            return;
        }

        while (indentLength < prevIndentLength) { // more than 1 DEDENT token may be inserted to the token stream
            _indentationLengthStack.removeLast();
            prevIndentLength = _indentationLengthStack.last;

            if (indentLength <= prevIndentLength) {
                _createAndAddPendingToken(
                    _laToken!,
                    PythonLexer.TOKEN_DEDENT,
                    null
                );
            } else {
                _reportError('inconsistent dedent');
            }
        }
    }

    int _getIndentationLength(String indentText) { // the indentText may contain spaces, tabs or form feeds
        int length = 0;

        if (_laToken!.type != Token.EOF) {
            for (final int ch in indentText.codeUnits) {
                switch (ch) {
                    case 0x20: // space
                        length++;
                        break;

                    case 0x09: // tab
                        length += _TAB_LENGTH -
                            (length % _TAB_LENGTH);
                        break;

                    case 0x0C: // form feed
                        length = 0;
                        break;
                }
            }
        }

        return length;
    }

    // ===================== Trailing-Token Finalization =====================
    // Handles end-of-input cleanup, including emission of remaining DEDENT tokens,
    // final NEWLINE normalization, and generation of the EOF token to properly
    // terminate the logical token stream.

    void _insertTrailingTokens() {
        switch (_lastPendingTokenTypeFromDefaultChannel) {
            case PythonLexer.TOKEN_NEWLINE:
            case PythonLexer.TOKEN_DEDENT:
                break; // no trailing NEWLINE token is needed
            default: // insert an extra trailing NEWLINE token that serves as the end of the last statement
                _createAndAddPendingToken(
                    _laToken!,
                    PythonLexer.TOKEN_NEWLINE,
                    null
                ); // _laToken is EOF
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

    // ===================== Pending-Token Management =====================
    // Manages the queue of pending tokens, including emission of normal and hidden
    // tokens, preserving correct output order for the token stream.

    void _hideAndAddPendingToken(Token originalToken) {
        final CommonToken token = CommonToken.copy(originalToken);
        token.channel = Token.HIDDEN_CHANNEL;
        _addPendingToken(token);
    }

    void _createAndAddPendingToken(
        Token originalToken,
        int tokenType,
        String? tokenText
    ) {
        final CommonToken token = CommonToken.copy(originalToken);
        token.type = tokenType;
        token.channel = Token.DEFAULT_CHANNEL;
        token.stopIndex = originalToken.startIndex - 1;
        token.text = tokenText ??
            '<${vocabulary.getSymbolicName(tokenType)}>';

        _addPendingToken(token);
    }

    void _addPendingToken(Token token) {
        // save the last pending token type because the pendingTokenQueue can be empty by the nextToken()
        _previousPendingTokenType = token.type;

        if (token.channel == Token.DEFAULT_CHANNEL) {
            _lastPendingTokenTypeFromDefaultChannel =
                _previousPendingTokenType;
        }

        _pendingTokenQueue.addLast(token);
    }

    // ===================== Error Reporting & Diagnostics =====================
    // Provides consistent lexer-level error reporting, including generation of
    // ERRORTOKEN instances, construction of human-readable diagnostic messages,
    // and insertion of error markers into the token stream to ensure that the
    // parser receives accurate context for recovery.

    void _reportLexerError(String errMsg) {
        errorListenerDispatch.syntaxError(
            this,
            _curToken.type,
            _curToken.line!,
            _curToken.charPositionInLine,
            ' LEXER' + _ERR_TXT + errMsg,
            null
        );
    }

    void _reportError(String errMsg) {
        _reportLexerError(errMsg);

        _createAndAddPendingToken(
            _laToken!,
            PythonLexer.TOKEN_ERRORTOKEN,
            _ERR_TXT + errMsg
        );
        // the ERRORTOKEN also triggers a parser error
    }
}