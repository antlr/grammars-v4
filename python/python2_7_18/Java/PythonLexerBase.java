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

// ****  Implemented in Java 8 for compatibility with ANTLR4 Java runtime ****

import java.util.ArrayDeque;
import java.util.Deque;

import org.antlr.v4.runtime.*;

public abstract class PythonLexerBase extends Lexer {
    // The default encoding for Python 2 source files without an encoding declaration (PEP 263)
    public static final String DEFAULT_ENCODING = "ASCII";

    private static final int TAB_LENGTH = 8;
    private static final String ERR_TXT = " ERROR: ";

    private String sourceEncoding = "";

    // Indentation handling
    private Deque<Integer> indentationLengthStack;

    // Queued tokens waiting to be emitted to the token stream
    private Deque<Token> pendingTokenQueue;
    private int previousPendingTokenType;
    private int lastPendingTokenTypeFromDefaultChannel;

    // Parenthesis / bracket / brace counts
    private int openParenBracketBraceCount;

    // State flags for tracking a "from __future__ import ..." statement.
    private boolean is_from;
    private boolean is_from_future;
    private boolean is_from_future_import;
    private boolean has_from_future_import_print_function;

    // current / lookahead tokens
    private Token curToken;
    private Token laToken;

    protected PythonLexerBase(CharStream input) {
        super(input);
        this.init();
    }

    @Override
    public void reset() {
        super.reset();
        this.init();
    }

    private void init() {
        this.sourceEncoding = "";
        this.indentationLengthStack = new ArrayDeque<>();
        this.pendingTokenQueue = new ArrayDeque<>();
        this.previousPendingTokenType = 0;
        this.lastPendingTokenTypeFromDefaultChannel = 0;
        this.openParenBracketBraceCount = 0;
        this.is_from = false;
        this.is_from_future = false;
        this.is_from_future_import = false;
        this.has_from_future_import_print_function = false;
        this.curToken = null;
        this.laToken = null;
    }

    /**
     * Sets the encoding to emit an ENCODING token at the start of the token stream.
     * Leave empty if not needed (e.g., when parsing from string).
     *
     * @param encoding the encoding (e.g., "utf-8"), or empty string to disable ENCODING token
     */
    public void setEncoding(final String encoding) {
        this.sourceEncoding = encoding;
    }

    @Override
    public Token nextToken() { // Reading the input stream until EOF is reached
        this.processCurrentToken();
        return this.pendingTokenQueue.pollFirst(); // Add the queued token to the token stream
    }

    private void processCurrentToken() {
        if (this.previousPendingTokenType == Token.EOF) {
            return;
        }

        this.setCurrentAndLookAheadTokens();
        if (this.indentationLengthStack.isEmpty()) { // We're at the first token
            this.handleStartOfInput();
        }

        switch (this.curToken.getType()) {
            case PythonLexer.NEWLINE:
                this.handleNEWLINEtoken();
                break;
            case PythonLexer.LPAR:
            case PythonLexer.LSQB:
            case PythonLexer.LBRACE:
                this.openParenBracketBraceCount++;
                this.addPendingToken(this.curToken);
                break;
            case PythonLexer.RPAR:
            case PythonLexer.RSQB:
            case PythonLexer.RBRACE:
                this.openParenBracketBraceCount--;
                this.addPendingToken(this.curToken);
                break;
            case PythonLexer.NAME:
                if (this.is_from_future_import && this.curToken.getText().equals("print_function")) {
                    this.has_from_future_import_print_function = true;
                } else if (this.is_from && this.curToken.getText().equals("__future__")) {
                    this.is_from_future = true;
                }
                this.addPendingToken(this.curToken);
                break;
            case PythonLexer.PRINT:
                this.normalizePrintToken();
                break;
            case PythonLexer.FROM:
                if (!this.has_from_future_import_print_function) {
                    this.is_from = true;
                }
                this.addPendingToken(this.curToken);
                break;
            case PythonLexer.IMPORT:
                if (this.is_from_future) {
                    this.is_from_future_import = true;
                }
                this.addPendingToken(this.curToken);
                break;
            case PythonLexer.SEMI:
                this.processEndOfFromStatement();
                this.addPendingToken(this.curToken);
                break;
            case PythonLexer.ERRORTOKEN:
                this.reportLexerError("token recognition error at: '" + this.curToken.getText() + "'");
                this.addPendingToken(this.curToken);
                break;
            case Token.EOF:
                this.handleEOFtoken();
                break;
            default:
                this.addPendingToken(this.curToken);
        }
    }

    private void setCurrentAndLookAheadTokens() {
        this.curToken = this.laToken == null
                ? super.nextToken()
                : this.laToken;

        this.laToken = this.curToken.getType() == Token.EOF
                ? this.curToken
                : super.nextToken();
    }

    // ===================== Leading‑Token Preprocessing =====================
    // Handles BOM skipping, ENCODING token insertion, suppression of leading
    // NEWLINE tokens, and validation of the first INDENT before normal token
    // processing begins.

    private void handleStartOfInput() {
        // - initialize indent stack with a default 0 indentation length
        // - skip BOM token
        // - insert ENCODING token (if any)
        // - hide leading NEWLINE(s)
        // - insert leading INDENT if first statement is indented
        this.indentationLengthStack.push(0);

        if (this.curToken.getType() == PythonLexer.BOM) {
            this.setCurrentAndLookAheadTokens();
        }
        this.insertENCODINGtoken();

        while (this.curToken.getType() != Token.EOF) {
            if (this.curToken.getChannel() == Token.DEFAULT_CHANNEL) {
                if (this.curToken.getType() == PythonLexer.NEWLINE) {
                    // all the NEWLINE tokens must be ignored before the first statement
                    this.hideAndAddPendingToken(this.curToken);
                } else { // We're at the first statement
                    this.insertLeadingIndentToken();
                    return; // continue the processing of the current token with processCurrentToken()
                }
            } else {
                this.addPendingToken(this.curToken); // it can be WS, EXPLICIT_LINE_JOINING or COMMENT token
            }
            this.setCurrentAndLookAheadTokens();
        }
        // continue the processing of the EOF token with processCurrentToken()
    }

    private void insertENCODINGtoken() { // https://peps.python.org/pep-0263/
        if (this.sourceEncoding.isEmpty()) {
            return;
        }

        final CommonToken encodingToken = new CommonToken(this.curToken);
        encodingToken.setType(PythonLexer.ENCODING);
        encodingToken.setChannel(Token.HIDDEN_CHANNEL);
        encodingToken.setStartIndex(0);
        encodingToken.setStopIndex(0);
        encodingToken.setText(this.sourceEncoding);
        encodingToken.setLine(0);
        encodingToken.setCharPositionInLine(-1);
        this.addPendingToken(encodingToken);
    }

    private void insertLeadingIndentToken() {
        if (this.previousPendingTokenType == PythonLexer.WS) {
            Token prevToken = this.pendingTokenQueue.peekLast();
            if (this.getIndentationLength(prevToken.getText()) != 0) { // there is an "indentation" before the first statement
                final String errMsg = "first statement indented";
                this.reportLexerError(errMsg);
                // insert an INDENT token before the first statement to trigger an 'unexpected indent' error later in the parser
                this.createAndAddPendingToken(this.curToken, PythonLexer.INDENT, ERR_TXT + errMsg);
            }
        }
    }

    private void processEndOfFromStatement() {
        if (this.is_from) {
            this.is_from = false;
            this.is_from_future = false;
            this.is_from_future_import = false;
        }
    }

    private void normalizePrintToken() {
        if (this.has_from_future_import_print_function) {
            // Replace the PRINT token with a NAME token so "print" can be parsed as a function call
            this.createAndAddPendingToken(this.curToken, PythonLexer.NAME, "print");
        } else {
            this.addPendingToken(this.curToken); // the PRINT token is kept as is
        }
    }

    // ===================== Indentation Handling =====================
    // Processes NEWLINE tokens, computes indentation length from leading
    // whitespace, manages the INDENT/DEDENT stack, emits the appropriate
    // indentation tokens, and detects inconsistent mixing of tabs and spaces

    private void handleNEWLINEtoken() {
        if (this.openParenBracketBraceCount == 0) {
            this.processEndOfFromStatement();
        } else if (this.openParenBracketBraceCount > 0) {
            // We're in an implicit line joining, ignore the current NEWLINE token
            this.hideAndAddPendingToken(this.curToken);
            return;
        }

        final Token nlToken = new CommonToken(this.curToken); // save the current NEWLINE token
        final boolean isLookingAhead = this.laToken.getType() == PythonLexer.WS;
        if (isLookingAhead) {
            this.setCurrentAndLookAheadTokens(); // set the next two tokens
        }

        switch (this.laToken.getType()) {
            case PythonLexer.NEWLINE: // We're before a blank line
            case PythonLexer.COMMENT: // We're before a comment
                this.hideAndAddPendingToken(nlToken);
                if (isLookingAhead) {
                    this.addPendingToken(this.curToken); // WS token
                }
                break;
            default:
                this.addPendingToken(nlToken);
                if (isLookingAhead) { // We're on a whitespace(s) followed by a statement
                    this.addPendingToken(this.curToken); // WS token
                    final int indentationLength = this.getIndentationLength(this.curToken.getText());
                    this.insertIndentOrDedentToken(indentationLength); // may insert INDENT token or DEDENT token(s)
                } else { // We're at a newline followed by a statement (there is no whitespace before the statement)
                    this.insertIndentOrDedentToken(0); // may insert DEDENT token(s)
                }
        }
    }

    private void insertIndentOrDedentToken(final int indentLength) {
        int prevIndentLength = this.indentationLengthStack.peek();
        if (indentLength > prevIndentLength) {
            this.createAndAddPendingToken(this.laToken, PythonLexer.INDENT, null);
            this.indentationLengthStack.push(indentLength);
            return;
        }

        while (indentLength < prevIndentLength) { // more than 1 DEDENT token may be inserted to the token stream
            this.indentationLengthStack.pop();
            prevIndentLength = this.indentationLengthStack.peek();
            if (indentLength <= prevIndentLength) {
                this.createAndAddPendingToken(this.laToken, PythonLexer.DEDENT, null);
            } else {
                this.reportError("inconsistent dedent");
            }
        }
    }

    private int getIndentationLength(final String indentText) { // the indentText may contain spaces, tabs or form feeds
        int length = 0;
        if (this.laToken.getType() != Token.EOF) {
            for (char ch : indentText.toCharArray()) {
                switch (ch) {
                    case ' ': // space
                        length++;
                        break;

                    case '\t': // tab
                        length += PythonLexerBase.TAB_LENGTH - (length % PythonLexerBase.TAB_LENGTH);
                        break;

                    case '\f': // form feed
                        length = 0;
                        break;
                }
            }
        }
        return length;
    }

    // ===================== Trailing‑Token Finalization =====================
    // Handles end-of-input cleanup, including emission of remaining DEDENT tokens,
    // final NEWLINE normalization, and generation of the EOF token to properly
    // terminate the logical token stream.

    private void insertTrailingTokens() {
        switch (this.lastPendingTokenTypeFromDefaultChannel) {
            case PythonLexer.NEWLINE:
            case PythonLexer.DEDENT:
                break; // no trailing NEWLINE token is needed
            default: // insert an extra trailing NEWLINE token that serves as the end of the last statement
                this.createAndAddPendingToken(this.laToken, PythonLexer.NEWLINE, null); // laToken is EOF
        }
        this.insertIndentOrDedentToken(0); // Now insert as much trailing DEDENT tokens as needed
    }

    private void handleEOFtoken() {
        if (this.lastPendingTokenTypeFromDefaultChannel > 0) {
            // there was a statement in the input (leading NEWLINE tokens are hidden)
            this.insertTrailingTokens();
        }
        this.addPendingToken(this.curToken);
    }

    // ===================== Pending‑Token Management =====================
    // Manages the queue of pending tokens, including emission of normal and hidden
    // tokens, preserving correct output order for the token stream.

    private void hideAndAddPendingToken(final Token originalToken)
    {
        final CommonToken token = new CommonToken(originalToken);
        token.setChannel(Token.HIDDEN_CHANNEL);
        this.addPendingToken(token);
    }

    private void createAndAddPendingToken(final Token originalToken, final int tokenType, final String tokenText)
    {
        final CommonToken token = new CommonToken(originalToken);
        token.setType(tokenType);
        token.setChannel(Token.DEFAULT_CHANNEL);
        token.setStopIndex(originalToken.getStartIndex() - 1);
        token.setText(tokenText != null
                ? tokenText
                : "<" + this.getVocabulary().getSymbolicName(tokenType) + ">");

        this.addPendingToken(token);
    }

    private void addPendingToken(final Token token) {
        // save the last pending token type because the pendingTokenQueue can be empty by the nextToken()
        this.previousPendingTokenType = token.getType();
        if (token.getChannel() == Token.DEFAULT_CHANNEL) {
            this.lastPendingTokenTypeFromDefaultChannel = this.previousPendingTokenType;
        }
        this.pendingTokenQueue.addLast(token);
    }

    // ===================== Error Reporting & Diagnostics =====================
    // Provides consistent lexer-level error reporting, including generation of
    // ERRORTOKEN instances, construction of human-readable diagnostic messages,
    // and insertion of error markers into the token stream to ensure that the
    // parser receives accurate context for recovery.

    private void reportLexerError(final String errMsg) {
        this.getErrorListenerDispatch().syntaxError(this, this.curToken.getType(), this.curToken.getLine(), this.curToken.getCharPositionInLine(), " LEXER" + ERR_TXT + errMsg, null);
    }

    private void reportError(final String errMsg) {
        this.reportLexerError(errMsg);
        this.createAndAddPendingToken(this.laToken, PythonLexer.ERRORTOKEN, ERR_TXT + errMsg);
        // the ERRORTOKEN also triggers a parser error
    }
}
