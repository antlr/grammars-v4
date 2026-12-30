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

import Antlr4

open class PythonLexerBase: Lexer {
    // The default encoding for Python 2 source files without an encoding declaration (PEP 263)
    public static let DEFAULT_ENCODING = "ASCII"

    private static let TAB_LENGTH = 8
    private static let ERR_TXT = " ERROR: "

    private var sourceEncoding: String = ""

    // Indentation handling
    private var indentationLengthStack: [Int] = []

    // Queued tokens waiting to be emitted to the token stream
    private var pendingTokenQueue: ArraySlice<Token> = []
    private var previousPendingTokenType: Int = 0
    private var lastPendingTokenTypeFromDefaultChannel: Int = 0

    // Parenthesis / bracket / brace counts
    private var openParenBracketBraceCount: Int = 0

    // State flags for tracking a "from __future__ import ..." statement.
    private var is_from: Bool = false
    private var is_from_future: Bool = false
    private var is_from_future_import: Bool = false
    private var has_from_future_import_print_function: Bool = false

    // current / lookahead tokens
    private var curToken: Token!
    private var laToken: Token!

    public required init(_ input: CharStream) {
        super.init(input)
        self.initialize()
    }

    open override func reset() throws {
        try super.reset()
        self.initialize()
    }

    private func initialize() {
        self.sourceEncoding = ""
        self.indentationLengthStack = []
        self.pendingTokenQueue = []
        self.previousPendingTokenType = 0
        self.lastPendingTokenTypeFromDefaultChannel = 0
        self.openParenBracketBraceCount = 0
        self.is_from = false
        self.is_from_future = false
        self.is_from_future_import = false
        self.has_from_future_import_print_function = false
        self.curToken = nil
        self.laToken = nil
    }

    /**
     * Sets the encoding to emit an ENCODING token at the start of the token stream.
     * Leave empty if not needed (e.g., when parsing from string).
     *
     * @param encoding the encoding (e.g., "utf-8"), or empty string to disable ENCODING token
     */
    public func setEncoding(_ encoding: String) {
        self.sourceEncoding = encoding
    }

    open override func nextToken() throws -> Token { // Reading the input stream until EOF is reached
        try self.processCurrentToken()
        return self.pendingTokenQueue.popFirst() ?? self.curToken
    }

    private func processCurrentToken() throws {
        if (self.previousPendingTokenType == Lexer.EOF) {
            return
        }

        try self.setCurrentAndLookAheadTokens()
        if (self.indentationLengthStack.isEmpty) { // We're at the first token
            try self.handleStartOfInput()
        }

        switch (self.curToken.getType()) {
            case PythonLexer.NEWLINE:
                try self.handleNEWLINEtoken()
                break
            case PythonLexer.LPAR, PythonLexer.LSQB, PythonLexer.LBRACE:
                self.openParenBracketBraceCount += 1
                self.addPendingToken(self.curToken)
                break
            case PythonLexer.RPAR, PythonLexer.RSQB, PythonLexer.RBRACE:
                self.openParenBracketBraceCount -= 1
                self.addPendingToken(self.curToken)
                break
            case PythonLexer.NAME:
                if (self.is_from_future_import && (self.curToken.getText() ?? "") == "print_function") {
                    self.has_from_future_import_print_function = true
                } else if (self.is_from && (self.curToken.getText() ?? "") == "__future__") {
                    self.is_from_future = true
                }
                self.addPendingToken(self.curToken)
                break
            case PythonLexer.PRINT:
                self.normalizePrintToken()
                break
            case PythonLexer.FROM:
                if (!self.has_from_future_import_print_function) {
                    self.is_from = true
                }
                self.addPendingToken(self.curToken)
                break
            case PythonLexer.IMPORT:
                if (self.is_from_future) {
                    self.is_from_future_import = true
                }
                self.addPendingToken(self.curToken)
                break
            case PythonLexer.SEMI:
                self.processEndOfFromStatement()
                self.addPendingToken(self.curToken)
                break
            case PythonLexer.ERRORTOKEN:
                self.reportLexerError("token recognition error at: '" + (self.curToken.getText() ?? "") + "'")
                self.addPendingToken(self.curToken)
                break
            case Lexer.EOF:
                self.handleEOFtoken()
                break
            default:
                self.addPendingToken(self.curToken)
        }
    }

    private func setCurrentAndLookAheadTokens() throws {
        if self.laToken == nil {
            self.curToken = try super.nextToken()
        } else {
            self.curToken = self.laToken
        }

        if self.curToken.getType() == Lexer.EOF {
            self.laToken = self.curToken
        } else {
            self.laToken = try super.nextToken()
        }
    }

    // ===================== Leading‑Token Preprocessing =====================
    // Handles BOM skipping, ENCODING token insertion, suppression of leading
    // NEWLINE tokens, and validation of the first INDENT before normal token
    // processing begins.

    private func handleStartOfInput() throws {
        // - initialize indent stack with a default 0 indentation length
        // - skip BOM token
        // - insert ENCODING token (if any)
        // - hide leading NEWLINE(s)
        // - insert leading INDENT if first statement is indented
        self.indentationLengthStack.append(0)

        if (self.curToken.getType() == PythonLexer.BOM) {
            try self.setCurrentAndLookAheadTokens()
        }
        self.insertENCODINGtoken()

        while (self.curToken.getType() != Lexer.EOF) {
            if (self.curToken.getChannel() == Lexer.DEFAULT_TOKEN_CHANNEL) {
                if (self.curToken.getType() == PythonLexer.NEWLINE) {
                    // all the NEWLINE tokens must be ignored before the first statement
                    self.hideAndAddPendingToken(self.curToken)
                } else { // We're at the first statement
                    self.insertLeadingIndentToken()
                    return // continue the processing of the current token with processCurrentToken()
                }
            } else {
                self.addPendingToken(self.curToken) // it can be WS, EXPLICIT_LINE_JOINING or COMMENT token
            }
            try self.setCurrentAndLookAheadTokens()
        }
        // continue the processing of the EOF token with processCurrentToken()
    }

    private func insertENCODINGtoken() { // https://peps.python.org/pep-0263/
        if (self.sourceEncoding.isEmpty) {
            return
        }

        let encodingToken = CommonToken(self.curToken)
        encodingToken.setType(PythonLexer.ENCODING)
        encodingToken.setChannel(Lexer.HIDDEN)
        encodingToken.setStartIndex(0)
        encodingToken.setStopIndex(0)
        encodingToken.setText(self.sourceEncoding)
        encodingToken.setLine(0)
        encodingToken.setCharPositionInLine(-1)
        self.addPendingToken(encodingToken)
    }

    private func insertLeadingIndentToken() {
        if (self.previousPendingTokenType == PythonLexer.WS) {
            let prevToken = self.pendingTokenQueue.last!
            if (self.getIndentationLength((prevToken.getText() ?? "")) != 0) { // there is an "indentation" before the first statement
                let errMsg = "first statement indented"
                self.reportLexerError(errMsg)
                // insert an INDENT token before the first statement to trigger an 'unexpected indent' error later in the parser
                self.createAndAddPendingToken(self.curToken, PythonLexer.INDENT, PythonLexerBase.ERR_TXT + errMsg)
            }
        }
    }

    private func processEndOfFromStatement() {
        if (self.is_from) {
            self.is_from = false
            self.is_from_future = false
            self.is_from_future_import = false
        }
    }

    private func normalizePrintToken() {
        if (self.has_from_future_import_print_function) {
            // Replace the PRINT token with a NAME token so "print" can be parsed as a function call
            self.createAndAddPendingToken(self.curToken, PythonLexer.NAME, "print")
        } else {
            self.addPendingToken(self.curToken) // the PRINT token is kept as is
        }
    }

    // ===================== Indentation Handling =====================
    // Processes NEWLINE tokens, computes indentation length from leading
    // whitespace, manages the INDENT/DEDENT stack and reports inconsistent dedents.

    private func handleNEWLINEtoken() throws {
        if (self.openParenBracketBraceCount == 0) {
            self.processEndOfFromStatement()
        } else if (self.openParenBracketBraceCount > 0) {
            // We're in an implicit line joining, ignore the current NEWLINE token
            self.hideAndAddPendingToken(self.curToken)
            return
        }

        let nlToken = CommonToken(self.curToken) // save the current NEWLINE token
        let isLookingAhead = self.laToken.getType() == PythonLexer.WS
        if (isLookingAhead) {
            try self.setCurrentAndLookAheadTokens() // set the next two tokens
        }

        switch (self.laToken.getType()) {
            case PythonLexer.NEWLINE, PythonLexer.COMMENT: // Before a blank line or comment
                self.hideAndAddPendingToken(nlToken)
                if (isLookingAhead) {
                    self.addPendingToken(self.curToken) // WS token
                }
                break
            default:
                self.addPendingToken(nlToken)
                if (isLookingAhead) { // We're on a whitespace(s) followed by a statement
                    self.addPendingToken(self.curToken) // WS token
                    let indentationLength = self.getIndentationLength((self.curToken.getText() ?? ""))
                    self.insertIndentOrDedentToken(indentationLength) // may insert INDENT token or DEDENT token(s)
                } else { // We're at a newline followed by a statement (there is no whitespace before the statement)
                    self.insertIndentOrDedentToken(0) // may insert DEDENT token(s)
                }
        }
    }

    private func insertIndentOrDedentToken(_ indentLength: Int) {
        var prevIndentLength = self.indentationLengthStack.last!
        if (indentLength > prevIndentLength) {
            self.createAndAddPendingToken(self.laToken, PythonLexer.INDENT, nil)
            self.indentationLengthStack.append(indentLength)
            return
        }

        while (indentLength < prevIndentLength) { // more than 1 DEDENT token may be inserted to the token stream
            self.indentationLengthStack.removeLast()
            prevIndentLength = self.indentationLengthStack.last!
            if (indentLength <= prevIndentLength) {
                self.createAndAddPendingToken(self.laToken, PythonLexer.DEDENT, nil)
            } else {
                self.reportError("inconsistent dedent")
            }
        }
    }

    private func getIndentationLength(_ indentText: String) -> Int { // the indentText may contain spaces, tabs or form feeds
        var length = 0
        if (self.laToken.getType() != Lexer.EOF) {
            for ch in indentText.unicodeScalars {
                switch (ch) {
                    case " ": // space
                        length += 1
                        break

                    case "\t": // tab
                        length += PythonLexerBase.TAB_LENGTH - (length % PythonLexerBase.TAB_LENGTH)
                        break

                    case "\u{C}": // form feed
                        length = 0
                        break
                    default:
                        break
                }
            }
        }
        return length
    }

    // ===================== Trailing‑Token Finalization =====================
    // Handles end-of-input cleanup, including emission of remaining DEDENT tokens,
    // final NEWLINE normalization, and generation of the EOF token to properly
    // terminate the logical token stream.

    private func insertTrailingTokens() {
        switch (self.lastPendingTokenTypeFromDefaultChannel) {
            case PythonLexer.NEWLINE, PythonLexer.DEDENT:
                break // no trailing NEWLINE token is needed
            default: // insert an extra trailing NEWLINE token that serves as the end of the last statement
                self.createAndAddPendingToken(self.laToken, PythonLexer.NEWLINE, nil) // laToken is EOF
        }
        self.insertIndentOrDedentToken(0) // Now insert as much trailing DEDENT tokens as needed
    }

    private func handleEOFtoken() {
        if (self.lastPendingTokenTypeFromDefaultChannel > 0) {
            // there was a statement in the input (leading NEWLINE tokens are hidden)
            self.insertTrailingTokens()
        }
        self.addPendingToken(self.curToken)
    }

    // ===================== Pending‑Token Management =====================
    // Manages the queue of pending tokens, including emission of normal and hidden
    // tokens, preserving correct output order for the token stream.

    private func hideAndAddPendingToken(_ originalToken: Token) {
        let token = CommonToken(originalToken)
        token.setChannel(Lexer.HIDDEN)
        self.addPendingToken(token)
    }

    private func createAndAddPendingToken(_ originalToken: Token, _ tokenType: Int, _ tokenText: String?) {
        let token = CommonToken(originalToken)
        token.setType(tokenType)
        token.setChannel(Lexer.DEFAULT_TOKEN_CHANNEL)
        token.setStopIndex(originalToken.getStartIndex() - 1)
        token.setText(tokenText ?? "<" + (self.getVocabulary().getSymbolicName(tokenType) ?? String(tokenType)) + ">")

        self.addPendingToken(token)
    }

    private func addPendingToken(_ token: Token) {
        // save the last pending token type because the pendingTokenQueue can be empty by the nextToken()
        self.previousPendingTokenType = token.getType()
        if (token.getChannel() == Lexer.DEFAULT_TOKEN_CHANNEL) {
            self.lastPendingTokenTypeFromDefaultChannel = self.previousPendingTokenType
        }
        self.pendingTokenQueue.append(token)
    }

    // ===================== Error Reporting & Diagnostics =====================
    // Provides consistent lexer-level error reporting, including generation of
    // ERRORTOKEN instances, construction of human-readable diagnostic messages,
    // and insertion of error markers into the token stream to ensure that the
    // parser receives accurate context for recovery.

    private func reportLexerError(_ errMsg: String) {
        self.getErrorListenerDispatch().syntaxError(self, self.curToken.getType() as AnyObject, self.curToken.getLine(), self.curToken.getCharPositionInLine(), " LEXER" + PythonLexerBase.ERR_TXT + errMsg, nil)
    }

    private func reportError(_ errMsg: String) {
        self.reportLexerError(errMsg)
        self.createAndAddPendingToken(self.laToken, PythonLexer.ERRORTOKEN, PythonLexerBase.ERR_TXT + errMsg)
        // the ERRORTOKEN also triggers a parser error
    }
}
