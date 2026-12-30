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

import Antlr4

open class PythonLexerBase: Lexer {
    // The default encoding for Python 3 source files without an encoding declaration (PEP 3120)
    public static let DEFAULT_ENCODING = "utf-8"

    private static let TAB_LENGTH = 8
    private static let ERR_TXT = " ERROR: "
    private static let LEXER_MODES_FOR_ISTRING_START: [String: Int] = [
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
    ]

    private struct IllegalStateException: Error, CustomStringConvertible {
        let description: String
    }

    private var sourceEncoding: String = ""

    // Indentation handling
    private var indentationLengthStack: [Int] = []

    // Queued tokens waiting to be emitted to the token stream
    private var pendingTokenQueue: ArraySlice<Token> = []
    private var previousPendingTokenType: Int = 0
    private var lastPendingTokenTypeFromDefaultChannel: Int = 0

    // Parenthesis / bracket / brace counts
    private var openParenBracketBraceCount: Int = 0
    private var parenOrBracketOpenedStack: [Int] = []
    private var braceExpressionStack: [String] = []
    private var lastClosedBraceExpression: String = ""

    // Current interpolated STRING_MIDDLE token type (FSTRING_MIDDLE or TSTRING_MIDDLE)
    private var activeInterpolatedStringMiddleTokenType: Int = 0

    // We reimplement mode/modeStack because not all runtimes expose _mode/_modeStack
    private var currentLexerMode: Int = 0
    private var lexerModeStack: [Int] = []

    // Current / lookahead tokens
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
        self.parenOrBracketOpenedStack = []
        self.braceExpressionStack = []
        self.lastClosedBraceExpression = ""
        self.activeInterpolatedStringMiddleTokenType = 0
        self.currentLexerMode = Lexer.DEFAULT_MODE
        self.lexerModeStack = []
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
            case PythonLexer.FSTRING_MIDDLE, PythonLexer.TSTRING_MIDDLE:
                self.handleISTRING_MIDDLEtokenWithDoubleBrace() // does not affect the opened field
                self.addPendingToken(self.curToken)
                break
            case PythonLexer.COLONEQUAL:
                self.handleCOLONEQUALtokenInIString()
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
        try self.handleFORMAT_SPECIFICATION_MODE()
    }

    private func setCurrentAndLookAheadTokens() throws {
        if self.laToken == nil {
            self.curToken = try super.nextToken()
        } else {
            self.curToken = self.laToken
        }

        try self.normalizeCurToken() // Do not use laToken in this method or any of its submethods — it hasn't been set yet!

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

        // The initial indentation length is never popped.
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
            let prevToken = self.pendingTokenQueue.last! // WS token
            if (self.getIndentationLength((prevToken.getText() ?? "")) != 0) { // there is an "indentation" before the first statement
                let errMsg = "first statement indented"
                self.reportLexerError(errMsg)
                // insert an INDENT token before the first statement to trigger an 'unexpected indent' error later in the parser
                self.createAndAddPendingToken(self.curToken, PythonLexer.INDENT, PythonLexerBase.ERR_TXT + errMsg)
            }
        }
    }

    // ===================== Indentation Handling =====================
    // Processes NEWLINE tokens, computes indentation length from leading
    // whitespace, manages the INDENT/DEDENT stack and reports inconsistent dedents.

    private func handleNEWLINEtoken() throws {
        if (!self.lexerModeStack.isEmpty) { // for multi line f/t-string literals
            self.addPendingToken(self.curToken)
            return
        }

        if (self.openParenBracketBraceCount > 0) { // We're in an implicit line joining, ignore the current NEWLINE token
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

    // ===================== IString Processing =====================
    // Handles f- and t-string interpolation, including prefix detection,
    // ISTRING_MIDDLE token rewriting, escaped brace handling ({{ and }}),
    // quote+brace boundary cases, format-specifier mode transitions,
    // and brace-expression accumulation inside interpolated segments.

    private func normalizeCurToken() throws {
        switch (self.curToken.getType()) {
            case PythonLexer.FSTRING_START:
                self.activeInterpolatedStringMiddleTokenType = PythonLexer.FSTRING_MIDDLE
                self.setLexerModeByISTRING_STARTtoken()
                return
            case PythonLexer.TSTRING_START:
                self.activeInterpolatedStringMiddleTokenType = PythonLexer.TSTRING_MIDDLE
                self.setLexerModeByISTRING_STARTtoken()
                return
            case PythonLexer.FSTRING_MIDDLE, PythonLexer.TSTRING_MIDDLE:
                self.handleISTRING_MIDDLEtokenWithQuoteAndLBrace() // affect the opened field
                switch (self.curToken.getType()) {
                    case PythonLexer.FSTRING_MIDDLE, PythonLexer.TSTRING_MIDDLE:
                        return // No curToken exchange happened
                    default:
                        break
                }
                break
            case PythonLexer.FSTRING_END, PythonLexer.TSTRING_END:
                try self.popLexerMode()
                return
            default:
                if (self.lexerModeStack.isEmpty) {
                    return // Not in f/t-string mode
                }
        }
        try self.processBraceExpression()
    }

    private func processBraceExpression() throws {
        switch (self.curToken.getType()) { // the following tokens can only come from default mode (after an LBRACE in f/t-string)
            case PythonLexer.NEWLINE:
                // append the current brace expression with the current newline
                try self.appendToBraceExpression((self.curToken.getText() ?? ""))
                let nlToken = CommonToken(self.curToken)
                nlToken.setChannel(Lexer.HIDDEN)
                self.curToken = nlToken
                break
            case PythonLexer.LBRACE:
                // the outermost brace expression cannot be a dictionary comprehension or a set comprehension
                self.braceExpressionStack.append("{")
                self.parenOrBracketOpenedStack.append(0)
                self.pushLexerMode(Lexer.DEFAULT_MODE)
                break
            case PythonLexer.LPAR, PythonLexer.LSQB:
                // append the current brace expression with a "(" or a "["
                try self.appendToBraceExpression((self.curToken.getText() ?? ""))
                // https://peps.python.org/pep-0498/#lambdas-inside-expressions
                try self.incrementBraceDepth()
                break
            case PythonLexer.RPAR, PythonLexer.RSQB:
                // append the current brace expression with a ")" or a "]"
                try self.appendToBraceExpression((self.curToken.getText() ?? ""))
                try self.decrementBraceDepth()
                break
            case PythonLexer.COLON, PythonLexer.COLONEQUAL:
                // append the current brace expression with a ":" or a ":="
                try self.appendToBraceExpression((self.curToken.getText() ?? ""))
                try self.setLexerModeByCOLONorCOLONEQUALtoken()
                break
            case PythonLexer.RBRACE:
                try self.setLexerModeAfterRBRACEtoken()
                break
            default:
                // append the current brace expression with the current token text
                try self.appendToBraceExpression((self.curToken.getText() ?? ""))
        }
    }

    private func appendToBraceExpression(_ text: String) throws {
        if (self.braceExpressionStack.isEmpty) {
            throw IllegalStateException(description: "Cannot append to brace expression: stack is empty. (detected at line " + String(self.curToken.getLine()) + ")")
        }

        let top = self.braceExpressionStack.removeLast()
        self.braceExpressionStack.append(top + text)
    }

    private func incrementBraceDepth() throws { // increment the last element
        if (self.parenOrBracketOpenedStack.isEmpty) {
            throw IllegalStateException(description: "Cannot increment brace depth. (detected at line " + String(self.curToken.getLine()) + ")")
        }

        let top = self.parenOrBracketOpenedStack.removeLast()
        self.parenOrBracketOpenedStack.append(top + 1)
    }

    private func decrementBraceDepth() throws { // decrement the last element
        if (self.parenOrBracketOpenedStack.isEmpty) {
            throw IllegalStateException(description: "Cannot decrement brace depth: stack is empty. (detected at line " + String(self.curToken.getLine()) + ")")
        }

        let top = self.parenOrBracketOpenedStack.removeLast()
        if (top <= 0) {
            throw IllegalStateException(description: "Cannot decrement brace depth: depth is already zero. (detected at line " + String(self.curToken.getLine()) + ")")
        }

        self.parenOrBracketOpenedStack.append(top - 1)
    }

    private func setLexerModeAfterRBRACEtoken() throws {
        switch (self.currentLexerMode) {
            case Lexer.DEFAULT_MODE:
                try self.popLexerMode()
                try self.popByBRACE()
                break
            case PythonLexer.SQ1__FSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.SQ1__TSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.SQ1R_FSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.SQ1R_TSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.DQ1__FSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.DQ1__TSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.DQ1R_FSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.DQ1R_TSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.SQ3__FSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.SQ3__TSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.SQ3R_FSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.SQ3R_TSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.DQ3__FSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.DQ3__TSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.DQ3R_FSTRING_FORMAT_SPECIFICATION_MODE,
                 PythonLexer.DQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
                try self.popLexerMode()
                try self.popLexerMode()
                try self.popByBRACE()
                break
            default:
                self.reportLexerError("f-string: single '}' is not allowed")
        }
    }

    private func setLexerModeByISTRING_STARTtoken() { // ISTRING = interpolated string (FSTRING or TSTRING)
        let interpolatedStringPrefix = (self.curToken.getText() ?? "").lowercased()
        let newLexerMode = PythonLexerBase.LEXER_MODES_FOR_ISTRING_START[interpolatedStringPrefix]
        if let newLexerMode = newLexerMode {
            self.pushLexerMode(newLexerMode)
        } else {
            self.reportLexerError("internal error: unknown interpolated string literal prefix: " + (self.curToken.getText() ?? ""))
        }
    }

    private func setLexerModeByCOLONorCOLONEQUALtoken() throws {
        if (self.parenOrBracketOpenedStack.isEmpty) {
            throw IllegalStateException(description: "Cannot peek brace depth: stack is empty. (detected at line " + String(self.curToken.getLine()) + ")")
        }

        // Exit early when the current lexer mode indicates an open parenthesis/bracket
        let opened = self.parenOrBracketOpenedStack.last! != 0
        if (opened) {
            return
        }

        if (self.lexerModeStack.isEmpty) {
            throw IllegalStateException(description: "Cannot peek lexer mode: stack is empty. (detected at line " + String(self.curToken.getLine()) + ")")
        }

        // COLONEQUAL token will be replaced with a COLON token in processCurrentToken()
        let prevLexerMode = lexerModeStack.last!
        switch (prevLexerMode) { // check the previous lexer mode (the current is DEFAULT_MODE)
            case PythonLexer.SQ1__FSTRING_MODE, PythonLexer.SQ1__FSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.SQ1__FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.SQ1__TSTRING_MODE, PythonLexer.SQ1__TSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.SQ1__TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.SQ1R_FSTRING_MODE, PythonLexer.SQ1R_FSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.SQ1R_FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.SQ1R_TSTRING_MODE, PythonLexer.SQ1R_TSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.SQ1R_TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.DQ1__FSTRING_MODE, PythonLexer.DQ1__FSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.DQ1__FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.DQ1__TSTRING_MODE, PythonLexer.DQ1__TSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.DQ1__TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.DQ1R_FSTRING_MODE, PythonLexer.DQ1R_FSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.DQ1R_FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.DQ1R_TSTRING_MODE, PythonLexer.DQ1R_TSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.DQ1R_TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.SQ3__FSTRING_MODE, PythonLexer.SQ3__FSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.SQ3__FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.SQ3__TSTRING_MODE, PythonLexer.SQ3__TSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.SQ3__TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.SQ3R_FSTRING_MODE, PythonLexer.SQ3R_FSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.SQ3R_FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.SQ3R_TSTRING_MODE, PythonLexer.SQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.SQ3R_TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.DQ3__FSTRING_MODE, PythonLexer.DQ3__FSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.DQ3__FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.DQ3__TSTRING_MODE, PythonLexer.DQ3__TSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.DQ3__TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.DQ3R_FSTRING_MODE, PythonLexer.DQ3R_FSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.DQ3R_FSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            case PythonLexer.DQ3R_TSTRING_MODE, PythonLexer.DQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
                self.pushLexerMode(PythonLexer.DQ3R_TSTRING_FORMAT_SPECIFICATION_MODE) // continue in format spec. mode
                break
            default:
                break
        }
    }

    private func popByBRACE() throws {
        if (self.parenOrBracketOpenedStack.isEmpty) {
            throw IllegalStateException(description: "Cannot pop brace depth: stack is empty. (detected at line " + String(self.curToken.getLine()) + ")")
        }
        self.parenOrBracketOpenedStack.removeLast()

        if (self.braceExpressionStack.isEmpty) {
            throw IllegalStateException(description: "Cannot pop brace expression: stack is empty. (detected at line " + String(self.curToken.getLine()) + ")")
        }
        var parentBraceExpression = self.braceExpressionStack.removeLast()

        self.lastClosedBraceExpression = parentBraceExpression + "}"
        if (!self.braceExpressionStack.isEmpty) {
            // Extend the current brace expression by adding the previous expression
            parentBraceExpression = self.braceExpressionStack.removeLast()
            self.braceExpressionStack.append(parentBraceExpression + self.lastClosedBraceExpression)
        }
    }

    private func handleISTRING_MIDDLEtokenWithDoubleBrace() { // ISTRING = interpolated string (FSTRING or TSTRING)
        // replace the trailing double brace with a single brace and insert a hidden brace token
        let lastTwoChars = self.getLastTwoCharsOfTheCurTokenText()
        switch (lastTwoChars) {
            case "{{":
                self.trimLastCharAddPendingTokenSetCurToken(PythonLexer.LBRACE, "{", Lexer.HIDDEN)
                break
            case "}}":
                self.trimLastCharAddPendingTokenSetCurToken(PythonLexer.RBRACE, "}", Lexer.HIDDEN)
                break
            default:
                break
        }
    }

    private func handleISTRING_MIDDLEtokenWithQuoteAndLBrace() { // ISTRING = interpolated string (FSTRING or TSTRING)
        // replace the trailing     quote + left_brace with a quote     and insert an LBRACE token
        // replace the trailing backslash + left_brace with a backslash and insert an LBRACE token
        let lastTwoChars = self.getLastTwoCharsOfTheCurTokenText()
        switch (lastTwoChars) {
            case "\"{", "'{", "\\{":
                self.trimLastCharAddPendingTokenSetCurToken(PythonLexer.LBRACE, "{", Lexer.DEFAULT_TOKEN_CHANNEL)
                break
            default:
                break
        }
    }

    private func getLastTwoCharsOfTheCurTokenText() -> String {
        let text = (self.curToken.getText() ?? "")
        return String(String.UnicodeScalarView(text.unicodeScalars.suffix(2)))
    }

    private func trimLastCharAddPendingTokenSetCurToken(_ tokenType: Int, _ tokenText: String, _ channel: Int) {
        // trim the last char and add the modified curToken to the pendingTokenQueue
        let curTokenText = (self.curToken.getText() ?? "")
        var tokenTextWithoutLastChar = curTokenText
        tokenTextWithoutLastChar.unicodeScalars.removeLast()
        let token = CommonToken(self.curToken)
        token.setText(tokenTextWithoutLastChar)
        token.setStopIndex(token.getStopIndex() - 1)
        self.addPendingToken(token)

        self.createNewCurrentTokenInstance(tokenType, tokenText, channel) // set curToken
    }

    private func handleCOLONEQUALtokenInIString() { // ISTRING = interpolated string (FSTRING or TSTRING)
        if (!self.lexerModeStack.isEmpty &&
            self.parenOrBracketOpenedStack.last! == 0) {

            // In an f/t-string, the walrus operator (:=) is only allowed inside parentheses.
            // If used outside, split the COLONEQUAL token into a COLON
            // (used as a format specifier instead of a walrus operator),
            // and move the equal sign to the beginning of the next token (FSTRING_MIDDLE or TSTRING_MIDDLE).
            var colonequalToken = CommonToken(self.curToken)
            colonequalToken.setType(PythonLexer.COLON)
            colonequalToken.setText(":")
            colonequalToken.setStopIndex(colonequalToken.getStartIndex())
            self.curToken = colonequalToken

            switch (self.laToken.getType()) {
                case PythonLexer.FSTRING_MIDDLE, PythonLexer.TSTRING_MIDDLE:
                    colonequalToken = CommonToken(self.laToken)
                    colonequalToken.setText("=" + (colonequalToken.getText() ?? ""))
                    colonequalToken.setStartIndex(colonequalToken.getStartIndex() - 1)
                    colonequalToken.setCharPositionInLine(colonequalToken.getCharPositionInLine() - 1)
                    self.laToken = colonequalToken
                    break
                default:
                    self.addPendingToken(self.curToken)
                    self.createNewCurrentTokenInstance(self.activeInterpolatedStringMiddleTokenType, "=", Lexer.DEFAULT_TOKEN_CHANNEL)
            }
        }
        self.addPendingToken(self.curToken)
    }

    private func createNewCurrentTokenInstance(_ tokenType: Int, _ tokenText: String, _ channel: Int) {
        let token = CommonToken(self.curToken)
        token.setType(tokenType)
        token.setText(tokenText)
        token.setChannel(channel)
        token.setCharPositionInLine(token.getCharPositionInLine() + 1)
        token.setStartIndex(token.getStartIndex() + 1)
        token.setStopIndex(token.getStartIndex())
        self.curToken = token
    }

    // ===================== Lexer‑Mode Management =====================
    // Manages the custom lexer mode stack used for interpolated strings.
    // Provides controlled push/pop operations independent of ANTLR’s
    // internal mode stack to ensure correct behavior in complex IString flows.

    private func pushLexerMode(_ mode: Int) {
        self.pushMode(mode)
        self.lexerModeStack.append(self.currentLexerMode)
        self.currentLexerMode = mode
    }

    private func popLexerMode() throws {
        if (self.lexerModeStack.isEmpty) {
            throw IllegalStateException(description: "Cannot pop lexer mode: stack is empty. (detected at line " + String(self.curToken.getLine()) + ")")
        }

        _ = try self.popMode()
        self.currentLexerMode = self.lexerModeStack.removeLast()
    }

    // ===================== Format‑Specifier Handling =====================

    private func handleFORMAT_SPECIFICATION_MODE() throws {
        if (self.lexerModeStack.isEmpty || self.laToken.getType() != PythonLexer.RBRACE) {
            return
        }

        // insert an empty FSTRING_MIDDLE or TSTRING_MIDDLE token instead of the missing format specification
        switch (self.curToken.getType()) {
            case PythonLexer.COLON:
                self.createAndAddPendingToken(self.laToken, self.activeInterpolatedStringMiddleTokenType, "")
                break
            case PythonLexer.RBRACE:
                // only when the previous brace expression is not a dictionary comprehension or set comprehension
                if !(try PythonLexerBase.isValid_DictionaryOr_SetComprehension_Expression(self.lastClosedBraceExpression)) {
                    self.createAndAddPendingToken(self.laToken, self.activeInterpolatedStringMiddleTokenType, "")
                }
                break
            default:
                break
        }
    }

    // Determines whether the collected brace expression forms a dictionary or set
    // comprehension. Used to enforce Python’s rule that outermost f-string brace
    // expressions cannot be comprehensions.
    private static func isValid_DictionaryOr_SetComprehension_Expression(_ code: String) throws -> Bool {
        let inputStream = ANTLRInputStream(code)
        let lexer = PythonLexer(inputStream)
        let tokenStream = CommonTokenStream(lexer)
        var parser = try PythonParser(tokenStream)

        // Disable error listeners to suppress console output
        lexer.removeErrorListeners()
        parser.removeErrorListeners()

        _ = try parser.dictcomp() // Try parsing as dictionary comprehension
        if (parser.getNumberOfSyntaxErrors() == 0) {
            return true
        }

        try tokenStream.seek(0)
        parser = try PythonParser(tokenStream)
        parser.removeErrorListeners()
        _ = try parser.setcomp() // Try parsing as set comprehension
        return parser.getNumberOfSyntaxErrors() == 0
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
