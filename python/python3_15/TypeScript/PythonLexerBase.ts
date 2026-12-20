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
 * Project      : A helper class for an ANTLR4 Python lexer grammar that assists in tokenizing indentation,
 *                interpolated strings, and encoding declaration.
 *
 * Developed by : Robert Einhorn, robert.einhorn.hu@gmail.com
 *
 */

import { CharStream, CharStreams, CommonTokenStream, Token, CommonToken, Lexer } from "antlr4";
import PythonLexer from "./PythonLexer.js";
import PythonParser from "./PythonParser.js";

export default abstract class PythonLexerBase extends Lexer {
	// default encoding for Python 3 source files without an encoding declaration (PEP 3120)
    public static readonly DEFAULT_ENCODING: string = "utf-8";

    private static readonly TAB_LENGTH = 8;
    private static readonly ERR_TXT = " ERROR: ";
    private static readonly LEXER_MODES_FOR_ISTRING_START: Map<string, number> = new Map<string, number>();

    private sourceEncoding = "";

    // Indentation handling
    private indentationLengthStack: number[] = [];

    // Queued tokens waiting to be emitted to the token stream
    private pendingTokenQueue: Token[] = [];
    private previousPendingTokenType = 0;
    private lastPendingTokenTypeFromDefaultChannel = 0;

    // Parenthesis / bracket / brace counts
    private openParenBracketBraceCount = 0;
    private parenOrBracketOpenedStack: number[] = [];
    private braceExpressionStack: string[] = [];
    private lastClosedBraceExpression = "";

    // Current interpolated STRING_MIDDLE token type (FSTRING_MIDDLE or TSTRING_MIDDLE)
    private activeInterpolatedStringMiddleTokenType = 0;

    // We reimplement mode/modeStack because not all runtimes expose _mode/_modeStack
    private currentLexerMode = 0; // Lexer.DEFAULT_MODE
    private lexerModeStack: number[] = [];

    // Current / lookahead tokens
    private curToken!: Token;
    private laToken!:  Token;

    protected constructor(input: CharStream) {
        super(input);
        this.init();
    }

    public reset(): void {
        super.reset();
        this.init();
    }

    private init(): void {
        this.sourceEncoding = "";
        this.indentationLengthStack = [];
        this.pendingTokenQueue = [];
        this.previousPendingTokenType = 0;
        this.lastPendingTokenTypeFromDefaultChannel = 0;
        this.openParenBracketBraceCount = 0;
        this.parenOrBracketOpenedStack = [];
        this.braceExpressionStack = [];
        this.lastClosedBraceExpression = "";
        this.activeInterpolatedStringMiddleTokenType = 0;
        this.currentLexerMode = Lexer.DEFAULT_MODE;
        this.lexerModeStack = [];
        this.curToken = null!;
        this.laToken = null!;
    }

    /**
     * Sets the encoding to emit an ENCODING token at the start of the token stream.
     * Leave empty if not needed (e.g., when parsing from string).
     *
     * @param encoding - The encoding (e.g., "utf-8"), or empty string to disable ENCODING token.
     */
    public setEncoding(encoding: string): void {
        this.sourceEncoding = encoding;
    }

    public nextToken(): Token { // Reading the input stream until EOF is reached
        this.processCurrentToken();
        return this.pendingTokenQueue.shift() ?? this.getErrortoken(); /* .pollFirst() */; // Add the queued token to the token stream
    }

    private processCurrentToken(): void {
        if (this.previousPendingTokenType === PythonLexer.EOF) { return; }

        this.setCurrentAndLookAheadTokens();
        if (this.indentationLengthStack.length === 0) { // We're at the first token
            this.handleStartOfInput();
        }

        switch (this.curToken.type) {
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
            case PythonLexer.FSTRING_MIDDLE:
            case PythonLexer.TSTRING_MIDDLE:
                this.handleISTRING_MIDDLEtokenWithDoubleBrace(); // does not affect the opened field
                this.addPendingToken(this.curToken);
                break;
            case PythonLexer.COLONEQUAL:
                this.handleCOLONEQUALtokenInIString();
                break;
            case PythonLexer.ERRORTOKEN:
                this.reportLexerError(`token recognition error at: '${this.curToken.text}'`);
                this.addPendingToken(this.curToken);
                break;
            case PythonLexer.EOF:
                this.handleEOFtoken();
                break;
            default:
                this.addPendingToken(this.curToken);
        }
        this.handleFORMAT_SPECIFICATION_MODE();
    }

    private setCurrentAndLookAheadTokens(): void {
        this.curToken = this.laToken == null
            ? super.nextToken()
            : this.laToken;

        this.normalizeCurToken(); // Do not use laToken in this method or any of its submethods — it hasn't been set yet!

        this.laToken = this.curToken.type === PythonLexer.EOF
            ? this.curToken
            : super.nextToken();
    }

    // ===================== Leading‑Token Preprocessing =====================
    // Handles BOM skipping, ENCODING token insertion, suppression of leading
    // NEWLINE tokens, and validation of the first INDENT before normal token
    // processing begins.

    private handleStartOfInput(): void {
        // - initialize indent stack with a default 0 indentation length
        // - skip BOM token
        // - insert ENCODING token (if any)
        // - hide leading NEWLINE(s)
        // - insert leading INDENT if first statement is indented

        // The initial indentation length is never popped.
        this.indentationLengthStack.push(0);

        if (this.curToken.type === PythonLexer.BOM) {
            this.setCurrentAndLookAheadTokens();
        }
        this.insertENCODINGtoken();

        while (this.curToken.type !== PythonLexer.EOF) {
            if (this.curToken.channel === Token.DEFAULT_CHANNEL) {
                if (this.curToken.type === PythonLexer.NEWLINE) {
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
        } // continue the processing of the EOF token with processCurrentToken()
    }

    private insertENCODINGtoken(): void { // https://peps.python.org/pep-0263/
        if (this.sourceEncoding === '') { return; }

        const encodingToken: Token = this.curToken.clone();
        encodingToken.type = PythonLexer.ENCODING;
        encodingToken.channel = Token.HIDDEN_CHANNEL;
        encodingToken.start = 0;
        encodingToken.stop = 0;
        encodingToken.text = this.sourceEncoding;
        encodingToken.line = 0;
        encodingToken.column = -1;
        this.addPendingToken(encodingToken);
    }

    private insertLeadingIndentToken(): void {
        if (this.previousPendingTokenType === PythonLexer.WS) {
            const prevToken: Token = this.pendingTokenQueue.at(-1) ?? this.getErrortoken(); /* stack peek */ // WS token
            if (this.getIndentationLength(prevToken.text) !== 0) { // there is an "indentation" before the first statement
                const errMsg: string = "first statement indented";
                this.reportLexerError(errMsg);
                // insert an INDENT token before the first statement to trigger an 'unexpected indent' error later in the parser
                this.createAndAddPendingToken(this.curToken, PythonLexer.INDENT, PythonLexerBase.ERR_TXT + errMsg);
            }
        }
    }

    // ===================== Indentation Handling =====================
    // Processes NEWLINE tokens, computes indentation length from leading
    // whitespace, manages the INDENT/DEDENT stack, emits the appropriate
    // indentation tokens, and detects inconsistent mixing of tabs and spaces

    private handleNEWLINEtoken(): void {
        if (this.lexerModeStack.length > 0) { // for multi line f/t-string literals
            this.addPendingToken(this.curToken);
            return;
        }

        if (this.openParenBracketBraceCount > 0) { // We're in an implicit line joining, ignore the current NEWLINE token
            this.hideAndAddPendingToken(this.curToken);
            return;
        }

        const nlToken: Token = this.curToken.clone(); // save the current NEWLINE token
        const isLookingAhead: boolean = this.laToken.type === PythonLexer.WS;
        if (isLookingAhead) {
            this.setCurrentAndLookAheadTokens(); // set the next two tokens
        }

        switch (this.laToken.type) {
            case PythonLexer.NEWLINE: // We're before a blank line
            case PythonLexer.COMMENT: // We're before a comment
                this.hideAndAddPendingToken(nlToken);
                if (isLookingAhead) {
                    this.addPendingToken(this.curToken); // WS token
                }
                break;
            default:
                this.addPendingToken(nlToken);
                if (isLookingAhead) { // We're on whitespace(s) followed by a statement
                    this.addPendingToken(this.curToken); // WS token
                    const indentationLength = this.getIndentationLength(this.curToken.text);
                    this.insertIndentOrDedentToken(indentationLength); // may insert INDENT token or DEDENT token(s)
                } else { // We're at a newline followed by a statement (there is no whitespace before the statement)
                    this.insertIndentOrDedentToken(0); // may insert DEDENT token(s)
                }
        }
    }

    private insertIndentOrDedentToken(indentLength: number): void {
        let previousIndentLength: number = this.indentationLengthStack.at(-1) ?? 0; // peek
        if (indentLength > previousIndentLength) {
            this.createAndAddPendingToken(this.laToken, PythonLexer.INDENT, null);
            this.indentationLengthStack.push(indentLength);
            return;
        }

        while (indentLength < previousIndentLength) { // more than 1 DEDENT token may be inserted to the token stream
            this.indentationLengthStack.pop();
            previousIndentLength = this.indentationLengthStack.at(-1) ?? 0; // peek
            if (indentLength <= previousIndentLength) {
                this.createAndAddPendingToken(this.laToken, PythonLexer.DEDENT, null);
            } else {
                this.reportError("inconsistent dedent");
            }
        }
    }

    private getIndentationLength(indentText: string): number { // the indentText may contain spaces, tabs or form feeds
        let length: number = 0;

        if (this.laToken.type !== PythonLexer.EOF) {
            for (const ch of indentText) {
                switch (ch) {
                    case ' ': // space
                        length ++;
                        break;
                    case '\t':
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

    // ===================== IString Processing =====================
    // Handles f- and t-string interpolation, including prefix detection,
    // ISTRING_MIDDLE token rewriting, escaped brace handling ({{ and }}),
    // quote+brace boundary cases, format-specifier mode transitions,
    // and brace-expression accumulation inside interpolated segments.

    private normalizeCurToken(): void {
        switch (this.curToken.type) {
            case PythonLexer.FSTRING_START:
                this.activeInterpolatedStringMiddleTokenType = PythonLexer.FSTRING_MIDDLE;
                this.setLexerModeByISTRING_STARTtoken();
                return;
            case PythonLexer.TSTRING_START:
                this.activeInterpolatedStringMiddleTokenType = PythonLexer.TSTRING_MIDDLE;
                this.setLexerModeByISTRING_STARTtoken();
                return;
            case PythonLexer.FSTRING_MIDDLE:
            case PythonLexer.TSTRING_MIDDLE:
                this.handleISTRING_MIDDLEtokenWithQuoteAndLBrace(); // affect the opened field
                switch (this.curToken.type) {
                    case PythonLexer.FSTRING_MIDDLE:
                    case PythonLexer.TSTRING_MIDDLE:
                        return; // No curToken exchange happened
                }
                break;
            case PythonLexer.FSTRING_END:
            case PythonLexer.TSTRING_END:
                this.popLexerMode();
                return;
            default:
                if (this.lexerModeStack.length === 0) {
                    return; // Not in f/t-string mode
                }
        }
        this.processBraceExpression();
    }

    private processBraceExpression(): void {
        switch (this.curToken.type) { // the following tokens can only come from default mode (after an LBRACE in f/t-string)
            case PythonLexer.NEWLINE:
                // append the current brace expression with the current newline
                this.appendToBraceExpression(this.curToken.text);
                this.curToken.channel = Token.HIDDEN_CHANNEL;
                break;
            case PythonLexer.LBRACE:
                // the outermost brace expression cannot be a dictionary comprehension or a set comprehension
                this.braceExpressionStack.push("{");
                this.parenOrBracketOpenedStack.push(0);
                this.pushLexerMode(Lexer.DEFAULT_MODE);
                break;
            case PythonLexer.LPAR:
            case PythonLexer.LSQB:
                // append the current brace expression with a "(" or a "["
                this.appendToBraceExpression(this.curToken.text);
                // https://peps.python.org/pep-0498/#lambdas-inside-expressions
                this.incrementBraceDepth();
                break;
            case PythonLexer.RPAR:
            case PythonLexer.RSQB:
                // append the current brace expression with a ")" or a "]"
                this.appendToBraceExpression(this.curToken.text);
                this.decrementBraceDepth();
                break;
            case PythonLexer.COLON:
            case PythonLexer.COLONEQUAL:
                // append the current brace expression with a ":" or a ":="
                this.appendToBraceExpression(this.curToken.text);
                this.setLexerModeByCOLONorCOLONEQUALtoken();
                break;
            case PythonLexer.RBRACE:
                this.setLexerModeAfterRBRACEtoken();
                break;
            default:
                // append the current brace expression with the current token text
                this.appendToBraceExpression(this.curToken.text);
        }
    }

    private appendToBraceExpression(text: string): void {
        const top: string = this.braceExpressionStack.pop() ?? "";
        if (top === "") { throw new Error(`Cannot append to brace expression. (detected at line ${this.curToken.line})`); }

        this.braceExpressionStack.push(top + text);
    }

    private incrementBraceDepth(): void { // increment the last element (stack peek + 1)
        const top: number = this.parenOrBracketOpenedStack.pop() ?? -1;
        if (top === -1) { throw new Error(`Cannot increment brace depth. (detected at line ${this.curToken.line})`); }

        this.parenOrBracketOpenedStack.push(top + 1);
    }

    private decrementBraceDepth(): void { // decrement the last element (stack peek - 1)
        const top: number = this.parenOrBracketOpenedStack.pop() ?? -1;
        if (top <= 0) { throw new Error(`Cannot decrement brace depth. (detected at line ${this.curToken.line})`); }

        this.parenOrBracketOpenedStack.push(top - 1);
    }

    private setLexerModeAfterRBRACEtoken(): void {
        switch (this.currentLexerMode) {
            case Lexer.DEFAULT_MODE:
                this.popLexerMode();
                this.popByBRACE();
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
                this.popLexerMode();
                this.popLexerMode();
                this.popByBRACE();
                break;
            default:
                this.reportLexerError("f-string: single '}' is not allowed");
        }
    }

    private setLexerModeByISTRING_STARTtoken(): void { // ISTRING = interpolated string (FSTRING or TSTRING)
        if (PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.size === 0) {
            PythonLexerBase.initLexerModesForIStringStart();
        }

        const interpolatedStringPrefix: string = this.curToken.text.toLowerCase();
        if (PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.has(interpolatedStringPrefix)) {
            const newLexerMode: number = PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.get(interpolatedStringPrefix) ?? -1;
            this.pushLexerMode(newLexerMode);
        } else {
            this.reportLexerError(
                "internal error: unknown interpolated string literal prefix: " + this.curToken.text
            );
        }
    }

    private static initLexerModesForIStringStart(): void {
        // f-strings
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("f'", PythonLexer.SQ1__FSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("rf'", PythonLexer.SQ1R_FSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("fr'", PythonLexer.SQ1R_FSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("f\"", PythonLexer.DQ1__FSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("rf\"", PythonLexer.DQ1R_FSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("fr\"", PythonLexer.DQ1R_FSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("f'''", PythonLexer.SQ3__FSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("rf'''", PythonLexer.SQ3R_FSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("fr'''", PythonLexer.SQ3R_FSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("f\"\"\"", PythonLexer.DQ3__FSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("rf\"\"\"", PythonLexer.DQ3R_FSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("fr\"\"\"", PythonLexer.DQ3R_FSTRING_MODE);

        // t-strings
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("t'", PythonLexer.SQ1__TSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("rt'", PythonLexer.SQ1R_TSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("tr'", PythonLexer.SQ1R_TSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("t\"", PythonLexer.DQ1__TSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("rt\"", PythonLexer.DQ1R_TSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("tr\"", PythonLexer.DQ1R_TSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("t'''", PythonLexer.SQ3__TSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("rt'''", PythonLexer.SQ3R_TSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("tr'''", PythonLexer.SQ3R_TSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("t\"\"\"", PythonLexer.DQ3__TSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("rt\"\"\"", PythonLexer.DQ3R_TSTRING_MODE);
        PythonLexerBase.LEXER_MODES_FOR_ISTRING_START.set("tr\"\"\"", PythonLexer.DQ3R_TSTRING_MODE);
    }

    private setLexerModeByCOLONorCOLONEQUALtoken(): void {
        const parenOrBracketOpened: number = this.parenOrBracketOpenedStack.at(-1) ?? -1; /* stack peek */
        if (parenOrBracketOpened === -1) { throw new Error(`Cannot peek parenthesis/bracket depth. (detected at line ${this.curToken.line})`); }

        // Exit early when the current lexer mode indicates an open parenthesis/bracket
        if (parenOrBracketOpened > 0) {
            return;
        }

        const prevLexerMode: number = this.lexerModeStack.at(-1) ?? -1; /* stack peek */
        if (prevLexerMode === -1) { throw new Error(`Cannot peek lexer mode. (detected at line ${this.curToken.line})`); }

        // COLONEQUAL token will be replaced with a COLON token in processCurrentToken()
        switch (prevLexerMode) {
            case PythonLexer.SQ1__FSTRING_MODE:
            case PythonLexer.SQ1__FSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.SQ1__FSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.SQ1__TSTRING_MODE:
            case PythonLexer.SQ1__TSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.SQ1__TSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.SQ1R_FSTRING_MODE:
            case PythonLexer.SQ1R_FSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.SQ1R_FSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.SQ1R_TSTRING_MODE:
            case PythonLexer.SQ1R_TSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.SQ1R_TSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.DQ1__FSTRING_MODE:
            case PythonLexer.DQ1__FSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.DQ1__FSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.DQ1__TSTRING_MODE:
            case PythonLexer.DQ1__TSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.DQ1__TSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.DQ1R_FSTRING_MODE:
            case PythonLexer.DQ1R_FSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.DQ1R_FSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.DQ1R_TSTRING_MODE:
            case PythonLexer.DQ1R_TSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.DQ1R_TSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.SQ3__FSTRING_MODE:
            case PythonLexer.SQ3__FSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.SQ3__FSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.SQ3__TSTRING_MODE:
            case PythonLexer.SQ3__TSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.SQ3__TSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.SQ3R_FSTRING_MODE:
            case PythonLexer.SQ3R_FSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.SQ3R_FSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.SQ3R_TSTRING_MODE:
            case PythonLexer.SQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.SQ3R_TSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.DQ3__FSTRING_MODE:
            case PythonLexer.DQ3__FSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.DQ3__FSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.DQ3__TSTRING_MODE:
            case PythonLexer.DQ3__TSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.DQ3__TSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.DQ3R_FSTRING_MODE:
            case PythonLexer.DQ3R_FSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.DQ3R_FSTRING_FORMAT_SPECIFICATION_MODE);
                break;

            case PythonLexer.DQ3R_TSTRING_MODE:
            case PythonLexer.DQ3R_TSTRING_FORMAT_SPECIFICATION_MODE:
                this.pushLexerMode(PythonLexer.DQ3R_TSTRING_FORMAT_SPECIFICATION_MODE);
                break;
        }
    }

    private popByBRACE(): void {
        if (this.parenOrBracketOpenedStack.length <= 0) { throw new Error(`Cannot pop brace depth: stack is empty. (detected at line ${this.curToken.line})`); }
        this.parenOrBracketOpenedStack.pop();

        let parentBraceExpression: string = this.braceExpressionStack.pop() ?? "";
        if (parentBraceExpression === "") { throw new Error(`Cannot pop brace expression. (detected at line ${this.curToken.line})`); }

        this.lastClosedBraceExpression = parentBraceExpression + "}";
        if (this.braceExpressionStack.length > 0) {
            // Extend the current brace expression by adding the previous expression
            parentBraceExpression = this.braceExpressionStack.pop() ?? "";
            if (parentBraceExpression === "") { throw new Error(`Cannot pop brace expression. (detected at line ${this.curToken.line})`); }

            this.braceExpressionStack.push(parentBraceExpression + this.lastClosedBraceExpression);
        }
    }

    private handleISTRING_MIDDLEtokenWithDoubleBrace(): void { // ISTRING = interpolated string (FSTRING or TSTRING)
        // Replace the trailing double brace with a single brace and insert a hidden brace token
        const lastTwoChars: string = this.getLastTwoCharsOfTheCurTokenText();
        switch (lastTwoChars) {
            case "{{":
                this.trimLastCharAddPendingTokenSetCurToken(PythonLexer.LBRACE, "{", Token.HIDDEN_CHANNEL);
                break;
            case "}}":
                this.trimLastCharAddPendingTokenSetCurToken(PythonLexer.RBRACE, "}", Token.HIDDEN_CHANNEL);
                break;
        }
    }

    private handleISTRING_MIDDLEtokenWithQuoteAndLBrace(): void { // ISTRING = interpolated string (FSTRING or TSTRING)
        // Replace the trailing quote + left_brace with a quote and insert an LBRACE token
        // Replace the trailing backslash + left_brace with a backslash and insert an LBRACE token
        const lastTwoChars: string = this.getLastTwoCharsOfTheCurTokenText();
        switch (lastTwoChars) {
            case "\"{":
            case "'{":
            case "\\{":
                this.trimLastCharAddPendingTokenSetCurToken(PythonLexer.LBRACE, "{", Token.DEFAULT_CHANNEL);
                break;
        }
    }

    private getLastTwoCharsOfTheCurTokenText(): string {
        const text = this.curToken.text;
        return text.length <= 2 ? text : text.slice(-2);
    }

    private trimLastCharAddPendingTokenSetCurToken(tokenType: number, tokenText: string, channel: number): void {
        // Trim the last char and add the modified curToken to the pendingTokenQueue
        const tokenTextWithoutLastChar: string = this.curToken.text.slice(0, -1);
        this.curToken.text = tokenTextWithoutLastChar;
        this.curToken.stop -= 1;
        this.addPendingToken(this.curToken);

        this.createNewCurrentTokenInstance(tokenType, tokenText, channel); // Set curToken
    }

    private handleCOLONEQUALtokenInIString(): void { // ISTRING = interpolated string (FSTRING or TSTRING)
        if (this.lexerModeStack.length > 0 &&
            this.parenOrBracketOpenedStack.at(-1) === 0) { // stack peek === 0

            // In an f-string, the walrus operator (:=) is only allowed inside parentheses.
            // If used outside, split the COLONEQUAL token into a COLON
            // (used as a format specifier instead of a walrus operator),
            // and move the equal sign to the beginning of the next token (FSTRING_MIDDLE or TSTRING_MIDDLE).
            this.curToken.type = PythonLexer.COLON;
            this.curToken.text = ":";
            this.curToken.stop = this.curToken.start;

            switch (this.laToken.type) {
                case PythonLexer.FSTRING_MIDDLE:
                case PythonLexer.TSTRING_MIDDLE: {
                    this.laToken.text = "=" + this.laToken.text;
                    this.laToken.start -= 1;
                    this.laToken.column -= 1;
                    break;
                }
                default: {
                    this.addPendingToken(this.curToken);
                    this.createNewCurrentTokenInstance(this.activeInterpolatedStringMiddleTokenType, "=", Token.DEFAULT_CHANNEL);
                }
            }
        }
        this.addPendingToken(this.curToken);
    }

    private createNewCurrentTokenInstance(tokenType: number, tokenText: string, channel: number): void {
        const token: CommonToken = this.curToken.clone();
        token.type = tokenType;
        token.text = tokenText;
        token.channel = channel;
        token.column += 1;
        token.start += 1;
        token.stop = token.start;
        this.curToken = token;
    }

    // ===================== Lexer‑Mode Management =====================
    // Manages the custom lexer mode stack used for interpolated strings.
    // Provides controlled push/pop operations independent of ANTLR’s
    // internal mode stack to ensure correct behavior in complex IString flows.

    private pushLexerMode(mode: number): void {
        this.pushMode(mode);
        this.lexerModeStack.push(this.currentLexerMode);
        this.currentLexerMode = mode;
    }

    private popLexerMode(): void {
        this.popMode();
        this.currentLexerMode = this.lexerModeStack.pop() ?? -1;
        if (this.currentLexerMode === -1) { throw new Error(`Cannot pop lexer mode. (detected at line ${this.curToken.line})`); }
    }

    // ===================== Format‑Specifier Handling =====================

    private handleFORMAT_SPECIFICATION_MODE(): void {
        if (this.lexerModeStack.length === 0 || this.laToken.type !== PythonLexer.RBRACE) {
            return;
        }

        // insert an empty FSTRING_MIDDLE or TSTRING_MIDDLE token instead of the missing format specification
        switch (this.curToken.type) {
            case PythonLexer.COLON:
                this.createAndAddPendingToken(this.laToken, this.activeInterpolatedStringMiddleTokenType, "");
                break;
            case PythonLexer.RBRACE:
                // only when the previous brace expression is not a dictionary comprehension or set comprehension
                if (!this.isValid_DictionaryOrSet_ComprehensionExpression(this.lastClosedBraceExpression)) {
                    this.createAndAddPendingToken(this.laToken, this.activeInterpolatedStringMiddleTokenType, "");
                }
                break;
        }
    }

    // Determines whether the collected brace expression forms a dictionary or set
    // comprehension. Used to enforce Python’s rule that outermost f-string brace
    // expressions cannot be comprehensions.
    private isValid_DictionaryOrSet_ComprehensionExpression(code: string): boolean {
        const inputStream: CharStream = CharStreams.fromString(code);
        const lexer: PythonLexer = new PythonLexer(inputStream);
        const tokenStream: CommonTokenStream = new CommonTokenStream(lexer);
        let parser = new PythonParser(tokenStream);

        // Disable error listeners to suppress console output
        lexer.removeErrorListeners();
        parser.removeErrorListeners();

        parser.dictcomp(); // Try parsing as dictionary comprehension
        if (parser.syntaxErrorsCount === 0) {
            return true;
        }

        (tokenStream as any).seek(0); // seek method is not declared in CommonTokenStream.d.ts
        parser = new PythonParser(tokenStream);
        parser.removeErrorListeners();
        parser.setcomp(); // Try parsing as set comprehension
        return parser.syntaxErrorsCount === 0;
    }

    // ===================== Trailing‑Token Finalization =====================
    // Handles end-of-input cleanup, including emission of remaining DEDENT tokens,
    // final NEWLINE normalization, and generation of the EOF token to properly
    // terminate the logical token stream.

    private insertTrailingTokens(): void {
        switch (this.lastPendingTokenTypeFromDefaultChannel) {
            case PythonLexer.NEWLINE:
            case PythonLexer.DEDENT:
                break; // no trailing NEWLINE token is needed
            default:
                // insert an extra trailing NEWLINE token that serves as the end of the last statement
                this.createAndAddPendingToken(this.laToken, PythonLexer.NEWLINE, null); // laToken is EOF
        }
        this.insertIndentOrDedentToken(0); // Now insert as much trailing DEDENT tokens as needed
    }

    private handleEOFtoken(): void {
        if (this.lastPendingTokenTypeFromDefaultChannel > 0) {
            // there was a statement in the input (leading NEWLINE tokens are hidden)
            this.insertTrailingTokens();
        }
        this.addPendingToken(this.curToken);
    }

    // ===================== Pending‑Token Management =====================
    // Manages the queue of pending tokens, including emission of normal and hidden
    // tokens, preserving correct output order for the token stream.

    private hideAndAddPendingToken(originalToken: Token): void {
        originalToken.channel = Token.HIDDEN_CHANNEL;
        this.addPendingToken(originalToken);
    }

    private createAndAddPendingToken(originalToken: Token, tokenType: number, tokenText: string | null): void {
        const token: Token = originalToken.clone();
        token.type = tokenType;
        token.channel = Token.DEFAULT_CHANNEL;
        token.stop = originalToken.start - 1;
        token.text = tokenText ?? `<${PythonLexer.symbolicNames[tokenType] ?? ""}>`;

        this.addPendingToken(token);
    }

    private getErrortoken(): Token {
        const errorToken: Token = this.curToken.clone();
        errorToken.type = PythonLexer.ERRORTOKEN;
        errorToken.channel = Token.DEFAULT_CHANNEL;
        errorToken.text = "ERROR";
        return errorToken;
    }

    private addPendingToken(token: Token): void {
        // save the last pending token type because the pendingTokenQueue can be empty by the nextToken()
        this.previousPendingTokenType = token.type;
        if (token.channel === Token.DEFAULT_CHANNEL) {
            this.lastPendingTokenTypeFromDefaultChannel = this.previousPendingTokenType;
        }
        this.pendingTokenQueue.push(token) /* .addLast(token) */;
    }

    // ===================== Error Reporting & Diagnostics =====================
    // Provides consistent lexer-level error reporting, including generation of
    // ERRORTOKEN instances, construction of human-readable diagnostic messages,
    // and insertion of error markers into the token stream to ensure that the
    // parser receives accurate context for recovery.

    private reportLexerError(errMsg: string): void {
        this.getErrorListener().syntaxError(this, this.curToken.type, this.curToken.line, this.curToken.column, " LEXER" + PythonLexerBase.ERR_TXT + errMsg, undefined);
    }

    private reportError(errMsg: string): void {
        this.reportLexerError(errMsg);

        this.createAndAddPendingToken(this.laToken, PythonLexer.ERRORTOKEN, PythonLexerBase.ERR_TXT + errMsg);
        // the ERRORTOKEN also triggers a parser error
    }
}