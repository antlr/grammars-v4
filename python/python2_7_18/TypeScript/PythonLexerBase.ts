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

import { CharStream, Token, Lexer } from "antlr4";
import PythonLexer from "./PythonLexer.js";

export default abstract class PythonLexerBase extends Lexer {
    // default encoding name for Python 2 source files without an encoding declaration (PEP 263)
    public static readonly DEFAULT_ENCODING: string = "ASCII";

    private static readonly TAB_LENGTH = 8;
    private static readonly ERR_TXT = " ERROR: ";

    private sourceEncoding = "";

    // Indentation handling
    private indentationLengthStack: number[] = [];

    // Queued tokens waiting to be emitted to the token stream
    private pendingTokenQueue: Token[] = [];
    private previousPendingTokenType = 0;
    private lastPendingTokenTypeFromDefaultChannel = 0;

    // Parenthesis / bracket / brace counts
    private openParenBracketBraceCount = 0;

    // State flags for tracking a "from __future__ import ..." statement.
    private is_from = false;
    private is_from_future = false;
    private is_from_future_import = false;
    private has_from_future_import_print_function = false;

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
        this.is_from = false;
        this.is_from_future = false;
        this.is_from_future_import = false;
        this.has_from_future_import_print_function = false;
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
        if (this.previousPendingTokenType === PythonLexer.EOF) { return };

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
            case PythonLexer.NAME:
                if (this.is_from_future_import && this.curToken.text === "print_function") {
                    this.has_from_future_import_print_function = true;
                } else if (this.is_from && this.curToken.text === "__future__") {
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
                this.reportLexerError(`token recognition error at: "${this.curToken.text}"`);
                this.addPendingToken(this.curToken);
                break;
            case PythonLexer.EOF:
                this.handleEOFtoken();
                break;
            default:
                this.addPendingToken(this.curToken);
        }
    }

    private setCurrentAndLookAheadTokens(): void {
        this.curToken = this.laToken == null
            ? super.nextToken()
            : this.laToken;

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

    private processEndOfFromStatement(): void {
        if (this.is_from) {
            this.is_from = false;
            this.is_from_future = false;
            this.is_from_future_import = false;
        }
    }
    private normalizePrintToken(): void {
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

    private handleNEWLINEtoken(): void {
        if (this.openParenBracketBraceCount == 0) {
            this.processEndOfFromStatement();
        } else if (this.openParenBracketBraceCount > 0) { // We're in an implicit line joining, ignore the current NEWLINE token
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