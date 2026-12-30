// A port of CSharp/CSharpLexerBase.cs. Keep the two in step: change both, in the same way.
// The comments that explain the scanning are in the C# version. This is the TypeScript port, for the antlr4ng runtime.

import { CharStream, Lexer, Token } from "antlr4ng";
import { CSharpLexer } from "./CSharpLexer.js";

const TEXT = 0, HOLE = 1, FORMAT = 2;

class Frame {
    dollars = 0;
    verbatim = false;
    quotes = 0;
    multiLine = false;
    part = TEXT;
    depth = 0;
    get raw(): boolean { return this.quotes > 0; }
}

function isNewLine(c: number): boolean {
    return c === 0x0D || c === 0x0A || c === 0x85 || c === 0x2028 || c === 0x2029;
}

function isHex(c: number): boolean {
    return (c >= 0x30 && c <= 0x39) || (c >= 0x61 && c <= 0x66) || (c >= 0x41 && c <= 0x46);
}

const ESCAPES = new Set(Array.from("'\"\\0abefnrtv").map(c => c.charCodeAt(0)));

export abstract class CSharpLexerBase extends Lexer {
    private _frames: Frame[] = [];

    // Preprocessor state
    private _pending: Token[] = [];
    private _symbols: Set<string> = new Set<string>();
    private _condition: boolean[] = [];
    private _taken: boolean[] = [];
    private _expr: Token[] = [];
    private _epos = 0;

    // The antlr4ng target generates no constants for channels; take them from the channel names.
    private readonly directiveChannel = CSharpLexer.channelNames.indexOf("DIRECTIVE");
    private readonly commentsChannel = CSharpLexer.channelNames.indexOf("COMMENTS_CHANNEL");

    constructor(input: CharStream) {
        super(input);
        // --DSYM or --DSYM;SYM2 among the program's arguments (mirrors csc /define:)
        for (const arg of process.argv) {
            if (arg.startsWith("--D")) {
                for (const sym of arg.substring(3).split(";")) {
                    if (sym.length > 0) this._symbols.add(sym);
                }
            }
        }
    }

    // -------------------------------------------------------------------------
    // Strings that rules alone cannot express (see the C# version)
    // -------------------------------------------------------------------------

    protected OnInterpolatedStringStart(): void {
        const frame = new Frame();
        for (const c of this.text) {
            if (c === "$") frame.dollars++;
            else if (c === "@") frame.verbatim = true;
            else if (c === '"') frame.quotes++;
        }
        if (frame.quotes < 3) frame.quotes = 0;
        if (frame.raw) frame.multiLine = this.restOfLineIsBlank();
        this._frames.push(frame);
    }

    protected OnRawStringStart(): void {
        const quotes = this.text.length;
        const multiLine = this.restOfLineIsBlank();
        const input = this.inputStream;
        while (true) {
            const c = input.LA(1);
            if (c === Token.EOF) { this.error("Unterminated raw string literal."); return; }
            if (!multiLine && isNewLine(c)) { this.error("Newline in a single-line raw string literal."); return; }
            if (c === 0x22) {
                const n = this.run(0x22);
                if (n >= quotes) {
                    if (n > quotes) this.error("The raw string literal has more closing quotes than opening quotes.");
                    this.consumeChars(n);
                    if ((input.LA(1) === 0x75 || input.LA(1) === 0x55) && input.LA(2) === 0x38) this.consumeChars(2);
                    return;
                }
                this.consumeChars(n);
                continue;
            }
            this.consumeChars(1);
        }
    }

    private restOfLineIsBlank(): boolean {
        for (let i = 1; ; i++) {
            const c = this.inputStream.LA(i);
            if (c === Token.EOF || isNewLine(c)) return true;
            if (c !== 0x20 && c !== 0x09 && c !== 0x0B && c !== 0x0C) return false;
        }
    }

    private run(c: number): number {
        let n = 0;
        while (this.inputStream.LA(n + 1) === c) n++;
        return n;
    }

    private consumeChars(n: number): void {
        for (let i = 0; i < n; i++) this.interpreter.consume(this.inputStream);
    }

    private error(message: string): void {
        this.errorListenerDispatch.syntaxError(this, null, this.line, this.column, message, null);
    }

    private makeToken(type: number, start: number, line: number, column: number, channel: number = Token.DEFAULT_CHANNEL): Token {
        return this.tokenFactory.create([this, this.inputStream], type, undefined, channel, start, this.inputStream.index - 1, line, column);
    }

    private nextInString(frame: Frame): Token | null {
        if (frame.part === TEXT) return this.scanText(frame);
        if (frame.part === FORMAT) return this.scanFormat(frame);
        if (frame.depth > 0) return null;
        const input = this.inputStream;
        const c = input.LA(1);
        if (c === 0x7D) {
            const start = input.index, line = this.line, column = this.column;
            const need = frame.raw ? frame.dollars : 1;
            const n = this.run(0x7D);
            if (n < need) this.error("The interpolation is closed by too few '}'.");
            this.consumeChars(Math.min(n, need));
            frame.part = TEXT;
            return this.makeToken(CSharpLexer.INTERPOLATION_CLOSE, start, line, column);
        }
        if (c === 0x3A && input.LA(2) !== 0x3A) {
            const start = input.index, line = this.line, column = this.column;
            this.consumeChars(1);
            frame.part = FORMAT;
            return this.makeToken(CSharpLexer.COLON, start, line, column);
        }
        return null;
    }

    private scanText(frame: Frame): Token {
        const input = this.inputStream;
        const start = input.index, line = this.line, column = this.column;
        while (true) {
            const c = input.LA(1);
            const empty = input.index === start;
            if (c === Token.EOF) {
                if (!empty) return this.makeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                this.error("Unterminated interpolated string.");
                this._frames.pop();
                return this.makeToken(CSharpLexer.INTERPOLATED_STRING_END, start, line, column);
            }
            if (frame.raw) {
                if (c === 0x22) {
                    const n = this.run(0x22);
                    if (n < frame.quotes) { this.consumeChars(n); continue; }
                    if (!empty) return this.makeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                    if (n > frame.quotes) this.error("The raw string literal has more closing quotes than opening quotes.");
                    this.consumeChars(n);
                    this._frames.pop();
                    return this.makeToken(CSharpLexer.INTERPOLATED_STRING_END, start, line, column);
                }
                if (c === 0x7B) {
                    const n = this.run(0x7B);
                    if (n < frame.dollars) { this.consumeChars(n); continue; }
                    if (n - frame.dollars >= frame.dollars) this.error("Too many '{' for the number of '$' in the raw string literal.");
                    if (n > frame.dollars) { this.consumeChars(n - frame.dollars); continue; }
                    if (!empty) return this.makeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                    this.consumeChars(n);
                    frame.part = HOLE;
                    frame.depth = 0;
                    return this.makeToken(CSharpLexer.INTERPOLATION_OPEN, start, line, column);
                }
                if (c === 0x7D) {
                    const n = this.run(0x7D);
                    if (n >= frame.dollars) this.error("Too many '}' for the number of '$' in the raw string literal.");
                    this.consumeChars(n);
                    continue;
                }
                if (!frame.multiLine && isNewLine(c)) {
                    this.error("Newline in a single-line raw string literal.");
                    return this.endAfterError(start, line, column);
                }
                this.consumeChars(1);
                continue;
            }
            if (c === 0x22) {
                if (frame.verbatim && input.LA(2) === 0x22) { this.consumeChars(2); continue; }
                if (!empty) return this.makeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                this.consumeChars(1);
                this._frames.pop();
                return this.makeToken(CSharpLexer.INTERPOLATED_STRING_END, start, line, column);
            }
            if (c === 0x7B) {
                if (input.LA(2) === 0x7B) { this.consumeChars(2); continue; }
                if (!empty) return this.makeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                this.consumeChars(1);
                frame.part = HOLE;
                frame.depth = 0;
                return this.makeToken(CSharpLexer.INTERPOLATION_OPEN, start, line, column);
            }
            if (c === 0x7D) {
                if (input.LA(2) !== 0x7D) this.error("A '}' in an interpolated string must be doubled.");
                this.consumeChars(input.LA(2) === 0x7D ? 2 : 1);
                continue;
            }
            if (!frame.verbatim && c === 0x5C) { this.consumeEscape(); continue; }
            if (!frame.verbatim && isNewLine(c)) {
                this.error("Newline in an interpolated string.");
                return this.endAfterError(start, line, column);
            }
            this.consumeChars(1);
        }
    }

    private endAfterError(start: number, line: number, column: number): Token {
        this._frames.pop();
        return this.makeToken(this.inputStream.index === start ? CSharpLexer.INTERPOLATED_STRING_END : CSharpLexer.INTERPOLATED_TEXT, start, line, column);
    }

    private scanFormat(frame: Frame): Token {
        const input = this.inputStream;
        const start = input.index, line = this.line, column = this.column;
        while (true) {
            const c = input.LA(1);
            if (c === Token.EOF || c === 0x7D) break;
            if (!frame.raw && !frame.verbatim && isNewLine(c)) break;
            if (!frame.raw && c === 0x7B) this.error("A '{' is not allowed in the format of an interpolation.");
            if (!frame.raw && c === 0x22 && !(frame.verbatim && input.LA(2) === 0x22)) break;
            this.consumeChars(c === 0x22 && frame.verbatim && !frame.raw ? 2 : 1);
        }
        frame.part = HOLE;
        frame.depth = 0;
        if (input.index === start) return this.nextToken();
        return this.makeToken(CSharpLexer.INTERPOLATION_FORMAT, start, line, column);
    }

    private consumeEscape(): void {
        const input = this.inputStream;
        const c = input.LA(2);
        if (ESCAPES.has(c)) { this.consumeChars(2); return; }
        if (c === 0x78) {
            this.consumeChars(2);
            let n = 0;
            while (n < 4 && isHex(input.LA(1))) { this.consumeChars(1); n++; }
            if (n === 0) this.error("Invalid escape sequence.");
            return;
        }
        if (c === 0x75 || c === 0x55) {
            const want = c === 0x75 ? 4 : 8;
            this.consumeChars(2);
            for (let i = 0; i < want; i++) {
                if (!isHex(input.LA(1))) { this.error("Invalid escape sequence."); return; }
                this.consumeChars(1);
            }
            return;
        }
        this.error("Invalid escape sequence.");
        this.consumeChars(c === Token.EOF ? 1 : 2);
    }

    private trackDepth(token: Token): void {
        if (this._frames.length === 0) return;
        const frame = this._frames[this._frames.length - 1];
        if (frame.part !== HOLE) return;
        switch (token.type) {
            case CSharpLexer.OPEN_PARENS:
            case CSharpLexer.OPEN_BRACKET:
            case CSharpLexer.OPEN_BRACE:
                frame.depth++;
                break;
            case CSharpLexer.CLOSE_PARENS:
            case CSharpLexer.CLOSE_BRACKET:
            case CSharpLexer.CLOSE_BRACE:
                if (frame.depth > 0) frame.depth--;
                break;
        }
    }

    // -------------------------------------------------------------------------
    // Preprocessor
    // -------------------------------------------------------------------------

    private isActive(): boolean {
        return this._condition.length === 0 || this._condition[this._condition.length - 1];
    }

    nextToken(): Token {
        if (this._pending.length > 0) return this._pending.shift()!;

        if (this._frames.length > 0) {
            const inString = this.nextInString(this._frames[this._frames.length - 1]);
            if (inString !== null) return inString;
        }

        const tok = super.nextToken();
        this.trackDepth(tok);

        if (tok.channel === this.directiveChannel) {
            let skipped: Token | null = null;
            switch (tok.type) {
                case CSharpLexer.DEFINE: this.handleDefine(); break;
                case CSharpLexer.UNDEF: this.handleUndef(); break;
                case CSharpLexer.IF: skipped = this.handleIf(); break;
                case CSharpLexer.ELIF: skipped = this.handleElif(); break;
                case CSharpLexer.ELSE: skipped = this.handleElse(); break;
                case CSharpLexer.ENDIF: this.handleEndif(); break;
            }
            if (skipped !== null) this._pending.push(skipped);
        }

        return tok;
    }

    private handleDefine(): void {
        const sym = this.symbolFromLine(this.collectLine());
        if (this.isActive() && sym !== null) this._symbols.add(sym);
    }

    private handleUndef(): void {
        const sym = this.symbolFromLine(this.collectLine());
        if (this.isActive() && sym !== null) this._symbols.delete(sym);
    }

    private handleIf(): Token | null {
        const line = this.collectLine();
        const result = this.isActive() && this.evaluate(line);
        this._condition.push(result);
        this._taken.push(result);
        return result ? null : this.skipFalseBlock();
    }

    private handleElif(): Token | null {
        const line = this.collectLine();
        const alreadyTaken = this._taken.length > 0 ? this._taken.pop()! : false;
        if (this._condition.length > 0) this._condition.pop();
        const result = !alreadyTaken && this.isActive() && this.evaluate(line);
        this._condition.push(result);
        this._taken.push(alreadyTaken || result);
        return result ? null : this.skipFalseBlock();
    }

    private handleElse(): Token | null {
        this.collectLine();
        const alreadyTaken = this._taken.length > 0 ? this._taken.pop()! : false;
        if (this._condition.length > 0) this._condition.pop();
        const result = !alreadyTaken && this.isActive();
        this._condition.push(result);
        this._taken.push(true);
        return result ? null : this.skipFalseBlock();
    }

    private handleEndif(): void {
        this.collectLine();
        if (this._condition.length > 0) this._condition.pop();
        if (this._taken.length > 0) this._taken.pop();
    }

    private collectLine(): Token[] {
        const tokens: Token[] = [];
        let t: Token;
        do {
            t = super.nextToken();
            if (t.channel !== Token.HIDDEN_CHANNEL && t.channel !== this.commentsChannel) tokens.push(t);
        } while (t.type !== CSharpLexer.DIRECTIVE_NEW_LINE && t.type !== Token.EOF);
        return tokens;
    }

    private symbolFromLine(line: Token[]): string | null {
        for (const t of line) {
            if (t.type === CSharpLexer.CONDITIONAL_SYMBOL) return t.text ?? null;
        }
        return null;
    }

    private skipFalseBlock(): Token {
        const input = this.inputStream;
        let depth = 1;
        let atLineStart = true;
        const start = input.index, startLine = this.line, startColumn = this.column;
        while (true) {
            const c = input.LA(1);
            if (c === Token.EOF) break;
            if (isNewLine(c)) {
                this.consumeChars(c === 0x0D && input.LA(2) === 0x0A ? 2 : 1);
                atLineStart = true;
                continue;
            }
            if (atLineStart && (c === 0x20 || c === 0x09)) { this.consumeChars(1); continue; }
            if (atLineStart && c === 0x23) {
                const kw = this.peekKeyword();
                if (kw === "if") {
                    depth++;
                } else if (kw === "endif") {
                    if (--depth === 0) break;
                } else if ((kw === "else" || kw === "elif") && depth === 1) {
                    break;
                }
            }
            atLineStart = false;
            this.consumeChars(1);
        }
        return this.makeToken(CSharpLexer.SKIPPED_SECTION, start, startLine, startColumn, Token.HIDDEN_CHANNEL);
    }

    private peekKeyword(): string {
        const input = this.inputStream;
        let i = 2;
        while (input.LA(i) === 0x20 || input.LA(i) === 0x09) i++;
        let s = "";
        let c: number;
        while (((c = input.LA(i)) >= 0x61 && c <= 0x7A) || (c >= 0x41 && c <= 0x5A)) {
            s += String.fromCharCode(c);
            i++;
        }
        return s;
    }

    private evaluate(tokens: Token[]): boolean {
        this._expr = tokens;
        this._epos = 0;
        return this.parseOr();
    }

    private peekType(): number {
        if (this._epos < this._expr.length) {
            const t = this._expr[this._epos].type;
            if (t !== CSharpLexer.DIRECTIVE_NEW_LINE && t !== Token.EOF) return t;
        }
        return -1;
    }

    private eConsume(): Token { return this._expr[this._epos++]; }

    private parseOr(): boolean {
        let v = this.parseAnd();
        while (this.peekType() === CSharpLexer.OP_OR) { this.eConsume(); const r = this.parseAnd(); v = r || v; }
        return v;
    }

    private parseAnd(): boolean {
        let v = this.parseEq();
        while (this.peekType() === CSharpLexer.OP_AND) { this.eConsume(); const r = this.parseEq(); v = r && v; }
        return v;
    }

    private parseEq(): boolean {
        const v = this.parseUnary();
        if (this.peekType() === CSharpLexer.OP_EQ) { this.eConsume(); return v === this.parseUnary(); }
        if (this.peekType() === CSharpLexer.OP_NE) { this.eConsume(); return v !== this.parseUnary(); }
        return v;
    }

    private parseUnary(): boolean {
        if (this.peekType() === CSharpLexer.BANG) { this.eConsume(); return !this.parseUnary(); }
        return this.parsePrimary();
    }

    private parsePrimary(): boolean {
        const t = this.peekType();
        if (t === CSharpLexer.TRUE) { this.eConsume(); return true; }
        if (t === CSharpLexer.FALSE) { this.eConsume(); return false; }
        if (t === CSharpLexer.CONDITIONAL_SYMBOL) return this._symbols.has(this.eConsume().text ?? "");
        if (t === CSharpLexer.OPEN_PARENS) {
            this.eConsume();
            const v = this.parseOr();
            if (this.peekType() === CSharpLexer.CLOSE_PARENS) this.eConsume();
            return v;
        }
        return false;
    }
}
