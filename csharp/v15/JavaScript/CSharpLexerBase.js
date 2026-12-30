// A port of CSharp/CSharpLexerBase.cs. Keep the two in step: change both, in the same way.
// Made from TypeScript/CSharpLexerBase.ts by removing the types; the comments that explain it are in the C# version.

import { Lexer, Token, CommonToken } from "antlr4";
import CSharpLexer from "./CSharpLexer.js";
const TEXT = 0, HOLE = 1, FORMAT = 2;
class Frame {
    dollars = 0;
    verbatim = false;
    quotes = 0;
    multiLine = false;
    part = TEXT;
    depth = 0;
    get raw() {
        return this.quotes > 0;
    }
}
function isNewLine(c) {
    return c === 0x0D || c === 0x0A || c === 0x85 || c === 0x2028 || c === 0x2029;
}
function isHex(c) {
    return c >= 0x30 && c <= 0x39 || c >= 0x61 && c <= 0x66 || c >= 0x41 && c <= 0x46;
}
const ESCAPES = new Set(Array.from("'\"\\0abefnrtv").map((c)=>c.charCodeAt(0)));
export default class CSharpLexerBase extends Lexer {
    _frames = [];
    _pending = [];
    _symbols = new Set();
    _condition = [];
    _taken = [];
    _expr = [];
    _epos = 0;
    constructor(input){
        super(input);
        for (const arg of process.argv){
            if (arg.startsWith("--D")) {
                for (const sym of arg.substring(3).split(";")){
                    if (sym.length > 0) this._symbols.add(sym);
                }
            }
        }
    }
    OnInterpolatedStringStart() {
        const frame = new Frame();
        for (const c of this.text){
            if (c === "$") frame.dollars++;
            else if (c === "@") frame.verbatim = true;
            else if (c === '"') frame.quotes++;
        }
        if (frame.quotes < 3) frame.quotes = 0;
        if (frame.raw) frame.multiLine = this.restOfLineIsBlank();
        this._frames.push(frame);
    }
    OnRawStringStart() {
        const quotes = this.text.length;
        const multiLine = this.restOfLineIsBlank();
        const input = this._input;
        while(true){
            const c = input.LA(1);
            if (c === Token.EOF) {
                this.error("Unterminated raw string literal.");
                return;
            }
            if (!multiLine && isNewLine(c)) {
                this.error("Newline in a single-line raw string literal.");
                return;
            }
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
    restOfLineIsBlank() {
        for(let i = 1;; i++){
            const c = this._input.LA(i);
            if (c === Token.EOF || isNewLine(c)) return true;
            if (c !== 0x20 && c !== 0x09 && c !== 0x0B && c !== 0x0C) return false;
        }
    }
    run(c) {
        let n = 0;
        while(this._input.LA(n + 1) === c)n++;
        return n;
    }
    consumeChars(n) {
        for(let i = 0; i < n; i++)this._interp.consume(this._input);
    }
    error(message) {
        this.getErrorListener().syntaxError(this, null, this.line, this.column, message, null);
    }
    makeToken(type, start, line, column, channel = Token.DEFAULT_CHANNEL) {
        const token = new CommonToken([
            this,
            this._input
        ], type, channel, start, this._input.index - 1);
        token.line = line;
        token.column = column;
        return token;
    }
    nextInString(frame) {
        if (frame.part === TEXT) return this.scanText(frame);
        if (frame.part === FORMAT) return this.scanFormat(frame);
        if (frame.depth > 0) return null;
        const input = this._input;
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
    scanText(frame) {
        const input = this._input;
        const start = input.index, line = this.line, column = this.column;
        while(true){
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
                    if (n < frame.quotes) {
                        this.consumeChars(n);
                        continue;
                    }
                    if (!empty) return this.makeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                    if (n > frame.quotes) this.error("The raw string literal has more closing quotes than opening quotes.");
                    this.consumeChars(n);
                    this._frames.pop();
                    return this.makeToken(CSharpLexer.INTERPOLATED_STRING_END, start, line, column);
                }
                if (c === 0x7B) {
                    const n = this.run(0x7B);
                    if (n < frame.dollars) {
                        this.consumeChars(n);
                        continue;
                    }
                    if (n - frame.dollars >= frame.dollars) this.error("Too many '{' for the number of '$' in the raw string literal.");
                    if (n > frame.dollars) {
                        this.consumeChars(n - frame.dollars);
                        continue;
                    }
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
                if (frame.verbatim && input.LA(2) === 0x22) {
                    this.consumeChars(2);
                    continue;
                }
                if (!empty) return this.makeToken(CSharpLexer.INTERPOLATED_TEXT, start, line, column);
                this.consumeChars(1);
                this._frames.pop();
                return this.makeToken(CSharpLexer.INTERPOLATED_STRING_END, start, line, column);
            }
            if (c === 0x7B) {
                if (input.LA(2) === 0x7B) {
                    this.consumeChars(2);
                    continue;
                }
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
            if (!frame.verbatim && c === 0x5C) {
                this.consumeEscape();
                continue;
            }
            if (!frame.verbatim && isNewLine(c)) {
                this.error("Newline in an interpolated string.");
                return this.endAfterError(start, line, column);
            }
            this.consumeChars(1);
        }
    }
    endAfterError(start, line, column) {
        this._frames.pop();
        return this.makeToken(this._input.index === start ? CSharpLexer.INTERPOLATED_STRING_END : CSharpLexer.INTERPOLATED_TEXT, start, line, column);
    }
    scanFormat(frame) {
        const input = this._input;
        const start = input.index, line = this.line, column = this.column;
        while(true){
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
    consumeEscape() {
        const input = this._input;
        const c = input.LA(2);
        if (ESCAPES.has(c)) {
            this.consumeChars(2);
            return;
        }
        if (c === 0x78) {
            this.consumeChars(2);
            let n = 0;
            while(n < 4 && isHex(input.LA(1))){
                this.consumeChars(1);
                n++;
            }
            if (n === 0) this.error("Invalid escape sequence.");
            return;
        }
        if (c === 0x75 || c === 0x55) {
            const want = c === 0x75 ? 4 : 8;
            this.consumeChars(2);
            for(let i = 0; i < want; i++){
                if (!isHex(input.LA(1))) {
                    this.error("Invalid escape sequence.");
                    return;
                }
                this.consumeChars(1);
            }
            return;
        }
        this.error("Invalid escape sequence.");
        this.consumeChars(c === Token.EOF ? 1 : 2);
    }
    trackDepth(token) {
        if (this._frames.length === 0) return;
        const frame = this._frames[this._frames.length - 1];
        if (frame.part !== HOLE) return;
        switch(token.type){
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
    isActive() {
        return this._condition.length === 0 || this._condition[this._condition.length - 1];
    }
    nextToken() {
        if (this._pending.length > 0) return this._pending.shift();
        if (this._frames.length > 0) {
            const inString = this.nextInString(this._frames[this._frames.length - 1]);
            if (inString !== null) return inString;
        }
        const tok = super.nextToken();
        this.trackDepth(tok);
        if (tok.channel === CSharpLexer.DIRECTIVE) {
            let skipped = null;
            switch(tok.type){
                case CSharpLexer.DEFINE:
                    this.handleDefine();
                    break;
                case CSharpLexer.UNDEF:
                    this.handleUndef();
                    break;
                case CSharpLexer.IF:
                    skipped = this.handleIf();
                    break;
                case CSharpLexer.ELIF:
                    skipped = this.handleElif();
                    break;
                case CSharpLexer.ELSE:
                    skipped = this.handleElse();
                    break;
                case CSharpLexer.ENDIF:
                    this.handleEndif();
                    break;
            }
            if (skipped !== null) this._pending.push(skipped);
        }
        return tok;
    }
    handleDefine() {
        const sym = this.symbolFromLine(this.collectLine());
        if (this.isActive() && sym !== null) this._symbols.add(sym);
    }
    handleUndef() {
        const sym = this.symbolFromLine(this.collectLine());
        if (this.isActive() && sym !== null) this._symbols.delete(sym);
    }
    handleIf() {
        const line = this.collectLine();
        const result = this.isActive() && this.evaluate(line);
        this._condition.push(result);
        this._taken.push(result);
        return result ? null : this.skipFalseBlock();
    }
    handleElif() {
        const line = this.collectLine();
        const alreadyTaken = this._taken.length > 0 ? this._taken.pop() : false;
        if (this._condition.length > 0) this._condition.pop();
        const result = !alreadyTaken && this.isActive() && this.evaluate(line);
        this._condition.push(result);
        this._taken.push(alreadyTaken || result);
        return result ? null : this.skipFalseBlock();
    }
    handleElse() {
        this.collectLine();
        const alreadyTaken = this._taken.length > 0 ? this._taken.pop() : false;
        if (this._condition.length > 0) this._condition.pop();
        const result = !alreadyTaken && this.isActive();
        this._condition.push(result);
        this._taken.push(true);
        return result ? null : this.skipFalseBlock();
    }
    handleEndif() {
        this.collectLine();
        if (this._condition.length > 0) this._condition.pop();
        if (this._taken.length > 0) this._taken.pop();
    }
    collectLine() {
        const tokens = [];
        let t;
        do {
            t = super.nextToken();
            if (t.channel !== Token.HIDDEN_CHANNEL && t.channel !== CSharpLexer.COMMENTS_CHANNEL) tokens.push(t);
        }while (t.type !== CSharpLexer.DIRECTIVE_NEW_LINE && t.type !== Token.EOF)
        return tokens;
    }
    symbolFromLine(line) {
        for (const t of line){
            if (t.type === CSharpLexer.CONDITIONAL_SYMBOL) return t.text;
        }
        return null;
    }
    skipFalseBlock() {
        const input = this._input;
        let depth = 1;
        let atLineStart = true;
        const start = input.index, startLine = this.line, startColumn = this.column;
        while(true){
            const c = input.LA(1);
            if (c === Token.EOF) break;
            if (isNewLine(c)) {
                this.consumeChars(c === 0x0D && input.LA(2) === 0x0A ? 2 : 1);
                atLineStart = true;
                continue;
            }
            if (atLineStart && (c === 0x20 || c === 0x09)) {
                this.consumeChars(1);
                continue;
            }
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
    peekKeyword() {
        const input = this._input;
        let i = 2;
        while(input.LA(i) === 0x20 || input.LA(i) === 0x09)i++;
        let s = "";
        let c;
        while((c = input.LA(i)) >= 0x61 && c <= 0x7A || c >= 0x41 && c <= 0x5A){
            s += String.fromCharCode(c);
            i++;
        }
        return s;
    }
    evaluate(tokens) {
        this._expr = tokens;
        this._epos = 0;
        return this.parseOr();
    }
    peekType() {
        if (this._epos < this._expr.length) {
            const t = this._expr[this._epos].type;
            if (t !== CSharpLexer.DIRECTIVE_NEW_LINE && t !== Token.EOF) return t;
        }
        return -1;
    }
    eConsume() {
        return this._expr[this._epos++];
    }
    parseOr() {
        let v = this.parseAnd();
        while(this.peekType() === CSharpLexer.OP_OR){
            this.eConsume();
            const r = this.parseAnd();
            v = r || v;
        }
        return v;
    }
    parseAnd() {
        let v = this.parseEq();
        while(this.peekType() === CSharpLexer.OP_AND){
            this.eConsume();
            const r = this.parseEq();
            v = r && v;
        }
        return v;
    }
    parseEq() {
        const v = this.parseUnary();
        if (this.peekType() === CSharpLexer.OP_EQ) {
            this.eConsume();
            return v === this.parseUnary();
        }
        if (this.peekType() === CSharpLexer.OP_NE) {
            this.eConsume();
            return v !== this.parseUnary();
        }
        return v;
    }
    parseUnary() {
        if (this.peekType() === CSharpLexer.BANG) {
            this.eConsume();
            return !this.parseUnary();
        }
        return this.parsePrimary();
    }
    parsePrimary() {
        const t = this.peekType();
        if (t === CSharpLexer.TRUE) {
            this.eConsume();
            return true;
        }
        if (t === CSharpLexer.FALSE) {
            this.eConsume();
            return false;
        }
        if (t === CSharpLexer.CONDITIONAL_SYMBOL) return this._symbols.has(this.eConsume().text);
        if (t === CSharpLexer.OPEN_PARENS) {
            this.eConsume();
            const v = this.parseOr();
            if (this.peekType() === CSharpLexer.CLOSE_PARENS) this.eConsume();
            return v;
        }
        return false;
    }
}
