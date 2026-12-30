import { CharStream, Token, Lexer } from 'antlr4ng';
import { RattleLexer } from './RattleLexer.js';

// Abstract class equivalent to RattleLexerBase in Java
export default abstract class RattleLexerBase extends Lexer {
    lt1: Token | null = null;
    lt2: Token | null = null;

    constructor(input: CharStream) {
        super(input);
    }

    // Override the nextToken function to track the previous and current tokens
    nextToken(): Token {
        const next = super.nextToken();

        if (next.channel === Token.DEFAULT_CHANNEL) {
            this.lt2 = this.lt1;
            this.lt1 = next;
        }

        return next;
    }

    SOF(): boolean {
        return this.inputStream.LA(-1) <= 0;
    }

    // Determine if a float dot is possible based on the next character
    FloatDotPossible(): boolean {
        const next = this.inputStream.LA(1);

        // only block . _ identifier after float
        if (next === '.'.charCodeAt(0) || next === '_'.charCodeAt(0)) {
            return false;
        }
        if (next === 'f'.charCodeAt(0)) {
            // 1.f32
            if (this.inputStream.LA(2) === '3'.charCodeAt(0) && this.inputStream.LA(3) === '2'.charCodeAt(0)) return true;
            // 1.f64
            if (this.inputStream.LA(2) === '6'.charCodeAt(0) && this.inputStream.LA(3) === '4'.charCodeAt(0)) return true;
            return false;
        }
        if ((next >= 'a'.charCodeAt(0) && next <= 'z'.charCodeAt(0)) ||
            (next >= 'A'.charCodeAt(0) && next <= 'Z'.charCodeAt(0))) {
            return false;
        }
        return true;
    }

    // Determine if a float literal is possible based on the previous tokens
    FloatLiteralPossible(): boolean {
        if (this.lt1 === null || this.lt2 === null)
        {
            return true;
        }
        if (this.lt1.type !== RattleLexer.DOT)
        {
            return true;
        }

        switch (this.lt2.type) {
            case RattleLexer.CHAR_LITERAL:
            case RattleLexer.STRING_LITERAL:
            case RattleLexer.RAW_STRING_LITERAL:
            case RattleLexer.BYTE_LITERAL:
            case RattleLexer.BYTE_STRING_LITERAL:
            case RattleLexer.RAW_BYTE_STRING_LITERAL:
            case RattleLexer.INTEGER_LITERAL:
            case RattleLexer.DEC_LITERAL:
            case RattleLexer.HEX_LITERAL:
            case RattleLexer.OCT_LITERAL:
            case RattleLexer.BIN_LITERAL:
            case RattleLexer.KW_SUPER:
            case RattleLexer.KW_SELFVALUE:
            case RattleLexer.KW_SELFTYPE:
            case RattleLexer.KW_CRATE:
            case RattleLexer.KW_DOLLARCRATE:
            case RattleLexer.GT:
            case RattleLexer.RCURLYBRACE:
            case RattleLexer.RSQUAREBRACKET:
            case RattleLexer.RPAREN:
            case RattleLexer.KW_AWAIT:
            case RattleLexer.NON_KEYWORD_IDENTIFIER:
            case RattleLexer.RAW_IDENTIFIER:
            case RattleLexer.KW_MACRORULES:
                return false;
            default:
                return true;
        }
    }
}