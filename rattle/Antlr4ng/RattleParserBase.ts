import { Parser, TokenStream } from 'antlr4ng';
import { RattleParser } from './RattleParser.js';

export default abstract class RattleParserBase extends Parser {
    constructor(input: TokenStream) {
        super(input);
    }

    NextGT(): boolean {
        return this.inputStream.LA(1) === RattleParser.GT;
    }

    NextLT(): boolean {
        return this.inputStream.LA(1) === RattleParser.LT;
    }
}
