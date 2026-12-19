import { Parser, TokenStream } from 'antlr4';
import RattleParser from './RattleParser.js';

export default abstract class RattleParserBase extends Parser {
    constructor(input: TokenStream) {
        super(input);
    }

    NextGT(): boolean {
        return this._input.LA(1) === RattleParser.GT;
    }

    NextLT(): boolean {
        return this._input.LA(1) === RattleParser.LT;
    }
}
