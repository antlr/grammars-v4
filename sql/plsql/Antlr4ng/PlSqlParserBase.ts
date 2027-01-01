import { Parser, Token, TokenStream, CommonTokenStream } from 'antlr4ng';
import { PlSqlLexer } from './PlSqlLexer.js';

export abstract class PlSqlParserBase extends Parser {

  _isVersion10: boolean;
  _isVersion11: boolean;
  _isVersion12: boolean;

  constructor(input: TokenStream) {
    super(input);
    this._isVersion10 = true;
    this._isVersion11 = true;
    this._isVersion12 = true;
  }

  isVersion10(): boolean {
    return this._isVersion10;
  }

  isVersion11(): boolean {
    return this._isVersion11;
  }

  isVersion12(): boolean {
    return this._isVersion12;
  }

  setVersion10(value: boolean): void {
    this._isVersion10 = value;
  }

  setVersion11(value: boolean): void {
    this._isVersion11 = value;
  }

  setVersion12(value: boolean): void {
    this._isVersion12 = value;
  }

  IsNotNumericFunction(): boolean {
    const lt1 = (this.tokenStream as CommonTokenStream).LT(1);
    const lt2 = (this.tokenStream as CommonTokenStream).LT(2);
    if ((lt1!.type === PlSqlLexer.SUM ||
      lt1!.type === PlSqlLexer.COUNT ||
      lt1!.type === PlSqlLexer.AVG ||
      lt1!.type === PlSqlLexer.MIN ||
      lt1!.type === PlSqlLexer.MAX ||
      lt1!.type === PlSqlLexer.ROUND ||
      lt1!.type === PlSqlLexer.LEAST ||
      lt1!.type === PlSqlLexer.GREATEST) && lt2!.type === PlSqlLexer.LEFT_PAREN)
      return false;
    return true;
  }

  isNotStartOfJoin(): boolean {
    const lt1 = (this.tokenStream as CommonTokenStream).LT(1);
    if (lt1!.type == PlSqlLexer.JOIN ||
        lt1!.type == PlSqlLexer.INNER ||
        lt1!.type == PlSqlLexer.CROSS ||
        lt1!.type == PlSqlLexer.NATURAL ||
        lt1!.type == PlSqlLexer.PARTITION ||
        lt1!.type == PlSqlLexer.FULL ||
        lt1!.type == PlSqlLexer.LEFT ||
        lt1!.type == PlSqlLexer.RIGHT ||
        lt1!.type == PlSqlLexer.OUTER)
        return false;
    return true;
  }

  isNotBulkCollect(): boolean {
    const stream = this.tokenStream as CommonTokenStream;
    const lt1 = stream.LT(1);
    const lt2 = stream.LT(2);
    return lt1!.type !== PlSqlLexer.BULK || lt2!.type !== PlSqlLexer.COLLECT;
  }

  // Oracle reads ADD PARTITION with at most one word after it as a partition add, unless that word is one of the
  // type keywords below. NATURALN, NULL and UNIQUE keep the column reading too: partition_name cannot take them.
  isNotBarePartitionAdd(): boolean {
    const stream = this.tokenStream as CommonTokenStream;
    if (stream.LA(1) !== PlSqlLexer.ADD || stream.LA(2) !== PlSqlLexer.PARTITION)
      return true;
    const la3 = stream.LA(3);
    if (PlSqlParserBase.isEndOfAlterTableAction(la3))
      return false;
    return PlSqlParserBase.isColumnWordAfterPartition(la3) || !PlSqlParserBase.isEndOfAlterTableAction(stream.LA(4));
  }

  static isColumnWordAfterPartition(type: number): boolean {
    return type === PlSqlLexer.CHAR ||
           type === PlSqlLexer.DATE ||
           type === PlSqlLexer.DECIMAL ||
           type === PlSqlLexer.FLOAT ||
           type === PlSqlLexer.INTEGER ||
           type === PlSqlLexer.LONG ||
           type === PlSqlLexer.MLSLABEL ||
           type === PlSqlLexer.NUMBER ||
           type === PlSqlLexer.RAW ||
           type === PlSqlLexer.ROWID ||
           type === PlSqlLexer.SMALLINT ||
           type === PlSqlLexer.VARCHAR ||
           type === PlSqlLexer.VARCHAR2 ||
           type === PlSqlLexer.NATURALN ||
           type === PlSqlLexer.NULL_ ||
           type === PlSqlLexer.UNIQUE;
  }

  static isEndOfAlterTableAction(type: number): boolean {
    return type === Token.EOF ||
           type === PlSqlLexer.SEMICOLON ||
           type === PlSqlLexer.SOLIDUS ||
           type === PlSqlLexer.ENABLE ||
           type === PlSqlLexer.DISABLE;
  }

}
