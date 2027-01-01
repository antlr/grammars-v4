///{packageLine}

import org.antlr.v4.runtime.*;

public abstract class PlSqlParserBase extends Parser
{
    private boolean _isVersion12 = true;
    private boolean _isVersion11 = true;
    private boolean _isVersion10 = true;

    public PlSqlParserBase(TokenStream input) {
        super(input);
    }

    public boolean isVersion12() {
        return _isVersion12;
    }

    public void setVersion12(boolean value) {
        _isVersion12 = value;
    }

    public boolean isVersion11() {
        return _isVersion11;
    }

    public void setVersion11(boolean value) {
        _isVersion11 = value;
    }

    public boolean isVersion10() {
        return _isVersion10;
    }

    public void setVersion10(boolean value) {
        _isVersion10 = value;
    }

    public boolean IsNotNumericFunction() {
        Token lt1 = _input.LT(1);
        Token lt2 = _input.LT(2);
        if ((lt1.getType() == PlSqlParser.SUM ||
             lt1.getType() == PlSqlParser.COUNT ||
             lt1.getType() == PlSqlParser.AVG ||
             lt1.getType() == PlSqlParser.MIN ||
             lt1.getType() == PlSqlParser.MAX ||
             lt1.getType() == PlSqlParser.ROUND ||
             lt1.getType() == PlSqlParser.LEAST ||
             lt1.getType() == PlSqlParser.GREATEST) &&
             lt2.getType() == PlSqlParser.LEFT_PAREN)
            return false;
        return true;
    }

    public boolean isNotStartOfJoin() {
        Token lt1 = _input.LT(1);
        if (lt1.getType() == PlSqlParser.JOIN ||
            lt1.getType() == PlSqlParser.INNER ||
            lt1.getType() == PlSqlParser.CROSS ||
            lt1.getType() == PlSqlParser.NATURAL ||
            lt1.getType() == PlSqlParser.PARTITION ||
            lt1.getType() == PlSqlParser.FULL ||
            lt1.getType() == PlSqlParser.LEFT ||
            lt1.getType() == PlSqlParser.RIGHT ||
            lt1.getType() == PlSqlParser.OUTER)
            return false;
        return true;
    }

    public boolean isNotBulkCollect() {
        Token lt1 = _input.LT(1);
        Token lt2 = _input.LT(2);
        return lt1.getType() != PlSqlParser.BULK || lt2.getType() != PlSqlParser.COLLECT;
    }

    // Oracle reads ADD PARTITION with at most one word after it as a partition add, unless that word is one of the
    // type keywords below. NATURALN, NULL and UNIQUE keep the column reading too: partition_name cannot take them.
    public boolean isNotBarePartitionAdd() {
        if (_input.LA(1) != PlSqlParser.ADD || _input.LA(2) != PlSqlParser.PARTITION)
            return true;
        int la3 = _input.LA(3);
        if (isEndOfAlterTableAction(la3))
            return false;
        return isColumnWordAfterPartition(la3) || !isEndOfAlterTableAction(_input.LA(4));
    }

    private static boolean isColumnWordAfterPartition(int type) {
        return type == PlSqlParser.CHAR ||
               type == PlSqlParser.DATE ||
               type == PlSqlParser.DECIMAL ||
               type == PlSqlParser.FLOAT ||
               type == PlSqlParser.INTEGER ||
               type == PlSqlParser.LONG ||
               type == PlSqlParser.MLSLABEL ||
               type == PlSqlParser.NUMBER ||
               type == PlSqlParser.RAW ||
               type == PlSqlParser.ROWID ||
               type == PlSqlParser.SMALLINT ||
               type == PlSqlParser.VARCHAR ||
               type == PlSqlParser.VARCHAR2 ||
               type == PlSqlParser.NATURALN ||
               type == PlSqlParser.NULL_ ||
               type == PlSqlParser.UNIQUE;
    }

    private static boolean isEndOfAlterTableAction(int type) {
        return type == Token.EOF ||
               type == PlSqlParser.SEMICOLON ||
               type == PlSqlParser.SOLIDUS ||
               type == PlSqlParser.ENABLE ||
               type == PlSqlParser.DISABLE;
    }
}
