using System;
using System.IO;
using System.Reflection;
using Antlr4.Runtime;
using Antlr4.Runtime.Misc;

public abstract class PlSqlParserBase : Parser
{
    private bool _isVersion10 = false;
    private bool _isVersion11 = true;
    private bool _isVersion12 = true;

    protected PlSqlParserBase(ITokenStream input)
        : base(input)
    {
    }

    public PlSqlParserBase(ITokenStream input, TextWriter output, TextWriter errorOutput) : this(input)
    {
    }

    public bool isVersion10() => _isVersion10;

    public bool isVersion11() => _isVersion11;

    public bool isVersion12() => _isVersion12;

    public bool setVersion10(bool value) => _isVersion10 = value;

    public bool setVersion11(bool value) => _isVersion11 = value;

    public bool setVersion12(bool value) => _isVersion12 = value;

    public bool IsNotNumericFunction() {
	    var lt1 = (this.InputStream as CommonTokenStream).LT(1);
	    var lt2 = (this.InputStream as CommonTokenStream).LT(2);
	    if ( (lt1.Type == PlSqlParser.SUM ||
		lt1.Type == PlSqlParser.COUNT ||
		lt1.Type == PlSqlParser.AVG ||
		lt1.Type == PlSqlParser.MIN ||
		lt1.Type == PlSqlParser.MAX ||
		lt1.Type == PlSqlParser.ROUND ||
		lt1.Type == PlSqlParser.LEAST ||
		  lt1.Type == PlSqlParser.GREATEST) && lt2.Type == PlSqlParser.LEFT_PAREN)
		    return false;
	    return true;
    }

    public bool isNotStartOfJoin() {
        var lt1 = (this.InputStream as CommonTokenStream).LT(1);
        if (lt1.Type == PlSqlParser.JOIN ||
            lt1.Type == PlSqlParser.INNER ||
            lt1.Type == PlSqlParser.CROSS ||
            lt1.Type == PlSqlParser.NATURAL ||
            lt1.Type == PlSqlParser.PARTITION ||
            lt1.Type == PlSqlParser.FULL ||
            lt1.Type == PlSqlParser.LEFT ||
            lt1.Type == PlSqlParser.RIGHT ||
            lt1.Type == PlSqlParser.OUTER)
            return false;
        return true;
    }

    public bool isNotBulkCollect() {
        var lt1 = (this.InputStream as CommonTokenStream).LT(1);
        var lt2 = (this.InputStream as CommonTokenStream).LT(2);
        return lt1.Type != PlSqlParser.BULK || lt2.Type != PlSqlParser.COLLECT;
    }

    // Oracle reads ADD PARTITION with at most one word after it as a partition add, unless that word is one of the
    // type keywords below. NATURALN, NULL and UNIQUE keep the column reading too: partition_name cannot take them.
    public bool isNotBarePartitionAdd() {
        var stream = this.InputStream as CommonTokenStream;
        if (stream.LA(1) != PlSqlParser.ADD || stream.LA(2) != PlSqlParser.PARTITION)
            return true;
        var la3 = stream.LA(3);
        if (isEndOfAlterTableAction(la3))
            return false;
        return isColumnWordAfterPartition(la3) || !isEndOfAlterTableAction(stream.LA(4));
    }

    private static bool isColumnWordAfterPartition(int type) {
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

    private static bool isEndOfAlterTableAction(int type) {
        return type == TokenConstants.EOF ||
               type == PlSqlParser.SEMICOLON ||
               type == PlSqlParser.SOLIDUS ||
               type == PlSqlParser.ENABLE ||
               type == PlSqlParser.DISABLE;
    }
}
