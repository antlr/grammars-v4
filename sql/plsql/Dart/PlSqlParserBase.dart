import 'package:antlr4/antlr4.dart';
import 'dart:io';
import 'dart:convert';
import 'PlSqlLexer.dart';

abstract class PlSqlParserBase extends Parser
{
    bool _isVersion12 = true;
    bool _isVersion11 = true;
    bool _isVersion10 = true;

    PlSqlParserBase(TokenStream input) : super(input)
    {
    }

    bool isVersion12() {
        return _isVersion12;
    }

    void setVersion12(bool value) {
        _isVersion12 = value;
    }

    bool isVersion11() {
        return _isVersion11;
    }

    void setVersion11(bool value) {
        _isVersion11 = value;
    }

    bool isVersion10() {
        return _isVersion10;
    }

    void setVersion10(bool value) {
        _isVersion10 = value;
    }

    bool IsNotNumericFunction() {
        var stream = tokenStream as CommonTokenStream;
        var lt1 = stream.LT(1);
        var lt2 = stream.LT(2);
        if ((lt1!.type == PlSqlLexer.TOKEN_SUM ||
             lt1.type == PlSqlLexer.TOKEN_COUNT ||
             lt1.type == PlSqlLexer.TOKEN_AVG ||
             lt1.type == PlSqlLexer.TOKEN_MIN ||
             lt1.type == PlSqlLexer.TOKEN_MAX ||
             lt1.type == PlSqlLexer.TOKEN_ROUND ||
             lt1.type == PlSqlLexer.TOKEN_LEAST ||
             lt1.type == PlSqlLexer.TOKEN_GREATEST) && lt2!.type == PlSqlLexer.TOKEN_LEFT_PAREN)
            return false;
        return true;
    }

    bool isNotStartOfJoin() {
        var stream = tokenStream as CommonTokenStream;
        var lt1 = stream.LT(1);
        if (lt1!.type == PlSqlLexer.TOKEN_JOIN ||
            lt1.type == PlSqlLexer.TOKEN_INNER ||
            lt1.type == PlSqlLexer.TOKEN_CROSS ||
            lt1.type == PlSqlLexer.TOKEN_NATURAL ||
            lt1.type == PlSqlLexer.TOKEN_PARTITION ||
            lt1.type == PlSqlLexer.TOKEN_FULL ||
            lt1.type == PlSqlLexer.TOKEN_LEFT ||
            lt1.type == PlSqlLexer.TOKEN_RIGHT ||
            lt1.type == PlSqlLexer.TOKEN_OUTER)
            return false;
        return true;
    }

    bool isNotBulkCollect() {
        var stream = tokenStream as CommonTokenStream;
        var lt1 = stream.LT(1);
        var lt2 = stream.LT(2);
        return lt1!.type != PlSqlLexer.TOKEN_BULK || lt2!.type != PlSqlLexer.TOKEN_COLLECT;
    }

    // Oracle reads ADD PARTITION with at most one word after it as a partition add, unless that word is one of the
    // type keywords below. NATURALN, NULL and UNIQUE keep the column reading too: partition_name cannot take them.
    bool isNotBarePartitionAdd() {
        var stream = tokenStream as CommonTokenStream;
        if (stream.LA(1) != PlSqlLexer.TOKEN_ADD || stream.LA(2) != PlSqlLexer.TOKEN_PARTITION)
            return true;
        var la3 = stream.LA(3)!;
        if (_isEndOfAlterTableAction(la3))
            return false;
        return _isColumnWordAfterPartition(la3) || !_isEndOfAlterTableAction(stream.LA(4)!);
    }

    static bool _isColumnWordAfterPartition(int type) {
        return type == PlSqlLexer.TOKEN_CHAR ||
               type == PlSqlLexer.TOKEN_DATE ||
               type == PlSqlLexer.TOKEN_DECIMAL ||
               type == PlSqlLexer.TOKEN_FLOAT ||
               type == PlSqlLexer.TOKEN_INTEGER ||
               type == PlSqlLexer.TOKEN_LONG ||
               type == PlSqlLexer.TOKEN_MLSLABEL ||
               type == PlSqlLexer.TOKEN_NUMBER ||
               type == PlSqlLexer.TOKEN_RAW ||
               type == PlSqlLexer.TOKEN_ROWID ||
               type == PlSqlLexer.TOKEN_SMALLINT ||
               type == PlSqlLexer.TOKEN_VARCHAR ||
               type == PlSqlLexer.TOKEN_VARCHAR2 ||
               type == PlSqlLexer.TOKEN_NATURALN ||
               type == PlSqlLexer.TOKEN_NULL_ ||
               type == PlSqlLexer.TOKEN_UNIQUE;
    }

    static bool _isEndOfAlterTableAction(int type) {
        return type == Token.EOF ||
               type == PlSqlLexer.TOKEN_SEMICOLON ||
               type == PlSqlLexer.TOKEN_SOLIDUS ||
               type == PlSqlLexer.TOKEN_ENABLE ||
               type == PlSqlLexer.TOKEN_DISABLE;
    }
}
