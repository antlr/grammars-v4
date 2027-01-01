from antlr4 import *

class PlSqlParserBase(Parser):

    _isVersion10 = False
    _isVersion11 = True
    _isVersion12 = True

    def __init__(self, input, output=None):
        super().__init__(input, output)

    def isVersion10(self):
        return self._isVersion10

    def isVersion11(self):
        return self._isVersion11

    def isVersion12(self):
        return self._isVersion12

    def setVersion10(self, value):
        self._isVersion10 = value

    def setVersion11(self, value):
        self._isVersion11 = value

    def setVersion12(self, value):
        self._isVersion12 = value

    def IsNotNumericFunction(self):
        from PlSqlLexer import PlSqlLexer as _Lexer
        lt1 = self._input.LT(1)
        lt2 = self._input.LT(2)
        if (lt1.type in (_Lexer.SUM, _Lexer.COUNT, _Lexer.AVG,
                         _Lexer.MIN, _Lexer.MAX, _Lexer.ROUND,
                         _Lexer.LEAST, _Lexer.GREATEST) and
                lt2.type == _Lexer.LEFT_PAREN):
            return False
        return True

    def isNotStartOfJoin(self):
        from PlSqlLexer import PlSqlLexer as _Lexer
        lt1 = self._input.LT(1)
        if (lt1.type in (_Lexer.JOIN, _Lexer.INNER, _Lexer.CROSS, _Lexer.NATURAL,
                         _Lexer.PARTITION, _Lexer.FULL, _Lexer.LEFT,
                         _Lexer.RIGHT, _Lexer.OUTER)):
            return False
        return True

    def isNotBulkCollect(self):
        from PlSqlLexer import PlSqlLexer as _Lexer
        lt1 = self._input.LT(1)
        lt2 = self._input.LT(2)
        return lt1.type != _Lexer.BULK or lt2.type != _Lexer.COLLECT

    # Oracle reads ADD PARTITION with at most one word after it as a partition add, unless that word is one of the
    # type keywords below. NATURALN, NULL and UNIQUE keep the column reading too: partition_name cannot take them.
    def isNotBarePartitionAdd(self):
        from PlSqlLexer import PlSqlLexer as _Lexer
        if self._input.LA(1) != _Lexer.ADD or self._input.LA(2) != _Lexer.PARTITION:
            return True
        ends = (Token.EOF, _Lexer.SEMICOLON, _Lexer.SOLIDUS, _Lexer.ENABLE, _Lexer.DISABLE)
        column_words = (_Lexer.CHAR, _Lexer.DATE, _Lexer.DECIMAL, _Lexer.FLOAT, _Lexer.INTEGER, _Lexer.LONG,
                        _Lexer.MLSLABEL, _Lexer.NUMBER, _Lexer.RAW, _Lexer.ROWID, _Lexer.SMALLINT, _Lexer.VARCHAR,
                        _Lexer.VARCHAR2, _Lexer.NATURALN, _Lexer.NULL_, _Lexer.UNIQUE)
        la3 = self._input.LA(3)
        if la3 in ends:
            return False
        return la3 in column_words or self._input.LA(4) not in ends
