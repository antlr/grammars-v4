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
