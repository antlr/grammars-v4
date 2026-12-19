from typing import TextIO, Optional
from antlr4 import *
from antlr4.InputStream import InputStream

class RattleLexerBase(Lexer):
    flt_mp = set()
    RattleLexer = None
    def __init__(self, input: InputStream, output: TextIO = ...) -> None:
        super().__init__(input, output)
        self.token_lookbehind: tuple[Optional[Token], Optional[Token]] = (None, None)
        try:
            from .RattleLexer import RattleLexer
        except ImportError:
            from RattleLexer import RattleLexer
        RattleLexerBase.RattleLexer = RattleLexer
        RattleLexerBase.flt_mp = {
                RattleLexer.STRING_LITERAL,
                RattleLexer.RAW_STRING_LITERAL,
                RattleLexer.BYTE_LITERAL,
                RattleLexer.BYTE_STRING_LITERAL,
                RattleLexer.RAW_BYTE_STRING_LITERAL,
                RattleLexer.INTEGER_LITERAL,
                RattleLexer.DEC_LITERAL,
                RattleLexer.HEX_LITERAL,
                RattleLexer.OCT_LITERAL,
                RattleLexer.BIN_LITERAL,
                RattleLexer.KW_SUPER,
                RattleLexer.KW_SELFVALUE,
                RattleLexer.KW_SELFTYPE,
                RattleLexer.KW_CRATE,
                RattleLexer.KW_DOLLARCRATE,
                RattleLexer.RCURLYBRACE,
                RattleLexer.RSQUAREBRACKET,
                RattleLexer.RPAREN,
                RattleLexer.KW_AWAIT,
                RattleLexer.NON_KEYWORD_IDENTIFIER,
                RattleLexer.RAW_IDENTIFIER,
                RattleLexer.KW_MACRORULES,   
                RattleLexer.GT 
            }

        """LOOK BEHIND TOKENS"""
    def nextToken(self):
        next: Token = super().nextToken()

        if next.channel == Token.DEFAULT_CHANNEL:
            self.token_lookbehind = self.token_lookbehind[1], next

        return next

    def SOF(self):
        return self._input.LA(-1) <= 0

    def FloatDotPossible(self):
        next = chr(self._input.LA(1))
        # print(f'INFO: floatpossible ? {next} = {chr(next)}')
        # if isinstance(next, int):

        #     next = RattleLexer.literalNames[next]
        #     next = next[1:-1]
        # if not isinstance(next, str):
        #     next = next.text

        if next in [".", "_"]:
            return False
        if next == "f":
            if chr(self._input.LA(2)) == "3" and chr(self._input.LA(3)) == "2":
                return True
            if chr(self._input.LA(2)) == "6" and self._input.LA(3) == "4":
                return True
            return False
        if next.isalpha():
            return False
        return True

    def FloatLiteralPossible(self):
        prev, current = self.token_lookbehind
        
        if prev == None or current == None:
            return True
        elif current.type != RattleLexerBase.RattleLexer.DOT:
            return True
        else:
            return prev.type not in RattleLexerBase.flt_mp 