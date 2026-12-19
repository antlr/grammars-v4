from antlr4 import *
try:
    from .RattleLexer import RattleLexer
except ImportError:
    from RattleLexer import RattleLexer


class RattleParserBase(Parser):

    def NextGT(self) -> bool:
        return self._input.LA(1) == RattleLexer.literalNames.index(f"'>'")

    def NextLT(self) -> bool:
        return self._input.LA(1) == RattleLexer.literalNames.index(f"'<'")
