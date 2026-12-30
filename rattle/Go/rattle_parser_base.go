package parser

import (
    "github.com/antlr4-go/antlr/v4"
)

type RattleParserBase struct {
    *antlr.BaseParser
}

func (p *RattleParserBase) NextGT() bool {
    return p.GetInputStream().LA(1) == RattleParserGT
}

func (p *RattleParserBase) NextLT() bool {
    return p.GetInputStream().LA(1) == RattleParserLT
}
