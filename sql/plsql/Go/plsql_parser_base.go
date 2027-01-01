package parser

import (
    "github.com/antlr4-go/antlr/v4"
)

// PlSqlParserBase implementation.
type PlSqlParserBase struct {
    *antlr.BaseParser
    _isVersion12 bool
    _isVersion11 bool
    _isVersion10 bool
}

var StaticConfig PlSqlParserBase

func init() {
    StaticConfig = PlSqlParserBase {
        _isVersion12: true,
        _isVersion11: true,
	    _isVersion10: true,
    }
}

func (p *PlSqlParserBase) isVersion12() bool {
    return StaticConfig._isVersion12;
}

func (p *PlSqlParserBase) setVersion12(value bool) {
    StaticConfig._isVersion12 = value;
}

func (p *PlSqlParserBase) isVersion11() bool {
    return StaticConfig._isVersion11;
}

func (p *PlSqlParserBase) setVersion11(value bool) {
    StaticConfig._isVersion11 = value;
}

func (p *PlSqlParserBase) isVersion10() bool {
    return StaticConfig._isVersion10;
}

func (p *PlSqlParserBase) setVersion10(value bool) {
    StaticConfig._isVersion10 = value;
}

func (p *PlSqlParserBase) IsNotNumericFunction() bool {
    stream := p.GetTokenStream().(*antlr.CommonTokenStream)
    lt1 := stream.LT(1)
    lt2 := stream.LT(2)
    if (lt1.GetTokenType() == PlSqlParserSUM ||
        lt1.GetTokenType() == PlSqlParserCOUNT ||
        lt1.GetTokenType() == PlSqlParserAVG ||
        lt1.GetTokenType() == PlSqlParserMIN ||
        lt1.GetTokenType() == PlSqlParserMAX ||
        lt1.GetTokenType() == PlSqlParserROUND ||
        lt1.GetTokenType() == PlSqlParserLEAST ||
        lt1.GetTokenType() == PlSqlParserGREATEST) &&
        lt2.GetTokenType() == PlSqlParserLEFT_PAREN {
        return false
    }
    return true
}

func (p *PlSqlParserBase) isNotStartOfJoin() bool {
    stream := p.GetTokenStream().(*antlr.CommonTokenStream)
    lt1 := stream.LT(1)
    if lt1.GetTokenType() == PlSqlParserJOIN ||
       lt1.GetTokenType() == PlSqlParserINNER ||
       lt1.GetTokenType() == PlSqlParserCROSS ||
       lt1.GetTokenType() == PlSqlParserNATURAL ||
       lt1.GetTokenType() == PlSqlParserPARTITION ||
       lt1.GetTokenType() == PlSqlParserFULL ||
       lt1.GetTokenType() == PlSqlParserLEFT ||
       lt1.GetTokenType() == PlSqlParserRIGHT ||
       lt1.GetTokenType() == PlSqlParserOUTER {
        return false
    }
    return true
}

func (p *PlSqlParserBase) isNotBulkCollect() bool {
    stream := p.GetTokenStream().(*antlr.CommonTokenStream)
    lt1 := stream.LT(1)
    lt2 := stream.LT(2)
    return lt1.GetTokenType() != PlSqlParserBULK || lt2.GetTokenType() != PlSqlParserCOLLECT
}

// Oracle reads ADD PARTITION with at most one word after it as a partition add, unless that word is one of the
// type keywords below. NATURALN, NULL and UNIQUE keep the column reading too: partition_name cannot take them.
func (p *PlSqlParserBase) isNotBarePartitionAdd() bool {
    stream := p.GetTokenStream().(*antlr.CommonTokenStream)
    if stream.LA(1) != PlSqlParserADD || stream.LA(2) != PlSqlParserPARTITION {
        return true
    }
    la3 := stream.LA(3)
    if isEndOfAlterTableAction(la3) {
        return false
    }
    return isColumnWordAfterPartition(la3) || !isEndOfAlterTableAction(stream.LA(4))
}

func isColumnWordAfterPartition(tokenType int) bool {
    switch tokenType {
    case PlSqlParserCHAR, PlSqlParserDATE, PlSqlParserDECIMAL, PlSqlParserFLOAT, PlSqlParserINTEGER,
        PlSqlParserLONG, PlSqlParserMLSLABEL, PlSqlParserNUMBER, PlSqlParserRAW, PlSqlParserROWID,
        PlSqlParserSMALLINT, PlSqlParserVARCHAR, PlSqlParserVARCHAR2, PlSqlParserNATURALN, PlSqlParserNULL_,
        PlSqlParserUNIQUE:
        return true
    }
    return false
}

func isEndOfAlterTableAction(tokenType int) bool {
    return tokenType == antlr.TokenEOF ||
        tokenType == PlSqlParserSEMICOLON ||
        tokenType == PlSqlParserSOLIDUS ||
        tokenType == PlSqlParserENABLE ||
        tokenType == PlSqlParserDISABLE
}
