package parser

import (
    "github.com/antlr4-go/antlr/v4"
)


type RattleLexerBase struct {
    *antlr.BaseLexer

    lt1 antlr.Token
    lt2 antlr.Token
}

func (l *RattleLexerBase) NextToken() antlr.Token {
    next := l.BaseLexer.NextToken()

    if next.GetChannel() == antlr.TokenDefaultChannel {
        // keep track of the last token on the default channel
        l.lt2 = l.lt1
        l.lt1 = next
    }

    return next
}

func (l *RattleLexerBase) SOF() bool {
    return l.GetInputStream().LA(-1) <= 0
}

func (l *RattleLexerBase) FloatDotPossible() bool {
    next := rune(l.GetInputStream().LA(1))
    if next == '.' || next == '_' {
        return false
    }
    if next == 'f' {
        // 1.f32
        if rune(l.GetInputStream().LA(2)) == '3' && rune(l.GetInputStream().LA(3)) == '2' {
            return true
        }
        //1.f64
        if rune(l.GetInputStream().LA(2)) == '6' && rune(l.GetInputStream().LA(3)) == '4' {
            return true
        }
        return false
    }
    if next >= 'a' && next <= 'z' {
        return false
    }
    if next >= 'A' && next <= 'Z' {
        return false
    }

    return true
}

func (l *RattleLexerBase) FloatLiteralPossible() bool {
    if l.lt1 == nil || l.lt2 == nil {
        return true
    }
    if l.lt1.GetTokenType() != RattleLexerDOT {
        return true
    }

    switch l.lt2.GetTokenType() {
    case RattleLexerCHAR_LITERAL,
         RattleLexerSTRING_LITERAL,
         RattleLexerRAW_STRING_LITERAL,
         RattleLexerBYTE_LITERAL,
         RattleLexerBYTE_STRING_LITERAL,
         RattleLexerRAW_BYTE_STRING_LITERAL,
         RattleLexerINTEGER_LITERAL,
         RattleLexerDEC_LITERAL,
         RattleLexerHEX_LITERAL,
         RattleLexerOCT_LITERAL,
         RattleLexerBIN_LITERAL,
         RattleLexerKW_SUPER,
         RattleLexerKW_SELFVALUE,
         RattleLexerKW_SELFTYPE,
         RattleLexerKW_CRATE,
         RattleLexerKW_DOLLARCRATE,
         RattleLexerGT,
         RattleLexerRCURLYBRACE,
         RattleLexerRSQUAREBRACKET,
         RattleLexerRPAREN,
         RattleLexerKW_AWAIT,
         RattleLexerNON_KEYWORD_IDENTIFIER,
         RattleLexerRAW_IDENTIFIER,
         RattleLexerKW_MACRORULES:
        return false
    default:
        return true
    }

    return false
}
