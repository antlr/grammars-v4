#include "RattleLexerBase.h"
#include "RattleLexer.h"

std::unique_ptr<antlr4::Token> RattleLexerBase::nextToken()
{
    std::unique_ptr<antlr4::Token> next = antlr4::Lexer::nextToken();

    if (next->getChannel() == antlr4::Token::DEFAULT_CHANNEL) {
        // Keep track of the last token on the default channel.
        this->lt2 = this->lt1;
        this->lt1 = next->getType();
    }

    return next;
}

bool RattleLexerBase::SOF()
{
    size_t next = _input->LA(-1);
    return next == 0 || next == antlr4::Token::EOF;
}

bool RattleLexerBase::FloatDotPossible()
{
    size_t next = _input->LA(1);
    // only block . _ identifier after float
    if(next == '.' || next =='_') {
        return false;
    }
    if(next == 'f') {
        // 1.f32
        if (_input->LA(2)=='3'&&_input->LA(3)=='2') {
            return true;
        }
        //1.f64
        if (_input->LA(2)=='6'&&_input->LA(3)=='4') {
            return true;
        }
        return false;
    }
    if(next>='a'&&next<='z') {
        return false;
    }
    if(next>='A'&&next<='Z') {
        return false;
    }
    return true;
}

bool RattleLexerBase::FloatLiteralPossible(){
    if(this->lt1 == antlr4::Token::INVALID_TYPE || this->lt2 == antlr4::Token::INVALID_TYPE) return true;
    if(this->lt1 != RattleLexer::DOT) return true;
    switch (this->lt2){
        case RattleLexer::CHAR_LITERAL:
        case RattleLexer::STRING_LITERAL:
        case RattleLexer::RAW_STRING_LITERAL:
        case RattleLexer::BYTE_LITERAL:
        case RattleLexer::BYTE_STRING_LITERAL:
        case RattleLexer::RAW_BYTE_STRING_LITERAL:
        case RattleLexer::INTEGER_LITERAL:
        case RattleLexer::DEC_LITERAL:
        case RattleLexer::HEX_LITERAL:
        case RattleLexer::OCT_LITERAL:
        case RattleLexer::BIN_LITERAL:

        case RattleLexer::KW_SUPER:
        case RattleLexer::KW_SELFVALUE:
        case RattleLexer::KW_SELFTYPE:
        case RattleLexer::KW_CRATE:
        case RattleLexer::KW_DOLLARCRATE:

        case RattleLexer::GT:
        case RattleLexer::RCURLYBRACE:
        case RattleLexer::RSQUAREBRACKET:
        case RattleLexer::RPAREN:

        case RattleLexer::KW_AWAIT:

        case RattleLexer::NON_KEYWORD_IDENTIFIER:
        case RattleLexer::RAW_IDENTIFIER:
        case RattleLexer::KW_MACRORULES:
            return false;
        default:
            return true;
    }
}
