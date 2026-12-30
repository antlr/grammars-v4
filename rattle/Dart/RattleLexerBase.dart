import 'package:antlr4/antlr4.dart';
import 'dart:io';
import 'RattleLexer.dart';

abstract class RattleLexerBase extends Lexer {

    RattleLexerBase(CharStream input)
        : super(input) {
    }

    Token? lt1;
    Token? lt2;

    @override Token nextToken()
    {
        // Get the next token.
        var next = super.nextToken();

        if (next.channel == Token.DEFAULT_CHANNEL)
        {
            // Keep track of the last token on the default channel.
            lt2 = lt1;
            lt1 = next;
        }

        return next;
    }

    bool SOF(){
        var input = this.inputStream.LA(-1) ?? 0;
        return input <= 0;
    }

    bool FloatDotPossible(){
        int next = inputStream.LA(1) ?? 0;
        // only block . _ identifier after float
        if (next == '.'.codeUnitAt(0) || next == '_'.codeUnitAt(0)) {
            return false;
        }
        if (next == 'f'.codeUnitAt(0)) {
            // 1.f32
            var v2 = inputStream.LA(2) ?? 0;
            var v3 = inputStream.LA(3) ?? 0;
            if (v2 == '3'.codeUnitAt(0) && v3 == '2'.codeUnitAt(0))
            {
                return true;
            }
            //1.f64
            if (v2 == '6'.codeUnitAt(0) && v3 == '4'.codeUnitAt(0))
            {
                return true;
            }
            return false;
        }
        if (next >= 'a'.codeUnitAt(0) && next <= 'z'.codeUnitAt(0)) {
            return false;
        }
        if (next >= 'A'.codeUnitAt(0) && next <= 'Z'.codeUnitAt(0))
        {
            return false;
        }
        return true;
    }

    bool FloatLiteralPossible()
    {
        if (lt1 == null || lt2 == null)
        {
            return true;
        }
        if (lt1?.type != RattleLexer.TOKEN_DOT)
        {
            return true;
        }
        switch (lt2?.type) {
            case RattleLexer.TOKEN_CHAR_LITERAL:
            case RattleLexer.TOKEN_STRING_LITERAL:
            case RattleLexer.TOKEN_RAW_STRING_LITERAL:
            case RattleLexer.TOKEN_BYTE_LITERAL:
            case RattleLexer.TOKEN_BYTE_STRING_LITERAL:
            case RattleLexer.TOKEN_RAW_BYTE_STRING_LITERAL:
            case RattleLexer.TOKEN_INTEGER_LITERAL:
            case RattleLexer.TOKEN_DEC_LITERAL:
            case RattleLexer.TOKEN_HEX_LITERAL:
            case RattleLexer.TOKEN_OCT_LITERAL:
            case RattleLexer.TOKEN_BIN_LITERAL:
            case RattleLexer.TOKEN_KW_SUPER:
            case RattleLexer.TOKEN_KW_SELFVALUE:
            case RattleLexer.TOKEN_KW_SELFTYPE:
            case RattleLexer.TOKEN_KW_CRATE:
            case RattleLexer.TOKEN_KW_DOLLARCRATE:
            case RattleLexer.TOKEN_GT:
            case RattleLexer.TOKEN_RCURLYBRACE:
            case RattleLexer.TOKEN_RSQUAREBRACKET:
            case RattleLexer.TOKEN_RPAREN:
            case RattleLexer.TOKEN_KW_AWAIT:
            case RattleLexer.TOKEN_NON_KEYWORD_IDENTIFIER:
            case RattleLexer.TOKEN_RAW_IDENTIFIER:
            case RattleLexer.TOKEN_KW_MACRORULES:
                return false;
            default:
                return true;
        }
    }
}
