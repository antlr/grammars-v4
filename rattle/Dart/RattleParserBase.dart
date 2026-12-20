import 'package:antlr4/antlr4.dart';
import 'dart:io';
import 'dart:core';
import 'dart:convert';
import 'dart:collection';
import 'RattleLexer.dart';
import 'RattleParser.dart';

abstract class RattleParserBase extends Parser {

    RattleParserBase(TokenStream input) : super(input)
    {
    }

    bool NextGT() {
        return inputStream.LA(1) == RattleParser.TOKEN_GT;
    }

    bool NextLT() {
        return inputStream.LA(1) == RattleParser.TOKEN_LT;
    }
}