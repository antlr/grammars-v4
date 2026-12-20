#pragma once

#include "antlr4-runtime.h"

class RattleParserBase : public antlr4::Parser {
public:
    RattleParserBase(antlr4::TokenStream* input) : Parser(input) { }
    virtual ~RattleParserBase() {}
    bool NextGT();
    bool NextLT();
};
