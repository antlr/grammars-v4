#include "antlr4-runtime.h"
#include "RattleParserBase.h"
#include "RattleParser.h"

bool RattleParserBase::NextGT()
{
    return _input->LA(1) == RattleParser::GT;
}

bool RattleParserBase::NextLT()
{
    return _input->LA(1) == RattleParser::LT;
}
