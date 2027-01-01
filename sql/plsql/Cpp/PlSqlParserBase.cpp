#include "PlSqlParserBase.h"
#include "PlSqlParser.h"

bool PlSqlParserBase::IsNotNumericFunction() {
    auto* stream = dynamic_cast<antlr4::CommonTokenStream*>(getTokenStream());
    auto* lt1 = stream->LT(1);
    auto* lt2 = stream->LT(2);
    if ((lt1->getType() == PlSqlParser::SUM ||
         lt1->getType() == PlSqlParser::COUNT ||
         lt1->getType() == PlSqlParser::AVG ||
         lt1->getType() == PlSqlParser::MIN ||
         lt1->getType() == PlSqlParser::MAX ||
         lt1->getType() == PlSqlParser::ROUND ||
         lt1->getType() == PlSqlParser::LEAST ||
         lt1->getType() == PlSqlParser::GREATEST) &&
         lt2->getType() == PlSqlParser::LEFT_PAREN)
        return false;
    return true;
}

bool PlSqlParserBase::isNotStartOfJoin() {
    auto* stream = dynamic_cast<antlr4::CommonTokenStream*>(getTokenStream());
    auto* lt1 = stream->LT(1);
    if (lt1->getType() == PlSqlParser::JOIN ||
        lt1->getType() == PlSqlParser::INNER ||
        lt1->getType() == PlSqlParser::CROSS ||
        lt1->getType() == PlSqlParser::NATURAL ||
        lt1->getType() == PlSqlParser::PARTITION ||
        lt1->getType() == PlSqlParser::FULL ||
        lt1->getType() == PlSqlParser::LEFT ||
        lt1->getType() == PlSqlParser::RIGHT ||
        lt1->getType() == PlSqlParser::OUTER)
        return false;
    return true;
}

bool PlSqlParserBase::isNotBulkCollect() {
    auto* stream = dynamic_cast<antlr4::CommonTokenStream*>(getTokenStream());
    auto* lt1 = stream->LT(1);
    auto* lt2 = stream->LT(2);
    return lt1->getType() != PlSqlParser::BULK || lt2->getType() != PlSqlParser::COLLECT;
}

// Oracle reads ADD PARTITION with at most one word after it as a partition add, unless that word is one of the
// type keywords below. NATURALN, NULL and UNIQUE keep the column reading too: partition_name cannot take them.
bool PlSqlParserBase::isNotBarePartitionAdd() {
    auto* stream = dynamic_cast<antlr4::CommonTokenStream*>(getTokenStream());
    if (stream->LA(1) != PlSqlParser::ADD || stream->LA(2) != PlSqlParser::PARTITION)
        return true;
    size_t la3 = stream->LA(3);
    if (isEndOfAlterTableAction(la3))
        return false;
    return isColumnWordAfterPartition(la3) || !isEndOfAlterTableAction(stream->LA(4));
}

bool PlSqlParserBase::isColumnWordAfterPartition(size_t type) {
    return type == PlSqlParser::CHAR ||
           type == PlSqlParser::DATE ||
           type == PlSqlParser::DECIMAL ||
           type == PlSqlParser::FLOAT ||
           type == PlSqlParser::INTEGER ||
           type == PlSqlParser::LONG ||
           type == PlSqlParser::MLSLABEL ||
           type == PlSqlParser::NUMBER ||
           type == PlSqlParser::RAW ||
           type == PlSqlParser::ROWID ||
           type == PlSqlParser::SMALLINT ||
           type == PlSqlParser::VARCHAR ||
           type == PlSqlParser::VARCHAR2 ||
           type == PlSqlParser::NATURALN ||
           type == PlSqlParser::NULL_ ||
           type == PlSqlParser::UNIQUE;
}

bool PlSqlParserBase::isEndOfAlterTableAction(size_t type) {
    return type == PlSqlParser::EOF ||
           type == PlSqlParser::SEMICOLON ||
           type == PlSqlParser::SOLIDUS ||
           type == PlSqlParser::ENABLE ||
           type == PlSqlParser::DISABLE;
}
