// A port of CSharp/CSharpParserBase.cs. Keep the two in step: change both, in the same way.
// The comments that explain each decision are in the C# version.

#pragma once
#include "antlr4-runtime.h"
#include <string>
#include <unordered_set>

class CSharpParserBase : public antlr4::Parser
{
public:
    CSharpParserBase(antlr4::TokenStream *input);

    // The C++ test program does not pass its arguments here: insert the names given to --no-semantics.
    std::unordered_set<std::string> noSemantics_;

protected:
    bool IsRightArrow();
    bool IsRightShift();
    bool IsRightShiftAssignment();
    bool AreAdjacent3();
    bool IsLocalVariableDeclaration();
    bool IsCastExpression();
    bool IsNotCast();
    bool IsNotCastExpression();
    bool IsTypeArgumentList();
    bool IsTypeDeclarationStart();
    bool IsPatternDesignation();
    bool IsAwaitIdentifier();
    bool IsNotLessThan();
    bool IsDefaultLiteral();
    bool IsNotNegatedPattern();
    bool IsPredefinedTypeAccess();
    bool IsNotLocalDeclaration();
    bool IsNotElse();
    bool IsNotVar();
    bool IsNotArrayCreationRank();
    bool IsAfterCoalescing();
    bool IsNotGlobalAttribute();
    bool IsNotRangeOperand();
    bool IsNotSpreadOrWith();
    bool IsNotContextualModifier();
    bool IsConstantPattern();
    bool IsTypeInPattern();
    bool IsImplicitObjectCreation();
    bool IsDeconstructionDeclaration();
    bool IsOutDeclaration();
    bool IsDeclarationInTuple();
    bool IsNotParenthesizedPattern();

private:
    bool areAdjacent();
};
