// A port of CSharp/CSharpParserBase.cs. Keep the two in step: change both, in the same way.
// The comments that explain each decision are in the C# version. Rule contexts are told apart by rule index.

#include "antlr4-runtime.h"
#include "CSharpParserBase.h"
#include "CSharpLexer.h"
#include "CSharpParser.h"

using antlr4::Token;
using L = CSharpLexer;
using P = CSharpParser;

namespace
{
    enum class ScanTypeFlags
    {
        NotType,
        MustBeType,
        GenericTypeOrMethod,
        GenericTypeOrExpression,
        NonGenericTypeOrExpression,
        AliasQualifiedName,
        NullableType,
        PointerOrMultiplication,
        TupleType,
    };

    struct Scanner
    {
        antlr4::TokenStream *tokens;
        ssize_t k;
        Scanner(antlr4::TokenStream *tokens, ssize_t k = 1) : tokens(tokens), k(k) {}
        size_t kind() const { return tokens->LA(k); }
        size_t peek(ssize_t n) const { return tokens->LA(k + n); }
        void next() { k = k == -1 ? 1 : k + 1; }
    };

    bool isIdentifier(size_t kind)
    {
        switch (kind)
        {
        case L::IDENTIFIER: case L::ADD: case L::ALIAS: case L::ARGLIST:
        case L::ASCENDING: case L::ASYNC: case L::AWAIT: case L::BY:
        case L::DESCENDING: case L::DYNAMIC: case L::EQUALS: case L::FROM:
        case L::GET: case L::GROUP: case L::INTO: case L::JOIN:
        case L::LET: case L::NAMEOF: case L::ON: case L::ORDERBY:
        case L::PARTIAL: case L::REMOVE: case L::SELECT: case L::SET:
        case L::UNMANAGED: case L::VAR: case L::WHEN: case L::WHERE:
        case L::YIELD: case L::ALLOWS: case L::AND: case L::CLOSED:
        case L::EXTENSION: case L::FIELD: case L::FILE: case L::GLOBAL:
        case L::INIT: case L::MANAGED: case L::NOT: case L::NOTNULL:
        case L::OR: case L::RECORD: case L::REQUIRED: case L::SCOPED:
        case L::UNION: case L::WITH:
            return true;
        default:
            return false;
        }
    }

    bool isPredefinedType(size_t kind)
    {
        switch (kind)
        {
        case L::BOOL: case L::BYTE: case L::CHAR: case L::DECIMAL:
        case L::DOUBLE: case L::FLOAT: case L::INT: case L::LONG:
        case L::OBJECT: case L::SBYTE: case L::SHORT: case L::STRING:
        case L::UINT: case L::ULONG: case L::USHORT: case L::VOID:
            return true;
        default:
            return false;
        }
    }

    ScanTypeFlags scanNonArrayType(Scanner &s);
    ScanTypeFlags scanTypeArgumentList(Scanner &s);

    bool canFollowNullableType(size_t kind)
    {
        switch (kind)
        {
        case L::CLOSE_PARENS: case L::CLOSE_BRACKET: case L::COMMA: case L::GT:
        case L::OPEN_BRACKET: case L::STAR: case L::INTERR: case L::SEMICOLON:
        case L::ASSIGNMENT: case L::OPEN_BRACE: case L::CLOSE_BRACE: case Token::EOF:
            return true;
        default:
            return isIdentifier(kind);
        }
    }

    ScanTypeFlags scanType(Scanner &s)
    {
        ScanTypeFlags result = scanNonArrayType(s);
        if (result == ScanTypeFlags::NotType) return result;
        while (true)
        {
            switch (s.kind())
            {
            case L::STAR:
                s.next();
                if (result != ScanTypeFlags::MustBeType) result = ScanTypeFlags::PointerOrMultiplication;
                continue;
            case L::INTERR:
                if (!canFollowNullableType(s.peek(1))) return result;
                s.next();
                result = ScanTypeFlags::NullableType;
                continue;
            case L::OPEN_BRACKET:
            {
                ssize_t save = s.k;
                s.next();
                while (s.kind() == L::COMMA) s.next();
                if (s.kind() != L::CLOSE_BRACKET) { s.k = save; return result; }
                s.next();
                result = ScanTypeFlags::MustBeType;
                continue;
            }
            }
            return result;
        }
    }

    ScanTypeFlags scanNamePart(Scanner &s)
    {
        s.next();
        if (s.kind() != L::LT) return ScanTypeFlags::NonGenericTypeOrExpression;
        ssize_t save = s.k;
        ScanTypeFlags args = scanTypeArgumentList(s);
        if (args == ScanTypeFlags::NotType) { s.k = save; return ScanTypeFlags::NonGenericTypeOrExpression; }
        return args;
    }

    ScanTypeFlags scanTupleType(Scanner &s)
    {
        s.next();
        int elements = 0;
        while (true)
        {
            if (scanType(s) == ScanTypeFlags::NotType) return ScanTypeFlags::NotType;
            if (isIdentifier(s.kind())) s.next();
            elements++;
            if (s.kind() == L::COMMA) { s.next(); continue; }
            if (s.kind() != L::CLOSE_PARENS || elements < 2) return ScanTypeFlags::NotType;
            s.next();
            return ScanTypeFlags::TupleType;
        }
    }

    bool scanDesignation(Scanner &s, bool permitTuple)
    {
        if (isIdentifier(s.kind())) { s.next(); return true; }
        if (s.kind() != L::OPEN_PARENS || !permitTuple) return false;
        bool sawComma = false;
        while (true)
        {
            s.next();
            if (!scanDesignation(s, true)) return false;
            if (s.kind() == L::COMMA) { sawComma = true; continue; }
            if (s.kind() != L::CLOSE_PARENS) return false;
            s.next();
            return sawComma;
        }
    }

    ScanTypeFlags scanFunctionPointerType(Scanner &s)
    {
        s.next();
        s.next();
        if (s.kind() == L::MANAGED) s.next();
        else if (s.kind() == L::UNMANAGED)
        {
            s.next();
            if (s.kind() == L::OPEN_BRACKET)
            {
                s.next();
                while (isIdentifier(s.kind()) || s.kind() == L::COMMA) s.next();
                if (s.kind() != L::CLOSE_BRACKET) return ScanTypeFlags::NotType;
                s.next();
            }
        }
        if (s.kind() != L::LT) return ScanTypeFlags::NotType;
        s.next();
        while (true)
        {
            while (s.kind() == L::REF || s.kind() == L::IN || s.kind() == L::OUT || s.kind() == L::READONLY) s.next();
            if (scanType(s) == ScanTypeFlags::NotType) return ScanTypeFlags::NotType;
            if (s.kind() == L::COMMA) { s.next(); continue; }
            if (s.kind() != L::GT) return ScanTypeFlags::NotType;
            s.next();
            return ScanTypeFlags::MustBeType;
        }
    }

    ScanTypeFlags scanNonArrayType(Scanner &s)
    {
        size_t kind = s.kind();
        if (kind == L::OPEN_PARENS) return scanTupleType(s);
        if (isPredefinedType(kind)) { s.next(); return ScanTypeFlags::MustBeType; }
        if (kind == L::DELEGATE && s.peek(1) == L::STAR) return scanFunctionPointerType(s);
        if (!isIdentifier(kind)) return ScanTypeFlags::NotType;

        ScanTypeFlags result;
        if (s.peek(1) == L::DOUBLE_COLON)
        {
            s.next();
            s.next();
            if (!isIdentifier(s.kind())) return ScanTypeFlags::NotType;
            result = scanNamePart(s);
            if (result == ScanTypeFlags::NotType) return result;
            if (result == ScanTypeFlags::NonGenericTypeOrExpression) result = ScanTypeFlags::AliasQualifiedName;
        }
        else
        {
            result = scanNamePart(s);
            if (result == ScanTypeFlags::NotType) return result;
        }
        while (s.kind() == L::DOT && isIdentifier(s.peek(1)))
        {
            s.next();
            ScanTypeFlags part = scanNamePart(s);
            if (part == ScanTypeFlags::NotType) return part;
            if (part != ScanTypeFlags::NonGenericTypeOrExpression) result = part;
            else if (result == ScanTypeFlags::AliasQualifiedName) result = ScanTypeFlags::AliasQualifiedName;
        }
        return result;
    }

    ScanTypeFlags scanTypeArgumentList(Scanner &s)
    {
        s.next();
        if (s.kind() == L::GT || s.kind() == L::COMMA)
        {
            while (s.kind() == L::COMMA) s.next();
            if (s.kind() != L::GT) return ScanTypeFlags::NotType;
            s.next();
            return ScanTypeFlags::GenericTypeOrMethod;
        }
        ScanTypeFlags result = ScanTypeFlags::GenericTypeOrExpression;
        while (true)
        {
            ScanTypeFlags arg = scanType(s);
            if (arg == ScanTypeFlags::NotType) return arg;
            if (arg == ScanTypeFlags::MustBeType || arg == ScanTypeFlags::NullableType || arg == ScanTypeFlags::AliasQualifiedName
                || arg == ScanTypeFlags::GenericTypeOrMethod || arg == ScanTypeFlags::TupleType || arg == ScanTypeFlags::PointerOrMultiplication)
                result = ScanTypeFlags::GenericTypeOrMethod;
            if (s.kind() == L::COMMA) { s.next(); continue; }
            if (s.kind() == L::GT) { s.next(); return result; }
            return ScanTypeFlags::NotType;
        }
    }

    bool canFollowCast(size_t kind)
    {
        switch (kind)
        {
        case L::AS: case L::IS: case L::SEMICOLON: case L::CLOSE_PARENS:
        case L::CLOSE_BRACKET: case L::OPEN_BRACE: case L::CLOSE_BRACE: case L::COMMA:
        case L::ASSIGNMENT: case L::OP_ADD_ASSIGNMENT: case L::OP_SUB_ASSIGNMENT:
        case L::OP_MULT_ASSIGNMENT: case L::OP_DIV_ASSIGNMENT: case L::OP_MOD_ASSIGNMENT:
        case L::OP_AND_ASSIGNMENT: case L::OP_OR_ASSIGNMENT: case L::OP_XOR_ASSIGNMENT:
        case L::OP_LEFT_SHIFT_ASSIGNMENT: case L::OP_COALESCING_ASSIGNMENT: case L::INTERR:
        case L::COLON: case L::OP_OR: case L::OP_AND: case L::BITWISE_OR:
        case L::CARET: case L::AMP: case L::OP_EQ: case L::OP_NE: case L::LT:
        case L::OP_LE: case L::GT: case L::OP_GE: case L::OP_LEFT_SHIFT:
        case L::PLUS: case L::MINUS: case L::STAR: case L::DIV: case L::PERCENT:
        case L::OP_INC: case L::OP_DEC: case L::OPEN_BRACKET: case L::DOT:
        case L::OP_PTR: case L::OP_COALESCING: case L::SWITCH: case L::OP_RANGE:
        case Token::EOF:
            return false;
        default:
            return true;
        }
    }

    bool scanCast(Scanner s)
    {
        if (s.kind() != L::OPEN_PARENS) return false;
        s.next();
        ScanTypeFlags type = scanType(s);
        if (type == ScanTypeFlags::NotType || s.kind() != L::CLOSE_PARENS) return false;
        s.next();
        switch (type)
        {
        case ScanTypeFlags::MustBeType:
        case ScanTypeFlags::PointerOrMultiplication:
        case ScanTypeFlags::NullableType:
        case ScanTypeFlags::AliasQualifiedName:
            return true;
        default:
            if (s.kind() == L::OPEN_BRACKET) return type != ScanTypeFlags::NonGenericTypeOrExpression;
            return canFollowCast(s.kind());
        }
    }

    bool isIdentifierOnly(size_t kind)
    {
        return isIdentifier(kind) || kind == L::ASSIGNMENT || kind == L::DOT || kind == L::OPEN_PARENS
            || kind == L::SEMICOLON || kind == L::OPEN_BRACKET || kind == L::LT;
    }

    bool isTypeModifier(size_t kind, size_t next)
    {
        switch (kind)
        {
        case L::NEW: case L::PUBLIC: case L::PROTECTED: case L::INTERNAL:
        case L::PRIVATE: case L::READONLY: case L::SEALED: case L::ABSTRACT:
        case L::STATIC: case L::UNSAFE: case L::REF:
            return true;
        case L::PARTIAL: case L::FILE: case L::CLOSED:
            return !isIdentifierOnly(next) || next == L::RECORD;
        default:
            return false;
        }
    }

    bool skipBalanced(Scanner &s)
    {
        int depth = 0;
        do
        {
            switch (s.kind())
            {
            case L::OPEN_BRACKET: case L::OPEN_PARENS: case L::OPEN_BRACE:
                depth++;
                break;
            case L::CLOSE_BRACKET: case L::CLOSE_PARENS: case L::CLOSE_BRACE:
                depth--;
                break;
            case Token::EOF:
                return false;
            }
            s.next();
        } while (depth > 0);
        return true;
    }

    bool isDesignationStart(size_t kind, size_t next)
    {
        if (kind == L::OPEN_PARENS) return true;
        if (!isIdentifier(kind)) return false;
        if (kind != L::AND && kind != L::OR && kind != L::WHEN) return true;
        switch (next)
        {
        case L::CLOSE_PARENS: case L::CLOSE_BRACKET: case L::CLOSE_BRACE:
        case L::COMMA: case L::SEMICOLON: case L::COLON: case L::ASSIGNMENT:
        case L::INTERR: case L::OP_AND: case L::OP_OR: case L::OP_EQ:
        case L::OP_NE: case L::AMP: case L::BITWISE_OR: case L::CARET:
        case L::OP_COALESCING: case Token::EOF:
            return true;
        default:
            return false;
        }
    }

    bool endsPattern(size_t kind)
    {
        switch (kind)
        {
        case L::CLOSE_PARENS: case L::CLOSE_BRACKET: case L::CLOSE_BRACE:
        case L::COMMA: case L::SEMICOLON: case L::COLON: case L::ASSIGNMENT:
        case L::WHEN: case L::AND: case L::OR: case Token::EOF:
            return true;
        default:
            return false;
        }
    }

    bool hasToken(antlr4::ParserRuleContext *ctx, size_t type)
    {
        for (auto *c : ctx->children)
        {
            auto *t = dynamic_cast<antlr4::tree::TerminalNode *>(c);
            if (t != nullptr && t->getSymbol()->getType() == type) return true;
        }
        return false;
    }

    bool hasModifier(antlr4::ParserRuleContext *ctx, size_t type)
    {
        for (auto *c : ctx->children)
        {
            if (auto *t = dynamic_cast<antlr4::tree::TerminalNode *>(c))
            {
                if (t->getSymbol()->getType() == type) return true;
                continue;
            }
            auto *r = dynamic_cast<antlr4::ParserRuleContext *>(c);
            if (r == nullptr) continue;
            size_t index = r->getRuleIndex();
            if ((index == P::RuleAll_member_modifiers || index == P::RuleAll_member_modifier
                || index == P::RuleLocal_function_modifiers || index == P::RuleLocal_function_header)
                && hasModifier(r, type)) return true;
        }
        return false;
    }
}

CSharpParserBase::CSharpParserBase(antlr4::TokenStream *input)
    : antlr4::Parser(input)
{
}

bool CSharpParserBase::IsRightArrow() { return areAdjacent(); }
bool CSharpParserBase::IsRightShift() { return areAdjacent(); }
bool CSharpParserBase::IsRightShiftAssignment() { return areAdjacent(); }

bool CSharpParserBase::areAdjacent()
{
    auto *first = _input->LT(-2);
    auto *second = _input->LT(-1);
    return first != nullptr && second != nullptr && first->getTokenIndex() + 1 == second->getTokenIndex();
}

bool CSharpParserBase::AreAdjacent3()
{
    auto *first = _input->LT(-3);
    auto *second = _input->LT(-2);
    auto *third = _input->LT(-1);
    return first != nullptr && second != nullptr && third != nullptr
        && first->getTokenIndex() + 1 == second->getTokenIndex() && second->getTokenIndex() + 1 == third->getTokenIndex();
}

bool CSharpParserBase::IsLocalVariableDeclaration()
{
    if (noSemantics_.count("IsLocalVariableDeclaration")) return true;
    auto *ctx = dynamic_cast<P::Local_variable_declarationContext *>(_ctx);
    if (ctx == nullptr) return true;
    auto *localVariableType = ctx->local_variable_type();
    if (localVariableType == nullptr) return true;
    return localVariableType->getText() != "var";
}

bool CSharpParserBase::IsCastExpression() { return scanCast(Scanner(_input)); }

bool CSharpParserBase::IsNotCast() { return !scanCast(Scanner(_input, -1)); }

bool CSharpParserBase::IsNotCastExpression() { return !scanCast(Scanner(_input)); }

bool CSharpParserBase::IsTypeArgumentList()
{
    Scanner s(_input);
    if (s.kind() != L::LT) return false;
    ScanTypeFlags args = scanTypeArgumentList(s);
    if (args == ScanTypeFlags::NotType) return false;
    if (args == ScanTypeFlags::GenericTypeOrMethod) return true;
    switch (s.kind())
    {
    case L::OPEN_PARENS: case L::CLOSE_PARENS: case L::CLOSE_BRACKET:
    case L::CLOSE_BRACE: case L::COLON: case L::SEMICOLON: case L::COMMA:
    case L::DOT: case L::INTERR: case L::OP_EQ: case L::OP_NE:
    case L::BITWISE_OR: case L::CARET: case L::OP_AND: case L::OP_OR:
    case L::AMP: case L::OPEN_BRACKET: case Token::EOF:
        return true;
    default:
        return false;
    }
}

bool CSharpParserBase::IsTypeDeclarationStart()
{
    Scanner s(_input);
    while (s.kind() == L::OPEN_BRACKET)
    {
        if (!skipBalanced(s)) return false;
    }
    while (isTypeModifier(s.kind(), s.peek(1))) s.next();
    switch (s.kind())
    {
    case L::CLASS: case L::STRUCT: case L::INTERFACE: case L::ENUM:
    case L::NAMESPACE:
        return true;
    case L::DELEGATE:
        return s.peek(1) != L::OPEN_PARENS && s.peek(1) != L::OPEN_BRACE && s.peek(1) != L::STAR;
    case L::RECORD:
        return isIdentifier(s.peek(1)) || s.peek(1) == L::CLASS || s.peek(1) == L::STRUCT;
    case L::UNION:
        return isIdentifier(s.peek(1));
    default:
        return false;
    }
}

bool CSharpParserBase::IsPatternDesignation() { return isDesignationStart(_input->LA(1), _input->LA(2)); }

bool CSharpParserBase::IsAwaitIdentifier()
{
    for (auto *ctx = _ctx; ctx != nullptr; ctx = dynamic_cast<antlr4::ParserRuleContext *>(ctx->parent))
    {
        switch (ctx->getRuleIndex())
        {
        case P::RuleGlobal_statement:
            return false;
        case P::RuleLambda_expression:
            if (hasToken(ctx, L::ASYNC)) return false;
            break;
        case P::RulePrimary_expression_start:
            if (hasToken(ctx, L::DELEGATE) && hasToken(ctx, L::ASYNC)) return false;
            break;
        case P::RuleLocal_function_header:
        case P::RuleLocal_function_declaration:
        case P::RuleType_declaration:
        case P::RuleClass_member_declaration:
        case P::RuleStruct_member_declaration:
        case P::RuleInterface_member_declaration:
            return !hasModifier(ctx, L::ASYNC);
        }
    }
    return true;
}

bool CSharpParserBase::IsNotLessThan() { return _input->LA(1) != L::LT; }

bool CSharpParserBase::IsDefaultLiteral() { return _input->LA(2) != L::OPEN_PARENS; }

bool CSharpParserBase::IsNotNegatedPattern() { return _input->LA(1) != L::NOT; }

bool CSharpParserBase::IsPredefinedTypeAccess() { return _input->LA(2) == L::DOT; }

bool CSharpParserBase::IsNotLocalDeclaration()
{
    Scanner s(_input);
    if (s.kind() == L::AWAIT) return true;
    if (scanType(s) == ScanTypeFlags::NotType || !isIdentifier(s.kind())) return true;
    size_t next = s.peek(1);
    return next != L::ASSIGNMENT && next != L::SEMICOLON && next != L::COMMA;
}

bool CSharpParserBase::IsNotElse() { return _input->LA(1) != L::ELSE; }

bool CSharpParserBase::IsNotVar()
{
    if (_input->LA(1) != L::VAR) return true;
    size_t next = _input->LA(2);
    return !isIdentifier(next) && next != L::OPEN_PARENS;
}

bool CSharpParserBase::IsAfterCoalescing() { return _input->LA(-1) == L::OP_COALESCING; }

bool CSharpParserBase::IsNotGlobalAttribute()
{
    if (_input->LA(1) != L::OPEN_BRACKET || _input->LA(3) != L::COLON) return true;
    std::string target = _input->LT(2)->getText();
    return target != "assembly" && target != "module";
}

bool CSharpParserBase::IsNotRangeOperand()
{
    switch (_input->LA(1))
    {
    case L::CARET: case L::PLUS: case L::MINUS: case L::STAR: case L::AMP:
        return false;
    default:
        return true;
    }
}

bool CSharpParserBase::IsNotSpreadOrWith()
{
    size_t kind = _input->LA(1);
    return kind != L::OP_RANGE && (kind != L::WITH || _input->LA(2) != L::OPEN_PARENS);
}

bool CSharpParserBase::IsNotContextualModifier()
{
    size_t kind = _input->LA(1);
    return kind != L::ASYNC && kind != L::PARTIAL;
}

bool CSharpParserBase::IsConstantPattern()
{
    Scanner s(_input);
    if (s.kind() == L::NAMEOF && s.peek(1) == L::OPEN_PARENS) return true;
    if (s.kind() == L::OPEN_BRACKET || !IsNotVar()) return false;
    if (s.kind() == L::OPEN_PARENS)
    {
        if (!skipBalanced(s)) return true;
    }
    else
    {
        if (scanType(s) == ScanTypeFlags::NotType) return true;
        if (s.kind() == L::OPEN_PARENS && !skipBalanced(s)) return true;
    }
    return !endsPattern(s.kind());
}

bool CSharpParserBase::IsTypeInPattern()
{
    size_t kind = _input->LA(1);
    if (kind == L::NOT || kind == L::OPEN_PARENS) return false;
    if (kind == L::NAMEOF && _input->LA(2) == L::OPEN_PARENS) return false;
    return IsNotVar();
}

bool CSharpParserBase::IsImplicitObjectCreation()
{
    Scanner s(_input);
    if (s.kind() != L::OPEN_PARENS) return false;
    if (scanTupleType(s) == ScanTypeFlags::NotType) return true;
    size_t kind = s.kind();
    return kind != L::INTERR && kind != L::OPEN_BRACKET && kind != L::OPEN_PARENS;
}

bool CSharpParserBase::IsDeconstructionDeclaration()
{
    size_t kind = _input->LA(1);
    if (kind != L::VAR && !isPredefinedType(kind)) return false;
    Scanner s(_input, 2);
    if (s.kind() != L::OPEN_PARENS || !scanDesignation(s, true)) return false;
    return s.kind() == L::ASSIGNMENT || s.kind() == L::IN;
}

bool CSharpParserBase::IsOutDeclaration()
{
    Scanner s(_input);
    return scanType(s) != ScanTypeFlags::NotType && isIdentifier(s.kind());
}

bool CSharpParserBase::IsDeclarationInTuple()
{
    Scanner s(_input);
    size_t first = s.kind();
    if (first == L::AWAIT || scanType(s) == ScanTypeFlags::NotType) return false;
    bool permitTuple = s.k == 2 && (first == L::VAR || isPredefinedType(first));
    if (!scanDesignation(s, permitTuple)) return false;
    return s.kind() == L::COMMA || s.kind() == L::CLOSE_PARENS;
}

bool CSharpParserBase::IsNotParenthesizedPattern()
{
    Scanner s(_input);
    if (s.kind() != L::OPEN_PARENS || s.peek(1) == L::CLOSE_PARENS) return true;
    if (isIdentifier(s.peek(1)) && s.peek(2) == L::COLON) return true;
    int depth = 0;
    do
    {
        switch (s.kind())
        {
        case L::OPEN_BRACKET: case L::OPEN_PARENS: case L::OPEN_BRACE:
            depth++;
            break;
        case L::CLOSE_BRACKET: case L::CLOSE_PARENS: case L::CLOSE_BRACE:
            depth--;
            break;
        case L::COMMA:
            if (depth == 1) return true;
            break;
        case Token::EOF:
            return true;
        }
        s.next();
    } while (depth > 0);
    return s.kind() == L::OPEN_BRACE || isDesignationStart(s.kind(), s.peek(1));
}

bool CSharpParserBase::IsNotArrayCreationRank()
{
    if (_ctx == nullptr || _ctx->getRuleIndex() != P::RuleType_) return true;
    auto *creation = dynamic_cast<antlr4::ParserRuleContext *>(_ctx->parent);
    if (creation == nullptr || creation->getRuleIndex() != P::RulePrimary_expression_start
        || creation->getStart()->getType() != L::NEW) return true;
    Scanner s(_input);
    while (s.kind() == L::OPEN_BRACKET)
    {
        s.next();
        while (s.kind() == L::COMMA) s.next();
        if (s.kind() != L::CLOSE_BRACKET) return true;
        s.next();
    }
    return s.kind() != L::OPEN_BRACE;
}
