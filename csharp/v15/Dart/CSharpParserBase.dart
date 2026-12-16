// A port of CSharp/CSharpParserBase.cs. Keep the two in step: change both, in the same way.
// The comments that explain each decision are in the C# version.
// Rule contexts are told apart by rule index.

import 'dart:io';
import 'package:antlr4/antlr4.dart';
import 'CSharpLexer.dart';
import 'CSharpParser.dart';

const _ALL_SEMANTIC_FUNCTIONS = ["IsLocalVariableDeclaration"];

Set<String> _parseNoSemantics(List<String> args) {
    final result = <String>{};
    for (final a in args) {
        if (a.toLowerCase().startsWith("--no-semantics")) {
            final eq = a.indexOf("=");
            if (eq == -1) {
                for (final f in _ALL_SEMANTIC_FUNCTIONS) result.add(f);
            } else {
                for (final f in a.substring(eq + 1).split(",")) result.add(f.trim());
            }
        }
    }
    return result;
}

enum _ScanTypeFlags {
    NotType,
    MustBeType,
    GenericTypeOrMethod,
    GenericTypeOrExpression,
    NonGenericTypeOrExpression,
    AliasQualifiedName,
    NullableType,
    PointerOrMultiplication,
    TupleType,
}

class _Scanner {
    final TokenStream tokens;
    int k;
    _Scanner(this.tokens, [this.k = 1]);
    int kind() => tokens.LA(k)!;
    int peek(int n) => tokens.LA(k + n)!;
    void next() { this.k = this.k == -1 ? 1 : this.k + 1; }
}

bool _isIdentifier(int kind) {
    switch (kind) {
        case CSharpLexer.TOKEN_IDENTIFIER: case CSharpLexer.TOKEN_ADD: case CSharpLexer.TOKEN_ALIAS: case CSharpLexer.TOKEN_ARGLIST:
        case CSharpLexer.TOKEN_ASCENDING: case CSharpLexer.TOKEN_ASYNC: case CSharpLexer.TOKEN_AWAIT: case CSharpLexer.TOKEN_BY:
        case CSharpLexer.TOKEN_DESCENDING: case CSharpLexer.TOKEN_DYNAMIC: case CSharpLexer.TOKEN_EQUALS: case CSharpLexer.TOKEN_FROM:
        case CSharpLexer.TOKEN_GET: case CSharpLexer.TOKEN_GROUP: case CSharpLexer.TOKEN_INTO: case CSharpLexer.TOKEN_JOIN:
        case CSharpLexer.TOKEN_LET: case CSharpLexer.TOKEN_NAMEOF: case CSharpLexer.TOKEN_ON: case CSharpLexer.TOKEN_ORDERBY:
        case CSharpLexer.TOKEN_PARTIAL: case CSharpLexer.TOKEN_REMOVE: case CSharpLexer.TOKEN_SELECT: case CSharpLexer.TOKEN_SET:
        case CSharpLexer.TOKEN_UNMANAGED: case CSharpLexer.TOKEN_VAR: case CSharpLexer.TOKEN_WHEN: case CSharpLexer.TOKEN_WHERE:
        case CSharpLexer.TOKEN_YIELD: case CSharpLexer.TOKEN_ALLOWS: case CSharpLexer.TOKEN_AND: case CSharpLexer.TOKEN_CLOSED:
        case CSharpLexer.TOKEN_EXTENSION: case CSharpLexer.TOKEN_FIELD: case CSharpLexer.TOKEN_FILE: case CSharpLexer.TOKEN_GLOBAL:
        case CSharpLexer.TOKEN_INIT: case CSharpLexer.TOKEN_MANAGED: case CSharpLexer.TOKEN_NOT: case CSharpLexer.TOKEN_NOTNULL:
        case CSharpLexer.TOKEN_OR: case CSharpLexer.TOKEN_RECORD: case CSharpLexer.TOKEN_REQUIRED: case CSharpLexer.TOKEN_SCOPED:
        case CSharpLexer.TOKEN_UNION: case CSharpLexer.TOKEN_WITH:
            return true;
        default:
            return false;
    }
}

bool _isPredefinedType(int kind) {
    switch (kind) {
        case CSharpLexer.TOKEN_BOOL: case CSharpLexer.TOKEN_BYTE: case CSharpLexer.TOKEN_CHAR: case CSharpLexer.TOKEN_DECIMAL:
        case CSharpLexer.TOKEN_DOUBLE: case CSharpLexer.TOKEN_FLOAT: case CSharpLexer.TOKEN_INT: case CSharpLexer.TOKEN_LONG:
        case CSharpLexer.TOKEN_OBJECT: case CSharpLexer.TOKEN_SBYTE: case CSharpLexer.TOKEN_SHORT: case CSharpLexer.TOKEN_STRING:
        case CSharpLexer.TOKEN_UINT: case CSharpLexer.TOKEN_ULONG: case CSharpLexer.TOKEN_USHORT: case CSharpLexer.TOKEN_VOID:
            return true;
        default:
            return false;
    }
}

_ScanTypeFlags _scanType(_Scanner s) {
    var result = _scanNonArrayType(s);
    if (result == _ScanTypeFlags.NotType) return result;
    while (true) {
        switch (s.kind()) {
            case CSharpLexer.TOKEN_STAR:
                s.next();
                if (result != _ScanTypeFlags.MustBeType) result = _ScanTypeFlags.PointerOrMultiplication;
                continue;
            case CSharpLexer.TOKEN_INTERR:
                if (!_canFollowNullableType(s.peek(1))) return result;
                s.next();
                result = _ScanTypeFlags.NullableType;
                continue;
            case CSharpLexer.TOKEN_OPEN_BRACKET: {
                final save = s.k;
                s.next();
                while (s.kind() == CSharpLexer.TOKEN_COMMA) s.next();
                if (s.kind() != CSharpLexer.TOKEN_CLOSE_BRACKET) { s.k = save; return result; }
                s.next();
                result = _ScanTypeFlags.MustBeType;
                continue;
            }
        }
        return result;
    }
}

bool _canFollowNullableType(int kind) {
    switch (kind) {
        case CSharpLexer.TOKEN_CLOSE_PARENS: case CSharpLexer.TOKEN_CLOSE_BRACKET: case CSharpLexer.TOKEN_COMMA: case CSharpLexer.TOKEN_GT:
        case CSharpLexer.TOKEN_OPEN_BRACKET: case CSharpLexer.TOKEN_STAR: case CSharpLexer.TOKEN_INTERR: case CSharpLexer.TOKEN_SEMICOLON:
        case CSharpLexer.TOKEN_ASSIGNMENT: case CSharpLexer.TOKEN_OPEN_BRACE: case CSharpLexer.TOKEN_CLOSE_BRACE: case Token.EOF:
            return true;
        default:
            return _isIdentifier(kind);
    }
}

_ScanTypeFlags _scanNonArrayType(_Scanner s) {
    final kind = s.kind();
    if (kind == CSharpLexer.TOKEN_OPEN_PARENS) return _scanTupleType(s);
    if (_isPredefinedType(kind)) { s.next(); return _ScanTypeFlags.MustBeType; }
    if (kind == CSharpLexer.TOKEN_DELEGATE && s.peek(1) == CSharpLexer.TOKEN_STAR) return _scanFunctionPointerType(s);
    if (!_isIdentifier(kind)) return _ScanTypeFlags.NotType;

    late _ScanTypeFlags result;
    if (s.peek(1) == CSharpLexer.TOKEN_DOUBLE_COLON) {
        s.next();
        s.next();
        if (!_isIdentifier(s.kind())) return _ScanTypeFlags.NotType;
        result = _scanNamePart(s);
        if (result == _ScanTypeFlags.NotType) return result;
        if (result == _ScanTypeFlags.NonGenericTypeOrExpression) result = _ScanTypeFlags.AliasQualifiedName;
    } else {
        result = _scanNamePart(s);
        if (result == _ScanTypeFlags.NotType) return result;
    }
    while (s.kind() == CSharpLexer.TOKEN_DOT && _isIdentifier(s.peek(1))) {
        s.next();
        final part = _scanNamePart(s);
        if (part == _ScanTypeFlags.NotType) return part;
        if (part != _ScanTypeFlags.NonGenericTypeOrExpression) result = part;
        else if (result == _ScanTypeFlags.AliasQualifiedName) result = _ScanTypeFlags.AliasQualifiedName;
    }
    return result;
}

_ScanTypeFlags _scanNamePart(_Scanner s) {
    s.next();
    if (s.kind() != CSharpLexer.TOKEN_LT) return _ScanTypeFlags.NonGenericTypeOrExpression;
    final save = s.k;
    final args = _scanTypeArgumentList(s);
    if (args == _ScanTypeFlags.NotType) { s.k = save; return _ScanTypeFlags.NonGenericTypeOrExpression; }
    return args;
}

_ScanTypeFlags _scanTypeArgumentList(_Scanner s) {
    s.next();
    if (s.kind() == CSharpLexer.TOKEN_GT || s.kind() == CSharpLexer.TOKEN_COMMA) {
        while (s.kind() == CSharpLexer.TOKEN_COMMA) s.next();
        if (s.kind() != CSharpLexer.TOKEN_GT) return _ScanTypeFlags.NotType;
        s.next();
        return _ScanTypeFlags.GenericTypeOrMethod;
    }
    var result = _ScanTypeFlags.GenericTypeOrExpression;
    while (true) {
        final arg = _scanType(s);
        if (arg == _ScanTypeFlags.NotType) return arg;
        if (arg == _ScanTypeFlags.MustBeType || arg == _ScanTypeFlags.NullableType || arg == _ScanTypeFlags.AliasQualifiedName
            || arg == _ScanTypeFlags.GenericTypeOrMethod || arg == _ScanTypeFlags.TupleType || arg == _ScanTypeFlags.PointerOrMultiplication)
            result = _ScanTypeFlags.GenericTypeOrMethod;
        if (s.kind() == CSharpLexer.TOKEN_COMMA) { s.next(); continue; }
        if (s.kind() == CSharpLexer.TOKEN_GT) { s.next(); return result; }
        return _ScanTypeFlags.NotType;
    }
}

_ScanTypeFlags _scanTupleType(_Scanner s) {
    s.next();
    var elements = 0;
    while (true) {
        if (_scanType(s) == _ScanTypeFlags.NotType) return _ScanTypeFlags.NotType;
        if (_isIdentifier(s.kind())) s.next();
        elements++;
        if (s.kind() == CSharpLexer.TOKEN_COMMA) { s.next(); continue; }
        if (s.kind() != CSharpLexer.TOKEN_CLOSE_PARENS || elements < 2) return _ScanTypeFlags.NotType;
        s.next();
        return _ScanTypeFlags.TupleType;
    }
}

bool _scanDesignation(_Scanner s, bool permitTuple) {
    if (_isIdentifier(s.kind())) { s.next(); return true; }
    if (s.kind() != CSharpLexer.TOKEN_OPEN_PARENS || !permitTuple) return false;
    var sawComma = false;
    while (true) {
        s.next();
        if (!_scanDesignation(s, true)) return false;
        if (s.kind() == CSharpLexer.TOKEN_COMMA) { sawComma = true; continue; }
        if (s.kind() != CSharpLexer.TOKEN_CLOSE_PARENS) return false;
        s.next();
        return sawComma;
    }
}

_ScanTypeFlags _scanFunctionPointerType(_Scanner s) {
    s.next();
    s.next();
    if (s.kind() == CSharpLexer.TOKEN_MANAGED) s.next();
    else if (s.kind() == CSharpLexer.TOKEN_UNMANAGED) {
        s.next();
        if (s.kind() == CSharpLexer.TOKEN_OPEN_BRACKET) {
            s.next();
            while (_isIdentifier(s.kind()) || s.kind() == CSharpLexer.TOKEN_COMMA) s.next();
            if (s.kind() != CSharpLexer.TOKEN_CLOSE_BRACKET) return _ScanTypeFlags.NotType;
            s.next();
        }
    }
    if (s.kind() != CSharpLexer.TOKEN_LT) return _ScanTypeFlags.NotType;
    s.next();
    while (true) {
        while (s.kind() == CSharpLexer.TOKEN_REF || s.kind() == CSharpLexer.TOKEN_IN || s.kind() == CSharpLexer.TOKEN_OUT || s.kind() == CSharpLexer.TOKEN_READONLY) s.next();
        if (_scanType(s) == _ScanTypeFlags.NotType) return _ScanTypeFlags.NotType;
        if (s.kind() == CSharpLexer.TOKEN_COMMA) { s.next(); continue; }
        if (s.kind() != CSharpLexer.TOKEN_GT) return _ScanTypeFlags.NotType;
        s.next();
        return _ScanTypeFlags.MustBeType;
    }
}

bool _scanCast(_Scanner s) {
    if (s.kind() != CSharpLexer.TOKEN_OPEN_PARENS) return false;
    s.next();
    final type = _scanType(s);
    if (type == _ScanTypeFlags.NotType || s.kind() != CSharpLexer.TOKEN_CLOSE_PARENS) return false;
    s.next();
    switch (type) {
        case _ScanTypeFlags.MustBeType:
        case _ScanTypeFlags.PointerOrMultiplication:
        case _ScanTypeFlags.NullableType:
        case _ScanTypeFlags.AliasQualifiedName:
            return true;
        default:
            if (s.kind() == CSharpLexer.TOKEN_OPEN_BRACKET) return type != _ScanTypeFlags.NonGenericTypeOrExpression;
            return _canFollowCast(s.kind());
    }
}

bool _canFollowCast(int kind) {
    switch (kind) {
        case CSharpLexer.TOKEN_AS: case CSharpLexer.TOKEN_IS: case CSharpLexer.TOKEN_SEMICOLON: case CSharpLexer.TOKEN_CLOSE_PARENS:
        case CSharpLexer.TOKEN_CLOSE_BRACKET: case CSharpLexer.TOKEN_OPEN_BRACE: case CSharpLexer.TOKEN_CLOSE_BRACE: case CSharpLexer.TOKEN_COMMA:
        case CSharpLexer.TOKEN_ASSIGNMENT: case CSharpLexer.TOKEN_OP_ADD_ASSIGNMENT: case CSharpLexer.TOKEN_OP_SUB_ASSIGNMENT:
        case CSharpLexer.TOKEN_OP_MULT_ASSIGNMENT: case CSharpLexer.TOKEN_OP_DIV_ASSIGNMENT: case CSharpLexer.TOKEN_OP_MOD_ASSIGNMENT:
        case CSharpLexer.TOKEN_OP_AND_ASSIGNMENT: case CSharpLexer.TOKEN_OP_OR_ASSIGNMENT: case CSharpLexer.TOKEN_OP_XOR_ASSIGNMENT:
        case CSharpLexer.TOKEN_OP_LEFT_SHIFT_ASSIGNMENT: case CSharpLexer.TOKEN_OP_COALESCING_ASSIGNMENT: case CSharpLexer.TOKEN_INTERR:
        case CSharpLexer.TOKEN_COLON: case CSharpLexer.TOKEN_OP_OR: case CSharpLexer.TOKEN_OP_AND: case CSharpLexer.TOKEN_BITWISE_OR:
        case CSharpLexer.TOKEN_CARET: case CSharpLexer.TOKEN_AMP: case CSharpLexer.TOKEN_OP_EQ: case CSharpLexer.TOKEN_OP_NE: case CSharpLexer.TOKEN_LT:
        case CSharpLexer.TOKEN_OP_LE: case CSharpLexer.TOKEN_GT: case CSharpLexer.TOKEN_OP_GE: case CSharpLexer.TOKEN_OP_LEFT_SHIFT:
        case CSharpLexer.TOKEN_PLUS: case CSharpLexer.TOKEN_MINUS: case CSharpLexer.TOKEN_STAR: case CSharpLexer.TOKEN_DIV: case CSharpLexer.TOKEN_PERCENT:
        case CSharpLexer.TOKEN_OP_INC: case CSharpLexer.TOKEN_OP_DEC: case CSharpLexer.TOKEN_OPEN_BRACKET: case CSharpLexer.TOKEN_DOT:
        case CSharpLexer.TOKEN_OP_PTR: case CSharpLexer.TOKEN_OP_COALESCING: case CSharpLexer.TOKEN_SWITCH: case CSharpLexer.TOKEN_OP_RANGE:
        case Token.EOF:
            return false;
        default:
            return true;
    }
}

bool _isTypeModifier(int kind, int next) {
    switch (kind) {
        case CSharpLexer.TOKEN_NEW: case CSharpLexer.TOKEN_PUBLIC: case CSharpLexer.TOKEN_PROTECTED: case CSharpLexer.TOKEN_INTERNAL:
        case CSharpLexer.TOKEN_PRIVATE: case CSharpLexer.TOKEN_READONLY: case CSharpLexer.TOKEN_SEALED: case CSharpLexer.TOKEN_ABSTRACT:
        case CSharpLexer.TOKEN_STATIC: case CSharpLexer.TOKEN_UNSAFE: case CSharpLexer.TOKEN_REF:
            return true;
        case CSharpLexer.TOKEN_PARTIAL: case CSharpLexer.TOKEN_FILE: case CSharpLexer.TOKEN_CLOSED:
            return !_isIdentifierOnly(next) || next == CSharpLexer.TOKEN_RECORD;
        default:
            return false;
    }
}

bool _isIdentifierOnly(int kind) {
    return _isIdentifier(kind) || kind == CSharpLexer.TOKEN_ASSIGNMENT || kind == CSharpLexer.TOKEN_DOT || kind == CSharpLexer.TOKEN_OPEN_PARENS
        || kind == CSharpLexer.TOKEN_SEMICOLON || kind == CSharpLexer.TOKEN_OPEN_BRACKET || kind == CSharpLexer.TOKEN_LT;
}

bool _skipBalanced(_Scanner s) {
    var depth = 0;
    do {
        switch (s.kind()) {
            case CSharpLexer.TOKEN_OPEN_BRACKET: case CSharpLexer.TOKEN_OPEN_PARENS: case CSharpLexer.TOKEN_OPEN_BRACE:
                depth++;
                break;
            case CSharpLexer.TOKEN_CLOSE_BRACKET: case CSharpLexer.TOKEN_CLOSE_PARENS: case CSharpLexer.TOKEN_CLOSE_BRACE:
                depth--;
                break;
            case Token.EOF:
                return false;
        }
        s.next();
    } while (depth > 0);
    return true;
}

bool _isDesignationStart(int kind, int next) {
    if (kind == CSharpLexer.TOKEN_OPEN_PARENS) return true;
    if (!_isIdentifier(kind)) return false;
    if (kind != CSharpLexer.TOKEN_AND && kind != CSharpLexer.TOKEN_OR && kind != CSharpLexer.TOKEN_WHEN) return true;
    switch (next) {
        case CSharpLexer.TOKEN_CLOSE_PARENS: case CSharpLexer.TOKEN_CLOSE_BRACKET: case CSharpLexer.TOKEN_CLOSE_BRACE:
        case CSharpLexer.TOKEN_COMMA: case CSharpLexer.TOKEN_SEMICOLON: case CSharpLexer.TOKEN_COLON: case CSharpLexer.TOKEN_ASSIGNMENT:
        case CSharpLexer.TOKEN_INTERR: case CSharpLexer.TOKEN_OP_AND: case CSharpLexer.TOKEN_OP_OR: case CSharpLexer.TOKEN_OP_EQ:
        case CSharpLexer.TOKEN_OP_NE: case CSharpLexer.TOKEN_AMP: case CSharpLexer.TOKEN_BITWISE_OR: case CSharpLexer.TOKEN_CARET:
        case CSharpLexer.TOKEN_OP_COALESCING: case Token.EOF:
            return true;
        default:
            return false;
    }
}

bool _endsPattern(int kind) {
    switch (kind) {
        case CSharpLexer.TOKEN_CLOSE_PARENS: case CSharpLexer.TOKEN_CLOSE_BRACKET: case CSharpLexer.TOKEN_CLOSE_BRACE:
        case CSharpLexer.TOKEN_COMMA: case CSharpLexer.TOKEN_SEMICOLON: case CSharpLexer.TOKEN_COLON: case CSharpLexer.TOKEN_ASSIGNMENT:
        case CSharpLexer.TOKEN_WHEN: case CSharpLexer.TOKEN_AND: case CSharpLexer.TOKEN_OR: case Token.EOF:
            return true;
        default:
            return false;
    }
}

int _ruleIndex(dynamic ctx) { return ctx.ruleIndex; }

bool _hasToken(dynamic ctx, int type) {
    if (ctx.children == null) return false;
    for (final c in ctx.children) {
        if (c is TerminalNode && c.symbol.type == type) return true;
    }
    return false;
}

bool _hasModifier(dynamic ctx, int type) {
    if (ctx.children == null) return false;
    for (final c in ctx.children) {
        if (c is TerminalNode) {
            if (c.symbol.type == type) return true;
            continue;
        }
        final index = _ruleIndex(c);
        if ((index == RULE_all_member_modifiers || index == RULE_all_member_modifier
            || index == RULE_local_function_modifiers || index == RULE_local_function_header)
            && _hasModifier(c, type)) return true;
    }
    return false;
}

abstract class CSharpParserBase extends Parser {
    late Set<String> _noSemantics;

    CSharpParserBase(TokenStream input) : super(input) {
        this._noSemantics = _parseNoSemantics(Platform.executableArguments);
    }

    bool IsRightArrow() { return this._areAdjacent(); }
    bool IsRightShift() { return this._areAdjacent(); }
    bool IsRightShiftAssignment() { return this._areAdjacent(); }

    bool _areAdjacent() {
        final first = this.tokenStream.LT(-2);
        final second = this.tokenStream.LT(-1);
        return first != null && second != null && first.tokenIndex + 1 == second.tokenIndex;
    }

    bool AreAdjacent3() {
        final first = this.tokenStream.LT(-3);
        final second = this.tokenStream.LT(-2);
        final third = this.tokenStream.LT(-1);
        return first != null && second != null && third != null
            && first.tokenIndex + 1 == second.tokenIndex && second.tokenIndex + 1 == third.tokenIndex;
    }

    bool IsLocalVariableDeclaration() {
        if (this._noSemantics.contains("IsLocalVariableDeclaration")) return true;
        final dynamic ctx = this.context;
        if (ctx == null || _ruleIndex(ctx) != RULE_local_variable_declaration) return true;
        final localVariableType = ctx.local_variable_type();
        if (localVariableType == null) return true;
        return localVariableType.text != "var";
    }

    bool IsCastExpression() { return _scanCast(new _Scanner(this.tokenStream)); }

    bool IsNotCast() { return !_scanCast(new _Scanner(this.tokenStream, -1)); }

    bool IsNotCastExpression() { return !_scanCast(new _Scanner(this.tokenStream)); }

    bool IsTypeArgumentList() {
        final s = new _Scanner(this.tokenStream);
        if (s.kind() != CSharpLexer.TOKEN_LT) return false;
        final args = _scanTypeArgumentList(s);
        if (args == _ScanTypeFlags.NotType) return false;
        if (args == _ScanTypeFlags.GenericTypeOrMethod) return true;
        switch (s.kind()) {
            case CSharpLexer.TOKEN_OPEN_PARENS: case CSharpLexer.TOKEN_CLOSE_PARENS: case CSharpLexer.TOKEN_CLOSE_BRACKET:
            case CSharpLexer.TOKEN_CLOSE_BRACE: case CSharpLexer.TOKEN_COLON: case CSharpLexer.TOKEN_SEMICOLON: case CSharpLexer.TOKEN_COMMA:
            case CSharpLexer.TOKEN_DOT: case CSharpLexer.TOKEN_INTERR: case CSharpLexer.TOKEN_OP_EQ: case CSharpLexer.TOKEN_OP_NE:
            case CSharpLexer.TOKEN_BITWISE_OR: case CSharpLexer.TOKEN_CARET: case CSharpLexer.TOKEN_OP_AND: case CSharpLexer.TOKEN_OP_OR:
            case CSharpLexer.TOKEN_AMP: case CSharpLexer.TOKEN_OPEN_BRACKET: case Token.EOF:
                return true;
            default:
                return false;
        }
    }

    bool IsTypeDeclarationStart() {
        final s = new _Scanner(this.tokenStream);
        while (s.kind() == CSharpLexer.TOKEN_OPEN_BRACKET) {
            if (!_skipBalanced(s)) return false;
        }
        while (_isTypeModifier(s.kind(), s.peek(1))) s.next();
        switch (s.kind()) {
            case CSharpLexer.TOKEN_CLASS: case CSharpLexer.TOKEN_STRUCT: case CSharpLexer.TOKEN_INTERFACE: case CSharpLexer.TOKEN_ENUM:
            case CSharpLexer.TOKEN_NAMESPACE:
                return true;
            case CSharpLexer.TOKEN_DELEGATE:
                return s.peek(1) != CSharpLexer.TOKEN_OPEN_PARENS && s.peek(1) != CSharpLexer.TOKEN_OPEN_BRACE && s.peek(1) != CSharpLexer.TOKEN_STAR;
            case CSharpLexer.TOKEN_RECORD:
                return _isIdentifier(s.peek(1)) || s.peek(1) == CSharpLexer.TOKEN_CLASS || s.peek(1) == CSharpLexer.TOKEN_STRUCT;
            case CSharpLexer.TOKEN_UNION:
                return _isIdentifier(s.peek(1));
            default:
                return false;
        }
    }

    bool IsPatternDesignation() { return _isDesignationStart(this.tokenStream.LA(1)!, this.tokenStream.LA(2)!); }

    bool IsAwaitIdentifier() {
        for (dynamic ctx = this.context; ctx != null; ctx = ctx.parent) {
            switch (_ruleIndex(ctx)) {
                case RULE_global_statement:
                    return false;
                case RULE_lambda_expression:
                    if (_hasToken(ctx, CSharpLexer.TOKEN_ASYNC)) return false;
                    break;
                case RULE_primary_expression_start:
                    if (_hasToken(ctx, CSharpLexer.TOKEN_DELEGATE) && _hasToken(ctx, CSharpLexer.TOKEN_ASYNC)) return false;
                    break;
                case RULE_local_function_header:
                case RULE_local_function_declaration:
                case RULE_type_declaration:
                case RULE_class_member_declaration:
                case RULE_struct_member_declaration:
                case RULE_interface_member_declaration:
                    return !_hasModifier(ctx, CSharpLexer.TOKEN_ASYNC);
            }
        }
        return true;
    }

    bool IsNotLessThan() { return this.tokenStream.LA(1)! != CSharpLexer.TOKEN_LT; }

    bool IsDefaultLiteral() { return this.tokenStream.LA(2)! != CSharpLexer.TOKEN_OPEN_PARENS; }

    bool IsNotNegatedPattern() { return this.tokenStream.LA(1)! != CSharpLexer.TOKEN_NOT; }

    bool IsPredefinedTypeAccess() { return this.tokenStream.LA(2)! == CSharpLexer.TOKEN_DOT; }

    bool IsNotLocalDeclaration() {
        final s = new _Scanner(this.tokenStream);
        if (s.kind() == CSharpLexer.TOKEN_AWAIT) return true;
        if (_scanType(s) == _ScanTypeFlags.NotType || !_isIdentifier(s.kind())) return true;
        final next = s.peek(1);
        return next != CSharpLexer.TOKEN_ASSIGNMENT && next != CSharpLexer.TOKEN_SEMICOLON && next != CSharpLexer.TOKEN_COMMA;
    }

    bool IsNotElse() { return this.tokenStream.LA(1)! != CSharpLexer.TOKEN_ELSE; }

    bool IsNotVar() {
        if (this.tokenStream.LA(1)! != CSharpLexer.TOKEN_VAR) return true;
        final next = this.tokenStream.LA(2)!;
        return !_isIdentifier(next) && next != CSharpLexer.TOKEN_OPEN_PARENS;
    }

    bool IsAfterCoalescing() { return this.tokenStream.LA(-1)! == CSharpLexer.TOKEN_OP_COALESCING; }

    bool IsNotGlobalAttribute() {
        if (this.tokenStream.LA(1)! != CSharpLexer.TOKEN_OPEN_BRACKET || this.tokenStream.LA(3)! != CSharpLexer.TOKEN_COLON) return true;
        final target = this.tokenStream.LT(2)!.text;
        return target != "assembly" && target != "module";
    }

    bool IsNotRangeOperand() {
        switch (this.tokenStream.LA(1)!) {
            case CSharpLexer.TOKEN_CARET: case CSharpLexer.TOKEN_PLUS: case CSharpLexer.TOKEN_MINUS: case CSharpLexer.TOKEN_STAR:
            case CSharpLexer.TOKEN_AMP:
                return false;
            default:
                return true;
        }
    }

    bool IsNotSpreadOrWith() {
        final kind = this.tokenStream.LA(1)!;
        return kind != CSharpLexer.TOKEN_OP_RANGE && (kind != CSharpLexer.TOKEN_WITH || this.tokenStream.LA(2)! != CSharpLexer.TOKEN_OPEN_PARENS);
    }

    bool IsNotContextualModifier() {
        final kind = this.tokenStream.LA(1)!;
        return kind != CSharpLexer.TOKEN_ASYNC && kind != CSharpLexer.TOKEN_PARTIAL;
    }

    bool IsConstantPattern() {
        final s = new _Scanner(this.tokenStream);
        if (s.kind() == CSharpLexer.TOKEN_NAMEOF && s.peek(1) == CSharpLexer.TOKEN_OPEN_PARENS) return true;
        if (s.kind() == CSharpLexer.TOKEN_OPEN_BRACKET || !this.IsNotVar()) return false;
        if (s.kind() == CSharpLexer.TOKEN_OPEN_PARENS) {
            if (!_skipBalanced(s)) return true;
        } else {
            if (_scanType(s) == _ScanTypeFlags.NotType) return true;
            if (s.kind() == CSharpLexer.TOKEN_OPEN_PARENS && !_skipBalanced(s)) return true;
        }
        return !_endsPattern(s.kind());
    }

    bool IsTypeInPattern() {
        final kind = this.tokenStream.LA(1)!;
        if (kind == CSharpLexer.TOKEN_NOT || kind == CSharpLexer.TOKEN_OPEN_PARENS) return false;
        if (kind == CSharpLexer.TOKEN_NAMEOF && this.tokenStream.LA(2)! == CSharpLexer.TOKEN_OPEN_PARENS) return false;
        return this.IsNotVar();
    }

    bool IsImplicitObjectCreation() {
        final s = new _Scanner(this.tokenStream);
        if (s.kind() != CSharpLexer.TOKEN_OPEN_PARENS) return false;
        if (_scanTupleType(s) == _ScanTypeFlags.NotType) return true;
        final kind = s.kind();
        return kind != CSharpLexer.TOKEN_INTERR && kind != CSharpLexer.TOKEN_OPEN_BRACKET && kind != CSharpLexer.TOKEN_OPEN_PARENS;
    }

    bool IsDeconstructionDeclaration() {
        final kind = this.tokenStream.LA(1)!;
        if (kind != CSharpLexer.TOKEN_VAR && !_isPredefinedType(kind)) return false;
        final s = new _Scanner(this.tokenStream, 2);
        if (s.kind() != CSharpLexer.TOKEN_OPEN_PARENS || !_scanDesignation(s, true)) return false;
        return s.kind() == CSharpLexer.TOKEN_ASSIGNMENT || s.kind() == CSharpLexer.TOKEN_IN;
    }

    bool IsOutDeclaration() {
        final s = new _Scanner(this.tokenStream);
        return _scanType(s) != _ScanTypeFlags.NotType && _isIdentifier(s.kind());
    }

    bool IsDeclarationInTuple() {
        final s = new _Scanner(this.tokenStream);
        final first = s.kind();
        if (first == CSharpLexer.TOKEN_AWAIT || _scanType(s) == _ScanTypeFlags.NotType) return false;
        final permitTuple = s.k == 2 && (first == CSharpLexer.TOKEN_VAR || _isPredefinedType(first));
        if (!_scanDesignation(s, permitTuple)) return false;
        return s.kind() == CSharpLexer.TOKEN_COMMA || s.kind() == CSharpLexer.TOKEN_CLOSE_PARENS;
    }

    bool IsNotParenthesizedPattern() {
        final s = new _Scanner(this.tokenStream);
        if (s.kind() != CSharpLexer.TOKEN_OPEN_PARENS || s.peek(1) == CSharpLexer.TOKEN_CLOSE_PARENS) return true;
        if (_isIdentifier(s.peek(1)) && s.peek(2) == CSharpLexer.TOKEN_COLON) return true;
        var depth = 0;
        do {
            switch (s.kind()) {
                case CSharpLexer.TOKEN_OPEN_BRACKET: case CSharpLexer.TOKEN_OPEN_PARENS: case CSharpLexer.TOKEN_OPEN_BRACE:
                    depth++;
                    break;
                case CSharpLexer.TOKEN_CLOSE_BRACKET: case CSharpLexer.TOKEN_CLOSE_PARENS: case CSharpLexer.TOKEN_CLOSE_BRACE:
                    depth--;
                    break;
                case CSharpLexer.TOKEN_COMMA:
                    if (depth == 1) return true;
                    break;
                case Token.EOF:
                    return true;
            }
            s.next();
        } while (depth > 0);
        return s.kind() == CSharpLexer.TOKEN_OPEN_BRACE || _isDesignationStart(s.kind(), s.peek(1));
    }

    bool IsNotArrayCreationRank() {
        final dynamic ctx = this.context;
        if (ctx == null || _ruleIndex(ctx) != RULE_type_) return true;
        final dynamic creation = ctx.parent;
        if (creation == null || _ruleIndex(creation) != RULE_primary_expression_start
            || creation.start.type != CSharpLexer.TOKEN_NEW) return true;
        final s = new _Scanner(this.tokenStream);
        while (s.kind() == CSharpLexer.TOKEN_OPEN_BRACKET) {
            s.next();
            while (s.kind() == CSharpLexer.TOKEN_COMMA) s.next();
            if (s.kind() != CSharpLexer.TOKEN_CLOSE_BRACKET) return true;
            s.next();
        }
        return s.kind() != CSharpLexer.TOKEN_OPEN_BRACE;
    }
}
