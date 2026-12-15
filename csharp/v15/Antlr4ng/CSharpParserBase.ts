// A port of CSharp/CSharpParserBase.cs. Keep the two in step: change both, in the same way.
// The comments that explain each decision are in the C# version.
// This is the TypeScript port, for the antlr4ng runtime. Rule contexts are told apart by rule index.

import { Parser, Token, TokenStream } from "antlr4ng";
import { CSharpLexer } from "./CSharpLexer.js";
import { CSharpParser } from "./CSharpParser.js";

const ALL_SEMANTIC_FUNCTIONS = ["IsLocalVariableDeclaration"];

function parseNoSemantics(args: string[]): Set<string> {
    const result = new Set<string>();
    for (const a of args) {
        if (a.toLowerCase().startsWith("--no-semantics")) {
            const eq = a.indexOf("=");
            if (eq === -1) {
                for (const f of ALL_SEMANTIC_FUNCTIONS) result.add(f);
            } else {
                for (const f of a.substring(eq + 1).split(",")) result.add(f.trim());
            }
        }
    }
    return result;
}

enum ScanTypeFlags {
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

class Scanner {
    constructor(private tokens: TokenStream, public k: number = 1) { }
    kind(): number { return this.tokens.LA(this.k); }
    peek(n: number): number { return this.tokens.LA(this.k + n); }
    next(): void { this.k = this.k === -1 ? 1 : this.k + 1; }
}

function isIdentifier(kind: number): boolean {
    switch (kind) {
        case CSharpLexer.IDENTIFIER: case CSharpLexer.ADD: case CSharpLexer.ALIAS: case CSharpLexer.ARGLIST:
        case CSharpLexer.ASCENDING: case CSharpLexer.ASYNC: case CSharpLexer.AWAIT: case CSharpLexer.BY:
        case CSharpLexer.DESCENDING: case CSharpLexer.DYNAMIC: case CSharpLexer.EQUALS: case CSharpLexer.FROM:
        case CSharpLexer.GET: case CSharpLexer.GROUP: case CSharpLexer.INTO: case CSharpLexer.JOIN:
        case CSharpLexer.LET: case CSharpLexer.NAMEOF: case CSharpLexer.ON: case CSharpLexer.ORDERBY:
        case CSharpLexer.PARTIAL: case CSharpLexer.REMOVE: case CSharpLexer.SELECT: case CSharpLexer.SET:
        case CSharpLexer.UNMANAGED: case CSharpLexer.VAR: case CSharpLexer.WHEN: case CSharpLexer.WHERE:
        case CSharpLexer.YIELD: case CSharpLexer.ALLOWS: case CSharpLexer.AND: case CSharpLexer.CLOSED:
        case CSharpLexer.EXTENSION: case CSharpLexer.FIELD: case CSharpLexer.FILE: case CSharpLexer.GLOBAL:
        case CSharpLexer.INIT: case CSharpLexer.MANAGED: case CSharpLexer.NOT: case CSharpLexer.NOTNULL:
        case CSharpLexer.OR: case CSharpLexer.RECORD: case CSharpLexer.REQUIRED: case CSharpLexer.SCOPED:
        case CSharpLexer.UNION: case CSharpLexer.WITH:
            return true;
        default:
            return false;
    }
}

function isPredefinedType(kind: number): boolean {
    switch (kind) {
        case CSharpLexer.BOOL: case CSharpLexer.BYTE: case CSharpLexer.CHAR: case CSharpLexer.DECIMAL:
        case CSharpLexer.DOUBLE: case CSharpLexer.FLOAT: case CSharpLexer.INT: case CSharpLexer.LONG:
        case CSharpLexer.OBJECT: case CSharpLexer.SBYTE: case CSharpLexer.SHORT: case CSharpLexer.STRING:
        case CSharpLexer.UINT: case CSharpLexer.ULONG: case CSharpLexer.USHORT: case CSharpLexer.VOID:
            return true;
        default:
            return false;
    }
}

function scanType(s: Scanner): ScanTypeFlags {
    let result = scanNonArrayType(s);
    if (result === ScanTypeFlags.NotType) return result;
    while (true) {
        switch (s.kind()) {
            case CSharpLexer.STAR:
                s.next();
                if (result !== ScanTypeFlags.MustBeType) result = ScanTypeFlags.PointerOrMultiplication;
                continue;
            case CSharpLexer.INTERR:
                if (!canFollowNullableType(s.peek(1))) return result;
                s.next();
                result = ScanTypeFlags.NullableType;
                continue;
            case CSharpLexer.OPEN_BRACKET: {
                const save = s.k;
                s.next();
                while (s.kind() === CSharpLexer.COMMA) s.next();
                if (s.kind() !== CSharpLexer.CLOSE_BRACKET) { s.k = save; return result; }
                s.next();
                result = ScanTypeFlags.MustBeType;
                continue;
            }
        }
        return result;
    }
}

function canFollowNullableType(kind: number): boolean {
    switch (kind) {
        case CSharpLexer.CLOSE_PARENS: case CSharpLexer.CLOSE_BRACKET: case CSharpLexer.COMMA: case CSharpLexer.GT:
        case CSharpLexer.OPEN_BRACKET: case CSharpLexer.STAR: case CSharpLexer.INTERR: case CSharpLexer.SEMICOLON:
        case CSharpLexer.ASSIGNMENT: case CSharpLexer.OPEN_BRACE: case CSharpLexer.CLOSE_BRACE: case Token.EOF:
            return true;
        default:
            return isIdentifier(kind);
    }
}

function scanNonArrayType(s: Scanner): ScanTypeFlags {
    const kind = s.kind();
    if (kind === CSharpLexer.OPEN_PARENS) return scanTupleType(s);
    if (isPredefinedType(kind)) { s.next(); return ScanTypeFlags.MustBeType; }
    if (kind === CSharpLexer.DELEGATE && s.peek(1) === CSharpLexer.STAR) return scanFunctionPointerType(s);
    if (!isIdentifier(kind)) return ScanTypeFlags.NotType;

    let result: ScanTypeFlags;
    if (s.peek(1) === CSharpLexer.DOUBLE_COLON) {
        s.next();
        s.next();
        if (!isIdentifier(s.kind())) return ScanTypeFlags.NotType;
        result = scanNamePart(s);
        if (result === ScanTypeFlags.NotType) return result;
        if (result === ScanTypeFlags.NonGenericTypeOrExpression) result = ScanTypeFlags.AliasQualifiedName;
    } else {
        result = scanNamePart(s);
        if (result === ScanTypeFlags.NotType) return result;
    }
    while (s.kind() === CSharpLexer.DOT && isIdentifier(s.peek(1))) {
        s.next();
        const part = scanNamePart(s);
        if (part === ScanTypeFlags.NotType) return part;
        if (part !== ScanTypeFlags.NonGenericTypeOrExpression) result = part;
        else if (result === ScanTypeFlags.AliasQualifiedName) result = ScanTypeFlags.AliasQualifiedName;
    }
    return result;
}

function scanNamePart(s: Scanner): ScanTypeFlags {
    s.next();
    if (s.kind() !== CSharpLexer.LT) return ScanTypeFlags.NonGenericTypeOrExpression;
    const save = s.k;
    const args = scanTypeArgumentList(s);
    if (args === ScanTypeFlags.NotType) { s.k = save; return ScanTypeFlags.NonGenericTypeOrExpression; }
    return args;
}

function scanTypeArgumentList(s: Scanner): ScanTypeFlags {
    s.next();
    if (s.kind() === CSharpLexer.GT || s.kind() === CSharpLexer.COMMA) {
        while (s.kind() === CSharpLexer.COMMA) s.next();
        if (s.kind() !== CSharpLexer.GT) return ScanTypeFlags.NotType;
        s.next();
        return ScanTypeFlags.GenericTypeOrMethod;
    }
    let result = ScanTypeFlags.GenericTypeOrExpression;
    while (true) {
        const arg = scanType(s);
        if (arg === ScanTypeFlags.NotType) return arg;
        if (arg === ScanTypeFlags.MustBeType || arg === ScanTypeFlags.NullableType || arg === ScanTypeFlags.AliasQualifiedName
            || arg === ScanTypeFlags.GenericTypeOrMethod || arg === ScanTypeFlags.TupleType || arg === ScanTypeFlags.PointerOrMultiplication)
            result = ScanTypeFlags.GenericTypeOrMethod;
        if (s.kind() === CSharpLexer.COMMA) { s.next(); continue; }
        if (s.kind() === CSharpLexer.GT) { s.next(); return result; }
        return ScanTypeFlags.NotType;
    }
}

function scanTupleType(s: Scanner): ScanTypeFlags {
    s.next();
    let elements = 0;
    while (true) {
        if (scanType(s) === ScanTypeFlags.NotType) return ScanTypeFlags.NotType;
        if (isIdentifier(s.kind())) s.next();
        elements++;
        if (s.kind() === CSharpLexer.COMMA) { s.next(); continue; }
        if (s.kind() !== CSharpLexer.CLOSE_PARENS || elements < 2) return ScanTypeFlags.NotType;
        s.next();
        return ScanTypeFlags.TupleType;
    }
}

function scanDesignation(s: Scanner, permitTuple: boolean): boolean {
    if (isIdentifier(s.kind())) { s.next(); return true; }
    if (s.kind() !== CSharpLexer.OPEN_PARENS || !permitTuple) return false;
    let sawComma = false;
    while (true) {
        s.next();
        if (!scanDesignation(s, true)) return false;
        if (s.kind() === CSharpLexer.COMMA) { sawComma = true; continue; }
        if (s.kind() !== CSharpLexer.CLOSE_PARENS) return false;
        s.next();
        return sawComma;
    }
}

function scanFunctionPointerType(s: Scanner): ScanTypeFlags {
    s.next();
    s.next();
    if (s.kind() === CSharpLexer.MANAGED) s.next();
    else if (s.kind() === CSharpLexer.UNMANAGED) {
        s.next();
        if (s.kind() === CSharpLexer.OPEN_BRACKET) {
            s.next();
            while (isIdentifier(s.kind()) || s.kind() === CSharpLexer.COMMA) s.next();
            if (s.kind() !== CSharpLexer.CLOSE_BRACKET) return ScanTypeFlags.NotType;
            s.next();
        }
    }
    if (s.kind() !== CSharpLexer.LT) return ScanTypeFlags.NotType;
    s.next();
    while (true) {
        while (s.kind() === CSharpLexer.REF || s.kind() === CSharpLexer.IN || s.kind() === CSharpLexer.OUT || s.kind() === CSharpLexer.READONLY) s.next();
        if (scanType(s) === ScanTypeFlags.NotType) return ScanTypeFlags.NotType;
        if (s.kind() === CSharpLexer.COMMA) { s.next(); continue; }
        if (s.kind() !== CSharpLexer.GT) return ScanTypeFlags.NotType;
        s.next();
        return ScanTypeFlags.MustBeType;
    }
}

function scanCast(s: Scanner): boolean {
    if (s.kind() !== CSharpLexer.OPEN_PARENS) return false;
    s.next();
    const type = scanType(s);
    if (type === ScanTypeFlags.NotType || s.kind() !== CSharpLexer.CLOSE_PARENS) return false;
    s.next();
    switch (type) {
        case ScanTypeFlags.MustBeType:
        case ScanTypeFlags.PointerOrMultiplication:
        case ScanTypeFlags.NullableType:
        case ScanTypeFlags.AliasQualifiedName:
            return true;
        default:
            if (s.kind() === CSharpLexer.OPEN_BRACKET) return type !== ScanTypeFlags.NonGenericTypeOrExpression;
            return canFollowCast(s.kind());
    }
}

function canFollowCast(kind: number): boolean {
    switch (kind) {
        case CSharpLexer.AS: case CSharpLexer.IS: case CSharpLexer.SEMICOLON: case CSharpLexer.CLOSE_PARENS:
        case CSharpLexer.CLOSE_BRACKET: case CSharpLexer.OPEN_BRACE: case CSharpLexer.CLOSE_BRACE: case CSharpLexer.COMMA:
        case CSharpLexer.ASSIGNMENT: case CSharpLexer.OP_ADD_ASSIGNMENT: case CSharpLexer.OP_SUB_ASSIGNMENT:
        case CSharpLexer.OP_MULT_ASSIGNMENT: case CSharpLexer.OP_DIV_ASSIGNMENT: case CSharpLexer.OP_MOD_ASSIGNMENT:
        case CSharpLexer.OP_AND_ASSIGNMENT: case CSharpLexer.OP_OR_ASSIGNMENT: case CSharpLexer.OP_XOR_ASSIGNMENT:
        case CSharpLexer.OP_LEFT_SHIFT_ASSIGNMENT: case CSharpLexer.OP_COALESCING_ASSIGNMENT: case CSharpLexer.INTERR:
        case CSharpLexer.COLON: case CSharpLexer.OP_OR: case CSharpLexer.OP_AND: case CSharpLexer.BITWISE_OR:
        case CSharpLexer.CARET: case CSharpLexer.AMP: case CSharpLexer.OP_EQ: case CSharpLexer.OP_NE: case CSharpLexer.LT:
        case CSharpLexer.OP_LE: case CSharpLexer.GT: case CSharpLexer.OP_GE: case CSharpLexer.OP_LEFT_SHIFT:
        case CSharpLexer.PLUS: case CSharpLexer.MINUS: case CSharpLexer.STAR: case CSharpLexer.DIV: case CSharpLexer.PERCENT:
        case CSharpLexer.OP_INC: case CSharpLexer.OP_DEC: case CSharpLexer.OPEN_BRACKET: case CSharpLexer.DOT:
        case CSharpLexer.OP_PTR: case CSharpLexer.OP_COALESCING: case CSharpLexer.SWITCH: case CSharpLexer.OP_RANGE:
        case Token.EOF:
            return false;
        default:
            return true;
    }
}

function isTypeModifier(kind: number, next: number): boolean {
    switch (kind) {
        case CSharpLexer.NEW: case CSharpLexer.PUBLIC: case CSharpLexer.PROTECTED: case CSharpLexer.INTERNAL:
        case CSharpLexer.PRIVATE: case CSharpLexer.READONLY: case CSharpLexer.SEALED: case CSharpLexer.ABSTRACT:
        case CSharpLexer.STATIC: case CSharpLexer.UNSAFE: case CSharpLexer.REF:
            return true;
        case CSharpLexer.PARTIAL: case CSharpLexer.FILE: case CSharpLexer.CLOSED:
            return !isIdentifierOnly(next) || next === CSharpLexer.RECORD;
        default:
            return false;
    }
}

function isIdentifierOnly(kind: number): boolean {
    return isIdentifier(kind) || kind === CSharpLexer.ASSIGNMENT || kind === CSharpLexer.DOT || kind === CSharpLexer.OPEN_PARENS
        || kind === CSharpLexer.SEMICOLON || kind === CSharpLexer.OPEN_BRACKET || kind === CSharpLexer.LT;
}

function skipBalanced(s: Scanner): boolean {
    let depth = 0;
    do {
        switch (s.kind()) {
            case CSharpLexer.OPEN_BRACKET: case CSharpLexer.OPEN_PARENS: case CSharpLexer.OPEN_BRACE:
                depth++;
                break;
            case CSharpLexer.CLOSE_BRACKET: case CSharpLexer.CLOSE_PARENS: case CSharpLexer.CLOSE_BRACE:
                depth--;
                break;
            case Token.EOF:
                return false;
        }
        s.next();
    } while (depth > 0);
    return true;
}

function isDesignationStart(kind: number, next: number): boolean {
    if (kind === CSharpLexer.OPEN_PARENS) return true;
    if (!isIdentifier(kind)) return false;
    if (kind !== CSharpLexer.AND && kind !== CSharpLexer.OR && kind !== CSharpLexer.WHEN) return true;
    switch (next) {
        case CSharpLexer.CLOSE_PARENS: case CSharpLexer.CLOSE_BRACKET: case CSharpLexer.CLOSE_BRACE:
        case CSharpLexer.COMMA: case CSharpLexer.SEMICOLON: case CSharpLexer.COLON: case CSharpLexer.ASSIGNMENT:
        case CSharpLexer.INTERR: case CSharpLexer.OP_AND: case CSharpLexer.OP_OR: case CSharpLexer.OP_EQ:
        case CSharpLexer.OP_NE: case CSharpLexer.AMP: case CSharpLexer.BITWISE_OR: case CSharpLexer.CARET:
        case CSharpLexer.OP_COALESCING: case Token.EOF:
            return true;
        default:
            return false;
    }
}

function endsPattern(kind: number): boolean {
    switch (kind) {
        case CSharpLexer.CLOSE_PARENS: case CSharpLexer.CLOSE_BRACKET: case CSharpLexer.CLOSE_BRACE:
        case CSharpLexer.COMMA: case CSharpLexer.SEMICOLON: case CSharpLexer.COLON: case CSharpLexer.ASSIGNMENT:
        case CSharpLexer.WHEN: case CSharpLexer.AND: case CSharpLexer.OR: case Token.EOF:
            return true;
        default:
            return false;
    }
}

function ruleIndex(ctx: any): number { return ctx.ruleIndex; }

function hasToken(ctx: any, type: number): boolean {
    if (!ctx.children) return false;
    for (const c of ctx.children) {
        if (c.symbol !== undefined && c.symbol.type === type) return true;
    }
    return false;
}

function hasModifier(ctx: any, type: number): boolean {
    if (!ctx.children) return false;
    for (const c of ctx.children) {
        if (c.symbol !== undefined) {
            if (c.symbol.type === type) return true;
            continue;
        }
        const index = ruleIndex(c);
        if ((index === CSharpParser.RULE_all_member_modifiers || index === CSharpParser.RULE_all_member_modifier
            || index === CSharpParser.RULE_local_function_modifiers || index === CSharpParser.RULE_local_function_header)
            && hasModifier(c, type)) return true;
    }
    return false;
}

export abstract class CSharpParserBase extends Parser {
    private _noSemantics: Set<string>;

    constructor(input: TokenStream) {
        super(input);
        this._noSemantics = parseNoSemantics(process.argv);
    }

    protected IsRightArrow(): boolean { return this.areAdjacent(); }
    protected IsRightShift(): boolean { return this.areAdjacent(); }
    protected IsRightShiftAssignment(): boolean { return this.areAdjacent(); }

    private areAdjacent(): boolean {
        const first = this.tokenStream.LT(-2);
        const second = this.tokenStream.LT(-1);
        return first != null && second != null && first.tokenIndex + 1 === second.tokenIndex;
    }

    protected AreAdjacent3(): boolean {
        const first = this.tokenStream.LT(-3);
        const second = this.tokenStream.LT(-2);
        const third = this.tokenStream.LT(-1);
        return first != null && second != null && third != null
            && first.tokenIndex + 1 === second.tokenIndex && second.tokenIndex + 1 === third.tokenIndex;
    }

    protected IsLocalVariableDeclaration(): boolean {
        if (this._noSemantics.has("IsLocalVariableDeclaration")) return true;
        const ctx: any = this.context;
        if (ctx == null || ruleIndex(ctx) !== CSharpParser.RULE_local_variable_declaration) return true;
        const localVariableType = ctx.local_variable_type();
        if (localVariableType == null) return true;
        return localVariableType.getText() !== "var";
    }

    protected IsCastExpression(): boolean { return scanCast(new Scanner(this.tokenStream)); }

    protected IsNotCast(): boolean { return !scanCast(new Scanner(this.tokenStream, -1)); }

    protected IsNotCastExpression(): boolean { return !scanCast(new Scanner(this.tokenStream)); }

    protected IsTypeArgumentList(): boolean {
        const s = new Scanner(this.tokenStream);
        if (s.kind() !== CSharpLexer.LT) return false;
        const args = scanTypeArgumentList(s);
        if (args === ScanTypeFlags.NotType) return false;
        if (args === ScanTypeFlags.GenericTypeOrMethod) return true;
        switch (s.kind()) {
            case CSharpLexer.OPEN_PARENS: case CSharpLexer.CLOSE_PARENS: case CSharpLexer.CLOSE_BRACKET:
            case CSharpLexer.CLOSE_BRACE: case CSharpLexer.COLON: case CSharpLexer.SEMICOLON: case CSharpLexer.COMMA:
            case CSharpLexer.DOT: case CSharpLexer.INTERR: case CSharpLexer.OP_EQ: case CSharpLexer.OP_NE:
            case CSharpLexer.BITWISE_OR: case CSharpLexer.CARET: case CSharpLexer.OP_AND: case CSharpLexer.OP_OR:
            case CSharpLexer.AMP: case CSharpLexer.OPEN_BRACKET: case Token.EOF:
                return true;
            default:
                return false;
        }
    }

    protected IsTypeDeclarationStart(): boolean {
        const s = new Scanner(this.tokenStream);
        while (s.kind() === CSharpLexer.OPEN_BRACKET) {
            if (!skipBalanced(s)) return false;
        }
        while (isTypeModifier(s.kind(), s.peek(1))) s.next();
        switch (s.kind()) {
            case CSharpLexer.CLASS: case CSharpLexer.STRUCT: case CSharpLexer.INTERFACE: case CSharpLexer.ENUM:
            case CSharpLexer.NAMESPACE:
                return true;
            case CSharpLexer.DELEGATE:
                return s.peek(1) !== CSharpLexer.OPEN_PARENS && s.peek(1) !== CSharpLexer.OPEN_BRACE && s.peek(1) !== CSharpLexer.STAR;
            case CSharpLexer.RECORD:
                return isIdentifier(s.peek(1)) || s.peek(1) === CSharpLexer.CLASS || s.peek(1) === CSharpLexer.STRUCT;
            case CSharpLexer.UNION:
                return isIdentifier(s.peek(1));
            default:
                return false;
        }
    }

    protected IsPatternDesignation(): boolean { return isDesignationStart(this.tokenStream.LA(1), this.tokenStream.LA(2)); }

    protected IsAwaitIdentifier(): boolean {
        for (let ctx: any = this.context; ctx != null; ctx = ctx.parent) {
            switch (ruleIndex(ctx)) {
                case CSharpParser.RULE_global_statement:
                    return false;
                case CSharpParser.RULE_lambda_expression:
                    if (hasToken(ctx, CSharpLexer.ASYNC)) return false;
                    break;
                case CSharpParser.RULE_primary_expression_start:
                    if (hasToken(ctx, CSharpLexer.DELEGATE) && hasToken(ctx, CSharpLexer.ASYNC)) return false;
                    break;
                case CSharpParser.RULE_local_function_header:
                case CSharpParser.RULE_local_function_declaration:
                case CSharpParser.RULE_type_declaration:
                case CSharpParser.RULE_class_member_declaration:
                case CSharpParser.RULE_struct_member_declaration:
                case CSharpParser.RULE_interface_member_declaration:
                    return !hasModifier(ctx, CSharpLexer.ASYNC);
            }
        }
        return true;
    }

    protected IsNotLessThan(): boolean { return this.tokenStream.LA(1) !== CSharpLexer.LT; }

    protected IsDefaultLiteral(): boolean { return this.tokenStream.LA(2) !== CSharpLexer.OPEN_PARENS; }

    protected IsNotNegatedPattern(): boolean { return this.tokenStream.LA(1) !== CSharpLexer.NOT; }

    protected IsPredefinedTypeAccess(): boolean { return this.tokenStream.LA(2) === CSharpLexer.DOT; }

    protected IsNotLocalDeclaration(): boolean {
        const s = new Scanner(this.tokenStream);
        if (s.kind() === CSharpLexer.AWAIT) return true;
        if (scanType(s) === ScanTypeFlags.NotType || !isIdentifier(s.kind())) return true;
        const next = s.peek(1);
        return next !== CSharpLexer.ASSIGNMENT && next !== CSharpLexer.SEMICOLON && next !== CSharpLexer.COMMA;
    }

    protected IsNotElse(): boolean { return this.tokenStream.LA(1) !== CSharpLexer.ELSE; }

    protected IsNotVar(): boolean {
        if (this.tokenStream.LA(1) !== CSharpLexer.VAR) return true;
        const next = this.tokenStream.LA(2);
        return !isIdentifier(next) && next !== CSharpLexer.OPEN_PARENS;
    }

    protected IsAfterCoalescing(): boolean { return this.tokenStream.LA(-1) === CSharpLexer.OP_COALESCING; }

    protected IsNotGlobalAttribute(): boolean {
        if (this.tokenStream.LA(1) !== CSharpLexer.OPEN_BRACKET || this.tokenStream.LA(3) !== CSharpLexer.COLON) return true;
        const target = this.tokenStream.LT(2)!.text;
        return target !== "assembly" && target !== "module";
    }

    protected IsNotRangeOperand(): boolean {
        switch (this.tokenStream.LA(1)) {
            case CSharpLexer.CARET: case CSharpLexer.PLUS: case CSharpLexer.MINUS: case CSharpLexer.STAR:
            case CSharpLexer.AMP:
                return false;
            default:
                return true;
        }
    }

    protected IsNotSpreadOrWith(): boolean {
        const kind = this.tokenStream.LA(1);
        return kind !== CSharpLexer.OP_RANGE && (kind !== CSharpLexer.WITH || this.tokenStream.LA(2) !== CSharpLexer.OPEN_PARENS);
    }

    protected IsNotContextualModifier(): boolean {
        const kind = this.tokenStream.LA(1);
        return kind !== CSharpLexer.ASYNC && kind !== CSharpLexer.PARTIAL;
    }

    protected IsConstantPattern(): boolean {
        const s = new Scanner(this.tokenStream);
        if (s.kind() === CSharpLexer.NAMEOF && s.peek(1) === CSharpLexer.OPEN_PARENS) return true;
        if (s.kind() === CSharpLexer.OPEN_BRACKET || !this.IsNotVar()) return false;
        if (s.kind() === CSharpLexer.OPEN_PARENS) {
            if (!skipBalanced(s)) return true;
        } else {
            if (scanType(s) === ScanTypeFlags.NotType) return true;
            if (s.kind() === CSharpLexer.OPEN_PARENS && !skipBalanced(s)) return true;
        }
        return !endsPattern(s.kind());
    }

    protected IsTypeInPattern(): boolean {
        const kind = this.tokenStream.LA(1);
        if (kind === CSharpLexer.NOT || kind === CSharpLexer.OPEN_PARENS) return false;
        if (kind === CSharpLexer.NAMEOF && this.tokenStream.LA(2) === CSharpLexer.OPEN_PARENS) return false;
        return this.IsNotVar();
    }

    protected IsImplicitObjectCreation(): boolean {
        const s = new Scanner(this.tokenStream);
        if (s.kind() !== CSharpLexer.OPEN_PARENS) return false;
        if (scanTupleType(s) === ScanTypeFlags.NotType) return true;
        const kind = s.kind();
        return kind !== CSharpLexer.INTERR && kind !== CSharpLexer.OPEN_BRACKET && kind !== CSharpLexer.OPEN_PARENS;
    }

    protected IsDeconstructionDeclaration(): boolean {
        const kind = this.tokenStream.LA(1);
        if (kind !== CSharpLexer.VAR && !isPredefinedType(kind)) return false;
        const s = new Scanner(this.tokenStream, 2);
        if (s.kind() !== CSharpLexer.OPEN_PARENS || !scanDesignation(s, true)) return false;
        return s.kind() === CSharpLexer.ASSIGNMENT || s.kind() === CSharpLexer.IN;
    }

    protected IsOutDeclaration(): boolean {
        const s = new Scanner(this.tokenStream);
        return scanType(s) !== ScanTypeFlags.NotType && isIdentifier(s.kind());
    }

    protected IsDeclarationInTuple(): boolean {
        const s = new Scanner(this.tokenStream);
        const first = s.kind();
        if (first === CSharpLexer.AWAIT || scanType(s) === ScanTypeFlags.NotType) return false;
        const permitTuple = s.k === 2 && (first === CSharpLexer.VAR || isPredefinedType(first));
        if (!scanDesignation(s, permitTuple)) return false;
        return s.kind() === CSharpLexer.COMMA || s.kind() === CSharpLexer.CLOSE_PARENS;
    }

    protected IsNotParenthesizedPattern(): boolean {
        const s = new Scanner(this.tokenStream);
        if (s.kind() !== CSharpLexer.OPEN_PARENS || s.peek(1) === CSharpLexer.CLOSE_PARENS) return true;
        if (isIdentifier(s.peek(1)) && s.peek(2) === CSharpLexer.COLON) return true;
        let depth = 0;
        do {
            switch (s.kind()) {
                case CSharpLexer.OPEN_BRACKET: case CSharpLexer.OPEN_PARENS: case CSharpLexer.OPEN_BRACE:
                    depth++;
                    break;
                case CSharpLexer.CLOSE_BRACKET: case CSharpLexer.CLOSE_PARENS: case CSharpLexer.CLOSE_BRACE:
                    depth--;
                    break;
                case CSharpLexer.COMMA:
                    if (depth === 1) return true;
                    break;
                case Token.EOF:
                    return true;
            }
            s.next();
        } while (depth > 0);
        return s.kind() === CSharpLexer.OPEN_BRACE || isDesignationStart(s.kind(), s.peek(1));
    }

    protected IsNotArrayCreationRank(): boolean {
        const ctx: any = this.context;
        if (ctx == null || ruleIndex(ctx) !== CSharpParser.RULE_type_) return true;
        const creation: any = ctx.parent;
        if (creation == null || ruleIndex(creation) !== CSharpParser.RULE_primary_expression_start
            || creation.start?.type !== CSharpLexer.NEW) return true;
        const s = new Scanner(this.tokenStream);
        while (s.kind() === CSharpLexer.OPEN_BRACKET) {
            s.next();
            while (s.kind() === CSharpLexer.COMMA) s.next();
            if (s.kind() !== CSharpLexer.CLOSE_BRACKET) return true;
            s.next();
        }
        return s.kind() !== CSharpLexer.OPEN_BRACE;
    }
}
