# A port of CSharp/CSharpParserBase.cs. Keep the two in step: change both, in the same way.
# The comments that explain each decision are in the C# version.
# The token sets are built once, when the first parser is made, because the generated modules import
# this one. Rule contexts are told apart by rule index.

import sys
from antlr4 import Parser, Token
from antlr4.tree.Tree import TerminalNode

ALL_SEMANTIC_FUNCTIONS = ["IsLocalVariableDeclaration"]

_L = None  # CSharpLexer
_P = None  # CSharpParser
_IDENTIFIER = _PREDEFINED = _CAN_FOLLOW_NULLABLE = _NOT_AFTER_CAST = _AFTER_TYPE_ARGUMENTS = None
_DESIGNATION_FOLLOW = _TYPE_KEYWORDS = _MODIFIERS = _CONTEXTUAL_MODIFIERS = _IDENTIFIER_ONLY = None
_FUNCTION_TYPES = _MODIFIER_LISTS = _RANGE_OPERAND_START = _PATTERN_END = None

NOT_TYPE, MUST_BE_TYPE, GENERIC_TYPE_OR_METHOD, GENERIC_TYPE_OR_EXPRESSION, NON_GENERIC_TYPE_OR_EXPRESSION, \
    ALIAS_QUALIFIED_NAME, NULLABLE_TYPE, POINTER_OR_MULTIPLICATION, TUPLE_TYPE = range(9)


def _init_tables():
    global _L, _P, _IDENTIFIER, _PREDEFINED, _CAN_FOLLOW_NULLABLE, _NOT_AFTER_CAST, _AFTER_TYPE_ARGUMENTS
    global _DESIGNATION_FOLLOW, _TYPE_KEYWORDS, _MODIFIERS, _CONTEXTUAL_MODIFIERS, _IDENTIFIER_ONLY
    global _FUNCTION_TYPES, _MODIFIER_LISTS, _RANGE_OPERAND_START, _PATTERN_END
    if _L is not None:
        return
    if "." in __name__:
        from .CSharpLexer import CSharpLexer
        from .CSharpParser import CSharpParser
    else:
        from CSharpLexer import CSharpLexer
        from CSharpParser import CSharpParser
    L = CSharpLexer
    _IDENTIFIER = frozenset((
        L.IDENTIFIER, L.ADD, L.ALIAS, L.ARGLIST, L.ASCENDING, L.ASYNC, L.AWAIT, L.BY, L.DESCENDING, L.DYNAMIC,
        L.EQUALS, L.FROM, L.GET, L.GROUP, L.INTO, L.JOIN, L.LET, L.NAMEOF, L.ON, L.ORDERBY, L.PARTIAL, L.REMOVE,
        L.SELECT, L.SET, L.UNMANAGED, L.VAR, L.WHEN, L.WHERE, L.YIELD, L.ALLOWS, L.AND, L.CLOSED, L.EXTENSION,
        L.FIELD, L.FILE, L.GLOBAL, L.INIT, L.MANAGED, L.NOT, L.NOTNULL, L.OR, L.RECORD, L.REQUIRED, L.SCOPED,
        L.UNION, L.WITH))
    _PREDEFINED = frozenset((
        L.BOOL, L.BYTE, L.CHAR, L.DECIMAL, L.DOUBLE, L.FLOAT, L.INT, L.LONG, L.OBJECT, L.SBYTE, L.SHORT,
        L.STRING, L.UINT, L.ULONG, L.USHORT, L.VOID))
    _CAN_FOLLOW_NULLABLE = frozenset((
        L.CLOSE_PARENS, L.CLOSE_BRACKET, L.COMMA, L.GT, L.OPEN_BRACKET, L.STAR, L.INTERR, L.SEMICOLON,
        L.ASSIGNMENT, L.OPEN_BRACE, L.CLOSE_BRACE, Token.EOF)) | _IDENTIFIER
    _NOT_AFTER_CAST = frozenset((
        L.AS, L.IS, L.SEMICOLON, L.CLOSE_PARENS, L.CLOSE_BRACKET, L.OPEN_BRACE, L.CLOSE_BRACE, L.COMMA,
        L.ASSIGNMENT, L.OP_ADD_ASSIGNMENT, L.OP_SUB_ASSIGNMENT, L.OP_MULT_ASSIGNMENT, L.OP_DIV_ASSIGNMENT,
        L.OP_MOD_ASSIGNMENT, L.OP_AND_ASSIGNMENT, L.OP_OR_ASSIGNMENT, L.OP_XOR_ASSIGNMENT,
        L.OP_LEFT_SHIFT_ASSIGNMENT, L.OP_COALESCING_ASSIGNMENT, L.INTERR, L.COLON, L.OP_OR, L.OP_AND,
        L.BITWISE_OR, L.CARET, L.AMP, L.OP_EQ, L.OP_NE, L.LT, L.OP_LE, L.GT, L.OP_GE, L.OP_LEFT_SHIFT, L.PLUS,
        L.MINUS, L.STAR, L.DIV, L.PERCENT, L.OP_INC, L.OP_DEC, L.OPEN_BRACKET, L.DOT, L.OP_PTR,
        L.OP_COALESCING, L.SWITCH, L.OP_RANGE, Token.EOF))
    _AFTER_TYPE_ARGUMENTS = frozenset((
        L.OPEN_PARENS, L.CLOSE_PARENS, L.CLOSE_BRACKET, L.CLOSE_BRACE, L.COLON, L.SEMICOLON, L.COMMA, L.DOT,
        L.INTERR, L.OP_EQ, L.OP_NE, L.BITWISE_OR, L.CARET, L.OP_AND, L.OP_OR, L.AMP, L.OPEN_BRACKET, Token.EOF))
    _DESIGNATION_FOLLOW = frozenset((
        L.CLOSE_PARENS, L.CLOSE_BRACKET, L.CLOSE_BRACE, L.COMMA, L.SEMICOLON, L.COLON, L.ASSIGNMENT, L.INTERR,
        L.OP_AND, L.OP_OR, L.OP_EQ, L.OP_NE, L.AMP, L.BITWISE_OR, L.CARET, L.OP_COALESCING, Token.EOF))
    _RANGE_OPERAND_START = frozenset((L.CARET, L.PLUS, L.MINUS, L.STAR, L.AMP))
    _PATTERN_END = frozenset((
        L.CLOSE_PARENS, L.CLOSE_BRACKET, L.CLOSE_BRACE, L.COMMA, L.SEMICOLON, L.COLON, L.ASSIGNMENT, L.WHEN, L.AND,
        L.OR, Token.EOF))
    _TYPE_KEYWORDS = frozenset((L.CLASS, L.STRUCT, L.INTERFACE, L.ENUM, L.NAMESPACE))
    _MODIFIERS = frozenset((
        L.NEW, L.PUBLIC, L.PROTECTED, L.INTERNAL, L.PRIVATE, L.READONLY, L.SEALED, L.ABSTRACT, L.STATIC,
        L.UNSAFE, L.REF))
    _CONTEXTUAL_MODIFIERS = frozenset((L.PARTIAL, L.FILE, L.CLOSED))
    _IDENTIFIER_ONLY = _IDENTIFIER | frozenset((
        L.ASSIGNMENT, L.DOT, L.OPEN_PARENS, L.SEMICOLON, L.OPEN_BRACKET, L.LT))
    P = CSharpParser
    _FUNCTION_TYPES = frozenset((
        P.RULE_local_function_header, P.RULE_local_function_declaration, P.RULE_type_declaration,
        P.RULE_class_member_declaration, P.RULE_struct_member_declaration, P.RULE_interface_member_declaration))
    _MODIFIER_LISTS = frozenset((
        P.RULE_all_member_modifiers, P.RULE_all_member_modifier, P.RULE_local_function_modifiers,
        P.RULE_local_function_header))
    _P = P
    _L = L


def _parse_no_semantics(args):
    result = set()
    for a in args:
        if a.lower().startswith("--no-semantics"):
            eq = a.find("=")
            if eq == -1:
                result.update(ALL_SEMANTIC_FUNCTIONS)
            else:
                result.update(f.strip() for f in a[eq + 1:].split(","))
    return result


class _Scanner:
    """A forward scanner over the parser's tokens (default channel), starting at LT(k)."""
    __slots__ = ("tokens", "k")

    def __init__(self, tokens, k=1):
        self.tokens = tokens
        self.k = k

    def kind(self):
        return self.tokens.LA(self.k)

    def peek(self, n):
        return self.tokens.LA(self.k + n)

    def next(self):
        self.k = 1 if self.k == -1 else self.k + 1


def _scan_type(s):
    L = _L
    result = _scan_non_array_type(s)
    if result == NOT_TYPE:
        return result
    while True:
        kind = s.kind()
        if kind == L.STAR:
            s.next()
            if result != MUST_BE_TYPE:
                result = POINTER_OR_MULTIPLICATION
            continue
        if kind == L.INTERR:
            if s.peek(1) not in _CAN_FOLLOW_NULLABLE:
                return result
            s.next()
            result = NULLABLE_TYPE
            continue
        if kind == L.OPEN_BRACKET:
            save = s.k
            s.next()
            while s.kind() == L.COMMA:
                s.next()
            if s.kind() != L.CLOSE_BRACKET:
                s.k = save
                return result
            s.next()
            result = MUST_BE_TYPE
            continue
        return result


def _scan_non_array_type(s):
    L = _L
    kind = s.kind()
    if kind == L.OPEN_PARENS:
        return _scan_tuple_type(s)
    if kind in _PREDEFINED:
        s.next()
        return MUST_BE_TYPE
    if kind == L.DELEGATE and s.peek(1) == L.STAR:
        return _scan_function_pointer_type(s)
    if kind not in _IDENTIFIER:
        return NOT_TYPE
    if s.peek(1) == L.DOUBLE_COLON:
        s.next()
        s.next()
        if s.kind() not in _IDENTIFIER:
            return NOT_TYPE
        result = _scan_name_part(s)
        if result == NOT_TYPE:
            return result
        if result == NON_GENERIC_TYPE_OR_EXPRESSION:
            result = ALIAS_QUALIFIED_NAME
    else:
        result = _scan_name_part(s)
        if result == NOT_TYPE:
            return result
    while s.kind() == L.DOT and s.peek(1) in _IDENTIFIER:
        s.next()
        part = _scan_name_part(s)
        if part == NOT_TYPE:
            return part
        if part != NON_GENERIC_TYPE_OR_EXPRESSION:
            result = part
        elif result == ALIAS_QUALIFIED_NAME:
            result = ALIAS_QUALIFIED_NAME
    return result


def _scan_name_part(s):
    s.next()
    if s.kind() != _L.LT:
        return NON_GENERIC_TYPE_OR_EXPRESSION
    save = s.k
    args = _scan_type_argument_list(s)
    if args == NOT_TYPE:
        s.k = save
        return NON_GENERIC_TYPE_OR_EXPRESSION
    return args


_STRONG_ARGUMENTS = frozenset((MUST_BE_TYPE, NULLABLE_TYPE, ALIAS_QUALIFIED_NAME, GENERIC_TYPE_OR_METHOD,
                               TUPLE_TYPE, POINTER_OR_MULTIPLICATION))


def _scan_type_argument_list(s):
    L = _L
    s.next()
    if s.kind() == L.GT or s.kind() == L.COMMA:
        while s.kind() == L.COMMA:
            s.next()
        if s.kind() != L.GT:
            return NOT_TYPE
        s.next()
        return GENERIC_TYPE_OR_METHOD
    result = GENERIC_TYPE_OR_EXPRESSION
    while True:
        arg = _scan_type(s)
        if arg == NOT_TYPE:
            return arg
        if arg in _STRONG_ARGUMENTS:
            result = GENERIC_TYPE_OR_METHOD
        if s.kind() == L.COMMA:
            s.next()
            continue
        if s.kind() == L.GT:
            s.next()
            return result
        return NOT_TYPE


def _scan_tuple_type(s):
    L = _L
    s.next()
    elements = 0
    while True:
        if _scan_type(s) == NOT_TYPE:
            return NOT_TYPE
        if s.kind() in _IDENTIFIER:
            s.next()
        elements += 1
        if s.kind() == L.COMMA:
            s.next()
            continue
        if s.kind() != L.CLOSE_PARENS or elements < 2:
            return NOT_TYPE
        s.next()
        return TUPLE_TYPE


def _scan_designation(s, permit_tuple):
    L = _L
    if s.kind() in _IDENTIFIER:
        s.next()
        return True
    if s.kind() != L.OPEN_PARENS or not permit_tuple:
        return False
    saw_comma = False
    while True:
        s.next()
        if not _scan_designation(s, True):
            return False
        if s.kind() == L.COMMA:
            saw_comma = True
            continue
        if s.kind() != L.CLOSE_PARENS:
            return False
        s.next()
        return saw_comma


def _scan_function_pointer_type(s):
    L = _L
    s.next()
    s.next()
    if s.kind() == L.MANAGED:
        s.next()
    elif s.kind() == L.UNMANAGED:
        s.next()
        if s.kind() == L.OPEN_BRACKET:
            s.next()
            while s.kind() in _IDENTIFIER or s.kind() == L.COMMA:
                s.next()
            if s.kind() != L.CLOSE_BRACKET:
                return NOT_TYPE
            s.next()
    if s.kind() != L.LT:
        return NOT_TYPE
    s.next()
    while True:
        while s.kind() in (L.REF, L.IN, L.OUT, L.READONLY):
            s.next()
        if _scan_type(s) == NOT_TYPE:
            return NOT_TYPE
        if s.kind() == L.COMMA:
            s.next()
            continue
        if s.kind() != L.GT:
            return NOT_TYPE
        s.next()
        return MUST_BE_TYPE


_CAST_TYPES = frozenset((MUST_BE_TYPE, POINTER_OR_MULTIPLICATION, NULLABLE_TYPE, ALIAS_QUALIFIED_NAME))


def _scan_cast(s):
    L = _L
    if s.kind() != L.OPEN_PARENS:
        return False
    s.next()
    t = _scan_type(s)
    if t == NOT_TYPE or s.kind() != L.CLOSE_PARENS:
        return False
    s.next()
    if t in _CAST_TYPES:
        return True
    if s.kind() == L.OPEN_BRACKET:
        return t != NON_GENERIC_TYPE_OR_EXPRESSION
    return s.kind() not in _NOT_AFTER_CAST


def _skip_balanced(s):
    L = _L
    depth = 0
    while True:
        kind = s.kind()
        if kind in (L.OPEN_BRACKET, L.OPEN_PARENS, L.OPEN_BRACE):
            depth += 1
        elif kind in (L.CLOSE_BRACKET, L.CLOSE_PARENS, L.CLOSE_BRACE):
            depth -= 1
        elif kind == Token.EOF:
            return False
        s.next()
        if depth <= 0:
            return True


def _is_designation_start(kind, next):
    L = _L
    if kind == L.OPEN_PARENS:
        return True
    if kind not in _IDENTIFIER:
        return False
    if kind != L.AND and kind != L.OR and kind != L.WHEN:
        return True
    return next in _DESIGNATION_FOLLOW


def _has_token(ctx, ttype):
    for c in ctx.children or ():
        if isinstance(c, TerminalNode) and c.symbol.type == ttype:
            return True
    return False


def _has_modifier(ctx, ttype):
    for c in ctx.children or ():
        if isinstance(c, TerminalNode):
            if c.symbol.type == ttype:
                return True
        elif c.getRuleIndex() in _MODIFIER_LISTS and _has_modifier(c, ttype):
            return True
    return False


class CSharpParserBase(Parser):

    def __init__(self, input, output=sys.stdout):
        super().__init__(input, output)
        _init_tables()
        self._noSemantics = _parse_no_semantics(sys.argv)

    def IsRightArrow(self):
        return self._areAdjacent()

    def IsRightShift(self):
        return self._areAdjacent()

    def IsRightShiftAssignment(self):
        return self._areAdjacent()

    def _areAdjacent(self):
        first = self._input.LT(-2)
        second = self._input.LT(-1)
        return first is not None and second is not None and first.tokenIndex + 1 == second.tokenIndex

    def AreAdjacent3(self):
        first = self._input.LT(-3)
        second = self._input.LT(-2)
        third = self._input.LT(-1)
        return first is not None and second is not None and third is not None and \
            first.tokenIndex + 1 == second.tokenIndex and second.tokenIndex + 1 == third.tokenIndex

    def IsLocalVariableDeclaration(self):
        if "IsLocalVariableDeclaration" in self._noSemantics:
            return True
        ctx = self._ctx
        if ctx is None or ctx.getRuleIndex() != _P.RULE_local_variable_declaration:
            return True
        local_variable_type = ctx.local_variable_type()
        if local_variable_type is None:
            return True
        return local_variable_type.getText() != "var"

    def IsCastExpression(self):
        return _scan_cast(_Scanner(self._input))

    def IsNotCast(self):
        return not _scan_cast(_Scanner(self._input, -1))

    def IsNotCastExpression(self):
        return not _scan_cast(_Scanner(self._input))

    def IsTypeArgumentList(self):
        s = _Scanner(self._input)
        if s.kind() != _L.LT:
            return False
        args = _scan_type_argument_list(s)
        if args == NOT_TYPE:
            return False
        if args == GENERIC_TYPE_OR_METHOD:
            return True
        return s.kind() in _AFTER_TYPE_ARGUMENTS

    def IsTypeDeclarationStart(self):
        L = _L
        s = _Scanner(self._input)
        while s.kind() == L.OPEN_BRACKET:
            if not _skip_balanced(s):
                return False
        while True:
            kind = s.kind()
            if kind in _MODIFIERS:
                s.next()
                continue
            if kind in _CONTEXTUAL_MODIFIERS:
                nxt = s.peek(1)
                if nxt not in _IDENTIFIER_ONLY or nxt == L.RECORD:
                    s.next()
                    continue
            break
        kind = s.kind()
        if kind in _TYPE_KEYWORDS:
            return True
        if kind == L.DELEGATE:
            return s.peek(1) not in (L.OPEN_PARENS, L.OPEN_BRACE, L.STAR)
        if kind == L.RECORD:
            return s.peek(1) in _IDENTIFIER or s.peek(1) in (L.CLASS, L.STRUCT)
        if kind == L.UNION:
            return s.peek(1) in _IDENTIFIER
        return False

    def IsPatternDesignation(self):
        return _is_designation_start(self._input.LA(1), self._input.LA(2))

    def IsAwaitIdentifier(self):
        P = _P
        L = _L
        ctx = self._ctx
        while ctx is not None:
            index = ctx.getRuleIndex()
            if index == P.RULE_global_statement:
                return False
            if index == P.RULE_lambda_expression:
                if _has_token(ctx, L.ASYNC):
                    return False
            elif index == P.RULE_primary_expression_start:
                if _has_token(ctx, L.DELEGATE) and _has_token(ctx, L.ASYNC):
                    return False
            elif index in _FUNCTION_TYPES:
                return not _has_modifier(ctx, L.ASYNC)
            ctx = ctx.parentCtx
        return True

    def IsNotLessThan(self):
        return self._input.LA(1) != _L.LT

    def IsDefaultLiteral(self):
        return self._input.LA(2) != _L.OPEN_PARENS

    def IsNotNegatedPattern(self):
        return self._input.LA(1) != _L.NOT

    def IsPredefinedTypeAccess(self):
        return self._input.LA(2) == _L.DOT

    def IsNotLocalDeclaration(self):
        L = _L
        s = _Scanner(self._input)
        if s.kind() == L.AWAIT:
            return True
        if _scan_type(s) == NOT_TYPE or s.kind() not in _IDENTIFIER:
            return True
        return s.peek(1) not in (L.ASSIGNMENT, L.SEMICOLON, L.COMMA)

    def IsNotElse(self):
        return self._input.LA(1) != _L.ELSE

    def IsNotVar(self):
        if self._input.LA(1) != _L.VAR:
            return True
        next = self._input.LA(2)
        return next not in _IDENTIFIER and next != _L.OPEN_PARENS

    def IsAfterCoalescing(self):
        return self._input.LA(-1) == _L.OP_COALESCING

    def IsNotGlobalAttribute(self):
        L = _L
        if self._input.LA(1) != L.OPEN_BRACKET or self._input.LA(3) != L.COLON:
            return True
        return self._input.LT(2).text not in ("assembly", "module")

    def IsNotRangeOperand(self):
        return self._input.LA(1) not in _RANGE_OPERAND_START

    def IsNotSpreadOrWith(self):
        L = _L
        kind = self._input.LA(1)
        return kind != L.OP_RANGE and (kind != L.WITH or self._input.LA(2) != L.OPEN_PARENS)

    def IsNotContextualModifier(self):
        kind = self._input.LA(1)
        return kind != _L.ASYNC and kind != _L.PARTIAL

    def IsConstantPattern(self):
        L = _L
        s = _Scanner(self._input)
        if s.kind() == L.NAMEOF and s.peek(1) == L.OPEN_PARENS:
            return True
        if s.kind() == L.OPEN_BRACKET or not self.IsNotVar():
            return False
        if s.kind() == L.OPEN_PARENS:
            if not _skip_balanced(s):
                return True
        else:
            if _scan_type(s) == NOT_TYPE:
                return True
            if s.kind() == L.OPEN_PARENS and not _skip_balanced(s):
                return True
        return s.kind() not in _PATTERN_END

    def IsTypeInPattern(self):
        kind = self._input.LA(1)
        if kind == _L.NOT or kind == _L.OPEN_PARENS:
            return False
        if kind == _L.NAMEOF and self._input.LA(2) == _L.OPEN_PARENS:
            return False
        return self.IsNotVar()

    def IsImplicitObjectCreation(self):
        L = _L
        s = _Scanner(self._input)
        if s.kind() != L.OPEN_PARENS:
            return False
        if _scan_tuple_type(s) == NOT_TYPE:
            return True
        return s.kind() not in (L.INTERR, L.OPEN_BRACKET, L.OPEN_PARENS)

    def IsDeconstructionDeclaration(self):
        L = _L
        kind = self._input.LA(1)
        if kind != L.VAR and kind not in _PREDEFINED:
            return False
        s = _Scanner(self._input, 2)
        if s.kind() != L.OPEN_PARENS or not _scan_designation(s, True):
            return False
        return s.kind() == L.ASSIGNMENT or s.kind() == L.IN

    def IsOutDeclaration(self):
        s = _Scanner(self._input)
        return _scan_type(s) != NOT_TYPE and s.kind() in _IDENTIFIER

    def IsDeclarationInTuple(self):
        L = _L
        s = _Scanner(self._input)
        first = s.kind()
        if first == L.AWAIT or _scan_type(s) == NOT_TYPE:
            return False
        permit_tuple = s.k == 2 and (first == L.VAR or first in _PREDEFINED)
        if not _scan_designation(s, permit_tuple):
            return False
        return s.kind() == L.COMMA or s.kind() == L.CLOSE_PARENS

    def IsNotParenthesizedPattern(self):
        L = _L
        s = _Scanner(self._input)
        if s.kind() != L.OPEN_PARENS or s.peek(1) == L.CLOSE_PARENS:
            return True
        if s.peek(1) in _IDENTIFIER and s.peek(2) == L.COLON:
            return True
        depth = 0
        while True:
            kind = s.kind()
            if kind in (L.OPEN_BRACKET, L.OPEN_PARENS, L.OPEN_BRACE):
                depth += 1
            elif kind in (L.CLOSE_BRACKET, L.CLOSE_PARENS, L.CLOSE_BRACE):
                depth -= 1
            elif kind == L.COMMA:
                if depth == 1:
                    return True
            elif kind == Token.EOF:
                return True
            s.next()
            if depth <= 0:
                break
        return s.kind() == L.OPEN_BRACE or _is_designation_start(s.kind(), s.peek(1))

    def IsNotArrayCreationRank(self):
        L = _L
        ctx = self._ctx
        if ctx is None or ctx.getRuleIndex() != _P.RULE_type_:
            return True
        creation = ctx.parentCtx
        if creation is None or creation.getRuleIndex() != _P.RULE_primary_expression_start \
                or creation.start.type != L.NEW:
            return True
        s = _Scanner(self._input)
        while s.kind() == L.OPEN_BRACKET:
            s.next()
            while s.kind() == L.COMMA:
                s.next()
            if s.kind() != L.CLOSE_BRACKET:
                return True
            s.next()
        return s.kind() != L.OPEN_BRACE
