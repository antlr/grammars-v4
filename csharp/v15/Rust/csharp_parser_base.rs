// The predicates of CSharpParserBase (see CSharp/CSharpParserBase.cs, the reference) for antlr4rust,
// which has no superClass: transformGrammar.py replaces each `this.Name()` in the grammar with a call of
// the function of the same name here, passing the parser's token stream (and its context where needed).
//
// Disambiguation by scanning tokens, after Roslyn's LanguageParser
// (https://github.com/dotnet/roslyn, src/Compilers/CSharp/Portable/Parser/LanguageParser.cs, MIT License).
#![allow(dead_code)]
#![allow(non_upper_case_globals)]

use std::rc::Rc;

use antlr4rust::token::{Token, TOKEN_EOF};
use antlr4rust::token_factory::CommonTokenFactory;
use antlr4rust::token_stream::TokenStream;

use crate::r#gen::csharplexer::*;
use crate::r#gen::csharpparser::{
    CSharpParserContext, RULE_all_member_modifier, RULE_all_member_modifiers, RULE_class_member_declaration,
    RULE_global_statement, RULE_interface_member_declaration, RULE_lambda_expression,
    RULE_local_function_declaration, RULE_local_function_header, RULE_local_function_modifiers,
    RULE_local_variable_declaration, RULE_local_variable_type, RULE_primary_expression_start,
    RULE_struct_member_declaration, RULE_type_, RULE_type_declaration,
};

type Ctx<'input> = Option<Rc<dyn CSharpParserContext<'input> + 'input>>;

// --no-semantics or --no-semantics=IsLocalVariableDeclaration turns that predicate off. The arguments are
// read once: the predicate runs often.
fn no_semantics(name: &str) -> bool {
    static ARGS: std::sync::OnceLock<Vec<String>> = std::sync::OnceLock::new();
    ARGS.get_or_init(|| std::env::args().collect()).iter().any(|a| {
        let lower = a.to_ascii_lowercase();
        if !lower.starts_with("--no-semantics") {
            return false;
        }
        match a.find('=') {
            None => name == "IsLocalVariableDeclaration",
            Some(eq) => a[eq + 1..].split(',').any(|f| f.trim() == name),
        }
    })
}

// -----------------------------------------------------------------------------------------------
// Token access
// -----------------------------------------------------------------------------------------------

fn la<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I, k: isize) -> i32 {
    input.la(k)
}

fn token_index<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I, k: isize) -> Option<isize> {
    input.lt(k).map(|t| t.get_token_index())
}

fn text<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I, k: isize) -> String {
    input.lt(k).map(|t| t.get_text().to_owned()).unwrap_or_default()
}

// A forward scanner over the parser's tokens (default channel), starting at LT(1).
struct Scanner<'a, I> {
    tokens: &'a mut I,
    k: isize,
}

impl<'a, 'input, I: TokenStream<'input, TF = CommonTokenFactory>> Scanner<'a, I> {
    fn new(tokens: &'a mut I) -> Self {
        Scanner { tokens, k: 1 }
    }
    // Starting at LT(k); k = -1 is the token just matched. LT(0) does not exist, so -1 is followed by 1.
    fn at(tokens: &'a mut I, k: isize) -> Self {
        Scanner { tokens, k }
    }
    fn kind(&mut self) -> i32 {
        self.tokens.la(self.k)
    }
    fn peek(&mut self, n: isize) -> i32 {
        self.tokens.la(self.k + n)
    }
    fn next(&mut self) {
        self.k = if self.k == -1 { 1 } else { self.k + 1 };
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum ScanTypeFlags {
    NotType,
    MustBeType,                 // int, int[], A::B, delegate*<...>
    GenericTypeOrMethod,        // A<B> where the type argument list can only be types
    GenericTypeOrExpression,    // A<B> that could also be a comparison
    NonGenericTypeOrExpression, // A or A.B
    AliasQualifiedName,         // A::B
    NullableType,               // A?
    PointerOrMultiplication,    // A*
    TupleType,                  // (A, B)
}
use ScanTypeFlags::*;

// The tokens the parser rule 'identifier' accepts.
fn is_identifier(kind: i32) -> bool {
    matches!(
        kind,
        IDENTIFIER | ADD | ALIAS | ARGLIST | ASCENDING | ASYNC | AWAIT | BY | DESCENDING | DYNAMIC | EQUALS | FROM
            | GET | GROUP | INTO | JOIN | LET | NAMEOF | ON | ORDERBY | PARTIAL | REMOVE | SELECT | SET | UNMANAGED
            | VAR | WHEN | WHERE | YIELD | ALLOWS | AND | CLOSED | EXTENSION | FIELD | FILE | GLOBAL | INIT
            | MANAGED | NOT | NOTNULL | OR | RECORD | REQUIRED | SCOPED | UNION | WITH
    )
}

fn is_predefined_type(kind: i32) -> bool {
    matches!(
        kind,
        BOOL | BYTE | CHAR | DECIMAL | DOUBLE | FLOAT | INT | LONG | OBJECT | SBYTE | SHORT | STRING | UINT
            | ULONG | USHORT | VOID
    )
}

// Roslyn: ScanType. Moves the scanner past a type and tells what kind of type it could be.
fn scan_type<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(s: &mut Scanner<I>) -> ScanTypeFlags {
    let mut result = scan_non_array_type(s);
    if result == NotType {
        return result;
    }
    loop {
        match s.kind() {
            STAR => {
                s.next();
                if result != MustBeType {
                    result = PointerOrMultiplication;
                }
            }
            INTERR => {
                // A? is a nullable type unless the '?' starts a conditional expression (A ? b : c).
                if !can_follow_nullable_type(s.peek(1)) {
                    return result;
                }
                s.next();
                result = NullableType;
            }
            OPEN_BRACKET => {
                // Only a rank specifier: [] or [,,]. A[1] is an element access.
                let save = s.k;
                s.next();
                while s.kind() == COMMA {
                    s.next();
                }
                if s.kind() != CLOSE_BRACKET {
                    s.k = save;
                    return result;
                }
                s.next();
                result = MustBeType;
            }
            _ => return result,
        }
    }
}

// After 'A?', whether the '?' makes a nullable type.
fn can_follow_nullable_type(kind: i32) -> bool {
    match kind {
        CLOSE_PARENS | CLOSE_BRACKET | COMMA | GT | OPEN_BRACKET | STAR | INTERR | SEMICOLON | ASSIGNMENT
        | OPEN_BRACE | CLOSE_BRACE | TOKEN_EOF => true,
        _ => is_identifier(kind),
    }
}

fn scan_non_array_type<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(s: &mut Scanner<I>) -> ScanTypeFlags {
    let kind = s.kind();
    if kind == OPEN_PARENS {
        return scan_tuple_type(s);
    }
    if is_predefined_type(kind) {
        s.next();
        return MustBeType;
    }
    if kind == DELEGATE && s.peek(1) == STAR {
        return scan_function_pointer_type(s);
    }
    if !is_identifier(kind) {
        return NotType;
    }
    let mut result;
    if s.peek(1) == DOUBLE_COLON {
        s.next();
        s.next();
        if !is_identifier(s.kind()) {
            return NotType;
        }
        result = scan_name_part(s);
        if result == NotType {
            return result;
        }
        if result == NonGenericTypeOrExpression {
            result = AliasQualifiedName;
        }
    } else {
        result = scan_name_part(s);
        if result == NotType {
            return result;
        }
    }
    while s.kind() == DOT && is_identifier(s.peek(1)) {
        s.next();
        let part = scan_name_part(s);
        if part == NotType {
            return part;
        }
        // A qualified name is a type or an expression; a generic part keeps the stronger result.
        if part != NonGenericTypeOrExpression {
            result = part;
        } else if result == AliasQualifiedName {
            result = AliasQualifiedName;
        }
    }
    result
}

// identifier type_argument_list?
fn scan_name_part<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(s: &mut Scanner<I>) -> ScanTypeFlags {
    s.next();
    if s.kind() != LT {
        return NonGenericTypeOrExpression;
    }
    let save = s.k;
    let args = scan_type_argument_list(s);
    if args == NotType {
        s.k = save;
        return NonGenericTypeOrExpression;
    }
    args
}

// '<' type (',' type)* '>' or an unbound list '<' ','* '>'.
fn scan_type_argument_list<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(
    s: &mut Scanner<I>,
) -> ScanTypeFlags {
    s.next(); // '<'
    if s.kind() == GT || s.kind() == COMMA {
        while s.kind() == COMMA {
            s.next();
        }
        if s.kind() != GT {
            return NotType;
        }
        s.next();
        return GenericTypeOrMethod;
    }
    let mut result = GenericTypeOrExpression;
    loop {
        let arg = scan_type(s);
        if arg == NotType {
            return arg;
        }
        if matches!(
            arg,
            MustBeType | NullableType | AliasQualifiedName | GenericTypeOrMethod | TupleType | PointerOrMultiplication
        ) {
            result = GenericTypeOrMethod;
        }
        if s.kind() == COMMA {
            s.next();
            continue;
        }
        if s.kind() == GT {
            s.next();
            return result;
        }
        return NotType;
    }
}

// Roslyn: ScanDesignation. identifier | '(' designation (',' designation)+ ')'
fn scan_designation<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(s: &mut Scanner<I>, permit_tuple: bool) -> bool {
    if is_identifier(s.kind()) {
        s.next();
        return true;
    }
    if s.kind() != OPEN_PARENS || !permit_tuple {
        return false;
    }
    let mut saw_comma = false;
    loop {
        s.next();
        if !scan_designation(s, true) {
            return false;
        }
        if s.kind() == COMMA {
            saw_comma = true;
            continue;
        }
        if s.kind() != CLOSE_PARENS {
            return false;
        }
        s.next();
        return saw_comma;
    }
}

// '(' type identifier? (',' type identifier?)+ ')'
fn scan_tuple_type<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(s: &mut Scanner<I>) -> ScanTypeFlags {
    s.next();
    let mut elements = 0;
    loop {
        if scan_type(s) == NotType {
            return NotType;
        }
        if is_identifier(s.kind()) {
            s.next();
        }
        elements += 1;
        if s.kind() == COMMA {
            s.next();
            continue;
        }
        if s.kind() != CLOSE_PARENS || elements < 2 {
            return NotType;
        }
        s.next();
        return TupleType;
    }
}

// delegate* (managed | unmanaged ('[' identifier (',' identifier)* ']')?)? '<' type (',' type)* '>'
fn scan_function_pointer_type<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(
    s: &mut Scanner<I>,
) -> ScanTypeFlags {
    s.next();
    s.next();
    if s.kind() == MANAGED {
        s.next();
    } else if s.kind() == UNMANAGED {
        s.next();
        if s.kind() == OPEN_BRACKET {
            s.next();
            while is_identifier(s.kind()) || s.kind() == COMMA {
                s.next();
            }
            if s.kind() != CLOSE_BRACKET {
                return NotType;
            }
            s.next();
        }
    }
    if s.kind() != LT {
        return NotType;
    }
    s.next();
    loop {
        while matches!(s.kind(), REF | IN | OUT | READONLY) {
            s.next();
        }
        if scan_type(s) == NotType {
            return NotType;
        }
        if s.kind() == COMMA {
            s.next();
            continue;
        }
        if s.kind() != GT {
            return NotType;
        }
        s.next();
        return MustBeType;
    }
}

// Roslyn: ScanCast. At '(': whether '(' type ')' starts a cast.
fn scan_cast<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(s: &mut Scanner<I>) -> bool {
    if s.kind() != OPEN_PARENS {
        return false;
    }
    s.next();
    let ty = scan_type(s);
    if ty == NotType || s.kind() != CLOSE_PARENS {
        return false;
    }
    s.next();
    match ty {
        // Unambiguously a type: (int)x, (A*)x, (A?)x, (A[])x, (A::B)x.
        MustBeType | PointerOrMultiplication | NullableType | AliasQualifiedName => true,
        // (A)b is a cast, (A)+b is not: decided by the token after ')'.
        // Before '[', only a plain name is an expression: (A)[1] indexes, (A<B>)[1] casts.
        _ => {
            if s.kind() == OPEN_BRACKET {
                return ty != NonGenericTypeOrExpression;
            }
            can_follow_cast(s.kind())
        }
    }
}

// Roslyn: CanFollowCast. The tokens after '(' A ')' that make it a parenthesized expression.
fn can_follow_cast(kind: i32) -> bool {
    !matches!(
        kind,
        AS | IS | SEMICOLON | CLOSE_PARENS | CLOSE_BRACKET | OPEN_BRACE | CLOSE_BRACE | COMMA | ASSIGNMENT
            | OP_ADD_ASSIGNMENT | OP_SUB_ASSIGNMENT | OP_MULT_ASSIGNMENT | OP_DIV_ASSIGNMENT | OP_MOD_ASSIGNMENT
            | OP_AND_ASSIGNMENT | OP_OR_ASSIGNMENT | OP_XOR_ASSIGNMENT | OP_LEFT_SHIFT_ASSIGNMENT
            | OP_COALESCING_ASSIGNMENT | INTERR | COLON | OP_OR | OP_AND | BITWISE_OR | CARET | AMP | OP_EQ | OP_NE
            | LT | OP_LE | GT | OP_GE | OP_LEFT_SHIFT | PLUS | MINUS | STAR | DIV | PERCENT | OP_INC | OP_DEC
            | OPEN_BRACKET | DOT | OP_PTR | OP_COALESCING | SWITCH | OP_RANGE | TOKEN_EOF
    )
}

// Modifiers that can come before a type declaration. A contextual one counts only when
// another modifier or a type keyword follows (partial class C, not partial = 1).
fn is_type_modifier(kind: i32, next: i32) -> bool {
    match kind {
        NEW | PUBLIC | PROTECTED | INTERNAL | PRIVATE | READONLY | SEALED | ABSTRACT | STATIC | UNSAFE | REF => true,
        PARTIAL | FILE | CLOSED => !is_identifier_only(next) || next == RECORD,
        _ => false,
    }
}

fn is_identifier_only(kind: i32) -> bool {
    is_identifier(kind) || matches!(kind, ASSIGNMENT | DOT | OPEN_PARENS | SEMICOLON | OPEN_BRACKET | LT)
}

// Skips '[' ... ']' with nested brackets, parentheses and braces. False if the tokens end first.
fn skip_balanced<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(s: &mut Scanner<I>) -> bool {
    let mut depth = 0;
    loop {
        match s.kind() {
            OPEN_BRACKET | OPEN_PARENS | OPEN_BRACE => depth += 1,
            CLOSE_BRACKET | CLOSE_PARENS | CLOSE_BRACE => depth -= 1,
            TOKEN_EOF => return false,
            _ => {}
        }
        s.next();
        if depth <= 0 {
            return true;
        }
    }
}

fn is_designation_start(kind: i32, next: i32) -> bool {
    if kind == OPEN_PARENS {
        return true;
    }
    if !is_identifier(kind) {
        return false;
    }
    if kind != AND && kind != OR && kind != WHEN {
        return true;
    }
    matches!(
        next,
        CLOSE_PARENS | CLOSE_BRACKET | CLOSE_BRACE | COMMA | SEMICOLON | COLON | ASSIGNMENT | INTERR | OP_AND
            | OP_OR | OP_EQ | OP_NE | AMP | BITWISE_OR | CARET | OP_COALESCING | TOKEN_EOF
    )
}

fn ends_pattern(kind: i32) -> bool {
    matches!(
        kind,
        CLOSE_PARENS | CLOSE_BRACKET | CLOSE_BRACE | COMMA | SEMICOLON | COLON | ASSIGNMENT | WHEN | AND | OR
            | TOKEN_EOF
    )
}

// -----------------------------------------------------------------------------------------------
// The predicates, one per `this.Name()` of the grammar
// -----------------------------------------------------------------------------------------------

fn are_adjacent<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    match (token_index(input, -2), token_index(input, -1)) {
        (Some(a), Some(b)) => a + 1 == b,
        _ => false,
    }
}

pub fn is_right_arrow<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    are_adjacent(input)
}

pub fn is_right_shift<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    are_adjacent(input)
}

pub fn is_right_shift_assignment<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    are_adjacent(input)
}

// The last three tokens with nothing between them: '>' '>' '>' is >>>.
pub fn are_adjacent3<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    match (token_index(input, -3), token_index(input, -2), token_index(input, -1)) {
        (Some(a), Some(b), Some(c)) => a + 1 == b && b + 1 == c,
        _ => false,
    }
}

pub fn is_local_variable_declaration(ctx: Ctx) -> bool {
    if no_semantics("IsLocalVariableDeclaration") {
        return true;
    }
    let Some(ctx) = ctx else { return true };
    if ctx.get_rule_index() != RULE_local_variable_declaration {
        return true;
    }
    for i in 0..ctx.get_child_count() {
        if let Some(c) = ctx.get_child(i) {
            if c.get_rule_index() == RULE_local_variable_type {
                return c.get_text() != "var";
            }
        }
    }
    true
}

pub fn is_cast_expression<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    scan_cast(&mut Scanner::new(input))
}

// After the '(' of a parenthesized expression, where prediction does not use it.
pub fn is_not_cast<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    !scan_cast(&mut Scanner::at(input, -1))
}

pub fn is_not_cast_expression<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    !scan_cast(&mut Scanner::new(input))
}

// Roslyn: ScanTypeArgumentList in an expression: F<A>(x) rather than comparisons (a < b, c > d).
pub fn is_type_argument_list<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    let mut s = Scanner::new(input);
    if s.kind() != LT {
        return false;
    }
    let args = scan_type_argument_list(&mut s);
    if args == NotType {
        return false;
    }
    if args == GenericTypeOrMethod {
        return true;
    }
    matches!(
        s.kind(),
        OPEN_PARENS | CLOSE_PARENS | CLOSE_BRACKET | CLOSE_BRACE | COLON | SEMICOLON | COMMA | DOT | INTERR | OP_EQ
            | OP_NE | BITWISE_OR | CARET | OP_AND | OP_OR | AMP | OPEN_BRACKET | TOKEN_EOF
    )
}

// At the start of a compilation unit member: whether attributes and modifiers are followed by
// a type or namespace declaration. Anything else there is a top-level statement.
pub fn is_type_declaration_start<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    let mut s = Scanner::new(input);
    while s.kind() == OPEN_BRACKET {
        if !skip_balanced(&mut s) {
            return false;
        }
    }
    loop {
        let (k, n) = (s.kind(), s.peek(1));
        if !is_type_modifier(k, n) {
            break;
        }
        s.next();
    }
    match s.kind() {
        CLASS | STRUCT | INTERFACE | ENUM | NAMESPACE => true,
        // delegate (int x) { } and delegate { } are anonymous methods; delegate* is a type.
        DELEGATE => {
            let n = s.peek(1);
            n != OPEN_PARENS && n != OPEN_BRACE && n != STAR
        }
        // record R, record class R, record struct R; not record = 1 or record.M().
        RECORD => {
            let n = s.peek(1);
            is_identifier(n) || n == CLASS || n == STRUCT
        }
        // union U(A, B); not union = 1.
        UNION => is_identifier(s.peek(1)),
        _ => false,
    }
}

pub fn is_pattern_designation<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    let (k, n) = (la(input, 1), la(input, 2));
    is_designation_start(k, n)
}

// Roslyn: IsInAsync. 'await' is a keyword, not a name, inside an async function and in top-level statements.
pub fn is_await_identifier(ctx: Ctx) -> bool {
    let mut cur = ctx;
    while let Some(c) = cur {
        match c.get_rule_index() {
            RULE_global_statement => return false,
            RULE_lambda_expression => {
                if has_token(&*c, ASYNC) {
                    return false;
                }
            }
            RULE_primary_expression_start => {
                // async delegate { }
                if has_token(&*c, DELEGATE) && has_token(&*c, ASYNC) {
                    return false;
                }
            }
            RULE_local_function_header
            | RULE_local_function_declaration
            | RULE_type_declaration
            | RULE_class_member_declaration
            | RULE_struct_member_declaration
            | RULE_interface_member_declaration => return !has_modifier(&*c, ASYNC),
            _ => {}
        }
        cur = c.get_parent_ctx();
    }
    true
}

fn has_token<'input>(ctx: &(dyn CSharpParserContext<'input> + 'input), ttype: i32) -> bool {
    ctx.get_token(ttype, 0).is_some()
}

// A modifier among the direct children or in a modifier list child of a declaration, or of the header of a
// local function.
fn has_modifier<'input>(ctx: &(dyn CSharpParserContext<'input> + 'input), ttype: i32) -> bool {
    if has_token(ctx, ttype) {
        return true;
    }
    for i in 0..ctx.get_child_count() {
        if let Some(c) = ctx.get_child(i) {
            let r = c.get_rule_index();
            if (r == RULE_all_member_modifiers
                || r == RULE_all_member_modifier
                || r == RULE_local_function_modifiers
                || r == RULE_local_function_header)
                && has_modifier(&*c, ttype)
            {
                return true;
            }
        }
    }
    false
}

pub fn is_not_less_than<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    la(input, 1) != LT
}

pub fn is_default_literal<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    la(input, 2) != OPEN_PARENS
}

pub fn is_not_negated_pattern<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    la(input, 1) != NOT
}

pub fn is_predefined_type_access<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    la(input, 2) == DOT
}

// Roslyn: IsPossibleLocalDeclarationStatement.
pub fn is_not_local_declaration<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    let mut s = Scanner::new(input);
    if s.kind() == AWAIT {
        return true; // 'await x;' is an expression in async code
    }
    if scan_type(&mut s) == NotType || !is_identifier(s.kind()) {
        return true;
    }
    let next = s.peek(1);
    // a tuple element: (A<B, C> d, e) declares d, as in Roslyn
    next != ASSIGNMENT && next != SEMICOLON && next != COMMA
}

pub fn is_not_else<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    la(input, 1) != ELSE
}

// 'var x' and 'var (a, b)' declare; 'var' is read as a type name only in other shapes.
pub fn is_not_var<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    if la(input, 1) != VAR {
        return true;
    }
    let next = la(input, 2);
    !is_identifier(next) && next != OPEN_PARENS
}

// 'throw' is an operand only right after '??'.
pub fn is_after_coalescing<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    la(input, -1) == OP_COALESCING
}

// [assembly: ...] and [module: ...] are global attributes.
pub fn is_not_global_attribute<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    if la(input, 1) != OPEN_BRACKET || la(input, 3) != COLON {
        return true;
    }
    let target = text(input, 2);
    target != "assembly" && target != "module"
}

// After '..', a token that can start an operand starts one: a..^1 is a range to ^1.
pub fn is_not_range_operand<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    !matches!(la(input, 1), CARET | PLUS | MINUS | STAR | AMP)
}

// In a collection expression, '..' starts a spread element and 'with(' a with element.
pub fn is_not_spread_or_with<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    let kind = la(input, 1);
    kind != OP_RANGE && (kind != WITH || la(input, 2) != OPEN_PARENS)
}

// 'async' before a lambda and 'partial' before a member are modifiers.
pub fn is_not_contextual_modifier<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    let kind = la(input, 1);
    kind != ASYNC && kind != PARTIAL
}

// Roslyn: ParsePrimaryPattern. Whether a constant pattern can start here. nameof(x) is a constant.
pub fn is_constant_pattern<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    if la(input, 1) == NAMEOF && la(input, 2) == OPEN_PARENS {
        return true;
    }
    if la(input, 1) == OPEN_BRACKET || !is_not_var(input) {
        return false;
    }
    let mut s = Scanner::new(input);
    if s.kind() == OPEN_PARENS {
        if !skip_balanced(&mut s) {
            return true;
        }
    } else {
        if scan_type(&mut s) == NotType {
            return true;
        }
        if s.kind() == OPEN_PARENS && !skip_balanced(&mut s) {
            return true;
        }
    }
    !ends_pattern(s.kind())
}

// Roslyn: ParsePrimaryPattern. A type pattern does not start with 'not', '(', 'nameof(' or the keyword 'var'.
pub fn is_type_in_pattern<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    let kind = la(input, 1);
    if kind == NOT || kind == OPEN_PARENS {
        return false;
    }
    if kind == NAMEOF && la(input, 2) == OPEN_PARENS {
        return false;
    }
    is_not_var(input)
}

// Roslyn: IsImplicitObjectCreation. After 'new', '(' starts a tuple type only before '?', '[' or '('.
pub fn is_implicit_object_creation<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    let mut s = Scanner::new(input);
    if s.kind() != OPEN_PARENS {
        return false;
    }
    if scan_tuple_type(&mut s) == NotType {
        return true;
    }
    !matches!(s.kind(), INTERR | OPEN_BRACKET | OPEN_PARENS)
}

// Roslyn: IsPossibleDeconstructionLeft. var (a, b) = t; declares; also before 'in' in foreach.
pub fn is_deconstruction_declaration<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    let kind = la(input, 1);
    if kind != VAR && !is_predefined_type(kind) {
        return false;
    }
    let mut s = Scanner::at(input, 2);
    if s.kind() != OPEN_PARENS || !scan_designation(&mut s, true) {
        return false;
    }
    s.kind() == ASSIGNMENT || s.kind() == IN
}

// Roslyn: ParseArgumentExpression. After 'out', a type and a name declare: out var x. out F(a, b) is a call.
pub fn is_out_declaration<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    let mut s = Scanner::new(input);
    scan_type(&mut s) != NotType && is_identifier(s.kind())
}

// Roslyn: IsPossibleDeclarationExpression. A tuple element that declares: (A<B, C> d, e), (var (a, b), c).
pub fn is_declaration_in_tuple<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    let mut s = Scanner::new(input);
    let first = s.kind();
    if first == AWAIT || scan_type(&mut s) == NotType {
        return false;
    }
    let permit_tuple = s.k == 2 && (first == VAR || is_predefined_type(first));
    if !scan_designation(&mut s, permit_tuple) {
        return false;
    }
    s.kind() == COMMA || s.kind() == CLOSE_PARENS
}

// Roslyn: ParsePrimaryPattern. '(' p ')' with one unnamed pattern and nothing after it that belongs to a
// recursive pattern is a parenthesized pattern.
pub fn is_not_parenthesized_pattern<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(input: &mut I) -> bool {
    let mut s = Scanner::new(input);
    if s.kind() != OPEN_PARENS {
        return true;
    }
    if s.peek(1) == CLOSE_PARENS {
        return true; // ()
    }
    if is_identifier(s.peek(1)) && s.peek(2) == COLON {
        return true; // (name: p)
    }
    let mut depth = 0;
    loop {
        match s.kind() {
            OPEN_BRACKET | OPEN_PARENS | OPEN_BRACE => depth += 1,
            CLOSE_BRACKET | CLOSE_PARENS | CLOSE_BRACE => depth -= 1,
            COMMA => {
                if depth == 1 {
                    return true;
                }
            }
            TOKEN_EOF => return true,
            _ => {}
        }
        s.next();
        if depth <= 0 {
            break;
        }
    }
    let (k, n) = (s.kind(), s.peek(1));
    k == OPEN_BRACE || is_designation_start(k, n)
}

// In 'new T[] { ... }' the rank specifiers before the initializer belong to the array creation.
pub fn is_not_array_creation_rank<'input, I: TokenStream<'input, TF = CommonTokenFactory>>(
    input: &mut I,
    ctx: Ctx<'input>,
) -> bool {
    let Some(ctx) = ctx else { return true };
    if ctx.get_rule_index() != RULE_type_ {
        return true;
    }
    let Some(parent) = ctx.get_parent_ctx() else { return true };
    if parent.get_rule_index() != RULE_primary_expression_start || parent.start().get_token_type() != NEW {
        return true;
    }
    let mut s = Scanner::new(input);
    while s.kind() == OPEN_BRACKET {
        s.next();
        while s.kind() == COMMA {
            s.next();
        }
        if s.kind() != CLOSE_BRACKET {
            return true;
        }
        s.next();
    }
    s.kind() != OPEN_BRACE
}
