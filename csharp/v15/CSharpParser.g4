// EBNF following ECMA 334 Version 7 language specification.
// MIT License.

// Eclipse Public License - v 1.0, http://www.eclipse.org/legal/epl-v10.html
// Copyright (c) 2013, Christian Wulf (chwchw@gmx.de)
// Copyright (c) 2016-2017, Ivan Kochurkin (kvanttt@gmail.com), Positive Technologies.

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

parser grammar CSharpParser;

options {
    tokenVocab = CSharpLexer;
    superClass = CSharpParserBase;
}

// Insert here @header for parser.

// entry point
compilation_unit
    : BYTE_ORDER_MARK? extern_alias_directives? using_directives? global_attribute_section* global_statement* (
        file_scoped_namespace_declaration
        | namespace_member_declarations file_scoped_namespace_declaration?
    )? EOF
    ;

// C# 9: top-level statements. A statement that does not start a type or namespace declaration.
global_statement
    : {!this.IsTypeDeclarationStart()}? statement
    ;

//B.2 Syntactic grammar

//B.2.1 Basic concepts

namespace_or_type_name
    : (identifier type_argument_list? | qualified_alias_member) (
        '.' identifier type_argument_list?
    )*
    ;

//B.2.2 Types
type_
    : base_type ('?' | {this.IsNotArrayCreationRank()}? rank_specifier | '*')*
    ;

base_type
    : simple_type
    | class_type // represents types: enum, class, interface, delegate, type_parameter
    | VOID '*'
    | tuple_type
    | function_pointer_type
    ;

// C# 9: delegate*<int, void>, delegate* unmanaged[Cdecl]<int>
function_pointer_type
    : DELEGATE '*' (MANAGED | UNMANAGED ('[' identifier (',' identifier)* ']')?)? '<' function_pointer_parameter (
        ',' function_pointer_parameter
    )* '>'
    ;

function_pointer_parameter
    : attributes? (REF READONLY? | IN | OUT)? (type_ | VOID)
    ;

tuple_type
    : '(' tuple_element (',' tuple_element)+ ')'
    ;

tuple_element
    : type_ identifier?
    ;

simple_type
    : numeric_type
    | BOOL
    ;

numeric_type
    : integral_type
    | floating_point_type
    | DECIMAL
    ;

integral_type
    : SBYTE
    | BYTE
    | SHORT
    | USHORT
    | INT
    | UINT
    | LONG
    | ULONG
    | CHAR
    ;

floating_point_type
    : FLOAT
    | DOUBLE
    ;

/** namespace_or_type_name, OBJECT, STRING */
class_type
    : namespace_or_type_name
    | OBJECT
    | STRING
    ;

type_argument_list
    : '<' type_ (',' type_)* '>'
    ;

//B.2.4 Expressions
argument_list
    : argument (',' argument)*
    ;

// A declaration expression is an argument only after out (F(out var x), F(out int x)). As in Roslyn, it declares
// one name: F(out G(a, b)) passes the result of a call (of a method that returns by reference).
argument
    : (identifier ':')? (
        refout = OUT (
            {this.IsOutDeclaration()}? (VAR | {this.IsNotVar()}? type_) variable_designation
            | {!this.IsOutDeclaration()}? expression
        )
        | refout = (REF | IN)? expression
    )
    ;

// A tuple element can also declare variables, for a deconstruction: (int a, var b) = t.
// Roslyn parses such an element in any tuple and reports a misplaced one later. A type and a designation declare
// only before ',' or ')', and a parenthesized designation follows only var or a predefined type: (F(a, b), c)
// holds a call.
tuple_element_expression
    : (identifier ':')? (
        {this.IsDeclarationInTuple()}? (VAR | {this.IsNotVar()}? type_) variable_designation
        | {!this.IsDeclarationInTuple()}? expression
    )
    ;

// 'ref x' is not an expression by itself; it is allowed where Roslyn allows it: after '=' of an
// assignment or a declarator, in a return, a conditional branch, an expression body, a lambda body
// and an argument.
//
// An assignment is parsed as an expression followed by an optional assignment operator, like Roslyn,
// whose parser takes any expression on the left (the binder checks that it is a variable). Writing it as
// a separate alternative that starts with unary_expression made prediction scan the whole left side
// (a[i].F(new[] { ... }) = x) to find the operator, for every expression.
expression
    : lambda_expression
    | query_expression
    | conditional_expression (
        assignment_operator (REF non_assignment_expression | expression) // C# 7.3: a = ref b
        | '??=' throwable_expression
    )?
    ;

non_assignment_expression
    : lambda_expression
    | query_expression
    | conditional_expression
    ;

assignment_operator
    : '='
    | '+='
    | '-='
    | '*='
    | '/='
    | '%='
    | '&='
    | '|='
    | '^='
    | '<<='
    | right_shift_assignment
    | unsigned_right_shift_assignment
    ;

conditional_expression
    : null_coalescing_expression ('?' throwable_expression ':' throwable_expression)?
    ;

// Binary operators, after Roslyn's precedence (lowest first): ?? < || < && < | < ^ < & < == != < relational, is, as
// < shift < additive < multiplicative < switch, with < .. < unary. Each group is one left-recursive rule (earlier
// alternatives bind tighter), instead of a rule per level: a plain operand then costs a few rule contexts
// and decisions instead of seventeen, which was most of the parsing time. Patterns refer to the two rules:
// a constant after 'is' is a shift_expression, one in a switch arm or case label a null_coalescing_expression.
null_coalescing_expression
    : shift_expression
    | null_coalescing_expression ('<' | '>' | '<=' | '>=') null_coalescing_expression
    | null_coalescing_expression IS pattern
    | null_coalescing_expression AS as_type
    | null_coalescing_expression (OP_EQ | OP_NE) null_coalescing_expression
    | null_coalescing_expression '&' null_coalescing_expression
    | null_coalescing_expression '^' null_coalescing_expression
    | null_coalescing_expression '|' null_coalescing_expression
    | null_coalescing_expression OP_AND null_coalescing_expression
    | null_coalescing_expression OP_OR null_coalescing_expression
    | <assoc = right> null_coalescing_expression '??' null_coalescing_expression
    // a ?? throw e. Its own alternative, not throw_expression: after a rule that ends in this rule, SLL prediction
    // would let the loop of the outer expression go on (a ?? throw b && c as (a ?? throw b) && c), and every
    // decision to go on with a binary operator would fall back to LL. The operand takes '??' and all above it.
    | {this.IsAfterCoalescing()}? THROW null_coalescing_expression
    ;

// C# 8: x switch { ... } and a..b. C# 9: x with { ... }. switch and with bind tighter than '*' and looser than '..';
// the operands of '..' are unary expressions: a..b * c is (a..b) * c.
// The type after 'as'. Like Roslyn, '<' after the type is not a comparison. The predicate is in a rule of its own
// because antlr-ng drops the <fail> option of a predicate in a left-recursive rule.
as_type
    : type_ {this.IsNotLessThan()}? <fail = 'after as T, < is a type argument list, not a comparison'>
    ;

shift_expression
    : unary_expression (OP_RANGE (unary_expression | {this.IsNotRangeOperand()}?))?
    | OP_RANGE (unary_expression | {this.IsNotRangeOperand()}?)
    | shift_expression SWITCH OPEN_BRACE (switch_expression_arm (',' switch_expression_arm)* ','?)? CLOSE_BRACE
    | shift_expression WITH OPEN_BRACE (member_initializer_list ','?)? CLOSE_BRACE
    | shift_expression ('*' | '/' | '%') shift_expression
    | shift_expression ('+' | '-') shift_expression
    | shift_expression ('<<' | right_shift | unsigned_right_shift) shift_expression
    ;

switch_expression_arm
    : switch_pattern switch_expression_arm_guard? right_arrow throwable_expression
    ;

// Roslyn parses the guard of an arm at the precedence of '??': in '_ when a ? b : c => 1' the '?' is an error,
// and '_ when x => y => 1' is the guard x with the result y => 1. This also keeps '=>' out of what can follow
// an expression, which SLL prediction would otherwise read through a whole lambda body to rule out.
switch_expression_arm_guard
    : WHEN null_coalescing_expression
    ;

// https://msdn.microsoft.com/library/6a71f45d(v=vs.110).aspx
unary_expression
    : {this.IsCastExpression()}? cast_expression // Roslyn: ScanCast. (A)b is a cast, (A)-b is a subtraction.
    | {this.IsNotCastExpression()}? primary_expression
    | '+' unary_expression
    | '-' unary_expression
    | BANG unary_expression
    | '~' unary_expression
    | '++' unary_expression
    | '--' unary_expression
    | AWAIT unary_expression // C# 5
    | '&' unary_expression
    | '*' unary_expression
    | '^' unary_expression // C# 8 ranges
    ;

cast_expression
    : OPEN_PARENS type_ CLOSE_PARENS unary_expression
    ;

primary_expression // Null-conditional operators C# 6: https://msdn.microsoft.com/en-us/library/dn986595.aspx
    // C# 8: the null-forgiving '!' can follow any part (a!.b![0]!).
    : pe = primary_expression_start (
        '!'
        | bracket_expression
        | member_access
        | method_invocation
        | '++'
        | '--'
        | '->' identifier
    )*
    ;

primary_expression_start
    : literal # literalExpression
    | {this.IsDeconstructionDeclaration()}? (VAR | predefined_type) parenthesized_variable_designation # declarationExpression // var (a, b) = t, not a call of var
    | {!this.IsDeconstructionDeclaration()}? identifier (
        {this.IsTypeArgumentList()}? (type_argument_list | generic_dimension_specifier)
        | {!this.IsTypeArgumentList()}?
    )                                                         # simpleNameExpression
    | OPEN_PARENS {this.IsNotCast()}? expression CLOSE_PARENS # parenthesisExpressions
    | {this.IsPredefinedTypeAccess()}? predefined_type        # memberAccessExpression // int.MaxValue, not int alone
    | qualified_alias_member                                  # memberAccessExpression
    | LITERAL_ACCESS                                          # literalAccessExpression
    | THIS                                                    # thisReferenceExpression
    | BASE (
        '.' identifier ({this.IsTypeArgumentList()}? type_argument_list)?
        | '[' expression_list ']'
    ) # baseAccessExpression
    | NEW (
        {!this.IsImplicitObjectCreation()}? type_ (
            object_creation_expression
            | object_or_collection_initializer
            | '[' expression_list ']' rank_specifier* array_initializer?
            | rank_specifier+ array_initializer
        )
        | anonymous_object_initializer
        | rank_specifier array_initializer
        | {this.IsImplicitObjectCreation()}? object_creation_expression // C# 9: target-typed new(...), also new(a.B, c.D) { }
    )                                                                                               # objectCreationExpression
    | OPEN_PARENS tuple_element_expression (',' tuple_element_expression)+ CLOSE_PARENS             # tupleExpression
    | TYPEOF OPEN_PARENS (unbound_type_name | type_ | VOID) CLOSE_PARENS                            # typeofExpression
    | CHECKED OPEN_PARENS expression CLOSE_PARENS                                                   # checkedExpression
    | UNCHECKED OPEN_PARENS expression CLOSE_PARENS                                                 # uncheckedExpression
    | DEFAULT OPEN_PARENS type_ CLOSE_PARENS                                                        # defaultValueExpression
    | {this.IsDefaultLiteral()}? DEFAULT                                                            # defaultValueExpression // the literal (C# 7.1); default( is always default(T)
    | ASYNC? DELEGATE (OPEN_PARENS explicit_anonymous_function_parameter_list? CLOSE_PARENS)? block # anonymousMethodExpression
    | SIZEOF OPEN_PARENS type_ CLOSE_PARENS                                                         # sizeofExpression
    // C# 7.2: stackalloc in general expression context
    | stackalloc_initializer # stackallocExpression
    // C# 12: collection expressions. C# 15: [with(...), ...]
    | OPEN_BRACKET (collection_element (',' collection_element)* ','?)? CLOSE_BRACKET # collectionExpression
    ;

collection_element
    : WITH OPEN_PARENS argument_list? CLOSE_PARENS // C# 15
    | OP_RANGE expression                          // spread
    | {this.IsNotSpreadOrWith()}? expression
    ;

throwable_expression
    : expression
    | throw_expression
    | REF non_assignment_expression // c ? ref a : ref b, => ref x
    ;

// In the branches of ?: and after =>. After ??, null_coalescing_expression has its own alternative.
// C# spec and Roslyn: the operand is a null_coalescing_expression. Ending in expression would also let SLL
// prediction see '=>' after any expression (o switch { _ when c ? throw e : 1 => 1 }).
throw_expression
    : THROW null_coalescing_expression
    ;

member_access
    : '?'? '.' identifier (
        {this.IsTypeArgumentList()}? (type_argument_list | generic_dimension_specifier)
        | {!this.IsTypeArgumentList()}?
    ) // F<A>(x), not a < b, c > d
    ;

bracket_expression
    : '?'? '[' indexer_argument (',' indexer_argument)* ']'
    ;

indexer_argument
    : (identifier ':')? expression
    ;

predefined_type
    : BOOL
    | BYTE
    | CHAR
    | DECIMAL
    | DOUBLE
    | FLOAT
    | INT
    | LONG
    | OBJECT
    | SBYTE
    | SHORT
    | STRING
    | UINT
    | ULONG
    | USHORT
    ;

expression_list
    : expression (',' expression)*
    ;

object_or_collection_initializer
    : object_initializer
    | collection_initializer
    ;

object_initializer
    : OPEN_BRACE (member_initializer_list ','?)? CLOSE_BRACE
    ;

member_initializer_list
    : member_initializer (',' member_initializer)*
    ;

member_initializer
    : (identifier | '[' expression ']') '=' initializer_value // C# 6
    ;

initializer_value
    : expression
    | object_or_collection_initializer
    ;

collection_initializer
    : OPEN_BRACE element_initializer (',' element_initializer)* ','? CLOSE_BRACE
    ;

element_initializer
    : non_assignment_expression
    | OPEN_BRACE expression_list CLOSE_BRACE
    ;

anonymous_object_initializer
    : OPEN_BRACE (member_declarator_list ','?)? CLOSE_BRACE
    ;

member_declarator_list
    : member_declarator (',' member_declarator)*
    ;

member_declarator
    : primary_expression
    | identifier '=' expression
    ;

// A name with at least one <> (List<>, A<>.B, A.B<,>); without one, it is a type
unbound_type_name
    : (identifier '::')? (identifier '.')* identifier generic_dimension_specifier (
        '.' identifier generic_dimension_specifier?
    )*
    ;

generic_dimension_specifier
    : '<' ','* '>'
    ;

lambda_expression
    : attributes? (ASYNC | STATIC)* anonymous_function_signature right_arrow anonymous_function_body // C# 9: static. C# 10: attributes
    ;

anonymous_function_signature
    : lambda_return_type? OPEN_PARENS CLOSE_PARENS
    | lambda_return_type? OPEN_PARENS explicit_anonymous_function_parameter_list CLOSE_PARENS
    | lambda_return_type? OPEN_PARENS implicit_anonymous_function_parameter_list CLOSE_PARENS
    | identifier
    ;

// C# 10: int (string s) => s.Length
lambda_return_type
    : REF READONLY? type_
    | {this.IsNotContextualModifier()}? type_
    | VOID
    ;

explicit_anonymous_function_parameter_list
    : explicit_anonymous_function_parameter (',' explicit_anonymous_function_parameter)*
    ;

explicit_anonymous_function_parameter
    : attributes? parameter_modifier? type_ identifier ('=' expression)?
    | attributes? PARAMS type_ identifier
    ;

implicit_anonymous_function_parameter_list
    : implicit_anonymous_function_parameter (',' implicit_anonymous_function_parameter)*
    ;

implicit_anonymous_function_parameter
    : attributes? parameter_modifier? identifier // C# 14: (ref x, out y) => ...
    ;

anonymous_function_body
    : throwable_expression
    | REF non_assignment_expression
    | block
    ;

query_expression
    : from_clause query_body
    ;

from_clause
    : FROM type_? identifier IN expression
    ;

query_body
    : query_body_clause* select_or_group_clause query_continuation?
    ;

query_body_clause
    : from_clause
    | let_clause
    | where_clause
    | combined_join_clause
    | orderby_clause
    ;

let_clause
    : LET identifier '=' expression
    ;

where_clause
    : WHERE expression
    ;

combined_join_clause
    : JOIN type_? identifier IN expression ON expression EQUALS expression (INTO identifier)?
    ;

orderby_clause
    : ORDERBY ordering (',' ordering)*
    ;

ordering
    : expression dir = (ASCENDING | DESCENDING)?
    ;

select_or_group_clause
    : SELECT expression
    | GROUP expression BY expression
    ;

query_continuation
    : INTO identifier query_body
    ;

//B.2.5 Statements
statement
    : labeled_Statement
    | declarationStatement
    | {this.IsNotLocalDeclaration()}? embedded_statement
    ;

declarationStatement
    : local_variable_declaration ';'
    | local_constant_declaration ';'
    | local_function_declaration
    ;

local_function_declaration
    : local_function_header local_function_body
    ;

local_function_header
    : attributes? local_function_modifiers? return_type identifier type_parameter_list? OPEN_PARENS formal_parameter_list? CLOSE_PARENS
        type_parameter_constraints_clauses?
    ;

// C# 8: static. C# 9: extern and attributes.
local_function_modifiers
    : (ASYNC | UNSAFE | STATIC | EXTERN)+
    ;

local_function_body
    : block
    | right_arrow throwable_expression ';'
    | ';' // C# 9: extern static int F();
    ;

labeled_Statement
    : identifier ':' statement
    ;

embedded_statement
    : block
    | simple_embedded_statement
    ;

simple_embedded_statement
    : ';'            # theEmptyStatement
    | expression ';' # expressionStatement

    // selection statements
    | IF OPEN_PARENS expression CLOSE_PARENS if_body (ELSE if_body | {this.IsNotElse()}?)                # ifStatement
    | SWITCH OPEN_PARENS switch_governing_expression CLOSE_PARENS OPEN_BRACE switch_section* CLOSE_BRACE # switchStatement

    // iteration statements
    | WHILE OPEN_PARENS expression CLOSE_PARENS embedded_statement                                       # whileStatement
    | DO embedded_statement WHILE OPEN_PARENS expression CLOSE_PARENS ';'                                # doStatement
    | FOR OPEN_PARENS for_initializer? ';' expression? ';' for_iterator? CLOSE_PARENS embedded_statement # forStatement
    | AWAIT? FOREACH OPEN_PARENS foreach_variable IN expression CLOSE_PARENS embedded_statement          # foreachStatement
    | AWAIT? FOREACH OPEN_PARENS foreach_deconstruction IN expression CLOSE_PARENS embedded_statement    # foreachDeconstructStatement

    // jump statements
    | BREAK identifier? ';'                                                         # breakStatement    // C# 15: break label;
    | CONTINUE identifier? ';'                                                      # continueStatement // C# 15: continue label;
    | GOTO (identifier | CASE expression | DEFAULT) ';'                             # gotoStatement
    | RETURN (REF? expression)? ';'                                                 # returnStatement
    | THROW expression? ';'                                                         # throwStatement
    | TRY block (catch_clauses finally_clause? | finally_clause)                    # tryStatement
    | CHECKED block                                                                 # checkedStatement
    | UNCHECKED block                                                               # uncheckedStatement
    | LOCK OPEN_PARENS expression CLOSE_PARENS embedded_statement                   # lockStatement
    | AWAIT? USING OPEN_PARENS resource_acquisition CLOSE_PARENS embedded_statement # usingStatement
    | YIELD (RETURN expression | BREAK) ';'                                         # yieldStatement

    // unsafe statements
    | UNSAFE block                                                                             # unsafeStatement
    | FIXED OPEN_PARENS pointer_type fixed_pointer_declarators CLOSE_PARENS embedded_statement # fixedStatement
    ;

// switch (a, b) switches on a tuple.
switch_governing_expression
    : expression
    | tuple_element_expression (',' tuple_element_expression)+
    ;

foreach_variable
    : (REF READONLY? | READONLY REF)? local_variable_type identifier
    ;

// foreach (var (a, b) in pairs) and foreach ((var a, var b) in pairs)
foreach_deconstruction
    : (VAR | predefined_type) parenthesized_variable_designation
    | {this.IsNotVar()}? {!this.IsDeconstructionDeclaration()}? expression
    ;

block
    : OPEN_BRACE statement_list? CLOSE_BRACE
    ;

local_variable_declaration
    : (AWAIT? USING)? SCOPED? (REF READONLY?)? local_variable_type local_variable_declarator (
        ',' local_variable_declarator {this.IsLocalVariableDeclaration()}?
    )*
    | FIXED pointer_type fixed_pointer_declarators
    ;

local_variable_type
    : VAR
    | {this.IsNotVar()}? type_
    ;

local_variable_declarator
    : identifier ('=' REF? local_variable_initializer)?
    ;

local_variable_initializer
    : expression
    | array_initializer
    ;

local_constant_declaration
    : CONST type_ constant_declarators
    ;

if_body
    : block
    | simple_embedded_statement
    ;

switch_section
    : switch_label+ statement_list
    ;

switch_label
    : CASE switch_pattern case_guard? ':'
    | DEFAULT ':'
    ;

case_guard
    : WHEN expression
    ;

// Patterns (C# 7 to 11), after Roslyn's ParsePattern. A constant pattern after 'is' is a
// shift expression (x is null && y is (x is null) && y); in a switch arm or a case label it
// is a null-coalescing expression (case A | B:). Nested patterns are the narrow kind.
pattern
    : pattern_and (OR pattern_and)*
    ;

pattern_and
    : pattern_not (AND pattern_not)*
    ;

pattern_not
    : NOT pattern_not
    | primary_pattern
    | {this.IsNotNegatedPattern()}? {this.IsConstantPattern()}? shift_expression // constant pattern; 'x is not' is incomplete
    ;

switch_pattern
    : switch_pattern_and (OR switch_pattern_and)*
    ;

switch_pattern_and
    : switch_pattern_not (AND switch_pattern_not)*
    ;

switch_pattern_not
    : NOT switch_pattern_not
    | primary_pattern
    | {this.IsNotNegatedPattern()}? {this.IsConstantPattern()}? null_coalescing_expression // constant pattern
    ;

// The patterns other than constant patterns.
primary_pattern
    : OPEN_PARENS pattern CLOSE_PARENS                                                                         // parenthesized pattern (C# 9)
    | VAR variable_designation                                                                                 // var pattern
    | {this.IsTypeInPattern()}? type_ recursive_pattern_clauses? pattern_designation?                          // type, declaration and recursive patterns
    | {this.IsNotParenthesizedPattern()}? recursive_pattern_clauses pattern_designation?                       // recursive pattern without a type (C# 8)
    | OPEN_BRACKET (list_pattern_element (',' list_pattern_element)* ','?)? CLOSE_BRACKET pattern_designation? // list pattern (C# 11)
    | ('<' | '>' | '<=' | '>=') shift_expression                                                               // relational pattern (C# 9)
    ;

recursive_pattern_clauses
    : positional_pattern_clause property_pattern_clause?
    | property_pattern_clause
    ;

positional_pattern_clause
    : OPEN_PARENS (subpattern (',' subpattern)*)? CLOSE_PARENS
    ;

property_pattern_clause
    : OPEN_BRACE (subpattern (',' subpattern)* ','?)? CLOSE_BRACE
    ;

// C# 10: extended property patterns ({ A.B: 1 }).
subpattern
    : (identifier ('.' identifier)* ':')? pattern
    ;

list_pattern_element
    : OP_RANGE pattern? // slice pattern
    | pattern
    ;

// 'and', 'or' and 'when' after a type are combinators or a guard when a pattern or an
// expression follows (x is int and > 0), and designations otherwise (x is int and).
pattern_designation
    : {this.IsPatternDesignation()}? simple_designation
    | {this.IsPatternDesignation()}? parenthesized_variable_designation
    ;

variable_designation
    : simple_designation
    | parenthesized_variable_designation
    ;

parenthesized_variable_designation
    : OPEN_PARENS variable_designation (',' variable_designation)+ CLOSE_PARENS
    ;

simple_designation
    : identifier
    ;

statement_list
    : statement+
    ;

for_initializer
    : local_variable_declaration
    | expression (',' expression)*
    ;

for_iterator
    : expression (',' expression)*
    ;

catch_clauses
    : specific_catch_clause specific_catch_clause* general_catch_clause?
    | general_catch_clause
    ;

specific_catch_clause
    : CATCH OPEN_PARENS class_type identifier? CLOSE_PARENS exception_filter? block
    ;

general_catch_clause
    : CATCH exception_filter? block
    ;

exception_filter // C# 6
    : WHEN OPEN_PARENS expression CLOSE_PARENS
    ;

finally_clause
    : FINALLY block
    ;

resource_acquisition
    : local_variable_declaration
    | expression
    ;

//B.2.6 Namespaces;
namespace_declaration
    : NAMESPACE qi = qualified_identifier namespace_body ';'?
    ;

// C# 10: namespace N; applies to the rest of the file.
file_scoped_namespace_declaration
    : NAMESPACE qi = qualified_identifier ';' extern_alias_directives? using_directives? namespace_member_declarations?
    ;

qualified_identifier
    : identifier ('.' identifier)*
    ;

namespace_body
    : OPEN_BRACE extern_alias_directives? using_directives? namespace_member_declarations? CLOSE_BRACE
    ;

extern_alias_directives
    : extern_alias_directive+
    ;

extern_alias_directive
    : EXTERN ALIAS identifier ';'
    ;

using_directives
    : using_directive+
    ;

// C# 10: global using. C# 12: an alias of any type (using P = (int, int); using unsafe P = int*;).
using_directive
    : GLOBAL? USING UNSAFE? identifier '=' type_ ';' # usingAliasDirective
    | GLOBAL? USING namespace_or_type_name ';'       # usingNamespaceDirective
    // C# 6: https://msdn.microsoft.com/en-us/library/ms228593.aspx
    | GLOBAL? USING STATIC UNSAFE? namespace_or_type_name ';' # usingStaticDirective
    ;

namespace_member_declarations
    : namespace_member_declaration+
    ;

namespace_member_declaration
    : namespace_declaration
    | type_declaration
    ;

type_declaration
    : attributes? all_member_modifiers? (
        class_definition
        | record_definition
        | union_definition
        | struct_definition
        | interface_definition
        | enum_definition
        | delegate_definition
    )
    ;

qualified_alias_member
    : identifier '::' identifier type_argument_list?
    ;

//B.2.7 Classes;
type_parameter_list
    : '<' type_parameter (',' type_parameter)* '>'
    ;

type_parameter
    : attributes? identifier
    ;

// C# 12: arguments to the base constructor (class C(int x) : B(x)).
class_base
    : ':' class_type argument_list_parens? (',' namespace_or_type_name)*
    ;

argument_list_parens
    : OPEN_PARENS argument_list? CLOSE_PARENS
    ;

interface_type_list
    : namespace_or_type_name (',' namespace_or_type_name)*
    ;

type_parameter_constraints_clauses
    : type_parameter_constraints_clause+
    ;

type_parameter_constraints_clause
    : WHERE identifier ':' type_parameter_constraints
    ;

// The order of the constraints is checked by Roslyn after parsing.
type_parameter_constraints
    : type_parameter_constraint (',' type_parameter_constraint)*
    ;

type_parameter_constraint
    : CLASS '?'?
    | STRUCT
    | DEFAULT // C# 9
    | constructor_constraint
    | ALLOWS REF STRUCT // C# 13
    | type_             // a class or interface; notnull (C# 8), unmanaged (C# 7.3)
    ;

primary_constraint
    : class_type
    | CLASS '?'?
    | STRUCT
    | UNMANAGED
    ;

// namespace_or_type_name includes identifier
secondary_constraints
    : namespace_or_type_name (',' namespace_or_type_name)*
    ;

constructor_constraint
    : NEW OPEN_PARENS CLOSE_PARENS
    ;

class_body
    : OPEN_BRACE class_member_declarations? CLOSE_BRACE
    ;

class_member_declarations
    : class_member_declaration+
    ;

class_member_declaration
    : attributes? all_member_modifiers? (common_member_declaration | destructor_definition)
    ;

all_member_modifiers
    : all_member_modifier+
    ;

all_member_modifier
    : NEW
    | PUBLIC
    | PROTECTED
    | INTERNAL
    | PRIVATE
    | READONLY
    | VOLATILE
    | VIRTUAL
    | SEALED
    | OVERRIDE
    | ABSTRACT
    | STATIC
    | UNSAFE
    | EXTERN
    | PARTIAL
    | ASYNC    // C# 5
    | REQUIRED // C# 11
    | FILE     // C# 11: file-local types
    | CLOSED   // C# 15
    ;

// represents the intersection of struct_member_declaration and class_member_declaration
common_member_declaration
    : extension_definition // C# 14
    | union_definition     // C# 15
    | record_definition    // before typed_member_declaration: record R(int X); is a record, not a method
    | constant_declaration
    | {!this.IsTypeDeclarationStart()}? {this.IsNotContextualModifier()}? typed_member_declaration
    | event_declaration
    | conversion_operator_declarator body
    | constructor_declaration
    | VOID method_declaration
    | VOID (namespace_or_type_name '.')? operator_declaration // C# 14: void operator +=(T x), void operator ++()
    | class_definition
    | struct_definition
    | interface_definition
    | enum_definition
    | delegate_definition
    ;

typed_member_declaration
    // readonly before ref is a member modifier
    : (REF READONLY?)? type_ (
        namespace_or_type_name '.' indexer_declaration
        | method_declaration
        | property_declaration
        | indexer_declaration
        | (namespace_or_type_name '.')? operator_declaration // C# 11: I<T>.operator +
        | field_declaration
    )
    ;

constant_declarators
    : constant_declarator (',' constant_declarator)*
    ;

constant_declarator
    : identifier '=' expression
    ;

variable_declarators
    : variable_declarator (',' variable_declarator)*
    ;

variable_declarator
    : identifier ('=' variable_initializer)?
    ;

variable_initializer
    : expression
    | array_initializer
    ;

return_type
    : type_
    | VOID
    ;

member_name
    : namespace_or_type_name
    ;

method_body
    : block
    | ';'
    ;

formal_parameter_list
    : parameter_array
    | fixed_parameters (',' parameter_array)?
    ;

fixed_parameters
    : fixed_parameter (',' fixed_parameter)*
    ;

fixed_parameter
    : attributes? parameter_modifier? arg_declaration
    | ARGLIST
    ;

// C# 11: scoped. C# 12: ref readonly. Roslyn reads the modifiers in any order and checks them later.
parameter_modifier
    : (REF | OUT | IN | THIS | SCOPED | READONLY)+
    ;

parameter_array
    : attributes? SCOPED? PARAMS type_ identifier // C# 13: params ReadOnlySpan<T> xs, scoped params
    ;

accessor_declarations
    : attrs = attributes? mods = accessor_modifier? (
        GET accessor_body set_accessor_declaration?
        | (SET | INIT) accessor_body get_accessor_declaration? // C# 9: init
    )
    ;

get_accessor_declaration
    : attributes? accessor_modifier? GET accessor_body
    ;

set_accessor_declaration
    : attributes? accessor_modifier? (SET | INIT) accessor_body
    ;

// C# 8: readonly get
accessor_modifier
    : PROTECTED
    | READONLY
    | INTERNAL
    | PRIVATE
    | PROTECTED INTERNAL
    | INTERNAL PROTECTED
    | PRIVATE PROTECTED
    | PROTECTED PRIVATE
    ;

accessor_body
    : block
    | right_arrow throwable_expression ';'
    | ';'
    ;

event_accessor_declarations
    : attributes? (
        ADD event_accessor_body remove_accessor_declaration
        | REMOVE event_accessor_body add_accessor_declaration
    )
    ;

event_accessor_body
    : block
    | right_arrow throwable_expression ';'
    ;

add_accessor_declaration
    : attributes? ADD event_accessor_body
    ;

remove_accessor_declaration
    : attributes? REMOVE event_accessor_body
    ;

overloadable_operator
    : '+'
    | '-'
    | BANG
    | '~'
    | '++'
    | '--'
    | TRUE
    | FALSE
    | '*'
    | '/'
    | '%'
    | '&'
    | '|'
    | '^'
    | '<<'
    | right_shift
    | unsigned_right_shift // C# 11
    // C# 14: compound assignment operators
    | '+='
    | '-='
    | '*='
    | '/='
    | '%='
    | '&='
    | '|='
    | '^='
    | '<<='
    | right_shift_assignment
    | unsigned_right_shift_assignment
    | OP_EQ
    | OP_NE
    | '>'
    | '<'
    | '>='
    | '<='
    ;

conversion_operator_declarator
    : (IMPLICIT | EXPLICIT) (namespace_or_type_name '.')? OPERATOR CHECKED? type_ OPEN_PARENS fixed_parameter CLOSE_PARENS
    ;

constructor_initializer
    : ':' (BASE | THIS) OPEN_PARENS argument_list? CLOSE_PARENS
    ;

body
    : block
    | right_arrow throwable_expression ';'
    | ';'
    ;

//B.2.8 Structs
struct_interfaces
    : ':' interface_type_list
    ;

struct_body
    : OPEN_BRACE struct_member_declaration* CLOSE_BRACE
    ;

struct_member_declaration
    : attributes? all_member_modifiers? (
        common_member_declaration
        | FIXED type_ fixed_size_buffer_declarator+ ';'
    )
    ;

//B.2.9 Arrays
array_type
    : base_type (('*' | '?')* rank_specifier)+
    ;

rank_specifier
    : '[' ','* ']'
    ;

array_initializer
    : OPEN_BRACE (variable_initializer (',' variable_initializer)* ','?)? CLOSE_BRACE
    ;

//B.2.10 Interfaces
variant_type_parameter_list
    : '<' variant_type_parameter (',' variant_type_parameter)* '>'
    ;

variant_type_parameter
    : attributes? variance_annotation? identifier
    ;

variance_annotation
    : IN
    | OUT
    ;

interface_base
    : ':' interface_type_list
    ;

interface_body // ignored in csharp 8
    : OPEN_BRACE interface_member_declaration* CLOSE_BRACE
    ;

interface_member_declaration
    : attributes? NEW? (
        UNSAFE? (REF | REF READONLY | READONLY REF)? type_ (
            identifier type_parameter_list? OPEN_PARENS formal_parameter_list? CLOSE_PARENS type_parameter_constraints_clauses? ';'
            | identifier OPEN_BRACE interface_accessors CLOSE_BRACE
            | THIS '[' formal_parameter_list ']' OPEN_BRACE interface_accessors CLOSE_BRACE
        )
        | UNSAFE? VOID identifier type_parameter_list? OPEN_PARENS formal_parameter_list? CLOSE_PARENS type_parameter_constraints_clauses? ';'
        | EVENT type_ identifier ';'
    )
    ;

interface_accessors
    : attributes? (
        GET ';' (attributes? (SET | INIT) ';')?
        | (SET | INIT) ';' (attributes? GET ';')?
    )
    ;

//B.2.11 Enums
enum_base
    : ':' type_
    ;

enum_body
    : OPEN_BRACE (enum_member_declaration (',' enum_member_declaration)* ','?)? CLOSE_BRACE
    ;

enum_member_declaration
    : attributes? identifier ('=' expression)?
    ;

//B.2.12 Delegates

//B.2.13 Attributes
global_attribute_section
    : '[' global_attribute_target ':' attribute_list ','? ']'
    ;

global_attribute_target
    : keyword
    | identifier
    ;

attributes
    : attribute_section+
    ;

attribute_section
    : {this.IsNotGlobalAttribute()}? '[' (attribute_target ':')? attribute_list ','? ']'
    ;

attribute_target
    : keyword
    | identifier
    ;

attribute_list
    : attribute (',' attribute)*
    ;

attribute
    : namespace_or_type_name (
        OPEN_PARENS (attribute_argument (',' attribute_argument)*)? CLOSE_PARENS
    )?
    ;

attribute_argument
    : (identifier ':')? expression
    ;

//B.3 Grammar extensions for unsafe code
pointer_type
    : (simple_type | class_type) (rank_specifier | '?')* '*'
    | VOID '*'
    ;

fixed_pointer_declarators
    : fixed_pointer_declarator (',' fixed_pointer_declarator)*
    ;

fixed_pointer_declarator
    : identifier '=' fixed_pointer_initializer
    ;

fixed_pointer_initializer
    : expression // &x and stackalloc are expressions
    ;

fixed_size_buffer_declarator
    : identifier '[' expression ']'
    ;

stackalloc_initializer
    : STACKALLOC type_ '[' expression ']'
    | STACKALLOC type_? '[' expression? ']' OPEN_BRACE (expression (',' expression)* ','?)? CLOSE_BRACE
    ;

right_arrow
    : '=' '>' {this.IsRightArrow()}? // Nothing between the tokens?
    ;

right_shift
    : '>' '>' {this.IsRightShift()}? // Nothing between the tokens?
    ;

right_shift_assignment
    : '>' '>=' {this.IsRightShiftAssignment()}? // Nothing between the tokens?
    ;

// C# 11: >>> and >>>=, also from adjacent tokens so that List<List<List<int>>> still closes.
unsigned_right_shift
    : '>' '>' '>' {this.AreAdjacent3()}?
    ;

unsigned_right_shift_assignment
    : '>' '>' '>=' {this.AreAdjacent3()}?
    ;

literal
    : boolean_literal
    | string_literal
    | INTEGER_LITERAL
    | HEX_INTEGER_LITERAL
    | BIN_INTEGER_LITERAL
    | REAL_LITERAL
    | CHARACTER_LITERAL
    | NULL_
    ;

boolean_literal
    : TRUE
    | FALSE
    ;

string_literal
    : interpolated_string
    | REGULAR_STRING
    | VERBATIUM_STRING
    | RAW_STRING
    ;

// The lexer (CSharpLexerBase) splits an interpolated string into its text and holes.
interpolated_string
    : INTERPOLATED_STRING_START (INTERPOLATED_TEXT | interpolation)* INTERPOLATED_STRING_END
    ;

// {expression,alignment:format}
interpolation
    : INTERPOLATION_OPEN expression (',' expression)? (':' INTERPOLATION_FORMAT?)? INTERPOLATION_CLOSE
    ;

//B.1.7 Keywords
keyword
    : ABSTRACT
    | AS
    | BASE
    | BOOL
    | BREAK
    | BYTE
    | CASE
    | CATCH
    | CHAR
    | CHECKED
    | CLASS
    | CONST
    | CONTINUE
    | DECIMAL
    | DEFAULT
    | DELEGATE
    | DO
    | DOUBLE
    | ELSE
    | ENUM
    | EVENT
    | EXPLICIT
    | EXTERN
    | FALSE
    | FINALLY
    | FIXED
    | FLOAT
    | FOR
    | FOREACH
    | GOTO
    | IF
    | IMPLICIT
    | IN
    | INT
    | INTERFACE
    | INTERNAL
    | IS
    | LOCK
    | LONG
    | NAMESPACE
    | NEW
    | NULL_
    | OBJECT
    | OPERATOR
    | OUT
    | OVERRIDE
    | PARAMS
    | PRIVATE
    | PROTECTED
    | PUBLIC
    | READONLY
    | REF
    | RETURN
    | SBYTE
    | SEALED
    | SHORT
    | SIZEOF
    | STACKALLOC
    | STATIC
    | STRING
    | STRUCT
    | SWITCH
    | THIS
    | THROW
    | TRUE
    | TRY
    | TYPEOF
    | UINT
    | ULONG
    | UNCHECKED
    | UNMANAGED
    | UNSAFE
    | USHORT
    | USING
    | VIRTUAL
    | VOID
    | VOLATILE
    | WHILE
    ;

// -------------------- extra rules for modularization --------------------------------

// C# 12: primary constructors (class C(int x)) and a body of ';' (class C;).
class_definition
    : CLASS identifier type_parameter_list? parameter_list? class_base? type_parameter_constraints_clauses? (
        class_body ';'?
        | ';'
    )
    ;

// C# 15: union U(A, B); the cases are types.
union_definition
    : UNION identifier type_parameter_list? OPEN_PARENS type_ (',' type_)* CLOSE_PARENS class_base? type_parameter_constraints_clauses? (
        class_body ';'?
        | ';'
    )
    ;

// C# 9: record and record class. C# 10: record struct.
record_definition
    : RECORD (CLASS | STRUCT)? identifier type_parameter_list? parameter_list? class_base? type_parameter_constraints_clauses? (
        class_body ';'?
        | ';'
    )
    ;

parameter_list
    : OPEN_PARENS formal_parameter_list? CLOSE_PARENS
    ;

// C# 14: extension<T>(T receiver) where T : I { members }. The receiver may have no name.
extension_definition
    : EXTENSION type_parameter_list? OPEN_PARENS attributes? parameter_modifier? type_ identifier? CLOSE_PARENS type_parameter_constraints_clauses?
        class_body
    ;

struct_definition
    // readonly and partial are member modifiers; after ref: ref readonly partial struct
    : (REF READONLY? PARTIAL?)? STRUCT identifier type_parameter_list? parameter_list? struct_interfaces? type_parameter_constraints_clauses? (
        struct_body ';'?
        | ';'
    )
    ;

interface_definition
    : INTERFACE identifier variant_type_parameter_list? interface_base? type_parameter_constraints_clauses? (
        class_body ';'?
        | ';'
    )
    ;

enum_definition
    : ENUM identifier enum_base? enum_body ';'?
    ;

delegate_definition
    : DELEGATE return_type identifier variant_type_parameter_list? OPEN_PARENS formal_parameter_list? CLOSE_PARENS type_parameter_constraints_clauses?
        ';'
    ;

event_declaration
    : EVENT type_ (
        variable_declarators ';'
        | member_name OPEN_BRACE event_accessor_declarations CLOSE_BRACE
    )
    ;

field_declaration
    : variable_declarators ';'
    ;

property_declaration // Property initializer & lambda in properties C# 6
    : member_name (
        OPEN_BRACE accessor_declarations CLOSE_BRACE ('=' variable_initializer ';')?
        | right_arrow throwable_expression ';'
    )
    ;

constant_declaration
    : CONST type_ constant_declarators ';'
    ;

indexer_declaration // lamdas from C# 6
    : THIS '[' formal_parameter_list ']' (
        OPEN_BRACE accessor_declarations CLOSE_BRACE
        | right_arrow throwable_expression ';'
    )
    ;

destructor_definition
    : '~' identifier OPEN_PARENS CLOSE_PARENS body
    ;

constructor_declaration
    : identifier OPEN_PARENS formal_parameter_list? CLOSE_PARENS constructor_initializer? body
    ;

method_declaration // lamdas from C# 6
    : method_member_name type_parameter_list? OPEN_PARENS formal_parameter_list? CLOSE_PARENS type_parameter_constraints_clauses? (
        method_body
        | right_arrow throwable_expression ';'
    )
    ;

method_member_name
    : (identifier | identifier '::' identifier) (type_argument_list? '.' identifier)*
    ;

// lamdas form C# 6; body includes => e;
operator_declaration
    : OPERATOR CHECKED? overloadable_operator OPEN_PARENS (fixed_parameter (',' fixed_parameter)?)? CLOSE_PARENS body
    ;

arg_declaration
    : type_ identifier ('=' expression)?
    ;

method_invocation
    : OPEN_PARENS argument_list? CLOSE_PARENS
    ;

object_creation_expression
    : OPEN_PARENS argument_list? CLOSE_PARENS object_or_collection_initializer?
    ;

identifier
    : IDENTIFIER
    | ADD
    | ALIAS
    | ARGLIST
    | ASCENDING
    | ASYNC
    | {this.IsAwaitIdentifier()}? AWAIT // not inside async code
    | BY
    | DESCENDING
    | DYNAMIC
    | EQUALS
    | FROM
    | GET
    | GROUP
    | INTO
    | JOIN
    | LET
    | NAMEOF
    | ON
    | ORDERBY
    | PARTIAL
    | REMOVE
    | SELECT
    | SET
    | UNMANAGED
    | VAR
    | WHEN
    | WHERE
    | YIELD
    // added after C# 7
    | ALLOWS
    | AND
    | CLOSED
    | EXTENSION
    | FIELD
    | FILE
    | GLOBAL
    | INIT
    | MANAGED
    | NOT
    | NOTNULL
    | OR
    | RECORD
    | REQUIRED
    | SCOPED
    | UNION
    | WITH
    ;