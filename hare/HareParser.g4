parser grammar HareParser;

options {
    tokenVocab = HareLexer;
}

// Entry point: a Hare "sub-unit" (one source file).
subUnit: imports declarations EOF;

// --- Lexical / naming -------------------------------------------------

identifier: IDENTIFIER;

// name: identifier | name '::' identifier, per the specification -- a
// possibly module-qualified path.
name: IDENTIFIER (DCOLON IDENTIFIER)*;

// --- Annotations --------------------------------------------------------
// annotation: #[ identifier annotation-tokensopt ]. annotation-tokens is a
// "balanced list of tokens" and is not referenced elsewhere in the
// specification's own grammar, so this grammar permits an annotation to
// precede a declaration (a reasonable, but not spec-mandated, placement --
// see the README).
annotation: HASH_LBRACKET identifier annotationToken* RBRACKET;

annotationToken:
    LBRACE annotationToken* RBRACE
    | LPAREN annotationToken* RPAREN
    | LBRACKET annotationToken* RBRACKET
    | ~(RBRACKET | RBRACE | RPAREN)
;

// --- Types ---------------------------------------------------------------

type_: KW_CONST? storageClass;

storageClass:
    primitiveType
    | pointerType
    | structUnionType
    | tupleType
    | taggedUnionType
    | sliceArrayType
    | functionType
    | aliasType
    | errorType
;

primitiveType:
    integerType
    | floatingType
    | KW_BOOL
    | KW_DONE
    | KW_NEVER
    | KW_NOMEM
    | KW_OPAQUE
    | KW_RUNE
    | KW_STR
    | KW_VALIST
    | KW_VOID
;

integerType: KW_I8 | KW_I16 | KW_I32 | KW_I64 | KW_U8 | KW_U16 | KW_U32 | KW_U64 | KW_INT | KW_UINT | KW_SIZE | KW_UINTPTR;

floatingType: KW_F32 | KW_F64;

pointerType: STAR type_ | KW_NULLABLE STAR type_;

structUnionType:
    KW_STRUCT AT_PACKED? LBRACE structUnionFields RBRACE
    | KW_UNION LBRACE structUnionFields RBRACE
;

structUnionFields: structUnionField (COMMA structUnionField)* COMMA?;

structUnionField: UNDERSCORE COLON type_ | identifier COLON type_ | structUnionType | name;

tupleType: LPAREN tupleTypes RPAREN;

tupleTypes: type_ (COMMA type_)+ COMMA?;

taggedUnionType: LPAREN taggedTypes RPAREN;

taggedTypes: taggedType (PIPE taggedType)+ PIPE?;

taggedType: ELLIPSIS? type_;

sliceArrayType: LBRACKET RBRACKET type_ | LBRACKET expression RBRACKET type_ | LBRACKET STAR RBRACKET type_;

functionType: KW_FN prototype;

prototype: LPAREN parameterList? RPAREN type_;

parameterList: parameters COMMA? | parameters ELLIPSIS | parameters COMMA ELLIPSIS | ELLIPSIS;

parameters: parameter (COMMA parameter)*;

parameter: identifier COLON type_ defaultValue? | UNDERSCORE COLON type_ defaultValue?;

defaultValue: ASSIGN expression;

// Likewise, a type alias reference may be module-qualified (e.g.
// `io::error`); this grammar uses `name` here for the same reason as
// plainExpression above.
aliasType: name;

errorType: NOT type_;

// --- Literals and expressions ---------------------------------------------

literal:
    INTEGER_LITERAL
    | FLOATING_LITERAL
    | RUNE_LITERAL
    | stringLiteral
    | arrayLiteral
    | structLiteral
    | tupleLiteral
    | KW_TRUE
    | KW_FALSE
    | KW_NOMEM
    | KW_NULL
    | KW_VOID
    | KW_DONE
;

stringLiteral: STRING_SECTION+;

arrayLiteral: LBRACKET arrayMembers? RBRACKET;

arrayMembers: initializer (COMMA initializer)* (ELLIPSIS | COMMA)?;

structLiteral: KW_STRUCT LBRACE fieldValues COMMA? RBRACE | name LBRACE structInitializer RBRACE;

structInitializer: fieldValues COMMA? | fieldValues COMMA AT_UNDEFINED? ELLIPSIS | AT_UNDEFINED? ELLIPSIS;

fieldValues: fieldValue (COMMA fieldValue)*;

fieldValue: identifier ASSIGN initializer | identifier COLON type_ ASSIGN initializer | structLiteral;

tupleLiteral: LPAREN tupleItems RPAREN;

tupleItems: initializer (COMMA initializer)+ COMMA?;

// The specification's own grammar says plainExpression is just a bare
// `identifier`, but real Hare code routinely references a module-qualified
// name here (e.g. `fmt::println`), so this grammar uses `name` instead --
// confirmed necessary by testing against the language's own homepage
// example.
plainExpression: name | literal;

nestedExpression: plainExpression | LPAREN expression RPAREN;

allocationExpression:
    KW_ALLOC LPAREN initializer RPAREN
    | KW_ALLOC LPAREN initializer ELLIPSIS RPAREN
    | KW_ALLOC LPAREN initializer COMMA expression RPAREN
;

freeExpression: KW_FREE LPAREN expression RPAREN;

assertionExpression:
    KW_ASSERT LPAREN expression RPAREN
    | KW_ASSERT LPAREN expression COMMA expression RPAREN
    | KW_ABORT LPAREN expression? RPAREN
;

staticAssertionExpression: KW_STATIC assertionExpression;

callExpression: postfixExpression LPAREN argumentList? RPAREN;

argumentList: expression (COMMA expression)* (ELLIPSIS | COMMA)?;

measurementExpression: alignExpression | sizeExpression | lengthExpression | offsetExpression;

alignExpression: KW_ALIGN LPAREN type_ RPAREN;

sizeExpression: KW_SIZE LPAREN type_ RPAREN;

lengthExpression: KW_LEN LPAREN expression RPAREN;

// offset-expression's operand is restricted by the specification to a
// field-access-expression or a parenthesized offset-operand; this grammar
// accepts the broader postfixExpression at this point instead (likewise for
// objectSelector, insertOperand, and deleteOperand below), since enforcing
// that narrower syntactic subset is a static-semantics concern (it's about
// what counts as addressable) rather than something a context-free surface
// grammar needs to capture -- see the README.
offsetExpression: KW_OFFSET LPAREN postfixExpression RPAREN;

fieldAccessExpression: postfixExpression DOT identifier | postfixExpression DOT INTEGER_LITERAL;

indexingExpression: postfixExpression LBRACKET expression RBRACKET;

slicingExpression: postfixExpression LBRACKET expression? RANGE expression? RBRACKET;

sliceMutationExpression: appendExpression | insertExpression | deleteExpression;

appendExpression:
    KW_STATIC? KW_APPEND LPAREN objectSelector COMMA initializer RPAREN
    | KW_STATIC? KW_APPEND LPAREN objectSelector COMMA expression ELLIPSIS RPAREN
    | KW_STATIC? KW_APPEND LPAREN objectSelector COMMA initializer COMMA expression RPAREN
;

insertExpression:
    KW_STATIC? KW_INSERT LPAREN insertOperand COMMA initializer RPAREN
    | KW_STATIC? KW_INSERT LPAREN insertOperand COMMA expression ELLIPSIS RPAREN
    | KW_STATIC? KW_INSERT LPAREN insertOperand COMMA initializer COMMA expression RPAREN
;

insertOperand: postfixExpression;

deleteExpression: KW_STATIC? KW_DELETE LPAREN deleteOperand RPAREN;

deleteOperand: indexingExpression | slicingExpression | postfixExpression;

errorCheckingExpression: postfixExpression (QUESTION | NOT);

// postfixExpression is left-recursive in the specification's own grammar
// (fieldAccessExpression/indexingExpression/etc. each start with
// `postfix-expression`); this grammar uses the standard base-plus-suffixes
// rewrite instead, which accepts exactly the same language without left
// recursion.
postfixExpression: postfixBase postfixSuffix*;

postfixBase: nestedExpression | builtinExpression;

postfixSuffix:
    LPAREN argumentList? RPAREN                      # CallSuffix
    | DOT identifier                                 # FieldSuffix
    | DOT INTEGER_LITERAL                             # TupleIndexSuffix
    | LBRACKET expression RBRACKET                    # IndexSuffix
    | LBRACKET expression? RANGE expression? RBRACKET # SliceSuffix
    | QUESTION                                        # PropagateSuffix
    | NOT                                              # AssertSuffix
;

objectSelector: postfixExpression;

variadicExpression:
    KW_VASTART LPAREN RPAREN
    | KW_VAARG LPAREN objectSelector COMMA type_ RPAREN
    | KW_VAEND LPAREN objectSelector RPAREN
;

builtinExpression:
    allocationExpression
    | freeExpression
    | assertionExpression
    | measurementExpression
    | sliceMutationExpression
    | staticAssertionExpression
    | variadicExpression
;

unaryExpression: postfixExpression | compoundExpression | matchExpression | switchExpression | unaryOperator unaryExpression;

unaryOperator: MINUS | TILDE | NOT | STAR | AMP;

castExpression: unaryExpression (COLON type_ | KW_AS nullableType | KW_IS nullableType)*;

nullableType: type_ | KW_NULL;

multiplicativeExpression: castExpression ((STAR | SLASH | MOD) castExpression)*;

additiveExpression: multiplicativeExpression ((PLUS | MINUS) multiplicativeExpression)*;

shiftExpression: additiveExpression ((SHL | SHR) additiveExpression)*;

andExpression: shiftExpression (AMP shiftExpression)*;

exclusiveOrExpression: andExpression (CARET andExpression)*;

inclusiveOrExpression: exclusiveOrExpression (PIPE exclusiveOrExpression)*;

comparisonExpression: inclusiveOrExpression ((LT | GT | LE | GE) inclusiveOrExpression)*;

equalityExpression: comparisonExpression ((EQ | NEQ) comparisonExpression)*;

logicalAndExpression: equalityExpression (LAND equalityExpression)*;

logicalXorExpression: logicalAndExpression (LXOR logicalAndExpression)*;

logicalOrExpression: logicalXorExpression (LOR logicalXorExpression)*;

ifExpression: KW_IF conditionalBranch (KW_ELSE expression)?;

conditionalBranch: LPAREN condition RPAREN expression;

condition: expression | KW_LET binding | KW_CONST binding;

forLoop: KW_FOR label? LPAREN forPredicate RPAREN expression (KW_ELSE expression)?;

forPredicate:
    iterableBinding
    | bindingList SEMI expression SEMI expression
    | bindingList SEMI expression
    | expression SEMI expression
    | expression
;

iterableBinding: iterableBindingLeft RANGE expression | iterableBindingLeft AMP RANGE expression | iterableBindingLeft FATARROW expression;

iterableBindingLeft: KW_CONST bindingName (COLON type_)? | KW_LET bindingName (COLON type_)?;

label: COLON name;

switchExpression: KW_SWITCH label? LPAREN expression RPAREN LBRACE switchCase+ RBRACE;

switchCase: KW_CASE caseOptions? FATARROW expressionList;

caseOptions: expression (COMMA expression)* COMMA?;

matchExpression: KW_MATCH label? LPAREN expression RPAREN LBRACE matchCase+ RBRACE;

matchCase: KW_CASE KW_LET identifier COLON type_ FATARROW expressionList | KW_CASE nullableType? FATARROW expressionList;

assignment: assignmentTarget assignmentOp expression | slicingAssignmentTarget ASSIGN expression | UNDERSCORE ASSIGN expression;

assignmentTarget: objectSelector | indirectAssignmentTarget;

indirectAssignmentTarget: STAR unaryExpression | LPAREN indirectAssignmentTarget RPAREN;

slicingAssignmentTarget: slicingExpression | LPAREN slicingAssignmentTarget RPAREN;

assignmentOp:
    ASSIGN
    | PLUS_ASSIGN
    | MINUS_ASSIGN
    | MUL_ASSIGN
    | DIV_ASSIGN
    | MOD_ASSIGN
    | SHL_ASSIGN
    | SHR_ASSIGN
    | AND_ASSIGN
    | OR_ASSIGN
    | XOR_ASSIGN
    | LAND_ASSIGN
    | LOR_ASSIGN
    | LXOR_ASSIGN
;

bindingList: KW_STATIC? KW_LET bindings | KW_STATIC? KW_CONST bindings | KW_DEF bindings;

bindings: binding (COMMA binding)* COMMA?;

binding:
    bindingName ASSIGN expression
    | bindingName COLON type_ ASSIGN initializer
    | bindingName COLON LBRACKET UNDERSCORE RBRACKET type_ ASSIGN initializer
;

bindingName: name | LPAREN tupleBindingNames RPAREN | UNDERSCORE;

tupleBindingNames: tupleBindingName (COMMA tupleBindingName)+ COMMA?;

tupleBindingName: UNDERSCORE | name;

deferExpression: KW_DEFER expression;

expressionList: expressionListItem (SEMI expressionListItem)* SEMI?;

expressionListItem: expression | bindingList | deferExpression;

compoundExpression: label? LBRACE expressionList RBRACE;

controlExpression: KW_CONTINUE label? | KW_RETURN expression? | breakYieldExpression;

breakYieldExpression: breakYield (expression | label (COMMA expression)? )?;

breakYield: KW_BREAK | KW_YIELD;

expression: assignment | logicalOrExpression | ifExpression | forLoop | controlExpression;

initializer: expression | AT_UNDEFINED;

// --- Declarations ----------------------------------------------------------

declarations: declarationItem*;

declarationItem: annotation* KW_EXPORT? declaration SEMI | staticAssertionExpression SEMI;

declaration: globalDeclaration | constantDeclaration | typeDeclaration | functionDeclaration;

globalDeclaration:
    declAttr? AT_THREADLOCAL? KW_LET globalBinding
    | declAttr? AT_THREADLOCAL? KW_CONST globalBinding
;

globalBinding:
    identifier COLON type_ ASSIGN initializer
    | identifier COLON LBRACKET UNDERSCORE RBRACKET type_ ASSIGN initializer
    | identifier COLON type_
    | identifier ASSIGN expression
;

declAttr: AT_SYMBOL LPAREN stringLiteral RPAREN;

constantDeclaration:
    KW_DEF identifier COLON type_ ASSIGN expression
    | KW_DEF identifier COLON LBRACKET UNDERSCORE RBRACKET type_ ASSIGN expression
    | KW_DEF identifier ASSIGN expression
;

typeDeclaration: KW_TYPE identifier ASSIGN type_ | KW_TYPE identifier ASSIGN enumType;

enumType: KW_ENUM enumStorage? LBRACE enumValues RBRACE;

enumValues: enumValue (COMMA enumValue)* COMMA?;

enumValue: identifier | identifier ASSIGN expression;

enumStorage: integerType | KW_RUNE;

functionDeclaration: fndecAttr? KW_FN identifier prototype (ASSIGN expression)?;

fndecAttr: AT_FINI | AT_INIT | AT_TEST | declAttr;

// --- Units ------------------------------------------------------------------

imports: useDirective*;

useDirective:
    KW_USE identifier SEMI
    | KW_USE name ASSIGN identifier SEMI
    | KW_USE identifier DCOLON LBRACE memberList RBRACE SEMI
    | KW_USE identifier DCOLON STAR SEMI
;

memberList: name (COMMA name)* COMMA?;
