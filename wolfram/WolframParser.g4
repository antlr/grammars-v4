/*
 * Wolfram Language (Mathematica) parser -- core expression/notebook syntax.
 *
 * The Wolfram Language is, at its syntactic core, a single uniform notion
 * of "expression": everything -- assignments, control constructs, lists,
 * pattern matching -- is an expression built from symbols, literals and
 * operators. There is no separate statement grammar and no reserved
 * words: `If`, `While`, `For`, `Module`, `Block`, `Function`, `Integer`
 * etc. are ordinary symbols, and constructs like `If[cond, t, f]` or
 * `Module[{x, y}, body]` parse through the single `expr` rule's generic
 * function-application alternative, exactly like any other `f[...]` call.
 *
 * The `expr` rule below encodes an approximation of the Wolfram Language's
 * documented operator-precedence table (see README.md), ordered from
 * tightest-binding (top) to loosest-binding (bottom), which is the
 * convention ANTLR4 direct left recursion uses to resolve precedence.
 * It is not a goal to reproduce every one of the Wolfram Language's many
 * operators -- see README.md for the subset covered.
 */
parser grammar WolframParser;

options { tokenVocab = WolframLexer; }

program
    : expr* EOF
    ;

// ---------------------------------------------------------------------
// Expressions, tightest-binding first
// ---------------------------------------------------------------------

expr
    // f[args], f[[args]]  -- function application / Part (highest precedence)
    : expr LBRACKET argumentList? RBRACKET                        # functionApplication
    | expr LBRACKET LBRACKET argumentList RBRACKET RBRACKET       # partExpression

    // postfix factorial / double factorial
    | expr BANG2                                                  # factorial2Expression
    | expr BANG                                                   # factorialExpression

    // right-associative power
    | <assoc=right> expr POWER expr                               # powerExpression

    // prefix/postfix increment-decrement, unary plus/minus, logical not
    | (INCREMENT | DECREMENT) expr                                # prefixIncDecExpression
    | expr (INCREMENT | DECREMENT)                                # postfixIncDecExpression
    | (PLUS | MINUS) expr                                         # unaryExpression
    | BANG expr                                                   # notExpression

    // multiplicative: *, /, and the Dot (matrix/vector product) operator
    | expr (TIMES | DIVIDE | DOT) expr                            # multiplicativeExpression

    // additive, and string concatenation
    | expr (PLUS | MINUS) expr                                    # additiveExpression
    | expr STRINGJOIN expr                                        # stringJoinExpression

    // Span:  a;;b , a;;b;;c , a;;   (leading-colon forms like ";;b" are
    // covered by spanPrefixExpression below, since they have no left operand)
    | expr SPAN expr? (SPAN expr)?                                # spanExpression
    | SPAN expr? (SPAN expr)?                                     # spanPrefixExpression

    // relational / equality (chainable, e.g. 1 < x < 10)
    | expr (EQUAL | UNEQUAL | SAME | UNSAME | LE | GE | LT | GT) expr # relationalExpression

    // logical and / or
    | expr AND expr                                               # andExpression
    | expr OR expr                                                # orExpression

    // pattern test and alternatives:  x?NumberQ ,  a|b|c
    | expr PATTERNTEST expr                                       # patternTestExpression
    | expr ALTERNATIVES expr                                      # alternativesExpression

    // postfix repeated / repeated-null pattern modifiers:  expr.. , expr...
    | expr (REPEATED | REPEATEDNULL)                              # repeatedExpression

    // rules:  lhs -> rhs ,  lhs :> rhs
    | <assoc=right> expr (RULE | RULEDELAYED) expr                # ruleExpression

    // replacement:  expr /. rules ,  expr //. rules
    | expr (REPLACEALL | REPLACEREPEATED) expr                   # replaceExpression

    // pattern condition:  pattern /; test
    | expr CONDITION expr                                         # conditionExpression

    // pure function:  body &
    | expr FUNCTION                                               # pureFunctionExpression

    // prefix application / map / apply:  f @ x , f /@ list , f @@ list , f @@@ list
    | <assoc=right> expr AT expr                                  # prefixApplyExpression
    | expr MAP expr                                               # mapExpression
    | expr (APPLY | APPLYLEVEL) expr                              # applyExpression

    // postfix application:  x // f
    | expr POSTFIX expr                                           # postfixApplyExpression

    // assignment family (right-associative)
    | <assoc=right> expr (SET | SETDELAYED | UPSET | UPSETDELAYED
                         | ADDTO | SUBTRACTFROM | TIMESBY | DIVIDEBY) expr # assignExpression
    | expr UNSET                                                  # unsetExpression

    // compound expression:  a; b; c  (and a trailing ';' yields a Null form)
    | <assoc=right> expr SEMI expr?                                # compoundExpression

    | atom                                                        # atomExpression
    ;

// ---------------------------------------------------------------------
// Atoms: literals, symbols, pattern blanks, lists, associations, groups
// ---------------------------------------------------------------------

atom
    : NUMBER                                                      # numberAtom
    | STRING                                                      # stringAtom
    | SLOTSEQUENCE                                                # slotSequenceAtom
    | SLOT                                                        # slotAtom
    | OUT                                                         # outAtom
    | patternOrSymbol                                             # patternOrSymbolAtom
    | LBRACE argumentList? RBRACE                                 # listAtom
    | ASSOCOPEN argumentList? ASSOCCLOSE                          # associationAtom
    | LPAREN expr RPAREN                                          # parenAtom
    ;

// A bare symbol, or a pattern/blank in any of its forms:
//   x        _          __         ___
//   x_       x__        x___
//   _Integer x_Integer  x__Symbol
// optionally followed by an Optional default value (x_Integer:5) or a
// trailing PatternTest ("." style defaults are out of scope -- see README).
patternOrSymbol
    : SYMBOL (blankToken SYMBOL?)? (COLON expr)?
    | blankToken SYMBOL? (COLON expr)?
    ;

blankToken
    : BLANK
    | BLANKSEQUENCE
    | BLANKNULLSEQUENCE
    ;

// Comma-separated list of expressions used for argument lists, list
// literals, association entries and Part indices. Empty slots (as in
// f[a,,b]) are permitted, matching real Wolfram Language syntax.
argumentList
    : expr? (COMMA expr?)*
    ;
