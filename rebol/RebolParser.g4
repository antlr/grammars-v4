/*
REBOL (1997) parser grammar.

REBOL scripts are, almost entirely, a flat sequence of *values* -- the
header (`REBOL [ ... ]`), function definitions (`func [args][body]`),
and control constructs (`if`, `either`, `while`, `repeat`, `foreach`, ...)
are not special syntactic forms: they are ordinary words followed by
block/paren/literal arguments, evaluated by the interpreter according to
each word's own function spec. This grammar reflects that: `script` is
simply a sequence of `value`s, and blocks/parens recursively contain more
values. See the grammar's README for the exact subset covered and what is
deliberately left out of scope (the PARSE and VID dialects).
*/
parser grammar RebolParser;

options {
	tokenVocab = RebolLexer;
}

script: value* EOF;

value: block | paren | literal | wordForm;

block: LBRACK value* RBRACK;

paren: LPAREN value* RPAREN;

literal:
	STRING
	| BRACE_STRING
	| CHAR_LIT
	| BINARY
	| TAG
	| URL
	| EMAIL
	| MONEY
	| PAIR
	| TUPLE
	| DATE
	| TIME
	| DECIMAL
	| INTEGER
	| ISSUE
	| FILE;

wordForm:
	WORD
	| PATH
	| REFINEMENT
	| SET_WORD
	| GET_WORD
	| LIT_WORD
	| LT
	| GT
	| LE
	| GE
	| NE
	| SLASH;
