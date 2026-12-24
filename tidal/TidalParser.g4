parser grammar TidalParser;

options {
	tokenVocab = TidalLexer;
}

pattern: sequence EOF;

sequence: dotGroup (DOT dotGroup)*;

dotGroup: step+;

step: stepCore modifier*;

stepCore
	: atom
	| TILDE
	| UNDERSCORE
	| group
	| alternation
	| polymeter
	;

atom: atomValue (COLON atomValue)?;

atomValue: NAME | NUMBER;

group: LBRACK stack RBRACK;

stack: choice (COMMA choice)*;

choice: sequence (PIPE sequence)*;

alternation: LANGLE sequence RANGLE;

polymeter: LBRACE polyStack RBRACE (PERCENT NUMBER)?;

polyStack: sequence (COMMA sequence)*;

modifier
	: STAR factor       # fastMod
	| SLASH factor      # slowMod
	| BANG NUMBER        # replicateMod
	| AT NUMBER          # elongateMod
	| QUESTION NUMBER?   # degradeMod
	| euclid             # euclidMod
	;

factor: NUMBER (PERCENT NUMBER)?;

euclid: LPAREN NUMBER COMMA NUMBER (COMMA NUMBER)? RPAREN;
