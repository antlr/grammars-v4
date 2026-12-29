/*
Perl 5 parser (subset). See PerlLexer.g4 and README.md for exactly what subset
of Perl 5 syntax this grammar supports and what is deliberately left out.
*/
parser grammar PerlParser;

options {
	tokenVocab = PerlLexer;
}

program: statement* EOF;

statement:
	packageStatement
	| useStatement
	| subDefinition
	| block
	| ifStatement
	| whileStatement
	| untilStatement
	| forCStyleStatement
	| foreachStatement
	| doWhileStatement
	| labelledStatement
	| simpleStatement
	| SEMI;

packageStatement: KW_PACKAGE packageName (block | SEMI);

useStatement:
	(KW_USE | KW_NO) useTarget (expr (listSep expr)*)? SEMI
	| KW_REQUIRE expr SEMI;

useTarget: packageName | INT | FLOAT;

packageName: IDENTIFIER;

subDefinition: KW_SUB IDENTIFIER block;

block: LBRACE statement* RBRACE;

ifStatement:
	KW_IF LPAREN expr RPAREN block (KW_ELSIF LPAREN expr RPAREN block)* (
		KW_ELSE block
	)?
	| KW_UNLESS LPAREN expr RPAREN block (KW_ELSE block)?;

whileStatement: KW_WHILE LPAREN expr? RPAREN block;

untilStatement: KW_UNTIL LPAREN expr RPAREN block;

forCStyleStatement:
	KW_FOR LPAREN forInit? SEMI expr? SEMI expr? RPAREN block;

forInit: expr;

foreachStatement:
	(KW_FOR | KW_FOREACH) (KW_MY? variable)? LPAREN expr RPAREN block;

doWhileStatement:
	KW_DO block (KW_WHILE | KW_UNTIL) LPAREN expr RPAREN SEMI;

labelledStatement:
	IDENTIFIER COLON (
		forCStyleStatement
		| foreachStatement
		| whileStatement
		| untilStatement
		| block
	);

simpleStatement: statementBody statementModifier? SEMI?;

statementBody: returnStatement | lastStatement | nextStatement | redoStatement
	| expr;

statementModifier:
	KW_IF expr
	| KW_UNLESS expr
	| KW_WHILE expr
	| KW_UNTIL expr
	| (KW_FOR | KW_FOREACH) expr;

returnStatement: KW_RETURN expr?;

lastStatement: KW_LAST IDENTIFIER?;

nextStatement: KW_NEXT IDENTIFIER?;

redoStatement: KW_REDO IDENTIFIER?;

// ---------------- Expressions ----------------

expr:
	expr ARROW arrowSuffix								# ArrowExpr
	| expr LBRACKET argListNoParen RBRACKET				# ElementIndexExpr
	| expr LBRACE hashKeyList RBRACE						# ElementKeyExpr
	| expr LPAREN argList? RPAREN							# CallExpr
	| (INC | DEC) expr										# PreIncDecExpr
	| expr (INC | DEC)										# PostIncDecExpr
	| <assoc = right> expr POW expr						# PowExpr
	| (NOT | MINUS | PLUS | TILDE | BACKSLASH) expr		# UnaryExpr
	| KW_DEFINED expr?										# DefinedExpr
	| KW_UNDEF expr?										# UndefExpr
	| KW_EXISTS expr										# ExistsExpr
	| KW_DELETE expr										# DeleteExpr
	| KW_REF expr?											# RefExpr
	| KW_BLESS LPAREN expr (COMMA expr)? RPAREN			# BlessParenExpr
	| KW_BLESS expr (COMMA expr)?							# BlessExpr
	| KW_EVAL (block | expr)?								# EvalExpr
	| expr (MULT | DIV | MOD) expr							# MulExpr
	| expr (PLUS | MINUS) expr								# AddExpr
	| expr DOT expr											# ConcatExpr
	| expr (SHL | SHR) expr								# ShiftExpr
	| expr (LT | GT | LE | GE | EQ | NE | SPACESHIP) expr	# NumRelExpr
	| expr (KW_LT | KW_GT | KW_LE | KW_GE | KW_EQ | KW_NE | KW_CMP) expr # StrRelExpr
	| expr AMP expr											# BitAndExpr
	| expr (PIPE | CARET) expr								# BitOrExpr
	| expr ANDAND expr										# LogAndExpr
	| expr (OROR | DEFINEDOR) expr							# LogOrExpr
	| <assoc = right> expr RANGE2 expr						# RangeExpr
	| <assoc = right> expr RANGE3 expr						# Range3Expr
	| <assoc = right> expr QUESTION expr COLON expr		# TernaryExpr
	| expr (MATCHBIND | NOTMATCHBIND) expr					# MatchBindExpr
	| <assoc = right> expr assignOp expr					# AssignExpr
	| KW_NOT expr											# NotWordExpr
	| expr KW_AND expr										# AndWordExpr
	| expr (KW_OR | KW_XOR) expr							# OrWordExpr
	| primaryExpr											# AtomExpr;

arrowSuffix:
	IDENTIFIER (LPAREN argList? RPAREN)?	# ArrowMethod
	| LPAREN argList? RPAREN				# ArrowCall
	| LBRACKET argListNoParen RBRACKET		# ArrowIndex
	| LBRACE hashKeyList RBRACE			# ArrowKey;

assignOp:
	ASSIGN
	| PLUSEQ
	| MINUSEQ
	| MULTEQ
	| DIVEQ
	| MODEQ
	| POWEQ
	| DOTEQ
	| ANDANDEQ
	| OROREQ
	| DEFINEDOREQ
	| ANDEQ
	| OREQ
	| XOREQ
	| SHLEQ
	| SHREQ;

primaryExpr:
	declarationExpr
	| variable
	| literal
	| hashRefExpr
	| arrayRefExpr
	| anonSubExpr
	| doBlockExpr
	| sortExpr
	| mapExpr
	| grepExpr
	| printExpr
	| KW_WANTARRAY
	| functionCallExpr
	| LPAREN (expr (listSep expr)* listSep?)? RPAREN;

declarationExpr:
	(KW_MY | KW_OUR | KW_LOCAL) (
		variable
		| LPAREN (variable (COMMA variable)*)? RPAREN
	);

listSep: COMMA | FATCOMMA;

variable:
	SIGIL_LASTIDX name		# LastIndexVar
	| DOLLAR DOLLAR name	# ScalarDerefVar
	| DOLLAR name			# ScalarVar
	| AT name				# ArrayVar
	| MOD name				# HashVar
	| SPECIAL_SCALAR_VAR	# SpecialScalarVar
	| DOLLAR LBRACE expr RBRACE # ScalarBlockDerefVar
	| AT LBRACE expr RBRACE # ArrayBlockDerefVar;

name: IDENTIFIER | INT;

literal:
	INT
	| FLOAT
	| SQ_STRING
	| dqString
	| Q_SLASH
	| Q_BRACE
	| QQ_SLASH
	| QQ_BRACE
	| QW_SLASH
	| QW_BRACE
	| QR_SLASH
	| QR_BRACE
	| MATCH_SLASH
	| MATCH_BRACE
	| SUBST_SLASH
	| SUBST_BRACE
	| TR_SLASH
	| TR_BRACE;

dqString: DQ_STRING_START dqPart* DQ_STRING_END;

dqPart: DQ_TEXT | DQ_ESCAPE | DQ_INTERP_VAR | DQ_AT_LITERAL | DQ_DOLLAR_LITERAL;

hashRefExpr: LBRACE (expr (listSep expr)* listSep?)? RBRACE;

arrayRefExpr: LBRACKET (expr (listSep expr)* listSep?)? RBRACKET;

anonSubExpr: KW_SUB block;

doBlockExpr: KW_DO block;

sortExpr: KW_SORT (block | IDENTIFIER)? argListNoParen?;

mapExpr: KW_MAP (block | (expr listSep)) argListNoParen?;

grepExpr: KW_GREP (block | (expr listSep)) argListNoParen?;

printExpr: (KW_PRINT | KW_PRINTF | KW_SAY) printFilehandle? argListNoParen? (
		LPAREN argList? RPAREN
	)?;

printFilehandle: variable | IDENTIFIER;

functionCallExpr:
	IDENTIFIER (LPAREN argList? RPAREN | argListNoParen)?;

hashKey: IDENTIFIER | expr;

hashKeyList: hashKey (listSep hashKey)*;

argList: expr (listSep expr)* listSep?;

argListNoParen: expr (listSep expr)*;
