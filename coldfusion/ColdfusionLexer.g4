/*
 [The "BSD licence"]
 Copyright (c) 2026 Tom Everett
 All rights reserved.

 Redistribution and use in source and binary forms, with or without
 modification, are permitted provided that the following conditions
 are met:
 1. Redistributions of source code must retain the above copyright
    notice, this list of conditions and the following disclaimer.
 2. Redistributions in binary form must reproduce the above copyright
    notice, this list of conditions and the following disclaimer in the
    documentation and/or other materials provided with the distribution.
 3. The name of the author may not be used to endorse or promote products
    derived from this software without specific prior written permission.

 THIS SOFTWARE IS PROVIDED BY THE AUTHOR ``AS IS'' AND ANY EXPRESS OR
 IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES
 OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED.
 IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY DIRECT, INDIRECT,
 INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
 NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
 DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
 THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
 (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF
 THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

// A grammar for the tag-based ColdFusion Markup Language (CFML) syntax, the
// original 1995-era syntax of ColdFusion. See the README for scope notes:
// tag and attribute names are expected in lowercase, and expressions inside
// quoted attribute values are not further decomposed.

lexer grammar ColdfusionLexer;

// comments: CFML's own triple-dash comment, and plain HTML comments that can
// appear in CFML markup
CF_COMMENT: '<!---' .*? '--->';

HTML_COMMENT: '<!--' .*? '-->';

// e.g. <!DOCTYPE html>
DTD: '<!' .*? '>';

// <cfscript> ... </cfscript> blocks are treated as an opaque body; the
// script dialect of CFML is out of scope for this grammar (see README)
CFSCRIPT_OPEN: '<cfscript>' -> pushMode(CFSCRIPT_BLOCK);

// tags whose "attributes" are actually a single CFML expression, read up to
// the closing '>'
CFSET_OPEN: '<cfset' -> pushMode(EXPR);

CFRETURN_OPEN: '<cfreturn' -> pushMode(EXPR);

CFIF_OPEN: '<cfif' -> pushMode(EXPR);

CFELSEIF_OPEN: '<cfelseif' -> pushMode(EXPR);

CFELSE_TAG: '<cfelse>';

CFIF_CLOSE: '</cfif>';

// tags with conventional name="value" attributes
CFLOOP_OPEN: '<cfloop' -> pushMode(TAG);

CFLOOP_CLOSE: '</cfloop>';

CFOUTPUT_OPEN: '<cfoutput' -> pushMode(TAG);

CFOUTPUT_CLOSE: '</cfoutput>';

CFFUNCTION_OPEN: '<cffunction' -> pushMode(TAG);

CFFUNCTION_CLOSE: '</cffunction>';

CFARGUMENT_OPEN: '<cfargument' -> pushMode(TAG);

CFQUERY_OPEN: '<cfquery' -> pushMode(TAG);

CFQUERY_CLOSE: '</cfquery>';

// '##' is the CFML escape for a literal '#' in text/output content
HASH_ESCAPE: '##';

// '#expression#' output syntax
HASH: '#' -> pushMode(EXPR);

// anything else that looks like a tag (ordinary HTML markup mixed into the
// CFML page, or a CF tag not explicitly modeled above) is handled generically
TAG_OPEN: '<' -> pushMode(TAG);

// plain text content
TEXT: ~('<' | '#')+;

// generic tag / attribute lexing, shared by every tag above that uses
// conventional name="value" attributes, and by the generic markup fallback
mode TAG;

TAG_CLOSE: '>' -> popMode;

TAG_SLASH_CLOSE: '/>' -> popMode;

TAG_SLASH: '/';

TAG_EQUALS: '=' -> pushMode(ATTVALUE);

TAG_NAME: [a-zA-Z_] [a-zA-Z0-9_\-]*;

TAG_WS: [ \t\r\n]+ -> skip;

mode ATTVALUE;

ATTVALUE_VALUE: ' '* ATTRIBUTE -> popMode;

fragment ATTRIBUTE: DOUBLE_QUOTE_STRING | SINGLE_QUOTE_STRING | ATTCHARS;

fragment ATTCHARS: ATTCHAR+;

fragment ATTCHAR: [a-zA-Z0-9_\-.#%:/];

fragment DOUBLE_QUOTE_STRING: '"' ~["]* '"';

fragment SINGLE_QUOTE_STRING: '\'' ~[']* '\'';

// CFML expression lexing, shared by the "statement" tags (cfset, cfif,
// cfelseif, cfreturn) and by '#expression#' output syntax. Entered either
// from a tag-open token above (closes on '>') or from HASH (closes on '#').
mode EXPR;

EXPR_TAG_CLOSE: '>' -> popMode;

EXPR_HASH_CLOSE: '#' -> popMode;

EXPR_WS: [ \t\r\n]+ -> skip;

EXPR_STRING: '"' ~["]* '"' | '\'' ~[']* '\'';

EXPR_NUMBER: [0-9]+ ('.' [0-9]+)?;

EXPR_GTE: 'GTE' | 'gte' | 'GE' | 'ge';

EXPR_LTE: 'LTE' | 'lte' | 'LE' | 'le';

EXPR_GT: 'GT' | 'gt';

EXPR_LT: 'LT' | 'lt';

EXPR_EQ: 'EQ' | 'eq' | '==';

EXPR_NEQ: 'NEQ' | 'neq' | '!=';

EXPR_AND: 'AND' | 'and' | '&&';

EXPR_OR: 'OR' | 'or' | '||';

EXPR_NOT: 'NOT' | 'not' | '!';

EXPR_MOD: 'MOD' | 'mod';

EXPR_IDENTIFIER: [a-zA-Z_] [a-zA-Z0-9_]*;

EXPR_LPAREN: '(';

EXPR_RPAREN: ')';

EXPR_LBRACK: '[';

EXPR_RBRACK: ']';

EXPR_DOT: '.';

EXPR_COMMA: ',';

EXPR_PLUS: '+';

EXPR_MINUS: '-';

EXPR_STAR: '*';

EXPR_SLASH: '/';

EXPR_AMP: '&';

EXPR_PERCENT: '%';

EXPR_ASSIGN: '=';

mode CFSCRIPT_BLOCK;

CFSCRIPT_BODY: .*? '</cfscript>' -> popMode;
