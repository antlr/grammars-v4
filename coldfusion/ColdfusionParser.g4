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

parser grammar ColdfusionParser;

options {
    tokenVocab = ColdfusionLexer;
}

cfmlDocument
    : content* EOF
    ;

content
    : cfComment
    | htmlComment
    | DTD
    | cfSetTag
    | cfReturnTag
    | cfIfStatement
    | cfLoopStatement
    | cfOutputStatement
    | cfFunctionStatement
    | cfArgumentTag
    | cfQueryStatement
    | cfScriptBlock
    | genericElement
    | hashExpression
    | HASH_ESCAPE
    | TEXT
    ;

cfComment
    : CF_COMMENT
    ;

htmlComment
    : HTML_COMMENT
    ;

cfScriptBlock
    : CFSCRIPT_OPEN CFSCRIPT_BODY
    ;

cfSetTag
    : CFSET_OPEN expr EXPR_TAG_CLOSE
    ;

cfReturnTag
    : CFRETURN_OPEN expr? EXPR_TAG_CLOSE
    ;

cfIfStatement
    : CFIF_OPEN expr EXPR_TAG_CLOSE content* cfElseIfClause* cfElseClause? CFIF_CLOSE
    ;

cfElseIfClause
    : CFELSEIF_OPEN expr EXPR_TAG_CLOSE content*
    ;

cfElseClause
    : CFELSE_TAG content*
    ;

cfLoopStatement
    : CFLOOP_OPEN tagAttribute* (TAG_CLOSE content* CFLOOP_CLOSE | TAG_SLASH_CLOSE)
    ;

cfOutputStatement
    : CFOUTPUT_OPEN tagAttribute* (TAG_CLOSE content* CFOUTPUT_CLOSE | TAG_SLASH_CLOSE)
    ;

cfFunctionStatement
    : CFFUNCTION_OPEN tagAttribute* (TAG_CLOSE content* CFFUNCTION_CLOSE | TAG_SLASH_CLOSE)
    ;

cfArgumentTag
    : CFARGUMENT_OPEN tagAttribute* (TAG_CLOSE | TAG_SLASH_CLOSE)
    ;

cfQueryStatement
    : CFQUERY_OPEN tagAttribute* (TAG_CLOSE content* CFQUERY_CLOSE | TAG_SLASH_CLOSE)
    ;

// a generic markup element: ordinary HTML tags mixed into the page, or any
// other CF tag not explicitly modeled above
genericElement
    : TAG_OPEN TAG_SLASH? TAG_NAME tagAttribute* (
        TAG_CLOSE (content* TAG_OPEN TAG_SLASH TAG_NAME TAG_CLOSE)?
        | TAG_SLASH_CLOSE
    )
    ;

tagAttribute
    : TAG_NAME (TAG_EQUALS ATTVALUE_VALUE)?
    ;

hashExpression
    : HASH expr EXPR_HASH_CLOSE
    ;

expr
    : expr EXPR_DOT EXPR_IDENTIFIER                                       # memberExpr
    | expr EXPR_LPAREN exprList? EXPR_RPAREN                              # callExpr
    | expr EXPR_LBRACK expr EXPR_RBRACK                                   # indexExpr
    | (EXPR_PLUS | EXPR_MINUS | EXPR_NOT) expr                            # unaryExpr
    | expr (EXPR_STAR | EXPR_SLASH | EXPR_PERCENT | EXPR_MOD) expr        # mulExpr
    | expr (EXPR_PLUS | EXPR_MINUS | EXPR_AMP) expr                       # addExpr
    | expr (EXPR_GT | EXPR_LT | EXPR_GTE | EXPR_LTE | EXPR_EQ | EXPR_NEQ) expr # relExpr
    | expr EXPR_AND expr                                                  # andExpr
    | expr EXPR_OR expr                                                   # orExpr
    | expr EXPR_ASSIGN expr                                               # assignExpr
    | primary                                                             # primaryExpr
    ;

exprList
    : expr (EXPR_COMMA expr)*
    ;

primary
    : EXPR_NUMBER
    | EXPR_STRING
    | EXPR_IDENTIFIER
    | EXPR_LPAREN expr EXPR_RPAREN
    ;
