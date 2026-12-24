/**
 * A Protocol Buffers 2 grammar
 *
 * Original source: https://developers.google.com/protocol-buffers/docs/reference/proto2-spec
 *
 * follow by the style of Protobuf3.g4 written by the author @anatawa12
 *
 * @author Boyce-Lee
 */

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

grammar Protobuf2;

proto
    : syntax? (importStatement | packageStatement | optionStatement | topLevelDef | emptyStatement_)* EOF
    ;

// Syntax

syntax
    : SYNTAX EQ (PROTO2_LIT_SINGLE | PROTO2_LIT_DOUBLE) SEMI
    ;

// Import Statement

importStatement
    : IMPORT (WEAK | PUBLIC)? strLit SEMI
    ;

// Package

packageStatement
    : PACKAGE fullIdent SEMI
    ;

// Option

optionStatement
    : OPTION optionName EQ constant SEMI
    ;

optionName
    : fullIdent
    | ( ident | LP fullIdent RP) ( DOT fullIdent)?
    ;

// Normal Field

fieldLabel
    : REQUIRED
    | OPTIONAL
    | REPEATED
    ;

field
    : fieldLabel type_ fieldName EQ fieldNumber (LB fieldOptions RB)? SEMI
    ;

fieldOptions
    : fieldOption (COMMA fieldOption)*
    ;

fieldOption
    : optionName EQ constant
    ;

fieldNumber
    : intLit
    ;

// Group field

group
    : fieldLabel GROUP groupName EQ fieldNumber messageBody
    ;

// Oneof and oneof field

oneof
    : ONEOF oneofName LC (optionStatement | oneofField | emptyStatement_)* RC
    ;

oneofField
    : type_ fieldName EQ fieldNumber (LB fieldOptions RB)? SEMI
    ;

// Map field

mapField
    : MAP LT keyType COMMA type_ GT mapName EQ fieldNumber (LB fieldOptions RB)? SEMI
    ;

keyType
    : INT32
    | INT64
    | UINT32
    | UINT64
    | SINT32
    | SINT64
    | FIXED32
    | FIXED64
    | SFIXED32
    | SFIXED64
    | BOOL
    | STRING
    ;

// field types

type_
    : DOUBLE
    | FLOAT
    | INT32
    | INT64
    | UINT32
    | UINT64
    | SINT32
    | SINT64
    | FIXED32
    | FIXED64
    | SFIXED32
    | SFIXED64
    | BOOL
    | STRING
    | BYTES
    | messageType
    | enumType
    ;

// Extensions

extensions
    : EXTENSIONS ranges SEMI
    ;

// Reserved

reserved
    : RESERVED (ranges | reservedFieldNames) SEMI
    ;

ranges
    : range_ (COMMA range_)*
    ;

range_
    : intLit (TO ( intLit | MAX))?
    ;

reservedFieldNames
    : strLit (COMMA strLit)*
    ;

// Top Level definitions

topLevelDef
    : messageDef
    | enumDef
    | serviceDef
    | extendDef
    ;

// enum

enumDef
    : ENUM enumName enumBody
    ;

enumBody
    : LC enumElement* RC
    ;

enumElement
    : optionStatement
    | enumField
    | reserved
    | emptyStatement_
    ;

enumField
    : ident EQ MINUS? intLit enumValueOptions? SEMI
    ;

enumValueOptions
    : LB enumValueOption (COMMA enumValueOption)* RB
    ;

enumValueOption
    : optionName EQ constant
    ;

// message

messageDef
    : MESSAGE messageName messageBody
    ;

messageBody
    : LC messageElement* RC
    ;

messageElement
    : field
    | enumDef
    | messageDef
    | extendDef
    | optionStatement
    | oneof
    | mapField
    | extensions
    | group
    | reserved
    | emptyStatement_
    ;

// extend

extendDef
    : EXTEND messageType LC extendElement* RC
    ;

extendElement
    : field
    | group
    | emptyStatement_
    ;

// service

serviceDef
    : SERVICE serviceName LC serviceElement* RC
    ;

serviceElement
    : optionStatement
    | rpc
    | stream
    | emptyStatement_
    ;

rpc
    : RPC rpcName LP STREAM? messageType RP RETURNS LP STREAM? messageType RP (
        LC ( optionStatement | emptyStatement_)* RC
        | SEMI
    )
    ;

stream
    : STREAM streamName LP messageType COMMA messageType RP (
        LC ( optionStatement | emptyStatement_)* RC
        | SEMI
    )
    ;

// lexical

constant
    : fullIdent
    | (MINUS | PLUS)? intLit
    | ( MINUS | PLUS)? floatLit
    | strLit
    | boolLit
    | blockLit
    ;

// MessageValue of the Text Format Language Specification,
// https://protobuf.dev/reference/protobuf/textformat-spec/#fields
// An option value itself needs braces, messages inside of it can also use angle brackets.
blockLit
    : LC blockField* RC
    ;

blockField
    : blockFieldName (COLON (scalarValue | scalarList) | COLON? (messageValue | messageList)) (
        COMMA
        | SEMI
    )?
    ;

blockFieldName
    : ident
    | LB fullIdent (SLASH fullIdent)? RB
    ;

scalarValue
    : strLit
    | MINUS? (ident | intLit | floatLit)
    ;

scalarList
    : LB scalarValue (COMMA scalarValue)* RB
    ;

messageValue
    : blockLit
    | LT blockField* GT
    ;

messageList
    : LB (messageValue (COMMA messageValue)*)? RB
    ;

emptyStatement_
    : SEMI
    ;

// Lexical elements

ident
    : IDENTIFIER
    | keywords
    ;

fullIdent
    : ident (DOT ident)*
    ;

messageName
    : ident
    ;

enumName
    : ident
    ;

fieldName
    : ident
    ;

groupName
    : ident
    ;

oneofName
    : ident
    ;

mapName
    : ident
    ;

serviceName
    : ident
    ;

rpcName
    : ident
    ;

streamName
    : ident
    ;

messageType
    : DOT? (ident DOT)* messageName
    ;

enumType
    : DOT? (ident DOT)* enumName
    ;

intLit
    : INT_LIT
    ;

strLit
    : (STR_LIT | PROTO2_LIT_SINGLE | PROTO2_LIT_DOUBLE)+
    ;

boolLit
    : BOOL_LIT
    ;

floatLit
    : FLOAT_LIT
    ;

// keywords
SYNTAX
    : 'syntax'
    ;

IMPORT
    : 'import'
    ;

WEAK
    : 'weak'
    ;

PUBLIC
    : 'public'
    ;

PACKAGE
    : 'package'
    ;

OPTION
    : 'option'
    ;

REPEATED
    : 'repeated'
    ;

OPTIONAL
    : 'optional'
    ;

REQUIRED
    : 'required'
    ;

GROUP
    : 'group'
    ;

ONEOF
    : 'oneof'
    ;

MAP
    : 'map'
    ;

INT32
    : 'int32'
    ;

INT64
    : 'int64'
    ;

UINT32
    : 'uint32'
    ;

UINT64
    : 'uint64'
    ;

SINT32
    : 'sint32'
    ;

SINT64
    : 'sint64'
    ;

FIXED32
    : 'fixed32'
    ;

FIXED64
    : 'fixed64'
    ;

SFIXED32
    : 'sfixed32'
    ;

SFIXED64
    : 'sfixed64'
    ;

BOOL
    : 'bool'
    ;

STRING
    : 'string'
    ;

DOUBLE
    : 'double'
    ;

FLOAT
    : 'float'
    ;

BYTES
    : 'bytes'
    ;

RESERVED
    : 'reserved'
    ;

EXTENSIONS
    : 'extensions'
    ;

TO
    : 'to'
    ;

MAX
    : 'max'
    ;

ENUM
    : 'enum'
    ;

EXTEND
    : 'extend'
    ;

MESSAGE
    : 'message'
    ;

SERVICE
    : 'service'
    ;

RPC
    : 'rpc'
    ;

STREAM
    : 'stream'
    ;

RETURNS
    : 'returns'
    ;

PROTO2_LIT_SINGLE
    : '"proto2"'
    ;

PROTO2_LIT_DOUBLE
    : '\'proto2\''
    ;

// symbols

SEMI
    : ';'
    ;

EQ
    : '='
    ;

LP
    : '('
    ;

RP
    : ')'
    ;

LB
    : '['
    ;

RB
    : ']'
    ;

LC
    : '{'
    ;

RC
    : '}'
    ;

LT
    : '<'
    ;

GT
    : '>'
    ;

DOT
    : '.'
    ;

COMMA
    : ','
    ;

COLON
    : ':'
    ;

PLUS
    : '+'
    ;

MINUS
    : '-'
    ;

SLASH
    : '/'
    ;

STR_LIT
    : '\'' CHAR_VALUE*? '\''
    | '"' CHAR_VALUE*? '"'
    ;

fragment CHAR_VALUE
    : HEX_ESCAPE
    | OCT_ESCAPE
    | CHAR_ESCAPE
    | ~[\u0000\n\\]
    ;

fragment HEX_ESCAPE
    : '\\' ('x' | 'X') HEX_DIGIT HEX_DIGIT
    ;

fragment OCT_ESCAPE
    : '\\' OCTAL_DIGIT OCTAL_DIGIT OCTAL_DIGIT
    ;

fragment CHAR_ESCAPE
    : '\\' ('a' | 'b' | 'f' | 'n' | 'r' | 't' | 'v' | '\\' | '\'' | '"')
    ;

BOOL_LIT
    : 'true'
    | 'false'
    ;

FLOAT_LIT
    : DECIMALS DOT DECIMALS? EXPONENT?
    | DECIMALS EXPONENT
    | DOT DECIMALS EXPONENT?
    | 'inf'
    | 'nan'
    ;

fragment EXPONENT
    : ('e' | 'E') (PLUS | MINUS)? DECIMALS
    ;

fragment DECIMALS
    : DECIMAL_DIGIT+
    ;

INT_LIT
    : DECIMAL_LIT
    | OCTAL_LIT
    | HEX_LIT
    ;

fragment DECIMAL_LIT
    : [1-9] DECIMAL_DIGIT*
    ;

fragment OCTAL_LIT
    : '0' OCTAL_DIGIT*
    ;

fragment HEX_LIT
    : '0' ('x' | 'X') HEX_DIGIT+
    ;

IDENTIFIER
    : LETTER (LETTER | DECIMAL_DIGIT)*
    ;

fragment LETTER
    : [A-Za-z_]
    ;

fragment DECIMAL_DIGIT
    : [0-9]
    ;

fragment OCTAL_DIGIT
    : [0-7]
    ;

fragment HEX_DIGIT
    : [0-9A-Fa-f]
    ;

// comments
WS
    : [ \t\r\n\u000C]+ -> skip
    ;

LINE_COMMENT
    : '//' ~[\r\n]* -> skip
    ;

COMMENT
    : '/*' .*? '*/' -> skip
    ;

keywords
    : SYNTAX
    | IMPORT
    | WEAK
    | PUBLIC
    | PACKAGE
    | OPTION
    | REPEATED
    | OPTIONAL
    | REQUIRED
    | GROUP
    | ONEOF
    | MAP
    | INT32
    | INT64
    | UINT32
    | UINT64
    | SINT32
    | SINT64
    | FIXED32
    | FIXED64
    | SFIXED32
    | SFIXED64
    | BOOL
    | STRING
    | DOUBLE
    | FLOAT
    | BYTES
    | RESERVED
    | EXTENSIONS
    | TO
    | MAX
    | ENUM
    | MESSAGE
    | EXTEND
    | SERVICE
    | RPC
    | STREAM
    | STREAM
    | RETURNS
    | BOOL_LIT
    ;
