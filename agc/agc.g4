/*
BSD License

Copyright (c) 2013, Tom Everett
All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions
are met:

1. Redistributions of source code must retain the above copyright
   notice, this list of conditions and the following disclaimer.
2. Redistributions in binary form must reproduce the above copyright
   notice, this list of conditions and the following disclaimer in the
   documentation and/or other materials provided with the distribution.
3. Neither the name of Tom Everett nor the names of its contributors
   may be used to endorse or promote products derived from this software
   without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
"AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
(INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

/*
    http://www.ibiblio.org/apollo/
*/

/*
    thtp://www.ibiblio.org/apollo/hrst/archive/1689.pdf
*/

/*
    http://www.ibiblio.org/apollo/assembly_language_manual.html
*/

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

grammar agc;

prog
    : line+ EOF
    ;

line
    : comment_line
    | blank_line
    | instruction_line
    | erase_line
    | assignment_line
    | include_line
    ;

blank_line
    : ws? label? (ws comment)? eol
    ;

comment_line
    : ws? comment eol
    ;

// a "$filename" line includes another source module, used e.g. in MAIN.agc

include_line
    : DOLLAR LABEL (ws comment)? eol
    ;

// an instruction "line" can span many lines in the file, and can have comment lines in the middle of it
// a single leading space (instead of a tab) before a label is also seen in real listings

instruction_line
    : ws? label? ws opcodes (eol comment_line)? argument (eol argument)* eol
    ;

// erase can be specified with no variable
erase_line
    : variable? ws ERASE (ws? expression)* (ws comment)? eol
    ;

// assignment with no RHS is legal
assignment_line
    : variable ws? (EQUAL | EQUALS) (ws? expression)* (ws comment)? eol
    ;

opcodes
    : opcode (ws opcode)?
    ;

argument
    : (ws expression)* (ws comment)?
    ;

ws
    : WS
    ;

eol
    : WS? EOL
    ;

comment
    : COMMENT
    ;

// a label can be made up of several adjacent parts with no whitespace between them,
// e.g. J(RE)SQ is LABEL "J", LPAREN, LABEL "RE", RPAREN, LABEL "SQ"

label
    : label_part+
    ;

label_part
    : LABEL
    | DECIMAL
    | register_
    | standard_opcode
    | pseudo_opcode
    | axt_opcode
    | LPAREN expression RPAREN
    ;

variable
    : LABEL
    | register_
    | standard_opcode
    | pseudo_opcode
    | axt_opcode
    | LPAREN expression RPAREN
    | variable LPAREN expression RPAREN
    | variable COMMA DECIMAL
    | variable LABEL
    ;

expression
    : multiplyingExpression (ws? (PLUS | MINUS) ws? multiplyingExpression)*
    ;

multiplyingExpression
    : atom (ws? (TIMES | DIV) ws? atom)*
    ;

atom
    : inte
    | decimal
    | variable
    ;

inte
    : INTE
    ;

// a lone "-" is used in real listings as a placeholder/blank operand value

decimal
    : (PLUS | MINUS)? DECIMAL (COMMA DECIMAL)?
    | MINUS
    ;

register_
    : A
    | L
    | Q
    | EB
    | FB
    | Z
    | BB
    | ARUPT
    | LRUPT
    | QRUPT
    | QRUPT
    | BBRUPT
    | BRUPT
    | CYR
    | SR
    | CYL
    | EDOP
    | TIME2
    | TIME1
    | TIME3
    | TIME4
    | TIME5
    | TIME6
    | CDUX
    | CDUY
    | CDUZ
    | OPTY
    | OPTX
    | PIPAX
    | PIPAY
    | PIPAZ
    | QMRHCCTR
    | RHCP
    | PMRHCCTR
    | RHCY
    | RMRHCCTR
    | RHCR
    | INLINK
    | RNRAD
    | GYROCTR
    | GYROCMD
    | CDUXCMD
    | CDUYCMD
    | CDUZCMD
    | OPTYCMD
    | OPTXCMD
    | THRUST
    | LEMONM
    | OUTLINK
    | ALTM
    ;

// many mnemonics (and bare labels used as indexed-addressing instructions) can take
// a ",1" or ",2" suffix with no whitespace, meaning "indexed by index register 1/2";
// real listings also allow a raw numeric order code in place of a mnemonic

opcode
    : standard_opcode (COMMA DECIMAL)?
    | pseudo_opcode (COMMA DECIMAL)?
    | axt_opcode
    | LABEL COMMA DECIMAL
    | DECIMAL
    ;

// Address to Index

axt_opcode
    : AXTC1
    | AXTC2
    ;

pseudo_opcode
    : K1DNADR
    | K2DNADR
    | K3DNADR
    | K4DNADR
    | K5DNADR
    | K6DNADR
    | DNCHAN
    | DNPTR
    | M1DNADR
    | M2DNADR
    | M3DNADR
    | M4DNADR
    | M5DNADR
    | M6DNADR
    | MDNCHAN
    | MDNPTR
    | K2DEC
    | K2DECS
    | K2DNADR
    | M2DNADR
    | K2FCADR // embed a double-word constant
    | K3DNADR
    | M3DNADR
    | K4DNADR
    | M4DNADR
    | K5DNADR
    | M5DNADR
    | K6DNADR
    | M6DNADR
    | BANK
    | BLOCK
    | BNKSUM
    | COUNT
    | COUNTS
    | DEC     // embed a single-precision (SP) constant
    | K2DEC   // embed a double precision constant
    | K2FCADR // embed a double-word constant, to be used later by the DTCF instruction
    | OCT     // embed an octal constant
    | OCT2    // '2OCT', a double-precision octal constant
    | SETLOC
    | SUBRO
    ;

standard_opcode
    : TC     // transfer control   
    | TCR    // transfer control
    | CCS    // Count, Compare, and Skip
    | MCCS   // '-CCS', seen once in real listings      
    | TCF    // Transfer Control to Fixed
    | DAS    // Double Add to Storage
    | LXCH   // Exchange L and K
    | INCR   // Increment
    | AD     // add to accumulator
    | ADS    // Add to Storage
    | CA     // Clear and Add
    | CS     // Clear and Subtract
    | INDEX  // Index
    | DXCH   // double exchange
    | TS     // Transfer to Storage
    | XCH    // Exchange A and K
    | AD     // AD
    | MASK   // Mask A by K
    | MSK    // Mask A by K
    | READ   // Read Channel KC
    | WRITE  // Write Channel KC
    | RAND   // Read and Mask
    | WAND   // Write and Mask
    | ROR    // Read and Superimpose
    | WOR    // Write and Superimpose
    | RXOR   // Read and Invert
    | EDRUPT // for machine checkout only
    | BZF    // Branch Zero to Fixed
    | MSU    // Modular Subtract
    | QXCH   // Exchange Q and K
    | AUG    // augment
    | DIM    // diminish
    | DCA    // Double Clear and Add
    | DCS    // Double Clear and Subtract
    | SU     // subtract
    | BZMF   // Branch Zero or Minus to Fixed
    | MP     // Multiply
    | XXALQ  // Execute Extracode Using A, L, and Q
    | XLQ    // Execute Using L and Q
    | RETURN // Return from Subroutine
    | RELINT // Enable Interrupts
    | INHINT // Disable Interrupts
    | EXTEND // extend
    | NOOP   // No-operation
    | DDOUBL // Double Precision Double
    | DTCF   // Double Transfer Control, Switching F Bank
    | COM    // Complement the Contents of A
    | ZL     // Zero L
    | RESUME // Resume Interrupted Program
    | DTCB   // Double Transfer Control, Switching Both Banks
    | OVSK   // Overflow Skip
    | TCAA   // Transfer Control to Address in A
    | DOUBLE // Double the Contents of A
    | ZQ     // Zero Q
    | DCOM   // Double Complement
    | SQUARE // Square the Contents of A
    | PINC   // Add +1 in 1's-complement fashion to a counter
    | PCDU   // Add +1 in 2's-complement fashion to a counter.  
    | MINC   // Add -1 in 1's-complement fashion to a counter.
    | MCDU   // Add -1 in 2's-complement fashion to a counter.
    | DINC   // look at the docs
    | SHINC  // look at the docs
    | SHANC  // look at the docs
    | INOTRD // look at the docs
    | INOTLD // look at the docs
    | FETCH  // look at the docs
    | STORE  // look at the docs
    | GOJ    // Jump to location 04000 octal.
    | TCSAJ  // look at the docs
    | CAF    // Clear and Add Fixed
    | CAE    // Clear and Add Erasable
    | CADR
    | MCADR  // '-CADR', seen once in real listings
    | SWITCH
    | STZ
    | DMOVE
    | VMOVE
    | SMOVE
    | DSU
    | RTB
    | ITC
    | NOLOD
    | EXIT
    | BPL
    | SIN
    | COS
    | CAD
    | TEST
    | VXSC
    | ITC
    | DAD
    | VXV
    | VAD
    | DAD
    | BPL
    | DMP
    | BOV
    | BMN
    | RMOVE
    | VXV
    | VAD
    | UNIT
    | OCTAL
    | ADRES
    | ABVAL
    | COMP
    | DV    // Divide
    | NDX   // INDEX (alternative syntax)
    | POUT  // look at the docs 
    | MOUT  // look at the docs
    | ZOUT  // look at the docs
    | LODON // this is used in a couple places in a "2-opcodes on a line" format
    | TSLT  // this is used in a couple places in a "2-opcodes on a line" format
    | ABS   // Absolute Value
    | BDSU  // Backward Double Subtract
    | DDV   // Double Divide
    | DOT   // Dot Product
    | DSQ   // Double Square
    | ITA   // Interpretive Transfer Address
    | ITCI  // Interpretive Transfer Control, Indexed
    | ITCQ  // Interpretive Transfer Control, via Q
    | SIGN  // Affix Sign
    | TMOVE // Triple-precision Move
    | TSRT  // Triple Shift Right
    | TSLC  // Triple Shift Left and Count
    | DMPR  // Double Multiply and Round
    | XCADR // extract complemented address
    | VSLT  // Vector Shift Left
    | VSRT  // Vector Shift Right
    | ABSS      // ABS*
    | BDSUS     // BDSU*
    | DDVS      // DDV*
    | TSRTS     // TSRT*
    | VSLTS     // VSLT*
    | COMPS     // COMP*
    | DMOVES    // DMOVE*
    | SMOVES    // SMOVE*
    | VMOVES    // VMOVE*
    | DSUS      // DSU*
    | DADS      // DAD*
    | TSLTS     // TSLT*
    | ITCS      // ITC*
    | UNITS     // UNIT*
    | VXSCS     // VXSC*
    | VXVS      // VXV*
    | COSS      // COS*
    | DMPS      // DMP*
    | VADS      // VAD*
    ;

//
// labels can begin with + or -, letters or digits 
//
// labels can contain "&" as well as math symbols "+-*/" and "."
//

A
    : 'A'
    ;

ABS
    : 'ABS'
    ;

ABSS
    : 'ABS*'
    ;

ABVAL
    : 'ABVAL'
    ;

AD
    : 'AD'
    ;

ADRES
    : 'ADRES'
    ;

ADS
    : 'ADS'
    ;

ALTM
    : 'ALTM'
    ;

ARUPT
    : 'ARUPT'
    ;

AUG
    : 'AUG'
    ;

AXTC1
    : 'AXT,1'
    ;

AXTC2
    : 'AXT,2'
    ;

BANK
    : 'BANK'
    ;

BDSU
    : 'BDSU'
    ;

BDSUS
    : 'BDSU*'
    ;

BB
    : 'BB'
    ;

BBRUPT
    : 'BBRUPT'
    ;

BLOCK
    : 'BLOCK'
    ;

BNKSUM
    : 'BNKSUM'
    ;

BMN
    : 'BMN'
    ;

BOV
    : 'BOV'
    ;

BPL
    : 'BPL'
    ;

BRUPT
    : 'BRUPT'
    ;

BZF
    : 'BZF'
    ;

BZMF
    : 'BZMF'
    ;

CA
    : 'CA'
    ;

CAD
    : 'CAD'
    ;

CADR
    : 'CADR'
    ;

MCADR
    : '-CADR'
    ;

CAE
    : 'CAE'
    ;

CAF
    : 'CAF'
    ;

CCS
    : 'CCS'
    ;

CDUX
    : 'CDUX'
    ;

CDUXCMD
    : 'CDUXCMD'
    ;

CDUY
    : 'CDUY'
    ;

CDUYCMD
    : 'CDUYCMD'
    ;

CDUZ
    : 'CDUZ'
    ;

CDUZCMD
    : 'CDUZCMD'
    ;

COM
    : 'COM'
    ;

COMP
    : 'COMP'
    ;

COMPS
    : 'COMP*'
    ;

COS
    : 'COS'
    ;

COSS
    : 'COS*'
    ;

COUNT
    : 'COUNT'
    ;

COUNTS
    : 'COUNT*'
    ;

CS
    : 'CS'
    ;

CYL
    : 'CYL'
    ;

CYR
    : 'CYR'
    ;

DAD
    : 'DAD'
    ;

DADS
    : 'DAD*'
    ;

DAS
    : 'DAS'
    ;

DCA
    : 'DCA'
    ;

DCOM
    : 'DCOM'
    ;

DCS
    : 'DCS'
    ;

DDOUBL
    : 'DDOUBL'
    ;

DDV
    : 'DDV'
    ;

DDVS
    : 'DDV*'
    ;

DEC
    : 'DEC'
    ;

DIM
    : 'DIM'
    ;

DINC
    : 'DINC'
    ;

DMOVE
    : 'DMOVE'
    ;

DMOVES
    : 'DMOVE*'
    ;

DMP
    : 'DMP'
    ;

DMPS
    : 'DMP*'
    ;

DMPR
    : 'DMPR'
    ;

DNCHAN
    : 'DNCHAN'
    ;

DNPTR
    : 'DNPTR'
    ;

DOT
    : 'DOT'
    ;

DOUBLE
    : 'DOUBLE'
    ;

DSQ
    : 'DSQ'
    ;

DSU
    : 'DSU'
    ;

DSUS
    : 'DSU*'
    ;

DTCB
    : 'DTCB'
    ;

DTCF
    : 'DTCF'
    ;

DV
    : 'DV'
    ;

DXCH
    : 'DXCH'
    ;

EB
    : 'EB'
    ;

EDOP
    : 'EDOP'
    ;

EDRUPT
    : 'EDRUPT'
    ;

EQUALS
    : 'EQUALS'
    ;

ERASE
    : 'ERASE'
    ;

EXIT
    : 'EXIT'
    ;

EXTEND
    : 'EXTEND'
    ;

FB
    : 'FB'
    ;

FETCH
    : 'FETCH'
    ;

GOJ
    : 'GOJ'
    ;

GYROCMD
    : 'GYROCMD'
    ;

GYROCTR
    : 'GYROCTR'
    ;

INCR
    : 'INCR'
    ;

INDEX
    : 'INDEX'
    ;

INHINT
    : 'INHINT'
    ;

INLINK
    : 'INLINK'
    ;

INOTLD
    : 'INOTLD'
    ;

INOTRD
    : 'INOTRD'
    ;

ITA
    : 'ITA'
    ;

ITC
    : 'ITC'
    ;

ITCS
    : 'ITC*'
    ;

ITCI
    : 'ITCI'
    ;

ITCQ
    : 'ITCQ'
    ;

K1DNADR
    : '1DNADR'
    ;

K2DEC
    : '2DEC'
    ;

K2DECS
    : '2DEC*'
    ;

K2DNADR
    : '2DNADR'
    ;

K2FCADR
    : '2FCADR'
    ;

K3DNADR
    : '3DNADR'
    ;

K4DNADR
    : '4DNADR'
    ;

K5DNADR
    : '5DNADR'
    ;

K6DNADR
    : '6DNADR'
    ;

L
    : 'L'
    ;

LEMONM
    : 'LEMONM'
    ;

LODON
    : 'LODON'
    ;

LRUPT
    : 'LRUPT'
    ;

LXCH
    : 'LXCH'
    ;

M1DNADR
    : '-1DNADR'
    ;

M2DNADR
    : '-2DNADR'
    ;

M3DNADR
    : '-3DNADR'
    ;

M4DNADR
    : '-4DNADR'
    ;

M5DNADR
    : '-5DNADR'
    ;

M6DNADR
    : '-6DNADR'
    ;

MASK
    : 'MASK'
    ;

MCCS
    : '-CCS'
    ;

MCDU
    : 'MCDU'
    ;

MDNCHAN
    : '-DNCHAN'
    ;

MDNPTR
    : '-DNPTR'
    ;

MINC
    : 'MINC'
    ;

MOUT
    : 'MOUT'
    ;

MP
    : 'MP'
    ;

MSK
    : 'MSK'
    ;

MSU
    : 'MSU'
    ;

NDX
    : 'NDX'
    ;

NOLOD
    : 'NOLOD'
    ;

NOOP
    : 'NOOP'
    ;

OCT
    : 'OCT'
    ;

OCT2
    : '2OCT'
    ;

OCTAL
    : 'OCTAL'
    ;

OPTX
    : 'OPTX'
    ;

OPTXCMD
    : 'OPTXCMD'
    ;

OPTY
    : 'OPTY'
    ;

OPTYCMD
    : 'OPTYCMD'
    ;

OUTLINK
    : 'OUTLINK'
    ;

OVSK
    : 'OVSK'
    ;

PCDU
    : 'PCDU'
    ;

PINC
    : 'PINC'
    ;

PIPAX
    : 'PIPAX'
    ;

PIPAY
    : 'PIPAY'
    ;

PIPAZ
    : 'PIPAZ'
    ;

PMRHCCTR
    : 'P-RHCCTR'
    ;

POUT
    : 'POUT'
    ;

Q
    : 'Q'
    ;

QMRHCCTR
    : 'Q-RHCCTR'
    ;

QRUPT
    : 'QRUPT'
    ;

QXCH
    : 'QXCH'
    ;

RMRHCCTR
    : 'R-RHCCTR'
    ;

RAND
    : 'RAND'
    ;

READ
    : 'READ'
    ;

RELINT
    : 'RELINT'
    ;

RESUME
    : 'RESUME'
    ;

RETURN
    : 'RETURN'
    ;

RHCP
    : 'RHCP'
    ;

RHCR
    : 'RHCR'
    ;

RHCY
    : 'RHCY'
    ;

RNRAD
    : 'RNRAD'
    ;

ROR
    : 'ROR'
    ;

RMOVE
    : 'RMOVE'
    ;

RTB
    : 'RTB'
    ;

RXOR
    : 'RXOR'
    ;

SETLOC
    : 'SETLOC'
    ;

SHANC
    : 'SHANC'
    ;

SHINC
    : 'SHINC'
    ;

SIGN
    : 'SIGN'
    ;

SIN
    : 'SIN'
    ;

SMOVE
    : 'SMOVE'
    ;

SMOVES
    : 'SMOVE*'
    ;

SQUARE
    : 'SQUARE'
    ;

SR
    : 'SR'
    ;

STORE
    : 'STORE'
    ;

STZ
    : 'STZ'
    ;

SU
    : 'SU'
    ;

SUBRO
    : 'SUBRO'
    ;

SWITCH
    : 'SWITCH'
    ;

TC
    : 'TC'
    ;

TCAA
    : 'TCAA'
    ;

TCF
    : 'TCF'
    ;

TCR
    : 'TCR'
    ;

TCSAJ
    : 'TCSAJ'
    ;

TEST
    : 'TEST'
    ;

THRUST
    : 'THRUST'
    ;

TIME1
    : 'TIME1'
    ;

TIME2
    : 'TIME2'
    ;

TIME3
    : 'TIME3'
    ;

TIME4
    : 'TIME4'
    ;

TIME5
    : 'TIME5'
    ;

TIME6
    : 'TIME6'
    ;

TMOVE
    : 'TMOVE'
    ;

TS
    : 'TS'
    ;

TSLC
    : 'TSLC'
    ;

TSLT
    : 'TSLT'
    ;

TSLTS
    : 'TSLT*'
    ;

TSRT
    : 'TSRT'
    ;

TSRTS
    : 'TSRT*'
    ;

UNIT
    : 'UNIT'
    ;

UNITS
    : 'UNIT*'
    ;

VAD
    : 'VAD'
    ;

VADS
    : 'VAD*'
    ;

VMOVE
    : 'VMOVE'
    ;

VMOVES
    : 'VMOVE*'
    ;

VSLT
    : 'VSLT'
    ;

VSLTS
    : 'VSLT*'
    ;

VSRT
    : 'VSRT'
    ;

VXSC
    : 'VXSC'
    ;

VXSCS
    : 'VXSC*'
    ;

VXV
    : 'VXV'
    ;

VXVS
    : 'VXV*'
    ;

WAND
    : 'WAND'
    ;

WOR
    : 'WOR'
    ;

WRITE
    : 'WRITE'
    ;

XCADR
    : 'XCADR'
    ;

XCH
    : 'XCH'
    ;

XLQ
    : 'XLQ'
    ;

XXALQ
    : 'XXALQ'
    ;

Z
    : 'Z'
    ;

ZL
    : 'ZL'
    ;

ZOUT
    : 'ZOUT'
    ;

ZQ
    : 'ZQ'
    ;

COMMENT
    : '#' ~ [\r\n]*
    ;

EQUAL
    : '='
    ;

PLUS
    : '+'
    ;

MINUS
    : '-'
    ;

TIMES
    : '*'
    ;

DIV
    : '/'
    ;

COMMA
    : ','
    ;

LPAREN
    : '('
    ;

RPAREN
    : ')'
    ;

DOLLAR
    : '$'
    ;

EOL
    : [\r\n]+
    ;

// DECIMAL must be declared before LABEL: both can match a pure digit run with equal
// length (e.g. "1"), and ANTLR breaks same-length ties by earliest declaration, so a
// pure-digit run is a DECIMAL, not a LABEL (needed for e.g. the ",1"/",2" indexed-
// addressing suffix and a bare numeric order code used as an opcode). A run mixing
// digits with letters/symbols is unaffected: LABEL's longer match always wins there.

DECIMAL
    : [0-9]+ ('.' [0-9]+)?
    | '.' [0-9]+
    ;

// '\'' (apostrophe) represents a math "prime" symbol and is a normal label character

LABEL
    : [a-zA-Z0-9_.+\\\-/*=&']+
    ;

INTE
    : [0-9]+ ('DEC' | 'D')
    ;

WS
    : [ \t]+
    ;