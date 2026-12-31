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

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

// Whitespace is an esoteric programming language whose only significant
// characters are space, tab, and linefeed. Every other character is a
// comment and is ignored by the lexer. This grammar models the structural
// / lexical token sequence of the five Whitespace instruction families
// (Stack Manipulation, Arithmetic, Heap Access, Flow Control, I/O) as
// described at https://esolangs.org/wiki/Whitespace. It does not model
// any runtime semantics.

grammar whitespace;

program
    : instruction* EOF
    ;

instruction
    : stackInstruction
    | arithmeticInstruction
    | heapInstruction
    | flowControlInstruction
    | ioInstruction
    ;

// Stack Manipulation: [Space]
stackInstruction
    : SPACE stackOperation
    ;

stackOperation
    : SPACE number       # push
    | LF SPACE            # duplicate
    | TAB SPACE number   # copyNth
    | LF TAB              # swap
    | LF LF               # discard
    | TAB LF number       # slide
    ;

// Arithmetic: [Tab][Space]
arithmeticInstruction
    : TAB SPACE arithmeticOperation
    ;

arithmeticOperation
    : SPACE SPACE   # add
    | SPACE TAB      # subtract
    | SPACE LF       # multiply
    | TAB SPACE      # divide
    | TAB TAB        # modulo
    ;

// Heap Access: [Tab][Tab]
heapInstruction
    : TAB TAB heapOperation
    ;

heapOperation
    : SPACE   # store
    | TAB      # retrieve
    ;

// Flow Control: [LF]
flowControlInstruction
    : LF flowControlOperation
    ;

flowControlOperation
    : SPACE SPACE label   # mark
    | SPACE TAB label      # call
    | SPACE LF label       # jump
    | TAB SPACE label      # jumpIfZero
    | TAB TAB label         # jumpIfNegative
    | TAB LF                # endSubroutine
    | LF LF                  # endProgram
    ;

// I/O: [Tab][LF]
ioInstruction
    : TAB LF ioOperation
    ;

ioOperation
    : SPACE SPACE   # outputChar
    | SPACE TAB      # outputNum
    | TAB SPACE      # readChar
    | TAB TAB        # readNum
    ;

// A number is a sign bit followed by any number of binary digit bits,
// terminated by LF. [Space] = positive/0 bit, [Tab] = negative/1 bit.
number
    : sign bit* LF
    ;

sign
    : SPACE
    | TAB
    ;

bit
    : SPACE
    | TAB
    ;

// A label is a string of Space/Tab bits terminated by LF.
label
    : bit* LF
    ;

SPACE
    : ' '
    ;

TAB
    : '\t'
    ;

LF
    : '\n'
    ;

// Any character other than space, tab, or linefeed is a comment per the
// Whitespace specification, and is ignored.
COMMENT
    : . -> skip
    ;
