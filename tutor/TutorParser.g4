/*
TUTOR parser, paired with TutorLexer.g4. See TutorLexer.g4 and
tutor/README.md for how command/tag lines and indentation are recognized;
this grammar treats a command's tag (and any following continuation
lines) as opaque text rather than parsing TUTOR's own calc/judging
expression syntax inside it.
*/
parser grammar TutorParser;

options { tokenVocab = TutorLexer; }

lessonFile
    : line* EOF
    ;

line
    : statement
    | continuationLine
    // A blank line, or a line that was entirely a skipped '*'/'$$'
    // comment, surfaces here as a lone NEWLINE token.
    | NEWLINE
    ;

// A single TUTOR statement: optional leading '.' nesting-indent markers
// (the manual's convention for showing -if-/-else-/-endif- structure),
// the command keyword, and an optional tag that runs to end of line.
statement
    : INDENT? command TAG_TEXT? NEWLINE
    ;

// Any line that doesn't start with a recognized command keyword: a
// continuation of a preceding multi-line tag (e.g. a -write- paragraph
// or a long -answer- synonym list), or a standalone annotation line.
continuationLine
    : TEXT_LINE CONT_TEXT? NEWLINE
    ;

command
    : UNIT
    | AT
    | WRITE
    | WRITEC
    | DRAW
    | ARROW
    | ANSWER
    | WRONG
    | ANSV
    | WRONGV
    | ANSU
    | WRONGU
    | EXACT
    | EXACTC
    | ANSWERC
    | JUDGE
    | MATCH
    | STOREN
    | STOREU
    | SPECS
    | LIST
    | LONG
    | CALC
    | CALCC
    | CALCS
    | DO
    | DOC
    | DEFINE
    | IF
    | ELSEIF
    | ELSE
    | ENDIF
    | GOTO
    | MODE
    | MODEC
    | BACK
    | HELP
    | HELPOP
    | NEXT
    | NEXTNOW
    | IMAIN
    | PAUSE
    | TIME
    | CATCHUP
    | SIZE
    | ROTATE
    | ERASE
    | POX
    | VECTOR
    | CIRCLE
    | SHOW
    | BUMP
    | PUT
    | JKEY
    | JOIN
    | KEYTYPE
    | GROUP
    | CONCEPT
    | VOCABS
    ;
