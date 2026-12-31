/*
STEP-M grammar.

STEP-M is a low-level, accumulator/bit-logic instruction-list programming
language documented in Siemens' TELEPERM M "Systemsoftware AS 235" manual
(order no. C79000-T8000-C416-02, (c) Siemens AG 1992), used to write custom
STEP-type function blocks for the TELEPERM M industrial automation system.
TELEPERM M (and its nuclear-specific sibling TELEPERM ME) was used in power
plant instrumentation and control, including nuclear plants -- see README.md
for the full sourcing and scope notes.

This grammar covers STEP-M's own instruction set (section 10.7.5 of the
source manual): block definition, hardware I/O logic, flag ("Merker") logic,
timer logic and loading, block-parameter logic, VS/KS block outputs,
bracketing, negation/no-op, jumps, and subprogram calls. It does NOT model
TML (the separate, higher-level TELEPERM M language STEP-M interoperates
with) or the internal syntax of PROBLEM/RESTART/LAYOUT/PICTURE block
definitions that STEP-M can call into -- see README.md Notes.
*/
grammar StepM;

program : block+ EOF ;

block : 'D' ',' 'STEP' ',' NAME (':' NUMBER)? ';' stmt* 'DE' ';' ;

stmt
    : pageStmt
    | multiplexStmt
    | ioStmt
    | flagStmt
    | timerStmt
    | timerLoadStmt
    | blockParamStmt
    | vksOutputStmt
    | bracketOpenStmt
    | bracketCloseStmt
    | negStmt
    | nopStmt
    | jumpStmt
    | callStmt
    ;

pageStmt : 'PAGE' ';' ;

// GB (hardware I/O), GM (flags), GT (timers) data-set multiplex commands.
multiplexStmt : ('GB' | 'GM' | 'GT') ',' operand ';' ;

ioStmt
    : ('UE' | 'OE' | 'UNE' | 'ONE') ',' NUMBER ';'
    | '=A' ',' NUMBER ';'
    | 'SA' ',' NUMBER ';'
    | 'RA' ',' NUMBER ';'
    ;

flagStmt
    : ('UM' | 'OM' | 'UNM' | 'ONM') ',' NUMBER ';'
    | '=M' ',' NUMBER ';'
    | 'SM' ',' NUMBER ';'
    | 'RM' ',' NUMBER ';'
    ;

timerStmt : ('UT' | 'OT' | 'UNT' | 'ONT' | 'SVT' | 'RT') ',' NUMBER ';' ;

timerLoadStmt
    : 'LT' ',' NUMBER ';'
    | 'LMT' ',' NUMBER ';'
    | 'LW' ',' NAME ',' operand ',' NAME ';'
    ;

blockParamStmt : ('UB' | 'OB' | 'UNB' | 'ONB') ',' NAME ',' operand ',' NAME ';' ;

vksOutputStmt : ('=B' | ':B' | 'SB' | 'RB') ',' NUMBER ';' ;

bracketOpenStmt : ('U(' | 'O(') ';' ;
bracketCloseStmt : ')' ';' ;

negStmt : 'NEG' ';' ;
nopStmt : 'NOP' ';' ;

jumpStmt : ('SPA' | 'SPB') ',' NUMBER ';' ;

// Subprogram call -- calling into a STEP-type or PROBLEM-type block defined
// elsewhere. The called block's own definition syntax is out of scope here.
callStmt : 'UP' ',' ('PROBLEM' | 'STEP') ',' NAME ';' ;

// A data-set/operand number, or '*' meaning "use the data set named in the
// calling VS/KS block's own parameterization" (documented repeatedly in the
// source manual for the multiplex, timer-load and block-parameter commands).
operand : NUMBER | '*' ;

NUMBER  : [0-9]+ ;
NAME    : [A-Za-z][A-Za-z0-9_]* ;
COMMENT : '/*' .*? '*/' -> skip ;
WS      : [ \t]+ -> skip ;
EOL     : [\r\n]+ -> skip ;
