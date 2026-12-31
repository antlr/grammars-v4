; ----------------------------------------------------------------------------
; segments.asm
;
; Demonstrates explicit SEGMENT/ENDS blocks, GROUP, and ASSUME.
; ----------------------------------------------------------------------------

STACKSEG        SEGMENT PARA
                DW      ?, ?, ?, ?
STACKSEG        ENDS

DATASEG         SEGMENT PARA
VALUE1          DW      1234H
VALUE2          DW      5678H
RESULT          DW      ?
DATASEG         ENDS

PGROUP          GROUP   DATASEG, STACKSEG

PROGRAM         SEGMENT PARA
                ASSUME  CS:PROGRAM, SS:STACKSEG, ES:DATASEG
START:
                MOV     AX, VALUE1
                ADD     AX, VALUE2
                MOV     RESULT, AX
                RET
PROGRAM         ENDS

                END     START
