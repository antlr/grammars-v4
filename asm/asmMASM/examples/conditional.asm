; ----------------------------------------------------------------------------
; conditional.asm
;
; Exercises IF/ENDIF conditional assembly directives and label type
; declarations.
; ----------------------------------------------------------------------------

DEBUG           EQU     1

                IF      DEBUG
LOGMSG          DB      'debug build', 0
                ENDIF

ENTRYPT         LABEL   DWORD

MAIN:
                MOV     AX, 0
                CMP     AX, 0
                JE      DONE
                JMP     MAIN
DONE:
                RET

                END     MAIN
