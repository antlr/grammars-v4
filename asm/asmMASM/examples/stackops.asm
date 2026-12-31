; ----------------------------------------------------------------------------
; stackops.asm
;
; Exercises PUSH/POP/PUSHF/POPF and CALL/RET.
; ----------------------------------------------------------------------------

                .model  flat

                .code
SAVEREGS:
                PUSH    AX
                PUSH    BX
                PUSHF
                CALL    DOWORK
                POPF
                POP     BX
                POP     AX
                RET

DOWORK:
                PUSH    CX
                MOV     CX, 5
                POP     CX
                RETN

                END
