; ----------------------------------------------------------------------------
; stringops.asm
;
; Exercises REP-prefixed string instructions and zero-operand opcodes.
; ----------------------------------------------------------------------------

                .model  flat

                .code
COPYSTR:
                CLD
                REP     MOVSB
                REPE    CMPSB
                REPNE   SCASB
                LODSB
                STOSB
                XLAT
                NOP
                RET

                END
