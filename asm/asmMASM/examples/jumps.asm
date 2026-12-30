; ----------------------------------------------------------------------------
; jumps.asm
;
; Exercises the various conditional and unconditional jump opcodes, plus
; LOOP variants.
; ----------------------------------------------------------------------------

                .model  flat

                .code
TOP:
                MOV     CX, 10
LOOPTOP:
                CMP     CX, 0
                JZ      ENDLOOP
                JNZ     CONTINUE
CONTINUE:
                DEC     CX
                LOOP    LOOPTOP
                JMP     TOP
ENDLOOP:
                JA      ENDLOOP
                JBE     ENDLOOP
                JG      ENDLOOP
                JLE     ENDLOOP
                JC      ENDLOOP
                JNC     ENDLOOP
                RET

                END
