; ----------------------------------------------------------------------------
; arithmetic.asm
;
; Exercises ADD/SUB/ADC/SBB/MUL/IMUL/DIV/IDIV/AND/OR/XOR/NOT/NEG/CMP/TEST.
; ----------------------------------------------------------------------------

                .model  flat

                .code
CALC:
                MOV     AX, 10H
                MOV     BX, 2H
                ADD     AX, BX
                SUB     AX, BX
                ADC     AX, BX
                SBB     AX, BX
                MUL     BX
                IMUL    BX
                DIV     BX
                IDIV    BX
                AND     AX, BX
                OR      AX, BX
                XOR     AX, BX
                NEG     AX
                CMP     AX, BX
                TEST    AX, BX
                RET

                END
