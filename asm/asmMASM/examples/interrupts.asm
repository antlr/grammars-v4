; ----------------------------------------------------------------------------
; interrupts.asm
;
; Exercises INT/IRET, IN/OUT, and registers AH/AL/BH/BL/CH/CL/DH/DL.
; ----------------------------------------------------------------------------

                .model  flat

                .code
PRINTCHAR:
                MOV     AH, 2
                MOV     DL, 41H
                INT     21H
                IRET

READPORT:
                MOV     AL, 0
                IN      AL, 60H
                OUT     61H, AL
                MOV     BH, AH
                MOV     BL, AL
                MOV     CH, DH
                MOV     CL, DL
                RET

                END
