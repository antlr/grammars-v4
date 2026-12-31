; ----------------------------------------------------------------------------
; directives.asm
;
; Exercises ORG, EQU, DB, DW, DM, DS, PUBLIC, EXTERN.
; ----------------------------------------------------------------------------

MAXLEN          EQU     80
BASEADDR        EQU     100H

                PUBLIC  MYFUNC
                EXTERN  PRINTF

                ORG     100H

BUFFER          DB      ?, ?, ?, ?
TABLE           DW      1, 2, 3, 4
WORKAREA        DM      ?, ?, ?
SCRATCH         DS      20

MYFUNC:
                MOV     CX, MAXLEN
                MOV     AX, BASEADDR
                RET

                END
