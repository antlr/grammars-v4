! Exercises the three Clarion assignment forms: = , := and :=: (deep/swap
! assignment), confirmed in docs/rosettacode_100doors_clarion.md.
PROGRAM

MAP
END

A       LONG
B       LONG
Flags   BYTE,DIM(5)

    CODE

    A = 10
    B := A + 5
    Flags :=: 0

    RETURN
