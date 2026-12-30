! Exercises arithmetic, relational, logical and string-concatenation
! expressions, array indexing and function calls.
PROGRAM

MAP
END

A       LONG
B       LONG
C       LONG
Flag    BYTE
Msg     CSTRING(80)
Nums    LONG,DIM(3)

    CODE

    A = 2
    B = 3
    C = (A + B) * 2 - 1 / 2
    Flag = (A < B) AND NOT (B > 10) OR (C = 9)
    Nums[1] = A
    Nums[2] = B
    Nums[3] = Nums[1] + Nums[2]
    Msg = 'Sum is ' & FORMAT(Nums[3], @N4)

    RETURN
