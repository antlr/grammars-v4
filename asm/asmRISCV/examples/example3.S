.text
.globl branchtest
branchtest:
    beq   a0, a1, equal
    bne   a0, a1, notequal
    blt   a0, a1, less
    bge   a0, a1, greaterequal
    bltu  a0, a1, lessu
    bgeu  a0, a1, greaterequalu
    beqz  a0, iszero
    bnez  a0, notzero
    bltz  a0, isneg
equal:
notequal:
less:
greaterequal:
lessu:
greaterequalu:
iszero:
notzero:
isneg:
    ret
