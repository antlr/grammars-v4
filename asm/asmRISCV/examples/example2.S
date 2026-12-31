.text
.globl loadstore
loadstore:
    lb    t0, 0(a0)
    lh    t0, 2(a0)
    lw    t0, 4(a0)
    ld    t0, 8(a0)
    lbu   t1, 0(a0)
    lhu   t1, 2(a0)
    lwu   t1, 4(a0)
    sb    t0, 0(a1)
    sh    t0, 2(a1)
    sw    t0, 4(a1)
    sd    t0, 8(a1)
    ret
