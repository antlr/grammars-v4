.text
.globl atomictest
atomictest:
    addw     t0, t1, t2
    subw     t0, t1, t2
    sllw     t0, t1, t2
    srlw     t0, t1, t2
    sraw     t0, t1, t2
    lr.w     t0, (a0)
    sc.w     t0, t1, (a0)
    amoadd.w  t0, t1, (a0)
    amoswap.w t0, t1, (a0)
    amoor.w   t0, t1, (a0)
    amoand.w  t0, t1, (a0)
    ret
