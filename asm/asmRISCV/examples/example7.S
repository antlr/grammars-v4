.text
.globl ftest
ftest:
    flw      fa0, 0(a0)
    fsw      fa0, 0(a1)
    fadd.s   fa0, fa1, fa2
    fsub.s   fa0, fa1, fa2
    fmul.s   fa0, fa1, fa2
    fdiv.s   fa0, fa1, fa2
    fcvt.w.s t0, fa0
    fcvt.s.w fa0, t0
    fld      fa0, 0(a0)
    fsd      fa0, 0(a1)
    fadd.d   fa0, fa1, fa2
    ret
