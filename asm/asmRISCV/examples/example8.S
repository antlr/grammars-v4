.text
.globl csrtest
csrtest:
    csrr    t0, mstatus
    csrrw   t0, mstatus, t1
    csrrs   t0, mie, t1
    csrrc   t0, mip, t1
    csrrwi  t0, mscratch, 1
    csrrsi  t0, mscratch, 2
    csrrci  t0, mscratch, 3
    ret
