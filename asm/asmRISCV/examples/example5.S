.text
.globl immtest
immtest:
    addi  t0, t0, 1
    andi  t0, t0, 15
    ori   t0, t0, 1
    xori  t0, t0, 1
    slti  t0, t0, 10
    sltiu t0, t0, 10
    slli  t0, t0, 2
    srli  t0, t0, 2
    srai  t0, t0, 2
    ret
