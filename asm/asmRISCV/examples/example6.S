.text
.globl utest
utest:
    lui   t0, 1
    auipc t0, 1
    la    a0, message
    li    a1, 42
    mv    a2, a1
    nop
    ret
.section .rodata
message:
    .string "HelloWorld."
