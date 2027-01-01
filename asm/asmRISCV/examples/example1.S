.text
.globl main
main:
    add   a0, a1, a2     # a0 = a1 + a2
    sub   a0, a1, a2
    and   a0, a1, a2
    or    a0, a1, a2
    xor   a0, a1, a2
    sll   a0, a1, a2
    srl   a0, a1, a2
    sra   a0, a1, a2
    mul   a0, a1, a2
    div   a0, a1, a2
    rem   a0, a1, a2
    ret
