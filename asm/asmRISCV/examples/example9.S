.file example9
.align 2
.equ BUFSIZE, 128
.section .data
count:
    .word 1, 2, 3
flags:
    .half 1, 2
big:
    .dword 100
zeros:
    .zero 16
pad:
    .space 8
.section .bss
buffer:
    .skip 64
.text
.globl datamain
datamain:
    li   t0, BUFSIZE
    ret
