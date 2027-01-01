.text
.globl jumptest
jumptest:
    jal   ra, target
    j     skip
target:
    jalr  ra, 0(ra)
skip:
    ret
