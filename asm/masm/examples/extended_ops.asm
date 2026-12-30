SEG5 segments para public
movzx ax, bl
bsf ax, bx
bsr bx, ax
lea ax, [si]
les bx, [si+5]
xadd ax, bx
cmpxchg bx, ax
SEG5 ends
end main
