SEG1 segments para public
push ax
push 5
push [si]
pop bx
inc cx
dec dx
neg ax
mul bx
div cx
imul dx
not ax
setz al
SEG1 ends
end main
