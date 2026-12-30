SEG4 segments para public
add ax, bx
sub ax, 5
adc [si], cx
xor ax, bx
or ax, 1
jmp label1
jz label1
jnz label1
SEG4 ends
end main
