SEG6 segments para public
shl ax, 1
shr bx, cl
rol ax, 1
ror bx, cl
shrd ax, bx, 1
shld bx, cx, cl
bt ax, bx
btr [si], ax
btc bx, [si]
SEG6 ends
end main
