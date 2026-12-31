CODESEG segments para public
MYPROC proc
call ax
call [si]
call 100
in al, 1
out 1, al
int 33
retn 4
ret MYPROC endp
CODESEG ends
end MYPROC
