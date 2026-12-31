; example2.asm - data definitions and directives
	org 0x8000

bufsize: equ 16
count:	equ 5

msgs:
	db 'Hello, Z80!'
	db "Another string"
	dw 0x1234, 0x5678
	defb 1, 2, 3, 4
	defw 0xaa55
	ds 10

	end
