; example3.asm - control flow, stack and bit operations
	org 0x9000

start:
	ld a, 0x01
	cp 0x01
	jp z, done
	jr nz, start
	call sub1
	push af
	push bc
	pop bc
	pop af
	rlca
	rla
	rrca
	rra
	rl b
	rr c
	sla d
	sra e
	bit 0, h
	res 1, l
	set 2, (hl)
	ret

sub1:
	nop
	ret

done:
	halt
