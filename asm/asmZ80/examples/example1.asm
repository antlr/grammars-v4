; example1.asm - basic Z80 load and arithmetic instructions
	org 0x8000

start:
	ld a, 5
	ld b, 10
	add a, b
	sub b
	and b
	or b
	xor a
	inc a
	dec b
	ld hl, 0x4000
	ld (hl), a
	ld a, (hl)
	ld de, 0x1234
	ex de, hl
	djnz start
	ret
