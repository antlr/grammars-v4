package main

main :: proc() {
	a := 0b1010
	b := 0o17
	c := 0x1F
	d := 1_000_000
	e := 3.14
	f := 2.5e10
	g := 4i

	x: int = cast(int)3.9
	y := transmute(u32)f
	z := auto_cast 5

	ok := true
	val := 10 if ok else -1
	m := val > 0 ? val : 0

	opt: Maybe(int)
	v := opt.? or_else 0
}
