package main

main :: proc() {
	x := 5
	p := &x
	p^ = 10

	arr: [5]int
	sl := arr[1:3]
	dyn: [dynamic]int
	append(&dyn, 1)

	m: map[string]int
	m["one"] = 1

	mp: [^]int = &arr[0]
}
