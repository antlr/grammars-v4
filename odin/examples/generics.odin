package main

Pair :: struct($T: typeid, $U: typeid) {
	first:  T,
	second: U,
}

max :: proc(a, b: $T) -> T {
	return a if a > b else b
}

Table :: struct($Key: typeid, $Value: typeid) {
	keys:   []Key,
	values: []Value,
}

main :: proc() {
	p := Pair(int, f32){first = 1, second = 2.0}
	m := max(3, 4)
}
