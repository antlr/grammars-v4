package geometry

import "core:fmt"

Rect :: struct {
	w: f32,
	h: f32,
}

area :: proc(r: Rect) -> f32 {
	return r.w * r.h
}

divmod :: proc(a, b: int) -> (q: int, r: int) {
	q = a / b
	r = a % b
	return
}

print_area :: proc(r: Rect) {
	fmt.println(area(r))
}

main :: proc() {
	r := Rect{w = 2.0, h = 3.0}
	print_area(r)
	q, rem := divmod(10, 3)
}
