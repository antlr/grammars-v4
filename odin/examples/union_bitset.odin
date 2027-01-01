package main

Value :: union {
	int,
	f32,
	string,
}

Direction :: enum {
	North,
	South,
	East,
	West,
}

Directions :: bit_set[Direction]

main :: proc() {
	v: Value = 42
	d: Directions = {.North, .East}

	switch x in v {
	case int:
		x = x + 1
	case f32:
		x = x * 2
	case:
	}
}
