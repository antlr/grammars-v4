package main

Color :: enum {
	Red,
	Green,
	Blue,
}

Vector2 :: struct {
	x: f32,
	y: f32,
}

Entity :: struct {
	using pos: Vector2,
	color:     Color,
	tag:       string "entity_tag",
}

main :: proc() {
	e := Entity{pos = Vector2{x = 1.0, y = 2.0}, color = .Red}
	c := Color.Green
}
