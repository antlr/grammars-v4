use fmt;
use io;

export type point = struct {
	x: int,
	y: int,
};

export type shape = (point | f64 | void);

export type color = enum u8 {
	RED = 0,
	GREEN,
	BLUE,
};

export type intptr = nullable *int;

def MAX: int = 100;

export fn area(s: shape) f64 = {
	match (s) {
	case let p: point => yield (p.x * p.y): f64;
	case let r: f64 => yield r * r;
	case void => yield 0.0;
	};
};

export fn classify(x: int) str = {
	switch (x) {
	case 0 => yield "zero";
	case 1, 2, 3 => yield "small";
	case => yield "large";
	};
};

export fn main() void = {
	let p = point { x = 1, y = 2 };
	let sh: shape = p;
	fmt::printfln("area = {}", area(sh))!;

	let arr: []int = [1, 2, 3, 4, 5];
	let sl = arr[1..3];

	let i = 0;
	for (i < 10) {
		i += 1;
	};

	let f = &area;
	defer fmt::println("done")!;

	const result = match (io::open("/tmp/x")) {
	case let f: io::file => yield true;
	case => yield false;
	};
};
