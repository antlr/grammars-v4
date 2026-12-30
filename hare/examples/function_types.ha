export type callback = fn(x: int, y: int) int;

export fn apply(f: callback, a: int, b: int) int = {
	return f(a, b);
};

fn add(x: int, y: int) int = {
	return x + y;
};

export fn with_default(x: int = 10) int = {
	return x;
};

export fn variadic(prefix: str, rest: int...) void = void;

export fn main() void = {
	let r = apply(&add, 1, 2);
	let d = with_default();
};
