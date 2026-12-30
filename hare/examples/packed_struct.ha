export type packed_struct = struct @packed {
	a: u8,
	b: u32,
};

export fn main() void = {
	let v = packed_struct { a = 1, b = 2 };
};
