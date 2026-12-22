export type intp = *int;
export type nullp = nullable *int;

export fn main() void = {
	let x = 5;
	let p = &x;
	*p = 10;

	let np: nullable *int = null;
	if (np != null) {
		let q = np as *int;
		*q = 1;
	};

	let sz = size(*int);
	let al = align(*int);
	let o = offset(x);
};
