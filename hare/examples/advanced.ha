use fmt;

export type reader = fn(buf: []u8) (size | io::EOF);

export type myerror = !void;

export type pair = (int, str);

@init fn setup() void = {
	fmt::println("init")!;
};

@test fn test_add() void = {
	assert(1 + 1 == 2);
};

export fn variadic_sum(args: int...) int = {
	let total = 0;
	for (let a .. args) {
		total += a;
	};
	return total;
};

export fn do_stuff() void = {
	let arr: []int = alloc([1, 2, 3]);
	defer free(arr);

	static append(arr, 4);
	insert(arr[0], 0);
	delete(arr[0]);

	let p = &arr[0];
	*p = 5;

	let x = 5i64;
	let y = 3.14f64;
	let b = true;
	let n: nullable *int = null;

	if (n is null) {
		return;
	};

	let np = n as *int;

	let sz = size(int);
	let al = align(int);
	let ln = len(arr);

	let t: (int, str) = (1, "one");
};
