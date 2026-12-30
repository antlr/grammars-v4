export fn main() void = {
	let arr: []int = [1, 2, 3, 4, 5];
	let a = arr[1..3];
	let b = arr[..3];
	let c = arr[2..];
	arr[0..2] = [9, 8];

	static append(arr, 6);
	append(arr, 7, 8);
	insert(arr[0], 0);
	delete(arr[1..2]);
};
