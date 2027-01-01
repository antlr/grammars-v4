fn max(comptime T: type, a: T, b: T) T {
    return if (a > b) a else b;
}

const result = comptime max(i32, 3, 7);

fn fill(comptime n: usize) [n]u8 {
    var arr: [n]u8 = undefined;
    comptime var i = 0;
    while (i < n) : (i += 1) {
        arr[i] = 0;
    }
    return arr;
}
