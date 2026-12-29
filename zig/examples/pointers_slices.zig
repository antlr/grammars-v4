fn increment(ptr: *i32) void {
    ptr.* += 1;
}

fn firstTwo(s: []const u8) []const u8 {
    return s[0..2];
}

const arr: [3]i32 = .{ 1, 2, 3 };
const slice: []const i32 = &arr;
