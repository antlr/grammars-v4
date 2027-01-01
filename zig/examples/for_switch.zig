fn classify(n: i32) []const u8 {
    return switch (n) {
        0 => "zero",
        1...9 => "small",
        else => "large",
    };
}

fn sum(items: []const i32) i32 {
    var total: i32 = 0;
    for (items) |item| {
        total += item;
    }
    return total;
}
