fn findIndex(items: []const i32, target: i32) ?usize {
    var i: usize = 0;
    while (i < items.len) : (i += 1) {
        if (items[i] == target) {
            return i;
        }
    }
    return null;
}

fn useOptional(items: []const i32) void {
    if (findIndex(items, 5)) |idx| {
        _ = idx;
    } else {
        return;
    }
}
