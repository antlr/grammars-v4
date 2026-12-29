test "defer runs in reverse" {
    var x: i32 = 1;
    defer x += 1;
    errdefer x += 10;
    x += 100;
    _ = x;
}
