const MyError = error{
    OutOfMemory,
    InvalidInput,
};

fn mayFail(x: i32) MyError!i32 {
    if (x < 0) {
        return MyError.InvalidInput;
    }
    return x * 2;
}

fn tryIt() !void {
    const v = try mayFail(5);
    const w = mayFail(-1) catch |err| {
        return err;
    };
    _ = v;
    _ = w;
}
