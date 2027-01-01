const Color = enum {
    red,
    green,
    blue,
};

const Value = union(enum) {
    int: i32,
    float: f64,
    none: void,
};

fn describe(c: Color) void {
    switch (c) {
        .red => {},
        .green => {},
        .blue => {},
    }
}
