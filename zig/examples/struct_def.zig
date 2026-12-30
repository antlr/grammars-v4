const Point = struct {
    x: i32,
    y: i32,

    fn length(self: Point) f64 {
        return self.x + self.y;
    }
};

const p = Point{ .x = 1, .y = 2 };
