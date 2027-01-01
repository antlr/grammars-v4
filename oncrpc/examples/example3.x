enum Color {
    RED = 0,
    GREEN = 1,
    BLUE = 2
};

struct Point {
    int x;
    int y;
    Color shade;
};

program DRAWING {
    version DRAWVERS {
        void drawPoint(Point) = 1;
    } = 1;
} = 200001;
