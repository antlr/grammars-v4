struct Point {
    int x;
    int y;
};

struct Point origin = {0, 0};

int manhattan(struct Point p) {
    int dx = p.x - origin.x;
    int dy = p.y - origin.y;
    return (dx < 0 ? -dx : dx) + (dy < 0 ? -dy : dy);
}

int main(void) {
    struct Point p = {3, 4};
    return manhattan(p);
}
