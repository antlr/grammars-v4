typedef struct { int x; int y; double z; } Point;
Point origin = {0, 0, 0.0};
Point make(int x, int y) { Point p; p.x = x; p.y = y; p.z = 0.0; return p; }
