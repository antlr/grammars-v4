const VERSION = 1;

typedef unsigned int uint32;

enum Direction {
    NORTH = 0,
    SOUTH = 1,
    EAST = 2,
    WEST = 3
};

struct Vector3 {
    uint32 x;
    uint32 y;
    uint32 z;
};
