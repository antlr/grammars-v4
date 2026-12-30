enum Color { RED, GREEN, BLUE };
union U { int i; float f; };
typedef struct { int a; double b; } Pair;
enum Color pick(int x) { return (enum Color)x; }
