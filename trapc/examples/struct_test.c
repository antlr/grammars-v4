// struct_test.c
struct Point
{
    int x;
    int y;
};

int manhattan(struct Point p)
{
    return p.x + p.y;
}
