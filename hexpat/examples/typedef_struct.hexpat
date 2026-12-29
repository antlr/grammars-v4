#pragma description Using and typedef test

using u1 = u8;
using u2 = u16;
using u4 = u32;

struct Vector3 {
    float x;
    float y;
    float z;
};

struct Transform {
    Vector3 position;
    Vector3 scale;
    u4 flags;
};

Transform transform @ 0x00;
