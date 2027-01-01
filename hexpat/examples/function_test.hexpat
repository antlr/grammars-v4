#pragma description Function test

fn add(s32 a, s32 b) {
    return a + b;
};

fn checkMagic(u32 magic) {
    if (magic == 0x12345678) {
        return true;
    }
    return false;
};

struct Data {
    u32 magic;
    u32 size;
};

Data data @ 0x00;
