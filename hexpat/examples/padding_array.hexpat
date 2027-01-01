#pragma description Padding and array test

struct Record {
    u32 id;
    padding[4];
    char name[16];
    u8 values[8];
};

Record records[4] @ 0x10;
