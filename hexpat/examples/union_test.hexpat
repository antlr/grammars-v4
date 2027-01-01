#pragma description Union test

union Value {
    u32 asInt;
    float asFloat;
    u8 bytes[4];
};

struct Container {
    Value value;
    u32 tag;
};

Container container @ 0x00;
