#pragma description Enum and bitfield test

enum Color : u8 {
    Red = 0,
    Green = 1,
    Blue = 2
};

bitfield Flags {
    readOnly : 1;
    hidden : 1;
    padding : 6;
};

struct Header {
    Color color;
    Flags flags;
};

Header header @ 0x00;
