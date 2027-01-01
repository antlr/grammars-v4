#pragma description Attributes test

struct Entry {
    u32 offset [[comment("file offset"), format("format_offset")]];
    u16 length [[name("Length")]];
    char data[length] [[color("FF0000")]];
};

Entry entry @ 0x00;
