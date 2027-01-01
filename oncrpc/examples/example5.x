const BUFSIZE = 1024;

struct Buffer {
    opaque fixedData[16];
    opaque varData<BUFSIZE>;
    int *nextPtr;
};

program BUFSVC {
    version BUFVERS {
        Buffer getBuffer(void) = 1;
    } = 1;
} = 200003;
