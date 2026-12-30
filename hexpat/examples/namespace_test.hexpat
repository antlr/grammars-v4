#pragma description Namespace test

namespace outer {
    namespace inner {
        struct Point {
            s32 x;
            s32 y;
        };
    }
}

outer::inner::Point point @ 0x00;
