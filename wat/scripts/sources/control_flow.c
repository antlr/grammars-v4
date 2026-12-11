// Switch and nested branches produce structured WebAssembly control flow.
int classify(int value) {
    switch (value) {
        case 0: return 10;
        case 1: return 20;
        case 4: return 40;
        default: return value < 0 ? -1 : 99;
    }
}

int clamp(int value, int low, int high) {
    if (value < low) return low;
    if (value > high) return high;
    return value;
}
