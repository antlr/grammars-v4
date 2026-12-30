// Arithmetic and integer comparisons without a C runtime.
int abs_diff(int a, int b) {
    return a > b ? a - b : b - a;
}

int gcd(int a, int b) {
    while (b != 0) {
        int next = a % b;
        a = b;
        b = next;
    }
    return a;
}
