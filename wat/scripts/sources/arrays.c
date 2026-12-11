// Linear search and a running checksum exercise loads and loops.
int find_first(const int *values, int count, int needle) {
    for (int i = 0; i < count; ++i) {
        if (values[i] == needle) return i;
    }
    return -1;
}

int checksum(const unsigned char *bytes, int count) {
    unsigned sum = 0;
    for (int i = 0; i < count; ++i) sum = (sum * 33u) ^ bytes[i];
    return (int)sum;
}
