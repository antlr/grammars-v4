int chase(int **pp) {
    return **pp;
}

int main(void) {
    int value = 99;
    int *p = &value;
    int **pp = &p;
    return chase(pp);
}
