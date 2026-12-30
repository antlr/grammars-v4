int _fltused = 1;

double average(double a, double b, double c) {
    return (a + b + c) / 3.0;
}

int main(void) {
    double r = average(1.5, 2.5, 3.5);
    return (int) r;
}
