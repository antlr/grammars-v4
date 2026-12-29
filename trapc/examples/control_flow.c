// control_flow.c
int classify(int x)
{
    if (x < 0) {
        return -1;
    } else if (x == 0) {
        return 0;
    } else {
        return 1;
    }
}

int sum_to(int n)
{
    int total = 0;
    int i = 0;
    while (i <= n) {
        total = total + i;
        i = i + 1;
    }
    return total;
}
