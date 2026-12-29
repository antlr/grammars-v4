extern int helper(int x);
int caller(int x) { return helper(x) + 1; }
int loopsum(int n) {
    int s = 0;
    for (int i = 0; i < n; i++) s += i;
    return s;
}
