int strlen_manual(const char *s) {
    int n = 0;
    while (s[n] != '\0') n++;
    return n;
}

int main(void) {
    const char *msg = "Hello, PE world!";
    return strlen_manual(msg);
}
