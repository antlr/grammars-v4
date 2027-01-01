int initialized_global = 42;
int uninitialized_global;

int main(void) {
    uninitialized_global = initialized_global * 2;
    return uninitialized_global;
}
