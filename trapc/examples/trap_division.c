// trap_division.c
// A TrapC-specific example: a trap block guards a division that may
// trigger the language's memory/runtime-safety checks.
int safe_divide(int a, int b)
{
    int result = a / b;
    trap
    {
        return -1;
    }
    return result;
}
