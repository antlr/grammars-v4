// arrays_pointers.c
int sum_array(int values[], int count)
{
    int total = 0;
    for (int i = 0; i < count; i = i + 1) {
        total = total + values[i];
    }
    return total;
}

int deref(int *p)
{
    return *p;
}
