// trap_array_access.c
int get_element(int values[], int index)
{
    int v = values[index];
    trap
    {
        return 0;
    }
    return v;
}

int main()
{
    int data[3];
    data[0] = 10;
    data[1] = 20;
    data[2] = 30;
    int result = get_element(data, 5);
    trap
    {
        return 1;
    }
    return result;
}
