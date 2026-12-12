// After 'as T', '<' starts type arguments.
class C
{
    void M(object x, int a, int b)
    {
        var e = x as A < b;
    }
}
