// A format in an interpolation ends at the first '}'.
class C
{
    void M(object x, int a, int b)
    {
        var s = $"{a:x}}";
    }
}
