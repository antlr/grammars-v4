// 'ref' is not an element of a tuple literal.
class C
{
    void M(object x, int a, int b)
    {
        var t = (1, ref b);
    }
}
