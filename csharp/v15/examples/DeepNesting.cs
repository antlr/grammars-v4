// Deeply nested expressions. Each one parses in linear time; a grammar change that makes
// prediction exponential in the nesting depth shows up here as a test that does not finish.
class DeepNesting
{
    object M(int a, int b, int c, int d, object x)
    {
        var e1 = ((((((((((a * 1) + b) * 1) + c) * 1) + d) * 1) + a) * 1) + b) * 1;
        var e2 = ((((((((((a))))))))));
        var e3 = ((((((((((a, b), c), d), a), b), c), d), a), b), c);
        var e4 = (object)(object)(object)(object)(object)(object)(object)(object)x;
        System.Func<int, System.Func<int, System.Func<int, System.Func<int, int>>>> e5 = p => q => r => s => p + q + r + s;
        var e6 = x is ((((((((((1))))))))));
        var e7 = x is (((((((((not 1)))))))));
        var e8 = a < b ? c < d ? a < c ? b < d ? 1 : 2 : 3 : 4 : 5;
        var e9 = x switch { 1 => a switch { 2 => b switch { 3 => c switch { _ => 1 }, _ => 2 }, _ => 3 }, _ => 4 };
        int[][][][] e10 = [[[[1]]]];
        return e1;
    }
}
