// Interpolated strings: holes, alignment, format, escapes, nesting and (C# 11) newlines in holes.
class Interpolation
{
    string M(int a, int b, System.DateTime d, string s)
    {
        string x = $"{a,5:F2} {{literal}} {d:yyyy-MM-dd HH:mm} {(a > b ? a : b)}";
        string y = $@"c:\{s}\{{""quoted""}}";
        string z = @$"{a}";
        string n = $"{$"{a}"} {'}'} {"}"} {new { A = 1 }.A} {global::System.Math.PI}";
        string e = $"\u0041\x41\t{a}\e";
        string l = $"{a
            + b}";
        return x + y + z + n + e + l;
    }
}
