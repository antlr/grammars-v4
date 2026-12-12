using System;
using System.Collections.Generic;

class Patterns
{
    record Point(int X, int Y);

    static string Classify(object o, int n, int[] values, Point p) =>
        o switch
        {
            null => "null",
            int i when i > 100 => "big",
            int and (> 0 and < 10) => "small",
            not string and not int => "other",
            string { Length: 0 } => "empty",
            string { Length: > 3 and <= 10 } s => s,
            Point(0, 0) => "origin",
            Point { X: var x, Y: 1 } => x.ToString(),
            _ when values is [1, .. var rest, 9] => rest.Length.ToString(),
            _ when values is [] or [_] => "short",
            _ when p is { X: 1 } and var (a, b) => (a + b).ToString(),
            _ => n is 1 or 2 ? "few" : "many",
        };

    static void Statements(object o)
    {
        if (o is not null && o is string s && s.Length is > 0) { }
        if (o is int and) { }
        switch (o)
        {
            case int x when x > 0:
            case 1 | 2:
            case < 0 or > 10:
                break;
            case (int, int) pair:
                break;
            case IList<int> { Count: 2 } list:
                break;
        }
    }
}
