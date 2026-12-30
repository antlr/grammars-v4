using System;
using System.Collections.Generic;
using System.Text;

class Expressions
{
    record Person(string Name, int Age);

    void M(int[] a, Person p, string? s, List<int>? list, bool b)
    {
        int[] empty = [];
        List<int> all = [1, .. a, 2];
        int[] sized = [with(capacity: 4), 1, 2];
        int[] pick = b ? [1] : [2, 3];
        var element = list?[0];
        StringBuilder sb = new();
        Person older = p with { Age = p.Age + 1 };
        var text = p switch { { Age: > 18 } => "adult", _ => "minor" } + "!";
        Span<int> slice = a[1..^1];
        Range r = ..;
        var tail = a[^1];
        var length = s!.Length + list!.Count;
        list ??= new List<int>();
        Func<int, int> twice = static x => x * 2;
        Func<int> answer = static () => 42;
        var max = int.MaxValue;
        (int first, var second) = (1, 2);
        int.TryParse("1", out var parsed);
        int.TryParse("2", out int other);
        object o = (Person)null!;
    }
}
