// Members and statements of C# 11 to 15 (static abstract members, checked and compound
// assignment operators, ref fields, partial members, field, unions, closed classes,
// function pointers, labeled break and continue, null-conditional assignment).
using System;
using System.Collections.Generic;
using System.Numerics;

public union Pet(Cat, Dog);
public record Cat(string Name);
public record Dog(string Name);
public closed class Shape { }
public sealed class Circle : Shape { }

public interface IAdd<T> where T : IAdd<T>
{
    static abstract T operator +(T a, T b);
    static virtual T Zero => default!;
    static int Count { get; set; }
    static void Reset() { }
}

public struct Num : IAdd<Num>
{
    public int Value;
    static Num IAdd<Num>.operator +(Num a, Num b) => a;
    public void operator +=(Num other) { Value += other.Value; }
    public void operator ++() { Value++; }
    public void operator checked ++() { Value++; }
    public static explicit operator checked int(Num n) => n.Value;
}

public ref struct Holder
{
    public ref int Field;
    public ref readonly int ReadOnlyField;
}

public partial class Parts
{
    public partial int Size { get; set; }
    public partial int Size { get => field; set => field = value; }
    public partial event EventHandler Changed;
    public partial event EventHandler Changed { add { } remove { } }
    public partial Parts(int x);
    public partial Parts(int x) { }
    public string Name { get; set => field = value.Trim(); }
    public required string Title { get; init; }
    public int this[int i] { get => i; }
}

public class C<T>
{
    [Obsolete<int>] void Generic() { }
    unsafe void Pointers(delegate*<int, int> f, delegate* unmanaged[Cdecl]<void> g, delegate* managed<ref int, void> h)
    {
        int* p = stackalloc int[3];
        int x = f(1);
    }
    void Statements(int[][] grid, C<T>? c, List<int>? list)
    {
        outer: foreach (var row in grid)
        {
            foreach (var cell in row)
            {
                if (cell == 0) continue outer;
                if (cell < 0) break outer;
            }
        }
        c?.Value = 1;
        c?.Value += 2;
        list?[0] = 3;
        var s = "text"u8;
        var r = """
            raw
            """u8;
        Span<int> numbers = [1, 2, 3];
        numbers[^1] = 4;
        Func<int, int> f = ref readonly int (int a) => throw null!;
        var e = "\e";
        object o = c is C<T> { Value: > 0 } x ? x : null!;
        checked { }
        var t = typeof(Dictionary<,>);
        var y = default(int);
        int? n = null;
        int?[] arr = [n];
        var lam = (ref int a, out int b) => { b = a; };
    }
    public int Value { get; set; }
}
