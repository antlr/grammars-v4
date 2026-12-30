using System;
using System.Collections.Generic;
using System.Linq;

static class Extensions
{
    extension<T>(IEnumerable<T> source) where T : notnull
    {
        public bool IsEmpty => !source.Any();
        public T First2() => source.First();
    }

    extension(ArgumentNullException)
    {
        public static void ThrowIfNullOrEmpty(string? value) { }
    }

    extension<T>(ref T value) where T : struct, allows ref struct
    {
    }
}

class Members<T> where T : class?, new()
{
    event EventHandler? Changed
    {
        add => Changed += value;
        remove => Changed -= value;
    }

    public static implicit operator Members<T>([System.Diagnostics.CodeAnalysis.NotNull] string text) => new();
    public static Members<T> operator checked +(Members<T> a, Members<T> b) => a;
    public static Members<T> operator +(Members<T> a, Members<T> b) => a;
    public static Members<T> operator >>>(Members<T> a, int b) => a;

    void Parameters(scoped ref int a, ref readonly int b, params ReadOnlySpan<object?> rest) { }
    void More(params object?[]? more) { }
    void Defaults(in int a = 1) { }

    void Lambdas()
    {
        var parse = [Obsolete] static int (string s) => int.Parse(s);
        var add = (int a, int b = 2) => a + b;
        var sum = (params int[] xs) => xs.Sum();
        var name = nameof(List<>.Count);
        scoped Span<int> span = stackalloc int[1];
    }

    void Where<U>() where U : default { }
}
