namespace Samples.Records
{
    public record Person(string First, string Last)
    {
        public required int Age { get; init; }
    }
    public abstract record Shape;
    public sealed record class Circle(double Radius) : Shape;
    public readonly record struct Point(int X, int Y);
    public record Generic<T>(T Value) where T : notnull;
    file sealed class Hidden { }
    class Uses
    {
        record Nested(int A);
        Person Make() => new Person("a", "b") { Age = 1 };
        int record = 0;
        int Read() => record;
    }
}
