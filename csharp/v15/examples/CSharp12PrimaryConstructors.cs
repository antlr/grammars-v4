using System;
namespace Samples.Primary
{
    class Base(int value) { protected int Value => value; }
    class Derived(int value, string name) : Base(value), IDisposable
    {
        public string Name { get; } = name;
        public void Dispose() { }
    }
    struct Size(int width, int height) { public int Area => width * height; }
    class Empty;
    struct EmptyStruct;
    interface IEmpty;
    partial class Split(int x);
    partial class Split { int X => x; }
}
