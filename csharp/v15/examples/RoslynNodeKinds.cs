// Shapes that read the same tokens as another construct, each parsed as Roslyn parses it.
// RoslynNodeKinds.cs.tree holds the expected tree, so every target checks the node kinds.
using System.Collections.Generic;

class NodeKinds
{
    static void Deconstruction(Dictionary<string, int> map, (int, int) pair)
    {
        var (a, b) = pair;              // declaration expression, not an assignment to a call of var
        var ((c, d), e) = (pair, 1);
        (var f, int g) = pair;          // tuple of declarations
        (a, b) = pair;                  // assignment to a tuple
        foreach (var (key, value) in map) { }
    }

    static int Tuples(int a, int b)
    {
        var t = (F(a, b), 1);           // a call, not a declaration of b with the type F(a, ...)
        var u = (1, F(a, b));
        var v = (x: F(a, b), y: 2);
        (int c, var d) = (a, b);        // declarations
        return t.Item1 + u.Item2 + v.x + c + d;
    }

    static string Patterns(string k, object o) =>
        k switch
        {
            nameof(Tuples) => "constant",   // nameof(x) is a constant, not a recursive pattern of a type named nameof
            nameof(Patterns) or nameof(Deconstruction) => "constant",
            _ when o is not nameof(Tuples) => "other",
            _ => "none",
        };

    static void Creation(Point p, Size s)
    {
        Point a = new(p.X, s.Width) { Y = 1 };  // target-typed new with two arguments, not the tuple type (p.X, s.Width)
        Point b = new(p.X, s.Width);
        var c = new (int, int)[2];               // array of a tuple type
        var d = new (int, string)?[2];
    }

    static void Arguments(int a, int b)
    {
        Out(out Slot(a, b));            // a call of a method that returns by reference, not a declaration of (a, b)
        Out(out var c);                 // declarations
        Out(out int d);
    }

    static int s_slot;
    static ref int Slot(int a, int b) => ref s_slot;
    static void Out(out int x) => x = 0;
    static int F(int a, int b) => a + b;
}

class Point { public int X; public int Y; public Point() { } public Point(int x, int y) { X = x; Y = y; } }
class Size { public int Width; }
