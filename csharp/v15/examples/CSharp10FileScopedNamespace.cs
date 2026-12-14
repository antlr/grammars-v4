global using System;
global using static System.Math;
global using Pair = (int, int);
using unsafe Pointer = int*;
using Numbers = System.Collections.Generic.List<int>;

namespace Samples.FileScoped;

using System.Text;

class C
{
    Pair p = (1, 2);
    double Root(double x) => Sqrt(x);
}
