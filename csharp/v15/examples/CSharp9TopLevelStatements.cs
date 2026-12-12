using System;
using System.Threading.Tasks;

int count = args.Length;
Console.WriteLine($"{count} arguments");
static int Twice(int x) => x * 2;
async Task<int> LaterAsync() { await Task.Yield(); return 1; }
var partial = 1;
var record = partial + Twice(2);
[Obsolete] void Old() { }
Console.WriteLine(record + await LaterAsync());
if (count > 0) return 1;
return 0;

record Point(int X, int Y);
partial class Program { }
public static class Helpers { }
delegate void Handler();
