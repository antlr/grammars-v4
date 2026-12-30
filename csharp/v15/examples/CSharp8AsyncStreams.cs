using System;
using System.Collections.Generic;
using System.IO;
using System.Threading.Tasks;

class AsyncStreams
{
    async Task M(IAsyncEnumerable<int> numbers, Stream stream, Dictionary<string, int> map)
    {
        await foreach (var n in numbers) { }
        await using (stream) { }
        await using var other = new MemoryStream();
        using var reader = new StreamReader(other);
        foreach ((var key, var value) in map) { }
        foreach (var (k, v) in map) { }
        switch (key: 1, 2)
        {
            case (1, 2): break;
        }
        var shifted = 8 >>> 1;
        shifted >>>= 1;
        List<List<List<int>>> nested = new();
    }
}
