using System;
using System.Collections.Generic;
using System.Linq;

namespace Examples.Linq
{
    public class Product
    {
        public string Name { get; set; }
        public decimal Price { get; set; }
        public string Category { get; set; }
    }

    public class LinqAndLambdas
    {
        public IEnumerable<string> GetExpensiveNames(List<Product> products, decimal threshold)
        {
            var query = from p in products
                        where p.Price > threshold
                        orderby p.Name descending
                        group p by p.Category into g
                        select g;

            var names = products
                .Where(p => p.Price > threshold)
                .OrderBy(p => p.Name)
                .Select(p => p.Name);

            Func<int, int, int> add = (a, b) => a + b;
            Func<int, int> square = x => x * x;

            Action<string> log = message => Console.WriteLine(message);
            log($"Found {names.Count()} expensive products above {threshold}");

            return names;
        }

        public int Sum(IEnumerable<int> values)
        {
            return values.Aggregate(0, (acc, v) => acc + v);
        }
    }
}
