using System;
using System.Collections.Generic;

namespace Examples.Generics
{
    public enum TrafficLight : byte
    {
        Red = 0,
        Yellow = 1,
        Green = 2
    }

    public interface IRepository<T> where T : class
    {
        T Find(int id);
        void Add(T item);
    }

    public struct Point3D
    {
        public double X;
        public double Y;
        public double Z;

        public Point3D(double x, double y, double z)
        {
            X = x;
            Y = y;
            Z = z;
        }

        public double Length => Math.Sqrt(X * X + Y * Y + Z * Z);

        public static Point3D operator +(Point3D a, Point3D b)
        {
            return new Point3D(a.X + b.X, a.Y + b.Y, a.Z + b.Z);
        }

        public override string ToString() => $"({X}, {Y}, {Z})";
    }

    public class InMemoryRepository<T> : IRepository<T> where T : class
    {
        private readonly Dictionary<int, T> items = new Dictionary<int, T>();
        private int nextId = 1;

        public T Find(int id)
        {
            T value;
            if (items.TryGetValue(id, out value))
            {
                return value;
            }
            return null;
        }

        public void Add(T item)
        {
            items[nextId++] = item;
        }
    }

    public static class ColorNames
    {
        public static string NameOf(TrafficLight light)
        {
            switch (light)
            {
                case TrafficLight.Red:
                    return nameof(TrafficLight.Red);
                case TrafficLight.Yellow:
                    return nameof(TrafficLight.Yellow);
                default:
                    return nameof(TrafficLight.Green);
            }
        }
    }
}
