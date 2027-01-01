// vectors, ranges with step, and list comprehensions
points = [[0, 0], [1, 0], [1, 1], [0, 1]];
evens = [for (i = [0 : 2 : 10]) i];
squares = [for (i = [0 : 10]) if (i % 2 == 0) i * i];
flattened = [for (row = points) each row];
