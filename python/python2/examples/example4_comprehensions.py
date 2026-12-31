"""Example 4: list/dict/set comprehensions, generator expressions, lambda."""


def main():
    squares = [x * x for x in xrange(10)]
    print squares

    evens = [x for x in xrange(20) if x % 2 == 0]
    print evens

    pairs = [(x, y) for x in xrange(3) for y in xrange(3) if x != y]
    print pairs

    square_map = {x: x * x for x in xrange(5)}
    print square_map

    unique = {x % 3 for x in xrange(10)}
    print unique

    gen = (x * 2 for x in xrange(5))
    print list(gen)
    print sum(x * 2 for x in xrange(5))

    add = lambda a, b: a + b
    print add(2, 3)

    key_func = lambda item: item[1]
    data = [('a', 3), ('b', 1), ('c', 2)]
    print sorted(data, key=key_func)

    nested = [[y for y in xrange(x)] for x in xrange(1, 5)]
    print nested

    old_style = [x for x in lambda: 1, lambda: 2]
    print len(old_style)


if __name__ == '__main__':
    main()
