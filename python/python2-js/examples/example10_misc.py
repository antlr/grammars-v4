"""Example 10: slicing, del, pass, backtick repr, ellipsis, control flow."""


class Matrix(object):
    def __init__(self, rows):
        self.rows = rows

    def __getitem__(self, key):
        if isinstance(key, tuple):
            row, col = key
            return self.rows[row][col]
        return self.rows[key]

    def __setitem__(self, key, value):
        self.rows[key] = value

    def __delitem__(self, key):
        del self.rows[key]


def classify(n):
    if n < 0:
        return 'negative'
    elif n == 0:
        return 'zero'
    else:
        return 'positive'


def find_first_even(values):
    for v in values:
        if v % 2 != 0:
            continue
        return v
    return None


def loop_with_break(limit):
    i = 0
    result = []
    while True:
        if i >= limit:
            break
        result.append(i)
        i += 1
    return result


def main():
    data = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
    print data[2:5]
    print data[:3]
    print data[3:]
    print data[::2]
    print data[::-1]

    m = Matrix([[1, 2], [3, 4]])
    print m[0, 1]
    m[1] = [9, 9]
    print m[1]
    del m[0]
    print len(m.rows)

    value = 42
    print `value`

    def placeholder():
        ...

    pass

    for n in [-1, 0, 1]:
        print classify(n)

    print find_first_even([1, 3, 5, 6, 7])
    print loop_with_break(5)

    x = y = z = 0
    x, y, z = 1, 2, 3
    print x, y, z

    a = b = [1, 2, 3]
    a[0] = 100
    print b[0]


if __name__ == '__main__':
    main()
