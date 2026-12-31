"""Example 9: string formatting, exec statement, print chevron, numeric literals."""

import sys


class Vector(object):
    def __init__(self, x, y):
        self.x = x
        self.y = y

    def __add__(self, other):
        return Vector(self.x + other.x, self.y + other.y)

    def __sub__(self, other):
        return Vector(self.x - other.x, self.y - other.y)

    def __mul__(self, scalar):
        return Vector(self.x * scalar, self.y * scalar)

    def __str__(self):
        return '(%r, %r)' % (self.x, self.y)

    def __repr__(self):
        return 'Vector%s' % str(self)

    def __len__(self):
        return 2

    def __getitem__(self, index):
        if index == 0:
            return self.x
        elif index == 1:
            return self.y
        raise IndexError('vector index out of range')


def main():
    name = 'world'
    greeting = 'hello, %s! you are %d years old, %.2f%% done' % (name, 30, 55.5)
    print greeting

    tmpl = u'unicode: %s, raw: %s' % (u'\u00e9', r'C:\new\path')
    print tmpl

    print >> sys.stderr, 'this goes to stderr'

    v1 = Vector(1, 2)
    v2 = Vector(3, 4)
    v3 = v1 + v2
    v4 = v3 - v1
    v5 = v1 * 2
    print v3
    print v4
    print v5
    print len(v1)
    print v1[0], v1[1]

    code = 'result = 2 ** 10'
    local_ns = {}
    exec code in local_ns
    print local_ns['result']

    big = 123456789012345L
    hexval = 0x1F
    octval = 0o17
    binval = 0b1010
    floatval = 3.14e10
    imagval = 2.5j
    print big, hexval, octval, binval, floatval, imagval

    division_result = 7 / 2
    true_division = 7.0 / 2
    print division_result, true_division


if __name__ == '__main__':
    main()
