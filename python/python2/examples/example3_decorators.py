"""Example 3: decorators, closures, functools-style wrapping."""

import functools


def logged(func):
    @functools.wraps(func)
    def wrapper(*args, **kwargs):
        print 'calling', func.__name__
        result = func(*args, **kwargs)
        print 'done', func.__name__
        return result
    return wrapper


def repeat(times):
    def decorator(func):
        def wrapper(*args, **kwargs):
            results = []
            for i in xrange(times):
                results.append(func(*args, **kwargs))
            return results
        return wrapper
    return decorator


class Counter(object):
    def __init__(self):
        self.count = 0

    @property
    def value(self):
        return self.count

    @staticmethod
    def zero():
        return Counter()

    @classmethod
    def from_value(cls, value):
        c = cls()
        c.count = value
        return c


@logged
@repeat(3)
def greet(name):
    return 'hello, %s' % name


def main():
    print greet('world')
    c = Counter.from_value(5)
    print c.value
    zero = Counter.zero()
    print zero.value


if __name__ == '__main__':
    main()
