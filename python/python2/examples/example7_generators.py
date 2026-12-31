"""Example 7: generators, yield, global statement, nested scopes."""

_counter = 0


def next_id():
    global _counter
    _counter += 1
    return _counter


def fibonacci(limit):
    a, b = 0, 1
    count = 0
    while count < limit:
        yield a
        a, b = b, a + b
        count += 1


def countdown(n):
    while n > 0:
        yield n
        n -= 1
    yield 0


class Buffer(object):
    def __init__(self):
        self.items = []

    def producer(self, values):
        for v in values:
            self.items.append(v)
            yield v

    def __iter__(self):
        for item in self.items:
            yield item


def main():
    print next_id()
    print next_id()
    print next_id()

    for value in fibonacci(10):
        print value,
    print

    for value in countdown(5):
        print value,
    print

    buf = Buffer()
    gen = buf.producer([1, 2, 3])
    collected = list(gen)
    print collected

    for item in buf:
        print item,
    print

    total = sum(x for x in fibonacci(8))
    print total


if __name__ == '__main__':
    main()
