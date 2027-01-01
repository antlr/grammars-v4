"""Example 6: with-statement, context managers, multiple context managers."""

from __future__ import with_statement
import contextlib


class ManagedResource(object):
    def __init__(self, name):
        self.name = name
        self.open = False

    def __enter__(self):
        self.open = True
        print 'opening', self.name
        return self

    def __exit__(self, exc_type, exc_value, traceback):
        self.open = False
        print 'closing', self.name
        return False

    def use(self):
        print 'using', self.name


@contextlib.contextmanager
def timer_context(label):
    print 'start', label
    yield label
    print 'end', label


def main():
    with ManagedResource('db') as res:
        res.use()

    with ManagedResource('file1') as f1, ManagedResource('file2') as f2:
        f1.use()
        f2.use()

    with timer_context('block') as label:
        print 'inside', label

    try:
        with ManagedResource('broken') as res2:
            res2.use()
            raise RuntimeError('boom')
    except RuntimeError as e:
        print 'caught', e


if __name__ == '__main__':
    main()
