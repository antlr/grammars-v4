"""Example 5: try/except/finally, raising, custom exceptions, assert."""


class CustomError(Exception):
    def __init__(self, message, code=1):
        Exception.__init__(self, message)
        self.code = code

    def __str__(self):
        return 'CustomError(%s, code=%d)' % (self.message, self.code)


def risky(n):
    if n < 0:
        raise CustomError('negative value', code=2)
    if n == 0:
        raise ValueError('zero is not allowed')
    return 100 / n


def safe_divide(n):
    try:
        result = risky(n)
    except ValueError as e:
        print 'value error:', e
        result = None
    except CustomError, e:
        print 'custom error:', str(e)
        result = -1
    except (TypeError, ArithmeticError):
        print 'type or arithmetic error'
        result = 0
    else:
        print 'no exception raised'
    finally:
        print 'attempted division for', n
    return result


def main():
    print safe_divide(5)
    print safe_divide(0)
    print safe_divide(-1)

    assert 1 + 1 == 2, 'math is broken'

    try:
        assert False, 'this should fail'
    except AssertionError as e:
        print 'caught assertion:', e

    try:
        try:
            raise KeyError('inner')
        finally:
            print 'inner finally'
    except KeyError:
        print 'outer caught key error'


if __name__ == '__main__':
    main()
