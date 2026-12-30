#!/usr/bin/env python
# -*- coding: utf-8 -*-
"""Example 1: functions, default args, *args/**kwargs, nested functions."""


def add(a, b=10):
    return a + b


def make_adder(x):
    def adder(y):
        return x + y
    return adder


def collect(*args, **kwargs):
    total = 0
    for a in args:
        total += a
    for key in kwargs:
        print key, kwargs[key]
    return total


def main():
    print add(1, 2)
    print add(5)
    adder5 = make_adder(5)
    print adder5(3)
    print collect(1, 2, 3, foo=1, bar=2)
    values = range(10)
    for i in xrange(0, len(values), 2):
        print i, values[i]


if __name__ == '__main__':
    main()
