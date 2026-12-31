"""Example 8: various import forms, dotted names, package-style imports."""

import os
import sys, time
import os.path
import xml.dom.minidom as minidom
from os import path
from os import path, getcwd
from os.path import join, exists, isdir
from os.path import (join, exists, isdir)
from . import sibling_module
from .. import parent_module
from .relative import helper
from __future__ import division
from __future__ import print_function, with_statement


def describe_module(name):
    return 'module: %s' % name


def main():
    print describe_module(os.__name__)
    print describe_module(sys.__name__)
    print time.time() > 0
    print path.join('a', 'b')
    print getcwd() is not None
    print join('x', 'y')
    print exists('.')
    print isdir('.')
    print minidom.__name__
    print describe_module(sibling_module.__name__)
    print describe_module(parent_module.__name__)
    print describe_module(helper.__name__)


if __name__ == '__main__':
    main()
