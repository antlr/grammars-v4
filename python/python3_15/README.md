# Python 3.15.3 Grammar

### About files:

- PythonParser.g4 is the ANTLR4 parser grammar that is based on the official [Python PEG grammar](https://docs.python.org/3.15/reference/grammar.html)
- PythonLexerBase class
    - handles Python indentation
    - creates an ENCODING token
    - tokenizes f-string, t-string literals
- Example files from: [Python 3.15 Standard Lib](https://github.com/python/cpython/tree/3.15/Lib)<br/><br/>

### Recent changes:

- updated the parser grammar for Python 3.15.3
- added the `lazy` soft keyword
- added Dart, Go, Swift and C++ ports
- replaced the `if_expression` rule with a labeled alternative in the `expression` rule
- replaced left recursion with iterative forms in six operator rules: `bitwise_or`, `bitwise_xor`, `bitwise_and`, `shift_expr`, `sum`, and `term`
- refactored the `kwargs` parser rule to eliminate overlapping argument sequences by splitting at the first `**` argument and introduced a dedicated `double_starred_argument` rule for consistent parse tree processing
- removed the check for inconsistent use of tabs and spaces in indentation in PythonLexerBase class


### Related link:
[ANTLR4-parser-for-Python-3.15](https://github.com/RobEin/ANTLR4-parser-for-Python-3.15.3)

## Reference
* [pldb](http://pldb.io/concepts/python)
