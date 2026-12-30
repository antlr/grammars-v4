# Dec. 19, 2026

- added Dart, Go, Swift and C++ ports
- removed the check for inconsistent use of tabs and spaces in indentation in PythonLexerBase class

# Aug. 08, 2026
- Added support for the `from __future__ import print_function` statement to tokenize "print" keyword as NAME rather than PRINT, allowing it to be parsed as a function call

# Sep. 05, 2024
- Line continuation for string literals (backslash followed by a newline) is no longer resolved.  
  (backslash+newline is no longer removed from string literals)
