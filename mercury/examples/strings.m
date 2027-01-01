/* Block comment describing this module.
   Exercises basic string handling and mixed line/block comments. */
:- module strings.
:- interface.

:- import_module string.

:- func greeting(string) = string.

:- implementation.

% Build a greeting string via string concatenation.
greeting(Name) = "Hello, " ++ Name ++ "!".
