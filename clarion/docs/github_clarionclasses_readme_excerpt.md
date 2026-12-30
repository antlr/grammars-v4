# Source: GitHub, fushnisoft/ClarionClasses README

Fetched from https://github.com/fushnisoft/ClarionClasses/ on 2026-12-29.
Public GitHub repository, freely readable without login. The repository
hosts real `.clw`/`.inc` Clarion source (file names `ConsoleSupport.inc`,
`Stopwatch.inc`, `zdMem.inc`, `zd_alloc.clw` are listed in the file tree),
and its README reproduces a short program listing confirming the
`PROGRAM` / `Include(...)` / `MAP ... END` / member-declaration / `CODE`
shape used by a minimal Clarion console program:

```clarion
PROGRAM
Include('ConsoleSupport.inc'),ONCE
MAP
END

Console     ConsoleSupport
    CODE
    IF Console.Init()
      Halt()
    END
```

This confirms: a bare `PROGRAM` statement with no parameters starts the
program module; `Include('file'),ONCE` is a compile-time directive;
`MAP`/`END` delimits the (possibly empty) procedure map; a data
declaration line is `label  type[(params)]`; `CODE` marks the start of
the executable section; and `IF ... END` (no explicit `THEN`/`ELSE` in
this particular example) is a valid structure terminated by `END`.
