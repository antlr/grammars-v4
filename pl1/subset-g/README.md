# PL/I General-purpose Subset (ANSI X3.74-1987)

`SubsetG.g4` is an ANTLR4 adaptation of the **Concrete Syntax** in chapter 2
of ANSI INCITS 74-1987 (R1998), formerly ANSI X3.74-1987. The source defines
200 high-level productions (`CH1`–`CH200`) and 24 low-level productions
(`CL1`–`CL24`). The grammar starts at `translationUnit`, which accepts one
package or procedure. Keywords are matched without regard to case.

The source uses a two-level syntax and relies on later translation and
validation steps. This ANTLR grammar represents the concrete syntax; it does
not implement the abstract-syntax constraints in chapter 3, declaration/type
resolution, or the translation rules in chapter 4. `OPTIONS` and
`ENVIRONMENT` specifications and `%INCLUDE` text names are
implementation-defined by the standard. This grammar recognizes simple
specifications and skips `%INCLUDE` directives; it does not fetch included
text. Keywords are also accepted as identifiers where the syntax expects a
name, though full contextual and semantic checks still require a later pass.

Five examples are adapted from the standard. `figure7.pli` is the complete
procedure in Figure 7 (printed page 53). `figure8.pli` and `figure10.pli`
wrap the statement fragments of Figures 8 and 10 (printed pages 54 and 56)
in a procedure. `get-do.pli` wraps the corrected GET example from section
1.4.3 (printed page 7). `concrete-only.pli` wraps the example from section
2.2.1 (printed page 41) that is valid concrete syntax but invalid after
semantic validation. The other examples are small, synthetic inputs designed
to exercise the chapter 2 productions. They test parsing, not semantic
validity.

To regenerate the C# parser and measure parser-rule coverage:

```sh
trgen -t CSharp --force
cd Generated-CSharp
bash build.sh
bash test-cover.sh
tail -1 cover.html
```

The PDF used to prepare this grammar is licensed to its owner and is not
included here.
