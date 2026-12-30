# Negative examples

Each `.cs` file here is C# that Roslyn rejects (C# 15, syntax errors only). The grammar must
reject it too. These files guard against the grammar accepting more than C#.

The `Negative` test in `desc.xml` parses every `.cs` file in this folder. It compares the errors
the parser reports with the `.errors` file next to it, one `line L:C message` per line. The test
passes when they match. A file that parses without errors fails the test.

| File | Invalid code | Why it is invalid |
|---|---|---|
| `AsThenLessThan.cs` | `x as A < b` | After `as T`, `<` is not a comparison (Roslyn reads it as type arguments) |
| `DefaultWithEmptyParens.cs` | `default()` | `default(` must be followed by a type |
| `InterpolationFormatBrace.cs` | `$"{a:x}}"` | A `}` in an interpolated string must be doubled |
| `PredefinedTypeAlone.cs` | `var t = int;` | A predefined type is an expression only before `.` (`int.MaxValue`) |
| `RefInTuple.cs` | `(1, ref b)` | `ref` is not allowed in a tuple element |

Each case is kept small, and only cases whose expected errors are short are kept. A long list of
expected tokens would change with every grammar change. The messages must also be the same in every
target: the runtimes can differ in the expected tokens they report after error recovery (for
`(a, ref b)` the C# runtime expects `=`, the Java runtime `)` or `,`), so such cases are avoided.

When a grammar change alters a message, for example the name of a rule in a failed predicate,
regenerate the `.errors` file and check that the error still points at the invalid code. When you
add a case, first check that Roslyn rejects it.
