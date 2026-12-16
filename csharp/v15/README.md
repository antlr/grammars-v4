# C# Grammar up to C# 15

A C# grammar for the syntax of C# 1 to C# 15 (.NET 11 SDK, `LanguageVersion.CSharp15`), for the targets
Antlr4ng, Cpp, CSharp, Dart, Go, Java, JavaScript, Python3, Rust and TypeScript.
It is based on the [v7 grammar](../v7) and adds C# 8 to 15.

Roslyn's parser is the reference for what parses and how. Where the grammar alone cannot decide like Roslyn, the base
classes scan tokens the way Roslyn's `LanguageParser` does. `CSharp/` holds the reference version; the other
targets are ports of it, and give the same trees and errors on the examples and on 600 corpus files.

## Scope

All syntax up to C# 15 that is not preview-only, including:

- C# 8: nullable reference types (`T?`, `!`), async streams (`await foreach`, `await using`), `??=`, indices and
  ranges (`^1`, `a..b`), recursive patterns, switch expressions, using declarations, static local functions.
- C# 9: top-level statements, records, `init`, pattern combinators (`and`, `or`, `not`) and relational patterns,
  target-typed `new()`, function pointers (`delegate*<int, void>`), static lambdas, attributes on local functions.
- C# 10: file-scoped namespaces, `global using`, record structs, lambda attributes and return types, extended
  property patterns, `with` on structs, `#line (1, 2) - (3, 4) 5 "file"`.
- C# 11: raw string literals (`"""`, `$$"""`), UTF-8 literals (`u8`), list patterns, `required`, `file`, `scoped`,
  ref fields, `checked` operators, `>>>`, generic attributes, static abstract interface members.
- C# 12: collection expressions, primary constructors, type declarations with a `;` body, `ref readonly` parameters,
  aliases for any type, default parameters and `params` in lambdas.
- C# 13: `allows ref struct`, `\e`, partial properties and indexers.
- C# 14: extension blocks, `field`, null-conditional assignment (`a?.b = c`), partial events and constructors,
  modifiers on untyped lambda parameters, `nameof(List<>)`, user-defined compound assignment and `++`/`--`.
- C# 15: `closed` classes, `union` declarations, `with(...)` in collection expressions, labeled `break` and
  `continue`.
- File-based apps (.NET 10): `#!` and `#:` directives are lexed as hidden tokens.

## How the base classes decide

Most predicates sit at the left edge of a decision and only scan tokens. They build no parser, use no symbol
table, and catch no exceptions. Three are different: `IsNotCast` sits after a `(`, where prediction does not use
it; `IsAwaitIdentifier` reads the enclosing rule contexts; and `IsLocalVariableDeclaration`, kept from v7, sits
after each declarator but the first and reads the declaration's context. The table gives the Roslyn method that
each predicate follows, where there is one.

| Predicate | Roslyn | Decides |
|---|---|---|
| `IsCastExpression` | `ScanCast`, `CanFollowCast` | `(T)x` is a cast, `(a)-b` a subtraction, `(A)[1]` a cast unless `A` is a plain name |
| `IsTypeArgumentList` | `ScanTypeArgumentList` | `F<A>(x)` is a generic call, `a < b, c > d` two comparisons |
| `IsTypeDeclarationStart` | top-level statement parsing | a type declaration or a statement at the top level (`record R(int X);`) |
| `IsPatternDesignation` | `ParsePattern` | in `x is T and`, the `and` is a pattern combinator, not a variable name |
| `IsPredefinedTypeAccess` | `ParseTerm` | `int.MaxValue` is allowed, `int` alone is not an expression |
| `IsNotCast` | `ScanCast` | once `(A)` is a cast, it is not a parenthesized expression either: `(A)!` and `(A) with { }` are errors |
| `IsAwaitIdentifier` | `IsInAsync` | `await` is a name only outside async methods, local functions, lambdas and top-level statements |
| `IsLocalVariableDeclaration` | | `var a = 1, b = 2;` is an error: an implicitly typed local has one declarator (see [Known differences from Roslyn](#known-differences-from-roslyn)) |
| `IsConstantPattern`, `IsTypeInPattern`, `IsNotParenthesizedPattern` | `ParsePrimaryPattern`, `LooksLikeTypeOfPattern` | `x is A;` and `case Point(0, 0):` are type and recursive patterns, `x is (1)` is a parenthesized pattern, `(int, int) p` is a positional pattern, `case nameof(A):` is a constant pattern |
| `IsNotVar`, `IsNotLocalDeclaration` | `IsPossibleLocalDeclarationStatement` | `var x` and `A<B> c = d;` declare, also in arguments, tuples and `foreach` |
| `IsDeconstructionDeclaration` | `IsPossibleDeconstructionLeft` | `var (a, b) = t;` and `foreach (var (k, v) in d)` declare `a`, `b`, `k` and `v`; `var(a, b)` is otherwise a call of a method named `var` |
| `IsDeclarationInTuple` | `IsPossibleDeclarationExpression` | `(A<B, C> d, e)` and `(var (a, b), c)` declare; `(F(a, b), c)` holds a call |
| `IsOutDeclaration` | `ParseArgumentExpression` | `F(out var x)` declares `x`; `F(out G(a, b))` passes a call (of a method that returns by reference) |
| `IsImplicitObjectCreation` | `IsImplicitObjectCreation` | `new(a.B, c.D) { }` is a target-typed `new` with two arguments; `new (int, int)[2]` creates an array of a tuple type |
| `IsNotRangeOperand`, `IsNotSpreadOrWith`, `IsNotContextualModifier`, `IsNotGlobalAttribute`, `IsAfterCoalescing` | | `a..^1` is a range to `^1`; `..x` and `with(...)` in `[...]` are a spread and a with element; `async` and `partial` before a lambda or member are modifiers; `[assembly: A]` is a global attribute; `throw` is an operand only after `??` |
| `IsRightShift`, `IsRightArrow`, `AreAdjacent3`, ... | | `>>`, `=>`, `>>>` are written without spaces between the tokens |

Where both readings fit the grammar and Roslyn takes the first one it tries, a predicate drops the other, so
prediction reports no ambiguity on the examples (the ambiguity check of the grammars-v4 CI).

`>>` and `>>>` are not lexer tokens, so `List<List<int>>` lexes as types. The parser joins adjacent `>` tokens.

Contextual keywords (`record`, `with`, `and`, `field`, `extension`, `union`, ...) are lexer tokens that are also
listed in the `identifier` rule. They can still be used as names.

The lexer base reads interpolated strings like Roslyn. It tracks the brace depth in each hole, and a `:` at depth 0
starts the format. It handles raw strings with any number of `$` and quotes.

Binary operators are parsed by two left-recursive rules in Roslyn's precedence order. `null_coalescing_expression`
covers `??` down to the relational operators, `is` and `as`. `shift_expression` covers shift down to
`switch`/`with` and `..`. An assignment is an expression followed by an optional assignment operator, as in Roslyn.
`a ?? throw e` is an alternative of `null_coalescing_expression`, not a `throw_expression`. `nameof(x)` is an
invocation, as in Roslyn. These shapes keep parsing fast (see [Performance](#performance)).

## Preprocessing

The lexer handles the preprocessor directives `#if`, `#elif`, `#else`, `#endif`, `#define` and `#undef` itself,
with no separate pass. It is implemented in `CSharpLexerBase.NextToken()`. Text in a false branch becomes one
`SKIPPED_SECTION` token on the hidden channel. `#region`, `#line`, `#pragma`, `#nullable`, `#warning` and `#error`
are lexed and discarded.

Symbols can be defined on the command line of the test harness, like `csc /define:`:

```
Test.exe --DDEBUG;TRACE myfile.cs
```

`--no-semantics` turns off the `IsLocalVariableDeclaration` predicate. The other predicates are always on, because
the grammar is ambiguous without them.

The base classes read these options from the program's arguments: `Environment.GetCommandLineArgs()` (CSharp),
`sun.java.command` (Java), `os.Args` (Go), `sys.argv` (Python3), `process.argv` (JavaScript, TypeScript,
Antlr4ng) and `Platform.executableArguments` (Dart, as in v7: these are the Dart VM's arguments, not the
program's), and `std::env::args` (Rust). The C++ test program does not pass its arguments on; call
`CSharpLexerBase::addSymbol` and fill `CSharpParserBase::noSemantics_` instead.

antlr4rust (the Rust target) has no `superClass`. `Rust/transformGrammar.py` turns each predicate into a call of
`csharp_parser_base.rs`, and the test program parses from `CSharpTokenSource` (`csharp_lexer_base.rs`), which wraps
the generated lexer and does what `CSharpLexerBase.NextToken` does. A program of your own uses it the same way,
`CommonTokenStream::new(CSharpTokenSource::new(lexer, error_handler))`, with the generated code in the module
`crate::r#gen` and the input read as code points (`InputStream<&[u32]>`), as in the test program.

## Tests

- `examples/*.cs`: one file per group of features. Each was checked to have no syntax errors in Roslyn (C# 15).
- `examples/RoslynNodeKinds.cs.trq`: an XQuery over the parse tree of `RoslynNodeKinds.cs`, so every target checks the
  node kinds of shapes that read the same tokens as another construct (`var (a, b) = t`, `nameof(A)` as a pattern,
  `(F(a, b), c)`, `new(a.B, c.D) { }`, `out G(a, b)`).
- `examples/errors/*.cs`: code that Roslyn rejects. The `Negative` test expects the errors listed next to each
  file. See [examples/errors/README.md](examples/errors/README.md).

## Benchmarks

The grammar has been tested on the C# files of 49 open-source repositories (17,706 files, 3.3 million lines):

- Well-known libraries: Newtonsoft.Json, Polly, NLog, Humanizer, AutoMapper, FluentValidation, Dapper, Serilog
  (4,303 files).
- Projects that use C# 12 to 14 heavily: dotnet/aspire, dotnet/extensions, Cysharp/ZLinq, dotnet/eShop,
  CommunityToolkit/dotnet (10,558 files).
- 36 smaller projects created from 2008 to 2024 (2,845 files).

See [Benchmarks.md](Benchmarks.md) for the commits and the files, lines and tokens of each repository.

### Comparison with Roslyn

A file counts when Roslyn (C# 15) parses it without syntax errors. The expressions in these files were also
parsed one by one.

| | v15 |
|---|---|
| Files parsed | 100% (17,706) |
| Expressions parsed | 100% (237,636) |
| Operators whose operand spans differ from Roslyn's | 0 |
| Invalid expressions accepted (one token removed or swapped) | 0 |

The spans compared are those of binary operators, assignments, `is`, `as`, `..`, switch, `with`, casts, unary
and postfix operators, `?:` and lambdas. Spans do not tell two nodes over the same tokens apart: in `var (a, b) = t`,
the operands of `=` are the same whether the left one is a declaration or a call of `var`. The node kinds of such
shapes follow the methods of Roslyn's `LanguageParser` named in [How the base classes decide](#how-the-base-classes-decide);
`examples/RoslynNodeKinds.cs` holds one of each.

### Performance

Speed is measured on the 3,396 files of the C# 7.3 subset that both v7 and v15 parse, so that both grammars
read the same input. The C# target is single-thread and warmed up, with SLL prediction and a fallback to LL on
error. Each run takes the best of three passes; the table is the mean of three runs (± standard error).
Tokens are default-channel tokens.

| | Tokens per second | Slowest file |
|---|---|---|
| v7 | 0.709M ± 0.004M | 433 to 445 ms |
| v15 | 1.39M ± 0.03M | 52 to 55 ms |

No file needs the LL fallback with v15. The base class predicates scan a bounded number of tokens. Deeply nested
parentheses parse in linear time (`examples/DeepNesting.cs`). With .NET's default garbage collector settings, the
speed of the same work varies between runs and builds (1.2M to 2.0M tokens per second for v15); with a larger gen0
budget (`DOTNET_GCgen0size=0x10000000`) it is about 2.5M.

### By target

The same 3,396 files, parsed by the test program that `trgen` generates for each target, in its default LL
prediction mode. The files are read twice in one process; the times are for the second pass (parse only, single
thread). v7 and v15 of a target are measured one after the other, twice over all targets, and the table shows
the faster of the two runs; v7 has no Rust target. Tokens include the hidden channel. Python3 reads every
tenth file (340 files, 0.32M tokens), as the whole list takes too long.

| Target | v7 seconds | v15 seconds | v7 tokens per second | v15 tokens per second | v15 / v7 | v15 slowest file |
|---|---|---|---|---|---|---|
| Java | 7.27 | 1.41 | 0.43M | 2.19M | 5.1x | 30 ms |
| CSharp | 9.73 | 2.15 | 0.32M | 1.44M | 4.5x | 113 ms |
| Dart | 12.83 | 2.45 | 0.24M | 1.26M | 5.2x | 58 ms |
| Go | 24.64 | 3.73 | 0.13M | 0.83M | 6.6x | 61 ms |
| Cpp | 17.47 | 3.95 | 0.18M | 0.79M | 4.4x | 70 ms |
| Rust | - | 4.23 | - | 0.73M | - | 102 ms |
| TypeScript | 47.21 | 4.84 | 0.066M | 0.64M | 9.8x | 192 ms |
| JavaScript | 42.79 | 5.35 | 0.072M | 0.58M | 8.0x | 190 ms |
| Antlr4ng | 24.83 | 6.05 | 0.12M | 0.51M | 4.1x | 125 ms |
| Python3 | 19.27 | 9.10 | 0.017M | 0.035M | 2.1x | 791 ms |

Measured on Windows 11 (x64), Intel Core Ultra 7 258V (2.20 GHz) and 32 GB of memory, with the ANTLR 4.13.1
runtimes (4.13.2 for JavaScript and TypeScript, antlr4ng 3.0.14), .NET SDK 11.0.100, OpenJDK 25, Go 1.27,
Dart 3.14 (AOT), Node.js 24, Python 3.13, Rust 1.100 (antlr4rust 0.5.2) and Visual Studio 2026 (Release).

## Known differences from Roslyn

Roslyn reports some errors in binding, after parsing. Like Roslyn's parser, the grammar does not check them, with
two exceptions. Both are errors in C# either way: the grammar reports them while parsing, Roslyn in binding.

- Rejected but parsed by Roslyn: `new List<>()` and `List<> x;` (CS7003, unexpected use of an unbound generic
  name). The grammar parses `<>` only in `typeof` and in names in expressions, as `nameof(List<>)` needs, not in
  other types.
- Rejected but parsed by Roslyn: `var a = 1, b = 2;` (CS0819, an implicitly typed local with more than one
  declarator). `IsLocalVariableDeclaration` checks it, as in v7; `--no-semantics` turns it off.
- Accepted, like Roslyn's parser: declarations in any tuple, such as `(int a, b)`. Whether a tuple is the left side
  of a deconstruction is known only after its `)`.
- Accepted, like Roslyn's parser: a predefined type before a parenthesized designation, as in `int (a, b) = t;` and
  `foreach (int (a, b) in pairs)` (CS8136, only `var` is allowed there).
- Not checked, as in Roslyn's parser: what needs names and types, for example that the left side of an assignment
  is a variable.

## References

- [ECMA-334](https://ecma-international.org/publications-and-standards/standards/ecma-334/)
- [C# language proposals](https://github.com/dotnet/csharplang/tree/main/proposals)
- [Roslyn `LanguageParser`](https://github.com/dotnet/roslyn/blob/main/src/Compilers/CSharp/Portable/Parser/LanguageParser.cs)

## License

MIT
