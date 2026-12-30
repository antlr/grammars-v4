# Perl Grammar

[Perl](https://www.perl.org/) (specifically Perl 5) is a high-level,
general-purpose dynamic programming language first released in 1987, widely
used for text processing, system administration, and legacy web backends.
Perl 5's full grammar is famously context-sensitive and, in the general case,
undecidable without actually running the Perl parser itself (sigils, quote-like
operators with arbitrary delimiters, heredocs, prototypes, and source filters
all interact). This grammar does not attempt that; it targets a large, common
subset of real-world Perl 5 syntax, described below.

## Source

[The Perl Programming Language](https://www.perl.org/)

## Specification

[perldoc.perl.org](https://perldoc.perl.org/) is Perl's own documentation
hub. There is no single formal grammar/spec document for Perl 5 (the
canonical reference is the `perl` interpreter's own parser); the grammar
below was checked against these core language manual pages:

* [perlsyn](https://perldoc.perl.org/perlsyn) — syntax: statements, blocks,
  control structures, statement modifiers, labels
* [perldata](https://perldoc.perl.org/perldata) — data types: scalars,
  arrays, hashes, slices, references
* [perlop](https://perldoc.perl.org/perlop) — operators and precedence
* [perlsub](https://perldoc.perl.org/perlsub) — subroutines
* [perlref](https://perldoc.perl.org/perlref) — references
* [perlre](https://perldoc.perl.org/perlre) — regular expressions
* [perlvar](https://perldoc.perl.org/perlvar) — special/punctuation variables

## What this grammar supports

* Scalars, arrays, and hashes with sigils (`$x`, `@arr`, `%hash`), including
  element/slice access (`$arr[0]`, `$hash{key}`, `@arr[0,1]`,
  `@hash{'a','b'}`), `$#arr` (last index), simple one-level dereference
  (`$$ref`, `${ EXPR }`, `@{ EXPR }`), and a handful of common punctuation
  variables (`$_`, `$@`, `$!`, `$0`, `$/`, `$\`, `$,`, `$;`, `$&`, `` $` ``,
  `$'`, `$+`, `$^`, and numbered capture variables like `$1`).
* `my` / `our` / `local` declarations, including list form
  (`my ($a, $b) = @_;`).
* References and anonymous data: `\$x`, array refs `[ ... ]`, hash refs
  `{ ... }`, anonymous subs `sub { ... }`, and chained arrow access/calls
  (`$ref->{key}->[0]`, `$obj->method(args)`, `$code->(args)`), including the
  common elided-arrow chaining (`$ref->{key}[0]`).
* Control flow: `if`/`elsif`/`else`, `unless`, `while`, `until`, C-style
  `for (init; cond; step)`, `foreach`/`for` over a list (with or without a
  loop variable), `do { } while/until`, labelled loops, `last`/`next`/`redo`
  (with an optional label), `return`, and postfix statement modifiers
  (`STMT if/unless/while/until/for COND`).
* Subroutines: named (`sub name { ... }`) and anonymous, calls with or
  without parens.
* `package` statements (bare and block forms), `use`/`no`/`require`.
* Numbers (integer, float, hex `0x..`, binary `0b..`, with `_` digit
  separators), single-quoted strings, double-quoted strings with a
  reasonable level of interpolation fidelity (`"...$scalar...@array..."`,
  including `$x[0]`/`$x{k}` forms inside the string), and the quote-like
  operators `q`, `qq`, `qw`, `qr`, `m`, `s`, `tr`/`y` — see the delimiter
  restriction below.
* Matching/binding operators `=~` and `!~`.
* The common operator set: arithmetic (`+ - * / % **`), string concatenation
  (`.`), numeric and string comparisons (`== != < > <= >= <=>` and
  `eq ne lt gt le ge cmp`), logical (`&& || // and or not xor`, plus `!`),
  bitwise (`& | ^ ~ << >>`), ranges (`.. ...`), the ternary operator, and the
  full family of compound assignment operators (`+= -= *= /= %= **= .= //=`
  etc.).
* Common builtins modeled with their real argument syntax: `print`/
  `printf`/`say` (with an optional leading filehandle), `sort`/`map`/`grep`
  (block or expression form), `defined`, `undef`, `exists`, `delete`, `ref`,
  `bless` (with or without parens), `eval { ... }`, and `wantarray`.
  Any other builtin or user sub is still parsed as an ordinary function call
  (`name(args)` or the parenless `name args`).
* `__END__` / `__DATA__` (everything after is skipped, like real Perl).
* POD blocks (`=pod`/`=head1`/.../`=cut` etc.) are recognized and skipped.

## What is deliberately out of scope

* **Heredocs** (`<<EOF ... EOF`, `<<~EOF`, etc.) are not supported at all.
* **Quote-like operator delimiters** are limited to `/.../ ` and `{...}` for
  `q`, `qq`, `qw`, `qr`, `m`, `s`, and `tr`/`y`. Perl allows (almost) any
  punctuation character or any of `() [] <>` as a delimiter
  (`q(...)`, `m!...!`, `s#...#...#`, ...); those forms are not recognized.
  Nested same-character delimiters (e.g. `q{a{b}c}`) are also not handled.
* **String interpolation fidelity is "reasonable", not complete.** Plain
  `"..."` strings interpolate simple `$name`, `@name`, `$name[idx]`, and
  `$name{key}` forms, but the index/key text itself is captured as raw text
  rather than being re-parsed as a nested expression, and more complex forms
  like `${ EXPR }`/`@{ EXPR }` or method calls inside a string
  (`"$obj->method"`) are not interpolated specially. `qq//`/`qq{}` and the
  other quote-like operators are parsed as raw, non-interpolated text.
* **Bare `/regex/`** (matching against `$_` with no leading `m`) is not
  supported, to avoid the classic lexical ambiguity between division and a
  regex literal; write `m/regex/` instead.
* **The bareword repetition operator `x`** (`$s x 3`, `@a x 3`) is not
  supported. A context-free lexer can't distinguish the keyword `x` from an
  ordinary identifier — and `$x`/`@x` are extremely common variable names —
  so treating `x` as a keyword would break far more real code than it would
  enable. (The identical-spelling `use` feature flag or hash key `x` is
  unaffected; only the infix operator is out of scope.)
* **Chaining multiple statement modifiers** (e.g. `STMT if COND1 for LIST`)
  is not supported; at most one trailing modifier is recognized.
* **Prototypes, attributes, signatures** (`sub foo($$) { }`,
  `sub foo :lvalue { }`, `sub foo($x, $y) { }`), **postfix dereference**
  (`$ref->@*`, `$ref->%*`), **smartmatch** (`~~`), **string repetition/bitwise
  string ops**, `given`/`when`, `format`, ties, and source filters are not
  modeled.
* Semicolons are treated somewhat more leniently than real Perl: the grammar
  allows a trailing statement before a closing `}` to omit its `;` (as real
  Perl does for the very last statement in a block), but it does not enforce
  that every other statement actually have one. This is a deliberate
  simplification for a syntax-focused subset grammar; it does not change
  what valid Perl parses, only how tolerant the grammar is of already-invalid
  input.
* This grammar checks **syntax**, not semantics: it does not know which
  builtins expect a filehandle, how many arguments a sub takes, or what a
  module exports. `print STDERR "x"` and `print $fh "x"` both parse, but
  there is no attempt to distinguish a filehandle from a plain expression
  beyond the shapes documented above — e.g. `sort keys %h` is parsed as
  `sort SUBNAME LIST` (treating `keys` as a comparator sub name) rather than
  `sort(keys(%h))`, since both are syntactically valid readings and the
  grammar does not know which builtins exist.

Entry rule: `program`
