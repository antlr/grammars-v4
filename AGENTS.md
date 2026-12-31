# Repository guidance

This repository contains ANTLR grammars and example inputs. Read `House_Rules.md`
for contribution conventions. Read `GLOSSARY.md` when working on ambiguity
reports and parse-tree terminology.

## Never commit

Never run `git commit` (or `git push`) in this repository. Make and verify
edits, but leave committing to the user.

## Regenerate grammars.json after adding a grammar

`grammars.json` at the repository root is generated, not hand-edited. After
adding a new grammar (or changing a grammar's `pom.xml` metadata such as
`grammarName`, `entryPoint`, `include`, or `exampleFiles`), regenerate it:

```sh
cd _scripts
bash reindex.sh
```

This runs `mkindex.py` over the repo and overwrites `../grammars.json`.
Verify the new grammar's entry appears before leaving it for commit.

## Trash toolkit

`.config/dotnet-tools.json` declares one local .NET tool, `trash`. Restore it
from the repository root after cloning or changing the manifest:

```sh
dotnet tool restore
```

Invoke its subcommands as `dotnet trash <command>`. For example,
`dotnet trash gen` generates parser drivers, `dotnet trash parse` parses input,
and `dotnet trash tree --text` displays a parse tree. Some commands also have
legacy `tr*` aliases or standalone launchers; do not assume those are separate
packages in the manifest. `trquery` is obsolete; use `dotnet trash xquery`.

Trash source and documentation: https://github.com/kaby76/Trash

## Keep patches out of workflows

Do not add code to `.github/workflows/main.yml` or any other GitHub Actions
workflow that creates, patches, or rewrites templates for
`trgen` targets, or parser generators. Workflows should invoke the same checked-in build and test
steps that developers can run locally; a CI-only template edit hides the
actual behavior of the generated application.

For a target-wide template change, edit the appropriate checked-in
`_scripts/templates/<Target>/` file (or the upstream Trash
`src/trgen/templates/<Target>/` source, when that is the source of the
problem). For a grammar-specific transformation, put the change in that
grammar's `transformGrammar.py` and invoke it from the generated
application's build script. Verify the resulting generated driver locally
with `build.sh` and `test.sh` before relying on CI.

## Symbol Conflicts

A grammar symbol can collide with a reserved word, type, method, or generated
identifier in one target even when the grammar works in other targets. ANTLR
may report `error(134): symbol ... conflicts with generated code in target
language or runtime`, or the generated code may fail to compile. See
[issue #2153](https://github.com/antlr/grammars-v4/issues/2153) and the
[issues labeled symbol-conflict](https://github.com/antlr/grammars-v4/issues?q=label%3A%22symbol-conflict%22).
Inspect the failing target's generated code and test the fix for that target;
do not assume a successful build in another target resolves the collision.

Resolve a conflict in one of these ways:

1. Fix the ANTLR4 tool's target code generation or reserved-symbol list to
   handle the offending symbol, then update the tool version used by this
   repository's tests. This needs an ANTLR4 release; further releases are
   uncertain, so do not make a grammar fix depend on an unavailable version.
2. Rename the offending grammar symbol and all its references to a safe name,
   such as `Function` to `Function_` for Dart, when a source-level rename is
   acceptable for the other targets too. Check generated code and affected
   parse-tree assertions after the rename.
3. When the conflict is target-specific, rename it during that target's build
   using `<grammar>/<Target>/transformGrammar.py`, or provide target-specific
   `build.sh`/`build.ps1` files under `<grammar>/<Target>/` that perform the
   rename before invoking ANTLR (for example, `actionscript/Dart/build.sh`).
   Apply the change to the generated application's grammar copy so the source
   grammar remains usable by other targets.

Keep these changes in the grammar or its target-specific build files. Do not
patch tools, runtimes, etc., from a GitHub Actions workflow; see
[Keep patches out of workflows](#keep-patches-out-of-workflows).

## Test a grammar

To work on one grammar, start in its directory. For example:

```sh
cd csharp/v8-spec
dotnet trash gen -t CSharp
cd Generated-CSharp
bash build.sh
bash test.sh
```

`gen` uses the grammar's `desc.xml` to select grammar files, start rules, and
test inputs. With `-t CSharp`, it normally writes a `Generated-CSharp/` driver;
multiple test configurations can produce suffixed driver directories. Use
`-t Java` for a Java driver. An empty `<targets>` list means no default targets,
so specify a target explicitly when appropriate.

The generated `build.sh` transforms grammars when needed, invokes the
configured ANTLR generator, and builds the driver with its target toolchain.
The C# templates in this checkout target `net11.0`. Check the generated
project and script rather than assuming a fixed framework or generator version.

The generated `test.sh` reads the configured inputs from the source grammar,
writes `.tree` and `.errors` results under the generated driver's `examples/`
directory, and compares those results with any source baselines. It reports
`Test succeeded.` or `Test failed.`; check its exit status as well. It does
not write test results into the source `examples/` directory.

To parse a specific input from the generated directory:

```sh
bash run.sh ../examples/example.txt
```

Replace the example path with a real input for that grammar. For a run that
matches repository CI more closely, use `_scripts/test.sh` from the repository
root, for example `bash _scripts/test.sh -t CSharp`. That script supplies the
repository templates and tool options, and generates drivers in a temporary
test directory. Do not assume a manual `gen -t CSharp` invocation uses those
same templates.

## Test parse-tree structure

Do not add expected `.tree` files for every input merely to test that a
grammar parses. Whole parse trees are usually too large to review for a
specific structural property. They also require remastering after unrelated
grammar edits, such as renaming a rule. Use parse success and `.errors`
baselines for general input coverage, and add a focused tree assertion when a
particular shape matters.

Two useful ways to test that shape are:

- Keep a realistic, complete input file and add a sidecar `<input>.trq`
  XQuery assertion. Select the relevant subtree and check only the nodes and
  relationships that matter. This is useful for operator precedence,
  associativity, and cases where the same tokens could form different
  constructs. See `csharp/v15/examples/RoslynNodeKinds.cs.trq`.
- Add a small input containing just the construct under test, and configure a
  dedicated `<test>` in `desc.xml` with an `<entry-point>` for that parser
  rule. For expression tests, the entry point can be `expression`; there is
  no need to add an EOF-terminated auxiliary rule solely for the test. Add
  sidecar `.trq` assertions when the expected grouping matters. See
  `pl1/pli-2000/desc.xml` and `pl1/pli-2000/examples/expressions/`.

The generated C# `test.sh` runs a sidecar `<input>.trq` through
`dotnet trash parse` and `dotnet trash xquery`. Return an empty string when
the assertion passes and a short diagnostic when it fails.

## Maven tests

Some grammar directories also have a `pom.xml` for the older Java-based
`antlr4test-maven-plugin`. Where present, run `mvn clean test` from the
grammar directory. The repository root POM can run its registered modules;
`_scripts/maven.sh <before-git-sha> <after-git-sha>` selects changed grammars.

If Maven reports "no errors found, but errors file exists", inspect the
relevant `.errors` baseline. A zero-length file may tell Maven to expect an
error even when the input parses successfully. Remove a stale generated file
only after checking whether it is tracked or intentional. Also check
`<testFileExtension>` in the grammar's POM if Maven tries to parse an
unexpected file under `examples/`.

## Target-agnostic actions and predicates

Grammars that use semantic predicates or actions referencing a custom base
class (e.g. `{ isdatatype() }?`, `{ atLineStart }?`, a member method call in
an `@lexer::members`/`@parser::members` action) must write every such
reference as `this.<name>` — e.g. `{this.isdatatype()}?`, never
`{ isdatatype() }?` or `{isdatatype()}?` with no `this.` prefix, and never a
bare target-specific member-access form (no `this->`, `self.`, `p.`, `l.`,
etc. in the committed grammar). `this.` is a placeholder the repository's own
per-target `transformGrammar.py` scripts rewrite into that target's real
syntax before generation — e.g. (see `c/Cpp/transformGrammar.py`,
`c/Go/transformGrammar.py`, `c/Python3/transformGrammar.py`,
`c/Antlr4ng/transformGrammar.py` for the exact regexes):

- Cpp: `this.` → `this->`
- Go (lexer predicates): `this.` → `p.`; Go (lexer actions): `this.` → `l.`;
  Go (parser): `this.` → `p.`
- Python3 / Antlr4ng: `this.` → `self.`
- Java / CSharp: left as `this.` (already valid syntax)

Writing raw target-specific syntax (plain Java/C# method calls, a bare field
name with no `this.`, etc.) directly in a grammar's action/predicate blocks
breaks every target whose `transformGrammar.py` expects the `this.`
placeholder to rewrite, and breaks non-JVM targets outright since ANTLR
copies action-block text verbatim into the generated target language with no
translation of its own. If a fix needs genuinely different per-target logic
beyond a member-access-syntax substitution (not just `this.` rewriting), use
a `superClass` option pointing at a separate base-class file per target
(e.g. `Java/<Name>LexerBase.java`, `CSharp/<Name>LexerBase.cs`) rather than
inlining target-specific code in the `.g4` file — see `databank` or `trapc`
for this pattern. Before adding or editing a semantic predicate/action in any
grammar, check for other grammars' existing `*/transformGrammar.py` scripts
(there are many across the repo, one per grammar/target combination that
needs it) to confirm the exact substitution a given target applies, rather
than guessing the placeholder convention from scratch. Also check whether a
capitalization change is needed for any particular target's exported-method
visibility rules (e.g. Go requires exported identifiers to start with an
uppercase letter) — don't assume `this.<name>` always maps to a
lowercase-starting name in a target's base class.

## Check parser-rule coverage

Build the generated C# driver first, then run its coverage script:

```sh
cd golang/Generated-CSharp
bash build.sh
bash test-cover.sh
```

Open the resulting `cover.html` in a browser to inspect which parser rules
the example inputs exercise. The generated `test-cover.sh` uses
`dotnet trash glob` to collect the inputs configured for the grammar,
filters out `.errors`, `.tree`, and `.trq` files, and sends the filenames
through `dotnet trash wdog dotnet trash cover -x`. The `-x` option tells
`cover` to read filenames from standard input. Run the script from its
`Generated-CSharp/` directory so `cover` can find the generated parser.

For `golang`, the generated glob explicitly excludes
`../examples/4733.go`. Coverage therefore describes the selected test
corpus, not every file under `examples/`. Check the generated
`test-cover.sh` when investigating missing coverage. The script checks
for a watchdog spawn failure but does not reliably propagate every coverage
error; inspect its output and confirm that `cover.html` was updated.
## Inspect ambiguities

After building a generated C# driver, use its `run.sh` wrapper:

```sh
cd Generated-CSharp
bash run.sh --ambig ../examples/example.txt
bash run.sh --ambig=195,42 ../examples/example.txt
bash run.sh --ambig --limit=4 ../examples/example.txt
```

`--ambig` enables ANTLR profiling and reports ambiguity information for the
given input. `--ambig=<decisions>` filters decision numbers; `--limit`
limits printed trees. Results depend on the input exercising the relevant
decisions. The wrapper runs the binary under `bin/Debug/net11.0/`, so use
the wrapper unless you need to inspect the binary directly.

Trash commands can be piped when inspecting trees. The tree command writes a
PAX/tar bundle by default; request text explicitly when reading it in a
terminal:

```sh
dotnet trash parse --ambig ../examples/example.txt | dotnet trash tree --text
```
