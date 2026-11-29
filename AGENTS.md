# Repository guidance

This repository contains ANTLR grammars and example inputs. Read `House_Rules.md`
for contribution conventions. Read `GLOSSARY.md` when working on ambiguity
reports and parse-tree terminology.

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
