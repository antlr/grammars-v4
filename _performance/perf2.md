## Performance Summary: Parse rate (N=3 runs, mean ± SEM)

Git commit: `7b4aa3009e09d6d2ba465f99f03499f4492a4792`

Git tag: `none`

OS: Ubuntu 24.04.5 LTS
OS version: 6.8.0-155-generic
Architecture: X64
.NET runtime: .NET 11.0.0
CPU: Intel(R) N100
CPU vendor: GenuineIntel
CPU logical processors: 2
CPU physical cores: 2
CPU clock: 806 MHz (current at sampling)
RAM total: 3.82 GiB (4,106,063,872 bytes)
RAM available now: 3.08 GiB (3,305,709,568 bytes)
Motherboard: unknown unknown
Motherboard version: unknown
Disk: vda | unknown | HDD | 200.00 GiB (214,748,364,800 bytes)
GPU: 00:02.0 "VGA compatible controller" "Vendor 1234" "Device 1111" -r02 -p00 "Red Hat, Inc." "Device 1100"


### Column key

| Label | Description |
|---|---|
| `Number` | Current row position in the Results table |
| `Grammar Name` | Grammar directory in grammars-v4 |
| `Combined` | `yes` if the top-level grammar is combined and has no `tokenVocab` option; otherwise `no` |
| `Test files` | Number of inputs in the selected `files` array |
| `Coverage` | Percentage of parser rules covered by the C# test corpus according to `test-cover.sh`; `n.a.` if no report was produced |
| `Actions` | Number of grammar action and argument-action blocks |
| `Ambiguities` | Ambiguities found by the separate C# profiling run |
| `Left-Factorable` | `yes` if `factor-common-ends.xq` changes at least one .g4 file in the grammar directory; `no` if none changes; `n.a.` if the check fails |
| `PRCSharp` | **Parse rate, native C#** — `total tokens / PT` for the generated C# parser |
| `PRAllStar` | **Parse rate, table-driven interpreter** — `total tokens / PT` for `dotnet trash parse --allstar`; `n.a.` when `TTAllStar` is unavailable |
| `PROphiRust` | **Parse rate, OphiRust** — `n.a.` when `TTOphiRust` is unavailable |
| `PRJava` | **Parse rate, Java** — `n.a.` when generation, build, or parse fails |
| `PRDart` | **Parse rate, Dart** — `n.a.` when generation, build, or parse fails |
| `PRGo` | **Parse rate, Go** — `n.a.` when generation, build, or parse fails |
| `PRGalop` | **Parse rate, Galop** — `n.a.` when `TTGalop` is unavailable |
| `PRAntlr4ng` | **Parse rate, Antlr4ng** — `n.a.` when `TTAntlr4ng` is unavailable |

### Results

| Number | Grammar Name | Combined | Test files | Coverage | Actions | Ambiguities | Left-Factorable | PRCSharp (t/s) | PRAllStar (t/s) | PROphiRust (t/s) | PRJava (t/s) | PRDart (t/s) | PRGo (t/s) | PRGalop (t/s) | PRAntlr4ng (t/s) |
|---|---|---|---:|---:|---:|---:|---|---:|---:|---:|---:|---:|---:|---:|---:|
| 1 | abb | no | 11 | 100% | 0 | 10 | no | 1.189e+04 ± 153.6 | 6324 ± 4.333 | 3.995e+05 ± 7029 | n.a. | 4.792e+05 ± 9.583e+04 | 2.019e+05 ± 8980 | 1.932e+06 ± 1.672e+05 | n.a. |
