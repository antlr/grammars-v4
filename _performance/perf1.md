## Performance Summary: Total time (N=3 runs, mean ± SEM)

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
| `TTCSharp` | **Total time, native C#** — overall wall-clock time for the generated C# parser run |
| `TTAllStar` | **Total time, table-driven interpreter** — overall wall-clock time for `dotnet trash parse --allstar`; `n.a.` when the grammar requires target-language actions or a custom superclass |
| `TTOphiRust` | **Total time, OphiRust** — `n.a.` when the grammar requires target-language actions or a custom superclass, or generation, build, or parse fails |
| `TTJava` | **Total time, Java** — `n.a.` when generation, build, or parse fails |
| `TTDart` | **Total time, Dart** — `n.a.` when generation, build, or parse fails |
| `TTGo` | **Total time, Go** — `n.a.` when generation, build, or parse fails |
| `TTGalop` | **Total time, Galop** — `n.a.` when the grammar requires target-language actions or a custom superclass, or generation, build, or parse fails |
| `TTAntlr4ng` | **Total time, Antlr4ng** — `n.a.` when the target is absent from `desc.xml`, or generation, build, or parse fails |

### Results

| Number | Grammar Name | Combined | Test files | Coverage | Actions | Ambiguities | Left-Factorable | TTCSharp (s) | TTAllStar (s) | TTOphiRust (s) | TTJava (s) | TTDart (s) | TTGo (s) | TTGalop (s) | TTAntlr4ng (s) |
|---|---|---|---:|---:|---:|---:|---|---:|---:|---:|---:|---:|---:|---:|---:|
| 1 | abb | no | 11 | 100% | 0 | 10 | no | 0.1059 ± 0.001242 | 0.1332 ± 3.992e-05 | 0.002 ± 0 | n.a. | 0.006 ± 0.001155 | 0.003667 ± 0.0003333 | 0.0003333 ± 0.0003333 | n.a. |
