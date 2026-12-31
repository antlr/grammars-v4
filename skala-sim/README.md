# SKALA-SIM Grammar

**This is not a grammar for the real SKALA computer that monitored the Chernobyl
nuclear reactor in 1986.** The real SKALA/V-3M instruction set and software were
never publicly released, no source code or formal language specification for them
is known to survive outside (if anywhere) classified or lost Soviet archives, and
multiple independent attempts to locate one during this grammar's research turned
up nothing.

Instead, this grammar models the operator-console command codes and printed-output
formats documented by **SKALA Simulator**, an open-source interactive reconstruction
of SKALA's operator console and the RBMK-1000 core it monitored. That project's own
training manual is explicit that most of its code table, and much of its wording, is
the project's own 2020s invention, built from the Chornobyl Family video series,
INSAG-7, Karpan's writings, and a surviving DREG printout — not a recovered
historical artifact. So this grammar is, at best, two removes from the real 1986
SKALA: a grammar for a 2020s hobbyist reconstruction of a device whose own real
software was never published.

## Source

[SKALA Simulator](https://github.com/renderedsheep/skala-simulator) — an interactive
reconstruction of the Chernobyl unit 4 process computer and its RBMK-1000 core.

## Specification

[SKALA Simulator Training Manual](https://github.com/renderedsheep/skala-simulator/blob/main/docs/SKALA-Training-Manual.md)
(Fernand Gouveia, October 2026, version 3.3) — the document this grammar's command
codes and output-line formats were taken from. A local copy is saved at
`docs/SKALA-Training-Manual.md`.

## Notes

**What's real (per the simulator project's own manual) vs. invented by this grammar:**

- The 7-character request-code structure (column 1: Cyrillic system letter;
  column 2: part digit; column 3: Latin quantity letter; columns 4-7: component/place
  digits in octal) is as documented in the manual. A handful of the codes it lists
  are themselves sourced from the Chornobyl Family video reconstruction (e.g.
  `П0N0000`, `Т0N7100`, `К0S0000`, `К5N0000`, `К0S`/`К0G`/`К0N` channel codes); the
  manual marks the rest explicitly as "invented" by the simulator project.
- The teletype alarm line (`hh.mm.ss АВАР ЗАЩИТА 5`), the teletype setpoint line
  (`hh.mm.ss <code> <setpoint-type> ВОЗН|СНЯТ <value> <unit> <signed-percent>%`), the
  DREG cycle header (`№<n>Д`) and signal lines (`=0`/`=1` prefix), the PRIZMA
  "ОЗР МЕНЕЕ <n>" flag, and the regulator log (`<n> ПК-ВВЕРХ`/`ПК-ВНИЗ`) are all
  documented output formats from the manual, though the manual itself says the
  exact 1986 wording may have differed and that its setpoint-line wording is its
  own invention.
- **The `REQUEST`/`WRITE`/`RUN`/`INTERRUPT` command statements are this grammar's
  own textual transcript convention, not a recovered or documented typed-command
  syntax.** The real (and the simulated) console has no typed command language at
  all — an operator presses one physical key per code column on a request keypad,
  then separate mode/action keys (`ПРМ`, `ИЗМ`, `ЗАП`, `ЗАМЕР`, `ЗАПУСК`,
  `ПРЕРЫВ`, etc.) to act on it. This grammar invents English verb keywords
  (`REQUEST`/`SET`, `WRITE`, `RUN PROGRAM`/`SUBPROGRAM`, `INTERRUPT PROGRAM`) purely
  so a console session can be written down as parseable text at all.

**Scope limitations:**

- Only the request-code and setpoint-write keypad flows, the program run/interrupt
  controls, and the five documented output-line formats are modeled. The manual
  also describes a request keypad's letter-by-letter entry/backspace/escape
  interaction and several other console controls (`ПП`/`АП`/`ПС`/`АС` setpoint-type
  selection *display*, `ЗАМЕР 1`/`ЗАМЕР 2`) that aren't modeled as their own syntax
  here — see the manual for the full console interaction model.
- One raw DREG signal-code example in the manual (`К06L005 =1`) doesn't actually fit
  the documented 7-character request-code column pattern (it has two digits before
  its quantity letter instead of one). Rather than silently "fixing" that
  inconsistency, `dregSignalStmt` accepts either a well-formed `CODE` or a generic
  `TEXT` token after a `=0`/`=1` signal value, so both the well-formed codes and this
  one irregular example from the source material parse.
- Gas-system codes mentioned in the manual (`Я0G4211`, `Я0P4211`, `Я0P4311`) are
  structurally valid under this grammar's `CODE` rule but the manual itself says that
  subsystem "is not modelled" by the simulator, so no example uses them.

Entry rule: `session`
