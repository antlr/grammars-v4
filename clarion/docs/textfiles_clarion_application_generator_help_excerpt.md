# Source: textfiles.com / discmaster mirror, Clarion Application Generator help text (1994)

Fetched via https://discmaster.textfiles.com/view/9344/Shareware%20Overload%20Trio%20Volume%202%20(Chestnut%20CD-ROM).ISO/dir42/c7105.zip/CLARION.TXT
on 2026-12-29. `discmaster.textfiles.com` serves plain-text/HTML extracts
of shareware CD-ROM archives with no login wall; this file is a genuine
1994 Clarion "Application Generator" (template/code-gen tool) help-text
export, not a modern reconstruction. It predates the Windows/Clarion 6+
structured syntax this grammar otherwise targets, so it is used here only
as supporting, cross-checked evidence for PICTURE-style format tokens and
a handful of statement/function names, not as the primary source for
control-structure syntax.

Confirmed fragments (quoted/paraphrased from the fetched text):

- `SETMOUSE(1,1)` appears in a program's Global `CODE` section.
- PICTURE/format tokens: `@N6v2` (numeric with implied decimal), `@N6.2`
  (numeric with explicit decimal point), `@D1`/`@D2` (date formats),
  `@T1`/`@T2` (time formats).
- Field-prefix naming convention: local variables as `LOC:Message`,
  `LOC:Page`; global variables as `GLO:FileSpec`, `GLO:InsertMsg`.
- `CASE SELECTED()` and `CASE FIELD()` referenced as real structures used
  inside generated embed points.
- `IF UpdateSuccessful = True` / `DO InitializeTotals` / `ELSE` / `END` --
  an `IF`/`ELSE`/`END` block using `=` for equality comparison.
- File-open mode constants described as hex values (`42h` shared,
  `22h` exclusive) passed to `OPEN()`.
- `SET(key,key)`, `ADD(File)`, `ERRORCODE()`, `PRIMARY file driver does
  not support LOGOUT()` (a real runtime error string).
