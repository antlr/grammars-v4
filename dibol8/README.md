# DIBOL-8 Grammar

[DIBOL](https://en.wikipedia.org/wiki/DIBOL) (Digital's Business Oriented
Language) is a COBOL-like business data-processing language created by
Digital Equipment Corporation (DEC) around 1969-70 for small/mid-range
business systems. "DIBOL-8" refers to the original PDP-8 era implementation,
as used under DEC's COS-300 and COS-310 operating systems; a program is
written as a sequence of statement lines split into a Data section (RECORD
field declarations) and, after a PROC statement, a Procedure section of
executable statements (ACCEPT, DISPLAY, GO TO, IF, INIT, XMIT, READ, WRITE,
and so on).

## Source

[Digital Equipment Corporation](https://en.wikipedia.org/wiki/Digital_Equipment_Corporation)

## Specification

[DEC-08-OCOSA-F-D, "COS 300/310 System Reference Manual"](https://mirrorservice.org/sites/www.bitsavers.org/pdf/dec/pdp8/cos-300/DEC-08-OCOSA-F_D_COS_300_310_System_Reference_Manual_Jul75.pdf)
(Digital Equipment Corporation, First Printing, July 1975), Chapter 1
"DIBOL Language" and Appendix I "DIBOL Statement Summary". This is a scanned
copy hosted as a mirror of [bitsavers.org](http://www.bitsavers.org/); the
same file is also indexed directly on bitsavers.org under
`pdf/dec/pdp8/cos-300/`, but that host returned HTTP 403 to automated
fetches while writing this grammar, so the working mirror link is used here.
A local copy is saved at `docs/DEC-08-OCOSA-F-D_COS-300-310_System_Reference_Manual_Jul75.pdf`.

## Notes

This grammar covers the DIBOL-8 language as documented in Chapter 1 of the
COS-300/310 manual: the two-part Data/PROCedure program structure; `RECORD`
field declarations (named and unnamed fields, arrays via a repetition
count, the `,X` overlay option, and the `P`/`D`/`S` field-initialization
options); statement labels (`LABEL, statement`); comments introduced by
`;`; and the full PROCedure-section statement set given in section 1.4:
`ACCEPT`, `CALL`, `CHAIN`, data-manipulation/assignment statements
(including the formatted decimal-to-alpha conversion form and the `#`
rounding operator), `DISPLAY`, `END`, `FINI`, `FORMS`, `GO TO` (both
unconditional and computed forms), `IF` (with the `.EQ./.NE./.LT./.LE./
.GT./.GE.` relational operators), `INCR`, `INIT`, `ON ERROR`, `PROC`,
`READ`, `RETURN`, `START`, `STOP`, `TRACE`/`NO TRACE`, `TRAP`, `WRITE`, and
`XMIT` (including the record-literal form that begins with `"` and ends
with `'`).

Scope limitations:

- DIBOL-8's manually/automatically assigned statement *numbers* (distinct
  from labels, used only for editing and error messages per section 1.1)
  are not part of the language's abstract syntax and are not modeled here;
  none of the example inputs use them.
- Field/data types (`A`*n* alphanumeric vs. `D`*n* decimal) are parsed as a
  generic identifier (`dataType: NUMBER? ID`) rather than validated
  structurally — the grammar does not enforce that a type specifier
  actually starts with `A` or `D`, matching the loose, non-semantic style
  used elsewhere in this project for similar legacy languages.
- The `.AND.`/`.OR.` compound relational forms shown as explicitly
  *illegal* examples in the manual's `IF` statement section are not
  supported, matching the documented language.
- This grammar was built and checked against the scanned manual's Chapter 1
  prose and worked examples (via `pdftotext`, not OCR — the scan's text
  layer was usable directly); it has not been cross-checked against the
  later "Introduction to DIBOL" self-teaching manual or any CTS-300/DIBOL-11
  reference manual, which may show minor dialect differences.

Entry rule: `program`
