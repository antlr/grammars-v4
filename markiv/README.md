# Mark IV Grammar

[Mark IV](https://en.wikipedia.org/wiki/Mark_IV_(software)) was a 1967
fixed-column-card report-generator fourth-generation language (4GL) created
by Informatics Inc. for IBM System/360 mainframes. It was one of the
earliest commercially successful "non-procedural" business
report-generation languages: a user described each file once in a
"dictionary" (via `FD`, `D1`/`D2`, and `Ln` statements), then wrote short
fixed-column statements (`LR`, `ER`, `PR`, `En`, and others) to select,
relate, and report on the data, without writing a procedural program.

## Source

Informatics Inc. (the original 1967 vendor); see also the
[Wikipedia article on Mark IV](https://en.wikipedia.org/wiki/Mark_IV_(software))
for its history and lineage.

## Specification

[CA (Broadcom) VISION:Builder for z/OS Specifications Guide, release 15.0](https://ftpdocs.broadcom.com/cadocs/0/b026321e.pdf)
(also saved locally at `docs/visionbuilder-specifications-guide.pdf`; see the
bookshelf page listing related VISION:Builder documents at
<https://techdocs.broadcom.com/us/en/ca-miscellaneous/legacy_bookshelves_and_pdfs/bookshelves_and_pdfs/bookshelves/ca-vision-builder.html>)

## Notes

**Important honesty caveat:** this grammar is built from the documentation
of Mark IV's modern lineal commercial descendant, **CA (Broadcom)
VISION:Builder for z/OS**, not from a verified copy of the actual 1967
Mark IV syntax. The 1967 original Informatics Inc. manual is not digitized
anywhere online — this was checked exhaustively: a Computer History Museum
PDF titled "The Story of Mark IV" is pure corporate/historical narrative
with zero syntax content, and a 1967 Informatics marketing brochure on
archive.org likewise contains no syntax detail. VISION:Builder uses the
same statement codes (`FD`, `D1`, `D2`, `Ln`, `LR`, `ER`, `PR`, `En`, `Tn`,
and others) in the same fixed-column-card format as the original Mark IV
design, and is the direct commercial continuation of that product line, but
the exact column ranges and options documented here may have evolved over
more than 50 years of the product's life. This grammar is therefore a
documented-necessity substitution for an unavailable primary source, not a
confirmed historical artifact of 1967 Mark IV itself — the same honesty
standard this repository applies to its `opl/`, `clarion/`, and `natural/`
grammars when their own primary sources had gaps.

**Fixed-column simplification:** real Mark IV/VISION:Builder statements are
strict 1-based-column "cards" (e.g. the statement-type code is always at
columns 9-10, a field name at columns 11-18, and so on), closer in spirit to
old fixed-format COBOL or JCL. Enforcing exact column positions token-by-token
in an ANTLR lexer is impractical and would make every example input
byte-for-byte column-sensitive. Instead, this grammar lexes
**whitespace-delimited fields** in statement order (a name, a statement-type
code, then zero or more field tokens, one per line/"card"), which is far more
practical to author and verify while preserving the statement structure and
field order that the real fixed-column layout defines. Example inputs in
`examples/` are therefore whitespace-aligned approximations of real cards,
not exact column-for-column transcriptions. Free-text fields that would
contain embedded spaces in a real card (column headings, field descriptions,
the requestor name) are written here as quoted strings so they tokenize as a
single field.

**Scope:** this grammar explicitly models the `FD`, `D1`, `D2`, `Ln` (`L1`-`L9`),
`LR`, `ER`, `PR`, and `En` (`E1`-`E9`) statement types described in the
Specifications Guide's "Fixed Format Statement Listing" chapter. Every other
two-character statement code found in that chapter (`AA`, `AD`, `BA`, `Bn`,
`BX`, `BY`, `BZ`, `TE`, `Fn`, `Kn`, `Rn`, `Pn`, `Tn`, `Wn`, and others) is
accepted leniently through a generic fallback rule (name + code + fields) so
a full card deck using statement types outside the explicitly modeled subset
still parses, rather than failing outright; their specific field layouts are
not individually validated. ASL (the free-form procedural extension
language invoked between `##PROC`/`##PEND` delimiter lines after an `ER`
statement) is out of scope for this grammar.

Entry rule: `markivFile`
