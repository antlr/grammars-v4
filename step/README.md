# STEP Grammar

[STEP](https://en.wikipedia.org/wiki/ISO_10303) (ISO 10303, "Standard for the
Exchange of Product model data") is the ISO standard for representing and
exchanging 3D CAD solid-model, assembly, and engineering data between modeling
systems. This grammar covers [ISO 10303-21](https://en.wikipedia.org/wiki/ISO_10303-21),
the "clear text encoding of the exchange structure" -- the plain-text physical
file format (`.step` / `.stp`) that carries the actual entity-instance data of
a STEP exchange file.

## Source

https://www.iso.org/committee/54158.html (ISO/TC 184/SC 4, the committee that
maintains ISO 10303)

## Specification

https://en.wikipedia.org/wiki/ISO_10303-21 describes the format in detail
(HEADER/DATA sections, entity instance naming, parameter syntax, and the
1994/2002/2016 editions). The ISO standard itself, ISO 10303-21:2016, is
behind ISO's paywall; its catalogue page is
https://www.iso.org/standard/63141.html, but that page returned HTTP 403 to
an automated fetch during review (ISO blocks non-browser clients), so it could
not be directly verified here -- it should still work for a human reader.

## Notes

This grammar parses the physical-file *exchange structure* syntax only: the
`ISO-10303-21;` / `HEADER;` / `DATA;` / `END-ISO-10303-21;` section structure,
header records, and entity instances (simple records, complex/subsuper
records, typed parameters, lists, strings, binary literals, enumerations, and
the `$` "not defined" and `*` "redefined" parameter values). It does **not**
parse or validate against any particular EXPRESS schema (e.g. AP203, AP214,
AP242) -- entity/type names (`CARTESIAN_POINT`, `AXIS2_PLACEMENT_3D`, etc.)
are accepted generically as `KEYWORD` tokens, the same way a real Part 21
reader defers that validation to a separate EXPRESS-schema-aware layer. EXPRESS
itself (ISO 10303-11, the schema definition language the entity names are
declared in) is a separate language and out of scope for this grammar.

The `ANCHOR`, `REFERENCE`, and `SIGNATURE` sections (added in the ISO
10303-21:2016 edition 3, and rarely seen in real-world files, which are
almost always just `HEADER` + one `DATA` section) are parsed with the same
generic entity-instance/record shape as `HEADER` and `DATA` rather than their
own precise sub-grammar, since usable real-world examples of these sections
were not available to verify against.

Entry rule: `exchangeFile`
