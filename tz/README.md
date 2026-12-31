# tz Database Grammar

The [IANA Time Zone Database](https://www.iana.org/time-zones) ("tz database",
"zoneinfo", or "Olson database") is the standard source of historical and
current time zone and daylight-saving-time rules used by most Unix-like
systems, web browsers, and programming language standard libraries. The
database itself is distributed as a handful of plain-text source files (e.g.
`africa`, `europe`, `northamerica`, `backward`) written in the input format
read by the `zic` time zone compiler. This grammar covers that plain-text
source format: `Rule`, `Zone`, `Link`, `Leap`, and `Expires` lines, plus the
unlabeled continuation lines that follow a `Zone` line's first entry.

## Source

* [IANA Time Zone Database home page](https://www.iana.org/time-zones)
* [Current and historical releases](https://data.iana.org/time-zones/releases/)

## Specification

The authoritative description of the source file format is the `zic(8)` man
page shipped with the tz database distribution:

* [zic(8) — tz database compiler](https://data.iana.org/time-zones/tzdb-2025b/zic.8.txt)
* [zic(8) on man7.org](https://man7.org/linux/man-pages/man8/zic.8.html)

A local copy of the `zic.8.txt` man page this grammar was checked against is
saved at `docs/zic.8.txt`.

## Notes

* Fields on each logical line (`Rule`, `Zone`, `Link`, `Leap`, `Expires`, and
  `Zone` continuation lines) are modeled as a flat sequence of whitespace-
  delimited tokens (`field`), rather than typed sub-fields (year, month,
  day-spec, time-of-day, etc.). The real data uses many different
  field-value shapes across these line types (`lastSun`, `Sun>=8`, `2:00s`,
  `-04:30`, `E%sT`, `max`, `only`, and plain integers), and a single
  `FIELD` lexer rule keeps the grammar focused on the file's line/record
  structure without trying to re-validate every column's semantics.
* `#` begins a comment that runs to the end of the line and is discarded, as
  are blank lines and insignificant whitespace between fields.
* A `Zone` line's unlabeled continuation lines (giving later `UNTIL`-delimited
  periods for the same zone) are attached under that `Zone` line in the parse
  tree as `zoneContinuation` children, matching how `zic` itself associates
  them with the preceding `Zone` line rather than treating them as independent
  top-level records.
* The final line of a file does not need a trailing newline; see
  `examples/no_trailing_newline.tzdata`.

Entry rule: `tzFile`
