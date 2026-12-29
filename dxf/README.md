# DXF Grammar

[DXF](https://en.wikipedia.org/wiki/AutoCAD_DXF) (Drawing Exchange Format) is
Autodesk's tagged-data CAD file format, used to exchange 2D/3D drawing data
(headers, tables, blocks, and entities such as lines, circles, arcs, text,
and polylines) between AutoCAD and other CAD applications. This grammar
covers the plain-text ASCII encoding of DXF.

## Source

https://en.wikipedia.org/wiki/AutoCAD_DXF

## Specification

https://images.autodesk.com/adsk/files/autocad_2012_pdf_dxf-reference_enu.pdf
-- Autodesk's own "AutoCAD 2012 DXF Reference" (confirmed as a genuine
Autodesk PDF, not just by filename: its title page reads "AutoCAD 2012 / DXF
Reference", February 2011). Newer per-release DXF reference pages are also
published under https://help.autodesk.com/, but that site renders its
content via JavaScript and could not be verified by a plain fetch, so the
archived 2012 PDF above is the link used here.

## Notes

An ASCII DXF file is a flat stream of (group code, value) pairs, one value
per line, where the group code's own line always comes first. All of a DXF
file's higher-level structure -- sections, tables, blocks, entities, and
objects -- is encoded purely through these pairs (for example, group code
`0` with value `SECTION`/`ENDSEC` marks section boundaries, and group code
`0` with an entity name like `LINE`/`CIRCLE`/`TEXT` starts an entity record).
This grammar deliberately parses only that generic pair structure
(`groupcode NL value NL?`) rather than enforcing which group codes are legal
in which section/entity context -- DXF's own real-world dialect variation
across AutoCAD versions, plus extension entity data from third-party
applications, makes a fully validating grammar impractical, and the generic
pair structure is what every DXF file actually has in common.

The example files were originally adapted from the sample DXF collection at
https://people.math.sc.edu/Burkardt/data/dxf/dxf.html (verified reachable;
note this is a sample-data page, not a specification).

Entry rule: `dxf`
