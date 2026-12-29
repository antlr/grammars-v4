# STL Grammar

[STL](https://en.wikipedia.org/wiki/STL_(file_format)) (STereoLithography,
also "Standard Triangle/Tessellation Language") is a simple 3D file format
that describes the surface of a solid as an unstructured triangle mesh,
widely used for 3D printing and computer-aided manufacturing. This grammar
covers the plain-text **ASCII** encoding of STL (`solid` ... `endsolid`,
with `facet normal` / `outer loop` / `vertex` triangle records).

## Source

https://en.wikipedia.org/wiki/STL_(file_format)

## Specification

https://www.fabbers.com/tech/STL_Format -- a reprint of the ASCII/binary STL
syntax description from Marshall Burns' *Automated Fabrication* (1993),
citing the original 3D Systems *StereoLithography Interface Specification*
(October 1989). The Wikipedia article above also documents the ASCII
grammar directly (see its "Format > ASCII" section) and is an easier plain-text
cross-check of the keyword layout, since the fabbers.com page's own syntax
diagram is an embedded image rather than text.

## Notes

Only the ASCII variant is in scope -- binary STL is a fixed-layout binary
format (an 80-byte header, a little-endian triangle count, then 50 bytes per
triangle), not a text grammar, and isn't representable here.

The original 1989 specification says a facet normal's coordinates may carry
a leading `-`, while a vertex's coordinates may not. This grammar is
deliberately more permissive than that: its `FLOAT` token accepts an
optional leading `+`/`-` on every number, in both the normal and the vertex
positions, since real-world ASCII STL files (and most modern tools that
write or read them) routinely use negative vertex coordinates without issue.

`solid`'s trailing name is optional (`header: 'solid' name=IDENTIFIER?`), but
`endsolid`'s name is required by this grammar; the two names are not checked
against each other.

Entry rule: `file_`
