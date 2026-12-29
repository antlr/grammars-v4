# OBJ Grammar

[Wavefront OBJ](https://en.wikipedia.org/wiki/Wavefront_.obj_file) is a plain-text
geometry definition file format originally developed by Wavefront Technologies
for its Advanced Visualizer software. It is widely supported by 3D modeling and
rendering tools for exchanging polygonal geometry: vertex positions, texture
coordinates, vertex normals, and face definitions that reference them.

## Source

[Wavefront Technologies](https://en.wikipedia.org/wiki/Wavefront_Technologies)
originated the format; it is now maintained informally through widespread tool
support rather than a single governing body.

## Specification

[Object Files (.obj) — Paul Bourke's file format reference](http://paulbourke.net/dataformats/obj/),
a widely cited mirror of the original Wavefront Technologies format reference.

## Notes

This grammar covers the core geometry statements: `v` (vertex), `vt` (texture
vertex), `vn` (vertex normal), `vp` (parameter space vertex), `f` (face), `l`
(line), `p` (point), `g` (group), `o` (object name), `s` (smoothing group),
`mtllib` (material library reference), and `usemtl` (material reference).
Free-form curve/surface statements (`curv`, `curv2`, `surf`, `cstype`, etc.)
and the full set of rendering-attribute statements are not implemented, since
they are rarely emitted by modern exporters; only the polygonal-geometry
subset of the format is handled.

Entry rule: `objFile`
