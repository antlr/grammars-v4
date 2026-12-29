# COFF Grammar

The [Common Object File Format (COFF)](https://en.wikipedia.org/wiki/COFF) is a
binary file format for relocatable object code, originally introduced in
System V UNIX and still used today as the object-file format Microsoft's
linker and compiler toolchain consumes (`.obj` files produced by `cl.exe`,
`clang -target *-windows-msvc -c`, `ml64.exe`, etc., and the leading part of
every Windows PE executable and DLL). This grammar targets the Microsoft
variant of COFF, as documented in the PE/COFF specification, since that is
the dialect in active, well-documented use.

This grammar parses the binary **object-file** form of COFF (`IMAGE_FILE_HEADER`
onward): file header, optional header, section headers, section contents,
relocations, the symbol table, and the string table. It does not parse the
MS-DOS stub or `IMAGE_NT_HEADERS` signature that precede the COFF header
inside a full PE executable or DLL; for those, start the input stream at the
COFF file header (the offset given by `e_lfanew` in the DOS header).

## Source

[Microsoft PE/COFF documentation](https://learn.microsoft.com/en-us/windows/win32/debug/pe-format)

## Specification

[PE Format reference, Microsoft Learn](https://learn.microsoft.com/en-us/windows/win32/debug/pe-format) —
see "COFF File Header (Object and Image)", "Section Table (Section Headers)",
"COFF Relocations (Object Only)", "COFF Line Numbers (Deprecated)", "COFF
Symbol Table", and "COFF String Table".

## Notes

This is structural parsing, not full semantic decoding: multi-byte integers
are read as plain unsigned/raw values without interpreting machine type,
characteristics flags, symbol storage classes, relocation types, or
auxiliary symbol record layouts (which vary by storage class and are kept as
undifferentiated bytes, similar to how `clazz/` keeps JVM attribute bodies as
raw bytes rather than decoding every attribute kind).

The grammar reads section raw data, relocations, and line numbers as one
combined block of bytes immediately following the section header table,
sized by summing, for every section, `SizeOfRawData` (only when
`PointerToRawData` is nonzero — a `.bss`-style section with no file content
reports a nonzero `SizeOfRawData` but a zero pointer, and contributes no
bytes), `NumberOfRelocations * 10`, and `NumberOfLinenumbers * 6`. This
matches the byte-for-byte layout that every object file in `examples/` (all
produced by `clang` cross-compiling to COFF targets) actually uses: section
data/relocations/linenumbers appear in section-table order with no gaps,
immediately followed by the symbol table and then the string table. The COFF
format does not *require* this — it is pointer/offset based, and a
hand-written or linker-rearranged file could place these blocks in a
different order, with gaps, padding, or in a non-sequential arrangement —
so this grammar does not seek to each section's
`PointerToRawData`/`PointerToRelocations`/`PointerToLinenumbers` offset the
way a general-purpose COFF reader would. It works for the common case of an
unmodified compiler/assembler output file.

The string table is optional in the grammar (`string_table?`) to allow for
the (rare) case of a file with no trailing string table at all; real-world
object files typically still emit a 4-byte string table whose size field is
`4`, meaning "no strings beyond the size field itself."

Decode input as **ISO-8859-1** so every byte maps to one character without
loss, the same encoding choice `clazz/` uses for the binary Java classfile
grammar this one is structurally modeled on (one token per byte value,
`X00`-`XFF`, defined in `coffLexer.g4`). Unlike the big-endian JVM classfile
format, COFF integers are little-endian; `u2`/`u4` in `coffParser.g4` combine
bytes low-byte-first accordingly.

## Examples

All 11 files in [`examples/`](examples/) are real binary `.obj` files,
produced by cross-compiling the C sources in
[`example-sources/`](example-sources/) with `clang` targeting `x86_64-pc-windows-msvc`,
`i686-pc-windows-msvc`, and `aarch64-pc-windows-msvc` (covering all three
common COFF machine types), at both default and `-O2` optimization, and
exercising functions, global/zero-initialized (`.bss`) data, calls and loops,
`switch` jump tables, floating point, string literals, structs, and
recursion — which in turn vary the number of sections, presence/absence of
relocations, and symbol/string table sizes across the corpus. Regenerate
them from this directory with, e.g.:

```sh
clang -target x86_64-pc-windows-msvc -c example-sources/simple_function.c -o examples/simple_function.obj
```

Entry rule: `coff_file`
