# DWARF Grammar

[DWARF](https://en.wikipedia.org/wiki/DWARF) is a standardized binary debugging
data format, used alongside ELF, Mach-O, and PE/COFF object files to carry
source-level debug information (types, variables, line-number mappings, call
frames) for compiled programs. It is the debug format nearly every native
compiler (GCC, Clang/LLVM) emits by default on Unix-like systems and macOS.

This grammar parses the **`.debug_abbrev`** section: the table of
abbreviation declarations that every compilation unit's Debugging
Information Entries (DIEs), stored in `.debug_info`, reference by a numeric
code. Each declaration says, for one abbreviation code, which DWARF tag it
represents (`DW_TAG_subprogram`, `DW_TAG_structure_type`, etc.), whether it
has child DIEs, and the ordered list of (attribute, form) pairs — and
optional `DW_FORM_implicit_const` values — that a DIE using that code
carries.

## Source

[DWARF Standard](https://dwarfstd.org/)

## Specification

[DWARF Debugging Information Format, Version 5](https://dwarfstd.org/doc/DWARF5.pdf) —
see section 7.5.3, "Abbreviations Tables". The byte-level encodings used
throughout (`.debug_abbrev`'s ULEB128/SLEB128 fields) are defined in section
7.6, "Variable Length Data". DWARF versions 2 through 4 use the same
`.debug_abbrev` encoding; version 5 only adds `DW_FORM_implicit_const` as a
possible form, which this grammar also handles.

## Notes

**Scope: `.debug_abbrev` only, not `.debug_info`.** Decoding `.debug_info`
itself — the actual DIE tree — requires looking up each DIE's abbreviation
code in the *matching* abbreviation table (selected by a `.debug_info`
compilation-unit header field, `abbrev_offset`) to learn which forms follow,
since the attribute/form sequence for a given tag is not fixed by the DWARF
format itself; it is declared per abbreviation code, per compilation unit, by
the producer. A context-free grammar for `.debug_info` by itself cannot know
this ahead of time — it is schema information computed from a *different*
section at parse time, not a static grammar property. `.debug_abbrev`, in
contrast, is fully self-contained and statically parseable: its own shape
does not depend on any other section. A real DWARF reader builds a
`.debug_abbrev` table (exactly what this grammar parses) and then uses it,
as a runtime data structure, to drive `.debug_info` decoding — which is a
natural next step for a visitor/listener built on this grammar, but is
outside what the grammar itself expresses.

**Encoding.** Every multi-byte integer in `.debug_abbrev` (abbreviation
codes, tags, attributes, forms, and `DW_FORM_implicit_const` values) is
ULEB128 or SLEB128 — unsigned/signed little-endian base-128 variable-length
— never a fixed-width field. `dwarfParser.g4` decodes both via `uleb128`
and `sleb128` helper rules. Every rule that loops until a value-dependent
terminator (the abbreviation-table-ending zero code; the attribute-list-
ending `(0, 0)` pair) is written with a mandatory first element followed by
a predicate-gated `(...)* ` for the rest, rather than gating the very first
iteration too — see the comment at the top of `dwarfParser.g4` for why: a
loop written as just `(...)* ` with no leading mandatory token is, from
ANTLR's static (predicate-blind) nullability analysis, able to derive the
empty string, and ANTLR refuses to build a `*`/`+` closure around a
possibly-empty body (real infinite-loop risk in general). Requiring a
mandatory first element also happens to match DWARF's actual semantics: a
ULEB128 is always at least one byte, an abbreviation table always has at
least its terminating entry, and an attribute list always has at least its
terminating pair.

Decode input as **ISO-8859-1** so every byte maps to one character without
loss, the same encoding choice `clazz/` and `coff/` use for their binary
grammars (one token per byte value, `X00`-`XFF`, defined in
`dwarfLexer.g4`).

## Examples

All 15 files in [`examples/`](examples/) are real `.debug_abbrev` sections,
extracted from Mach-O object files produced by compiling the C/C++ sources in
[`example-sources/`](example-sources/) with Clang, varying DWARF version
(`-g` for the compiler's default DWARF 5, and `-gdwarf-4`), architecture
(arm64 and x86_64 via `-arch`), and language constructs (function calls and
loops, structs, enums/unions/typedefs, globals and `static` storage,
recursion and floating point, a linked list with a self-referential struct,
and a C++ class hierarchy with virtual methods, which is what exercises
`DW_FORM_implicit_const`) to vary the tag/form combinations that appear.
Regenerate one, e.g., with:

```sh
clang -g -c example-sources/struct.c -o struct.o
python3 - struct.o examples/struct_dwarf5.debug_abbrev <<'EOF'
import struct, sys

data = open(sys.argv[1], "rb").read()
cputype, cpusubtype, filetype, ncmds, sizeofcmds = struct.unpack_from("<iiIII", data, 4)
off = 32
for _ in range(ncmds):
    cmd, cmdsize = struct.unpack_from("<II", data, off)
    if cmd == 0x19:  # LC_SEGMENT_64
        nsects, = struct.unpack_from("<I", data, off + 64)
        sect_off = off + 72
        for _ in range(nsects):
            sectname = data[sect_off:sect_off + 16].rstrip(b"\x00").decode()
            segname = data[sect_off + 16:sect_off + 32].rstrip(b"\x00").decode()
            addr, size, foffset = struct.unpack_from("<QQI", data, sect_off + 32)
            if segname == "__DWARF" and sectname == "__debug_abbrev":
                open(sys.argv[2], "wb").write(data[foffset:foffset + size])
                sys.exit(0)
            sect_off += 80
    off += cmdsize
sys.exit("section not found")
EOF
```

(`dwarfdump --debug-abbrev struct.o`, Apple's bundled tool, prints the decoded
table for a sanity check against the extracted bytes.)

Entry rule: `debug_abbrev`
