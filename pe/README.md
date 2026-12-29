# PE (Portable Executable) Grammar

The [Portable Executable (PE) format](https://en.wikipedia.org/wiki/Portable_Executable)
is the binary file format for executables, DLLs, and object files on Microsoft
Windows (`.exe`, `.dll`, `.sys`, and similar files). It is built on top of
the Common Object File Format (COFF): an `IMAGE_DOS_HEADER` and MS-DOS stub
for backward compatibility, a `PE\0\0` signature, the COFF file header, an
optional header describing the image for the Windows loader, a table of
section headers, and the section data itself. This grammar is the PE
counterpart to [`coff/`](../coff), which parses the plain COFF object-file
form (`IMAGE_FILE_HEADER` onward, no DOS header/stub or PE signature) used
for unlinked `.obj` files.

## Source

[Microsoft PE/COFF documentation](https://learn.microsoft.com/en-us/windows/win32/debug/pe-format)

## Specification

[PE Format reference, Microsoft Learn](https://learn.microsoft.com/en-us/windows/win32/debug/pe-format) —
see "MS-DOS Stub (Image Only)", "Signature (Image Only)", "COFF File Header
(Object and Image)", "Optional Header (Image Only)", "Optional Header
Standard Fields (Image Only)", "Optional Header Windows-Specific Fields
(Image Only)", "Optional Header Data Directories (Image Only)", and
"Section Table (Section Headers)".

## Notes

This is structural parsing, not full semantic decoding. The DOS header and
stub are read as raw bytes (the stub's length is derived from `e_lfanew` in
the DOS header, which gives the file offset of the PE signature); the PE
signature and COFF file header fields are read as plain unsigned values
without interpreting machine type or characteristics flags, following the
same approach as [`coff/`](../coff), which this grammar reuses for its
byte-level lexer (one token per byte value, `X00`-`XFF`) and `u1`/`u2`/`u4`
little-endian integer helpers.

The optional header is decoded more deeply, since it is what distinguishes a
PE image from plain COFF: the `Magic` field selects PE32 vs. PE32+ (the
64-bit variant), which in turn selects 32-bit vs. 64-bit `ImageBase`,
`SizeOfStackReserve`/`SizeOfStackCommit`/`SizeOfHeapReserve`/`SizeOfHeapCommit`,
and whether `BaseOfData` is present at all (PE32+ drops it). The rule always
consumes exactly `SizeOfOptionalHeader` bytes (as declared in the COFF file
header) by measuring how much of that declared size the known fields and
data directories (`NumberOfRvaAndSizes` entries of
`VirtualAddress`/`Size` pairs) actually used, and consuming whatever is left
over as trailing padding — so even a non-standard or truncated optional
header cannot desynchronize the section header table that follows.

Everything after the section header table — section raw data, relocations,
line numbers, any COFF symbol/string table, debug data, the attribute
certificate table, and any trailing overlay — is consumed as one opaque
block to end-of-file rather than reconstructed from each section's file
offset pointers (`PointerToRawData`, `PointerToRelocations`, etc.) or the
data directories that locate the certificate table and debug data; a
correct reconstruction would need that pointer/offset bookkeeping across
rearrangements, gaps, and padding, which this grammar does not attempt — it
only needs to agree on the total byte count, which end-of-file matching
guarantees regardless of internal layout.

Decode input as **ISO-8859-1**, the same encoding choice `coff/` and
`clazz/` use, so every byte maps to one character without loss.

## Examples

All 14 files in [`examples/`](examples/) are real binary PE files, built
from the C sources in [`example-sources/`](example-sources/) with
`clang`/`lld-link` cross-compiling to Windows targets
(`x86_64-pc-windows-msvc`, `i686-pc-windows-msvc`,
`aarch64-pc-windows-msvc`), covering PE32+ (x64, ARM64) and PE32 (x86)
images, a default build and an `-O2` optimized build, a console `.exe` and
an exported-symbol DLL, and C sources that vary functions, global/`.bss`
data, calls and loops, `switch` jump tables, floating point, string
literals, structs, pointer chains, array sorting, and recursion — which in
turn vary the number of sections and the size of each file's data. Each is
linked with `-nostdlib -Wl,-entry:main` (or `-Wl,-noentry -shared` for the
DLL) against no C runtime, so the binaries are minimal and self-contained.
Regenerate one from this directory with, e.g.:

```sh
clang -target x86_64-pc-windows-msvc -fuse-ld=lld -c example-sources/simple_function.c -o /tmp/simple_function.obj
clang -target x86_64-pc-windows-msvc -fuse-ld=lld /tmp/simple_function.obj -o examples/simple_function.exe -nostdlib -Wl,-entry:main
```

Entry rule: `pe_file`
