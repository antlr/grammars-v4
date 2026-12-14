# Generate WAT examples

`generate_wat.py` compiles freestanding C sources with Clang, then converts the
binary WebAssembly modules to text with WABT's `wasm2wat`. It accepts any number
of `.c` files or glob patterns. Each source must have a distinct basename.

Prerequisites: Python 3, Clang with the `wasm32` target and `wasm-ld`, and
[WABT](https://github.com/WebAssembly/wabt) 1.0.42 or later. Put `clang` and
`wasm2wat` on `PATH`, or pass `--clang` and `--wasm2wat` with their executable
paths. The script uses no C standard library and sets `-mcpu=mvp` to keep the
generated modules within the original WebAssembly instruction set. WABT's
`--disable-annotations` omits custom-section annotations, which this grammar
does not yet parse.

From the `wat` directory, regenerate the checked-in examples with:

```sh
python scripts/generate_wat.py --output-dir examples 'scripts/sources/*.c'
```

The sources cover arithmetic, array access, control flow, and recursion. The
script reports each output path and returns a nonzero status if compilation or
conversion fails. Use `--opt 0`, `--opt 2`, or `--opt 3` to explore different
compiler output.
