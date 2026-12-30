# Textual WebAssembly Grammar

An ANTLRv4 grammar for the [WebAssembly 3.0 text format](https://webassembly.github.io/spec/core/text/).

The grammar recognizes the Version 3 type forms (including typed references, recursive and sub types, structs, arrays, and packed fields), tags and exception instructions, tail calls, memory64 and multiple memories, bulk memory and table operations, and fixed and relaxed SIMD instruction names. It also treats nested `(@...)` annotations as lexical whitespace, as specified by the text format. The `examples/v3-*.wat` modules exercise these features and have been parsed and validated with `wasm-tools`.

This is a syntax grammar. It does not enforce index bounds, type rules, feature combinations, or other module validation rules. The `OPCODE` production uses the Version 3 instruction vocabulary but its `immediate*` parser rule is broader than the instruction-specific immediate grammar; validate compiled modules with a WebAssembly validator when exact conformance matters. Script assertions are retained for compatibility with existing `.wast` tests.

The grammar was inspired by the reference interpreter in the [WebAssembly specification repository](https://github.com/WebAssembly/spec). The current instruction vocabulary was checked against the [wasm-tools text parser](https://github.com/bytecodealliance/wasm-tools).
