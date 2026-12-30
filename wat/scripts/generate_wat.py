#!/usr/bin/env python3
"""Compile freestanding C sources to WebAssembly text modules."""

import argparse
import glob
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile


def tool(value: str, description: str) -> str:
    found = shutil.which(value)
    if found is None:
        raise ValueError(f"{description} not found: {value}")
    return found


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("sources", nargs="+", help="freestanding C source files or globs")
    parser.add_argument("-o", "--output-dir", type=Path, default=Path("."))
    parser.add_argument("--clang", default="clang", help="Clang executable (default: clang)")
    parser.add_argument("--wasm2wat", default="wasm2wat", help="WABT converter (default: wasm2wat)")
    parser.add_argument("--opt", choices=("0", "1", "2", "3", "s", "z"), default="1")
    args = parser.parse_args()

    try:
        clang = tool(args.clang, "Clang")
        wasm2wat = tool(args.wasm2wat, "wasm2wat")
        sources = [Path(name).resolve(strict=True)
                   for pattern in args.sources for name in glob.glob(pattern)]
        if not sources:
            raise ValueError("no source files matched")
        if any(source.suffix.lower() != ".c" for source in sources):
            raise ValueError("all inputs must be .c files")
        if len({source.stem for source in sources}) != len(sources):
            raise ValueError("source basenames must be unique")

        args.output_dir.mkdir(parents=True, exist_ok=True)
        for source in sources:
            destination = args.output_dir / (source.stem + ".wat")
            with tempfile.TemporaryDirectory() as tmp:
                wasm = Path(tmp) / (source.stem + ".wasm")
                wat = Path(tmp) / destination.name
                subprocess.run(
                    [clang, "--target=wasm32", "-mcpu=mvp", f"-O{args.opt}",
                     "-nostdlib", "-Wl,--no-entry", "-Wl,--export-all",
                     str(source), "-o", str(wasm)],
                    check=True,
                )
                subprocess.run([wasm2wat, "--disable-annotations", str(wasm),
                                "-o", str(wat)], check=True)
                shutil.copyfile(wat, destination)
            print(destination)
    except (OSError, ValueError, subprocess.CalledProcessError) as error:
        print(f"generate_wat.py: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
