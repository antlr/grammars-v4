from pathlib import Path

path = Path("PythonLexer.g4")
source = path.read_text(encoding="utf-8")

header = '@header {\n#include "PythonLexerBase.h"\n}'

if header not in source:
    pos = source.index("}", source.index("tokens {")) + 1
    path.write_text(
        source[:pos] + "\n\n" + header + source[pos:],
        encoding="utf-8"
    )