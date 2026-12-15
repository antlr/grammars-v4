# Generated from trgen <version>
set -euo pipefail
if [ -f transformGrammar.py ]; then python3 transformGrammar.py; fi
# Galop reads tokenVocab but does not implement caseInsensitive=true.
# Expand ASCII case in affected grammars before generating the lexer/parser.
for grammar in <tool_grammar_files:{g | "<g>" }; separator=" ">; do
    if grep -Eq 'caseInsensitive[[:space:]]*=[[:space:]]*true' "$grammar"; then
        dotnet trash parse "$grammar" |
            dotnet trash xquery -q fold-ascii-case.xq |
            dotnet trash sponge -o . -c
    fi
done
GALOP=${GALOP:-galop}
dotnet trash wdog -t 420 "$GALOP" -o . -package main <tool_grammar_files:{g | "<g>" }; separator=" ">
go build -o <if(os_win)>Test.exe<else>Test<endif> .
