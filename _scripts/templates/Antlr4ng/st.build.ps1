# Generated from trgen <version>

if (Test-Path -Path transformGrammar.py -PathType Leaf) {
    & python3 transformGrammar.py
    if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE \}
\}

# The antlr-ng tool and target generators are local to the same project.
# Generation-only runs need these packages too.
& npm install
if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE \}

<tool_grammar_tuples:{x |
$env:TRASH_ANTLR_NG_GRAMMAR = '<x.GrammarFileNameTarget>'
& npx --no-install antlr-ng -c antlr-ng.config.mjs
if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE \}
}>
Remove-Item Env:TRASH_ANTLR_NG_GRAMMAR -ErrorAction SilentlyContinue

if ($env:ANTLR_GENERATION_ONLY -eq '1') { exit 0 \}

& npx --no-install tsc -p tsconfig.json --pretty
exit $LASTEXITCODE
