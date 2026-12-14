# Generated from trgen <version>
$ErrorActionPreference = "Stop"
$PSNativeCommandUseErrorActionPreference = $true
if (Test-Path -LiteralPath transformGrammar.py) { python3 transformGrammar.py; if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE } }
# Fold ASCII case for lexers using caseInsensitive=true, which Galop does not implement.
foreach ($grammar in @(<tool_grammar_files:{g | "<g>" }; separator=",">)) {
    if (Select-String -LiteralPath $grammar -Pattern 'caseInsensitive\s*=\s*true' -Quiet) {
        dotnet trash parse $grammar |
            dotnet trash xquery -q fold-ascii-case.xq |
            dotnet trash sponge -o . -c
    }
}
$galop = if ($env:GALOP) { $env:GALOP } else { 'galop' }
& dotnet trash wdog -t 420 $galop -o . -package main <tool_grammar_files:{g | "<g>" }; separator=" ">
if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
& go build -o <if(os_win)>Test.exe<else>Test<endif> .
exit $LASTEXITCODE
