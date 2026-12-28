# Generated from trgen <version>
# Clean generated files without invoking an ANTLR tool.
function Clear-GeneratedGrammar([string]$stem, [string]$origin) {
    $base = $stem.ToLowerInvariant() -replace "(parser|lexer)$", ""
    foreach ($dir in @(".", "parser")) {
        $names = @("${stem}.tokens", "${stem}.interp", "${origin}.tokens", "${origin}.interp", "${base}_lexer.go", "${base}_parser.go", "${base}_listener.go", "${base}_base_listener.go", "${base}_visitor.go", "${base}_base_visitor.go") |
            ForEach-Object { Join-Path $dir $_ }
        Remove-Item -LiteralPath $names -Force -ErrorAction SilentlyContinue
    }
}
<tool_grammar_tuples:{x |
Clear-GeneratedGrammar "<x.GrammarName>" "<x.GrammarNameOriginating>"
} >
Remove-Item -LiteralPath ./<if(os_win)>Test.exe<else>Test<endif> -Force -ErrorAction SilentlyContinue
exit 0
