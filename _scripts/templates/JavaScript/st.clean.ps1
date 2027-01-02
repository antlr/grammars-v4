# Generated from trgen <version>
# Clean generated files without invoking an ANTLR tool.
function Clear-GeneratedGrammar([string]$stem, [string]$origin) {
    $names = @("${stem}.tokens", "${stem}.interp", "${stem}.js", "${stem}Listener.js", "${stem}BaseListener.js", "${stem}Visitor.js", "${stem}BaseVisitor.js")
    $names += @("${origin}.tokens", "${origin}.interp", "${origin}Listener.js", "${origin}BaseListener.js", "${origin}Visitor.js", "${origin}BaseVisitor.js")
    Remove-Item -LiteralPath $names -Force -ErrorAction SilentlyContinue
}
<tool_grammar_tuples:{x |
Clear-GeneratedGrammar "<x.GrammarName>" "<x.GrammarNameOriginating>"
} >
Remove-Item -LiteralPath node_modules, package-lock.json -Recurse -Force -ErrorAction SilentlyContinue
exit 0
