# Generated from trgen <version>
# Clean generated files without invoking an ANTLR tool.
function Clear-GeneratedGrammar([string]$stem) {
    $names = @("${stem}.tokens", "${stem}.interp", "${stem}.js", "${stem}Listener.js", "${stem}BaseListener.js", "${stem}Visitor.js", "${stem}BaseVisitor.js")
    Remove-Item -LiteralPath $names -Force -ErrorAction SilentlyContinue
}
<tool_grammar_tuples:{x |
Clear-GeneratedGrammar "<x.GrammarName>"
} >
Remove-Item -LiteralPath node_modules, package-lock.json -Recurse -Force -ErrorAction SilentlyContinue
exit 0
