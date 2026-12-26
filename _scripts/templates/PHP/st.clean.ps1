# Generated from trgen <version>
# Clean generated files without invoking an ANTLR tool.
function Clear-GeneratedGrammar([string]$stem) {
    $names = @("${stem}.tokens", "${stem}.interp", "${stem}.php", "${stem}Listener.php", "${stem}BaseListener.php", "${stem}Visitor.php", "${stem}BaseVisitor.php")
    Remove-Item -LiteralPath $names -Force -ErrorAction SilentlyContinue
}
<tool_grammar_tuples:{x |
Clear-GeneratedGrammar "<x.GrammarName>"
} >
Remove-Item -LiteralPath vendor, composer.lock -Recurse -Force -ErrorAction SilentlyContinue
exit 0
