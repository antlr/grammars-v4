# Generated from trgen <version>
# Clean generated files without invoking an ANTLR tool.
function Clear-GeneratedGrammar([string]$stem, [string]$origin) {
    $names = @("${stem}.tokens", "${stem}.interp", "${stem}.php", "${stem}Listener.php", "${stem}BaseListener.php", "${stem}Visitor.php", "${stem}BaseVisitor.php")
    $names += @("${origin}.tokens", "${origin}.interp", "${origin}Listener.php", "${origin}BaseListener.php", "${origin}Visitor.php", "${origin}BaseVisitor.php")
    Remove-Item -LiteralPath $names -Force -ErrorAction SilentlyContinue
}
<tool_grammar_tuples:{x |
Clear-GeneratedGrammar "<x.GrammarName>" "<x.GrammarNameOriginating>"
} >
Remove-Item -LiteralPath vendor, composer.lock -Recurse -Force -ErrorAction SilentlyContinue
exit 0
