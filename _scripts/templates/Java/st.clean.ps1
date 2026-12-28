# Generated from trgen <version>
# Clean generated files without invoking an ANTLR tool.
function Clear-GeneratedGrammar([string]$stem, [string]$origin) {
    $names = @("${stem}.tokens", "${stem}.interp", "${stem}.java", "${stem}Listener.java", "${stem}BaseListener.java", "${stem}Visitor.java", "${stem}BaseVisitor.java")
    $names += @("${origin}.tokens", "${origin}.interp", "${origin}Listener.java", "${origin}BaseListener.java", "${origin}Visitor.java", "${origin}BaseVisitor.java")
    Remove-Item -LiteralPath $names -Force -ErrorAction SilentlyContinue
}
<tool_grammar_tuples:{x |
Clear-GeneratedGrammar "<x.GrammarName>" "<x.GrammarNameOriginating>"
} >
Remove-Item -Path *.class -Force -ErrorAction SilentlyContinue
exit 0
