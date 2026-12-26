# Generated from trgen <version>
# Clean generated files without invoking an ANTLR tool.
function Clear-GeneratedGrammar([string]$stem) {
    $names = @("${stem}.tokens", "${stem}.interp", "${stem}.java", "${stem}Listener.java", "${stem}BaseListener.java", "${stem}Visitor.java", "${stem}BaseVisitor.java")
    Remove-Item -LiteralPath $names -Force -ErrorAction SilentlyContinue
}
<tool_grammar_tuples:{x |
Clear-GeneratedGrammar "<x.GrammarName>"
} >
Remove-Item -Path *.class -Force -ErrorAction SilentlyContinue
exit 0
