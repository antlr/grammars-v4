# Generated from trgen <version>
# Clean generated files without invoking an ANTLR tool.
function Clear-GeneratedGrammar([string]$stem, [string]$origin) {
    $names = @("${stem}.tokens", "${stem}.interp", "${stem}.py", "${stem}Listener.py", "${stem}BaseListener.py", "${stem}Visitor.py", "${stem}BaseVisitor.py")
    $names += @("${origin}.tokens", "${origin}.interp", "${origin}Listener.py", "${origin}BaseListener.py", "${origin}Visitor.py", "${origin}BaseVisitor.py")
    Remove-Item -LiteralPath $names -Force -ErrorAction SilentlyContinue
}
<tool_grammar_tuples:{x |
Clear-GeneratedGrammar "<x.GrammarName>" "<x.GrammarNameOriginating>"
} >
Remove-Item -LiteralPath __pycache__ -Recurse -Force -ErrorAction SilentlyContinue
exit 0
