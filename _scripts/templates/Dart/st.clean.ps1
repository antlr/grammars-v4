# Generated from trgen <version>
# Clean generated files without invoking an ANTLR tool.
function Clear-GeneratedGrammar([string]$stem) {
    $names = @("${stem}.tokens", "${stem}.interp", "${stem}.dart", "${stem}Listener.dart", "${stem}BaseListener.dart", "${stem}Visitor.dart", "${stem}BaseVisitor.dart")
    Remove-Item -LiteralPath $names -Force -ErrorAction SilentlyContinue
}
<tool_grammar_tuples:{x |
Clear-GeneratedGrammar "<x.GrammarName>"
} >
Remove-Item -LiteralPath pubspec.lock, Test.exe -Force -ErrorAction SilentlyContinue
exit 0
