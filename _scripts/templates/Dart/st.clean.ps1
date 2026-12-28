# Generated from trgen <version>
# Clean generated files without invoking an ANTLR tool.
function Clear-GeneratedGrammar([string]$stem, [string]$origin) {
    $names = @("${stem}.tokens", "${stem}.interp", "${stem}.dart", "${stem}Listener.dart", "${stem}BaseListener.dart", "${stem}Visitor.dart", "${stem}BaseVisitor.dart")
    $names += @("${origin}.tokens", "${origin}.interp", "${origin}Listener.dart", "${origin}BaseListener.dart", "${origin}Visitor.dart", "${origin}BaseVisitor.dart")
    Remove-Item -LiteralPath $names -Force -ErrorAction SilentlyContinue
}
<tool_grammar_tuples:{x |
Clear-GeneratedGrammar "<x.GrammarName>" "<x.GrammarNameOriginating>"
} >
Remove-Item -LiteralPath pubspec.lock, Test.exe -Force -ErrorAction SilentlyContinue
exit 0
