# Generated from trgen <version>
# Clean generated files without invoking an ANTLR tool.
function Clear-GeneratedGrammar([string]$stem) {
    $names = @("${stem}.tokens", "${stem}.interp", "${stem}.ts", "${stem}Listener.ts", "${stem}BaseListener.ts", "${stem}Visitor.ts", "${stem}BaseVisitor.ts", "${stem}.js", "${stem}.js.map", "${stem}.d.ts", "${stem}.d.ts.map", "${stem}Listener.js", "${stem}Listener.js.map", "${stem}Listener.d.ts", "${stem}Listener.d.ts.map", "${stem}BaseListener.js", "${stem}BaseListener.js.map", "${stem}BaseListener.d.ts", "${stem}BaseListener.d.ts.map", "${stem}Visitor.js", "${stem}Visitor.js.map", "${stem}Visitor.d.ts", "${stem}Visitor.d.ts.map", "${stem}BaseVisitor.js", "${stem}BaseVisitor.js.map", "${stem}BaseVisitor.d.ts", "${stem}BaseVisitor.d.ts.map")
    Remove-Item -LiteralPath $names -Force -ErrorAction SilentlyContinue
}
function Clear-OriginatingGrammar([string]$stem) {
    $names = @("${stem}.tokens", "${stem}.interp")
    foreach ($kind in @('Listener', 'BaseListener', 'Visitor', 'BaseVisitor')) {
        foreach ($ext in @('ts', 'js', 'js.map', 'd.ts', 'd.ts.map')) {
            $names += "${stem}${kind}.${ext}"
        }
    }
    Remove-Item -LiteralPath $names -Force -ErrorAction SilentlyContinue
}
<tool_grammar_tuples:{x |
Clear-GeneratedGrammar "<x.GrammarName>"
Clear-OriginatingGrammar "<x.GrammarNameOriginating>"
} >
Remove-Item -LiteralPath node_modules, package-lock.json -Recurse -Force -ErrorAction SilentlyContinue
Remove-Item -LiteralPath Test.js, Test.js.map, Test.d.ts, Test.d.ts.map -Force -ErrorAction SilentlyContinue
exit 0
