# Generated from trgen <version>
set -e
# Clean generated files without invoking an ANTLR tool.
clean_grammar() {
  local stem="$1"
  rm -f -- "$stem.tokens" "$stem.interp" "$stem.ts" "${stem}Listener.ts" "${stem}BaseListener.ts" "${stem}Visitor.ts" "${stem}BaseVisitor.ts" "${stem}.js" "${stem}.js.map" "${stem}.d.ts" "${stem}.d.ts.map" "${stem}Listener.js" "${stem}Listener.js.map" "${stem}Listener.d.ts" "${stem}Listener.d.ts.map" "${stem}BaseListener.js" "${stem}BaseListener.js.map" "${stem}BaseListener.d.ts" "${stem}BaseListener.d.ts.map" "${stem}Visitor.js" "${stem}Visitor.js.map" "${stem}Visitor.d.ts" "${stem}Visitor.d.ts.map" "${stem}BaseVisitor.js" "${stem}BaseVisitor.js.map" "${stem}BaseVisitor.d.ts" "${stem}BaseVisitor.d.ts.map"
}
<tool_grammar_tuples:{x |
clean_grammar "<x.GrammarName>"
} >
rm -rf node_modules package-lock.json
rm -f -- Test.js Test.js.map Test.d.ts Test.d.ts.map
exit 0
