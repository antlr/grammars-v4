# Generated from trgen <version>
set -e
# Clean generated files without invoking an ANTLR tool.
clean_grammar() {
  local stem="$1"
  rm -f -- "$stem.tokens" "$stem.interp" "$stem.js" "${stem}Listener.js" "${stem}BaseListener.js" "${stem}Visitor.js" "${stem}BaseVisitor.js"
}
<tool_grammar_tuples:{x |
clean_grammar "<x.GrammarName>"
} >
rm -rf node_modules package-lock.json
exit 0
