# Generated from trgen <version>
set -e
# Clean generated files without invoking an ANTLR tool.
clean_grammar() {
  local stem="$1"
  rm -f -- "$stem.tokens" "$stem.interp" "$stem.java" "${stem}Listener.java" "${stem}BaseListener.java" "${stem}Visitor.java" "${stem}BaseVisitor.java"
}
<tool_grammar_tuples:{x |
clean_grammar "<x.GrammarName>"
} >
rm -f -- *.class
exit 0
