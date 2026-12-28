# Generated from trgen <version>
set -e
# Clean generated files without invoking an ANTLR tool.
clean_grammar() {
  local stem="$1" origin="$2"
  rm -f -- "$stem.tokens" "$stem.interp" "$stem.java" "${stem}Listener.java" "${stem}BaseListener.java" "${stem}Visitor.java" "${stem}BaseVisitor.java"
  rm -f -- "$origin.tokens" "$origin.interp" "${origin}Listener.java" "${origin}BaseListener.java" "${origin}Visitor.java" "${origin}BaseVisitor.java"
}
<tool_grammar_tuples:{x |
clean_grammar "<x.GrammarName>" "<x.GrammarNameOriginating>"
} >
rm -f -- *.class
exit 0
