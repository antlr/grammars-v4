# Generated from trgen <version>
set -e
# Clean generated files without invoking an ANTLR tool.
clean_grammar() {
  local stem="$1" origin="$2"
  rm -f -- "$stem.tokens" "$stem.interp" "$stem.py" "${stem}Listener.py" "${stem}BaseListener.py" "${stem}Visitor.py" "${stem}BaseVisitor.py"
  rm -f -- "$origin.tokens" "$origin.interp" "${origin}Listener.py" "${origin}BaseListener.py" "${origin}Visitor.py" "${origin}BaseVisitor.py"
}
<tool_grammar_tuples:{x |
clean_grammar "<x.GrammarName>" "<x.GrammarNameOriginating>"
} >
rm -rf __pycache__
exit 0
