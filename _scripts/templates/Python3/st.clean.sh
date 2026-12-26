# Generated from trgen <version>
set -e
# Clean generated files without invoking an ANTLR tool.
clean_grammar() {
  local stem="$1"
  rm -f -- "$stem.tokens" "$stem.interp" "$stem.py" "${stem}Listener.py" "${stem}BaseListener.py" "${stem}Visitor.py" "${stem}BaseVisitor.py"
}
<tool_grammar_tuples:{x |
clean_grammar "<x.GrammarName>"
} >
rm -rf __pycache__
exit 0
