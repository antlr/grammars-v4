# Generated from trgen <version>
set -e
# Clean generated files without invoking an ANTLR tool.
clean_grammar() {
  local stem="$1"
  rm -f -- "$stem.tokens" "$stem.interp" "$stem.php" "${stem}Listener.php" "${stem}BaseListener.php" "${stem}Visitor.php" "${stem}BaseVisitor.php"
}
<tool_grammar_tuples:{x |
clean_grammar "<x.GrammarName>"
} >
rm -rf vendor composer.lock
exit 0
