# Generated from trgen <version>
set -e
# Clean generated files without invoking an ANTLR tool.
clean_grammar() {
  local stem="$1" origin="$2"
  rm -f -- "$stem.tokens" "$stem.interp" "$stem.php" "${stem}Listener.php" "${stem}BaseListener.php" "${stem}Visitor.php" "${stem}BaseVisitor.php"
  rm -f -- "$origin.tokens" "$origin.interp" "${origin}Listener.php" "${origin}BaseListener.php" "${origin}Visitor.php" "${origin}BaseVisitor.php"
}
<tool_grammar_tuples:{x |
clean_grammar "<x.GrammarName>" "<x.GrammarNameOriginating>"
} >
rm -rf vendor composer.lock
exit 0
