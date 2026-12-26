# Generated from trgen <version>
set -e
# Clean generated files without invoking an ANTLR tool.
clean_grammar() {
  local stem="$1"
  rm -f -- "$stem.tokens" "$stem.interp" "$stem.dart" "${stem}Listener.dart" "${stem}BaseListener.dart" "${stem}Visitor.dart" "${stem}BaseVisitor.dart"
}
<tool_grammar_tuples:{x |
clean_grammar "<x.GrammarName>"
} >
rm -f -- pubspec.lock Test.exe
exit 0
