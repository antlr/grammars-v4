# Generated from trgen <version>
set -e
# Clean generated files without invoking an ANTLR tool.
clean_grammar() {
  local name="$1" origin="$2" base
  base="${name,,}"
  base="${base%parser}"
  base="${base%lexer}"
  for dir in . parser; do
    rm -f -- "$dir/$name.tokens" "$dir/$name.interp" \
      "$dir/$origin.tokens" "$dir/$origin.interp" \
      "$dir/${base}_lexer.go" "$dir/${base}_parser.go" \
      "$dir/${base}_listener.go" "$dir/${base}_base_listener.go" \
      "$dir/${base}_visitor.go" "$dir/${base}_base_visitor.go"
  done
}
<tool_grammar_tuples:{x |
clean_grammar "<x.GrammarName>" "<x.GrammarNameOriginating>"
} >
rm -f -- <if(os_win)>Test.exe<else>Test<endif>
exit 0
