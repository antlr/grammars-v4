# Generated from trgen <version>
set -e
dotnet clean Test.csproj
rm -rf bin obj
clean_grammar() {
  local stem="$1" origin="$2"
  rm -f -- "${stem}.cs" "$stem.tokens" "$stem.interp" "${stem}Listener.cs" "${stem}BaseListener.cs" "${stem}Visitor.cs" "${stem}BaseVisitor.cs"
  rm -f -- "$origin.tokens" "$origin.interp" "${origin}Listener.cs" "${origin}BaseListener.cs" "${origin}Visitor.cs" "${origin}BaseVisitor.cs"
}
<tool_grammar_tuples:{x |
rm -f -- "<x.GeneratedFileName>"
clean_grammar "<x.GrammarName>" "<x.GrammarNameOriginating>"
} >
