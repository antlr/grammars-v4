# Generated from trgen <version>
$(& dotnet clean Test.csproj; $status = $LASTEXITCODE) | Write-Host
$(& Remove-Item bin -Recurse -Force ) 2>&1 | Out-Null
$(& Remove-Item obj -Recurse -Force ) 2>&1 | Out-Null
function Clear-GeneratedGrammar([string]$generated, [string]$stem, [string]$origin) {
    $names = @($generated, "${stem}.cs", "${stem}.tokens", "${stem}.interp", "${stem}Listener.cs", "${stem}BaseListener.cs", "${stem}Visitor.cs", "${stem}BaseVisitor.cs")
    $names += @("${origin}.tokens", "${origin}.interp", "${origin}Listener.cs", "${origin}BaseListener.cs", "${origin}Visitor.cs", "${origin}BaseVisitor.cs")
    Remove-Item -LiteralPath $names -Force -ErrorAction SilentlyContinue
}
<tool_grammar_tuples:{x |
Clear-GeneratedGrammar "<x.GeneratedFileName>" "<x.GrammarName>" "<x.GrammarNameOriginating>"
} >
exit 0
