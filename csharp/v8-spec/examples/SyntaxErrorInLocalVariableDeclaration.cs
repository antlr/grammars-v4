// SyntaxErrorInLocalVariableDeclaration.cs
// Tests: a syntax error in a local variable declaration. A raw string literal is C# 11, not C# 8,
// so the parser reports errors; to choose what to report, ANTLR evaluates the predicate
// IsLocalVariableDeclaration() again in the context of another rule. The .errors file has the
// expected errors.

class C
{
    void M()
    {
        var s = """raw""";
    }
}
