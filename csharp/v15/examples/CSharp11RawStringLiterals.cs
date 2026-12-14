// C# 11: raw string literals, interpolated raw string literals and UTF-8 string literals.
class RawStrings
{
    string single = """She said "hi" to {them}.""";
    string multi = """
        <element attr="value">
          {not a hole}
        </element>
        """;
    string moreQuotes = """"
        It may contain """ three quotes.
        """";
    string interpolated = $"""Total: {total,8:F2}""";
    string json = $$"""
        {"name": "{{name}}", "count": {{count}}}
        """;
    string braces = $$"""{{{value}}}""";
    System.ReadOnlySpan<byte> utf8 => "bytes"u8;
    System.ReadOnlySpan<byte> utf8Verbatim => @"c:\bytes"u8;
    System.ReadOnlySpan<byte> utf8Raw => """raw bytes"""u8;
    double total;
    string name;
    int count;
    int value;
}
