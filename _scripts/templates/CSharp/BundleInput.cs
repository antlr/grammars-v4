#nullable enable
using System;
using System.Formats.Tar;
using System.IO;
using System.Text;
using System.Text.RegularExpressions;

internal static class BundleInput
{
    internal static void Read(string pattern, string? stopAfter, Action<string, string> parse)
    {
        using var input = Console.OpenStandardInput();
        Read(input, pattern, stopAfter, parse);
    }

    internal static void Read(Stream input, string pattern, string? stopAfter, Action<string, string> parse)
    {
        if (string.IsNullOrWhiteSpace(pattern))
            throw new ArgumentException("--bundle-glob requires a nonempty pattern.");
        var regex = Glob(pattern.Replace('\\', '/'));
        stopAfter = stopAfter?.Replace('\\', '/');
        using var reader = new TarReader(input, leaveOpen: true);
        TarEntry? entry;
        while ((entry = reader.GetNextEntry()) != null)
        {
            if (entry.EntryType != TarEntryType.RegularFile &&
                entry.EntryType != TarEntryType.V7RegularFile)
                continue;
            var name = entry.Name.Replace('\\', '/');
            if (!regex.IsMatch(name)) continue;
            if (Path.IsPathRooted(name) || Array.IndexOf(name.Split('/'), "..") >= 0)
                throw new InvalidDataException("Unsafe archive member name: " + name);
            var content = "";
            if (entry.DataStream != null)
            {
                using var text = new StreamReader(entry.DataStream, Encoding.UTF8,
                    detectEncodingFromByteOrderMarks: true, leaveOpen: true);
                content = text.ReadToEnd();
            }
            parse(name, content);
            if (name == stopAfter) return;
        }
    }

    private static Regex Glob(string pattern)
    {
        var expression = new StringBuilder("\\A");
        for (var i = 0; i < pattern.Length; i++)
        {
            if (pattern[i] == '*' && i + 1 < pattern.Length && pattern[i + 1] == '*')
            {
                i++;
                if (i + 1 < pattern.Length && pattern[i + 1] == '/')
                {
                    expression.Append("(?:[^/]+/)*");
                    i++;
                }
                else expression.Append(".*");
            }
            else if (pattern[i] == '*') expression.Append("[^/]*");
            else if (pattern[i] == '?') expression.Append("[^/]");
            else expression.Append(Regex.Escape(pattern[i].ToString()));
        }
        return new Regex(expression.Append("\\z").ToString(), RegexOptions.CultureInvariant);
    }
}
