package main

import (
    "archive/tar"
    "fmt"
    "io"
    "os"
    "path"
    "regexp"
    "strings"
)

// ReadBundle parses regular PAX/tar members matching the same glob syntax as trparse.
// It never writes or extracts the archive.
func ReadBundle(pattern, stopAfter string, parse func(name, text string)) error {
    if strings.TrimSpace(pattern) == "" { return fmt.Errorf("--bundle-glob requires a nonempty pattern") }
    pattern = strings.ReplaceAll(pattern, "\\", "/")
    stopAfter = strings.ReplaceAll(stopAfter, "\\", "/")
    var expression strings.Builder
    expression.WriteByte('^')
    for i := 0; i < len(pattern); i++ {
        switch {
        case pattern[i] == '*' && i+1 < len(pattern) && pattern[i+1] == '*':
            i++
            if i+1 < len(pattern) && pattern[i+1] == '/' {
                expression.WriteString("(?:[^/]+/)*")
                i++
            } else { expression.WriteString(".*") }
        case pattern[i] == '*': expression.WriteString("[^/]*")
        case pattern[i] == '?': expression.WriteString("[^/]")
        default: expression.WriteString(regexp.QuoteMeta(string(pattern[i])))
        }
    }
    expression.WriteString("\\z")
    matcher, err := regexp.Compile(expression.String())
    if err != nil { return err }
    archive := tar.NewReader(os.Stdin)
    for {
        header, err := archive.Next()
        if err == io.EOF { return nil }
        if err != nil { return err }
        if header.Typeflag != tar.TypeReg && header.Typeflag != tar.TypeRegA { continue }
        name := strings.ReplaceAll(header.Name, "\\", "/")
        if !matcher.MatchString(name) { continue }
        if path.IsAbs(name) || path.Clean(name) == ".." || strings.HasPrefix(path.Clean(name), "../") || strings.Contains(name, ":") {
            return fmt.Errorf("unsafe archive member name: %s", name)
        }
        data, err := io.ReadAll(archive)
        if err != nil { return err }
        parse(name, string(data))
        if name == stopAfter { return nil }
    }
}
