# Curl Grammar

[Curl](https://en.wikipedia.org/wiki/Curl_(programming_language)) is a
programming language for rich internet applications. It was designed at MIT
and is now developed by SCSK Corporation. A Curl source file mixes markup and
code: the top level is text, and curly expressions such as `{bold ...}`,
`{define-proc ...}` or `{if ... then ... else ...}` hold formatting and
object-oriented code. Curl is unrelated to the `curl` command-line tool.

## Source

https://www.curlap.com/ (SCSK Corporation, Japanese)

https://www.curl.com/ (downloads, English)

## Specification

The Curl Developer's Guide 8.0, for example the chapter on basic syntax:
https://tech.curlap.com/curlguide/curl/docs/rte/8.0/ja/docs/ja/dguide/basic-syntax.html
(Japanese). The grammar was written from the language chapters of this guide
and from real code published under the Apache License 2.0:

- Curl External Library: https://sourceforge.net/projects/curl-ext/
- Curl Lib: https://sourceforge.net/projects/curlib/

All 357 `.curl` and `.scurl` files of those two libraries (about 178,000
lines) parse without errors.

## Notes

- **Target.** The lexer needs a base class, which is only written for Java
  (`Java/CurlLexerBase.java`), so `desc.xml` lists only the Java target.
- **Text and code.** Which parts of a file are text and which are code depends
  on the name at the head of each curly expression, so the lexer uses modes
  that `CurlLexerBase` switches: `DEFAULT_MODE` (text: the top level and the
  body of heads such as `bold`, `paragraph` or `doc-next`), `CODE`, and `RAW`
  (the body of heads that are not interpreted, such as `stringify` and
  `curl-code`). The text-taking heads are a fixed list in `CurlLexerBase`,
  plus the names defined with `{define-text-proc ...}` in the same file. Text
  procedures defined in other files are read as code.
- **Keywords.** Curl has few reserved words. The name right after `{` decides
  the form (`if`, `for`, `define-class`, ...), `let` / `set` / `def` / `field`
  start a statement only when a name follows them, and words such as `in`,
  `to` or `key` are keywords only in context. `CurlLexerBase` gives the
  keyword token types to identifiers; the parser rule `name` also accepts the
  contextual words.
- **Comments and verbatim strings.** `|| ...`, `|# ... #|`, tagged comments
  (`|tag# ... #tag|`), counted comments (`|20# ... #20|`) and the same forms of
  verbatim strings (`|" ... "|`, `|tag" ... "tag|`, `|15" ... "15|`) are
  supported. Comments and white space go to the hidden channel.
- **Minus.** `-` followed by white space is binary, otherwise it is unary
  (`a - b`, `10 -3`); `a-b` is a single identifier.
- **Macros.** Unknown curly expressions, including macro calls, are parsed by
  the generic rule `call`. Macro patterns and templates (`?name`,
  `?name:identifier`, `?{...}`) are accepted where they appear in real code.
- **Character encoding.** Curl files declare their encoding with
  `{curl-file-attributes character-encoding = "..."}` (UTF-8, Shift_JIS,
  windows-latin-1, ...). The grammar works on characters, so files in other
  encodings must be decoded before they are parsed. The examples are UTF-8.

Entry rule: `file`
