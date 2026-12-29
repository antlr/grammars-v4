# LaTeX Grammar

[LaTeX](https://en.wikipedia.org/wiki/LaTeX) is a document preparation system
and markup language built on top of Donald Knuth's TeX typesetting system.
It is widely used for scientific and technical documents because of its
strong support for typesetting mathematics, cross-references, bibliographies,
and structured documents.

## Source

[The LaTeX Project](https://www.latex-project.org/) is the organization that
maintains the LaTeX format and its documentation.

## Specification

[LaTeX2e: An unofficial reference manual](https://latexref.xyz/) is the most
complete and actively maintained reference for LaTeX2e's commands and
environments. The LaTeX Project also publishes the canonical
[LaTeX2e unofficial reference manual source and documentation](https://www.latex-project.org/help/documentation/)
page, which links to the same manual and to `usrguide.pdf`.

## Notes

LaTeX (via TeX) is not a context-free language in the general case: the
meaning of a token can depend on the current category-code table, and macros
can redefine syntax at read time (verbatim environments, catcode changes in
packages, etc.). This grammar instead models the token-level structure that
essentially every real-world LaTeX document shares, independent of which
macros or packages are loaded:

- Control words (`\section`, `\textbf`, ...), control symbols (`\\`, `\%`,
  `\$`, `\&`, `\_`, `\{`, `\}`, `\~`, `\^`, `\#`), and starred variants
  (`\section*`).
- `\begin{name}...\end{name}` environments, with an optional `[...]` argument
  and any number of `{...}` arguments right after `\begin{name}`.
- Commands followed immediately by any number of optional `[...]` arguments
  and mandatory `{...}` arguments (`\includegraphics[width=...]{file}`).
  This is a syntactic simplification: the grammar does not know each macro's
  real arity, so it greedily attaches adjacent bracket/brace groups as that
  command's arguments rather than enforcing a fixed, per-macro argument
  count.
- Math shifts: `$...$`, `$$...$$`, `\(...\)`, and `\[...\]`.
- `%` line comments.

Known limitations, since catcode-sensitive lexing is out of scope for a
single ANTLR grammar:

- `verbatim`/`lstlisting`-style environments are **not** special-cased, so
  their contents are still tokenized as ordinary LaTeX (backslashes, braces,
  etc. inside them are treated as LaTeX syntax rather than literal text).
  Example inputs here avoid such environments for that reason.
- `\begin`/`\end` environment names are not checked for matching; the
  grammar accepts any two environment-name tokens there.
- Whitespace and paragraph breaks are folded into plain `TEXT` tokens and
  are not otherwise distinguished.

Entry rule: `latexFile`
