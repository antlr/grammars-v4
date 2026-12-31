# Underload Grammar

[Underload](https://esolangs.org/wiki/Underload) is a minimalist, stack-based
esoteric programming language created by David Morgan-Mar. A program is a
sequence of single-character commands and parenthesized "quotations" --
arbitrary, bracket-balanced text pushed onto the stack as a literal string --
operating on an implicit stack of strings.

## Source

* [Esolang wiki: Underload](https://esolangs.org/wiki/Underload)

## Specification

* [Esolang wiki: Underload](https://esolangs.org/wiki/Underload) -- this wiki
  page is the only authoritative description of Underload; there is no
  separate formal specification document or language reference published
  elsewhere.

## Notes

* This grammar implements only the syntactic structure that is actually
  implemented by known Underload interpreters: the eight commands documented
  on the wiki page (`~` swap, `:` duplicate, `!` discard, `*` concatenate,
  `a` enclose, `^` eval, `S` output) and `(...)`-delimited quotations, which
  may nest and may contain arbitrary characters as literal content as long as
  parentheses inside them balance.
* The wiki page also describes an optional convention for escaping the
  reserved characters `[`, `]`, `<`, `>`, and `"` with a leading `"`, but
  notes that "no known interpreter ever ... seems to have implemented any
  part of this other than the rules about parentheses, and this is therefore
  arguably not part of the language." This grammar does not implement that
  escaping convention, consistent with real-world interpreters; those
  characters are accepted as plain literal text within a quotation.
* This grammar models only the lexical and syntactic structure of Underload
  programs (what text is a legal program and how quotations nest); it does
  not implement the language's stack-based execution semantics.
* Whitespace (spaces, tabs, and line breaks) is treated as insignificant and
  skipped everywhere, including inside quotations, since the wiki page does
  not specify whitespace handling and several published example programs are
  formatted across multiple lines for readability.

Entry rule: `program`
