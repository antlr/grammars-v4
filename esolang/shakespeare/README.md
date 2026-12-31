# Shakespeare Programming Language Grammar

The [Shakespeare Programming Language](https://esolangs.org/wiki/Shakespeare_Programming_Language)
(SPL) is an esoteric programming language created by Karl Hasselström and Jon
Åslund in 2001. Its design goal was to make source code that reads like an
Elizabethan stage play: a program is a "play" with a title, a cast of
characters (`Dramatis Personae`), acts and scenes, stage directions such as
`[Enter Romeo and Juliet]`, and dialogue lines in which each character's
"sentences" are the actual statements of the program (assignments phrased as
compliments or insults, arithmetic phrased as "the sum of X and Y",
comparisons and conditional jumps between scenes, I/O phrased as "Speak your
mind."/"Open your heart."/"Listen to your heart."/"Open your mind.", and a
value stack via "Remember"/"Recall").

## Source

* [Esolang wiki: Shakespeare Programming Language](https://esolangs.org/wiki/Shakespeare_Programming_Language)

## Specification

* [Esolang wiki: Shakespeare Programming Language](https://esolangs.org/wiki/Shakespeare_Programming_Language)

The language's original formal specification lived on SourceForge
(`shakespearelang.sourceforge.net`), but that site could not be reached while
building this grammar: `https://shakespearelang.sourceforge.net/report/shakespeare/`
redirects to `shakespearelang.sourceforge.io/report/shakespeare/`, which
returns HTTP 404. `https://sourceforge.net/projects/shakespearelang/` also no
longer hosts the project page. The Esolang wiki page above is therefore used
as the specification reference instead; it documents the same title/cast/
act/scene structure, stage directions, assignment/comparative forms,
arithmetic operation phrases, conditional "If so"/"If not" jumps, and
"Speak your mind."/"Open your heart." I/O forms that this grammar implements.
This grammar's sentence forms were additionally cross-checked against the
`shakespeare.ebnf` grammar bundled with the actively maintained reference
interpreter at [github.com/zmbc/shakespearelang](https://github.com/zmbc/shakespearelang),
since the wiki page itself is a prose summary rather than a formal grammar.

## Notes

SPL has a very large fixed vocabulary: the reference interpreter's grammar
lists well over 100 Shakespeare character names, dozens of positive/negative/
neutral nouns, and dozens of positive/negative/neutral adjectives (each
adjective doubles the magnitude of the noun it modifies, and each noun is
worth +1 or -1). Reproducing every one of those words is not necessary to
faithfully model the language's grammar, so this grammar implements a
representative but real subset of each category (taken from the reference
vocabulary, not invented): about 20 character names (`CHARACTER`), ~20
positive/~20 negative/~15 neutral adjectives, and ~13 positive/~18 negative/
~24 neutral nouns, plus the full set of structural phrases (comparatives,
arithmetic operation phrases, conditionals, goto, stack, and I/O forms).
Adding more words to any vocabulary category only means adding more
alternatives to the corresponding lexer rule; the sentence structure itself
does not change.

Two further, deliberate scope limitations, both noted here so a future
maintainer understands why the grammar is shaped this way:

* Character names are restricted to single-word names (e.g. `Romeo`,
  `Hamlet`, `Macbeth`). The real vocabulary also has multi-word names such as
  "Lady Macbeth" or "King Lear"; these are omitted to keep `characterName`
  simple, since multi-word proper nouns would otherwise need their own
  sub-grammar to avoid colliding with ordinary free text.
* The bare first-person pronoun "I" is not part of the modeled vocabulary
  (`FIRST_PERSON` only recognizes "me"; "myself" remains available via
  `FIRST_PERSON_REFLEXIVE`). A single capital "I" is also a valid Roman
  numeral, and SPL uses Roman numerals for Act/Scene numbers (e.g. `Act I:`).
  Because this is a single combined lexer+parser grammar file (as required),
  rather than a split lexer/parser pair using lexer modes to disambiguate by
  context, the `ROMAN` token always wins that specific collision so that Act
  and Scene numbers parse correctly; "I" as a pronoun is the one real-SPL
  spelling this grammar does not accept.

Free-form text (the title, Act/Scene descriptions, Dramatis Personae
descriptions, and the flavor text after "Recall") is accepted as a loose
sequence of words (`freeText`/`freeWord`) rather than being restricted to any
particular vocabulary, since that text carries no semantic meaning in SPL.

Entry rule: `play`
