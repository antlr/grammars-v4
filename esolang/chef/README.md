# Chef Grammar

[Chef](https://esolangs.org/wiki/Chef) is an esoteric programming language
created by David Morgan-Mar in which programs are written to look like
cooking recipes. A Chef program ("recipe") declares a list of ingredients
(the language's variables), optionally states a cooking time and oven
temperature, and then lists a sequence of imperative "Method" statements
that push and pop values on and off stack-like "mixing bowls", eventually
pouring them into "baking dishes" that are printed out by a final "Serves"
statement. A recipe may be followed by auxiliary recipes (sous-chef
subroutines), invoked from the main recipe with "Serve with".

## Source

https://www.dangermouse.net/esoteric/chef.html

## Specification

https://www.dangermouse.net/esoteric/chef.html

The two sample programs bundled with the original specification are also
transcribed into `examples/`: the "Hello World Souffle"
(https://www.dangermouse.net/esoteric/chef_hello.html) and "Fibonacci
Numbers with Caramel Sauce" (https://www.dangermouse.net/esoteric/chef_fib.html)
recipes.

## Notes

This grammar models the textual syntax of Chef recipes (titles, comments,
ingredient lists, cooking time/oven temperature lines, method sentences for
every verb described in the specification, loop constructs, and auxiliary
recipes invoked with "Serve with"). It does not implement Chef's runtime
semantics (stack behaviour of mixing bowls/baking dishes, I/O, or the
numeric/Unicode duality of ingredient values) since that is out of scope for
a parser grammar.

A few simplifications were made, each because the real language leaves these
to run-time/semantic checking rather than to syntax:

* The ingredient list ("Ingredients." section) is parsed without relying on
  newlines as hard separators between ingredient lines (newlines are
  skipped, like all other whitespace). This works for every idiomatic Chef
  recipe, including both official sample programs, because each ingredient
  line in practice starts with a numeral or a measure keyword, which is
  enough to delimit one ingredient from the next. A recipe with two or more
  consecutive ingredient lines that each consist of a bare, unmeasured,
  multi-word name (no leading number and no measure keyword) is not
  supported by this grammar, since nothing would then mark where one
  ingredient name ends and the next begins.
* The word "the" is treated as an optional filler word wherever an
  ingredient name or a mixing-bowl/baking-dish reference appears (e.g. both
  "Put flour into mixing bowl." and "Fold the butter into the mixing bowl."
  parse), matching how the official sample programs actually use it
  inconsistently, even though the specification's literal grammar for some
  statements (e.g. loop start/end) shows "the" as a fixed, non-optional word.
* A loop's closing statement ("Verb [the ingredient] until verbed.") is
  accepted for any closing verb word; the grammar does not check that the
  closing verb is actually a verb-past-tense form of the opening loop's
  verb, since that correspondence is an English-morphology rule, not a
  context-free syntax rule, and grammars-v4 grammars do not implement
  semantic/morphological checks.
* "Serve with auxiliary-recipe." parses the auxiliary recipe's name
  generically as one or more words; the grammar does not check that a
  recipe with that exact title actually appears later in the file, since
  that is a semantic (symbol-resolution) check, not a syntax check.

Entry rule: `program`
