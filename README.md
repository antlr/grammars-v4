Last PR merge build: [![CI](https://github.com/antlr/grammars-v4/actions/workflows/main.yml/badge.svg)](https://github.com/antlr/grammars-v4/actions/workflows/main.yml?query=branch%3Amaster)
Weekly .jar build: [![Weekly JAR](https://github.com/antlr/grammars-v4/actions/workflows/weekly-jar.yml/badge.svg)](https://github.com/antlr/grammars-v4/actions/workflows/weekly-jar.yml?query=branch%3Amaster)
Weekly dev build: [![Weekly Dev](https://github.com/antlr/grammars-v4/actions/workflows/weekly-dev.yml/badge.svg)](https://github.com/antlr/grammars-v4/actions/workflows/weekly-dev.yml?query=branch%3Amaster)

# Grammars-v4

This repository is a collection of formal grammars written for [ANTLR v4](https://github.com/antlr/antlr4).

The root directory name is the all-lowercase name of the language or file format parsed by the grammar. For example, java, cpp, csharp, c, etc.

## Performance

[Grammar total-time table](https://htmlpreview.github.io/?https://github.com/antlr/grammars-v4/blob/master/perf1.html) and [grammar parse-rate table](https://htmlpreview.github.io/?https://github.com/antlr/grammars-v4/blob/master/perf2.html) (both sortable by column header, with drag-to-reorder columns and CSV, Excel, TSV, and JSON report exports). Excel exports put the summary and results on separate sheets; CSV and TSV exports place the summary above the results table.

The performance tables also accept a query over the complete Results table, including hidden columns. For example:

```text
select(`Grammar Name`, TTCSharp, Ambiguities)
where (`Grammar Name` =~ "^sql/" && TTCSharp >= 1) || Ambiguities > 0
```

This filters rows and displays the named columns. Use `not`, `&&`, `||`, parentheses, `=`, `!=`, `=~` (regular expression), numeric comparisons, `between ... and ...`, and `is missing`. Numeric comparisons use the measured value before `±`; `n.a.` is missing. Leave out `select(...)` to retain the current column visibility choices, or press Reset to restore all rows.

Apply also puts the query in a URL fragment, `#select=...`. Copy the page URL to share the selected view, or use one of the example links above the Results table. Opening a selection URL restores the query; Reset removes the fragment. Older `#query=...` links still work.

The `Left-Factorable` column reports whether `factor-common-ends.xq` rewrites
at least one rule in the grammar's `.g4` files. Run
`bash test-tps.sh --left-factorable-only` to refresh this column in both reports
without rerunning the timed benchmarks.

## FAQ

Please refer to the [grammars-v4 Wiki](https://github.com/antlr/grammars-v4/wiki)

## Code of Conduct

Please refer to [House Rules](https://github.com/antlr/grammars-v4/blob/master/House_Rules.md)
