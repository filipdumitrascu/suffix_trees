# suffix_trees

Suffix trees in **Racket**, built functionally and used for fast string queries.

## Stages

| File | What it does |
|---|---|
| `stage1.rkt` | longest common prefix of words; searching a pattern in a suffix tree |
| `stage2.rkt` | building the suffix tree of a text, in two variants: **atomic** (one character per edge) and **compact** (common prefixes merged on one edge) |
| `stage3.rkt` | applications: substring search, **longest common substring** of two texts, repeated substrings of a given length |
| `stage4.rkt` | the same tree built over **lazy streams** instead of lists, so branches are only computed when a query reaches them |

`collection.rkt` hides whether a collection is a list or a stream, so the same algorithms work on both.

## Concepts used

Recursion and accumulators, higher-order functions, lazy evaluation with streams, macros
(`define-syntax-rule`) and abstraction over data representations.

## Run

```bash
racket -i -e '(require "stage3.rkt")'
> (longest-common-substring "banana" "ananas")
```
