# Tabulate meta-regression results

Creates a publication-ready coefficient table with confidence intervals,
p-values, model metadata, and optional back-transformed moderator
effects.

## Usage

``` r
table_meta_reg(
  object,
  backtransform = TRUE,
  title = NULL,
  save_as = c("viewer", "docx", "pdf"),
  filename = NULL,
  include_tests = TRUE
)
```

## Arguments

- object:

  A `meta_reg` object.

- backtransform:

  Logical; include back-transformed effects when defined.

- title:

  Optional table title.

- save_as:

  One of `"viewer"`, `"docx"`, or `"pdf"`.

- filename:

  Optional output path when saving.

- include_tests:

  Logical; append omnibus and term-level joint moderator tests as a
  source note. This is useful for categorical moderators and
  interactions represented by more than one coefficient.

## Value

A gt table, invisibly when saved.
