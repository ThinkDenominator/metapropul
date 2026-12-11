# Tabulate subgroup meta-analysis results

Returns full-precision subgroup estimates and the test for subgroup
differences, or formats them as a `gt` table.

## Usage

``` r
table_subgroups(
  object,
  output = c("gt", "data"),
  digits = 3L,
  title = NULL,
  save_as = c("viewer", "docx", "pdf"),
  filename = NULL
)
```

## Arguments

- object:

  Any fitted metapropul meta-analysis object with a subgroup variable.

- output:

  `"gt"` or `"data"`.

- digits:

  Display precision for `output = "gt"`.

- title:

  Optional table title.

- save_as:

  One of `"viewer"`, `"docx"`, or `"pdf"`. Ignored when
  `output = "data"`.

- filename:

  Optional export path.

## Value

A `gt` table, invisibly when saved, or a list containing subgroup
estimates and the subgroup-difference test.
