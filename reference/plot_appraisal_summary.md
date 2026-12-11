# Plot a critical-appraisal summary

Appraisal-oriented alias for
[`plot_rob_summary()`](https://thinkdenominator.github.io/metapropul/reference/plot_rob_summary.md).

## Usage

``` r
plot_appraisal_summary(
  rob_data,
  studylab,
  tool,
  domains = NULL,
  as_percent = TRUE,
  missing_action = c("warn", "error", "allow"),
  missing_denominator = c("all", "assessed"),
  title = NULL
)
```

## Arguments

- rob_data:

  A data frame containing study labels and judgement columns.

- studylab:

  The study-label column, unquoted or as a string. When not given it is
  recognised (a column named study/trial/author/label/id, or the first
  text column with unique values).

- tool:

  Character string specifying the ROB or appraisal tool.

- domains:

  The judgement columns. When not given: the template's domains for a
  named tool, otherwise every column except the study column. With the
  default tool the judgement scale is recognised from the values (RoB 2,
  ROBINS-I, QUADAS-2, Yes/No/Unclear, NOS stars, Good/Fair/Poor), so
  `plot_rob(rob)` usually needs nothing else.

- as_percent:

  Logical; if `TRUE`, bars are shown as percentages. If `FALSE`, raw
  counts are shown.

- missing_action:

  Handling of missing judgements: `"warn"` (default), `"error"`, or
  `"allow"`.

- missing_denominator:

  For percentage summaries, `"all"` includes missing judgements as an
  explicit grey segment; `"assessed"` excludes them from each domain
  denominator.

- title:

  Optional plot title. No title is drawn by default.

## Value

A `ggplot2` object.

## Column names

Every argument that names a column of the data may be given unquoted or
as a string: `studylab = author` and `studylab = "author"` are the same.
A variable that holds a column name (`col <- "author"; studylab = col`)
also works. A bare name that is neither a column nor an object in your
workspace gives an error that says so.
