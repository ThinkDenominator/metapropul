# Summarise critical-appraisal judgements

Summarise critical-appraisal judgements

## Usage

``` r
summarise_appraisal(
  object,
  studylab = NULL,
  tool = NULL,
  domains = NULL,
  missing_action = c("warn", "error", "allow")
)
```

## Arguments

- object:

  An `appraisal_validation` object, or an appraisal data frame.

- studylab:

  Study-label column; recognised when not given (see
  [`plot_rob()`](https://thinkdenominator.github.io/metapropul/reference/plot_rob.md)).

- tool:

  Risk-of-bias or appraisal tool; see
  [`plot_rob()`](https://thinkdenominator.github.io/metapropul/reference/plot_rob.md).

- domains:

  Judgement columns; every other column when not given.

- missing_action:

  Handling of missing judgements: `"warn"` (default), `"error"`, or
  `"allow"`.

## Value

A list containing domain frequencies and percentages and, where
applicable, Newcastle-Ottawa star totals. Missing judgements remain
explicit in the denominator.

## Column names

Every argument that names a column of the data may be given unquoted or
as a string: `studylab = author` and `studylab = "author"` are the same.
A variable that holds a column name (`col <- "author"; studylab = col`)
also works. A bare name that is neither a column nor an object in your
workspace gives an error that says so.
