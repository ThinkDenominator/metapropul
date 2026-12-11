# Validate critical-appraisal data

This is the appraisal-focused counterpart to
[`validate_rob()`](https://thinkdenominator.github.io/metapropul/reference/validate_rob.md).
It validates study labels, required item columns, allowed judgements,
and missing cells. It does not derive an overall judgement or impose an
unpublished quality cut-off. For detailed Newcastle-Ottawa templates it
additionally reports the transparent 0–9 star count.

## Usage

``` r
validate_appraisal(
  rob_data,
  studylab,
  tool,
  domains = NULL,
  missing_action = c("warn", "error", "allow")
)
```

## Arguments

- rob_data:

  A data frame containing study labels and judgements.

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

An object of class `appraisal_validation`, also inheriting from
`rob_validation`. It contains canonical data, frequencies, missing
cells, tool metadata, and (for detailed NOS tools) study-level star
totals.

## Column names

Every argument that names a column of the data may be given unquoted or
as a string: `studylab = author` and `studylab = "author"` are the same.
A variable that holds a column name (`col <- "author"; studylab = col`)
also works. A bare name that is neither a column nor an object in your
workspace gives an error that says so.
