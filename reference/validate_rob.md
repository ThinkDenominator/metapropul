# Validate risk-of-bias data

Checks study labels, domain columns, and judgement levels against a
supported risk-of-bias template without creating a plot.

## Usage

``` r
validate_rob(
  rob_data,
  studylab = NULL,
  tool = "GENERIC",
  domains = NULL,
  levels = NULL,
  colours = NULL,
  has_overall = TRUE,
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

- levels:

  Optional allowed levels for a custom tool.

- colours:

  Optional custom colours.

- has_overall:

  Whether a custom tool has an overall judgement.

- missing_action:

  Handling of missing judgements: `"warn"` (default), `"error"`, or
  `"allow"`.

## Value

A list containing the resolved template, validated domains, and a
frequency table of judgements.

## Column names

Every argument that names a column of the data may be given unquoted or
as a string: `studylab = author` and `studylab = "author"` are the same.
A variable that holds a column name (`col <- "author"; studylab = col`)
also works. A bare name that is neither a column nor an object in your
workspace gives an error that says so.
