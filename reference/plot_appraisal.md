# Plot critical-appraisal judgements

Appraisal-oriented alias for
[`plot_rob()`](https://thinkdenominator.github.io/metapropul/reference/plot_rob.md).

## Usage

``` r
plot_appraisal(
  rob_data,
  studylab,
  tool,
  domains = NULL,
  missing_action = c("warn", "error", "allow"),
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

  Character string specifying the ROB or appraisal tool. Supported
  values include `"ROB2"`, `"ROBINS-I"`, `"QUADAS2"`, `"QUIPS"`,
  `"ROBIS"`, `"AMSTAR2"`, `"NOS"`, `"GENERIC"`, and `"Custom"`. Detailed
  quantitative appraisal templates include `"NOS_COHORT"`,
  `"NOS_CASE_CONTROL"`, `"JBI_COHORT"`, `"JBI_CASE_CONTROL"`,
  `"JBI_CROSS_SECTIONAL"`, `"JBI_PREVALENCE"`, `"JBI_CASE_SERIES"`,
  `"JBI_QUASI_EXPERIMENTAL"`, `"CASP_RCT"`, `"CASP_COHORT"`,
  `"CASP_CASE_CONTROL"`, and `"CASP_SYSTEMATIC_REVIEW"`. See
  [`list_appraisal_tools()`](https://thinkdenominator.github.io/metapropul/reference/list_appraisal_tools.md).

- domains:

  The judgement columns. When not given: the template's domains for a
  named tool, otherwise every column except the study column. With the
  default tool the judgement scale is recognised from the values (RoB 2,
  ROBINS-I, QUADAS-2, Yes/No/Unclear, NOS stars, Good/Fair/Poor), so
  `plot_rob(rob)` usually needs nothing else.

- missing_action:

  Handling of missing judgements: `"warn"` (default), `"error"`, or
  `"allow"`. Missing cells are displayed in grey when allowed.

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
