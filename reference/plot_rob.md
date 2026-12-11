# Traffic-light plot for risk of bias or study appraisal

Creates a study-by-domain traffic-light plot for risk-of-bias or
critical appraisal judgements.

## Usage

``` r
plot_rob(
  rob_data,
  studylab = NULL,
  tool = "GENERIC",
  domains = NULL,
  levels = NULL,
  colours = NULL,
  has_overall = TRUE,
  missing_action = c("warn", "error", "allow"),
  title = NULL,
  domain_labels = NULL,
  caption = TRUE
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

- levels:

  Optional character vector of allowed judgement levels when
  `tool = "Custom"`.

- colours:

  Optional named character vector of colours when `tool = "Custom"`. If
  omitted, common judgements such as low, some concerns, and high
  receive semantic green, amber, and red colours; unrecognised levels
  receive a distinct qualitative palette.

- has_overall:

  Logical; used only when `tool = "Custom"` to indicate whether an
  overall judgement is expected.

- missing_action:

  Handling of missing judgements: `"warn"` (default), `"error"`, or
  `"allow"`. Missing cells are displayed in grey when allowed.

- title:

  Optional plot title. No title is drawn by default.

- domain_labels:

  Optional character vector with the domain names, named by judgement
  column or one per (non-overall) domain in order. By default the column
  names are used.

- caption:

  Logical; draw the caption that names the tool and spells out the
  domains (default `TRUE`). Domain names longer than 16 characters are
  shown as D1, D2, ... on the axis and written in full in the caption,
  so that a built-in tool's questions never crowd the figure.

## Value

A ggplot2 object.

## Examples

``` r
# \donttest{
rob_df <- data.frame(
  study = c("Study 1", "Study 2", "Study 3"),
  randomisation = c("Low", "High", "Low"),
  blinding = c("Some concerns", "Low", "Low"),
  overall = c("Low", "High", "Low")
)
plot_rob(rob_df)                       # study column, domains and scale recognised

plot_rob(rob_df)

plot_rob(rob_df, domains = c("randomisation", "overall"))   # a subset

# }
```
