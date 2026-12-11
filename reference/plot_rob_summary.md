# Summary plot for risk of bias or study appraisal

Creates a stacked summary plot showing the distribution of judgement
levels across domains.

## Usage

``` r
plot_rob_summary(
  rob_data,
  studylab = NULL,
  tool = "GENERIC",
  domains = NULL,
  levels = NULL,
  colours = NULL,
  has_overall = TRUE,
  as_percent = TRUE,
  missing_action = c("warn", "error", "allow"),
  missing_denominator = c("all", "assessed"),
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

  Character string specifying the ROB or appraisal tool.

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

  Logical; used only when `tool = "Custom"`.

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

## Column names

Every argument that names a column of the data may be given unquoted or
as a string: `studylab = author` and `studylab = "author"` are the same.
A variable that holds a column name (`col <- "author"; studylab = col`)
also works. A bare name that is neither a column nor an object in your
workspace gives an error that says so.

## Examples

``` r
# \donttest{
rob_df <- data.frame(
  study = c("Study 1", "Study 2", "Study 3"),
  randomisation = c("Low", "High", "Low"),
  blinding = c("Some concerns", "Low", "Low"),
  overall = c("Low", "High", "Low")
)
plot_rob_summary(rob_df)                       # percentages per domain

plot_rob_summary(rob_df, as_percent = FALSE)   # counts

# }
```
