# Forest plot for meta-analysis results

Draws a publication-ready forest plot from any fitted metapropul model.
`forest_meta(fit)` needs nothing else; every other argument changes one
thing and is named for it.

## Usage

``` r
forest_meta(
  x,
  title = NULL,
  footer = NULL,
  study = NULL,
  events = NULL,
  total = NULL,
  mean = NULL,
  sd = NULL,
  person_time = NULL,
  experimental = NULL,
  control = NULL,
  effect = NULL,
  ci = NULL,
  weight = NULL,
  pooled = NULL,
  prediction = NULL,
  axis = NULL,
  subgroup = NULL,
  events_experimental = NULL,
  events_control = NULL,
  total_experimental = NULL,
  total_control = NULL,
  mean_experimental = NULL,
  mean_control = NULL,
  sd_experimental = NULL,
  sd_control = NULL,
  heterogeneity = NULL,
  pooled_totals = NULL,
  digits = NULL,
  digits_weight = NULL,
  digits_mean = NULL,
  digits_sd = NULL,
  colour = NULL,
  colour_diamond = NULL,
  colour_prediction = NULL,
  sort = NULL,
  rob = NULL,
  ...
)
```

## Arguments

- x:

  A fitted metapropul meta-analysis object.

- title:

  Plot title. None by default.

- footer:

  One line of text under the plot. None by default.

- study, events, total, mean, sd, person_time:

  Column headers (strings). Only the columns the model has are drawn; a
  header for a column the model does not have is ignored.

- experimental, control:

  Group headers over the two arms (two-group models).

- effect:

  Header of the effect column and of the graph ("Odds Ratio",
  "Proportion", ...).

- ci:

  Header of the interval column.

- weight:

  Header of the weight column, or `FALSE` to hide it.

- pooled:

  Text of the pooled row ("Total (95% CI)"), or `FALSE` to draw study
  rows only (no pooled diamond).

- prediction:

  Text of the prediction-interval row, or `FALSE` to hide the prediction
  interval.

- axis:

  Label under the x axis.

- subgroup:

  Heading used for the subgroup blocks.

- events_experimental, events_control, total_experimental,
  total_control, mean_experimental, mean_control, sd_experimental,
  sd_control:

  Arm-specific headers; they win over `events`, `total`, `mean` and `sd`
  for that arm.

- heterogeneity:

  `FALSE` hides the heterogeneity line.

- pooled_totals:

  `FALSE` hides the totals in the pooled row.

- digits:

  Decimals shown for estimates and intervals. The fitted numbers are
  unchanged.

- digits_weight, digits_mean, digits_sd:

  Decimals for weights, means and standard deviations.

- colour:

  Colour of the study squares and the pooled diamond.

- colour_diamond:

  Colour of the pooled diamond when it should differ from `colour`.

- colour_prediction:

  Colour of the prediction-interval bar.

- sort:

  Row order: `"effect"`, `"study"` (A to Z), `"weight"`, `"data"` (as
  supplied), or a vector to sort by. The package default keeps the order
  used by 'meta'.

- rob:

  A data frame of risk-of-bias judgements, one row per study and one
  column per domain, to draw as coloured cells beside the plot. The
  study column, the domains and the judgement scale are recognised
  automatically; see the "Risk of bias" section for the settings.

- ...:

  Anything else is passed to
  [`forest.meta`](https://rdrr.io/pkg/meta/man/forest.meta.html) (for
  example `xlim`, `layout`, `label.e`) and overrides the metapropul
  default of the same name. Also `save_as` (`"pdf"`, `"png"`, `"tiff"`),
  `filename`, `width` and `height` for export, and the risk-of-bias
  settings below when `rob` is given.

## Value

Invisibly returns `TRUE`.

## Details

The class-specific method preserves the original fitted model, including
subgroup estimates, tau-squared estimator, and random-effects confidence
method. Plot width, height, font size, and row spacing are selected from
the study count. Large plots grow vertically rather than dropping study
rows; automatic typography remains readable for plots containing up to
200 studies. Explicit `width` or `height` values override the
corresponding automatic decision. PDF export is recommended when
individual study rows must remain readable at large study counts.

[`forest_labels`](https://thinkdenominator.github.io/metapropul/reference/forest_labels.md)`(x)`
lists the default headers of a model, so you can see what is there to
rename.

## Risk of bias

`forest_meta(fit, rob = rob)` adds one coloured cell per domain to the
right of the plot, with the tool named in the column heading ("Risk of
bias (RoB 2)") and a one-line key underneath naming the domains (A, B,
...; O for the overall judgement) and the judgement symbols. The table
is usually the one written by
[`appraisal_template`](https://thinkdenominator.github.io/metapropul/reference/appraisal_template.md)`(fit)`
and filled in; any data frame with a study column and judgement columns
works. Study labels must match the fitted labels exactly, in any order;
a missing or duplicated study is an error, extra rows are dropped with a
warning, and at most ten non-overall domains can be drawn.

Everything is recognised from the table, and each guess can be
overridden through `...`: `studylab` (the study column), `domains` (the
judgement columns; name the overall column "overall" or give it as
`overall`), `tool` (`"ROB2"`, `"ROBINS-I"`, `"QUADAS-2"`, ... or
`"Custom"` with `levels` and optional `colours`; see
[`plot_rob`](https://thinkdenominator.github.io/metapropul/reference/plot_rob.md)),
`domain_labels` (the names shown in the key, named by column or one per
domain in order), `has_overall` and `missing_action` (`"error"`,
`"warn"` or `"allow"` for missing judgements).
[`plot_rob`](https://thinkdenominator.github.io/metapropul/reference/plot_rob.md)
draws the same table as a traffic-light figure on its own.

## Examples

``` r
# \donttest{
data(dat_bcg, package = "metapropul")
fit <- meta_prop(dat_bcg, tpos, npos, studylab = author, duplicate_action = "make_unique")
forest_meta(fit)

#> Forest plot displayed in Viewer. Use save_as = 'pdf' or 'png' for publication-quality export.
forest_meta(fit, study = "Trial", effect = "Prevalence", weight = FALSE,
  digits = 2, colour = "grey40", sort = "effect")

#> Forest plot displayed in Viewer. Use save_as = 'pdf' or 'png' for publication-quality export.
forest_meta(fit, save_as = "pdf", filename = file.path(tempdir(), "forest.pdf"))
#> Forest plot saved to: /tmp/RtmpkoYzFD/forest.pdf
# }
```
