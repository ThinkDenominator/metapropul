# Meta-regression

Performs meta-regression on a fitted
[`meta_ratio()`](https://thinkdenominator.github.io/metapropul/reference/meta_ratio.md),
[`meta_mean()`](https://thinkdenominator.github.io/metapropul/reference/meta_mean.md),
or
[`meta_prop()`](https://thinkdenominator.github.io/metapropul/reference/meta_prop.md)
object using
[`metafor::rma()`](https://wviechtb.github.io/metafor/reference/rma.uni.html).

## Usage

``` r
meta_reg(
  meta_object,
  data,
  moderators,
  studylab = NULL,
  reference_levels = NULL,
  center = NULL,
  scale = NULL,
  test = c("z", "knha"),
  method = NULL,
  min_studies_per_parameter = 10
)
```

## Arguments

- meta_object:

  A fitted object from
  [`meta_ratio()`](https://thinkdenominator.github.io/metapropul/reference/meta_ratio.md),
  [`meta_mean()`](https://thinkdenominator.github.io/metapropul/reference/meta_mean.md),
  or
  [`meta_prop()`](https://thinkdenominator.github.io/metapropul/reference/meta_prop.md).

- data:

  The original dataset used to fit the meta-analysis model.

- moderators:

  A formula specifying the moderators (e.g. `~ age + region`).

- studylab:

  The study-label column in `data`, unquoted or as a string. Defaults to
  the column the model was fitted with, so it is only needed when `data`
  names it differently. Studies are matched by label, never by row
  order.

- reference_levels:

  Optional named character vector or named list mapping categorical
  moderators to their desired reference levels, for example
  `c(region = "Europe")`.

- center:

  Optional character vector naming numeric moderators to mean-center
  before fitting, or `TRUE` for every numeric moderator.

- scale:

  Optional character vector naming numeric moderators to standardise to
  mean zero and unit standard deviation, or `TRUE` for every numeric
  moderator. A variable cannot be listed in both `center` and `scale`
  (scaling already centres it).

- test:

  Inference method passed to
  [`metafor::rma()`](https://wviechtb.github.io/metafor/reference/rma.uni.html):
  `"z"` (default) or `"knha"` for Knapp–Hartung adjustment.

- method:

  Between-study variance estimator passed to
  [`metafor::rma()`](https://wviechtb.github.io/metafor/reference/rma.uni.html).
  The default inherits the estimator requested by the source
  meta-analysis when it is supported by `metafor`.

- min_studies_per_parameter:

  Positive number used to warn when the number of included studies per
  fitted coefficient is small. Default 10.

## Value

An object of class `"meta_reg"` containing the fitted
[`metafor::rma`](https://wviechtb.github.io/metafor/reference/rma.uni.html)
model, coefficient table, omnibus and term-level moderator tests,
heterogeneity summary, R-squared analog, excluded study labels,
preprocessing metadata, measure metadata, and call.

## Details

Coefficients are reported on the model scale and, where appropriate,
moderator effects are additionally shown on a back-transformed scale.
For ratio and proportion models, the intercept is not back-transformed
by default because it is often not interpretable unless continuous
moderators are centered.

Study labels are matched rather than assumed to be in the same row
order. Studies with missing moderator values are excluded with a
warning. Ratio coefficients are fitted on the log scale and proportion
coefficients on the logit scale; non-intercept coefficients are
additionally back-transformed. The R-squared analog is the proportional
reduction in tau-squared relative to the original meta-analysis and is
truncated to the interval 0–100%.

## CSV and Excel columns

Moderator columns are read from the same study-level dataset used for
the primary meta-analysis. A study-label column is required and must
match the fitted studies. Continuous moderators must be numeric;
categorical moderators may be character or factor. Subgroup analysis is
not required to fit meta-regression.

## Column names

Every argument that names a column of the data may be given unquoted or
as a string: `studylab = author` and `studylab = "author"` are the same.
A variable that holds a column name (`col <- "author"; studylab = col`)
also works. A bare name that is neither a column nor an object in your
workspace gives an error that says so.

## Examples

``` r
# \donttest{
data(dat_bcg, package = "metapropul")
result <- meta_prop(
  data = dat_bcg,
  event = "tpos",
  n = "npos",
  studylab = "author"
)
#> Warning: Duplicate study label(s) were made unique by adding (2), (3), ...: Rosenthal et al, Comstock et al.
reg <- meta_reg(
  meta_object = result,
  data = dat_bcg,
  moderators = ~ ablat,
  studylab = "author"
)
summary(reg)
#> 
#> Meta-regression Summary
#> ------------------------
#> Number of studies: 13
#> Test of moderators: QM(df = 1) = 3.05, p = 0.081
#> Residual heterogeneity: QE(df = 11) = 982.41, p < 0.001
#> Tau² without moderators = 1.4477; residual Tau² = 1.2404; R² analog = 14.3%
#> 
#> Coefficients (model scale):
#> ---------------------------
#>  Term    Estimate CI.Lower CI.Upper p.value
#>  intrcpt -6.212   -7.822   -4.602   < 0.001
#>  ablat   0.040    -0.005   0.085    0.081  
#> 
#> Moderator effects on odds-ratio scale:
#> --------------------------------
#>  Term  Estimate CI.Lower CI.Upper
#>  ablat 1.041    0.995    1.088   
#> 
#> Notes
#> -----
#>   - Model-scale estimates are on the logit scale. Exponentiated moderator
#>   coefficients are odds ratios; use predict_meta_reg() for predicted
#>   proportions.
#>   - The intercept is not back-transformed because it is often not
#>   interpretable unless continuous moderators are centered.
#>   - In models with interactions or uncentered continuous moderators, some
#>   coefficient-based back-transformations may be difficult to interpret
#>   because they depend on reference values of other moderators.
#>   - R² analog: the moderators explain 14.3% of the between-study variance.
#>   - QE tests residual heterogeneity after accounting for moderators.
#>   - QM tests whether moderators jointly explain heterogeneity.
#>   - Use object$meta to access the full rma() model.
# }
```
