# Meta-analysis of proportions

Performs a meta-analysis of proportions using logit (`"PLOGIT"`) or
Freeman-Tukey double arcsine (`"PFT"`) transformation via
[`meta::metaprop()`](https://rdrr.io/pkg/meta/man/metaprop.html).
Results are expressed as percentages on the back-transformed scale.
Prediction intervals, subgroup analysis, and leave-one-out influence
analysis are included by default.

## Usage

``` r
meta_prop(
  data,
  event,
  n,
  studylab = NULL,
  subgroup = NULL,
  model = "random",
  sm = "PLOGIT",
  tau_method = "REML",
  ci_method = "HK",
  hk_adhoc = c("none", "se", "ci", "iqwig6"),
  prediction_interval = TRUE,
  missing_action = c("exclude", "error"),
  duplicate_action = c("warn", "error", "make_unique"),
  singleton_action = c("warn", "retain", "omit", "error"),
  subgroup_tau = c("separate", "common"),
  pool_method = c("inverse", "glmm"),
  verbose = FALSE,
  incr = 0.5,
  method_incr = c("only0", "if0all", "all", "user")
)
```

## Arguments

- data:

  A data frame with proportion data.

- event:

  Column name for event counts.

- n:

  Column name for total counts.

- studylab:

  Column name for study labels (optional).

- subgroup:

  Optional single character string naming a completely observed subgroup
  variable. At least two levels are required. Levels with only one study
  are allowed with a warning because their within-subgroup heterogeneity
  is not estimable. The default `NULL` performs no subgroup analysis.
  Numeric subgroup columns are treated as categorical with a warning.

- model:

  `"random"` (default) or `"fixed"`.

- sm:

  Summary measure: `"PLOGIT"` (logit, default) or `"PFT"` (Freeman-Tukey
  double arcsine, retained for sensitivity analysis). PFT
  back-transformation is sample-size dependent and may be misleading;
  `"PLOGIT"` is preferred for the primary analysis.

- tau_method:

  Tau\\^2\\ estimator. Default `"REML"`.

- ci_method:

  CI method for the pooled estimate.

- hk_adhoc:

  Ad hoc variance correction for the Knapp-Hartung interval
  (`ci_method = "HK"`): `"none"` (default, the unadjusted method),
  `"se"` (use the classic standard error whenever it is larger; the
  IQWiG recommendation), `"ci"` (use the wider of the two intervals) or
  `"iqwig6"`. The unadjusted interval can be narrower than the classic
  one, or collapse to a point, when studies are homogeneous; a warning
  is issued when that happens. `"HK"` (default), `"classic"`, or `"KR"`.

- prediction_interval:

  Logical. Compute a prediction interval (default `TRUE`).

- missing_action:

  How incomplete analysis rows are handled: `"exclude"` records and
  removes them, while `"error"` stops before fitting. When a subgroup is
  requested, a missing subgroup assignment excludes that study from both
  the overall and subgroup estimates.

- duplicate_action:

  How duplicate study labels are handled: `"warn"` makes them unique and
  records the change, `"error"` stops, and `"make_unique"` records the
  change without warning.

- singleton_action:

  Handling of subgroup levels containing one study: `"warn"`,
  `"retain"`, `"omit"`, or `"error"`.

- subgroup_tau:

  Whether subgroup random-effects models estimate `"separate"`
  between-study variances (default) or use a `"common"` tau-squared
  across subgroups, as in the conventional RevMan analysis.

- pool_method:

  `"inverse"` for inverse-variance pooling or `"glmm"` for a
  random-intercept logistic GLMM. GLMM is available only with
  `sm = "PLOGIT"` and `model = "random"`.

- verbose:

  Logical. Print progress messages (default `FALSE`).

- incr:

  Non-negative continuity correction used for boundary proportions in
  inverse-variance models. Default `0.5`.

- method_incr:

  When to apply `incr`: `"only0"`, `"if0all"`, `"all"`, or `"user"`,
  following
  [`meta::metaprop()`](https://rdrr.io/pkg/meta/man/metaprop.html).

## Value

An object of class `"meta_prop"`, a list containing:

- meta:

  The fitted meta object on its analysis scale.

- table:

  Study estimates, confidence limits, weights, and subgroup assignments
  on the percentage scale. Study-level weights are `NA` for GLMM fits
  because that model does not define inverse-variance percentage
  weights.

- meta.summary:

  The pooled estimate, confidence interval, prediction interval,
  I-squared, and tau-squared.

- meta.subgroup.summary:

  One pooled row per subgroup, or `NULL`.

- influence.analysis:

  A tidy leave-one-out results table.

- influence.meta:

  The underlying `metainf` object.

- model,measure,sm,tau_method,ci_method,subgroup:

  Analysis settings.

## Details

The model is fitted by
[`meta::metaprop()`](https://rdrr.io/pkg/meta/man/metaprop.html) using
inverse-variance weighting. PLOGIT results are back-transformed with the
inverse logit. PFT results use the approximate inverse Freeman–Tukey
double-arcsine transform; values returned by this package are
percentages. For subgroup analyses, the overall model and subgroup
models are taken from the same fitted object, and the reported
subgroup-difference test is available through
[`summary()`](https://rdrr.io/r/base/summary.html).

## CSV and Excel columns

Use one row per study. The event and total-sample columns must be
numeric, with `0 <= event <= n` and `n > 0`. A study-label column and a
completely observed subgroup column are optional. Column headers need
not literally be `event`, `n`, `studylab`, or `subgroup`; pass the
actual header names to the corresponding arguments.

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
  data     = dat_bcg,
  event    = "tpos",
  n        = "npos",
  studylab = "author"
)
#> Warning: Duplicate study label(s) were made unique by adding (2), (3), ...: Rosenthal et al, Comstock et al.
summary(result)
#> 
#> Meta-analysis Summary
#> ----------------------
#> Number of studies: 13
#> 
#> Pooled proportion = 0.7% (95% CI: 0.4%, 1.6%)
#> Prediction interval: 0.0% – 10.3%
#> Q = 1552.67 (df = 12), p < 0.001
#> I² = 99.2%
#> Tau² = 1.4477
#> 
#> Notes
#> -----
#>   - Proportions pooled using logit transformation and back-transformed to
#>   percentages.
#>   - p-value omitted for pooled proportions; focus on the confidence interval
#>   and prediction interval.
#>   - Confidence interval method for random-effects model: HK.
#>   - ALERT: duplicate study labels made unique by adding (2), (3), ...:
#>   Rosenthal et al, Comstock et al.
#> 
#> For study-level results: object$table
# }
```
