# Meta-analysis of means (MD or SMD)

Performs a meta-analysis of continuous outcomes using mean difference
(MD) or standardised mean difference (SMD). Accepts either raw
group-level statistics or pre-computed effect sizes with confidence
intervals or standard errors.

## Usage

``` r
meta_mean(
  data,
  mean.e = NULL,
  sd.e = NULL,
  n.e = NULL,
  mean.c = NULL,
  sd.c = NULL,
  n.c = NULL,
  effect = NULL,
  lower = NULL,
  upper = NULL,
  ci_level = 0.95,
  studylab = NULL,
  subgroup = NULL,
  model = "random",
  measure = "MD",
  tau_method = "REML",
  ci_method = "HK",
  hk_adhoc = c("none", "se", "ci", "iqwig6"),
  prediction_interval = TRUE,
  missing_action = c("exclude", "error"),
  duplicate_action = c("warn", "error", "make_unique"),
  singleton_action = c("warn", "retain", "omit", "error"),
  subgroup_tau = c("separate", "common"),
  verbose = FALSE,
  se = NULL
)
```

## Arguments

- data:

  A data frame containing the meta-analysis data.

- mean.e:

  Column name for the mean in the experimental group.

- sd.e:

  Column name for the SD in the experimental group.

- n.e:

  Column name for the sample size in the experimental group.

- mean.c:

  Column name for the mean in the control group.

- sd.c:

  Column name for the SD in the control group.

- n.c:

  Column name for the sample size in the control group.

- effect:

  Column name for a pre-computed effect size (MD or SMD). Optional
  alternative to supplying raw group data.

- lower:

  Column name for the lower CI bound of `effect`.

- upper:

  Column name for the upper CI bound of `effect`.

- ci_level:

  Confidence level for pre-computed CIs. Default `0.95`.

- studylab:

  Column name for study labels (optional).

- subgroup:

  Optional single character string naming a completely observed subgroup
  variable with at least two levels. The default `NULL` performs no
  subgroup analysis. Numeric subgroup columns are treated as categorical
  with a warning.

- model:

  `"random"` (default) or `"fixed"`.

- measure:

  `"MD"` (default) or `"SMD"`.

- tau_method:

  Tau\\^2\\ estimator. Default `"REML"`.

- ci_method:

  CI method for the pooled estimate. `"HK"` (default), `"classic"`, or
  `"KR"`.

- hk_adhoc:

  Ad hoc variance correction for the Knapp-Hartung interval
  (`ci_method = "HK"`): `"none"` (default, the unadjusted method),
  `"se"` (use the classic standard error whenever it is larger; the
  IQWiG recommendation), `"ci"` (use the wider of the two intervals) or
  `"iqwig6"`. The unadjusted interval can be narrower than the classic
  one, or collapse to a point, when studies are homogeneous; a warning
  is issued when that happens.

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
  across subgroups.

- verbose:

  Logical. Print progress messages (default `FALSE`).

- se:

  Optional column name for the standard error of a pre-computed MD or
  SMD. Supply either `se` or both `lower` and `upper`, not both.

## Value

An object of class `"meta_mean"` containing the fitted meta object, a
tidy study table, optional subgroup summary, tidy and raw leave-one-out
influence results, and the requested model settings.

## Details

Raw arm-level inputs are fitted with
[`meta::metacont()`](https://rdrr.io/pkg/meta/man/metacont.html).
Pre-computed MD or SMD estimates are fitted with
[`meta::metagen()`](https://rdrr.io/pkg/meta/man/metagen.html); standard
errors may be supplied directly or reconstructed from `lower`, `upper`,
and `ci_level`. Rows with a non-positive SD or sample size, or a
non-positive effect SE, cannot provide valid inverse-variance
information and are audited and excluded by default;
`missing_action = "error"` requests strict failure. A zero SD is not
treated like a zero event count: users should verify it against the
source or apply a prespecified SD imputation method before analysis.
Subgroup estimates are extracted from that same fitted model, so the
confidence-interval and heterogeneity methods remain consistent with the
overall analysis.

## CSV and Excel columns

Use one row per independent comparison. Raw data require numeric columns
for treatment mean, SD, and sample size and control mean, SD, and sample
size. Pre-computed data require numeric `effect` and `se`, or `effect`,
`lower`, and `upper`, columns on the MD or SMD scale. To pool an effect
supplied as a variance, use
[`meta_generic()`](https://thinkdenominator.github.io/metapropul/reference/meta_generic.md)
with `backtransform = "identity"`. Column headers may differ because
arguments map the user's headers explicitly.

## Column names

Every argument that names a column of the data may be given unquoted or
as a string: `studylab = author` and `studylab = "author"` are the same.
A variable that holds a column name (`col <- "author"; studylab = col`)
also works. A bare name that is neither a column nor an object in your
workspace gives an error that says so.

## Examples

``` r
# \donttest{
data(dat_normand1999, package = "metapropul")
result <- meta_mean(
  data     = dat_normand1999,
  mean.e   = "m1i", sd.e = "sd1i", n.e = "n1i",
  mean.c   = "m2i", sd.c = "sd2i", n.c = "n2i",
  studylab = "source"
)
summary(result)
#> 
#> Meta-analysis Summary
#> ----------------------
#> Number of studies: 9
#> Total observations: 1,158 (548 experimental, 610 control)
#> 
#> Pooled MD = -15.11 (95% CI: -36.32, 6.11)
#> Prediction interval: -78.87 – 48.66
#> p-value = 0.139
#> Q = 238.92 (df = 8), p < 0.001
#> I² = 96.7%
#> Tau² = 684.6462
#> 
#> Notes
#> -----
#>   - Continuous outcomes pooled as MD.
#>   - Confidence interval method for random-effects model: HK.
#> 
#> For study-level results: object$table
# }
```
