# Meta-analysis of correlations

Pools correlations using Fisher's z transformation and returns estimates
on the correlation scale.

## Usage

``` r
meta_cor(
  data,
  cor,
  n,
  studylab = NULL,
  subgroup = NULL,
  model = c("random", "fixed"),
  tau_method = "REML",
  ci_method = "HK",
  prediction_interval = TRUE,
  hk_adhoc = c("none", "se", "ci", "iqwig6"),
  missing_action = c("exclude", "error"),
  duplicate_action = c("warn", "error", "make_unique"),
  singleton_action = c("warn", "retain", "omit", "error")
)
```

## Arguments

- data:

  A data frame.

- cor:

  Correlation column with values strictly between -1 and 1.

- n:

  Sample-size column; values must exceed 3.

- studylab, subgroup:

  Optional study-label and subgroup columns. `subgroup = NULL` (default)
  performs no subgroup analysis.

- model, tau_method, ci_method, prediction_interval:

  Model controls.

- hk_adhoc:

  Ad hoc variance correction for the Knapp-Hartung interval
  (`ci_method = "HK"`): `"none"` (default, the unadjusted method),
  `"se"` (use the classic standard error whenever it is larger; the
  IQWiG recommendation), `"ci"` (use the wider of the two intervals) or
  `"iqwig6"`. The unadjusted interval can be narrower than the classic
  one, or collapse to a point, when studies are homogeneous; a warning
  is issued when that happens.

- missing_action, duplicate_action, singleton_action:

  Audit policies.

## Value

An object of class `meta_cor`.

## Details

Correlations at exactly -1 or 1 have an infinite Fisher z and are
invalid for this model. Sample sizes must be whole numbers greater than
3. Invalid rows are audited and excluded by default or rejected under
strict validation.

## CSV and Excel columns

Use one row per study with numeric correlation and sample-size columns.
Correlations must lie strictly between -1 and 1 and sample sizes must
exceed 3. Study-label and subgroup columns are optional.

## Column names

Every argument that names a column of the data may be given unquoted or
as a string: `studylab = author` and `studylab = "author"` are the same.
A variable that holds a column name (`col <- "author"; studylab = col`)
also works. A bare name that is neither a column nor an object in your
workspace gives an error that says so.
