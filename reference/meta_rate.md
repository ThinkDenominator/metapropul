# Meta-analysis of incidence rates

Pools event rates per unit of person-time on the log incidence-rate
scale.

## Usage

``` r
meta_rate(
  data,
  event,
  time,
  studylab = NULL,
  subgroup = NULL,
  model = c("random", "fixed"),
  tau_method = "REML",
  ci_method = "HK",
  prediction_interval = TRUE,
  hk_adhoc = c("none", "se", "ci", "iqwig6"),
  irscale = 1,
  irunit = "person-years",
  incr = 0.5,
  missing_action = c("exclude", "error"),
  duplicate_action = c("warn", "error", "make_unique"),
  singleton_action = c("warn", "retain", "omit", "error"),
  method_incr = c("only0", "if0all", "all", "user")
)
```

## Arguments

- data:

  A data frame.

- event:

  Event-count column.

- time:

  Person-time column.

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

- irscale:

  Scaling factor for displayed rates, such as 1000.

- irunit:

  Person-time unit label.

- incr:

  Continuity correction for zero-event studies.

- missing_action, duplicate_action, singleton_action:

  Audit policies.

- method_incr:

  When to apply `incr`: `"only0"`, `"if0all"`, `"all"`, or `"user"`,
  following
  [`meta::metarate()`](https://rdrr.io/pkg/meta/man/metarate.html).

## Value

An object of class `meta_rate`.

## Details

Zero-event studies are valid and use the requested continuity
correction. Event counts must be whole and non-negative; person-time may
be fractional but must be positive. Invalid rows are audited and
excluded by default or rejected under strict validation.

## CSV and Excel columns

Use one row per study with numeric event-count and person-time columns.
Events must be non-negative and person-time must be positive.
Study-label and subgroup columns are optional.

## Column names

Every argument that names a column of the data may be given unquoted or
as a string: `studylab = author` and `studylab = "author"` are the same.
A variable that holds a column name (`col <- "author"; studylab = col`)
also works. A bare name that is neither a column nor an object in your
workspace gives an error that says so.
