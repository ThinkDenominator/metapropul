# Preparing CSV and Excel data

`metapropul` expects one row per independent study or comparison. CSV
and Excel headers can use any names: function arguments map your headers
to their statistical roles. Numeric analysis columns must contain
numbers rather than formatted strings such as `"12%"` or `"1,250"`.

The optional `study` column identifies studies and the optional
`subgroup` column identifies a completely observed subgroup. Merely
having a subgroup column in the file does not request subgroup analysis:
`subgroup = NULL` is the function default. Select a subgroup only when
it is scientifically intended. Avoid duplicate study labels where
possible.

## Ratio outcomes: OR, RR, and HR

Odds ratios and risk ratios can be calculated from a 2 by 2 table:

| study   | event_e | n_e | event_c | n_c | subgroup |
|:--------|--------:|----:|--------:|----:|:---------|
| Study 1 |      12 | 100 |      20 | 100 | Europe   |
| Study 2 |       8 |  80 |      15 |  75 | Asia     |

``` r

meta_ratio(dat, "event_e", "n_e", "event_c", "n_c",
  studylab = "study", subgroup = "subgroup", measure = "OR")
```

Reported OR, RR, or HR values can be supplied with confidence limits.
These three columns are on the ordinary ratio scale and must be
positive:

| study   | effect | lower | upper |
|:--------|-------:|------:|------:|
| Study 1 |   0.72 |  0.51 |  1.02 |
| Study 2 |   1.18 |  0.88 |  1.58 |

``` r

meta_ratio(dat, effect = "effect", lower = "lower", upper = "upper",
  studylab = "study", measure = "HR")
```

Log OR, log RR, or log HR may instead be supplied with its standard
error:

| study   | log_effect |    se |
|:--------|-----------:|------:|
| Study 1 |     -0.329 | 0.177 |
| Study 2 |      0.165 | 0.150 |

``` r

meta_ratio(dat, effect = "log_effect", se = "se", effect_scale = "log",
  studylab = "study", measure = "HR")
```

Hazard ratios cannot be reconstructed from simple event totals; use one
of the two pre-computed formats. Do not enter a ratio as `effect` when
`effect_scale = "log"`.

Rows with missing, `NaN`, `Inf`, or `-Inf` analysis values are excluded
with an explicit warning when `missing_action = "exclude"` (the
default). The returned `exclusion_log` records the source row and
reason. Set `missing_action = "error"` when the analysis must stop
instead. Derived non-finite log effects follow the same audited policy.

## Continuous outcomes

Raw MD or SMD analysis requires both group summaries:

| study   | mean_e | sd_e | n_e | mean_c | sd_c | n_c |
|:--------|-------:|-----:|----:|-------:|-----:|----:|
| Study 1 |   12.1 |  3.2 |  60 |   14.0 |  3.5 |  58 |
| Study 2 |   10.8 |  2.9 |  45 |   12.2 |  3.1 |  47 |

Alternatively, use `effect`, `lower`, and `upper`, or `effect` and `se`,
for a reported MD or SMD. Use
[`meta_generic()`](https://thinkdenominator.github.io/metapropul/reference/meta_generic.md)
when uncertainty is supplied as a variance.

## Proportions

Provide whole-number event counts and total sample sizes. Each event
count must lie between zero and its corresponding positive total. Both
`0/n` and `n/n` are valid boundary studies:

| study   | event |   n | subgroup  |
|:--------|------:|----:|:----------|
| Study 1 |    18 | 200 | Hospital  |
| Study 2 |     7 |  95 | Community |

For inverse-variance logit models, `incr` and `method_incr` make the
boundary continuity-correction policy explicit. A logistic GLMM is
available as a random-effects sensitivity model. Freeman–Tukey is
retained for sensitivity analysis and is back-transformed using the
required study-specific or harmonic mean sample size; logit remains the
recommended primary transformation.

## Generic inverse-variance effects

Provide `effect` plus exactly one of `se`, `variance`, or the pair
`lower` and `upper`. Effects stay on their analysis scale. For a log
ratio and SE, choose `backtransform = "exp"`; for an untransformed
estimate choose `"identity"`. Standard errors and variances must be
finite and strictly positive. Confidence limits must be ordered, have
non-zero width, and contain the estimate. Invalid rows follow the
package-wide audited exclusion policy, or stop the analysis when
`missing_action = "error"`.

## Correlations and incidence rates

Correlation analysis requires `cor` and `n`; correlations must be
strictly between -1 and 1 and `n` must be a whole number greater than 3.
Incidence-rate analysis requires whole, non-negative `event` and
positive `person_time` columns. Zero-event studies are valid. Use `incr`
and `method_incr` to state whether the continuity correction applies
only to zero-event studies, to all studies when a zero occurs, to every
study, or is supplied directly by the user.

## Risk-of-bias files

Use one row per study, one study-label column, and one column per ROB
domain. Labels must match the fitted meta-analysis exactly when creating
a combined forest and ROB figure. Judgements must use the levels of the
selected tool, for example `Low`, `Some concerns`, and `High` for a
generic three-level tool.

## Meta-regression prediction files

Fit meta-regression using moderator columns in the primary study
dataset. A prediction file contains only the moderator combinations to
estimate: its headers and data types must match the moderators used in
the model. Do not add effect estimates or standard errors; keep
categorical levels and numeric columns exactly as in the fitted model.

## Umbrella-review results

Use one row per reported meta-analysis result. Required columns are
`outcome`, `review`, `effect`, `lower`, and `upper`. Useful optional
columns include `measure`, `studies`, `participants`, `i2`, `p_value`,
`year`, `quality`, and `certainty`. Each row remains a separate reported
synthesis; metapropul does not pool rows across reviews.

## Primary-study overlap (CCA)

CCA input is long-format membership data:

| review   | primary_study | outcome   | included |
|:---------|:--------------|:----------|:---------|
| Review A | Study 1       | Mortality | TRUE     |
| Review A | Study 2       | Mortality | TRUE     |
| Review B | Study 1       | Mortality | TRUE     |

`review` and `primary_study` are required. `outcome` and `included` are
optional. An inclusion indicator may contain only `TRUE`/`FALSE`,
`1`/`0`, or `NA`; `NA` means that the review–study cell is structurally
unavailable.

## Primary-study diagnostics within reviews

Use one row per primary-study estimate with `outcome`, `review`,
`primary_study`, `effect`, `lower`, and `upper`; participant count is
optional. Every outcome–review group needs at least two unique primary
studies. These data are diagnosed within each source review and are
never pooled across reviews.
