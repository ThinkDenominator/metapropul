# metapropul

**Meta-analysis from study data to publication-ready outputs, in one
consistent workflow.**

One function fits the model. The same fitted object gives you the forest
plot, the results table, subgroups, meta-regression, influence and
cumulative analyses, publication-bias diagnostics and risk-of-bias
figures. Every number comes from the established engines (`meta`,
`metafor`, `metasens`); metapropul adds the workflow, the checks and the
reporting.

## Install

``` r

# install.packages("pak")
pak::pak("ThinkDenominator/metapropul")
```

## Two minutes, one dataset

Thirteen BCG vaccination trials (Colditz et al. 1994), odds ratio of
tuberculosis, random effects with the Knapp–Hartung interval:

``` r

library(metapropul)

dat_bcg$ncon <- dat_bcg$cpos + dat_bcg$cneg     # control totals
fit <- meta_ratio(dat_bcg, tpos, npos, cpos, ncon, studylab = author)
summary(fit)
#> 
#> Meta-analysis Summary
#> ----------------------
#> Number of studies: 13
#> Total observations: 357,347 (191,064 experimental, 166,283 control)
#> Total events: 2,575
#> 
#> Pooled OR = 0.47 (95% CI: 0.32, 0.71)
#> Prediction interval: 0.13 – 1.79
#> p-value = 0.002
#> Q = 163.16 (df = 12), p < 0.001
#> I² = 92.6%
#> Tau² = 0.3378
#> 
#> Notes
#> -----
#>   - Pooled OR < 1: lower odds in the experimental group.
#>   - Confidence interval method for random-effects model: HK.
#>   - ALERT: duplicate study labels made unique by adding (2), (3), ...:
#>   Rosenthal et al, Comstock et al.
#> 
#> For study-level results: object$table
```

The summary reports the pooled estimate, its confidence interval, the
prediction interval, Q, I² and τ², then the facts about *this* fit — the
scale, the CI method, any zero-cell correction, any rows excluded and
why — and nothing else.

``` r

forest_meta(fit)
```

![](reference/figures/README-forest-1.png)

The plot is sized for the number of studies and exports to PDF, PNG or
TIFF with `save_as =`. Every part of it is one plain argument:
`forest_meta(fit, study = "Trial", experimental = "BCG", control = "No BCG", weight = FALSE, colour = "black", sort = "effect")`;
`forest_meta(fit, rob = rob)` adds risk-of-bias judgements beside it,
with the tool named in the heading and the domains and symbols explained
under the plot.

``` r

table_meta(fit)                 # gt table: study rows, pooled row, Word/PDF export
```

``` r

sub <- meta_ratio(dat_bcg, tpos, npos, cpos, ncon, studylab = author, subgroup = alloc)
table_subgroups(sub)
```

| Subgroup | k | OR \[95% CI\] | p | Prediction interval | Tau² \[95% CI\] | Q (df) | p (Q) | I² (%) |
|----|----|----|----|----|----|----|----|----|
| random | 7 | 0.370 \[0.196, 0.698\] | 0.009 | 0.066 to 2.061 | 0.4131 \[0.1119, 1.9098\] | 111.31 (6) | \< 0.001 | 94.6 |
| alternate | 2 | 0.540 \[0.005, 58.195\] | 0.343 | — | 0.2421 \[0.0234, ≥ 100\] | 8.83 (1) | 0.003 | 88.7 |
| systematic | 4 | 0.651 \[0.199, 2.125\] | 0.332 | 0.061 to 6.966 | 0.4200 \[0.0640, 8.3452\] | 16.93 (3) | \< 0.001 | 82.3 |
| Test for subgroup differences: Q = 1.76, df = 2, p = 0.414. |  |  |  |  |  |  |  |  |
| Prediction intervals are not reported for subgroups with fewer than three studies. |  |  |  |  |  |  |  |  |
| ≥ 100: the upper confidence limit of Tau² is unbounded for this subgroup. |  |  |  |  |  |  |  |  |

``` r

publication_bias(fit, funnel = "contour")
```

![](reference/figures/README-bias-1.png)

Asymmetry tests, trim-and-fill and limit meta-analysis are reported as
what they test or estimate — never as “publication bias present”.

## What is covered

| You have | Use | Also available |
|----|----|----|
| Events and totals in two groups, or OR/RR/HR with CIs | [`meta_ratio()`](https://thinkdenominator.github.io/metapropul/reference/meta_ratio.md) | zero-cell handling, subgroups, HK and ad hoc corrections |
| Means, SDs and n per group, or MD/SMD with CIs | [`meta_mean()`](https://thinkdenominator.github.io/metapropul/reference/meta_mean.md) | MD and SMD, subgroups |
| Events and sample sizes (single arm) | [`meta_prop()`](https://thinkdenominator.github.io/metapropul/reference/meta_prop.md) | logit or Freeman–Tukey, GLMM, subgroups |
| Any estimate with SE, variance or CI | [`meta_generic()`](https://thinkdenominator.github.io/metapropul/reference/meta_generic.md) | log or identity scale |
| Correlations and n | [`meta_cor()`](https://thinkdenominator.github.io/metapropul/reference/meta_cor.md) | Fisher’s z |
| Events and person-time | [`meta_rate()`](https://thinkdenominator.github.io/metapropul/reference/meta_rate.md) | rate per chosen unit |
| Study-level moderators | [`meta_reg()`](https://thinkdenominator.github.io/metapropul/reference/meta_reg.md) | predictions, diagnostics, bubble plots |
| Reviewer judgements (RoB 2, ROBINS-I, QUADAS-2, NOS, custom) | [`plot_rob()`](https://thinkdenominator.github.io/metapropul/reference/plot_rob.md), `forest_meta(rob = )` | validation, summary figures |
| Several published meta-analyses of the same question | [`umbrella_review()`](https://thinkdenominator.github.io/metapropul/reference/umbrella_review.md) | credibility classes, GRADE, overlap (CCA), review quality |

Every model object works with
[`forest_meta()`](https://thinkdenominator.github.io/metapropul/reference/forest_meta.md),
[`table_meta()`](https://thinkdenominator.github.io/metapropul/reference/table_meta.md),
[`forest_influence()`](https://thinkdenominator.github.io/metapropul/reference/forest_influence.md),
[`forest_cumulative()`](https://thinkdenominator.github.io/metapropul/reference/forest_cumulative.md),
[`plot_heterogeneity()`](https://thinkdenominator.github.io/metapropul/reference/plot_heterogeneity.md),
[`plot_baujat()`](https://thinkdenominator.github.io/metapropul/reference/plot_baujat.md),
[`publication_bias()`](https://thinkdenominator.github.io/metapropul/reference/publication_bias.md)
and
[`doi_plot()`](https://thinkdenominator.github.io/metapropul/reference/doi_plot.md).

## Learn more

The vignettes are installed with the package and listed by
`browseVignettes("metapropul")`:

- [`vignette("metapropul-intro")`](https://thinkdenominator.github.io/metapropul/articles/metapropul-intro.md)
  — a five-minute tour
- [`vignette("input-data-formats")`](https://thinkdenominator.github.io/metapropul/articles/input-data-formats.md)
  — preparing CSV and Excel data
- [`vignette("case-ratio-bcg")`](https://thinkdenominator.github.io/metapropul/articles/case-ratio-bcg.md),
  [`vignette("case-proportion-regression")`](https://thinkdenominator.github.io/metapropul/articles/case-proportion-regression.md),
  [`vignette("case-mean-appraisal")`](https://thinkdenominator.github.io/metapropul/articles/case-mean-appraisal.md),
  [`vignette("case-additional-models")`](https://thinkdenominator.github.io/metapropul/articles/case-additional-models.md)
  — worked reviews of binary, proportion, continuous and other outcomes
- [`vignette("umbrella-reviews")`](https://thinkdenominator.github.io/metapropul/articles/umbrella-reviews.md)
  — umbrella reviews

metapropul is a [Think Denominator](https://thinkdenominator.com)
package. Please report problems at
<https://github.com/ThinkDenominator/metapropul/issues>.
