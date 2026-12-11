# Get started: a five-minute tour

This tour fits one meta-analysis and produces every output a manuscript
needs. Everything shown here is also available, with the same results,
in the app
([`metapropul_app()`](https://thinkdenominator.github.io/metapropul/reference/metapropul_app.md);
see [the app
article](https://thinkdenominator.github.io/metapropul/articles/app.md)).

``` r

library(metapropul)
```

## 1. Your data

One row per study. For a binary outcome in two groups you need the
events and totals of each arm; metapropul derives the rest. The bundled
`dat_bcg` holds 13 trials of BCG vaccination against tuberculosis.

``` r

dat_bcg$ncon <- dat_bcg$cpos + dat_bcg$cneg
head(dat_bcg[, c("author", "year", "tpos", "npos", "cpos", "ncon", "alloc", "ablat")])
#>                 author year tpos  npos cpos  ncon     alloc ablat
#> 1              Aronson 1948    4   123   11   139    random    44
#> 2     Ferguson & Simes 1949    6   306   29   303    random    55
#> 3      Rosenthal et al 1960    3   231   11   220    random    42
#> 4    Hart & Sutherland 1977   62 13598  248 12867    random    52
#> 5 Frimodt-Moller et al 1973   33  5069   47  5808 alternate    13
#> 6      Stein & Aronson 1953  180  1541  372  1451 alternate    44
```

Other data types (means and SDs, single proportions, correlations,
rates, pre-computed effects with confidence intervals) are described in
[Preparing CSV and Excel
data](https://thinkdenominator.github.io/metapropul/articles/input-data-formats.md).

## 2. Fit

``` r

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

Column names are given as they are, unquoted or quoted: events and
totals of the two arms in order, then the study label. Defaults are the
ones a methodologist would choose today: odds ratio, random effects,
REML τ², the Knapp–Hartung interval and a prediction interval; change
them with `measure =`, `model =`, `tau_method =`, `ci_method =`. Two
trials share the label “Rosenthal et al”: the second becomes “Rosenthal
et al (2)” in every output, and the summary says so.

## 3. Forest plot and table

``` r

forest_meta(fit)
```

![](metapropul-intro_files/figure-html/forest-1.png)

``` r

table_meta(fit)
```

| Study | Events | Weight (%) | Odds Ratio \[95% CI\] |
|----|----|----|----|
| Aronson | 4/123 vs 11/139 | 5.0 | 0.39 \[0.12, 1.26\] |
| Ferguson & Simes | 6/306 vs 29/303 | 6.3 | 0.19 \[0.08, 0.46\] |
| Rosenthal et al | 3/231 vs 11/220 | 4.5 | 0.25 \[0.07, 0.91\] |
| Hart & Sutherland | 62/13598 vs 248/12867 | 9.7 | 0.23 \[0.18, 0.31\] |
| Frimodt-Moller et al | 33/5069 vs 47/5808 | 8.9 | 0.80 \[0.51, 1.26\] |
| Stein & Aronson | 180/1541 vs 372/1451 | 10.0 | 0.38 \[0.32, 0.47\] |
| Vandiviere et al | 8/2545 vs 10/629 | 6.1 | 0.20 \[0.08, 0.50\] |
| TPT Madras | 505/88391 vs 499/88391 | 10.1 | 1.01 \[0.89, 1.15\] |
| Coetzee & Berjak | 29/7499 vs 45/7277 | 8.8 | 0.62 \[0.39, 1.00\] |
| Rosenthal et al (2) | 17/1716 vs 65/1665 | 8.4 | 0.25 \[0.14, 0.42\] |
| Comstock et al | 186/50634 vs 141/27338 | 9.9 | 0.71 \[0.57, 0.89\] |
| Comstock & Webster | 5/2498 vs 3/2341 | 4.0 | 1.56 \[0.37, 6.55\] |
| Comstock et al (2) | 27/16913 vs 29/17854 | 8.5 | 0.98 \[0.58, 1.66\] |
| Pooled | 1065/191064 vs 1510/166283 | 100.0 | 0.47 \[0.32, 0.71\] (I² = 92.6%)¹ |
| ¹ I² = percentage of total variability in the observed effects due to between-study heterogeneity (Higgins & Thompson 2002); the amount of heterogeneity is Tau² and the prediction interval. |  |  |  |

Both export with `save_as =` (`"pdf"`, `"png"`, `"tiff"` for figures;
`"docx"`, `"pdf"` for tables) and `filename =`. The plot’s headers,
group names, pooled-row text, axis label, visible elements, decimals and
colours are all changeable by meaning:

``` r

forest_meta(fit, study = "Trial", events = "TB cases", total = "N",
  experimental = "BCG", control = "No BCG", pooled = "Overall (95% CI)",
  weight = FALSE, digits = 2, colour = "black", sort = "effect")
```

![](metapropul-intro_files/figure-html/forest-custom-1.png)

Every setting is one argument named for the thing it changes;
`forest_labels(fit)` lists the headers a model has.

## 4. Does the effect differ between kinds of trials?

A subgroup is a model option, not an afterthought: the pooled model is
refitted with the grouping, and the test for subgroup differences is
reported.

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

forest_meta(sub)
```

![](metapropul-intro_files/figure-html/forest-sub-1.png)

For a continuous moderator use meta-regression:

``` r

reg <- meta_reg(fit, dat_bcg, ~ ablat, studylab = "author")
table_meta_reg(reg)
```

| Term | Estimate \[95% CI\] | p-value | Back-transformed \[95% CI\] |
|----|----|----|----|
| Intercept | 0.301 \[-0.120, 0.722\] | 0.161 |  |
| ablat | -0.032 \[-0.044, -0.019\] | \< 0.001 | 0.969 \[0.957, 0.981\] |
| k = 13; z inference; residual Tau² = 0.0504; R² analogue = 85.1%. |  |  |  |
| Overall moderators: QM(1) = 25.24, p \< 0.001; ablat: QM(1) = 25.24, p \< 0.001 |  |  |  |

``` r

plot_meta_reg(reg, type = "bubble")
```

![](metapropul-intro_files/figure-html/bubble-1.png)

## 5. Is the result robust?

``` r

forest_influence(fit)
```

![](metapropul-intro_files/figure-html/influence-1.png)

``` r

plot_baujat(fit)
```

![](metapropul-intro_files/figure-html/baujat-1.png)

[`forest_cumulative()`](https://thinkdenominator.github.io/metapropul/reference/forest_cumulative.md),
[`table_influence()`](https://thinkdenominator.github.io/metapropul/reference/table_influence.md),
[`table_cumulative_meta()`](https://thinkdenominator.github.io/metapropul/reference/table_cumulative_meta.md)
and
[`plot_heterogeneity()`](https://thinkdenominator.github.io/metapropul/reference/plot_heterogeneity.md)
give the other views of the same model.

## 6. Small-study effects

``` r

pb <- publication_bias(fit, funnel = "contour")
```

![](metapropul-intro_files/figure-html/bias-1.png)

``` r

table_publication_bias(pb)
```

| Method | Statistic | p | Adjusted OR \[95% CI\] |
|----|----|----|----|
| Egger's test | -1.507 | 0.160 | — |
| Begg's test | 0.122 | 0.903 | — |
| Trim-and-fill | 4 imputed | — | 0.70 \[0.43, 1.15\] |
| Limit meta-analysis | — | — | 0.52 \[0.32, 0.83\] |
| Egger and Begg: asymmetry tests (statistic and p). Trim-and-fill (statistic = studies imputed) and limit meta-analysis: adjusted estimates as sensitivity analyses, not corrections. |  |  |  |

The tests are reported as what they are — tests of funnel asymmetry —
and the trim-and-fill and limit meta-analysis estimates as sensitivity
analyses, never as “publication bias present or absent”.

## 7. Risk of bias

Reviewer judgements are imported one row per study and one column per
domain of the tool (RoB 2, ROBINS-I, QUADAS-2, NOS, AMSTAR 2, ROBIS, or
your own).
[`appraisal_template()`](https://thinkdenominator.github.io/metapropul/reference/appraisal_template.md)
writes the template to fill in.

``` r

rob <- appraisal_template(fit)          # RoB 2, one row per fitted study
set.seed(1)
rob[-1] <- lapply(rob[-1], function(x) sample(c("Low", "Some concerns", "High"), length(x), TRUE))
plot_rob(rob)
```

![](metapropul-intro_files/figure-html/rob-1.png)

``` r

forest_meta(fit, rob = rob[, 1:4])
```

![](metapropul-intro_files/figure-html/forest-rob-1.png)![](metapropul-intro_files/figure-html/forest-rob-2.png)

The study column, the domains and the judgement scale are recognised
from the table; the labels are checked so that no judgement lands on the
wrong estimate. Every appraisal figure names the tool and spells the
domains out — the traffic-light plot in its caption, the combined forest
plot in its column heading (“RoB 2”) and a two-line key under the plot
(the domains as A, B, … and O for the overall judgement; then what +, ?
and − mean). Checklists such as the JBI or Newcastle–Ottawa instruments
get the same treatment with their own scales:
`appraisal_template(fit, tool = "JBI_PREVALENCE")`, then
`forest_meta(fit, rob = rob, tool = "JBI_PREVALENCE")`;
[`list_appraisal_tools()`](https://thinkdenominator.github.io/metapropul/reference/list_appraisal_tools.md)
lists every tool.

## 8. Reporting

Every function that draws or tabulates takes `save_as =` and
`filename =`. In an R Markdown or Quarto document the tables render as
tables and the plots as figures, as on this page. In the app, the Report
stage writes the whole session as an R script or a Quarto document.

## Where next

- [Binary outcomes: the BCG trials in
  full](https://thinkdenominator.github.io/metapropul/articles/case-ratio-bcg.md)
- [Proportions and
  meta-regression](https://thinkdenominator.github.io/metapropul/articles/case-proportion-regression.md)
- [Continuous outcomes and risk of
  bias](https://thinkdenominator.github.io/metapropul/articles/case-mean-appraisal.md)
- [Correlations, rates and generic
  effects](https://thinkdenominator.github.io/metapropul/articles/case-additional-models.md)
- [Umbrella
  reviews](https://thinkdenominator.github.io/metapropul/articles/umbrella-reviews.md)
- [The
  app](https://thinkdenominator.github.io/metapropul/articles/app.md)
