# Binary outcomes: odds and risk ratios (the BCG trials)

This case study asks whether BCG vaccination reduces tuberculosis and
whether the effect differs by allocation method. It demonstrates the
complete two-group binary-outcome workflow.

|  |  |
|----|----|
| Question | Does BCG vaccination reduce tuberculosis, and does the effect differ by allocation method? |
| Data | `dat_bcg`: 13 trials, tuberculosis cases and totals in vaccinated and control groups. |
| Analysis | Random-effects odds ratio (REML τ², Knapp–Hartung interval, prediction interval); subgroups by allocation; leave-one-out and cumulative analyses; heterogeneity contributions; small-study tests. |
| Outputs | Forest plot, results and subgroup tables, influence and cumulative forest plots, Baujat and heterogeneity plots, funnel plot. |
| Report | Pooled OR with 95% CI and prediction interval, τ² and I², the test for subgroup differences, and how far the sensitivity analyses change the conclusion. |

``` r

library(metapropul)
data("dat_bcg", package = "metapropul")
dat_bcg$ncon <- dat_bcg$cpos + dat_bcg$cneg
```

## Random-effects odds ratios and subgroups

Column names are given unquoted. The defaults (odds ratio,
random-effects model, REML estimate of tau-squared) are not repeated;
only the Knapp–Hartung confidence interval is requested explicitly.

``` r

bcg_or <- meta_ratio(
  dat_bcg, tpos, npos, cpos, ncon,
  studylab = author, subgroup = alloc,
  ci_method = "HK"
)
summary(bcg_or)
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
#> Subgroup results
#> ----------------
#> random (k = 7): 0.37 (95% CI: 0.20, 0.70), Tau² = 0.4131, I² = 94.6%, 95% PI: 0.07 to 2.06
#> alternate (k = 2): 0.54 (95% CI: 0.01, 58.20), Tau² = 0.2421, I² = 88.7%
#> systematic (k = 4): 0.65 (95% CI: 0.20, 2.12), Tau² = 0.4200, I² = 82.3%, 95% PI: 0.06 to 6.97
#>   Caution: Knapp-Hartung inference in subgroup(s) with fewer than 3 studies
#>   can be extremely imprecise; interpret those confidence intervals and
#>   heterogeneity estimates cautiously.
#> 
#> Test for subgroup differences (random): Q = 1.76, df = 2, p = 0.414
#> 
#> Notes
#> -----
#>   - Pooled OR < 1: lower odds in the experimental group.
#>   - Confidence interval method for random-effects model: HK.
#>   - Subgroup prediction intervals are shown for subgroups with at least three
#>   studies; they are not reported for subgroups with fewer.
#>   - ALERT: duplicate study labels made unique by adding (2), (3), ...:
#>   Rosenthal et al, Comstock et al.
#> 
#> For study-level results: object$table
```

The subgroup rows are reported separately; the subgroup-difference test
should not be interpreted as proof that subgroups are equivalent when
non-significant.

``` r

bcg_or$meta.subgroup.summary
#> # A tibble: 3 × 16
#>   Subgroup       k Estimate   lower  upper pred.lower pred.upper     z p.value
#>   <chr>      <int>    <dbl>   <dbl>  <dbl>      <dbl>      <dbl> <dbl>   <dbl>
#> 1 random         7    0.370 0.196    0.698     0.0663       2.06 -3.83 0.00863
#> 2 alternate      2    0.540 0.00500 58.2      NA           NA    -1.68 0.343  
#> 3 systematic     4    0.651 0.199    2.12      0.0608       6.97 -1.16 0.332  
#> # ℹ 7 more variables: Tau2 <dbl>, Tau2.lower <dbl>, Tau2.upper <dbl>, Q <dbl>,
#> #   Q.df <int>, Q.p.value <dbl>, I2 <dbl>
```

For comparison, a fixed-effect risk-ratio analysis uses the same raw
data.

``` r

bcg_rr_fixed <- meta_ratio(
  dat_bcg, tpos, npos, cpos, ncon,
  studylab = author, subgroup = alloc,
  measure = "RR", model = "fixed"
)
summary(bcg_rr_fixed)
#> 
#> Meta-analysis Summary
#> ----------------------
#> Number of studies: 13
#> Total observations: 357,347 (191,064 experimental, 166,283 control)
#> Total events: 2,575
#> 
#> Pooled RR = 0.64 (95% CI: 0.59, 0.69)
#> p-value < 0.001
#> Q = 152.23 (df = 12), p < 0.001
#> I² = 92.1%
#> Tau² = 0.3132
#> 
#> Subgroup results
#> ----------------
#> random (k = 7): 0.70 (95% CI: 0.64, 0.78), Tau² = 0.3925, I² = 94.6%
#> alternate (k = 2): 0.49 (95% CI: 0.42, 0.57), Tau² = 0.1326, I² = 82.0%
#> systematic (k = 4): 0.64 (95% CI: 0.53, 0.77), Tau² = 0.4003, I² = 81.9%
#>   Caution: Knapp-Hartung inference in subgroup(s) with fewer than 3 studies
#>   can be extremely imprecise; interpret those confidence intervals and
#>   heterogeneity estimates cautiously.
#> 
#> Test for subgroup differences (common): Q = 14.78, df = 2, p < 0.001
#> 
#> Notes
#> -----
#>   - Pooled RR < 1: lower risk in the experimental group.
#>   - Common-effect model used; Tau² is reported descriptively but not used for
#>   weighting.
#>   - Subgroup-specific prediction intervals are not shown in this summary.
#>   - ALERT: duplicate study labels made unique by adding (2), (3), ...:
#>   Rosenthal et al, Comstock et al.
#> 
#> For study-level results: object$table
```

## Main results and forest plot

``` r

render_gt(table_meta(bcg_or, title = "BCG vaccination and tuberculosis"))
```

| BCG vaccination and tuberculosis |  |  |  |  |
|:---|:---|:---|---:|:---|
| Study | Subgroup | Events | Weight (%) | Odds Ratio \[95% CI\] |
| Aronson | random | 4/123 vs 11/139 | 5.0 | 0.39 \[0.12, 1.26\] |
| Ferguson & Simes | random | 6/306 vs 29/303 | 6.3 | 0.19 \[0.08, 0.46\] |
| Rosenthal et al | random | 3/231 vs 11/220 | 4.5 | 0.25 \[0.07, 0.91\] |
| Hart & Sutherland | random | 62/13598 vs 248/12867 | 9.7 | 0.23 \[0.18, 0.31\] |
| Frimodt-Moller et al | alternate | 33/5069 vs 47/5808 | 8.9 | 0.80 \[0.51, 1.26\] |
| Stein & Aronson | alternate | 180/1541 vs 372/1451 | 10.0 | 0.38 \[0.32, 0.47\] |
| Vandiviere et al | random | 8/2545 vs 10/629 | 6.1 | 0.20 \[0.08, 0.50\] |
| TPT Madras | random | 505/88391 vs 499/88391 | 10.1 | 1.01 \[0.89, 1.15\] |
| Coetzee & Berjak | random | 29/7499 vs 45/7277 | 8.8 | 0.62 \[0.39, 1.00\] |
| Rosenthal et al (2) | systematic | 17/1716 vs 65/1665 | 8.4 | 0.25 \[0.14, 0.42\] |
| Comstock et al | systematic | 186/50634 vs 141/27338 | 9.9 | 0.71 \[0.57, 0.89\] |
| Comstock & Webster | systematic | 5/2498 vs 3/2341 | 4.0 | 1.56 \[0.37, 6.55\] |
| Comstock et al (2) | systematic | 27/16913 vs 29/17854 | 8.5 | 0.98 \[0.58, 1.66\] |
| Pooled |  | 1065/191064 vs 1510/166283 | 100.0 | 0.47 \[0.32, 0.71\] (I² = 92.6%)¹ |
| ¹ I² = percentage of total variability in the observed effects due to between-study heterogeneity (Higgins & Thompson 2002); the amount of heterogeneity is Tau² and the prediction interval. |  |  |  |  |

``` r

forest_meta(bcg_or, title = "BCG vaccination by allocation method")
```

![](case-ratio-bcg_files/figure-html/forest-1.png)

## Leave-one-out influence analysis

``` r

render_gt(table_influence(bcg_or))
```

| Study | Odds Ratio \[95% CI\] | I² (% variability)¹ | Tau² |
|:---|:---|---:|---:|
| Omitting Aronson | 0.48 \[0.31, 0.74\] | 93.2 | 0.3616 |
| Omitting Ferguson & Simes | 0.51 \[0.34, 0.76\] | 92.9 | 0.3142 |
| Omitting Rosenthal et al | 0.49 \[0.32, 0.75\] | 93.2 | 0.3464 |
| Omitting Hart & Sutherland | 0.52 \[0.34, 0.78\] | 89.7 | 0.2971 |
| Omitting Frimodt-Moller et al | 0.45 \[0.29, 0.70\] | 93.2 | 0.3515 |
| Omitting Stein & Aronson | 0.48 \[0.31, 0.76\] | 91.5 | 0.3791 |
| Omitting Vandiviere et al | 0.50 \[0.33, 0.76\] | 93.0 | 0.3203 |
| Omitting TPT Madras | 0.44 \[0.29, 0.66\] | 84.9 | 0.2942 |
| Omitting Coetzee & Berjak | 0.46 \[0.29, 0.72\] | 93.3 | 0.3751 |
| Omitting Rosenthal et al (2) | 0.50 \[0.33, 0.77\] | 92.7 | 0.3264 |
| Omitting Comstock et al | 0.45 \[0.29, 0.71\] | 93.2 | 0.3647 |
| Omitting Comstock & Webster | 0.45 \[0.30, 0.68\] | 93.2 | 0.3311 |
| Omitting Comstock et al (2) | 0.44 \[0.29, 0.68\] | 93.2 | 0.3257 |
| ¹ I² = percentage of total variability in the observed effects due to between-study heterogeneity (Higgins & Thompson 2002); the amount of heterogeneity is Tau² and the prediction interval. |  |  |  |

``` r

forest_influence(bcg_or)
```

![](case-ratio-bcg_files/figure-html/influence-forest-1.png)

## Cumulative evidence

The cumulative analysis uses study order in the fitted object. In an
applied review, arrange the source data by publication year before
fitting when a chronological cumulative analysis is intended.

``` r

render_gt(table_cumulative_meta(bcg_or))
```

| Step | Study | Odds Ratio \[95% CI\] | I² (% variability)¹ | Tau² |
|---:|:---|:---|---:|---:|
| 1 | Adding Aronson (k=1) | 0.39 \[0.12, 1.26\] | — | — |
| 2 | Adding Ferguson & Simes (k=2) | 0.25 \[\< 0.01, 21.33\] | 0.0 | 0.0000 |
| 3 | Adding Rosenthal et al (k=3) | 0.25 \[0.10, 0.63\] | 0.0 | 0.0000 |
| 4 | Adding Hart & Sutherland (k=4) | 0.24 \[0.19, 0.30\] | 0.0 | 0.0000 |
| 5 | Adding Frimodt-Moller et al (k=5) | 0.34 \[0.16, 0.73\] | 82.5 | 0.3190 |
| 6 | Adding Stein & Aronson (k=6) | 0.35 \[0.20, 0.62\] | 79.5 | 0.2263 |
| 7 | Adding Vandiviere et al (k=7) | 0.33 \[0.20, 0.54\] | 76.8 | 0.2177 |
| 8 | Adding TPT Madras (k=8) | 0.39 \[0.22, 0.68\] | 95.2 | 0.3794 |
| 9 | Adding Coetzee & Berjak (k=9) | 0.41 \[0.25, 0.68\] | 94.5 | 0.3389 |
| 10 | Adding Rosenthal et al (2) (k=10) | 0.39 \[0.25, 0.61\] | 94.3 | 0.3276 |
| 11 | Adding Comstock et al (k=11) | 0.42 \[0.28, 0.64\] | 93.7 | 0.3161 |
| 12 | Adding Comstock & Webster (k=12) | 0.44 \[0.29, 0.68\] | 93.2 | 0.3257 |
| 13 | Adding Comstock et al (2) (k=13) | 0.47 \[0.32, 0.71\] | 92.6 | 0.3378 |
| ¹ I² = percentage of total variability in the observed effects due to between-study heterogeneity (Higgins & Thompson 2002); the amount of heterogeneity is Tau² and the prediction interval. |  |  |  |  |

``` r

forest_cumulative(bcg_or)
```

![](case-ratio-bcg_files/figure-html/cumulative-forest-1.png)

## Heterogeneity and contribution

``` r

plot_heterogeneity(bcg_or)
```

![](case-ratio-bcg_files/figure-html/heterogeneity-1.png)

A reminder on reading I²: it is the percentage of total variability in
the observed effects that is due to between-study heterogeneity. It does
not estimate the amount of heterogeneity (τ² does, on the scale of the
effect measure), it is not a test for heterogeneity (the Q test is), and
I² \> 50% does not mean large heterogeneity, because I² rises with study
precision and can approach 100% while τ² stays clinically trivial
(Rücker et al. 2008, *BMC Med Res Methodol* 8:79). Judge heterogeneity
by τ² and the prediction interval.

For crowded labels, the angle and automatic export orientation can be
set explicitly:

``` r

plot_heterogeneity(bcg_or, x_angle = 45, orientation = "landscape")
```

![](case-ratio-bcg_files/figure-html/heterogeneity-landscape-1.png)

``` r

plot_baujat(bcg_or)
```

![](case-ratio-bcg_files/figure-html/baujat-1.png)

## Publication-bias assessment

Formal asymmetry statistics can be unavailable for some fitted models.
The function reports that limitation and still returns the supported
diagnostics.

``` r

publication_bias(bcg_or, funnel = "original")
```

![](case-ratio-bcg_files/figure-html/publication-bias-1.png)

Selecting all methods produces a two-by-two diagnostic display. Neither
panel nor overall titles are added by default. Use `panel_titles` and
`title` when labels are required for a manuscript figure.

``` r

publication_bias(
  bcg_or,
  funnel = c("original", "contour", "limitmeta", "trimfill"),
  panel_titles = c(
    original = "Funnel plot", contour = "Contour-enhanced funnel plot",
    limitmeta = "Limit meta-analysis", trimfill = "Trim-and-fill"
  )
)
```

![](case-ratio-bcg_files/figure-html/publication-bias-grid-1.png)

The returned `status` table explains unavailable methods, while
`adjusted` contains the trim-and-fill estimate on the fitted model’s
selected display scale. `min_studies = 10` is the conventional default
for formal asymmetry testing and can be changed explicitly, but values
below three are rejected.

The numerical results, influence patterns, heterogeneity, and possible
small-study effects should be interpreted together rather than using any
single diagnostic as a decision rule.
