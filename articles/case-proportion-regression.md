# Proportions and meta-regression

This case study estimates tuberculosis event proportions in BCG study
arms and then investigates latitude as a moderator. It demonstrates
single-proportion transformations and the complete meta-regression
workflow.

|  |  |
|----|----|
| Question | What proportion of participants developed tuberculosis, and does latitude explain the differences between studies? |
| Data | `dat_bcg`: events and totals in the vaccinated arm of 13 trials, with latitude and allocation method. |
| Analysis | Proportion meta-analysis on a transformed scale with subgroups; univariable meta-regression; predicted proportions; residual and influence diagnostics; categorical moderators and interactions. |
| Outputs | Forest plot, meta-regression table, predictions, bubble plot with confidence and prediction bands, diagnostic plots. |
| Report | Pooled proportion with 95% CI and prediction interval, the transformation used, the moderator estimate with its CI, residual heterogeneity and R². |

``` r

library(metapropul)
data("dat_bcg", package = "metapropul")
```

## Proportion meta-analysis and subgroups

``` r

prop_logit <- meta_prop(
  dat_bcg, tpos, npos,
  studylab = author, subgroup = alloc,
  ci_method = "HK"
)
summary(prop_logit)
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
#> Subgroup results
#> ----------------
#> random (k = 7): 0.8% (95% CI: 0.3%, 1.7%), Tau² = 0.6068, I² = 82.1%, 95% PI: 0.1% to 5.7%
#> alternate (k = 2): 2.9% (95% CI: 0.0%, 100.0%), Tau² = 4.4961, I² = 99.6%
#> systematic (k = 4): 0.3% (95% CI: 0.1%, 1.2%), Tau² = 0.6090, I² = 91.9%, 95% PI: 0.0% to 5.3%
#>   Caution: Knapp-Hartung inference in subgroup(s) with fewer than 3 studies
#>   can be extremely imprecise; interpret those confidence intervals and
#>   heterogeneity estimates cautiously.
#> 
#> Test for subgroup differences (random): Q = 3.63, df = 2, p = 0.163
#> 
#> Notes
#> -----
#>   - Proportions pooled using logit transformation and back-transformed to
#>   percentages.
#>   - p-value omitted for pooled proportions; focus on the confidence interval
#>   and prediction interval.
#>   - Confidence interval method for random-effects model: HK.
#>   - Subgroup prediction intervals are shown for subgroups with at least three
#>   studies; they are not reported for subgroups with fewer.
#>   - ALERT: duplicate study labels made unique by adding (2), (3), ...:
#>   Rosenthal et al, Comstock et al.
#> 
#> For study-level results: object$table
prop_logit$meta.subgroup.summary
#> # A tibble: 3 × 16
#>   Subgroup       k Estimate     lower  upper pred.lower pred.upper     z p.value
#>   <chr>      <int>    <dbl>     <dbl>  <dbl>      <dbl>      <dbl> <dbl>   <dbl>
#> 1 random         7    0.756   3.37e-1   1.69     0.0968       5.65    NA      NA
#> 2 alternate      2    2.87    1.51e-8 100.0     NA           NA       NA      NA
#> 3 systematic     4    0.335   9.10e-2   1.22     0.0203       5.27    NA      NA
#> # ℹ 7 more variables: Tau2 <dbl>, Tau2.lower <dbl>, Tau2.upper <dbl>, Q <dbl>,
#> #   Q.df <int>, Q.p.value <dbl>, I2 <dbl>
```

The Freeman–Tukey option is retained for compatibility, but its
back-transformation can be difficult to interpret and can behave poorly
when study sizes differ. It is shown below only as a sensitivity
analysis; logit or GLMM approaches are generally preferable for the
primary analysis. metapropul uses `meta`’s sample-size-dependent inverse
for study, subgroup, and pooled PFT results.

``` r

prop_pft <- meta_prop(
  dat_bcg, tpos, npos, studylab = author,
  subgroup = alloc, sm = "PFT", model = "fixed"
)
summary(prop_pft)
#> 
#> Meta-analysis Summary
#> ----------------------
#> Number of studies: 13
#> 
#> Pooled proportion = 0.4% (95% CI: 0.4%, 0.5%)
#> Q = 603.89 (df = 12), p < 0.001
#> I² = 98.0%
#> Tau² = 0.0069
#> 
#> Subgroup results
#> ----------------
#> random (k = 7): 0.4% (95% CI: 0.4%, 0.5%), Tau² = 0.0010, I² = 75.9%
#> alternate (k = 2): 2.0% (95% CI: 1.7%, 2.4%), Tau² = 0.0358, I² = 99.7%
#> systematic (k = 4): 0.3% (95% CI: 0.3%, 0.3%), Tau² = 0.0006, I² = 91.6%
#>   Caution: Knapp-Hartung inference in subgroup(s) with fewer than 3 studies
#>   can be extremely imprecise; interpret those confidence intervals and
#>   heterogeneity estimates cautiously.
#> 
#> Test for subgroup differences (common): Q = 203.96, df = 2, p < 0.001
#> 
#> Notes
#> -----
#>   - Proportions pooled using Freeman-Tukey double arcsine transformation and
#>   back-transformed to percentages.
#>   - PFT may be useful when proportions are close to 0 or 1.
#>   - p-value omitted for pooled proportions; focus on the confidence interval
#>   and prediction interval.
#>   - Common-effect model used; Tau² is reported descriptively but not used for
#>   weighting.
#>   - Subgroup-specific prediction intervals are not shown in this summary.
#>   - ALERT: duplicate study labels made unique by adding (2), (3), ...:
#>   Rosenthal et al, Comstock et al.
#> 
#> For study-level results: object$table
```

``` r

render_gt(table_meta(prop_logit, title = "Tuberculosis events in BCG study arms"))
```

| Tuberculosis events in BCG study arms |  |  |  |  |  |
|:---|:---|---:|---:|---:|:---|
| Study | Subgroup | Events | Total | Weight (%) | Proportion \[95% CI\] |
| Aronson | random | 4 | 123 | 6.9 | 3.3% \[0.9%, 8.1%\] |
| Ferguson & Simes | random | 6 | 306 | 7.3 | 2.0% \[0.7%, 4.2%\] |
| Rosenthal et al | random | 3 | 231 | 6.6 | 1.3% \[0.3%, 3.7%\] |
| Hart & Sutherland | random | 62 | 13598 | 8.1 | 0.5% \[0.3%, 0.6%\] |
| Frimodt-Moller et al | alternate | 33 | 5069 | 8.0 | 0.7% \[0.4%, 0.9%\] |
| Stein & Aronson | alternate | 180 | 1541 | 8.1 | 11.7% \[10.1%, 13.4%\] |
| Vandiviere et al | random | 8 | 2545 | 7.5 | 0.3% \[0.1%, 0.6%\] |
| TPT Madras | random | 505 | 88391 | 8.2 | 0.6% \[0.5%, 0.6%\] |
| Coetzee & Berjak | random | 29 | 7499 | 8.0 | 0.4% \[0.3%, 0.6%\] |
| Rosenthal et al (2) | systematic | 17 | 1716 | 7.9 | 1.0% \[0.6%, 1.6%\] |
| Comstock et al | systematic | 186 | 50634 | 8.2 | 0.4% \[0.3%, 0.4%\] |
| Comstock & Webster | systematic | 5 | 2498 | 7.2 | 0.2% \[0.1%, 0.5%\] |
| Comstock et al (2) | systematic | 27 | 16913 | 8.0 | 0.2% \[0.1%, 0.2%\] |
| Pooled |  | 1065 | 191064 | 100.0 | 0.7% \[0.4%, 1.6%\] (I² = 99.2%)¹ |
| ¹ I² = percentage of total variability in the observed effects due to between-study heterogeneity (Higgins & Thompson 2002); the amount of heterogeneity is Tau² and the prediction interval. |  |  |  |  |  |

``` r

forest_meta(prop_logit)
```

![](case-proportion-regression_files/figure-html/proportion-forest-1.png)

## Univariable meta-regression

Latitude is centred so that the intercept refers to the effect at the
mean latitude. Knapp–Hartung inference is requested explicitly.

``` r

reg_latitude <- meta_reg(
  prop_logit, dat_bcg, ~ ablat,
  studylab = "author", center = "ablat", test = "knha",
  min_studies_per_parameter = 3
)
summary(reg_latitude)
#> 
#> Meta-regression Summary
#> ------------------------
#> Number of studies: 13
#> Test of moderators: QM(df = 1) = 3.15, p = 0.104
#> Residual heterogeneity: QE(df = 11) = 982.41, p < 0.001
#> Tau² without moderators = 1.4477; residual Tau² = 1.2404; R² analog = 14.3%
#> 
#> Coefficients (model scale):
#> ---------------------------
#>  Term    Estimate CI.Lower CI.Upper p.value
#>  intrcpt -4.875   -5.569   -4.182   < 0.001
#>  ablat   0.040    -0.010   0.089    0.104  
#> 
#> Moderator effects on odds-ratio scale:
#> --------------------------------
#>  Term  Estimate CI.Lower CI.Upper
#>  ablat 1.041    0.990    1.094   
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
```

``` r

render_gt(table_meta_reg(reg_latitude))
```

| Term | Estimate \[95% CI\] | p-value | Back-transformed \[95% CI\] |
|:---|:---|:---|:---|
| Intercept | -4.875 \[-5.569, -4.182\] | \< 0.001 |  |
| ablat | 0.040 \[-0.010, 0.089\] | 0.104 | 1.041 \[0.990, 1.094\] |
| k = 13; knha inference; residual Tau² = 1.2404; R² analogue = 14.3%. |  |  |  |
| Overall moderators: QM(1) = 3.15, p = 0.104; ablat: QM(1) = 3.15, p = 0.104 |  |  |  |

## Predicted proportions

``` r

predict_meta_reg(
  reg_latitude,
  newdata = data.frame(ablat = c(10, 30, 50)),
  scale = "response"
)
#> # A tibble: 3 × 7
#>   ablat estimate conf.low conf.high pred.low pred.high scale   
#>   <dbl>    <dbl>    <dbl>     <dbl>    <dbl>     <dbl> <chr>   
#> 1    10    0.298   0.0785      1.12   0.0183      4.65 response
#> 2    30    0.660   0.326       1.33   0.0518      7.86 response
#> 3    50    1.46    0.495       4.20   0.101      17.8  response
```

## Bubble plot with confidence and prediction bands

``` r

plot_meta_reg(reg_latitude, type = "bubble", moderator = "ablat")
```

![](case-proportion-regression_files/figure-html/bubble-1.png)

[`bubble_plot()`](https://thinkdenominator.github.io/metapropul/reference/bubble_plot.md)
is retained as a convenient wrapper around the same plotting system.

``` r

bubble_plot(reg_latitude, moderator = "ablat")
```

![](case-proportion-regression_files/figure-html/bubble-wrapper-1.png)

## Residual, fitted-value, and influence diagnostics

``` r

reg_diagnostics <- diagnose_meta_reg(reg_latitude)
reg_diagnostics$collinearity
#> # A tibble: 1 × 3
#>   Term    VIF flagged
#>   <chr> <dbl> <lgl>  
#> 1 ablat     1 FALSE
head(reg_diagnostics$studies)
#> # A tibble: 6 × 11
#>   Study   observed fitted residual standardized_residual cooks_distance leverage
#>   <chr>      <dbl>  <dbl>    <dbl>                 <dbl>          <dbl>    <dbl>
#> 1 Aronson    -3.39  -4.45    1.06                  0.919        0.108     0.110 
#> 2 Fergus…    -3.91  -4.02    0.103                 0.100        0.00314   0.251 
#> 3 Rosent…    -4.33  -4.53    0.204                 0.170        0.00295   0.0913
#> 4 Hart &…    -5.39  -4.14   -1.25                 -1.27         0.505     0.231 
#> 5 Frimod…    -5.03  -5.69    0.665                 0.679        0.158     0.246 
#> 6 Stein …    -2.02  -4.45    2.43                  2.34         1.08      0.132 
#> # ℹ 4 more variables: dffits <dbl>, covariance_ratio <dbl>,
#> #   max_abs_dfbeta <dbl>, influential <lgl>
```

``` r

plot_meta_reg(reg_latitude, type = "residual")
```

![](case-proportion-regression_files/figure-html/residual-1.png)

``` r

plot_meta_reg(reg_latitude, type = "fitted")
```

![](case-proportion-regression_files/figure-html/fitted-1.png)

``` r

plot_meta_reg(reg_latitude, type = "influence")
```

![](case-proportion-regression_files/figure-html/regression-influence-1.png)

## Categorical moderators and interactions

The multivariable example fixes the categorical reference level,
standardises latitude, and includes an interaction. With only 13
studies, it is deliberately illustrative and should not be treated as a
well-powered substantive model.

``` r

reg_interaction <- meta_reg(
  prop_logit, dat_bcg, ~ ablat * alloc,
  studylab = "author", reference_levels = c(alloc = "random"),
  scale = "ablat", min_studies_per_parameter = 2
)
summary(reg_interaction)
#> 
#> Meta-regression Summary
#> ------------------------
#> Number of studies: 13
#> Test of moderators: QM(df = 5) = 18.69, p = 0.002
#> Residual heterogeneity: QE(df = 7) = 70.31, p < 0.001
#> Tau² without moderators = 1.4477; residual Tau² = 0.6383; R² analog = 55.9%
#> 
#> Coefficients (model scale):
#> ---------------------------
#>  Term                  Estimate CI.Lower CI.Upper p.value
#>  intrcpt               -4.920   -5.568   -4.273   < 0.001
#>  ablat                 0.419    -0.176   1.014    0.167  
#>  allocalternate        1.876    0.536    3.216    0.006  
#>  allocsystematic       -0.715   -1.785   0.354    0.190  
#>  ablat:allocalternate  0.981    -0.223   2.185    0.110  
#>  ablat:allocsystematic -0.034   -1.500   1.432    0.964  
#> 
#> Moderator effects on odds-ratio scale:
#> --------------------------------
#>  Term                  Estimate CI.Lower CI.Upper
#>  ablat                 1.521    0.839    2.757   
#>  allocalternate        6.526    1.709    24.918  
#>  allocsystematic       0.489    0.168    1.425   
#>  ablat:allocalternate  2.667    0.800    8.888   
#>  ablat:allocsystematic 0.966    0.223    4.186   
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
#>   - R² analog: the moderators explain 55.9% of the between-study variance.
#>   - QE tests residual heterogeneity after accounting for moderators.
#>   - QM tests whether moderators jointly explain heterogeneity.
#>   - Use object$meta to access the full rma() model.
reg_interaction$moderator_tests
#> # A tibble: 4 × 5
#>   Term                  QM    df p.value coefficients                           
#>   <chr>              <dbl> <int>   <dbl> <chr>                                  
#> 1 Overall moderators 18.7      5 0.00220 ablat, allocalternate, allocsystematic…
#> 2 ablat               1.91     1 0.167   ablat                                  
#> 3 alloc              12.4      2 0.00201 allocalternate, allocsystematic        
#> 4 ablat:alloc         2.69     2 0.261   ablat:allocalternate, ablat:allocsyste…
diagnose_meta_reg(reg_interaction)$collinearity
#> # A tibble: 5 × 3
#>   Term                    VIF flagged
#>   <chr>                 <dbl> <lgl>  
#> 1 ablat                  1.55 FALSE  
#> 2 allocalternate         1.18 FALSE  
#> 3 allocsystematic        1.13 FALSE  
#> 4 ablat:allocalternate   1.41 FALSE  
#> 5 ablat:allocsystematic  1.23 FALSE
```
