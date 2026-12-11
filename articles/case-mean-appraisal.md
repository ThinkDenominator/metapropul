# Continuous outcomes and risk of bias

This case study demonstrates continuous-outcome meta-analysis and then
uses a second bundled dataset to show risk-of-bias visualisation.

|  |  |
|----|----|
| Question | How large is the mean difference between groups, and is it stable across studies? |
| Data | `dat_normand1999`: means, SDs and sample sizes from 9 studies; `caffeine`: RoB 2 judgements for the appraisal figures. |
| Analysis | Random-effects mean difference with an illustrative subgroup; leave-one-out and cumulative analyses; heterogeneity and the Doi plot; risk-of-bias figures. |
| Outputs | Forest plot, subgroup summary, influence and cumulative forest plots, Doi plot with LFK index, traffic-light and summary risk-of-bias plots, forest plot with risk-of-bias columns. |
| Report | Pooled MD with 95% CI and prediction interval, τ² and I², sensitivity results and the risk-of-bias assessment by domain. |

``` r

library(metapropul)
data("dat_normand1999", package = "metapropul")
dat_normand1999$period <- ifelse(
  seq_len(nrow(dat_normand1999)) <= 4, "Earlier", "Later"
)
```

## Mean difference and subgroup analysis

``` r

mean_md <- meta_mean(
  dat_normand1999, m1i, sd1i, n1i, m2i, sd2i, n2i,
  studylab = source, subgroup = period,
  ci_method = "HK"
)
summary(mean_md)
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
#> Subgroup results
#> ----------------
#> Earlier (k = 4): -35.88 (95% CI: -85.83, 14.06), Tau² = 927.7946, I² = 98.4%, 95% PI: -144.83 to 73.07
#> Later (k = 5): -0.70 (95% CI: -10.26, 8.86), Tau² = 41.0744, I² = 81.1%, 95% PI: -20.86 to 19.47
#> 
#> Test for subgroup differences (random): Q = 4.79, df = 1, p = 0.029
#> 
#> Notes
#> -----
#>   - Continuous outcomes pooled as MD.
#>   - Confidence interval method for random-effects model: HK.
#>   - Subgroup prediction intervals are shown for subgroups with at least three
#>   studies.
#> 
#> For study-level results: object$table
mean_md$meta.subgroup.summary
#> # A tibble: 2 × 16
#>   Subgroup     k Estimate lower upper pred.lower pred.upper      z p.value  Tau2
#>   <chr>    <int>    <dbl> <dbl> <dbl>      <dbl>      <dbl>  <dbl>   <dbl> <dbl>
#> 1 Earlier      4  -35.9   -85.8 14.1      -145.        73.1 -2.29    0.106 928. 
#> 2 Later        5   -0.699 -10.3  8.86      -20.9       19.5 -0.203   0.849  41.1
#> # ℹ 6 more variables: Tau2.lower <dbl>, Tau2.upper <dbl>, Q <dbl>, Q.df <int>,
#> #   Q.p.value <dbl>, I2 <dbl>
```

A fixed-effect standardised mean difference provides a sensitivity
analysis on a common scale.

``` r

mean_smd <- meta_mean(
  dat_normand1999, m1i, sd1i, n1i, m2i, sd2i, n2i,
  studylab = source, subgroup = period,
  measure = "SMD", model = "fixed"
)
summary(mean_smd)
#> 
#> Meta-analysis Summary
#> ----------------------
#> Number of studies: 9
#> Total observations: 1,158 (548 experimental, 610 control)
#> 
#> Pooled SMD = -0.41 (95% CI: -0.53, -0.29)
#> p-value < 0.001
#> Q = 122.42 (df = 8), p < 0.001
#> I² = 93.5%
#> Tau² = 0.7887
#> 
#> Subgroup results
#> ----------------
#> Earlier (k = 4): -0.79 (95% CI: -0.96, -0.61), Tau² = 1.0087, I² = 96.0%
#> Later (k = 5): -0.09 (95% CI: -0.26, 0.07), Tau² = 0.0930, I² = 74.9%
#> 
#> Test for subgroup differences (common): Q = 31.32, df = 1, p < 0.001
#> 
#> Notes
#> -----
#>   - Continuous outcomes pooled as SMD.
#>   - Common-effect model used; Tau² is reported descriptively but not used for
#>   weighting.
#>   - Subgroup-specific prediction intervals are not shown in this summary.
#> 
#> For study-level results: object$table
```

``` r

render_gt(table_meta(mean_md, title = "Continuous-outcome meta-analysis"))
```

| Continuous-outcome meta-analysis |  |  |  |  |  |
|:---|:---|:---|---:|---:|:---|
| Study | Subgroup | Mean (SD) | Total | Weight (%) | Mean Difference \[95% CI\] |
| Edinburgh | Earlier | 55.00 (47.00) vs 75.00 (64.00) | 311 | 11.0 | -20.00 \[-32.47, -7.53\] |
| Orpington-Mild | Earlier | 27.00 (7.00) vs 29.00 (4.00) | 63 | 11.7 | -2.00 \[-4.83, 0.83\] |
| Orpington-Moderate | Earlier | 64.00 (17.00) vs 119.00 (29.00) | 146 | 11.4 | -55.00 \[-62.77, -47.23\] |
| Orpington-Severe | Earlier | 66.00 (20.00) vs 137.00 (48.00) | 36 | 9.6 | -71.00 \[-95.02, -46.98\] |
| Montreal-Home | Later | 14.00 (8.00) vs 18.00 (11.00) | 21 | 11.4 | -4.00 \[-12.15, 4.15\] |
| Montreal-Transfer | Later | 19.00 (7.00) vs 18.00 (4.00) | 109 | 11.7 | 1.00 \[-1.12, 3.12\] |
| Newcastle | Later | 52.00 (45.00) vs 41.00 (34.00) | 67 | 10.3 | 11.00 \[-8.06, 30.06\] |
| Umea | Later | 21.00 (16.00) vs 31.00 (27.00) | 293 | 11.6 | -10.00 \[-14.92, -5.08\] |
| Uppsala | Later | 30.00 (27.00) vs 23.00 (20.00) | 112 | 11.4 | 7.00 \[-1.73, 15.73\] |
| Pooled |  |  | 1158 | 100.0 | -15.11 \[-36.32, 6.11\] (I² = 96.7%)¹ |
| ¹ I² = percentage of total variability in the observed effects due to between-study heterogeneity (Higgins & Thompson 2002); the amount of heterogeneity is Tau² and the prediction interval. |  |  |  |  |  |

``` r

forest_meta(mean_md)
```

![](case-mean-appraisal_files/figure-html/mean-forest-1.png)

## Influence and cumulative analyses

``` r

render_gt(table_influence(mean_md))
```

| Study | Estimate \[95% CI\] | I² (% variability)¹ | Tau² |
|:---|:---|---:|---:|
| Omitting Edinburgh | -14.60 \[-39.30, 10.10\] | 97.0 | 793.5962 |
| Omitting Orpington-Mild | -16.91 \[-41.31, 7.48\] | 97.1 | 773.3246 |
| Omitting Orpington-Moderate | -9.56 \[-29.69, 10.57\] | 88.9 | 459.9333 |
| Omitting Orpington-Severe | -9.27 \[-26.73, 8.19\] | 96.6 | 412.2515 |
| Omitting Montreal-Home | -16.62 \[-41.12, 7.87\] | 97.1 | 781.1150 |
| Omitting Montreal-Transfer | -17.30 \[-41.46, 6.87\] | 96.6 | 756.8217 |
| Omitting Newcastle | -18.11 \[-41.21, 4.99\] | 97.0 | 695.0259 |
| Omitting Umea | -15.88 \[-40.64, 8.88\] | 97.0 | 799.4812 |
| Omitting Uppsala | -17.97 \[-41.53, 5.59\] | 97.0 | 715.3075 |
| ¹ I² = percentage of total variability in the observed effects due to between-study heterogeneity (Higgins & Thompson 2002); the amount of heterogeneity is Tau² and the prediction interval. |  |  |  |

``` r

forest_influence(mean_md)
```

![](case-mean-appraisal_files/figure-html/mean-influence-forest-1.png)

``` r

render_gt(table_cumulative_meta(mean_md))
```

| Step | Study | Estimate \[95% CI\] | I² (% variability)¹ | Tau² |
|---:|:---|:---|---:|---:|
| 1 | Adding Edinburgh (k=1) | -20.00 \[-32.47, -7.53\] | — | — |
| 2 | Adding Orpington-Mild (k=2) | -9.93 \[-123.48, 103.62\] | 86.9 | 140.7057 |
| 3 | Adding Orpington-Moderate (k=3) | -25.58 \[-92.90, 41.74\] | 98.8 | 723.7250 |
| 4 | Adding Orpington-Severe (k=4) | -35.88 \[-85.83, 14.06\] | 98.4 | 927.7946 |
| 5 | Adding Montreal-Home (k=5) | -29.28 \[-67.35, 8.79\] | 97.9 | 876.0678 |
| 6 | Adding Montreal-Transfer (k=6) | -23.99 \[-55.52, 7.53\] | 97.8 | 837.5764 |
| 7 | Adding Newcastle (k=7) | -19.28 \[-47.42, 8.87\] | 97.4 | 846.9858 |
| 8 | Adding Umea (k=8) | -17.97 \[-41.53, 5.59\] | 97.0 | 715.3075 |
| 9 | Adding Uppsala (k=9) | -15.11 \[-36.32, 6.11\] | 96.7 | 684.6462 |
| ¹ I² = percentage of total variability in the observed effects due to between-study heterogeneity (Higgins & Thompson 2002); the amount of heterogeneity is Tau² and the prediction interval. |  |  |  |  |

``` r

forest_cumulative(mean_md)
```

![](case-mean-appraisal_files/figure-html/mean-cumulative-forest-1.png)

## Heterogeneity and DOI assessment

``` r

plot_heterogeneity(mean_md)
```

![](case-mean-appraisal_files/figure-html/mean-heterogeneity-1.png)

``` r

plot_baujat(mean_md)
```

![](case-mean-appraisal_files/figure-html/mean-baujat-1.png)

There are fewer than ten studies, so formal funnel-asymmetry tests have
limited power. The DOI plot and returned LFK index provide a
complementary asymmetry diagnostic; neither establishes publication bias
on its own. DOI/LFK remains available for larger analyses as well.

``` r

lfk <- doi_plot(mean_md)
```

![](case-mean-appraisal_files/figure-html/doi-1.png)

``` r

lfk
#>         LFK index test
#> 
#> LFK index: -3.47 (major asymmetry)
```

## Risk-of-bias figures

The bundled caffeine dataset carries five RoB 2 domain judgements
(`D1`–`D5`) and an overall judgement (`rob`) beside the trial data. Hand
[`plot_rob()`](https://thinkdenominator.github.io/metapropul/reference/plot_rob.md)
the judgement columns and it recognises the study column and the scale:

``` r

data("caffeine", package = "metapropul")
rob <- caffeine[, c("study", "D1", "D2", "D3", "D4", "D5", "rob")]
names(rob)[7] <- "overall"          # name the overall column "overall" so it is drawn last
plot_rob(rob)
```

![](case-mean-appraisal_files/figure-html/rob-traffic-1.png)

``` r

plot_rob_summary(rob)
```

![](case-mean-appraisal_files/figure-html/rob-summary-1.png)

For a fitted model, `appraisal_template(fit)` writes a RoB 2 table with
one row per fitted study; filled in, it goes beside the forest plot with
`forest_meta(fit, rob = )`. (The overall model without subgroups is used
here: drawing judgement cells on a subgroup layout depends on the
installed version of ‘meta’.)

``` r

mean_all <- meta_mean(dat_normand1999, m1i, sd1i, n1i, m2i, sd2i, n2i, studylab = source)
rob_md <- appraisal_template(mean_all)
set.seed(2)
rob_md[-1] <- lapply(rob_md[-1], function(x) sample(c("Low", "Some concerns", "High"), length(x), TRUE))
forest_meta(mean_all, rob = rob_md[, 1:4])
```

![](case-mean-appraisal_files/figure-html/forest-rob-1.png)![](case-mean-appraisal_files/figure-html/forest-rob-2.png)

The heading names the tool (“RoB 2”) and the key under the plot spells
out the domains (A, B, C; O = overall) and the symbols. With your own
column names, `domain_labels = c(D1 = "...", D2 = "...")` sets the
wording in the key and in the traffic-light caption.

Risk-of-bias judgements should inform interpretation and sensitivity
analysis; they are not statistical weights and should not be converted
mechanically into quality scores. Study labels must be unique and
non-empty. Judgement spelling is matched case-insensitively to the
selected template and returned in its canonical form. Missing cells
generate an audit warning and appear as a grey `Missing` category. In
summary plots, `missing_denominator = "all"` retains that category in
the denominator; `"assessed"` reports percentages among completed
judgements only. Both plots remain title-free unless `title` is supplied
explicitly.

For quantitative critical appraisal, the package also supplies detailed
Newcastle–Ottawa cohort and case-control templates, common JBI
study-design templates, and CASP RCT, cohort, case-control, and
systematic-review templates. Use
[`list_appraisal_tools()`](https://thinkdenominator.github.io/metapropul/reference/list_appraisal_tools.md)
to inspect versions and official source links, and
[`appraisal_template()`](https://thinkdenominator.github.io/metapropul/reference/appraisal_template.md)
to create the exact upload schema. The package uses short item codes
rather than reproducing checklist wording.

``` r

list_appraisal_tools("CASP")[, c("tool", "design", "items", "judgements")]
#>                      tool            design items            judgements
#> 14               CASP_RCT               RCT    11 Yes | No | Can't tell
#> 15            CASP_COHORT            Cohort    12 Yes | No | Can't tell
#> 16      CASP_CASE_CONTROL      Case-control    11 Yes | No | Can't tell
#> 17 CASP_SYSTEMATIC_REVIEW Systematic review    10 Yes | No | Can't tell
nos <- appraisal_template("NOS_COHORT", c("Cohort A", "Cohort B"))
names(nos)
#>  [1] "Study"           "Selection 1"     "Selection 2"     "Selection 3"    
#>  [5] "Selection 4"     "Comparability 1" "Comparability 2" "Outcome 1"      
#>  [9] "Outcome 2"       "Outcome 3"
```

[`validate_appraisal()`](https://thinkdenominator.github.io/metapropul/reference/validate_appraisal.md)
and
[`summarise_appraisal()`](https://thinkdenominator.github.io/metapropul/reference/summarise_appraisal.md)
never infer an overall grade for JBI or CASP. Detailed NOS templates
report only the transparent star total; interpretation and any
protocol-defined thresholds remain the review team’s responsibility.
