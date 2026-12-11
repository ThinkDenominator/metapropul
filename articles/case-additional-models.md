# Correlations, incidence rates and generic effects

This case study covers three common situations that do not use raw
two-arm means or binary-event counts: published estimates with standard
errors, correlations with sample sizes, and incidence rates based on
person-time.

|  |  |
|----|----|
| Question | How to pool effects that are not two-group counts or means: published estimates, correlations and incidence rates. |
| Data | `Pagliaro1992` (log odds ratios and SEs), a small simulated set of correlations, `lungcancer` (deaths and person-years among smokers). |
| Analysis | Generic inverse-variance pooling; correlations on Fisher’s z; incidence rates per 100,000 person-years; leave-one-out and cumulative analyses. |
| Outputs | Forest plots and tables on the natural scale of each effect. |
| Report | The pooled estimate on its natural scale with 95% CI and prediction interval, the scale it was pooled on, and τ² and I². |

## Generic inverse-variance meta-analysis

[`meta_generic()`](https://thinkdenominator.github.io/metapropul/reference/meta_generic.md)
pools study estimates when an effect and its uncertainty are already
available. `Pagliaro1992` contains log odds ratios and standard errors.
Some identifiers repeat, so `duplicate_action = "make_unique"` preserves
every row while creating unambiguous display labels.

``` r

generic_fit <- meta_generic(
  Pagliaro1992, logOR, selogOR, studylab = id,
  measure = "Odds ratio", backtransform = "exp",
  duplicate_action = "make_unique"
)
summary(generic_fit)
#> 
#> Meta-analysis Summary
#> ----------------------
#> Number of studies: 28
#> Total observations: not available from pre-computed effect sizes
#> 
#> Pooled Odds ratio = 0.54 (95% CI: 0.33, 0.86)
#> Prediction interval: 0.07 – 4.08
#> p-value = 0.012
#> Q = 100.56 (df = 27), p < 0.001
#> I² = 73.2%
#> Tau² = 0.9326
#> 
#> Notes
#> -----
#>   - Generic effects use exp back-transformation.
#>   - Confidence interval method for random-effects model: HK.
#>   - ALERT: duplicate study labels made unique by adding (2), (3), ...: 1, 2.
#> 
#> For study-level results: object$table
```

``` r

render_gt(table_meta(generic_fit))
```

| Study | Weight (%) | Odds ratio \[95% CI\] |
|:---|---:|:---|
| 1 | 3.1 | 0.105 \[0.022, 0.502\] |
| 1 (2) | 4.1 | 0.587 \[0.219, 1.578\] |
| 2 | 4.3 | 0.973 \[0.409, 2.311\] |
| 2 (2) | 4.3 | 0.983 \[0.421, 2.297\] |
| 3 | 3.0 | 0.750 \[0.155, 3.623\] |
| 4 | 4.6 | 0.562 \[0.297, 1.065\] |
| 5 | 2.3 | 0.119 \[0.015, 0.976\] |
| 6 | 3.9 | 0.654 \[0.229, 1.873\] |
| 7 | 4.6 | 0.503 \[0.255, 0.991\] |
| 8 | 3.1 | 0.148 \[0.031, 0.709\] |
| 9 | 2.9 | 6.133 \[1.143, 32.925\] |
| 10 | 1.5 | 12.103 \[0.603, 243.044\] |
| 11 | 3.4 | 0.060 \[0.015, 0.232\] |
| 12 | 3.9 | 0.075 \[0.026, 0.218\] |
| 13 | 3.3 | 0.909 \[0.215, 3.843\] |
| 14 | 3.2 | 0.217 \[0.049, 0.953\] |
| 15 | 4.2 | 0.140 \[0.056, 0.348\] |
| 16 | 4.2 | 3.167 \[1.282, 7.820\] |
| 17 | 4.4 | 0.618 \[0.286, 1.334\] |
| 18 | 4.3 | 0.226 \[0.099, 0.514\] |
| 19 | 4.2 | 0.798 \[0.314, 2.027\] |
| 20 | 1.4 | 0.116 \[0.006, 2.406\] |
| 21 | 4.1 | 0.975 \[0.369, 2.577\] |
| 22 | 4.7 | 1.384 \[0.760, 2.519\] |
| 23 | 4.4 | 0.962 \[0.437, 2.121\] |
| 24 | 2.8 | 0.100 \[0.018, 0.556\] |
| 25 | 3.1 | 0.767 \[0.161, 3.643\] |
| 26 | 2.8 | 4.125 \[0.735, 23.152\] |
| Pooled | 100.0 | 0.535 \[0.333, 0.860\] (I² = 73.2%) |
| I² = percentage of total variability in the observed effects due to between-study heterogeneity (Higgins & Thompson 2002); the amount of heterogeneity is Tau² and the prediction interval. |  |  |

``` r

forest_meta(generic_fit)
```

![Generic inverse-variance meta-analysis of odds
ratios.](case-additional-models_files/figure-html/generic-forest-1.png)

Generic inverse-variance meta-analysis of odds ratios.

    #> Forest plot displayed in Viewer. Use save_as = 'pdf', 'png', or 'tiff' to export.

The analysis is performed on the log scale and displayed on the
odds-ratio scale, avoiding invalid arithmetic while keeping the output
interpretable.

## Meta-analysis of correlations

[`meta_cor()`](https://thinkdenominator.github.io/metapropul/reference/meta_cor.md)
applies Fisher’s z transformation internally and returns results on the
correlation scale. This small dataset is simulated solely to make the
workflow reproducible.

``` r

correlations <- data.frame(
  study = paste("Study", LETTERS[1:8]),
  r = c(0.12, 0.21, 0.35, 0.28, 0.44, 0.18, 0.39, 0.31),
  n = c(82, 115, 74, 160, 93, 126, 105, 141)
)
cor_fit <- meta_cor(correlations, r, n, studylab = study)
summary(cor_fit)
#> 
#> Meta-analysis Summary
#> ----------------------
#> Number of studies: 8
#> 
#> Pooled Correlation = 0.29 (95% CI: 0.20, 0.37)
#> Prediction interval: 0.15 – 0.41
#> p-value < 0.001
#> Q = 9.39 (df = 7), p = 0.226
#> I² = 25.5%
#> Tau² = 0.0023
#> 
#> Notes
#> -----
#>   - Correlations were pooled on Fisher's z scale and are displayed on the
#>   correlation scale.
#>   - Confidence interval method for random-effects model: HK.
#> 
#> For study-level results: object$table
```

``` r

render_gt(table_meta(cor_fit))
```

| Study | Weight (%) | Correlation \[95% CI\] |
|:---|---:|:---|
| Study A | 9.7 | 0.120 \[-0.100, 0.328\] |
| Study B | 12.9 | 0.210 \[0.028, 0.379\] |
| Study C | 8.8 | 0.350 \[0.132, 0.536\] |
| Study D | 16.7 | 0.280 \[0.131, 0.417\] |
| Study E | 10.8 | 0.440 \[0.260, 0.591\] |
| Study F | 13.9 | 0.180 \[0.005, 0.344\] |
| Study G | 12.0 | 0.390 \[0.214, 0.541\] |
| Study H | 15.2 | 0.310 \[0.153, 0.452\] |
| Pooled | 100.0 | 0.286 \[0.197, 0.370\] (I² = 25.5%) |
| I² = percentage of total variability in the observed effects due to between-study heterogeneity (Higgins & Thompson 2002); the amount of heterogeneity is Tau² and the prediction interval. |  |  |

``` r

forest_meta(cor_fit)
```

![Meta-analysis displayed on the correlation
scale.](case-additional-models_files/figure-html/correlation-forest-1.png)

Meta-analysis displayed on the correlation scale.

    #> Forest plot displayed in Viewer. Use save_as = 'pdf', 'png', or 'tiff' to export.

Correlations must lie strictly between -1 and 1, and each study must
have more than three observations. The function checks these conditions
before fitting.

## Meta-analysis of incidence rates

[`meta_rate()`](https://thinkdenominator.github.io/metapropul/reference/meta_rate.md)
pools event rates while accounting for differing amounts of person-time.
`lungcancer` reports deaths and person-years among smokers. Rates are
displayed per 100,000 person-years.

``` r

rate_fit <- meta_rate(
  lungcancer, d.smokers, py.smokers, studylab = study,
  irscale = 100000, irunit = "person-years"
)
summary(rate_fit)
#> 
#> Meta-analysis Summary
#> ----------------------
#> Number of studies: 7
#> 
#> Pooled Incidence rate = 148.52 (95% CI: 103.03, 214.11)
#> Prediction interval: 53.49 – 412.41
#> Q = 246.60 (df = 6), p < 0.001
#> I² = 97.6%
#> Tau² = 0.1518
#> 
#> Notes
#> -----
#>   - Incidence rates are displayed per 100,000 person-years.
#>   - Confidence interval method for random-effects model: HK.
#> 
#> For study-level results: object$table
```

``` r

render_gt(table_meta(rate_fit))
```

| Study | Weight (%) | Rate per 100,000 \[95% CI\] |
|:---|---:|:---|
| British Doctors | 14.1 | 166.089 \[139.765, 197.372\] |
| Men in 9 States | 14.4 | 161.534 \[142.069, 183.666\] |
| U.S. Veterans | 14.6 | 208.656 \[191.455, 227.402\] |
| California Occupational | 14.1 | 81.756 \[69.193, 96.601\] |
| California Legion | 13.8 | 127.681 \[104.747, 155.636\] |
| Canadian Veterans | 14.5 | 256.129 \[229.430, 285.934\] |
| Men in 25 States | 14.5 | 104.479 \[94.714, 115.250\] |
| Pooled | 100.0 | 148.524 \[103.027, 214.113\] (I² = 97.6%) |
| I² = percentage of total variability in the observed effects due to between-study heterogeneity (Higgins & Thompson 2002); the amount of heterogeneity is Tau² and the prediction interval. |  |  |

``` r

forest_meta(rate_fit)
```

![Incidence-rate meta-analysis per 100,000
person-years.](case-additional-models_files/figure-html/rate-forest-1.png)

Incidence-rate meta-analysis per 100,000 person-years.

    #> Forest plot displayed in Viewer. Use save_as = 'pdf', 'png', or 'tiff' to export.

Zero-event studies are retained using the requested continuity
correction. The original events and person-time remain in the fitted
object’s analysis data for audit and reporting.

## Sensitivity and evidence-accumulation diagnostics

The same diagnostic workflow is available for all three model families.
The leave-one-out table shows whether omitting a study materially
changes the pooled result or heterogeneity. Cumulative analysis is
order-dependent, so the input should first be sorted into a
scientifically meaningful order such as publication year.

``` r

render_gt(table_influence(cor_fit))
```

| Study | Correlation \[95% CI\] | I² (% variability)¹ | Tau² |
|:---|:---|---:|---:|
| Omitting Study A | 0.301 \[0.215, 0.383\] | 11.8 | 0.0007 |
| Omitting Study B | 0.297 \[0.195, 0.392\] | 30.0 | 0.0033 |
| Omitting Study C | 0.279 \[0.176, 0.376\] | 33.2 | 0.0034 |
| Omitting Study D | 0.287 \[0.177, 0.390\] | 36.1 | 0.0053 |
| Omitting Study E | 0.266 \[0.182, 0.346\] | 2.8 | 0.0000 |
| Omitting Study F | 0.302 \[0.207, 0.392\] | 21.3 | 0.0012 |
| Omitting Study G | 0.271 \[0.174, 0.362\] | 22.7 | 0.0015 |
| Omitting Study H | 0.282 \[0.173, 0.384\] | 35.3 | 0.0049 |
| ¹ I² = percentage of total variability in the observed effects due to between-study heterogeneity (Higgins & Thompson 2002); the amount of heterogeneity is Tau² and the prediction interval. |  |  |  |

``` r

forest_influence(cor_fit)
```

![Leave-one-out analysis on the correlation
scale.](case-additional-models_files/figure-html/additional-influence-1.png)

Leave-one-out analysis on the correlation scale.

    #> Influence plot displayed in Plots pane. Use save_as = 'pdf', 'png', or 'tiff' for publication-quality export.

``` r

forest_cumulative(rate_fit)
```

![Cumulative incidence-rate
meta-analysis.](case-additional-models_files/figure-html/additional-cumulative-1.png)

Cumulative incidence-rate meta-analysis.

    #> Forest plot displayed in Viewer. Use save_as = 'pdf' or 'png' for publication-quality export.

``` r

plot_baujat(generic_fit)
```

![Standard Baujat diagnostics for the generic-effect
model.](case-additional-models_files/figure-html/additional-baujat-1.png)

Standard Baujat diagnostics for the generic-effect model.

    #> Baujat plot displayed in Viewer. Use save_as = 'pdf', 'png', or 'tiff' to export.

[`plot_baujat()`](https://thinkdenominator.github.io/metapropul/reference/plot_baujat.md)
uses the fitted model by default: common-effect for a fixed model and
random-effects otherwise. Set `pooled = "common"` or `"random"` to
request an explicit sensitivity calculation.

## Choosing a function

Use
[`meta_generic()`](https://thinkdenominator.github.io/metapropul/reference/meta_generic.md)
for an effect estimate with a standard error, variance, or confidence
interval;
[`meta_cor()`](https://thinkdenominator.github.io/metapropul/reference/meta_cor.md)
for correlations and sample sizes; and
[`meta_rate()`](https://thinkdenominator.github.io/metapropul/reference/meta_rate.md)
for event counts with person-time. For raw binary, continuous, or
proportion data, use
[`meta_ratio()`](https://thinkdenominator.github.io/metapropul/reference/meta_ratio.md),
[`meta_mean()`](https://thinkdenominator.github.io/metapropul/reference/meta_mean.md),
or
[`meta_prop()`](https://thinkdenominator.github.io/metapropul/reference/meta_prop.md)
instead.
