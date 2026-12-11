# metapropul

Meta-analysis from study data to publication-ready outputs.

One function fits the model. The same fitted object gives the forest plot,
the results table, subgroups, meta-regression, influence and cumulative
analyses, publication-bias assessment and risk-of-bias figures. Umbrella
reviews are reported without re-pooling the included reviews. Every number
comes from the established engines (`meta`, `metafor`, `metasens`);
metapropul adds the workflow, the checks and the reporting.

``` r
install.packages("metapropul")
# development version: pak::pak("ThinkDenominator/metapropul")
```

``` r
library(metapropul)
dat_bcg$ncon <- dat_bcg$cpos + dat_bcg$cneg
fit <- meta_ratio(dat_bcg, tpos, npos, cpos, ncon, studylab = author)
summary(fit)
forest_meta(fit)
```

![Forest plot of 13 BCG trials](reference/figures/README-forest-1.png)

## Case studies

Each case study starts from a review question and a bundled dataset, and ends
with the outputs a manuscript needs.

1. [Does BCG vaccination prevent tuberculosis?](articles/case-ratio-bcg.html)
   Odds ratios, subgroups, influence, cumulative evidence, small-study effects.
2. [How common is tuberculosis, and does latitude explain the differences?](articles/case-proportion-regression.html)
   Proportions and meta-regression.
3. [Continuous outcomes and risk of bias](articles/case-mean-appraisal.html)
   Mean differences, sensitivity analyses and risk-of-bias figures.
4. [Correlations, incidence rates and published estimates](articles/case-additional-models.html)
5. [Umbrella reviews](articles/umbrella-reviews.html)
   Credibility, GRADE, review quality and overlap, without pooling reviews.

## The app

The same analyses without writing code: `metapropul_app()` runs the package
behind a point-and-click interface and shows the exact R code for every
result. [See the app](articles/app.html).

## Start here

- [A five-minute tour](articles/metapropul-intro.html)
- [Preparing CSV and Excel data](articles/input-data-formats.html)
- [Function reference](reference/index.html)
