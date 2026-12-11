# metapropul

Meta-analysis from study data to publication-ready outputs.

One function fits the model. The same fitted object gives the forest
plot, the results table, subgroups, meta-regression, influence and
cumulative analyses, publication-bias assessment and risk-of-bias
figures. Umbrella reviews are reported without re-pooling the included
reviews. Every number comes from the established engines (`meta`,
`metafor`, `metasens`); metapropul adds the workflow, the checks and the
reporting.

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

Forest plot of 13 BCG trials

## Case studies

Each case study starts from a review question and a bundled dataset, and
ends with the outputs a manuscript needs.

1.  [Does BCG vaccination prevent
    tuberculosis?](https://thinkdenominator.github.io/metapropul/articles/case-ratio-bcg.md)
    Odds ratios, subgroups, influence, cumulative evidence, small-study
    effects.
2.  [How common is tuberculosis, and does latitude explain the
    differences?](https://thinkdenominator.github.io/metapropul/articles/case-proportion-regression.md)
    Proportions and meta-regression.
3.  [Continuous outcomes and risk of
    bias](https://thinkdenominator.github.io/metapropul/articles/case-mean-appraisal.md)
    Mean differences, sensitivity analyses and risk-of-bias figures.
4.  [Correlations, incidence rates and published
    estimates](https://thinkdenominator.github.io/metapropul/articles/case-additional-models.md)
5.  [Umbrella
    reviews](https://thinkdenominator.github.io/metapropul/articles/umbrella-reviews.md)
    Credibility, GRADE, review quality and overlap, without pooling
    reviews.

## The app

The same analyses without writing code:
[`metapropul_app()`](https://thinkdenominator.github.io/metapropul/reference/metapropul_app.md)
runs the package behind a point-and-click interface and shows the exact
R code for every result. [See the
app](https://thinkdenominator.github.io/metapropul/articles/app.md).

## Start here

- [A five-minute
  tour](https://thinkdenominator.github.io/metapropul/articles/metapropul-intro.md)
- [Preparing CSV and Excel
  data](https://thinkdenominator.github.io/metapropul/articles/input-data-formats.md)
- [Function
  reference](https://thinkdenominator.github.io/metapropul/reference/index.md)
