# metapropul

Meta-analysis from study data to publication-ready outputs, in R or in a
point-and-click app.

One function fits the model. The same fitted object gives the forest
plot, the results table, subgroups, meta-regression, influence and
cumulative analyses, small-study and risk-of-bias assessment. Umbrella
reviews are reported without re-pooling the included reviews. Every
estimate comes from the established packages `meta` and `metafor`;
metapropul adds the workflow, the checks and the reporting.

**For** systematic reviewers, epidemiologists, clinicians and students
who want correct defaults, readable output and code they can put in a
manuscript’s supplement.

## Install

``` r

install.packages("metapropul")
# development version: pak::pak("ThinkDenominator/metapropul")
```

## Two minutes, one dataset

``` r

library(metapropul)
dat_bcg$ncon <- dat_bcg$cpos + dat_bcg$cneg
fit <- meta_ratio(dat_bcg, tpos, npos, cpos, ncon, studylab = author)
summary(fit)        # pooled estimate, CI, prediction interval, Q, I², τ²
forest_meta(fit)    # forest plot sized for the number of studies
table_meta(fit)     # publication table (Word, PDF)
```

![Forest plot of 13 BCG trials](reference/figures/README-forest-1.png)

Forest plot of 13 BCG trials

## Which function for my data?

| Your data | Function | Case study |
|----|----|----|
| Events and totals in two groups, or OR/RR/HR with CIs | [`meta_ratio()`](https://thinkdenominator.github.io/metapropul/reference/meta_ratio.md) | [Ratios](https://thinkdenominator.github.io/metapropul/articles/case-ratio-bcg.md) |
| Means, SDs and n per group, or MD/SMD with CIs | [`meta_mean()`](https://thinkdenominator.github.io/metapropul/reference/meta_mean.md) | [Means](https://thinkdenominator.github.io/metapropul/articles/case-mean-appraisal.md) |
| Events and sample sizes in one group | [`meta_prop()`](https://thinkdenominator.github.io/metapropul/reference/meta_prop.md) | [Proportions](https://thinkdenominator.github.io/metapropul/articles/case-proportion-regression.md) |
| Events and person-time | [`meta_rate()`](https://thinkdenominator.github.io/metapropul/reference/meta_rate.md) | [Incidence rates](https://thinkdenominator.github.io/metapropul/articles/case-additional-models.html#meta-analysis-of-incidence-rates) |
| Correlations and n | [`meta_cor()`](https://thinkdenominator.github.io/metapropul/reference/meta_cor.md) | [Correlations](https://thinkdenominator.github.io/metapropul/articles/case-additional-models.html#meta-analysis-of-correlations) |
| Any estimate with SE, variance or CI | [`meta_generic()`](https://thinkdenominator.github.io/metapropul/reference/meta_generic.md) | [Published estimates](https://thinkdenominator.github.io/metapropul/articles/case-additional-models.html#generic-inverse-variance-meta-analysis) |
| Study-level moderators | [`meta_reg()`](https://thinkdenominator.github.io/metapropul/reference/meta_reg.md) | [Meta-regression](https://thinkdenominator.github.io/metapropul/articles/case-proportion-regression.md) |
| Risk-of-bias judgements | [`plot_rob()`](https://thinkdenominator.github.io/metapropul/reference/plot_rob.md), `forest_meta(rob = )` | [Risk of bias](https://thinkdenominator.github.io/metapropul/articles/case-mean-appraisal.md) |
| Several published meta-analyses of one question | [`umbrella_review()`](https://thinkdenominator.github.io/metapropul/reference/umbrella_review.md) | [Umbrella reviews](https://thinkdenominator.github.io/metapropul/articles/umbrella-reviews.md) |

Every case study starts from a review question and a bundled dataset and
ends with what to report. Each page has its R code to download (for
example
[case-ratio-bcg.R](https://thinkdenominator.github.io/metapropul/scripts/case-ratio-bcg.R)),
ready to run or adapt.

## The app

[`metapropul_app()`](https://thinkdenominator.github.io/metapropul/reference/metapropul_app.md)
runs the same analyses without writing code: import or choose an example
dataset, map the columns, run, then customise, export and copy the exact
R code behind every result. Inside RStudio it opens in a window (also
from *Addins*); elsewhere, in the browser.

![The app: result header with Customise, Export and
Code](app/03-result.png)

The app: result header with Customise, Export and Code

[See the app in one
minute](https://thinkdenominator.github.io/metapropul/articles/app.md)

## More

- [A five-minute
  tour](https://thinkdenominator.github.io/metapropul/articles/metapropul-intro.md)
  and [preparing CSV and Excel
  data](https://thinkdenominator.github.io/metapropul/articles/input-data-formats.md)
- [Methods and
  references](https://thinkdenominator.github.io/metapropul/articles/methods.md):
  what each output computes and what to cite
- [Function
  reference](https://thinkdenominator.github.io/metapropul/reference/index.md)
- Questions and problems: [GitHub
  issues](https://github.com/ThinkDenominator/metapropul/issues)
