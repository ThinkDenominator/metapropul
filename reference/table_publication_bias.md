# Tabulate publication-bias diagnostics

Tabulate publication-bias diagnostics

## Usage

``` r
table_publication_bias(object, output = c("gt", "data"), title = NULL)
```

## Arguments

- object:

  A result returned by
  [`publication_bias()`](https://thinkdenominator.github.io/metapropul/reference/publication_bias.md).

- output:

  `"gt"` or `"data"`.

- title:

  Optional title.

## Value

A `gt` table or data frame containing method availability, test
statistics, p-values, failure reasons, and the adjusted trim-and-fill
estimate on its documented display scale. Limit meta-analysis
availability is reported even when no plot was requested. For
trim-and-fill, `Statistic` is the number of imputed studies and no
p-value is reported.
