# Example umbrella-review data: primary-study estimates

The primary-study estimates inside each fictitious review in
[`umbrella_reviews`](https://thinkdenominator.github.io/metapropul/reference/umbrella_reviews.md)
(one row per study within each review), for the re-analysis diagnostics
of
[`diagnose_umbrella_primary()`](https://thinkdenominator.github.io/metapropul/reference/diagnose_umbrella_primary.md)
that the Class I and II credibility criteria of
[`classify_umbrella()`](https://thinkdenominator.github.io/metapropul/reference/classify_umbrella.md)
need.

## Usage

``` r
data(umbrella_primary)
```

## Format

A data frame with 50 rows and 7 variables:

- outcome:

  Outcome

- review:

  Source review, matching `umbrella_reviews$review`

- primary_study:

  Primary-study identifier

- effect:

  Study effect (risk ratio)

- lower, upper:

  Study 95% confidence limits

- participants:

  Participants in the study

## Source

Synthetic data created for the package.

## See also

[`diagnose_umbrella_primary`](https://thinkdenominator.github.io/metapropul/reference/diagnose_umbrella_primary.md),
[`umbrella_reviews`](https://thinkdenominator.github.io/metapropul/reference/umbrella_reviews.md)

## Examples

``` r
data(umbrella_primary)
head(umbrella_primary)
#>     outcome     review primary_study effect lower upper participants
#> 1 Mortality Jones 2019            S1  1.146 0.846 1.552          834
#> 2 Mortality Jones 2019            S2  0.645 0.551 0.755         3114
#> 3 Mortality Jones 2019            S3  1.302 0.849 1.995          421
#> 4 Mortality Jones 2019            S4  0.926 0.786 1.091         2848
#> 5 Mortality Jones 2019            S5  0.791 0.653 0.958         2105
#> 6 Mortality Jones 2019           S13  0.490 0.253 0.950          175
```
