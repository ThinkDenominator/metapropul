# Example umbrella-review data: review-study membership

Which primary study each fictitious review in
[`umbrella_reviews`](https://thinkdenominator.github.io/metapropul/reference/umbrella_reviews.md)
included, in long format (one row per review-primary-study membership),
for
[`study_overlap()`](https://thinkdenominator.github.io/metapropul/reference/study_overlap.md).

## Usage

``` r
data(umbrella_overlap)
```

## Format

A data frame with 50 rows and 4 variables:

- review:

  Review label, matching `umbrella_reviews$review`

- primary_study:

  Primary-study identifier ("S1" to "S19")

- outcome:

  Outcome the membership refers to

- included:

  Inclusion indicator (all `TRUE`)

## Source

Synthetic data created for the package.

## Details

Only included studies are listed, so `included` is `TRUE` in every row.
Leave `included` unmapped unless a file lists every eligible
review-study pair with `FALSE` for the pairs that were not included;
mapping it here would make every absent pair count as structurally
missing.

## See also

[`study_overlap`](https://thinkdenominator.github.io/metapropul/reference/study_overlap.md),
[`umbrella_reviews`](https://thinkdenominator.github.io/metapropul/reference/umbrella_reviews.md)

## Examples

``` r
data(umbrella_overlap)
overlap <- study_overlap(umbrella_overlap, "review", "primary_study", outcome = "outcome")
overlap$overall
#> # A tibble: 2 × 8
#>   Outcome  Occurrences UniqueStudies Reviews StructuralMissing   CCA CCA.percent
#>   <chr>          <int>         <int>   <int>             <int> <dbl>       <dbl>
#> 1 Mortali…          35            19       3                 0 0.421        42.1
#> 2 Readmis…          15            10       2                 0 0.5          50  
#> # ℹ 1 more variable: Interpretation <chr>
```
