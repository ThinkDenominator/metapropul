# Example umbrella-review data: reported meta-analysis results

A small synthetic umbrella-review data set used in the examples and the
vignette. Three fictitious systematic reviews report two outcomes; one
review reports only Mortality. The reviews, studies and numbers are
invented for illustration and do not describe any real intervention.

## Usage

``` r
data(umbrella_reviews)
```

## Format

A data frame with 5 rows and 17 variables:

- outcome:

  Outcome ("Mortality" or "Readmission")

- review:

  Review label

- effect:

  Reported pooled effect (risk ratio)

- lower, upper:

  Reported 95% confidence limits

- measure:

  Effect measure ("RR")

- studies:

  Number of primary studies in the reported result

- participants:

  Number of participants

- i2:

  Reported I-squared (percent)

- p_value:

  Reported p-value of the pooled effect

- pred_lower, pred_upper:

  Reported 95% prediction interval

- year:

  Publication year of the review

- quality:

  Reviewers' overall review-quality judgement ("High", "Moderate",
  "Low")

- risk_of_bias:

  Reviewers' risk-of-bias judgement for the review ("Low", "Some
  concerns", "High")

- certainty:

  Reviewers' reported GRADE certainty ("High", "Moderate", "Low")

- rob_grade:

  GRADE risk-of-bias judgement for
  [`grade_umbrella()`](https://thinkdenominator.github.io/metapropul/reference/grade_umbrella.md)
  ("not_serious", "serious", "very_serious")

## Source

Synthetic data created for the package.

## Details

The three tables are linked by the `review` and `outcome` columns:
`umbrella_reviews` holds one row per reported meta-analysis result,
[`umbrella_overlap`](https://thinkdenominator.github.io/metapropul/reference/umbrella_overlap.md)
lists which primary study each review included, and
[`umbrella_primary`](https://thinkdenominator.github.io/metapropul/reference/umbrella_primary.md)
holds the primary-study estimates inside each review. Nothing is pooled
across reviews anywhere in the umbrella workflow.

## See also

[`umbrella_review`](https://thinkdenominator.github.io/metapropul/reference/umbrella_review.md),
[`umbrella_overlap`](https://thinkdenominator.github.io/metapropul/reference/umbrella_overlap.md),
[`umbrella_primary`](https://thinkdenominator.github.io/metapropul/reference/umbrella_primary.md)

## Examples

``` r
data(umbrella_reviews)
umb <- umbrella_review(umbrella_reviews, "outcome", "review", "effect", "lower", "upper",
  studies = "studies", participants = "participants", i2 = "i2", p_value = "p_value",
  pred_lower = "pred_lower", pred_upper = "pred_upper", year = "year",
  quality = "quality", risk_of_bias = "risk_of_bias")
umb
#> 
#> Umbrella review
#> ---------------
#> Systematic reviews/meta-analyses: 3 
#> Outcomes: 2 
#> Outcomes represented by multiple reviews: 2 
#> Effect scale: ratio 
#> 
#> Reported results (as published; not pooled)
#>  Outcome     Review     Estimate [95% CI] k  I2 (%) p      
#>  Mortality   Smith 2021 0.80 [0.68; 0.94] 12 42     0.004  
#>  Mortality   Jones 2019 0.92 [0.78; 1.08] 8  58     0.230  
#>  Mortality   Lee 2023   0.78 [0.70; 0.87] 15 35     < 0.001
#>  Readmission Smith 2021 1.10 [0.95; 1.27] 6  61     0.200  
#>  Readmission Lee 2023   1.25 [1.05; 1.49] 9  20     0.012  
```
