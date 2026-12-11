# Default forest-plot labels of a fitted model

Returns the labels a forest plot of `x` uses by default, keyed by
meaning rather than by position, so that you can see what is editable
and pass a changed copy to `forest_meta(x, labels = ...)`. Only the keys
that apply to the model family are returned: a proportion model has no
experimental or control group, a correlation model has no event column.

## Usage

``` r
forest_labels(x)
```

## Arguments

- x:

  A fitted metapropul meta-analysis object.

## Value

A named list of character strings. Keys: `study`, `events`, `total`,
`mean`, `sd`, `person_time`, `experimental`, `control`, `effect`, `ci`,
`weight`, `pooled`, `prediction`, `axis` (`""` when the axis has no
label by default), `subgroup` (when the model has subgroups), `title`
and `footer` (`""` = none). The same keys are accepted by the `labels`
argument of
[`forest_meta`](https://thinkdenominator.github.io/metapropul/reference/forest_meta.md),
[`forest_cumulative`](https://thinkdenominator.github.io/metapropul/reference/forest_cumulative.md)
and `forest_meta(rob = )`; arm-specific keys (`events_experimental`,
`total_control`, ...) are accepted there as well.

## See also

[`forest_meta`](https://thinkdenominator.github.io/metapropul/reference/forest_meta.md)

## Examples

``` r
fit <- meta_prop(dat_bcg, tpos, npos, studylab = author, duplicate_action = "make_unique")
forest_labels(fit)
#> $study
#> [1] "Study"
#> 
#> $events
#> [1] "Events"
#> 
#> $total
#> [1] "Total"
#> 
#> $effect
#> [1] "Proportion"
#> 
#> $ci
#> [1] "95% CI"
#> 
#> $weight
#> [1] "Weight"
#> 
#> $pooled
#> [1] "Total (95% CI)"
#> 
#> $prediction
#> [1] "Prediction interval"
#> 
#> $axis
#> [1] "Proportion (%)"
#> 
#> $title
#> [1] ""
#> 
#> $footer
#> [1] ""
#> 
# \donttest{
forest_meta(fit, study = "Trial", effect = "Prevalence")

#> Forest plot displayed in Viewer. Use save_as = 'pdf' or 'png' for publication-quality export.
# }
```
