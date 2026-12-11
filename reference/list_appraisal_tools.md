# List supported risk-of-bias and critical-appraisal tools

Lists the built-in templates available to
[`appraisal_template()`](https://thinkdenominator.github.io/metapropul/reference/appraisal_template.md),
[`validate_appraisal()`](https://thinkdenominator.github.io/metapropul/reference/validate_appraisal.md),
and the risk-of-bias plotting functions. Checklist wording is not
reproduced: item columns use stable short codes and users should
complete them alongside the linked official instrument.

## Usage

``` r
list_appraisal_tools(family = NULL)
```

## Arguments

- family:

  Optional family filter, for example `"JBI"`, `"CASP"`, or `"NOS"`.

## Value

A data frame with tool keys, study designs, versions, allowed
judgements, scoring guidance, and official source links.
