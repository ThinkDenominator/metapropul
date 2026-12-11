# Create an appraisal data template

Creates a ready-to-write data frame with one study-label column and the
exact item columns and allowed values required by a built-in tool.

## Usage

``` r
appraisal_template(tool = "ROB2", studies = 2L, studylab = "Study")
```

## Arguments

- tool:

  Built-in tool key (default `"ROB2"`); see
  [`list_appraisal_tools()`](https://thinkdenominator.github.io/metapropul/reference/list_appraisal_tools.md).
  A fitted metapropul model may be given here instead:
  `appraisal_template(fit)` writes a RoB 2 template with one row per
  fitted study.

- studies:

  Study labels, a fitted metapropul model (its study labels are used),
  or a positive integer giving the number of placeholder studies.

- studylab:

  Name of the study-label column.

## Value

A data frame. Attributes contain the allowed judgements and source.

## Details

Item columns carry short codes (`D1`, `Q1`, `S1`, ...) rather than the
checklist wording, which is not bundled: fill the template alongside the
official instrument linked in
[`list_appraisal_tools()`](https://thinkdenominator.github.io/metapropul/reference/list_appraisal_tools.md).
Figures built from the template
([`plot_rob()`](https://thinkdenominator.github.io/metapropul/reference/plot_rob.md),
`forest_meta(rob = )`) label the columns with the tool's domain names
where these are short and public, and with the codes otherwise.
