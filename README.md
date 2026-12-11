
<!-- README.md is generated from README.Rmd. Please edit that file. -->

# metapropul <img src="man/figures/logo.png" align="right" height="138" alt="metapropul logo" />

<!-- badges: start -->

[![R-CMD-check](https://github.com/ThinkDenominator/metapropul/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ThinkDenominator/metapropul/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/ThinkDenominator/metapropul/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/ThinkDenominator/metapropul/actions/workflows/pkgdown.yaml)
<!-- badges: end -->

**Meta-analysis from study data to publication-ready outputs, in one
consistent workflow.**

One function fits the model. The same fitted object gives you the forest
plot, the results table, subgroups, meta-regression, influence and
cumulative analyses, publication-bias diagnostics and risk-of-bias
figures. Every number comes from the established engines (`meta`,
`metafor`, `metasens`); metapropul adds the workflow, the checks and the
reporting. If you would rather not write code, the same functions sit
behind a point-and-click app that writes the R code for you.

## Install

``` r
# install.packages("pak")
pak::pak("ThinkDenominator/metapropul")
```

## Two minutes, one dataset

Thirteen BCG vaccination trials (Colditz et al. 1994), odds ratio of
tuberculosis, random effects with the Knapp–Hartung interval:

``` r
library(metapropul)

dat_bcg$ncon <- dat_bcg$cpos + dat_bcg$cneg     # control totals
fit <- meta_ratio(dat_bcg, tpos, npos, cpos, ncon, studylab = author)
summary(fit)
#> 
#> Meta-analysis Summary
#> ----------------------
#> Number of studies: 13
#> Total observations: 357,347 (191,064 experimental, 166,283 control)
#> Total events: 2,575
#> 
#> Pooled OR = 0.47 (95% CI: 0.32, 0.71)
#> Prediction interval: 0.13 – 1.79
#> p-value = 0.002
#> Q = 163.16 (df = 12), p < 0.001
#> I² = 92.6%
#> Tau² = 0.3378
#> 
#> Notes
#> -----
#>   - Pooled OR < 1: lower odds in the experimental group.
#>   - Confidence interval method for random-effects model: HK.
#>   - ALERT: duplicate study labels made unique by adding (2), (3), ...:
#>   Rosenthal et al, Comstock et al.
#> 
#> For study-level results: object$table
```

The summary reports the pooled estimate, its confidence interval, the
prediction interval, Q, I² and τ², then the facts about *this* fit — the
scale, the CI method, any zero-cell correction, any rows excluded and
why — and nothing else.

``` r
forest_meta(fit)
```

<img src="man/figures/README-forest-1.png" alt="" width="100%" />

The plot is sized for the number of studies and exports to PDF, PNG or
TIFF with `save_as =`. Every part of it is one plain argument:
`forest_meta(fit, study = "Trial", experimental = "BCG", control = "No BCG", weight = FALSE, colour = "black", sort = "effect")`;
`forest_meta(fit, rob = rob)` adds risk-of-bias judgements beside it,
with the tool named in the heading and the domains and symbols explained
under the plot.

``` r
table_meta(fit)                 # gt table: study rows, pooled row, Word/PDF export
```

``` r
sub <- meta_ratio(dat_bcg, tpos, npos, cpos, ncon, studylab = author, subgroup = alloc)
table_subgroups(sub)
```

<div id="xmmcfcgxjf" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#xmmcfcgxjf table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}
&#10;#xmmcfcgxjf thead, #xmmcfcgxjf tbody, #xmmcfcgxjf tfoot, #xmmcfcgxjf tr, #xmmcfcgxjf td, #xmmcfcgxjf th {
  border-style: none;
}
&#10;#xmmcfcgxjf p {
  margin: 0;
  padding: 0;
}
&#10;#xmmcfcgxjf .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}
&#10;#xmmcfcgxjf .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}
&#10;#xmmcfcgxjf .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}
&#10;#xmmcfcgxjf .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}
&#10;#xmmcfcgxjf .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#xmmcfcgxjf .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#xmmcfcgxjf .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}
&#10;#xmmcfcgxjf .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 9px;
  padding-bottom: 10px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}
&#10;#xmmcfcgxjf .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}
&#10;#xmmcfcgxjf .gt_column_spanner_outer:first-child {
  padding-left: 0;
}
&#10;#xmmcfcgxjf .gt_column_spanner_outer:last-child {
  padding-right: 0;
}
&#10;#xmmcfcgxjf .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 9px;
  padding-bottom: 9px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}
&#10;#xmmcfcgxjf .gt_spanner_row {
  border-bottom-style: hidden;
}
&#10;#xmmcfcgxjf .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}
&#10;#xmmcfcgxjf .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}
&#10;#xmmcfcgxjf .gt_from_md > :first-child {
  margin-top: 0;
}
&#10;#xmmcfcgxjf .gt_from_md > :last-child {
  margin-bottom: 0;
}
&#10;#xmmcfcgxjf .gt_row {
  padding-top: 7px;
  padding-bottom: 7px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #E5E7EB;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}
&#10;#xmmcfcgxjf .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#xmmcfcgxjf .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}
&#10;#xmmcfcgxjf .gt_row_group_first td {
  border-top-width: 2px;
}
&#10;#xmmcfcgxjf .gt_row_group_first th {
  border-top-width: 2px;
}
&#10;#xmmcfcgxjf .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#xmmcfcgxjf .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}
&#10;#xmmcfcgxjf .gt_first_summary_row.thick {
  border-top-width: 2px;
}
&#10;#xmmcfcgxjf .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#xmmcfcgxjf .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#xmmcfcgxjf .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}
&#10;#xmmcfcgxjf .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}
&#10;#xmmcfcgxjf .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}
&#10;#xmmcfcgxjf .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}
&#10;#xmmcfcgxjf .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#xmmcfcgxjf .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#xmmcfcgxjf .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}
&#10;#xmmcfcgxjf .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}
&#10;#xmmcfcgxjf .gt_left {
  text-align: left;
}
&#10;#xmmcfcgxjf .gt_center {
  text-align: center;
}
&#10;#xmmcfcgxjf .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}
&#10;#xmmcfcgxjf .gt_font_normal {
  font-weight: normal;
}
&#10;#xmmcfcgxjf .gt_font_bold {
  font-weight: bold;
}
&#10;#xmmcfcgxjf .gt_font_italic {
  font-style: italic;
}
&#10;#xmmcfcgxjf .gt_super {
  font-size: 65%;
}
&#10;#xmmcfcgxjf .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}
&#10;#xmmcfcgxjf .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}
&#10;#xmmcfcgxjf .gt_indent_1 {
  text-indent: 5px;
}
&#10;#xmmcfcgxjf .gt_indent_2 {
  text-indent: 10px;
}
&#10;#xmmcfcgxjf .gt_indent_3 {
  text-indent: 15px;
}
&#10;#xmmcfcgxjf .gt_indent_4 {
  text-indent: 20px;
}
&#10;#xmmcfcgxjf .gt_indent_5 {
  text-indent: 25px;
}
&#10;#xmmcfcgxjf .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}
&#10;#xmmcfcgxjf div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>
<table class="gt_table" data-quarto-disable-processing="false" data-quarto-bootstrap="false">
  <thead>
    <tr class="gt_col_headings">
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" style="font-weight: bold;" scope="col" id="Subgroup">Subgroup</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_right" rowspan="1" colspan="1" style="font-weight: bold;" scope="col" id="k">k</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" style="font-weight: bold;" scope="col" id="Estimate-[95%-CI]">OR [95% CI]</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_right" rowspan="1" colspan="1" style="font-weight: bold;" scope="col" id="p">p</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" style="font-weight: bold;" scope="col" id="Prediction-interval">Prediction interval</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" style="font-weight: bold;" scope="col" id="Tau²-[95%-CI]">Tau² [95% CI]</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_right" rowspan="1" colspan="1" style="font-weight: bold;" scope="col" id="Q-(df)">Q (df)</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" style="font-weight: bold;" scope="col" id="Q-p">p (Q)</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_right" rowspan="1" colspan="1" style="font-weight: bold;" scope="col" id="I²-(%)">I² (%)</th>
    </tr>
  </thead>
  <tbody class="gt_table_body">
    <tr><td headers="Subgroup" class="gt_row gt_left">random</td>
<td headers="k" class="gt_row gt_right">7</td>
<td headers="Estimate [95% CI]" class="gt_row gt_left">0.370 [0.196, 0.698]</td>
<td headers="p" class="gt_row gt_right">0.009</td>
<td headers="Prediction interval" class="gt_row gt_left">0.066 to 2.061</td>
<td headers="Tau² [95% CI]" class="gt_row gt_left">0.4131 [0.1119, 1.9098]</td>
<td headers="Q (df)" class="gt_row gt_right">111.31 (6)</td>
<td headers="Q p" class="gt_row gt_left">&lt; 0.001</td>
<td headers="I² (%)" class="gt_row gt_right">94.6</td></tr>
    <tr><td headers="Subgroup" class="gt_row gt_left">alternate</td>
<td headers="k" class="gt_row gt_right">2</td>
<td headers="Estimate [95% CI]" class="gt_row gt_left">0.540 [0.005, 58.195]</td>
<td headers="p" class="gt_row gt_right">0.343</td>
<td headers="Prediction interval" class="gt_row gt_left">—</td>
<td headers="Tau² [95% CI]" class="gt_row gt_left">0.2421 [0.0234, ≥ 100]</td>
<td headers="Q (df)" class="gt_row gt_right">8.83 (1)</td>
<td headers="Q p" class="gt_row gt_left">0.003</td>
<td headers="I² (%)" class="gt_row gt_right">88.7</td></tr>
    <tr><td headers="Subgroup" class="gt_row gt_left">systematic</td>
<td headers="k" class="gt_row gt_right">4</td>
<td headers="Estimate [95% CI]" class="gt_row gt_left">0.651 [0.199, 2.125]</td>
<td headers="p" class="gt_row gt_right">0.332</td>
<td headers="Prediction interval" class="gt_row gt_left">0.061 to 6.966</td>
<td headers="Tau² [95% CI]" class="gt_row gt_left">0.4200 [0.0640, 8.3452]</td>
<td headers="Q (df)" class="gt_row gt_right">16.93 (3)</td>
<td headers="Q p" class="gt_row gt_left">&lt; 0.001</td>
<td headers="I² (%)" class="gt_row gt_right">82.3</td></tr>
  </tbody>
  <tfoot>
    <tr class="gt_sourcenotes">
      <td class="gt_sourcenote" colspan="9">Test for subgroup differences: Q = 1.76, df = 2, p = 0.414.</td>
    </tr>
    <tr class="gt_sourcenotes">
      <td class="gt_sourcenote" colspan="9">Prediction intervals are not reported for subgroups with fewer than three studies.</td>
    </tr>
    <tr class="gt_sourcenotes">
      <td class="gt_sourcenote" colspan="9">≥ 100: the upper confidence limit of Tau² is unbounded for this subgroup.</td>
    </tr>
  </tfoot>
</table>
</div>

``` r
publication_bias(fit, funnel = "contour")
```

<img src="man/figures/README-bias-1.png" alt="" width="100%" />

Asymmetry tests, trim-and-fill and limit meta-analysis are reported as
what they test or estimate — never as “publication bias present”.

## What is covered

| You have | Use | Also available |
|----|----|----|
| Events and totals in two groups, or OR/RR/HR with CIs | `meta_ratio()` | zero-cell handling, subgroups, HK and ad hoc corrections |
| Means, SDs and n per group, or MD/SMD with CIs | `meta_mean()` | MD and SMD, subgroups |
| Events and sample sizes (single arm) | `meta_prop()` | logit or Freeman–Tukey, GLMM, subgroups |
| Any estimate with SE, variance or CI | `meta_generic()` | log or identity scale |
| Correlations and n | `meta_cor()` | Fisher’s z |
| Events and person-time | `meta_rate()` | rate per chosen unit |
| Study-level moderators | `meta_reg()` | predictions, diagnostics, bubble plots |
| Reviewer judgements (RoB 2, ROBINS-I, QUADAS-2, NOS, custom) | `plot_rob()`, `forest_meta(rob = )` | validation, summary figures |
| Several published meta-analyses of the same question | `umbrella_review()` | credibility classes, GRADE, overlap (CCA), review quality |

Every model object works with `forest_meta()`, `table_meta()`,
`forest_influence()`, `forest_cumulative()`, `plot_heterogeneity()`,
`plot_baujat()`, `publication_bias()` and `doi_plot()`.

## The app

```r
install.packages(c("shiny", "bslib", "readxl"))   # once
metapropul_app()
```

Data → Analyse → Explore → Assess → Report, with bundled examples on every
data panel, CSV/Excel import with a template for each data type, every result
exported as PNG/SVG/PDF/TIFF or Word/CSV/PDF, and **Customise**, **Export**
and **Code** on every result: Code shows the exact R call that produced it.
The Report stage writes the whole session as an R script or a Quarto
document. Inside RStudio the app opens in a dialog window (also from
*Addins ▸ metapropul*); elsewhere, in the browser. See
`vignette("app", package = "metapropul")`.

## Learn more

The vignettes are installed with the package and listed by
`browseVignettes("metapropul")`:

- `vignette("metapropul-intro")` — a five-minute tour
- `vignette("input-data-formats")` — preparing CSV and Excel data
- `vignette("case-ratio-bcg")`,
  `vignette("case-proportion-regression")`,
  `vignette("case-mean-appraisal")`,
  `vignette("case-additional-models")` — worked reviews of binary,
  proportion, continuous and other outcomes
- `vignette("umbrella-reviews")` — umbrella reviews
- `vignette("app")` — the graphical interface

metapropul is a [Think Denominator](https://thinkdenominator.com)
package. Please report problems at
<https://github.com/ThinkDenominator/metapropul/issues>.
