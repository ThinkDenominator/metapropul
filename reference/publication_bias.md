# Publication bias assessment

Performs Egger's and Begg's tests, computes trim-and-fill, and
optionally displays one or more publication bias plots arranged in a
grid automatically.

## Usage

``` r
publication_bias(
  object,
  funnel = NULL,
  title = NULL,
  panel_titles = NULL,
  save_as = c("viewer", "pdf", "png", "tiff"),
  filename = NULL,
  width = 10,
  height = 8,
  min_studies = 10L,
  plot_method = NULL
)
```

## Arguments

- object:

  A meta-analysis object from
  [`meta_ratio()`](https://thinkdenominator.github.io/metapropul/reference/meta_ratio.md),
  [`meta_mean()`](https://thinkdenominator.github.io/metapropul/reference/meta_mean.md),
  or
  [`meta_prop()`](https://thinkdenominator.github.io/metapropul/reference/meta_prop.md).

- funnel:

  Which funnel plot(s) to draw: any of `"original"`, `"contour"`,
  `"trimfill"`, `"limitmeta"`; several give a panel. `NULL` (default)
  runs the tests without a plot.

- title:

  Optional character string used as the overall plot title (printed via
  [`mtext()`](https://rdrr.io/r/graphics/mtext.html) above the grid). No
  overall title is drawn by default.

- panel_titles:

  Optional named character vector giving labels for plot methods. Panels
  are untitled by default.

- save_as:

  `"viewer"` (default), `"pdf"`, `"png"`, or `"tiff"`.

- filename:

  Optional filename for export.

- width, height:

  Export dimensions in inches (default 10 x 8).

- min_studies:

  Minimum number of studies required for formal asymmetry tests and
  trim-and-fill. The default of 10 follows conventional guidance; values
  below 3 are not allowed.

- plot_method:

  Former name of `funnel`; still accepted.

## Value

Invisibly returns a list with Begg's test, Egger's test, trim-and-fill,
and limit meta-analysis results where available.

## Examples

``` r
# \donttest{
data(dat_bcg, package = "metapropul")
result <- meta_prop(
  data = dat_bcg,
  event = "tpos",
  n = "npos",
  studylab = "author"
)
#> Warning: Duplicate study label(s) were made unique by adding (2), (3), ...: Rosenthal et al, Comstock et al.
publication_bias(result)
#> Egger's test: z = -0.07, p = 0.9431, intercept = -0.369. This tests small-study-effect asymmetry; it does not establish publication bias.
#> Note: Egger's test was run on the logit-transformed scale for proportion data.
#> Begg's test (rank correlation): z = 1.95, p = 0.0509. This tests rank asymmetry; it does not establish publication bias.
#> Trim-and-fill: 2 studies imputed -- adjusted Proportion (%) = 0.937 [0.460; 1.897]
#> Trim-and-fill is a sensitivity analysis based on funnel symmetry; its imputed studies and adjusted estimate do not establish or correct publication bias.
#> Note: For proportion outcomes, publication bias tests were run on the logit-transformed scale.
publication_bias(
  result,
  funnel = c("original", "trimfill"),
  title = "BCG vaccine -- publication bias"
)
#> Egger's test: z = -0.07, p = 0.9431, intercept = -0.369. This tests small-study-effect asymmetry; it does not establish publication bias.
#> Note: Egger's test was run on the logit-transformed scale for proportion data.
#> Begg's test (rank correlation): z = 1.95, p = 0.0509. This tests rank asymmetry; it does not establish publication bias.
#> Trim-and-fill: 2 studies imputed -- adjusted Proportion (%) = 0.937 [0.460; 1.897]
#> Trim-and-fill is a sensitivity analysis based on funnel symmetry; its imputed studies and adjusted estimate do not establish or correct publication bias.
#> Note: For proportion outcomes, publication bias tests were run on the logit-transformed scale.

#> Publication bias plot displayed in Viewer. Use save_as = 'pdf', 'png', or 'tiff' to export.
# }
```
