# Leave-one-out heterogeneity plot

Plots I\\^2\\ or Tau\\^2\\ from a leave-one-out meta-analysis to show
how much each study contributes to between-study heterogeneity.

## Usage

``` r
plot_heterogeneity(
  object,
  stat = c("I2", "tau2"),
  title = NULL,
  save_as = c("viewer", "pdf", "png", "tiff"),
  filename = NULL,
  width = NULL,
  height = NULL,
  x_angle = 90,
  orientation = c("portrait", "landscape"),
  ...
)
```

## Arguments

- object:

  A fitted metapropul meta-analysis object.

- stat:

  `"I2"` (default) or `"tau2"`.

- title:

  Optional character string for the plot title. No title is drawn when
  `NULL` (the default).

- save_as:

  One of `"viewer"` (default), `"pdf"`, `"png"`, or `"tiff"`.

- filename:

  Optional file name for saving.

- width, height:

  Export dimensions in inches, chosen automatically when `NULL`.

- x_angle:

  Numeric angle in degrees for study labels on the x-axis.

- orientation:

  Either `"portrait"` or `"landscape"`; controls automatic export
  dimensions without overriding explicit `width` or `height`.

- ...:

  Additional arguments passed to
  [`graphics::plot()`](https://rdrr.io/r/graphics/plot.default.html).

## Value

Invisibly returns `TRUE`.

## Details

**Interpreting I\\^2\\:** I\\^2\\ is the proportion of total observed
variability attributable to between-study heterogeneity – not a test for
it, and not a fixed-threshold measure of its magnitude. A high I\\^2\\
does not automatically mean heterogeneity is clinically important; use
Tau\\^2\\ and the prediction interval for that judgement.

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
plot_heterogeneity(result)

#> Heterogeneity plot displayed in Viewer. Use save_as = 'pdf', 'png', or 'tiff' to export.
plot_heterogeneity(result, stat = "tau2")

#> Heterogeneity plot displayed in Viewer. Use save_as = 'pdf', 'png', or 'tiff' to export.
# }
```
