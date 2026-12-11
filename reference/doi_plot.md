# DOI plot and LFK index for funnel asymmetry

Displays a DOI plot and LFK index using
[`metasens::doiplot()`](https://rdrr.io/pkg/metasens/man/doiplot.html).
This is a complementary asymmetry diagnostic and should not be
interpreted as proof of publication bias.

## Usage

``` r
doi_plot(
  object,
  title = NULL,
  save_as = c("viewer", "pdf", "png", "tiff"),
  filename = NULL,
  width = 7,
  height = 7,
  ...
)
```

## Arguments

- object:

  Any supported metapropul meta-analysis object.

- title:

  Optional character string for the plot title. No title is drawn when
  `NULL` (the default).

- save_as:

  One of `"viewer"` (default), `"pdf"`, `"png"`, or `"tiff"`.

- filename:

  Optional file path. If `NULL` and `save_as != "viewer"`, a timestamped
  file is created in
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html).

- width, height:

  Plot dimensions in inches (default 7\\x\\7).

- ...:

  Additional arguments passed to
  [`metasens::doiplot()`](https://rdrr.io/pkg/metasens/man/doiplot.html).

## Value

Invisibly returns the
[`metasens::lfkindex()`](https://rdrr.io/pkg/metasens/man/lfkindex.html)
result used to draw the plot.

## Examples

``` r
# \donttest{
data(dat_bcg, package = "metapropul")
# Use only first 9 studies so k < 10
small <- dat_bcg[1:9, ]
result <- meta_prop(
  data = small, event = "tpos", n = "npos",
  studylab = "author"
)
doi_plot(result)
#> 
#> DOI Plot for Publication Bias
#> --------------------------------
#> Total studies included: 9
#> DOI plot displayed in Viewer. Use save_as = 'pdf', 'png', or 'tiff' to export.
doi_plot(result, title = "BCG vaccine (small sample) -- DOI plot")
#> 
#> DOI Plot for Publication Bias
#> --------------------------------
#> Total studies included: 9

#> DOI plot displayed in Viewer. Use save_as = 'pdf', 'png', or 'tiff' to export.
# }
```
