# Launch the metapropul graphical interface

Starts the metapropul application: one interface, organised as an
evidence-synthesis workflow with two modes. *Meta-analysis* moves
through Data (import, map, inspect), Analyse (model, measure, pooled
result, forest plot and table), Explore (subgroups, meta-regression,
influence and cumulative analyses), Assess (small-study effects,
heterogeneity, risk of bias) and Report (session script and exports).
*Umbrella review* moves through Data, Build, Assess (credibility, GRADE,
review quality, study overlap, primary-study diagnostics) and Report.
Every result is produced by the package's exported functions and carries
the R code that reproduces it; the interface implements no statistics of
its own.

## Usage

``` r
metapropul_app(
  viewer = c("auto", "browser", "dialog", "pane"),
  launch.browser = getOption("viewer", TRUE),
  host = getOption("shiny.host", "127.0.0.1"),
  port = getOption("shiny.port"),
  ...,
  data = NULL,
  profile = NULL,
  theme = NULL,
  output_dir = NULL,
  on_result = NULL
)
```

## Arguments

- viewer:

  Where the interface opens: `"auto"` (default; a 1200 x 800 dialog
  window inside RStudio, otherwise the system browser), `"browser"`,
  `"dialog"` or `"pane"` (the RStudio Viewer pane). Outside RStudio,
  `"dialog"` and `"pane"` fall back to the browser.

- launch.browser:

  Passed to
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html) when
  the interface opens in the browser. Use `FALSE` when embedding or
  testing.

- host:

  Host address on which to serve the application.

- port:

  Optional TCP port. When `NULL`, Shiny chooses an available port.

- ...:

  Additional arguments passed to
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html)
  (browser only).

- data:

  Optional data frame to analyse. The Data stage then opens on it (*Data
  from the host*), so the user does not import the file again. Upload
  and the other sources stay available.

- profile, theme:

  Display settings for an application that embeds the interface; see
  *Screen layout*. `NULL` (default) leaves the options
  `metapropul.app_profile` and `metapropul.app_theme` in charge.

- output_dir:

  Optional directory. When given, the figures and tables of each
  completed result are written there (one numbered folder per result) by
  a separate R process, and reported to `on_result`. When `NULL`
  (default) no result files are written; the app's own temporary files
  stay in [`tempdir()`](https://rdrr.io/r/base/tempfile.html).

- on_result:

  Optional function called for each completed result, at once, with a
  list: `event = "result"`, `id`, `stage`, `fun`, `code` (the R code
  that produced the result, including its upstream steps), `settings`
  (the arguments used, without the data), `warnings`, `files` (empty)
  and `time`. When `output_dir` is set it is called a second time for
  the same `id` with `event = "files"` and `files`: the figures (PDF,
  PNG) and tables (Word, CSV) made by running `code`. The app does not
  wait for the files.

## Value

Called for its side effect. The value returned by
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html) or
[`shiny::runGadget()`](https://rdrr.io/pkg/shiny/man/runGadget.html) is
returned invisibly when the application stops.

## Details

The same interface opens in the system browser, in an RStudio dialog
window, or in the RStudio Viewer pane. The *Addins \> metapropul* menu
entry calls this function with the default `viewer = "auto"`, which
chooses the dialog window inside RStudio and the browser elsewhere.

`shiny` and `bslib` are optional dependencies because they are required
only for the graphical interface. The optional `readxl` package enables
Excel imports. Install them with
`install.packages(c("shiny", "bslib", "readxl"))` if needed.

## Screen layout

Results use the full window width. *Focus results* (or Ctrl+Shift+F)
hides the setup panels; the zoom buttons (Fit, 100, 125, 150 %) and the
expand button on each result card change only the screen view, never an
exported file. Applications that embed the interface can set
`options(metapropul.app_profile = "ondru")` (no app title or Close
button, one compact bar, full height),
`options(metapropul.app_theme = "light")`, `"dark"` or `"system"` (the
default; the app chrome only), and
`options(metapropul.app_topbar = FALSE)` before launching, or pass
`?profile=ondru&theme=dark&topbar=0` in the page address.

## Examples

``` r
if (FALSE) { # \dontrun{
metapropul_app()                      # dialog window in RStudio, browser elsewhere
metapropul_app(viewer = "browser")
} # }
```
