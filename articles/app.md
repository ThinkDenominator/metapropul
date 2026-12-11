# The app: the same analysis without writing code

The app is a front end to the package: every result it shows is produced
by the exported functions documented on this site, and every result card
has a **Code** button that shows the exact R call. Nothing is computed
in the app itself, so what you see is what the code reproduces.

## Start it

``` r

install.packages(c("shiny", "bslib", "readxl"))   # once
metapropul::metapropul_app()
```

Inside RStudio the app opens in a 1200 × 800 dialog window (the same as
*Addins ▸ metapropul*); elsewhere it opens in your browser. Use
`viewer = "browser"` or `viewer = "pane"` to choose. Nothing leaves your
computer: the app runs in your R session.

![Data: bundled examples, CSV or Excel import, column mapping and
checks.](../app/01-data.png)

Data: bundled examples, CSV or Excel import, column mapping and checks.

![Customise: relabel, show or hide, round, reorder and recolour the
forest plot; the numbers never change.](../app/04-customise.png)

Customise: relabel, show or hide, round, reorder and recolour the forest
plot; the numbers never change.

![Explore: subgroups, meta-regression and influence analyses from the
same fit.](../app/06-explore.png)

Explore: subgroups, meta-regression and influence analyses from the same
fit.

![Assess: small-study effects and risk of bias.](../app/07-assess.png)

Assess: small-study effects and risk of bias.

![Umbrella review mode: reported meta-analyses, appraised without
pooling.](../app/09-umbrella.png)

Umbrella review mode: reported meta-analyses, appraised without pooling.

## One interface, two modes

The top bar switches between **Meta-analysis** and **Umbrella review**.
Each mode is a sequence of stages, left to right; stages that need a
fitted model unlock once one exists, and the status strip always says
what data are loaded and whether the current result is up to date.

![](figures/app-analyse.png)

### Meta-analysis mode

**Data.** Three numbered steps, top to bottom. *1 Import*: try a bundled
example (every analysis family has one), upload a CSV or Excel file, or
pick a data frame from your R session. *2 Map columns*: choose the data
type — events and totals, means and SDs, single proportions,
correlations, rates, or pre-computed effects — and map your columns to
the roles the model needs; a template for each type can be downloaded.
*3 Check* reports row counts, missing values and duplicate study labels
before anything is fitted, and the data preview below highlights the
mapped columns.

**Analyse.** Only the choices that apply to your data type are shown:
model, effect measure, τ² estimator, confidence-interval method,
continuity correction, optional subgroup. *Run* fits the model and
freezes the result: later changes to the controls are flagged as
“settings changed since the last run” until you run again, and the
result shows a note with the settings used. The result card shows the
pooled estimate, the prediction interval, Q, I² and τ², the forest plot
and the table. Each result header has *Customise*, *Export* and *Code*,
then *Fit*, *Focus* and *View alone*. *Customise* opens a panel on the
right of the forest plot (title, headers, group names, pooled-row text,
axis, decimals, order, colours). Edit as many fields as you like, then
click *Apply changes*: the preview, the download and the code update
together. A field left blank keeps its current text; the ↺ button next
to a field returns it to the default, and *Reset* puts everything back.

![](figures/app-forest-customise.png)

**Explore.** Subgroups, meta-regression (moderators, predictions,
diagnostics, bubble plot) and influence analyses (leave-one-out,
cumulative, Baujat), each derived from the frozen primary model and
marked stale if that model is re-run.

**Assess.** Small-study effects (Egger and Begg tests, trim-and-fill,
limit meta-analysis, funnel and DOI plots), the leave-one-out
heterogeneity plot, and risk of bias: choose the tool, download a
template that already carries the fitted study labels, fill it in,
upload it — the study column and the judgement columns are recognised —
and draw the traffic-light, summary and forest + risk-of-bias figures,
each naming the tool and its domains.

**Report.** The session script — every current result’s code in the
order it must run, with the package versions — as an `.R` file, and a
Quarto document that re-runs the session with rendered results. An
inventory lists each result and whether it is current, stale or failed.

![](figures/app-report.png)

### Umbrella review mode

**Data** takes the review-level results (required) and, optionally, the
review–study membership table and the primary-study estimates; the three
bundled `umbrella_*` tables are offered as examples. **Build**
constructs the umbrella-review object without pooling across reviews.
**Assess** offers credibility classification, GRADE, review quality
(AMSTAR 2 / ROBIS), study overlap (citation matrix, corrected covered
area, Jaccard), review-selection sensitivity and within-review
primary-study diagnostics. **Report** works as in meta-analysis mode.

## Exports

Every figure downloads as PNG, SVG, PDF or TIFF at publication
resolution (the forest card states the size before you click); every
table as Word, CSV or PDF. *Download all figures and tables* on the
Report stage writes one zip — every current figure as PDF and PNG at 300
dpi, every table as Word and CSV, numbered in the order of the script,
with the script and the Quarto document — by running the script itself,
so the bundle is exactly what the code reproduces. The *Code* button on
each card shows the call in the package’s own idiom
(`fit <- meta_prop(my_data, tpos, npos, studylab = author)`), with the
model stated in a comment and an argument written only when it differs
from the default.

## Reading the results

*How to read the results* in the top bar opens a short guide — the
pooled estimate, the prediction interval, Q, I² and τ², the forest plot,
subgroups and meta-regression, leave-one-out and cumulative views,
small-study effects and risk of bias — in the same words as the package
articles. Under each pooled estimate the app states, in one sentence,
the direction of the effect, whether the confidence interval excludes
the null and what the prediction interval implies for a new study.

## Making room for the results

Results use the whole width of the window. Three view tools on the right
of the stage bar change only what you see on screen; the downloaded
figures and tables are always the same.

- **Focus results** (or Ctrl+Shift+F) hides the setup panels so that
  tables and figures take the full window; press it again to show the
  setup. Running an analysis never hides the setup by itself, and the
  app remembers your choice the next time it opens in the same browser.
- **Zoom**: *Fit* (the default) fits each table to its card; 100%, 125%
  and 150% enlarge the results on screen, and a wide table then scrolls
  inside its own card.
- The expand button on a result card shows that result alone, filling
  the window; Escape returns to the page.

At 1280 pixels wide and below, panels that sit side by side (for example
Map and Check on the Data stage) stack so that each keeps a readable
width, and the top-bar buttons shrink to icons.

## Embedding the app in another application

An application that hosts the interface (for example the Ondru desktop
application) can start the server without a browser window, hand over
its data and collect each result:

``` r

metapropul_app(launch.browser = FALSE, host = "127.0.0.1", port = 8765,
  data = my_data, profile = "ondru", theme = "dark",
  output_dir = "results", on_result = function(result) str(result))
```

`on_result` receives, for every completed result, the R code that
produced it (with its upstream steps), the settings it used, and the
paths of its figures (PDF, PNG) and tables (Word, CSV), made by running
that code. The host can also pass `?profile=ondru&theme=dark&alone=host`
in the page address; with `alone=host` the expand button hands the
result to the host to open in a window of its own.

## Keyboard and window

The app is usable at 1024 × 768 and above, with Tab moving through the
controls in reading order; Enter runs the current stage, Ctrl+Shift+F
switches focus mode and Escape closes a popover or a result shown alone.
*Start over* clears the session; *Close app* stops the R process
cleanly. Inside RStudio the dialog window already carries the app’s
name, so the app does not repeat it. The top bar and stage bar follow
the light or dark appearance of the system; figures and tables always
keep their print styling.
