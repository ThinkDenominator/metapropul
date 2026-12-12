# Changelog

## metapropul 1.0.0

First CRAN release. Licensed under GPL-3.

### Models

- [`meta_ratio()`](https://thinkdenominator.github.io/metapropul/reference/meta_ratio.md)
  (OR, RR, HR from counts or pre-computed estimates),
  [`meta_mean()`](https://thinkdenominator.github.io/metapropul/reference/meta_mean.md)
  (MD, SMD from means and SDs, or from an estimate with a CI or SE),
  [`meta_prop()`](https://thinkdenominator.github.io/metapropul/reference/meta_prop.md)
  (logit, Freeman-Tukey and GLMM pooling of proportions),
  [`meta_rate()`](https://thinkdenominator.github.io/metapropul/reference/meta_rate.md)
  (incidence rates with person-time),
  [`meta_cor()`](https://thinkdenominator.github.io/metapropul/reference/meta_cor.md)
  (correlations, Fisher z) and
  [`meta_generic()`](https://thinkdenominator.github.io/metapropul/reference/meta_generic.md)
  (any estimate with its uncertainty). Column names are given unquoted:
  `meta_prop(dat_bcg, tpos, npos, studylab = author)`.
- Fixed- and random-effects models, REML/DL/PM/SJ tau-squared
  estimators, Knapp-Hartung intervals (with `hk_adhoc` variance
  corrections), prediction intervals, subgroup analysis with separate or
  common tau-squared, explicit continuity-correction and missing-data
  controls, and auditable handling of zero cells, duplicate labels and
  excluded rows.
- [`meta_reg()`](https://thinkdenominator.github.io/metapropul/reference/meta_reg.md)
  meta-regression on a fitted model: continuous and categorical
  moderators, interactions, centring and scaling, reference levels,
  Knapp-Hartung inference, joint moderator tests,
  [`predict_meta_reg()`](https://thinkdenominator.github.io/metapropul/reference/predict_meta_reg.md),
  [`diagnose_meta_reg()`](https://thinkdenominator.github.io/metapropul/reference/diagnose_meta_reg.md)
  and
  [`plot_meta_reg()`](https://thinkdenominator.github.io/metapropul/reference/plot_meta_reg.md)
  (bubble, residual, fitted, influence).
- [`summary()`](https://rdrr.io/r/base/summary.html) methods print the
  result with the method used and the caveats that apply;
  `options(metapropul.quiet = TRUE)` silences informational messages.

### Figures

- [`forest_meta()`](https://thinkdenominator.github.io/metapropul/reference/forest_meta.md)
  draws the forest plot of any model, with subgroups, prediction
  intervals and a flat vocabulary for every visible element:
  `forest_meta(fit, study = "Trial", weight = FALSE, digits = 2, colour = "grey40", sort = "effect", footer = "...")`;
  `forest_labels(fit)` lists the headers a model has.
  [`forest_influence()`](https://thinkdenominator.github.io/metapropul/reference/forest_influence.md)
  and
  [`forest_cumulative()`](https://thinkdenominator.github.io/metapropul/reference/forest_cumulative.md)
  use the same vocabulary.
- `forest_meta(fit, rob = judgements)` places risk-of-bias judgements
  beside the plot, names the tool in the heading (“RoB 2”, “ROBINS-I”,
  “JBI (prevalence)”, …) and explains the columns and symbols in a key
  under the plot.
- [`plot_rob()`](https://thinkdenominator.github.io/metapropul/reference/plot_rob.md)
  and
  [`plot_rob_summary()`](https://thinkdenominator.github.io/metapropul/reference/plot_rob_summary.md)
  (traffic-light and summary figures) for RoB 2, ROBINS-I, QUADAS-2,
  Newcastle-Ottawa, JBI, CASP, AMSTAR 2, ROBIS and custom tools;
  [`appraisal_template()`](https://thinkdenominator.github.io/metapropul/reference/appraisal_template.md)
  writes the table to fill in, one row per fitted study;
  [`validate_rob()`](https://thinkdenominator.github.io/metapropul/reference/validate_rob.md),
  [`validate_appraisal()`](https://thinkdenominator.github.io/metapropul/reference/validate_appraisal.md)
  and
  [`summarise_appraisal()`](https://thinkdenominator.github.io/metapropul/reference/summarise_appraisal.md)
  check and summarise the judgements. Checklist wording is not bundled;
  [`list_appraisal_tools()`](https://thinkdenominator.github.io/metapropul/reference/list_appraisal_tools.md)
  links the official instruments.
- [`publication_bias()`](https://thinkdenominator.github.io/metapropul/reference/publication_bias.md)
  (Egger, Begg, trim-and-fill and limit meta-analysis with original and
  contour-enhanced funnel plots, withheld with an explanation when k \<
  10),
  [`doi_plot()`](https://thinkdenominator.github.io/metapropul/reference/doi_plot.md)
  (LFK index),
  [`plot_baujat()`](https://thinkdenominator.github.io/metapropul/reference/plot_baujat.md)
  and
  [`plot_heterogeneity()`](https://thinkdenominator.github.io/metapropul/reference/plot_heterogeneity.md).
- Forest plots no longer show meta 9’s methods details block by default;
  use `details = TRUE` (in
  [`forest_meta()`](https://thinkdenominator.github.io/metapropul/reference/forest_meta.md),
  [`forest_influence()`](https://thinkdenominator.github.io/metapropul/reference/forest_influence.md)
  and
  [`forest_cumulative()`](https://thinkdenominator.github.io/metapropul/reference/forest_cumulative.md),
  and with `rob =`) to draw it.
- Every figure can be viewed or saved as PDF, PNG or TIFF with automatic
  sizing (`save_as`, `filename`, `width`, `height`).

### Tables

- Publication-ready `gt` tables with a common house style, saved as Word
  or PDF:
  [`table_meta()`](https://thinkdenominator.github.io/metapropul/reference/table_meta.md),
  [`table_subgroups()`](https://thinkdenominator.github.io/metapropul/reference/table_subgroups.md),
  [`table_influence()`](https://thinkdenominator.github.io/metapropul/reference/table_influence.md),
  [`table_cumulative_meta()`](https://thinkdenominator.github.io/metapropul/reference/table_cumulative_meta.md),
  [`table_meta_reg()`](https://thinkdenominator.github.io/metapropul/reference/table_meta_reg.md)
  and
  [`table_publication_bias()`](https://thinkdenominator.github.io/metapropul/reference/table_publication_bias.md).

### Umbrella reviews

- [`umbrella_review()`](https://thinkdenominator.github.io/metapropul/reference/umbrella_review.md)
  reports the included reviews without re-pooling them;
  [`classify_umbrella()`](https://thinkdenominator.github.io/metapropul/reference/classify_umbrella.md)
  and
  [`grade_umbrella()`](https://thinkdenominator.github.io/metapropul/reference/grade_umbrella.md)
  apply evidence-classification and GRADE-style criteria;
  [`study_overlap()`](https://thinkdenominator.github.io/metapropul/reference/study_overlap.md),
  [`umbrella_overlap()`](https://thinkdenominator.github.io/metapropul/reference/umbrella_overlap.md),
  [`plot_study_overlap()`](https://thinkdenominator.github.io/metapropul/reference/plot_study_overlap.md)
  and
  [`sensitivity_umbrella_overlap()`](https://thinkdenominator.github.io/metapropul/reference/sensitivity_umbrella_overlap.md)
  quantify the overlap of primary studies;
  [`assess_review_quality()`](https://thinkdenominator.github.io/metapropul/reference/assess_review_quality.md)
  and
  [`diagnose_umbrella_primary()`](https://thinkdenominator.github.io/metapropul/reference/diagnose_umbrella_primary.md)
  audit the inputs;
  [`table_umbrella()`](https://thinkdenominator.github.io/metapropul/reference/table_umbrella.md)
  and
  [`plot_umbrella()`](https://thinkdenominator.github.io/metapropul/reference/plot_umbrella.md)
  present the result. Example data: `umbrella_reviews`,
  `umbrella_primary`, `umbrella_overlap`.

### Graphical interface

- [`metapropul_app()`](https://thinkdenominator.github.io/metapropul/reference/metapropul_app.md)
  opens a Shiny interface with a *Meta-analysis* mode (Data \> Analyse
  \> Explore \> Assess \> Report) and an *Umbrella review* mode (Data \>
  Build \> Assess \> Report). Every result is a record that carries the
  R code reproducing it; the Report stage assembles the session script,
  a Quarto document that re-runs the session, and a bundle of every
  figure and table. Forest plots are customised with the same vocabulary
  as
  [`forest_meta()`](https://thinkdenominator.github.io/metapropul/reference/forest_meta.md);
  the generated code is the package idiom.
- The app follows the Think Denominator interface standard (D4.0):
  analysis settings at the top with *Options* beside *Run*; each result
  header holds *Customise*, *Export* and *Code*, then *Fit*, *Focus* and
  *View alone*; the forest plot is customised in a panel on the right of
  the result, and *Apply* redraws the stored result without refitting.
- Results take the screen: results use the full window width; *Focus*
  (Ctrl+Shift+F) hides the setup panels and is remembered between
  sessions; *Fit* (screen only) and *View alone* leave exported files
  unchanged; side-by-side panels stack at 1280 px and below, and the
  chrome is compact and follows the system’s light or dark appearance.
  Hosts that embed the app can set
  `options(metapropul.app_profile = "ondru", metapropul.app_theme = , metapropul.app_topbar = )`
  (or the same values in the page URL) to drop the app’s own title and
  Close button and use a single compact bar.
- Forest plots in the app are drawn at the size of the downloaded figure
  and scaled to their card, so study labels and the pooled row are never
  cut off in a narrow window; in a wide window the plot is redrawn at
  the card width. The exported plotting functions and their defaults are
  unchanged.
- Embedding:
  [`metapropul_app()`](https://thinkdenominator.github.io/metapropul/reference/metapropul_app.md)
  gains named arguments after `...` (positional calls are unchanged):
  `data` (a data frame the Data stage opens on, so the user does not
  import it again), `profile` and `theme` (display settings),
  `output_dir` and `on_result` (a function called at once for each
  completed result with the R code that produced it and its settings
  without the data; when `output_dir` is set, the figures and tables
  made by running that code are written by a separate R process and
  reported in a second call, so the app never waits). Turning the
  browser off (`launch.browser = FALSE`) starts the server only. Inside
  a host the app has no Close button and never stops R; it writes only
  to [`tempdir()`](https://rdrr.io/r/base/tempfile.html) or `output_dir`
  and makes no network requests.
- Known limits of the embedding support: data handed over by a host
  (`metapropul_app(data = )`) open in the meta-analysis mode only, not
  yet in the umbrella-review mode; and only the app shell, status line,
  view tools and data sources read their text from the strings table
  (`.mp_strings`) so far. The stage modules still carry their text
  inline; it moves to the table with the planned translation work.

### Documentation

- Vignettes: an introduction, the graphical interface, input data
  formats, worked case studies for ratio, continuous and proportion
  outcomes, additional models, and umbrella reviews. Teaching data:
  `dat_bcg`, `dat_normand1999`, `Fleiss1993bin`, `Olkin95`,
  `Pagliaro1992`, `amlodipine`, `caffeine`, `cisapride`, `lungcancer`.
  `inst/llms.txt` summarises the API for language-model assistants.
