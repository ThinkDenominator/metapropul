# metapropul 1.0.0

First CRAN release. Licensed under GPL-3.

## Models

* `meta_ratio()` (OR, RR, HR from counts or pre-computed estimates),
  `meta_mean()` (MD, SMD from means and SDs, or from an estimate with a CI
  or SE), `meta_prop()` (logit, Freeman-Tukey and GLMM pooling of
  proportions), `meta_rate()` (incidence rates with person-time),
  `meta_cor()` (correlations, Fisher z) and `meta_generic()` (any estimate
  with its uncertainty). Column names are given unquoted:
  `meta_prop(dat_bcg, tpos, npos, studylab = author)`.
* Fixed- and random-effects models, REML/DL/PM/SJ tau-squared estimators,
  Knapp-Hartung intervals (with `hk_adhoc` variance corrections), prediction
  intervals, subgroup analysis with separate or common tau-squared, explicit
  continuity-correction and missing-data controls, and auditable handling of
  zero cells, duplicate labels and excluded rows.
* `meta_reg()` meta-regression on a fitted model: continuous and categorical
  moderators, interactions, centring and scaling, reference levels,
  Knapp-Hartung inference, joint moderator tests, `predict_meta_reg()`,
  `diagnose_meta_reg()` and `plot_meta_reg()` (bubble, residual, fitted,
  influence).
* `summary()` methods print the result with the method used and the
  caveats that apply; `options(metapropul.quiet = TRUE)` silences
  informational messages.

## Figures

* `forest_meta()` draws the forest plot of any model, with subgroups,
  prediction intervals and a flat vocabulary for every visible element:
  `forest_meta(fit, study = "Trial", weight = FALSE, digits = 2,
  colour = "grey40", sort = "effect", footer = "...")`; `forest_labels(fit)`
  lists the headers a model has. `forest_influence()` and
  `forest_cumulative()` use the same vocabulary.
* `forest_meta(fit, rob = judgements)` places risk-of-bias judgements beside
  the plot, names the tool in the heading ("RoB 2", "ROBINS-I",
  "JBI (prevalence)", ...) and explains the columns and symbols in a key
  under the plot.
* `plot_rob()` and `plot_rob_summary()` (traffic-light and summary figures)
  for RoB 2, ROBINS-I, QUADAS-2, Newcastle-Ottawa, JBI, CASP, AMSTAR 2,
  ROBIS and custom tools; `appraisal_template()` writes the table to fill
  in, one row per fitted study; `validate_rob()`, `validate_appraisal()` and
  `summarise_appraisal()` check and summarise the judgements. Checklist
  wording is not bundled; `list_appraisal_tools()` links the official
  instruments.
* `publication_bias()` (Egger, Begg, trim-and-fill and limit meta-analysis
  with original and contour-enhanced funnel plots, withheld with an
  explanation when k < 10), `doi_plot()` (LFK index), `plot_baujat()` and
  `plot_heterogeneity()`.
* Forest plots no longer show meta 9's methods details block by default;
  use `details = TRUE` (in `forest_meta()`, `forest_influence()` and
  `forest_cumulative()`, and with `rob = `) to draw it.
* Every figure can be viewed or saved as PDF, PNG or TIFF with automatic
  sizing (`save_as`, `filename`, `width`, `height`).

## Tables

* Publication-ready `gt` tables with a common house style, saved as Word or
  PDF: `table_meta()`, `table_subgroups()`, `table_influence()`,
  `table_cumulative_meta()`, `table_meta_reg()` and
  `table_publication_bias()`.

## Umbrella reviews

* `umbrella_review()` reports the included reviews without re-pooling them;
  `classify_umbrella()` and `grade_umbrella()` apply evidence-classification
  and GRADE-style criteria; `study_overlap()`, `umbrella_overlap()`,
  `plot_study_overlap()` and `sensitivity_umbrella_overlap()` quantify the
  overlap of primary studies; `assess_review_quality()` and
  `diagnose_umbrella_primary()` audit the inputs; `table_umbrella()` and
  `plot_umbrella()` present the result. Example data: `umbrella_reviews`,
  `umbrella_primary`, `umbrella_overlap`.

## Documentation

* Vignettes: an introduction, input data formats,
  worked case studies for ratio, continuous and proportion outcomes,
  additional models, and umbrella reviews. Teaching data: `dat_bcg`,
  `dat_normand1999`, `Fleiss1993bin`, `Olkin95`, `Pagliaro1992`, `amlodipine`,
  `caffeine`, `cisapride`, `lungcancer`. `inst/llms.txt` summarises the API
  for language-model assistants.
