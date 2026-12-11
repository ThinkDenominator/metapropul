## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 8,
                      fig.height = 5.5)
library(metapropul)

render_gt <- function(expr) {
  table <- eval.parent(substitute(expr))
  cat(gt::as_raw_html(table))
}


## ----generic-model------------------------------------------------------------
generic_fit <- meta_generic(
  Pagliaro1992, logOR, selogOR, studylab = id,
  measure = "Odds ratio", backtransform = "exp",
  duplicate_action = "make_unique"
)
summary(generic_fit)


## ----generic-table, results='asis'--------------------------------------------
render_gt(table_meta(generic_fit))


## ----generic-forest, fig.cap="Generic inverse-variance meta-analysis of odds ratios."----
forest_meta(generic_fit)


## ----correlation-data---------------------------------------------------------
correlations <- data.frame(
  study = paste("Study", LETTERS[1:8]),
  r = c(0.12, 0.21, 0.35, 0.28, 0.44, 0.18, 0.39, 0.31),
  n = c(82, 115, 74, 160, 93, 126, 105, 141)
)
cor_fit <- meta_cor(correlations, r, n, studylab = study)
summary(cor_fit)


## ----correlation-table, results='asis'----------------------------------------
render_gt(table_meta(cor_fit))


## ----correlation-forest, fig.cap="Meta-analysis displayed on the correlation scale."----
forest_meta(cor_fit)


## ----rate-model---------------------------------------------------------------
rate_fit <- meta_rate(
  lungcancer, d.smokers, py.smokers, studylab = study,
  irscale = 100000, irunit = "person-years"
)
summary(rate_fit)


## ----rate-table, results='asis'-----------------------------------------------
render_gt(table_meta(rate_fit))


## ----rate-forest, fig.cap="Incidence-rate meta-analysis per 100,000 person-years."----
forest_meta(rate_fit)


## ----additional-influence-table, results='asis'-------------------------------
render_gt(table_influence(cor_fit))


## ----additional-influence, fig.cap="Leave-one-out analysis on the correlation scale."----
forest_influence(cor_fit)


## ----additional-cumulative, fig.cap="Cumulative incidence-rate meta-analysis."----
forest_cumulative(rate_fit)


## ----additional-baujat, fig.cap="Standard Baujat diagnostics for the generic-effect model."----
plot_baujat(generic_fit)

