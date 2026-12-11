## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 9,
  fig.height = 6, message = FALSE, warning = FALSE)
render_gt <- function(expr) {
  invisible(utils::capture.output(table <- force(expr)))
  cat(gt::as_raw_html(table))
}


## -----------------------------------------------------------------------------
library(metapropul)
data("dat_bcg", package = "metapropul")
dat_bcg$ncon <- dat_bcg$cpos + dat_bcg$cneg


## -----------------------------------------------------------------------------
bcg_or <- meta_ratio(
  dat_bcg, tpos, npos, cpos, ncon,
  studylab = author, subgroup = alloc,
  ci_method = "HK"
)
summary(bcg_or)


## -----------------------------------------------------------------------------
bcg_or$meta.subgroup.summary


## -----------------------------------------------------------------------------
bcg_rr_fixed <- meta_ratio(
  dat_bcg, tpos, npos, cpos, ncon,
  studylab = author, subgroup = alloc,
  measure = "RR", model = "fixed"
)
summary(bcg_rr_fixed)


## ----results-table, results='asis'--------------------------------------------
render_gt(table_meta(bcg_or, title = "BCG vaccination and tuberculosis"))


## ----forest, fig.height=8-----------------------------------------------------
forest_meta(bcg_or, title = "BCG vaccination by allocation method")


## ----influence-table, results='asis'------------------------------------------
render_gt(table_influence(bcg_or))


## ----influence-forest, fig.height=7-------------------------------------------
forest_influence(bcg_or)


## ----cumulative-table, results='asis'-----------------------------------------
render_gt(table_cumulative_meta(bcg_or))


## ----cumulative-forest, fig.height=7------------------------------------------
forest_cumulative(bcg_or)


## ----heterogeneity------------------------------------------------------------
plot_heterogeneity(bcg_or)


## ----heterogeneity-landscape--------------------------------------------------
plot_heterogeneity(bcg_or, x_angle = 45, orientation = "landscape")


## ----baujat-------------------------------------------------------------------
plot_baujat(bcg_or)


## ----publication-bias, fig.width=9, fig.height=7------------------------------
publication_bias(bcg_or, funnel = "original")


## ----publication-bias-grid, fig.width=10, fig.height=8------------------------
publication_bias(
  bcg_or,
  funnel = c("original", "contour", "limitmeta", "trimfill"),
  panel_titles = c(
    original = "Funnel plot", contour = "Contour-enhanced funnel plot",
    limitmeta = "Limit meta-analysis", trimfill = "Trim-and-fill"
  )
)

