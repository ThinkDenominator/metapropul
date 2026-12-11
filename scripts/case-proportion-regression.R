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


## -----------------------------------------------------------------------------
prop_logit <- meta_prop(
  dat_bcg, tpos, npos,
  studylab = author, subgroup = alloc,
  ci_method = "HK"
)
summary(prop_logit)
prop_logit$meta.subgroup.summary


## -----------------------------------------------------------------------------
prop_pft <- meta_prop(
  dat_bcg, tpos, npos, studylab = author,
  subgroup = alloc, sm = "PFT", model = "fixed"
)
summary(prop_pft)


## ----proportion-table, results='asis'-----------------------------------------
render_gt(table_meta(prop_logit, title = "Tuberculosis events in BCG study arms"))


## ----proportion-forest, fig.height=8------------------------------------------
forest_meta(prop_logit)


## -----------------------------------------------------------------------------
reg_latitude <- meta_reg(
  prop_logit, dat_bcg, ~ ablat,
  studylab = "author", center = "ablat", test = "knha",
  min_studies_per_parameter = 3
)
summary(reg_latitude)


## ----regression-table, results='asis'-----------------------------------------
render_gt(table_meta_reg(reg_latitude))


## -----------------------------------------------------------------------------
predict_meta_reg(
  reg_latitude,
  newdata = data.frame(ablat = c(10, 30, 50)),
  scale = "response"
)


## ----bubble-------------------------------------------------------------------
plot_meta_reg(reg_latitude, type = "bubble", moderator = "ablat")


## ----bubble-wrapper-----------------------------------------------------------
bubble_plot(reg_latitude, moderator = "ablat")


## -----------------------------------------------------------------------------
reg_diagnostics <- diagnose_meta_reg(reg_latitude)
reg_diagnostics$collinearity
head(reg_diagnostics$studies)


## ----residual-----------------------------------------------------------------
plot_meta_reg(reg_latitude, type = "residual")


## ----fitted-------------------------------------------------------------------
plot_meta_reg(reg_latitude, type = "fitted")


## ----regression-influence-----------------------------------------------------
plot_meta_reg(reg_latitude, type = "influence")


## -----------------------------------------------------------------------------
reg_interaction <- meta_reg(
  prop_logit, dat_bcg, ~ ablat * alloc,
  studylab = "author", reference_levels = c(alloc = "random"),
  scale = "ablat", min_studies_per_parameter = 2
)
summary(reg_interaction)
reg_interaction$moderator_tests
diagnose_meta_reg(reg_interaction)$collinearity

