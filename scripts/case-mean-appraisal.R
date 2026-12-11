## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 9,
  fig.height = 6, message = FALSE, warning = FALSE)
render_gt <- function(expr) {
  invisible(utils::capture.output(table <- force(expr)))
  cat(gt::as_raw_html(table))
}


## -----------------------------------------------------------------------------
library(metapropul)
data("dat_normand1999", package = "metapropul")
dat_normand1999$period <- ifelse(
  seq_len(nrow(dat_normand1999)) <= 4, "Earlier", "Later"
)


## -----------------------------------------------------------------------------
mean_md <- meta_mean(
  dat_normand1999, m1i, sd1i, n1i, m2i, sd2i, n2i,
  studylab = source, subgroup = period,
  ci_method = "HK"
)
summary(mean_md)
mean_md$meta.subgroup.summary


## -----------------------------------------------------------------------------
mean_smd <- meta_mean(
  dat_normand1999, m1i, sd1i, n1i, m2i, sd2i, n2i,
  studylab = source, subgroup = period,
  measure = "SMD", model = "fixed"
)
summary(mean_smd)


## ----mean-table, results='asis'-----------------------------------------------
render_gt(table_meta(mean_md, title = "Continuous-outcome meta-analysis"))


## ----mean-forest, fig.height=7------------------------------------------------
forest_meta(mean_md)


## ----mean-influence-table, results='asis'-------------------------------------
render_gt(table_influence(mean_md))


## ----mean-influence-forest----------------------------------------------------
forest_influence(mean_md)


## ----mean-cumulative-table, results='asis'------------------------------------
render_gt(table_cumulative_meta(mean_md))


## ----mean-cumulative-forest---------------------------------------------------
forest_cumulative(mean_md)


## ----mean-heterogeneity-------------------------------------------------------
plot_heterogeneity(mean_md)


## ----mean-baujat--------------------------------------------------------------
plot_baujat(mean_md)


## ----doi----------------------------------------------------------------------
lfk <- doi_plot(mean_md)
lfk


## ----rob-traffic, fig.width=10, fig.height=6----------------------------------
data("caffeine", package = "metapropul")
rob <- caffeine[, c("study", "D1", "D2", "D3", "D4", "D5", "rob")]
names(rob)[7] <- "overall"          # name the overall column "overall" so it is drawn last
plot_rob(rob)


## ----rob-summary--------------------------------------------------------------
plot_rob_summary(rob)


## ----forest-rob, fig.width=11, fig.height=6.5---------------------------------
mean_all <- meta_mean(dat_normand1999, m1i, sd1i, n1i, m2i, sd2i, n2i, studylab = source)
rob_md <- appraisal_template(mean_all)
set.seed(2)
rob_md[-1] <- lapply(rob_md[-1], function(x) sample(c("Low", "Some concerns", "High"), length(x), TRUE))
forest_meta(mean_all, rob = rob_md[, 1:4])


## ----appraisal-template-------------------------------------------------------
list_appraisal_tools("CASP")[, c("tool", "design", "items", "judgements")]
nos <- appraisal_template("NOS_COHORT", c("Cohort A", "Cohort B"))
names(nos)

