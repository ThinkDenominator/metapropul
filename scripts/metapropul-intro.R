## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 9,
  fig.height = 6, out.width = "100%", message = FALSE, warning = FALSE)


## -----------------------------------------------------------------------------
library(metapropul)


## -----------------------------------------------------------------------------
dat_bcg$ncon <- dat_bcg$cpos + dat_bcg$cneg
head(dat_bcg[, c("author", "year", "tpos", "npos", "cpos", "ncon", "alloc", "ablat")])


## -----------------------------------------------------------------------------
fit <- meta_ratio(dat_bcg, tpos, npos, cpos, ncon, studylab = author)
summary(fit)


## ----forest, fig.height = 6.5-------------------------------------------------
forest_meta(fit)


## ----table--------------------------------------------------------------------
table_meta(fit)


## ----forest-custom, fig.height = 6.5------------------------------------------
forest_meta(fit, study = "Trial", events = "TB cases", total = "N",
  experimental = "BCG", control = "No BCG", pooled = "Overall (95% CI)",
  weight = FALSE, digits = 2, colour = "black", sort = "effect")


## -----------------------------------------------------------------------------
sub <- meta_ratio(dat_bcg, tpos, npos, cpos, ncon, studylab = author, subgroup = alloc)
table_subgroups(sub)


## ----forest-sub, fig.height = 8-----------------------------------------------
forest_meta(sub)


## -----------------------------------------------------------------------------
reg <- meta_reg(fit, dat_bcg, ~ ablat, studylab = "author")
table_meta_reg(reg)


## ----bubble, fig.height = 5.5-------------------------------------------------
plot_meta_reg(reg, type = "bubble")


## ----influence, fig.height = 6.5----------------------------------------------
forest_influence(fit)


## ----baujat, fig.height = 6---------------------------------------------------
plot_baujat(fit)


## ----bias, fig.height = 7-----------------------------------------------------
pb <- publication_bias(fit, funnel = "contour")
table_publication_bias(pb)


## ----rob, fig.height = 5.5----------------------------------------------------
rob <- appraisal_template(fit)          # RoB 2, one row per fitted study
set.seed(1)
rob[-1] <- lapply(rob[-1], function(x) sample(c("Low", "Some concerns", "High"), length(x), TRUE))
plot_rob(rob)


## ----forest-rob, fig.height = 6.5---------------------------------------------
forest_meta(fit, rob = rob[, 1:4])

