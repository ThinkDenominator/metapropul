# Flat forest-plot customisation: every appearance argument of forest_meta()
# is named for the thing it changes. The final meta::forest() arguments are
# captured through .forest_draw(), so every assertion is about what meta
# receives, independent of rendering.

capture_forest <- function(expr) {
  captured <- NULL
  testthat::local_mocked_bindings(.forest_draw = function(args) { captured <<- args; invisible(NULL) },
    .package = "metapropul")
  suppressMessages(expr)
  captured
}

test_that("forest_labels() reports family-appropriate defaults", {
  r <- forest_labels(.fix_ratio_events)
  expect_identical(r$study, "Study"); expect_identical(r$experimental, "Exp")
  expect_identical(r$effect, "Odds Ratio"); expect_identical(r$pooled, "Total (95% CI)")
  p <- forest_labels(.fix_prop)
  expect_false("experimental" %in% names(p)); expect_identical(p$axis, "Proportion (%)")
  m <- forest_labels(.fix_mean)
  expect_true(all(c("mean", "sd") %in% names(m)))
  expect_error(forest_labels(list()), "fitted metapropul")
})

test_that("defaults are untouched when no appearance argument is given", {
  plain <- capture_forest(forest_meta(.fix_ratio_events))
  expect_identical(plain$leftlabs, c("Study", "Events", "Total", "Events", "Total"))
  expect_identical(plain$label.e, "Exp")
  expect_identical(plain$col.square, "blue")
})

test_that("headers are plain arguments and land on the right columns", {
  args <- capture_forest(forest_meta(.fix_ratio_events,
    study = "Trial", events = "Cases", total = "N", total_control = "N (ctrl)",
    experimental = "Vaccinated", control = "Unvaccinated", effect = "OR",
    ci = "95% interval", weight = "Weight (%)", pooled = "Overall (95% CI)",
    prediction = "PI", axis = "Odds ratio (log)"))
  expect_identical(args$leftlabs, c("Trial", "Cases", "N", "Cases", "N (ctrl)"))
  expect_identical(args$label.e, "Vaccinated"); expect_identical(args$label.c, "Unvaccinated")
  expect_identical(args$rightlabs, c("OR", "95% interval", "Weight (%)"))
  expect_identical(args$smlab, "OR")
  expect_identical(args$text.random, "Overall (95% CI)")
  expect_identical(args$text.predict, "PI"); expect_identical(args$xlab, "Odds ratio (log)")
  p <- capture_forest(forest_meta(.fix_prop, study = "Survey", events = "Positive", total = "Tested",
    effect = "Prevalence", experimental = "ignored for a single-arm model"))
  expect_identical(p$leftlabs, c("Survey", "Positive", "Tested"))
  expect_identical(p$smlab, "Prevalence")
  m <- capture_forest(forest_meta(.fix_mean, mean = "Mean score", sd = "SD", total = "n",
    experimental = "Drug", control = "Placebo"))
  expect_identical(m$leftlabs, c("Study", "n", "Mean score", "SD", "n", "Mean score", "SD"))
  expect_identical(m$label.e, "Drug")
})

test_that("weight, prediction and pooled take a string (rename) or FALSE (hide)", {
  args <- capture_forest(forest_meta(.fix_ratio_events, weight = FALSE, heterogeneity = FALSE, prediction = FALSE))
  expect_false(any(grepl("^w\\.", args$rightcols)))
  expect_identical(args$rightlabs, c("Odds Ratio", "95% CI"))
  expect_false(args$print.w); expect_false(args$print.I2); expect_false(args$hetstat)
  expect_false(args$prediction); expect_false(args$print.pred)
  expect_identical(args$x$TE, .fix_ratio_events$meta$TE)
  args2 <- capture_forest(forest_meta(.fix_ratio_events, pooled = FALSE))
  expect_false(args2$overall)
  expect_error(forest_meta(.fix_ratio_events, weight = 3), "string .* or FALSE")
})

test_that("digits, colour and sort map to meta's arguments and are validated", {
  args <- capture_forest(forest_meta(.fix_mean, digits = 3, digits_weight = 0, digits_mean = 1,
    colour = "grey40", colour_diamond = "black", colour_prediction = "orange", sort = "study"))
  expect_identical(args$digits, 3L); expect_identical(args$digits.weight, 0L); expect_identical(args$digits.mean, 1L)
  expect_identical(args$col.square, "grey40"); expect_identical(args$col.square.lines, "grey40")
  expect_identical(args$col.diamond, "black"); expect_identical(args$col.predict, "orange")
  expect_identical(args$sortvar, .fix_mean$meta$studlab)
  one <- capture_forest(forest_meta(.fix_mean, colour = "black"))
  expect_identical(one$col.diamond, "black")
  expect_error(forest_meta(.fix_mean, digits = 1.5), "whole number")
  expect_error(forest_meta(.fix_mean, study = 1), "single string")
  expect_error(forest_meta(.fix_mean, heterogeneity = "no"), "TRUE or FALSE")
  expect_error(forest_meta(.fix_mean, sort = 1:3), "one value per study")
})

test_that("... is applied after the flat arguments and still wins", {
  args <- capture_forest(forest_meta(.fix_ratio_events, experimental = "A", label.e = "B"))
  expect_identical(args$label.e, "B")
})

test_that("title and footer are plain arguments and reach saved output", {
  tmp <- tempfile(fileext = ".pdf")
  expect_message(with_messages(forest_meta(.fix_prop, save_as = "pdf", filename = tmp,
    title = "Prevalence of X", footer = "Logit transformation.")), "saved")
  expect_gt(file.info(tmp)$size, 1000); unlink(tmp)
})

test_that("forest_cumulative() and forest_influence() share the vocabulary", {
  args <- capture_forest(forest_cumulative(.fix_ratio_events, effect = "OR", axis = "Odds ratio",
    colour = "black", heterogeneity = FALSE))
  expect_identical(args$smlab, "OR"); expect_identical(args$xlab, "Odds ratio")
  expect_identical(args$col.square, "black"); expect_false(args$print.I2)
  cum <- capture_forest(forest_cumulative(.fix_ratio_events, pooled = "Overall", prediction = "95% PI"))
  expect_identical(cum$text.random, "Overall"); expect_true(cum$prediction); expect_identical(cum$text.predict, "95% PI")
  inf <- capture_forest(forest_influence(.fix_ratio_events, study = "Omitted trial", colour = "grey40", digits = 3))
  expect_identical(inf$leftlabs, "Omitted trial"); expect_identical(inf$col.square, "grey40")
  expect_identical(inf$digits, 3L)
})
