test_that("meta_mean: raw group data path returns correct class and structure", {
  r <- .fix_mean

  expect_s3_class(r, "meta_mean")
  expect_named(
    r,
    c(
      "meta", "table", "meta.subgroup.summary", "influence.analysis",
      "influence.meta", "subgroup_test", "analysis_data", "excluded_data",
      "exclusion_log", "label_audit", "settings",
      "model", "measure", "tau_method", "ci_method", "subgroup"
    )
  )
  expect_s3_class(r$meta, "metacont")
  expect_true(is.data.frame(r$table))
  expect_equal(nrow(r$table), 9L)
  expect_true(all(
    c("Study", "Estimate", "lower", "upper", "weight", "subgroup") %in% names(r$table)
  ))
  expect_equal(r$measure, "MD")
  expect_false(r$subgroup)
})

test_that("meta_mean: raw estimates are finite", {
  r <- .fix_mean
  expect_true(all(is.finite(r$table$Estimate)))
  expect_true(all(is.finite(r$table$lower)))
  expect_true(all(is.finite(r$table$upper)))
})

test_that("meta_mean: SMD measure stored correctly", {
  expect_equal(.fix_mean_smd$measure, "SMD")
})

test_that("meta_mean: fixed model path works", {
  r <- .fix_mean_fixed
  expect_equal(r$model, "fixed")
  expect_s3_class(r$meta, "meta")
})

test_that("meta_mean: weights sum to approximately 100", {
  expect_equal(sum(.fix_mean$table$weight), 100, tolerance = 0.01)
})

test_that("meta_mean: pre-computed effect-size path uses metagen", {
  r <- .fix_mean_precomp

  expect_s3_class(r, "meta_mean")
  expect_s3_class(r$meta, "metagen")
  expect_equal(nrow(r$table), 9L)
  expect_true(all(
    c("Study", "Estimate", "lower", "upper", "weight", "subgroup") %in% names(r$table)
  ))
})

test_that("meta_mean accepts pre-computed effects with standard errors", {
  dat <- data.frame(
    study = paste0("M", 1:5),
    md = c(-2.1, -1.4, 0.2, -0.8, 1.1),
    se = c(0.40, 0.35, 0.50, 0.30, 0.45)
  )
  fit <- meta_mean(dat, effect = "md", se = "se", studylab = "study",
    measure = "MD")
  direct <- meta::metagen(dat$md, dat$se, studlab = dat$study, sm = "MD",
    method.tau = "REML", method.random.ci = "HK", common = FALSE,
    random = TRUE, prediction = TRUE)

  expect_equal(fit$meta$TE, dat$md)
  expect_equal(fit$meta$seTE, dat$se)
  expect_equal(fit$meta$TE.random, direct$TE.random)
  expect_identical(fit$settings$uncertainty, "se")
})

test_that("meta_mean audits invalid SD, sample size, and effect uncertainty", {
  raw <- data.frame(
    study = paste0("R", 1:6),
    me = c(5, 4, 6, 8, 7, 5), sd_e = c(0, 1, -1, 0, 2, 1),
    ne = c(20, 20, 20, 20, 0, 20),
    mc = c(4, 5, 5, 6, 5, 4), sd_c = c(1, 1, 1, 0, 2, 1),
    nc = rep(20, 6)
  )
  expect_warning(
    fit <- meta_mean(raw, "me", "sd_e", "ne", "mc", "sd_c", "nc",
      studylab = "study"),
    "invalid sample size or SD"
  )
  expect_equal(fit$analysis_data$study, c("R2", "R6"))
  expect_setequal(fit$exclusion_log$OriginalStudy, c("R1", "R3", "R4", "R5"))
  expect_error(meta_mean(raw, "me", "sd_e", "ne", "mc", "sd_c", "nc",
    studylab = "study", missing_action = "error"), "invalid sample size or SD")

  pre <- data.frame(study = paste0("P", 1:5),
    md = c(1, 2, 3, 4, 5), se = c(0.2, 0, -0.1, Inf, 0.3))
  fit_pre <- suppressWarnings(meta_mean(pre, effect = "md", se = "se",
    studylab = "study"))
  expect_equal(fit_pre$analysis_data$study, c("P1", "P5"))
  expect_setequal(fit_pre$exclusion_log$OriginalStudy, paste0("P", 2:4))
  expect_true(all(fit_pre$meta$seTE > 0 & is.finite(fit_pre$meta$seTE)))
})

test_that("meta_mean rejects ambiguous pre-computed uncertainty", {
  dat <- data.frame(study = c("A", "B"), md = c(1, 2),
    lo = c(0, 1), hi = c(2, 3), se = c(0.2, 0.3))
  expect_error(meta_mean(dat, effect = "md", lower = "lo", upper = "hi",
    se = "se"), "either 'se' or both")
})

test_that("meta_mean: subgroup summary is populated", {
  r <- .fix_mean_subgroup

  expect_true(r$subgroup)
  expect_false(is.null(r$meta.subgroup.summary))
  expect_true(is.data.frame(r$meta.subgroup.summary))
  expect_true(nrow(r$meta.subgroup.summary) >= 1L)
  expect_true(all(
    c("Subgroup", "Estimate", "lower", "upper", "Tau2", "I2") %in%
      names(r$meta.subgroup.summary)
  ))
})

test_that("meta_mean subgroup test follows the requested model", {
  subgroup_data <- transform(dat_normand1999,
    test_group = rep(c("A", "B"), length.out = nrow(dat_normand1999)))
  random <- meta_mean(subgroup_data,
    "m1i", "sd1i", "n1i", "m2i", "sd2i", "n2i",
    studylab = "source", subgroup = "test_group", model = "random")
  fixed <- meta_mean(subgroup_data,
    "m1i", "sd1i", "n1i", "m2i", "sd2i", "n2i",
    studylab = "source", subgroup = "test_group", model = "fixed")
  expect_match(random$subgroup_test$method, "random-effects")
  expect_match(fixed$subgroup_test$method, "common-effect")
  expect_equal(fixed$subgroup_test$statistic, fixed$meta$Q.b.common)
  expect_equal(fixed$subgroup_test$p.value, fixed$meta$pval.Q.b.common)
})

test_that("meta_mean audits confidence intervals that exclude their estimate", {
  dat <- data.frame(study = paste0("C", 1:4), md = c(1, 2, 3, 4),
    lo = c(0, 2.5, 2, 3), hi = c(2, 3.5, 4, 5))
  expect_warning(
    fit <- meta_mean(dat, effect = "md", lower = "lo", upper = "hi",
      studylab = "study"),
    "effect must lie within its CI"
  )
  expect_equal(fit$analysis_data$study, c("C1", "C3", "C4"))
  expect_equal(fit$exclusion_log$OriginalStudy, "C2")
})

test_that("meta_mean: prediction interval stored when enabled", {
  expect_false(is.null(.fix_mean$meta$lower.predict))
})

test_that("meta_mean: prediction_interval = FALSE suppresses prediction interval", {
  r <- meta_mean(
    data = dat_normand1999,
    mean.e = "m1i", sd.e = "sd1i", n.e = "n1i",
    mean.c = "m2i", sd.c = "sd2i", n.c = "n2i",
    studylab = "source",
    prediction_interval = FALSE
  )

  expect_true(is.null(r$meta$lower.predict) || is.na(r$meta$lower.predict))
})

test_that("meta_mean: influence outputs include raw and tidy forms", {
  expect_s3_class(.fix_mean$influence.meta, "metainf")
  expect_s3_class(.fix_mean$influence.analysis, "data.frame")
})

test_that("meta_mean: errors when no input path is given", {
  expect_error(
    meta_mean(data = dat_normand1999, studylab = "source"),
    "raw group data"
  )
})

test_that("meta_mean rejects ambiguous raw and pre-computed inputs", {
  both <- transform(dat_normand1999, est = 0, lo = -1, hi = 1)
  expect_error(
    meta_mean(both, "m1i", "sd1i", "n1i", "m2i", "sd2i", "n2i",
      effect = "est", lower = "lo", upper = "hi"),
    "not both"
  )
})

test_that("meta_mean: errors when effect is given without confidence interval bounds", {
  expect_error(
    meta_mean(data = dat_normand1999, effect = "md"),
    "lower.*upper"
  )
})

test_that("meta_mean: errors when studylab column is missing", {
  expect_error(
    meta_mean(
      data = dat_normand1999,
      mean.e = "m1i", sd.e = "sd1i", n.e = "n1i",
      mean.c = "m2i", sd.c = "sd2i", n.c = "n2i",
      studylab = "not_a_column"
    ),
    "not found"
  )
})

test_that("meta_mean: auto study labels created when studylab is NULL", {
  r <- meta_mean(
    data = dat_normand1999,
    mean.e = "m1i", sd.e = "sd1i", n.e = "n1i",
    mean.c = "m2i", sd.c = "sd2i", n.c = "n2i"
  )

  expect_true(all(grepl("^Study_", r$table$Study)))
})

test_that("meta_mean: verbose = TRUE produces startup message", {
  expect_message(with_messages(
    meta_mean(
      dat_normand1999,
      mean.e = "m1i", sd.e = "sd1i", n.e = "n1i",
      mean.c = "m2i", sd.c = "sd2i", n.c = "n2i",
      verbose = TRUE
    )),
    "Starting"
  )
})

test_that("print.meta_mean calls summary without error", {
  expect_output(print(.fix_mean), "Meta-analysis Summary")
})

test_that("summary.meta_mean: MD path prints pooled MD", {
  out <- capture_output(summary(.fix_mean))
  expect_match(out, "Pooled MD")
})

test_that("summary.meta_mean: SMD path prints pooled SMD", {
  out <- capture_output(summary(.fix_mean_smd))
  expect_match(out, "Pooled SMD")
})

test_that("summary.meta_mean: subgroup path prints subgroup results", {
  expect_output(summary(.fix_mean_subgroup), "Subgroup")
})

test_that("summary.meta_mean: Q statistic is printed", {
  out <- capture_output(summary(.fix_mean))
  expect_match(out, "Q = ")
})

test_that("summary prints results without interpretation boilerplate", {
  out <- capture_output(summary(.fix_mean))
  expect_match(out, "I\u00b2 = ")
  expect_false(grepl("percentage of total variability|should not be used alone|Caveats", out))
})

test_that("summary.meta_mean: prediction interval is printed when available", {
  out <- capture_output(summary(.fix_mean))
  expect_match(out, "Prediction interval")
})
