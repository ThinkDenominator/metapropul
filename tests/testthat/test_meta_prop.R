test_that("meta_prop: returns correct class and structure", {
  r <- .fix_prop

  expect_s3_class(r, "meta_prop")
  expect_named(
    r,
    c(
      "meta", "table", "meta.summary", "meta.subgroup.summary",
      "influence.analysis", "influence.meta", "subgroup_test",
      "analysis_data", "excluded_data", "exclusion_log", "label_audit",
      "settings", "model",
      "measure", "sm", "tau_method", "ci_method", "subgroup"
    )
  )
  expect_s3_class(r$meta, "metaprop")
  expect_true(is.data.frame(r$table))
  expect_equal(nrow(r$table), 13L)
  expect_equal(r$measure, "Proportion")
  expect_equal(r$sm, "PLOGIT")
  expect_false(r$subgroup)
})

test_that("meta_prop: proportions are percentages on 0-100 scale", {
  r <- .fix_prop

  expect_true(all(is.finite(r$table$Proportion)))
  expect_true(all(is.finite(r$table$lower)))
  expect_true(all(is.finite(r$table$upper)))
  expect_true(all(r$table$Proportion >= 0 & r$table$Proportion <= 100))
  expect_true(all(r$table$lower >= 0 & r$table$lower <= 100))
  expect_true(all(r$table$upper >= 0 & r$table$upper <= 100))
})

test_that("meta_prop: weights sum to approximately 100", {
  expect_equal(sum(.fix_prop$table$weight), 100, tolerance = 0.01)
})

test_that("meta_prop: fixed model path works", {
  expect_equal(.fix_prop_fixed$model, "fixed")
  expect_s3_class(.fix_prop_fixed$meta, "meta")
})

test_that("meta_prop: PFT transformation is accepted", {
  expect_equal(.fix_prop_pft$sm, "PFT")
  expect_s3_class(.fix_prop_pft, "meta_prop")
})

test_that("meta_prop supports a logistic GLMM", {
  fit <- suppressWarnings(meta_prop(dat_bcg, "tpos", "npos", "author",
    pool_method = "glmm", ci_method = "classic",
    duplicate_action = "make_unique"))
  expect_equal(fit$settings$pool_method, "glmm")
  expect_equal(fit$tau_method, "ML")
  expect_true(is.finite(fit$meta.summary$Estimate))
  expect_error(meta_prop(dat_bcg, "tpos", "npos", pool_method = "glmm",
    model = "fixed"), "requires")
})

test_that("meta_prop: meta.summary contains expected fields and prediction interval", {
  s <- .fix_prop$meta.summary

  expect_true(all(
    c("Estimate", "lower", "upper", "pred.lower", "pred.upper", "I2", "Tau2") %in%
      names(s)
  ))
  expect_false(is.na(s$pred.lower))
  expect_false(is.na(s$pred.upper))
})

test_that("meta_prop: prediction_interval = FALSE gives NA prediction bounds", {
  s <- .fix_prop_no_pi$meta.summary

  expect_true(is.na(s$pred.lower))
  expect_true(is.na(s$pred.upper))
})

test_that("meta_prop: subgroup summary extracted from fitted model", {
  r <- .fix_prop_subgroup

  expect_true(r$subgroup)
  expect_false(is.null(r$meta.subgroup.summary))
  expect_true(is.data.frame(r$meta.subgroup.summary))
  expect_true("Subgroup" %in% names(r$meta.subgroup.summary))
  expect_equal(
    sort(r$meta.subgroup.summary$Subgroup),
    sort(unique(dat_bcg$alloc))
  )
})

test_that("meta_prop: subgroup estimates are percentages", {
  s <- .fix_prop_subgroup$meta.subgroup.summary

  expect_true(all(s$Estimate >= 0 & s$Estimate <= 100))
  expect_true(all(s$lower >= 0 & s$lower <= 100))
  expect_true(all(s$upper >= 0 & s$upper <= 100))
})

test_that("meta_prop: PFT tables use the double-arcsine inverse", {
  expected <- metapropul:::.backtransform_prop(
    .fix_prop_pft$meta$TE, "PFT", n = .fix_prop_pft$meta$n
  ) * 100
  expect_equal(.fix_prop_pft$table$Proportion, expected)
})

test_that("meta_prop PFT pooled results use the exact harmonic-mean inverse", {
  d <- data.frame(event = c(0, 1, 5, 20, 100),
    n = c(10, 20, 50, 100, 100), study = paste0("E", 1:5))
  fit <- suppressWarnings(meta_prop(d, "event", "n", "study", sm = "PFT",
    ci_method = "classic"))
  harmonic <- metapropul:::.harmonic_n(d$n)
  expect_equal(fit$meta.summary$Estimate / 100,
    meta::backtransf(fit$meta$TE.random, sm = "PFT", n = harmonic),
    tolerance = 1e-12)
  expect_equal(fit$table$Proportion / 100,
    meta::backtransf(fit$meta$TE, sm = "PFT", n = d$n),
    tolerance = 1e-12)
})

test_that("meta_prop audits impossible and non-whole counts", {
  d <- data.frame(study = paste0("I", 1:7),
    event = c(0, 10, -1, 11, 1.5, 2, 3),
    n = c(10, 10, 10, 10, 10, 0, 10.5))
  expect_warning(
    fit <- meta_prop(d, "event", "n", "study", ci_method = "classic"),
    "invalid counts"
  )
  expect_equal(fit$analysis_data$study, c("I1", "I2"))
  expect_setequal(fit$exclusion_log$OriginalStudy, paste0("I", 3:7))
  expect_error(meta_prop(d, "event", "n", "study",
    missing_action = "error"), "invalid counts")
})

test_that("meta_prop subgroup test follows the requested model", {
  random <- suppressWarnings(meta_prop(dat_bcg, "tpos", "npos", "author",
    "alloc", model = "random", duplicate_action = "make_unique"))
  fixed <- suppressWarnings(meta_prop(dat_bcg, "tpos", "npos", "author",
    "alloc", model = "fixed", duplicate_action = "make_unique"))
  expect_match(random$subgroup_test$method, "random-effects")
  expect_match(fixed$subgroup_test$method, "common-effect")
  expect_equal(fixed$subgroup_test$statistic, fixed$meta$Q.b.common)
  expect_equal(fixed$subgroup_test$p.value, fixed$meta$pval.Q.b.common)
})

test_that("meta_prop exposes continuity correction settings", {
  d <- data.frame(event = c(0, 1, 9, 10), n = rep(10, 4),
    study = paste0("B", 1:4))
  fit <- meta_prop(d, "event", "n", "study", incr = 0.25,
    method_incr = "only0", ci_method = "classic")
  ref <- meta::metaprop(d$event, d$n, studlab = d$study, sm = "PLOGIT",
    method = "Inverse", incr = 0.25, method.incr = "only0",
    method.tau = "REML", method.random.ci = "classic",
    random = TRUE, common = FALSE, prediction = TRUE, backtransf = TRUE)
  expect_equal(fit$meta$TE, ref$TE)
  expect_equal(fit$meta$TE.random, ref$TE.random)
  expect_equal(fit$settings$continuity_correction, 0.25)
})

test_that("meta_prop: subgroup analysis rejects a single observed level", {
  one_group <- transform(dat_bcg, one_group = "A")
  expect_error(
    meta_prop(one_group, "tpos", "npos", subgroup = "one_group"),
    "at least two observed subgroup levels"
  )
})

test_that("meta_prop supports explicit singleton subgroup policies", {
  d <- data.frame(event = c(1, 2, 3, 4, 5), n = rep(10, 5),
    study = letters[1:5], group = c("single", "B", "B", "C", "C"))
  expect_error(meta_prop(d, "event", "n", "study", "group",
    singleton_action = "error"), "fewer than two")
  expect_warning(fit <- meta_prop(d, "event", "n", "study", "group",
    singleton_action = "omit", ci_method = "classic"), "excluded")
  expect_equal(nrow(fit$analysis_data), 4L)
  expect_match(fit$exclusion_log$Reason, "Singleton subgroup")
})

test_that("meta_prop: subgroup missing assignments are audited or rejected", {
  missing_group <- transform(dat_bcg, group = rep(c("A", "B"), length.out = nrow(dat_bcg)))
  missing_group$group[1] <- NA_character_
  expect_warning(
    fit <- meta_prop(missing_group, "tpos", "npos", subgroup = "group"),
    "excluded"
  )
  expect_equal(nrow(fit$exclusion_log), 1L)
  expect_error(
    meta_prop(missing_group, "tpos", "npos", subgroup = "group",
      missing_action = "error"),
    "contain missing or non-finite analysis data"
  )
})

test_that("meta_prop: influence.analysis is a tidy data frame", {
  inf <- .fix_prop$influence.analysis

  expect_true(is.data.frame(inf))
  expect_true(all(c("Study", "Proportion", "lower", "upper") %in% names(inf)))
})

test_that("meta_prop: influence.meta is a metainf object", {
  expect_s3_class(.fix_prop$influence.meta, "metainf")
})

test_that("meta_prop: auto study labels created when studylab is NULL", {
  r <- meta_prop(data = dat_bcg, event = "tpos", n = "npos")

  expect_true(all(grepl("^Study_", r$table$Study)))
})

test_that("meta_prop: errors when studylab column is missing", {
  expect_error(
    meta_prop(data = dat_bcg, event = "tpos", n = "npos", studylab = "not_a_column"),
    "not found"
  )
})

test_that("meta_prop: verbose = TRUE produces startup message", {
  expect_message(with_messages(meta_prop(dat_bcg, event = "tpos", n = "npos", verbose = TRUE)),
    "Starting"
  )
})

test_that("print.meta_prop calls summary without error", {
  expect_output(print(.fix_prop), "Meta-analysis Summary")
})

test_that("summary.meta_prop: pooled proportion is printed", {
  out <- capture_output(summary(.fix_prop))
  expect_match(out, "Pooled proportion")
})

test_that("summary.meta_prop: prediction interval is printed when available", {
  out <- capture_output(summary(.fix_prop))
  expect_match(out, "Prediction interval")
})

test_that("summary.meta_prop: subgroup path prints subgroup results", {
  expect_output(summary(.fix_prop_subgroup), "Subgroup")
})

test_that("summary.meta_prop: Q statistic is printed", {
  out <- capture_output(summary(.fix_prop))
  expect_match(out, "Q = ")
})

test_that("summary prints results without interpretation boilerplate", {
  out <- capture_output(summary(.fix_prop))
  expect_match(out, "I\u00b2 = ")
  expect_false(grepl("percentage of total variability|should not be used alone|Caveats", out))
})

test_that("summary.meta_prop: PLOGIT note is present for PLOGIT models", {
  out <- capture_output(summary(.fix_prop))
  expect_match(out, "logit")
})

test_that("summary.meta_prop: PFT note is present for PFT models", {
  out <- capture_output(summary(.fix_prop_pft))
  expect_match(out, "Freeman-Tukey|PFT")
})

test_that("summary.meta_prop: fixed model note is printed", {
  out <- capture_output(summary(.fix_prop_fixed))
  expect_match(out, "Common-effect")
})

test_that("summary.meta_prop handles GLMM heterogeneity test vectors", {
  # The GLMM fit also emits the Knapp-Hartung width caution for this data set;
  # collect every warning and assert on the one under test.
  warned <- testthat::capture_warnings(fit <- meta_prop(
      dat_bcg, event = "tpos", n = "npos", studylab = "author",
      pool_method = "glmm", duplicate_action = "make_unique"
    ))
  expect_true(any(grepl("weights are not defined", warned)))
  expect_output(summary(fit), "Q = ")
})
