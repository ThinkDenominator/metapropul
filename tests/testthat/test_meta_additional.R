generic_data <- data.frame(
  study = paste("Study", 1:6), effect = c(-0.2, 0.1, 0.3, -0.1, 0.2, 0.05),
  se = c(0.12, 0.15, 0.11, 0.18, 0.14, 0.13),
  region = rep(c("A", "B"), each = 3), year = 2010:2015
)

cor_data <- data.frame(
  study = paste("Correlation", 1:6),
  r = c(0.12, 0.25, -0.05, 0.31, 0.18, 0.08),
  n = c(80, 120, 95, 150, 110, 90)
)

rate_data <- data.frame(
  study = paste("Cohort", 1:6), events = c(4, 0, 12, 7, 18, 3),
  person_years = c(800, 650, 1200, 900, 1500, 700)
)

test_that("meta_generic agrees with direct metagen", {
  fit <- meta_generic(generic_data, "effect", se = "se", studylab = "study",
    ci_method = "classic")
  ref <- meta::metagen(generic_data$effect, generic_data$se,
    studlab = generic_data$study, method.tau = "REML",
    method.random.ci = "classic", common = FALSE, random = TRUE,
    prediction = TRUE, sm = "Generic effect")
  expect_s3_class(fit, "meta_generic")
  expect_equal(fit$meta$TE.random, ref$TE.random, tolerance = 1e-12)
  expect_equal(fit$meta$tau2, ref$tau2, tolerance = 1e-12)
  expect_true(is.data.frame(fit$analysis_data))
})

test_that("meta_generic supports CI input, exp transformation, and subgroups", {
  d <- transform(generic_data,
    log_effect = log(exp(effect)), lower = effect - 1.96 * se,
    upper = effect + 1.96 * se)
  fit <- meta_generic(d, "log_effect", lower = "lower", upper = "upper",
    studylab = "study", subgroup = "region", backtransform = "exp",
    ci_method = "classic")
  expect_true(all(fit$table$Estimate > 0))
  expect_equal(nrow(fit$meta.subgroup.summary), 2L)
  expect_true(is.data.frame(fit$subgroup_test))
})

test_that("meta_generic uncertainty routes are equivalent and audited", {
  d <- transform(generic_data,
    variance = se^2,
    lower = effect - stats::qnorm(0.975) * se,
    upper = effect + stats::qnorm(0.975) * se)
  by_se <- meta_generic(d, "effect", se = "se", studylab = "study")
  by_var <- meta_generic(d, "effect", variance = "variance", studylab = "study")
  by_ci <- meta_generic(d, "effect", lower = "lower", upper = "upper",
    studylab = "study")
  expect_equal(by_se$meta$TE.random, by_var$meta$TE.random, tolerance = 1e-12)
  expect_equal(by_se$meta$TE.random, by_ci$meta$TE.random, tolerance = 1e-12)
  expect_identical(by_se$settings$uncertainty, "se")
  expect_identical(by_var$settings$uncertainty, "variance")
  expect_identical(by_ci$settings$uncertainty, "ci")

  bad <- d
  bad$se[c(2, 3, 4)] <- c(0, -0.1, Inf)
  fit <- suppressWarnings(meta_generic(bad, "effect", se = "se",
    studylab = "study"))
  expect_equal(fit$analysis_data$study, c("Study 1", "Study 5", "Study 6"))
  expect_setequal(fit$exclusion_log$OriginalStudy, paste("Study", 2:4))
  expect_error(meta_generic(bad, "effect", se = "se", studylab = "study",
    missing_action = "error"), "missing or non-finite|invalid uncertainty")
})

test_that("meta_cor agrees with direct Fisher-z meta-analysis", {
  fit <- meta_cor(cor_data, "r", "n", "study", ci_method = "classic")
  ref <- meta::metacor(cor_data$r, cor_data$n, studlab = cor_data$study,
    sm = "ZCOR", method.tau = "REML", method.random.ci = "classic",
    common = FALSE, random = TRUE, prediction = TRUE)
  expect_s3_class(fit, "meta_cor")
  expect_equal(fit$meta$TE.random, ref$TE.random, tolerance = 1e-12)
  expect_true(all(fit$table$Estimate > -1 & fit$table$Estimate < 1))
})

test_that("meta_cor audits boundaries and invalid sample sizes", {
  d <- data.frame(study = paste0("C", 1:7),
    r = c(0, 0.5, 1, -1, 1.1, 0.2, 0.3),
    n = c(4, 100, 50, 50, 50, 3, 10.5))
  expect_warning(
    fit <- meta_cor(d, "r", "n", "study", ci_method = "classic"),
    "invalid correlation input"
  )
  expect_equal(fit$analysis_data$study, c("C1", "C2"))
  expect_setequal(fit$exclusion_log$OriginalStudy, paste0("C", 3:7))
  expect_error(meta_cor(d, "r", "n", "study", missing_action = "error"),
    "invalid correlation input")
})

test_that("meta_rate agrees with direct incidence-rate meta-analysis", {
  fit <- meta_rate(rate_data, "events", "person_years", "study",
    irscale = 1000, ci_method = "classic")
  ref <- meta::metarate(rate_data$events, rate_data$person_years,
    studlab = rate_data$study, sm = "IRLN", method = "Inverse", incr = 0.5,
    irscale = 1000, irunit = "person-years", method.tau = "REML",
    method.random.ci = "classic", common = FALSE, random = TRUE,
    prediction = TRUE)
  expect_s3_class(fit, "meta_rate")
  expect_equal(fit$meta$TE.random, ref$TE.random, tolerance = 1e-12)
  expect_true(all(fit$table$Estimate >= 0))
})

test_that("additional-model summaries report the user-facing scale", {
  generic_exp <- meta_generic(generic_data, "effect", se = "se",
    studylab = "study", backtransform = "exp", ci_method = "classic")
  correlation <- meta_cor(cor_data, "r", "n", "study", ci_method = "classic")
  rate <- meta_rate(rate_data, "events", "person_years", "study",
    irscale = 1000, ci_method = "classic")

  expected_generic <- exp(generic_exp$meta$TE.random)
  expected_cor <- tanh(correlation$meta$TE.random)
  expected_rate <- exp(rate$meta$TE.random) * 1000
  expect_output(summary(generic_exp), sprintf("Pooled Generic effect = %.2f",
    expected_generic), fixed = TRUE)
  expect_output(summary(correlation), sprintf("Pooled Correlation = %.2f",
    expected_cor), fixed = TRUE)
  expect_output(summary(rate), sprintf("Pooled Incidence rate = %.2f",
    expected_rate), fixed = TRUE)
  expect_output(summary(correlation), "Fisher's z scale", fixed = TRUE)
  expect_output(summary(rate), "per 1,000 person-years", fixed = TRUE)

  no_prediction <- meta_cor(cor_data, "r", "n", "study",
    prediction_interval = FALSE, ci_method = "classic")
  expect_output(summary(no_prediction), "Pooled Correlation")
})

test_that("meta_rate retains zero events and audits invalid rate rows", {
  d <- data.frame(study = paste0("R", 1:7),
    events = c(0, 2, -1, 1.5, 3, 4, 5),
    time = c(100.5, 200, 100, 100, 0, -1, Inf))
  fit <- suppressWarnings(meta_rate(d, "events", "time", "study",
    irscale = 1000, ci_method = "classic"))
  expect_equal(fit$analysis_data$study, c("R1", "R2"))
  expect_setequal(fit$exclusion_log$OriginalStudy, paste0("R", 3:7))
  expect_true("R1" %in% fit$meta$studlab)
  expect_true(all(is.finite(fit$table$Estimate)))
  expect_error(meta_rate(d, "events", "time", "study",
    missing_action = "error"), "missing or non-finite|invalid rate input")
})

test_that("additional-model subgroup tests follow the requested model", {
  for (fun in c("generic", "cor", "rate")) {
    if (fun == "generic") {
      d <- generic_data
      random <- meta_generic(d, "effect", se = "se", studylab = "study",
        subgroup = "region", model = "random")
      fixed <- meta_generic(d, "effect", se = "se", studylab = "study",
        subgroup = "region", model = "fixed")
    } else if (fun == "cor") {
      d <- transform(cor_data, region = rep(c("A", "B"), each = 3))
      random <- meta_cor(d, "r", "n", "study", "region", model = "random")
      fixed <- meta_cor(d, "r", "n", "study", "region", model = "fixed")
    } else {
      d <- transform(rate_data, region = rep(c("A", "B"), each = 3))
      random <- meta_rate(d, "events", "person_years", "study", "region",
        model = "random")
      fixed <- meta_rate(d, "events", "person_years", "study", "region",
        model = "fixed")
    }
    expect_match(random$subgroup_test$method, "random-effects")
    expect_match(fixed$subgroup_test$method, "common-effect")
    expect_equal(fixed$subgroup_test$statistic, fixed$meta$Q.b.common)
    expect_s3_class(table_subgroups(random), "gt_tbl")
  }
})

test_that("additional models integrate with tables, forests, and regression", {
  generic <- meta_generic(generic_data, "effect", se = "se", studylab = "study",
    ci_method = "classic")
  expect_s3_class(table_meta(generic), "gt_tbl")
  path <- tempfile(fileext = ".pdf")
  expect_message(with_messages(forest_meta(generic, save_as = "pdf", filename = path)), "saved")
  expect_true(file.exists(path))
  reg <- suppressWarnings(meta_reg(generic, generic_data, ~year, "study",
    min_studies_per_parameter = 2))
  expect_s3_class(reg, "meta_reg")
})

test_that("additional models integrate with cumulative and influence diagnostics", {
  models <- list(
    generic = meta_generic(generic_data, "effect", se = "se", studylab = "study",
      ci_method = "classic"),
    correlation = meta_cor(cor_data, "r", "n", "study", ci_method = "classic"),
    rate = meta_rate(rate_data, "events", "person_years", "study",
      irscale = 1000, ci_method = "classic")
  )
  for (fit in models) {
    expect_s3_class(table_influence(fit), "gt_tbl")
    expect_s3_class(table_cumulative_meta(fit), "gt_tbl")
    expect_true(plot_heterogeneity(fit))
    expect_equal(nrow(plot_baujat(fit)), fit$meta$k)

    influence_file <- tempfile(fileext = ".pdf")
    cumulative_file <- tempfile(fileext = ".pdf")
    expect_message(with_messages(forest_influence(fit, save_as = "pdf",
      filename = influence_file)), "saved")
    expect_message(with_messages(forest_cumulative(fit, save_as = "pdf",
      filename = cumulative_file)), "saved")
    expect_true(file.exists(influence_file))
    expect_true(file.exists(cumulative_file))
  }
})

test_that("additional models validate scientific boundaries", {
  expect_error(meta_generic(generic_data, "effect", se = "se",
    variance = "se"), "exactly one")
  bad_cor <- transform(cor_data, r = 1)
  expect_error(suppressWarnings(meta_cor(bad_cor, "r", "n")),
    "At least two valid")
  bad_rate <- transform(rate_data, person_years = 0)
  expect_error(suppressWarnings(meta_rate(bad_rate, "events", "person_years")),
    "At least two valid")
})
