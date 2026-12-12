# Slow on CRAN (plots, gt tables and the reference cross-checks). To keep
# R CMD check on CRAN within its 10-minute limit this file is skipped there;
# it runs locally and on GitHub Actions.
testthat::skip_on_cran()

test_that("subgroup forest plots use the fitted object with ROB text", {
  rob_for <- function(fit) data.frame(
    study = fit$meta$studlab,
    overall = rep(c("Low", "Some concerns", "High"),
      length.out = length(fit$meta$studlab))
  )

  fits <- list(.fix_ratio_subgroup, .fix_mean_subgroup, .fix_prop_subgroup)
  for (fit in fits) {
    path <- tempfile(fileext = ".pdf")
    before <- fit$meta$TE.random
    expect_invisible(forest_meta(
      fit, show_rob = TRUE, rob_data = rob_for(fit),
      rob_studylab = "study", save_as = "pdf", filename = path,
      width = 14, height = 11
    ))
    expect_gt(file.info(path)$size, 1000)
    expect_identical(fit$meta$TE.random, before)
    unlink(path)
  }
})

test_that("subgroup proportion forest_meta(rob = ) supports more than three domains", {
  skip_if_not(metapropul:::.meta_can_forest_rob(5L, subgroup = TRUE),
    "installed 'meta' cannot draw rob() judgements for five domains on a subgroup model")
  fit <- .fix_prop_subgroup
  labels <- fit$meta$studlab
  rob <- data.frame(study = labels, stringsAsFactors = FALSE)
  for (i in 1:5) {
    rob[[paste0("D", i)]] <- rep(c("Low", "Some concerns", "High"),
      length.out = length(labels))
  }
  rob$Overall <- rep(c("Low", "High"), length.out = length(labels))
  path <- tempfile(fileext = ".pdf")
  expect_invisible(.forest_rob(
    fit, rob, "study", tool = "Custom",
    domains = c(paste0("D", 1:5), "Overall"), overall = "Overall",
    levels = c("Low", "Some concerns", "High"),
    save_as = "pdf", filename = path, width = 16, height = 12
  ))
  expect_gt(file.info(path)$size, 1000)
  unlink(path)
})

test_that("character categorical moderators predict without reference_levels", {
  data <- dat_bcg
  data$alloc <- as.character(data$alloc)
  fit <- suppressWarnings(meta_reg(
    .fix_prop, data, ~ alloc, "author", min_studies_per_parameter = 3
  ))
  expect_true(is.factor(fit$model_data$alloc))
  requested <- data.frame(alloc = unique(data$alloc), stringsAsFactors = FALSE)
  prediction <- predict_meta_reg(fit, requested)
  expect_equal(nrow(prediction), length(unique(data$alloc)))
  expect_true(all(is.finite(prediction$estimate)))
})

test_that("publication bias status includes limit meta-analysis without plotting", {
  result <- suppressMessages(publication_bias(.fix_ratio_large))
  expect_true("limitmeta" %in% names(result))
  expect_true("LimitMeta" %in% result$status$Method)
  row <- result$status[result$status$Method == "LimitMeta", , drop = FALSE]
  expect_identical(unname(row$Available), !is.null(result$limitmeta))
})

test_that("proportion subgroup summary is consistently formatted as percent", {
  text <- capture.output(summary(.fix_prop_subgroup))
  subgroup <- text[grepl("^(random|systematic|alternate)", text)]
  expect_true(length(subgroup) > 0L)
  expect_true(all(grepl("% \\(95% CI: .*%", subgroup)))
  expect_true(all(grepl("^[^:]+ \\(k = [0-9]+\\): [0-9]+\\.[0-9]%", subgroup)))
})

test_that("GLMM proportions explain unavailable study weights", {
  dat <- data.frame(event = c(0, 1, 4, 7, 10), n = rep(10, 5),
    study = paste0("S", 1:5))
  expect_warning(
    fit <- meta_prop(dat, "event", "n", "study", pool_method = "glmm",
      ci_method = "classic", prediction_interval = FALSE),
    "weights are not defined"
  )
  expect_true(all(is.na(fit$table$weight)))
  expect_match(fit$settings$weight_note, "not defined")
})

test_that("singleton policy is applied after scientific validity exclusions", {
  d <- data.frame(
    study = letters[1:6], event = c(-1, 2, 3, 4, 5, 6),
    n = rep(20, 6), group = c("A", "A", "B", "B", "C", "C")
  )
  expect_warning(
    expect_warning(
      fit <- meta_prop(d, "event", "n", "study", "group",
        singleton_action = "omit", ci_method = "classic"),
      "Singleton subgroup"
    ),
    "invalid counts"
  )
  expect_equal(fit$analysis_data$study, letters[3:6])
  expect_equal(sort(fit$meta$subgroup.levels), c("B", "C"))
  expect_equal(nrow(fit$exclusion_log), 2L)
  expect_true(any(grepl("invalid counts", fit$exclusion_log$Reason)))
  expect_true(any(grepl("Singleton subgroup", fit$exclusion_log$Reason)))
})

test_that("numeric subgroups are explicitly treated as categories", {
  d <- data.frame(
    study = letters[1:4], event = 1:4, n = rep(20, 4),
    group = c(1, 1, 2, 2)
  )
  expect_warning(
    fit <- meta_prop(d, "event", "n", "study", "group",
      ci_method = "classic"),
    "Numeric subgroup.*treated as categorical"
  )
  expect_equal(nrow(fit$meta.subgroup.summary), 2L)
})

test_that("missing subgroup warning states its effect on the overall model", {
  d <- data.frame(
    study = letters[1:5], event = 1:5, n = rep(20, 5),
    group = c("A", "A", "B", "B", NA)
  )
  expect_warning(
    fit <- meta_prop(d, "event", "n", "study", "group",
      ci_method = "classic"),
    "not used in either the overall or subgroup estimate"
  )
  expect_equal(fit$meta$k, 4L)
  expect_equal(nrow(fit$exclusion_log), 1L)
})

test_that("forest_meta(rob = ) reports plainly when the installed meta cannot draw the combination", {
  fit <- .fix_prop_subgroup
  labels <- fit$meta$studlab
  rob <- data.frame(study = labels, stringsAsFactors = FALSE)
  for (i in 1:5) rob[[paste0("D", i)]] <- rep(c("Low", "High"), length.out = length(labels))
  supported <- metapropul:::.meta_can_forest_rob(5L, subgroup = TRUE)
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  if (supported) {
    expect_invisible(.forest_rob(fit, rob, "study", tool = "Custom", domains = paste0("D", 1:5),
      levels = c("Low", "High")))
  } else {
    expect_error(.forest_rob(fit, rob, "study", tool = "Custom", domains = paste0("D", 1:5),
      levels = c("Low", "High")), "could not draw 5 risk-of-bias domain")
  }
})

test_that("proportion forest plots size squares by the fitted model and omit empty GLMM weights", {
  fixed <- meta_prop(dat_bcg, "tpos", "npos", "author", model = "fixed", duplicate_action = "make_unique")
  path <- tempfile(fileext = ".pdf")
  expect_invisible(forest_meta(fixed, save_as = "pdf", filename = path))
  expect_gt(file.info(path)$size, 1000)
  dat <- data.frame(event = c(0, 1, 4, 7, 10), n = rep(10, 5), study = paste0("S", 1:5))
  glmm <- suppressWarnings(meta_prop(dat, "event", "n", "study", pool_method = "glmm",
    ci_method = "classic", prediction_interval = FALSE))
  path2 <- tempfile(fileext = ".pdf")
  expect_invisible(forest_meta(glmm, save_as = "pdf", filename = path2))
  expect_gt(file.info(path2)$size, 500)
  unlink(c(path, path2))
})

test_that("influence and cumulative tables label proportions as percentages", {
  fit <- meta_prop(dat_bcg, "tpos", "npos", "author", duplicate_action = "make_unique")
  infl <- NULL; cum <- NULL
  invisible(capture.output({ infl <- table_influence(fit); cum <- table_cumulative_meta(fit) }))
  expect_true(all(grepl("^[0-9.]+% \\[[0-9.]+%, [0-9.]+%\\]$", infl[["_data"]][["Estimate [95% CI]"]])))
  expect_true(all(grepl("^[0-9.]+% \\[[0-9.]+%, [0-9.]+%\\]$", cum[["_data"]][["Estimate [95% CI]"]])))
  ratio <- meta_ratio(dat_bcg, "tpos", "npos", "cpos", "cneg", studylab = "author", duplicate_action = "make_unique")
  invisible(capture.output(infl_r <- table_influence(ratio)))
  expect_false(any(grepl("%", infl_r[["_data"]][["Estimate [95% CI]"]])))
})

test_that("Knapp-Hartung collapse is warned about and hk_adhoc widens the interval", {
  mm <- data.frame(study = paste0("s", 1:3), m1 = c(10, 12, 11), s1 = c(2, 3, 2.5), n1 = c(30, 40, 35),
    m2 = c(9, 11, 10), s2 = c(2, 3, 2), n2 = c(30, 40, 35))
  expect_warning(fit <- meta_mean(mm, "m1", "s1", "n1", "m2", "s2", "n2", studylab = "study"),
    "narrower than the classic")
  expect_equal(fit$meta$lower.random, fit$meta$upper.random)   # the collapsed interval, as meta returns it
  expect_silent(se <- meta_mean(mm, "m1", "s1", "n1", "m2", "s2", "n2", studylab = "study", hk_adhoc = "se"))
  expect_lt(se$meta$lower.random, se$meta$upper.random)
  expect_identical(se$meta$adhoc.hakn.ci, "se"); expect_identical(se$settings$hk_adhoc, "se")
  ref <- meta::metacont(n1, m1, s1, n2, m2, s2, data = mm, method.random.ci = "HK", adhoc.hakn.ci = "se")
  expect_equal(c(se$meta$lower.random, se$meta$upper.random), c(ref$lower.random, ref$upper.random))
  expect_match(gsub("\\s+", " ", paste(capture.output(summary(se)), collapse = " ")), "ad hoc variance correction")
  expect_silent(classic <- meta_mean(mm, "m1", "s1", "n1", "m2", "s2", "n2", studylab = "study", ci_method = "classic"))
  # Every constructor accepts the argument and passes it to meta.
  expect_identical(suppressWarnings(meta_prop(dat_bcg, "tpos", "npos", "author", hk_adhoc = "iqwig6"))$meta$adhoc.hakn.ci, "IQWiG6")
  expect_identical(suppressWarnings(meta_ratio(dat_bcg, "tpos", "npos", "cpos", "cneg", studylab = "author", hk_adhoc = "ci"))$meta$adhoc.hakn.ci, "ci")
  gen <- data.frame(y = c(.1, .2, .15, .3), se = c(.1, .1, .12, .1))
  expect_identical(meta_generic(gen, "y", se = "se", hk_adhoc = "se")$settings$hk_adhoc, "se")
  expect_identical(meta_cor(data.frame(r = c(.2, .3, .25), n = c(50, 60, 70)), "r", "n", hk_adhoc = "se")$meta$adhoc.hakn.ci, "se")
  expect_identical(meta_rate(data.frame(e = c(5, 7, 6), t = c(100, 120, 110)), "e", "t", hk_adhoc = "se")$meta$adhoc.hakn.ci, "se")
})

test_that("PDF exports keep non-ASCII study labels when Cairo is available", {
  skip_if_not(isTRUE(capabilities("cairo")))
  d <- dat_bcg; d$author <- make.unique(d$author); d$author[1] <- "Müller–Søren (2019)"
  fit <- suppressWarnings(meta_prop(d, "tpos", "npos", "author"))
  path <- tempfile(fileext = ".pdf")
  expect_no_warning(forest_meta(fit, save_as = "pdf", filename = path))
  expect_gt(file.info(path)$size, 1000)
  unlink(path)
})

test_that("the multi-outcome CCA plot can be rendered and saved", {
  membership <- rbind(
    data.frame(review = rep(c("A", "B"), each = 3), study = c("S1", "S2", "S3", "S2", "S3", "S4"), outcome = "O1"),
    data.frame(review = rep(c("A", "C"), each = 2), study = c("S1", "S5", "S5", "S6"), outcome = "O2"))
  overlap <- study_overlap(membership, "review", "study", "outcome")
  path <- tempfile(fileext = ".png")
  expect_invisible(plot_study_overlap(overlap, "cca", save_as = "png", filename = path))
  expect_gt(file.info(path)$size, 1000)
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(print(plot_study_overlap(overlap, "cca")))
  unlink(path)
})

test_that("too-few-studies errors name the exclusion reasons", {
  d <- dat_bcg; d$tpos <- d$npos + 1
  expect_error(suppressWarnings(meta_prop(d, "tpos", "npos", "author")), "after excluding 13 row\\(s\\): invalid counts")
  d2 <- dat_bcg; d2$tpos[1:12] <- NA
  expect_error(suppressWarnings(meta_prop(d2, "tpos", "npos", "author")), "Missing: tpos")
})

test_that("meta_reg accepts TRUE for center and scale and explains the overlap rule", {
  fit <- suppressWarnings(meta_prop(dat_bcg, "tpos", "npos", "author"))
  reg <- suppressWarnings(meta_reg(fit, dat_bcg, ~ ablat + year, studylab = "author", center = TRUE))
  expect_setequal(names(reg$preprocessing$center), c("ablat", "year"))
  expect_error(meta_reg(fit, dat_bcg, ~ ablat, studylab = "author", center = TRUE, scale = TRUE), "scaling already centres")
})

test_that("umbrella inputs from the wild are read or refused with a reason", {
  reviews <- data.frame(outcome = "O", review = c("A", "B", "C"), effect = c(0.8, 0.9, 1.2),
    lower = c(0.7, 0.8, 1.0), upper = c(0.9, 1.0, 1.4), p = c("<0.001", "p = 0.04", "0.2"), i2 = c(0.2, 0.4, 0.5))
  expect_message(with_messages(u <- umbrella_review(reviews, "outcome", "review", "effect", "lower", "upper", p_value = "p")), "read as numbers")
  expect_equal(u$results$p.value, c(0.001, 0.04, 0.2))
  reviews$p[1] <- "NS"
  expect_error(umbrella_review(reviews, "outcome", "review", "effect", "lower", "upper", p_value = "p"), "could not be read as numbers: NS")
  expect_warning(umbrella_review(reviews, "outcome", "review", "effect", "lower", "upper", i2 = "i2"), "at most 1")
  membership <- data.frame(review = c("A", "A", "B"), study = c("S1", "S2", "S1"), inc = c("Yes", "yes", "No"))
  o <- study_overlap(membership, "review", "study", included = "inc")
  expect_identical(unname(o$matrix["S1", ]), c(TRUE, FALSE))
  membership$inc <- "Yes"
  expect_warning(study_overlap(membership, "review", "study", included = "inc"), "Every row of 'included' is TRUE")
  membership$inc <- c("Yes", "maybe", "No")
  expect_error(study_overlap(membership, "review", "study", included = "inc"), "found: maybe")
})

test_that("data frames with foreign subclasses survive row exclusion", {
  pag <- Pagliaro1992
  # meta 8.5-0 no longer ships Pagliaro1992 with the "pairwise" class; add a
  # foreign data-frame subclass explicitly so this regression test does not
  # depend on the installed meta version.
  class(pag) <- unique(c("pairwise", class(pag)))
  expect_true(inherits(pag, "pairwise"))
  pag$study <- paste(pag$id, pag$treat.exp)
  pag$selogOR[1] <- 0
  pag$logOR[2] <- NA
  expect_warning(expect_warning(
    fit <- meta_generic(pag, effect = "logOR", se = "selogOR", studylab = "study", backtransform = "exp"),
    "missing or non-finite"), "invalid uncertainty")
  expect_equal(fit$meta$k, nrow(pag) - 2L)
  expect_equal(nrow(fit$exclusion_log), 2L)
  expect_s3_class(fit$excluded_data, "data.frame")
})

test_that("meta-regression R-squared is reported rounded", {
  dat_bcg$ncon <- dat_bcg$cpos + dat_bcg$cneg
  fit <- meta_ratio(dat_bcg, "tpos", "npos", "cpos", "ncon", studylab = "author", duplicate_action = "make_unique")
  reg <- meta_reg(fit, dat_bcg, ~ ablat, studylab = "author")
  txt <- paste(capture.output(summary(reg)), collapse = " ")
  expect_match(txt, "R² analog = [0-9]+\\.[0-9]%")
  note <- gt::as_raw_html(table_meta_reg(reg))
  expect_match(note, "R\u00b2 analogue = [0-9]+\\.[0-9]%")
})

test_that("risk-of-bias shorthand 'some' is read as 'Some concerns'", {
  rob <- caffeine[, c("study", "D1", "D2", "rob")]
  v <- validate_rob(rob, studylab = "study", domains = c("D1", "D2", "rob"))
  expect_true(all(v$data$D1 %in% c("Low", "Some concerns", "High")))
  expect_equal(sum(v$data$D1 == "Some concerns"), sum(caffeine$D1 == "some"))
  rob$D2[2] <- ""
  expect_warning(v2 <- validate_rob(rob, studylab = "study", domains = c("D1", "D2", "rob")), "issing")
  expect_true(is.na(v2$data$D2[2]))
  rob$D1[1] <- "lowish"
  expect_error(validate_rob(rob, studylab = "study", domains = c("D1", "D2", "rob")), "Invalid ROB level\\(s\\): lowish. Allowed: Low, Some concerns, High")
})

test_that("subgroup forest headings carry the user's column name", {
  dat_bcg$ncon <- dat_bcg$cpos + dat_bcg$cneg
  fit <- meta_ratio(dat_bcg, "tpos", "npos", "cpos", "ncon", studylab = "author", subgroup = "alloc", duplicate_action = "make_unique")
  expect_identical(fit$meta$subgroup.name, "alloc")
  pr <- meta_prop(dat_bcg, "tpos", "npos", studylab = "author", subgroup = "alloc", duplicate_action = "make_unique")
  expect_identical(pr$meta$subgroup.name, "alloc")
  lc <- lungcancer; lc$era <- rep(c("a", "b"), length.out = nrow(lc))
  expect_identical(meta_rate(lc, "d.smokers", "py.smokers", studylab = "study", subgroup = "era")$meta$subgroup.name, "era")
  expect_null(meta_ratio(dat_bcg, "tpos", "npos", "cpos", "ncon", studylab = "author", duplicate_action = "make_unique")$meta$subgroup.name)
})

test_that("character subgroup values are trimmed before levels are formed", {
  dat_bcg$ncon <- dat_bcg$cpos + dat_bcg$cneg
  d <- dat_bcg; d$alloc[d$alloc == "random"] <- " random "
  fit <- meta_ratio(d, "tpos", "npos", "cpos", "ncon", studylab = "author", subgroup = "alloc", duplicate_action = "make_unique")
  expect_setequal(fit$meta.subgroup.summary$Subgroup, c("random", "alternate", "systematic"))
})

test_that("the stored limit meta-analysis prints with only metapropul loaded", {
  # metasens's print.limitmeta() calls meta's backtransf() unqualified and
  # relies on meta being attached. Under R CMD check the installed package is
  # loaded without attaching meta, which is exactly the condition under test.
  fit <- meta_ratio(dat_bcg, "tpos", "npos", "cpos", "cneg", studylab = "author",
    duplicate_action = "make_unique")
  pb <- NULL
  invisible(capture.output(pb <- suppressMessages(publication_bias(fit))))
  expect_s3_class(pb$limitmeta, "limitmeta")
  expect_identical(class(pb$limitmeta)[1L], "metapropul_limitmeta")
  expect_output(print(pb$limitmeta), "meta-analysis")
})

test_that("table functions return the gt object visibly inside knitr so Quarto renders it", {
  fit <- meta_ratio(dat_bcg, "tpos", "npos", "cpos", "cneg", studylab = "author",
    duplicate_action = "make_unique")
  old <- options(knitr.in.progress = TRUE); on.exit(options(old), add = TRUE)
  shown <- withVisible(table_meta(fit))
  expect_true(shown$visible)
  expect_s3_class(shown$value, "gt_tbl")
  expect_true(withVisible(table_influence(fit))$visible)
  expect_true(withVisible(table_cumulative_meta(fit))$visible)
  options(knitr.in.progress = NULL)
  # In a console the table is printed once and returned invisibly, as before.
  console <- withVisible(suppressMessages(capture.output(v <- table_meta(fit))))
  expect_s3_class(v, "gt_tbl")
})
