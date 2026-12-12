# Slow on CRAN (plots, gt tables and the reference cross-checks). To keep
# R CMD check on CRAN within its 10-minute limit this file is skipped there;
# it runs locally and on GitHub Actions.
testthat::skip_on_cran()

# Presentation fixes from the 4 Dec 2026 independent review of the rendered
# API document (see NEWS). None of these change an estimate.

test_that("subgroup prediction intervals are suppressed for k < 3", {
  est <- .fix_ratio_subgroup$meta.subgroup.summary
  small <- est$k < 3L
  if (any(small)) {
    expect_true(all(is.na(est$pred.lower[small])))
    expect_true(all(is.na(est$pred.upper[small])))
  }
  # Build a subgroup with exactly two studies and check it is blanked.
  dat <- metapropul::dat_bcg
  dat$ncon <- dat$cpos + dat$cneg
  dat$grp <- ifelse(seq_len(nrow(dat)) <= 2L, "tiny", "rest")
  fit <- meta_ratio(dat, event.e = "tpos", n.e = "npos", event.c = "cpos",
    n.c = "ncon", studylab = "author", measure = "OR", subgroup = "grp",
    duplicate_action = "make_unique")
  est <- fit$meta.subgroup.summary
  expect_identical(est$k[est$Subgroup == "tiny"], 2L)
  expect_true(is.na(est$pred.lower[est$Subgroup == "tiny"]))
  expect_true(is.na(est$pred.upper[est$Subgroup == "tiny"]))
  expect_false(is.na(est$Estimate[est$Subgroup == "tiny"]))
  out <- capture.output(summary(fit))
  flat <- gsub("\\s+", " ", paste(out, collapse = " "))   # notes are line-wrapped
  expect_match(flat, "at least three studies", fixed = TRUE)
  expect_false(any(grepl("NA to NA|NA - NA", out)))
})

test_that("summary() direction note matches the sign of the pooled ratio", {
  out <- capture.output(summary(.fix_ratio_events))
  dir_lines <- grep("Pooled OR [<>=] 1", out, value = TRUE)
  expect_length(dir_lines, 1L)
  # BCG trials: pooled OR well below 1 under either model.
  expect_match(dir_lines, "OR < 1", fixed = TRUE)
  expect_match(dir_lines, "lower odds", fixed = TRUE)
})

test_that("table_subgroups formats p-values and keeps full precision in data output", {
  raw <- table_subgroups(.fix_prop_subgroup, output = "data")$estimates
  expect_true(is.numeric(raw$p.value))
  shown <- table_subgroups(.fix_prop_subgroup)$`_data`
  expect_identical(names(shown), c("Subgroup", "k", "Estimate [95% CI]", "p", "Prediction interval",
    "Tau\u00b2 [95% CI]", "Q (df)", "Q p", "I\u00b2 (%)"))
  expect_true(is.character(shown$p))
  expect_false(any(shown$p %in% c("0", "0.000")))
  tiny <- which(raw$p.value < 0.001)
  if (length(tiny)) expect_true(all(grepl("^<", shown$p[tiny])))
  expect_true(all(grepl("^[0-9.]+% \\[(< )?[0-9.]+%, [0-9.]+%\\]$", shown$`Estimate [95% CI]`)))
  if (any(raw$Tau2.upper >= 100, na.rm = TRUE)) {
    expect_true(any(grepl("\u2265 100", shown[["Tau\u00b2 [95% CI]"]])))
  }
})

test_that("forest_cumulative() uses the same default colours as forest_meta()", {
  captured <- NULL
  testthat::local_mocked_bindings(.forest_draw = function(args) { captured <<- args; invisible(NULL) },
    .package = "metapropul")
  suppressMessages(forest_cumulative(.fix_ratio_events))
  expect_identical(captured$col.square, "blue")
  expect_identical(captured$col.diamond, "blue")
  expect_identical(captured$col.predict, "darkgreen")
  suppressMessages(forest_cumulative(.fix_ratio_events, colour = "black"))
  expect_identical(captured$col.square, "black")
  expect_identical(captured$col.diamond, "black")   # colour = sets squares and diamond
  suppressMessages(forest_cumulative(.fix_ratio_events, colour = "black", colour_diamond = "blue"))
  expect_identical(captured$col.diamond, "blue")
})

test_that("traffic-light plot shows the overall column as 'Overall'", {
  expect_identical(.rob_domain_labels(c("Randomisation", "overall", "OVERALL")),
    c("Randomisation", "Overall", "Overall"))
  rob <- data.frame(study = c("A", "B"), d1 = c("Low", "High"),
    d2 = c("Low", "Low"), overall = c("Low", "High"))
  p <- plot_rob(rob, "study", tool = "Custom", domains = c("d1", "d2", "overall"),
    levels = c("Low", "High"), has_overall = TRUE)
  built <- ggplot2::ggplot_build(p)
  x_labels <- built$layout$panel_params[[1]]$x$get_labels()
  expect_true("Overall" %in% x_labels)
  expect_false("overall" %in% x_labels)
})

test_that("umbrella plot axis names the measure and the log scale", {
  d <- data.frame(Measure = c("RR", "RR"))
  obj <- list(settings = list(effect_scale = "ratio"))
  expect_identical(.umbrella_axis_label(obj, d), "Reported RR (log scale)")
  obj$settings$effect_scale <- "difference"
  expect_identical(.umbrella_axis_label(obj, data.frame(Measure = c("MD", "SMD"))),
    "Reported meta-analysis estimate")
})

test_that("DOI plot axis uses the contour-funnel scale label", {
  expect_identical(.contour_xlab(.fix_ratio_events), "Log OR")
  expect_identical(.contour_xlab(.fix_prop), "Logit proportion")
  expect_no_error(suppressMessages(doi_plot(.fix_ratio_events)))
})

# ---- Mop-up review of the rendered API document (8 Dec 2026) -----------------

test_that("table numbers are formatted consistently and missing cells show a dash", {
  expect_identical(.fmt_est(c(1, 0.396, -7.53, NA, 0.00286, -0.001)), c("1.00", "0.40", "-7.53", NA, "< 0.01", "> -0.01"))
  expect_identical(.fmt_ci(0.62, 0.39, 1), "0.62 [0.39, 1.00]")
  expect_identical(.fmt_ci(72.5, 63.7, 79.9, digits = 1L, suffix = "%"), "72.5% [63.7%, 79.9%]")
  expect_true(is.na(.fmt_ci(NA, 1, 2)))
  tbl <- table_meta(.fix_ratio_events)$`_data`
  pooled <- tbl[tbl$Study == "Pooled", ]
  expect_identical(pooled$`Weight (%)`, 100)
  expect_match(pooled$Events, "^[0-9]+/[0-9]+ vs [0-9]+/[0-9]+$")
  expect_false(any(grepl("–", tbl$`Estimate [95% CI]`)))   # comma-separated limits
  expect_true(all(grepl("^-?[0-9]+\\.[0-9]{2} \\[", tbl$`Estimate [95% CI]`)))
  prop <- table_meta(.fix_prop)$`_data`
  expect_identical(prop$Events[prop$Study == "Pooled"], sum(.fix_prop$meta$event))
  html <- as.character(gt::as_raw_html(table_cumulative_meta(.fix_ratio_events)))
  expect_false(grepl(">NA<", html, fixed = TRUE))      # k = 1 heterogeneity cells are dashes
})

test_that("the publication-bias table reports the limit meta-analysis estimate and no NA cells", {
  pb <- suppressMessages(publication_bias(.fix_ratio_large))
  row <- pb$status[pb$status$Method == "LimitMeta", ]
  if (isTRUE(row$Available)) {
    expect_false(is.na(row$AdjustedEstimate))
    expect_identical(row$DisplayScale, "ratio")
    expect_equal(row$AdjustedEstimate, exp(pb$limitmeta$TE.adjust))
  }
  html <- as.character(gt::as_raw_html(table_publication_bias(pb)))
  expect_false(grepl(">NA<", html, fixed = TRUE))
  expect_match(html, "imputed")
  # All methods available: no Available/Reason columns; the scale sits in the heading.
  expect_false(grepl("Reason", html, fixed = TRUE))
  expect_match(html, "Adjusted OR \\[95% CI\\]")
  small <- suppressMessages(publication_bias(meta_prop(metapropul::dat_bcg[1:6, ], tpos, npos, studylab = author)))
  html2 <- as.character(gt::as_raw_html(table_publication_bias(small)))
  expect_match(html2, "Reason")
})

test_that("duplicate study labels are made unique as 'label (2)'", {
  expect_identical(.make_labels_unique(c("A", "B", "A", "A")), c("A", "B", "A (2)", "A (3)"))
  expect_identical(.make_labels_unique(c("A", "A (2)", "A")), c("A", "A (2)", "A (2) #1"))
  fit <- meta_prop(metapropul::dat_bcg, "tpos", "npos", "author", duplicate_action = "make_unique")
  expect_true("Rosenthal et al (2)" %in% fit$table$Study)
  expect_false(any(grepl("\\.1$", fit$table$Study)))
})

test_that("summary() states the continuity correction and double-zero exclusions", {
  dat <- metapropul::dat_bcg; dat$ncon <- dat$cpos + dat$cneg
  dz <- dat; dz$tpos[2] <- 0
  out <- gsub("\\s+", " ", paste(capture.output(summary(suppressWarnings(
    meta_ratio(dz, event.e = "tpos", n.e = "npos", event.c = "cpos", n.c = "ncon",
      studylab = "author", duplicate_action = "make_unique")))), collapse = " "))
  expect_match(out, "1 study has zero events in one arm", fixed = TRUE)
  expect_match(out, "continuity correction of 0.5", fixed = TRUE)
  dz2 <- dat; dz2$tpos[2] <- 0; dz2$cpos[2] <- 0
  out2 <- gsub("\\s+", " ", paste(capture.output(summary(suppressWarnings(
    meta_ratio(dz2, event.e = "tpos", n.e = "npos", event.c = "cpos", n.c = "ncon",
      studylab = "author", duplicate_action = "make_unique")))), collapse = " "))
  expect_match(out2, "zero events in both arms", fixed = TRUE)
  expect_match(out2, "k = 12 of 13", fixed = TRUE)
})

test_that("subgroup lines show the number of studies and meta-regression terms are readable", {
  out <- capture.output(summary(.fix_ratio_subgroup))
  expect_true(any(grepl("\\(k = [0-9]+\\): ", out)))
  reg <- suppressWarnings(meta_reg(.fix_ratio_events, metapropul::dat_bcg, ~ alloc, studylab = "author"))
  shown <- table_meta_reg(reg)$`_data`
  expect_true("Intercept" %in% shown$Term)
  expect_true(any(grepl("^alloc: ", shown$Term)))
  expect_false(any(shown$`p-value` == "0.000", na.rm = TRUE))
})

test_that("summary() keeps the alerts that matter and drops interpretation boilerplate", {
  dat <- metapropul::dat_bcg; dat$ncon <- dat$cpos + dat$cneg
  dmiss <- dat; dmiss$tpos[1] <- NA
  out <- gsub("\\s+", " ", paste(capture.output(summary(suppressWarnings(
    meta_ratio(dmiss, event.e = "tpos", n.e = "npos", event.c = "cpos", n.c = "ncon",
      studylab = "author", duplicate_action = "make_unique")))), collapse = " "))
  expect_match(out, "ALERT: 1 row excluded before pooling", fixed = TRUE)
  expect_match(out, "ALERT: duplicate study labels made unique by adding (2), (3), ...: Rosenthal et al, Comstock et al", fixed = TRUE)
  expect_false(grepl("should not be used alone|Decisions to pool|does not prove the subgroups", out))
  few <- gsub("\\s+", " ", paste(capture.output(summary(suppressWarnings(
    meta_ratio(dat[1:3, ], event.e = "tpos", n.e = "npos", event.c = "cpos", n.c = "ncon",
      studylab = "author")))), collapse = " "))
  expect_match(few, "ALERT: only 3 studies", fixed = TRUE)
  sub_out <- gsub("\\s+", " ", paste(capture.output(summary(.fix_ratio_subgroup)), collapse = " "))
  expect_match(sub_out, "Caution: Knapp-Hartung inference in subgroup", fixed = TRUE)
  expect_match(sub_out, "not reported for subgroups with fewer", fixed = TRUE)
})

test_that(".forest_rob() starts a new page and custom colours may be unnamed or given with the generic tool", {
  expect_true(isTRUE(formals(.forest_rob)$new))
  tpl <- .get_rob_template("GENERIC", domains = c("d1", "overall"),
    levels = c("Low", "High"), colours = c("#2e7d32", "#c62828"))
  expect_identical(tpl$tool, "Custom")
  expect_identical(unname(tpl$colours), c("#2e7d32", "#c62828"))
  expect_identical(names(tpl$colours), c("Low", "High"))
  tpl2 <- .get_rob_template("GENERIC", domains = c("d1", "overall"), colours = c("grey20", "grey50", "grey80"))
  expect_identical(tpl2$levels, c("Low", "Some concerns", "High"))
  expect_error(.get_rob_template("Custom", domains = "d1", levels = c("A", "B"), colours = c("#2e7d32")), "named")
})

# ---- Minimal API (9 Dec 2026) -----------------------------------------------

test_that("risk-of-bias tables are understood without naming their parts", {
  fit <- meta_prop(metapropul::dat_bcg, tpos, npos, studylab = author, duplicate_action = "make_unique")
  rob <- appraisal_template(fit)                         # RoB 2, one row per fitted study
  expect_identical(nrow(rob), 13L); expect_identical(rob$Study, fit$table$Study)
  set.seed(3)
  rob[-1] <- lapply(rob[-1], function(x) sample(c("Low", "Some concerns", "High"), length(x), TRUE))
  g <- .rob_guess(rob)
  expect_identical(g$studylab, "Study"); expect_identical(g$domains, setdiff(names(rob), "Study"))
  expect_identical(g$tool, "GENERIC")
  expect_s3_class(plot_rob(rob), "ggplot")
  expect_s3_class(plot_rob_summary(rob), "ggplot")
  expect_identical(validate_rob(rob)$domains, setdiff(names(rob), "Study"))
  # A ROBINS-I vocabulary is recognised as its own scale.
  robins <- data.frame(trial = c("A", "B"), confounding = c("Low", "Serious"),
    selection = c("Moderate", "Critical"), overall = c("Moderate", "Critical"))
  g2 <- .rob_guess(robins)
  expect_identical(g2$tool, "Custom"); expect_identical(g2$levels, .rob_known_scales$robins)
  expect_s3_class(plot_rob(robins), "ggplot")
  # The study column is recognised from the fit's labels even with an odd name.
  odd <- rob; names(odd)[1] <- "x"
  expect_identical(.rob_guess(odd, fit = fit)$studylab, "x")
  expect_error(.rob_guess(data.frame(a = 1:3, b = 4:6)), "study column")
})

test_that("forest_meta(fit, rob = ) draws the coloured cells and takes the flat arguments", {
  skip_if_not(.meta_can_forest_rob(3L))
  fit <- meta_prop(metapropul::dat_bcg, tpos, npos, studylab = author, duplicate_action = "make_unique")
  rob <- appraisal_template(fit)
  set.seed(4)
  rob[-1] <- lapply(rob[-1], function(x) sample(c("Low", "Some concerns", "High"), length(x), TRUE))
  rob <- rob[, 1:4]
  captured <- NULL
  testthat::local_mocked_bindings(.forest_draw = function(args) { captured <<- args; invisible(NULL) },
    .package = "metapropul")
  suppressMessages(forest_meta(fit, rob = rob, study = "Trial", weight = FALSE, footer = "RoB 2."))
  expect_true(inherits(captured$x, "meta"))
  expect_identical(captured$leftlabs[[1L]], "Trial"); expect_false(captured$print.w)
  # Without a footer (the common call) the NULL must not reach forest_meta() twice.
  captured <- NULL
  suppressMessages(forest_meta(fit, rob = rob))
  expect_true(inherits(captured$x, "meta"))
})

test_that("meta_reg() finds the study-label column from the fit and publication_bias() takes funnel =", {
  dat <- metapropul::dat_bcg; dat$ncon <- dat$cpos + dat$cneg
  fit <- meta_ratio(dat, tpos, npos, cpos, ncon, studylab = author, duplicate_action = "make_unique")
  expect_identical(fit$settings$studylab, "author")
  reg <- suppressWarnings(meta_reg(fit, dat, ~ ablat))
  expect_identical(reg$meta$k, 13L)
  expect_error(meta_reg(fit, dat[, c("tpos", "ablat")], ~ ablat), "author")
  pb <- suppressMessages(publication_bias(fit, funnel = "contour"))
  expect_s3_class(pb, "publication_bias_result")
  expect_identical(names(formals(publication_bias))[2], "funnel")
})
