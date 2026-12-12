# Slow on CRAN (plots, gt tables and the reference cross-checks). To keep
# R CMD check on CRAN within its 10-minute limit this file is skipped there;
# it runs locally and on GitHub Actions.
testthat::skip_on_cran()

# ── plot_heterogeneity ────────────────────────────────────────────────────────

test_that("plot_heterogeneity: I2 stat runs for meta_prop and returns TRUE invisibly", {
  res <- withVisible(plot_heterogeneity(.fix_prop))
  expect_true(isTRUE(res$value))
})

test_that("plot_heterogeneity: I2 stat runs for meta_ratio", {
  res <- withVisible(plot_heterogeneity(.fix_ratio_events, stat = "I2"))
  expect_true(isTRUE(res$value))
})

test_that("plot_heterogeneity: I2 stat runs for meta_mean", {
  res <- withVisible(plot_heterogeneity(.fix_mean, stat = "I2"))
  expect_true(isTRUE(res$value))
})

test_that("plot_heterogeneity: tau2 stat runs", {
  res <- withVisible(plot_heterogeneity(.fix_prop, stat = "tau2"))
  expect_true(isTRUE(res$value))
})

test_that("plot_heterogeneity: saves pdf", {
  tmp <- tempfile(fileext = ".pdf")
  expect_message(with_messages(plot_heterogeneity(.fix_prop, save_as = "pdf", filename = tmp)),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("plot_heterogeneity: saves png", {
  tmp <- tempfile(fileext = ".png")
  expect_message(with_messages(plot_heterogeneity(.fix_prop, save_as = "png", filename = tmp)),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("plot_heterogeneity: saves tiff", {
  tmp <- tempfile(fileext = ".tiff")
  expect_message(with_messages(plot_heterogeneity(.fix_prop, save_as = "tiff", filename = tmp)),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("plot_heterogeneity: custom title accepted", {
  expect_true(isTRUE(plot_heterogeneity(.fix_prop, title = "My Het Plot")))
})

test_that("plot_heterogeneity: accepts label angle and landscape orientation", {
  expect_true(plot_heterogeneity(.fix_prop, x_angle = 45,
    orientation = "landscape"))
})

test_that("plot_heterogeneity: error for wrong class", {
  expect_error(plot_heterogeneity(list()), "Only supports")
})

test_that("plot_heterogeneity: custom height respected", {
  tmp <- tempfile(fileext = ".pdf")
  expect_message(with_messages(plot_heterogeneity(.fix_prop, save_as = "pdf", filename = tmp, height = 6)),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

# ── plot_baujat ───────────────────────────────────────────────────────────────

test_that("plot_baujat: runs for meta_prop and returns data frame", {
  result <- plot_baujat(.fix_prop)
  expect_true(is.data.frame(result))
  expect_true(all(c("studlab", "het_contribution", "influence") %in% names(result)))
  expect_equal(nrow(result), 13L)
})

test_that("plot_baujat: runs for meta_ratio", {
  result <- plot_baujat(.fix_ratio_events)
  expect_true(is.data.frame(result))
})

test_that("plot_baujat agrees with meta reference statistics", {
  # meta::baujat() always draws; keep its plot off the test device.
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  got <- plot_baujat(.fix_ratio_events)
  ref <- meta::baujat(.fix_ratio_events$meta, pooled = "random")
  expect_equal(got$het_contribution, ref$x, tolerance = 1e-12)
  expect_equal(got$influence, ref$y, tolerance = 1e-12)
  expect_equal(attr(got, "pooled"), "random")

  got_fixed <- plot_baujat(.fix_ratio_fixed, pooled = "auto")
  ref_fixed <- meta::baujat(.fix_ratio_fixed$meta, pooled = "common")
  expect_equal(got_fixed$het_contribution, ref_fixed$x, tolerance = 1e-12)
  expect_equal(got_fixed$influence, ref_fixed$y, tolerance = 1e-12)
})

test_that("plot_baujat: runs for meta_mean", {
  result <- plot_baujat(.fix_mean)
  expect_true(is.data.frame(result))
})

test_that("plot_baujat: saves pdf", {
  tmp <- tempfile(fileext = ".pdf")
  expect_message(with_messages(plot_baujat(.fix_prop, save_as = "pdf", filename = tmp)),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("plot_baujat: saves tiff", {
  tmp <- tempfile(fileext = ".tiff")
  expect_message(with_messages(plot_baujat(.fix_prop, save_as = "tiff", filename = tmp)),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("plot_baujat: custom title accepted", {
  result <- plot_baujat(.fix_prop, title = "Baujat Custom")
  expect_true(is.data.frame(result))
})

test_that("plot_baujat: high label_threshold does not change returned row count", {
  d_high <- plot_baujat(.fix_prop, label_threshold = 10)
  d_low <- plot_baujat(.fix_prop, label_threshold = 0.1)
  expect_equal(nrow(d_high), nrow(d_low))
})

test_that("plot_baujat: error for wrong class", {
  expect_error(plot_baujat(list()), "Only supports")
})

# ── publication_bias ──────────────────────────────────────────────────────────

test_that("validate_rob checks templates without plotting", {
  rob <- data.frame(study = c("A", "B"), D1 = c("Low", "High"),
    D2 = c("Some concerns", "Low"))
  result <- validate_rob(rob, "study", tool = "Custom",
    domains = c("D1", "D2"), levels = c("Low", "Some concerns", "High"))
  expect_s3_class(result, "rob_validation")
  expect_true(result$valid)
  expect_equal(sum(result$frequencies$Studies), 4L)
  expect_equal(nrow(result$missing_judgements), 0L)
})

test_that("ROB validation canonicalises levels and audits missing cells", {
  rob <- data.frame(study = c(" A ", "B"), D1 = c(" low ", NA),
    D2 = c("HIGH", "some concerns"))
  expect_warning(result <- validate_rob(rob, "study", tool = "Custom",
    domains = c("D1", "D2"), levels = c("Low", "Some concerns", "High")),
    "missing ROB")
  expect_equal(result$data$study, c("A", "B"))
  expect_equal(result$data$D1[1], "Low")
  expect_equal(nrow(result$missing_judgements), 1L)
  expect_error(validate_rob(rob, "study", tool = "Custom",
    domains = c("D1", "D2"), levels = c("Low", "Some concerns", "High"),
    missing_action = "error"), "missing ROB")
  duplicated <- rbind(rob, rob[1, ])
  expect_error(validate_rob(duplicated, "study", tool = "Custom",
    domains = c("D1", "D2"), levels = c("Low", "Some concerns", "High")),
    "duplicate study labels")
})

test_that("publication_bias: numerical tests run for meta_prop with PLOGIT", {
  result <- publication_bias(.fix_prop)
  expect_true(is.list(result))
  expect_true(any(c("egger", "begg", "trimfill") %in% names(result)))
  expect_s3_class(table_publication_bias(result), "gt_tbl")
  expect_true(is.data.frame(table_publication_bias(result, output = "data")))
})

test_that("publication_bias: unavailable test statistics are reported safely", {
  expect_no_error(publication_bias(.fix_prop_subgroup))
})

test_that("publication_bias: works for meta_ratio", {
  result <- publication_bias(.fix_ratio_large)
  expect_true(is.list(result))
  direct_egger <- meta::metabias(.fix_ratio_large$meta,
    method.bias = "linreg", k.min = 10)
  direct_begg <- meta::metabias(.fix_ratio_large$meta,
    method.bias = "rank", k.min = 10)
  expect_equal(as.numeric(result$egger$statistic),
    as.numeric(direct_egger$statistic), tolerance = 1e-12)
  expect_equal(as.numeric(result$begg$statistic),
    as.numeric(direct_begg$statistic), tolerance = 1e-12)
  expect_equal(result$settings$min_studies, 10L)
})

test_that("publication_bias reports trim-and-fill on the selected model scale", {
  fixed <- publication_bias(.fix_ratio_fixed)
  expect_equal(fixed$adjusted$Model, "common")
  expect_equal(fixed$adjusted$Estimate,
    exp(fixed$trimfill$TE.common), tolerance = 1e-12)
  expect_equal(fixed$adjusted$lower,
    exp(fixed$trimfill$lower.common), tolerance = 1e-12)
  expect_error(publication_bias(.fix_ratio_large, min_studies = 2),
    "at least 3")
})

test_that("publication_bias: works for meta_mean with large k", {
  big_mean <- do.call(rbind, replicate(3, dat_normand1999, simplify = FALSE))
  big_mean$source <- paste0("Study_", seq_len(nrow(big_mean)))

  r_big <- meta_mean(
    big_mean,
    mean.e = "m1i", sd.e = "sd1i", n.e = "n1i",
    mean.c = "m2i", sd.c = "sd2i", n.c = "n2i",
    studylab = "source"
  )

  result <- publication_bias(r_big)
  expect_true(is.list(result))
})

test_that("publication_bias: rejects meta_prop with PFT", {
  expect_error(
    publication_bias(.fix_prop_pft),
    "only when sm = 'PLOGIT'"
  )
})

test_that("publication_bias: k < 10 returns availability status", {
  small <- dat_bcg[1:9, ]
  r_small <- meta_prop(small, event = "tpos", n = "npos", studylab = "author")

  expect_message(with_messages(result <- publication_bias(r_small)),
    "k < 10"
  )
  expect_s3_class(result, "publication_bias_result")
  expect_true(is.data.frame(result$status))
  expect_false(any(result$status$Available))
  expect_true(all(grepl("fewer than 10", result$status$Reason)))
})

test_that("publication_bias: k < 10 still permits a descriptive funnel", {
  small <- dat_bcg[1:9, ]
  fit <- suppressWarnings(meta_prop(small, "tpos", "npos", "author",
    duplicate_action = "make_unique"))
  path <- tempfile(fileext = ".pdf")
  expect_message(with_messages(publication_bias(fit, funnel = "original",
    save_as = "pdf", filename = path)), "saved")
  expect_true(file.exists(path))
})

test_that("publication_bias: original funnel plot saved to pdf", {
  tmp <- tempfile(fileext = ".pdf")
  expect_message(with_messages(
    publication_bias(
      .fix_ratio_large,
      funnel = "original",
      save_as = "pdf",
      filename = tmp
    )),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("publication_bias: trimfill plot runs", {
  tmp <- tempfile(fileext = ".pdf")
  expect_message(with_messages(
    publication_bias(
      .fix_ratio_large,
      funnel = "trimfill",
      save_as = "pdf",
      filename = tmp
    )),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("publication_bias: contour plot runs", {
  tmp <- tempfile(fileext = ".pdf")
  expect_message(with_messages(
    publication_bias(
      .fix_ratio_large,
      funnel = "contour",
      save_as = "pdf",
      filename = tmp
    )),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("publication_bias: multi-method grid runs", {
  tmp <- tempfile(fileext = ".pdf")
  expect_message(with_messages(
    publication_bias(
      .fix_ratio_large,
      funnel = c("original", "trimfill"),
      save_as = "pdf",
      filename = tmp
    )),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("publication_bias: title with multi-panel accepted", {
  tmp <- tempfile(fileext = ".pdf")
  expect_message(with_messages(
    publication_bias(
      .fix_ratio_large,
      funnel = c("original", "trimfill"),
      title = "Bias Assessment",
      save_as = "pdf",
      filename = tmp
    )),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("publication_bias: tiff save works", {
  tmp <- tempfile(fileext = ".tiff")
  expect_message(with_messages(
    publication_bias(
      .fix_ratio_large,
      funnel = "original",
      save_as = "tiff",
      filename = tmp
    )),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("publication_bias: prop note about logit scale is printed", {
  expect_message(with_messages(publication_bias(.fix_prop)), "logit")
})

# ── bubble_plot ───────────────────────────────────────────────────────────────

test_that("bubble_plot: runs for continuous moderator", {
  res <- withVisible(bubble_plot(.fix_reg_prop))
  expect_true(isTRUE(res$value))
})

test_that("bubble_plot: saves pdf", {
  tmp <- tempfile(fileext = ".pdf")
  expect_message(with_messages(bubble_plot(.fix_reg_prop, save_as = "pdf", filename = tmp)),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("bubble_plot: saves tiff", {
  tmp <- tempfile(fileext = ".tiff")
  expect_message(with_messages(bubble_plot(.fix_reg_prop, save_as = "tiff", filename = tmp)),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("bubble_plot: custom title accepted", {
  res <- withVisible(bubble_plot(.fix_reg_prop, title = "Bubble Title"))
  expect_true(isTRUE(res$value))
})

test_that("bubble_plot: categorical moderator grid layout works", {
  r_cat <- meta_reg(
    meta_object = .fix_prop,
    data = dat_bcg,
    moderators = ~alloc,
    studylab = "author",
    min_studies_per_parameter = 5
  )

  tmp <- tempfile(fileext = ".pdf")
  expect_message(with_messages(bubble_plot(r_cat, moderator = "alloc", save_as = "pdf", filename = tmp)),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("bubble_plot: errors when multiple predictors and no moderator arg", {
  r_multi <- meta_reg(
    meta_object = .fix_prop,
    data = dat_bcg,
    moderators = ~ ablat + year,
    studylab = "author",
    min_studies_per_parameter = 5
  )

  expect_error(bubble_plot(r_multi), "Specify the 'moderator' argument")
})

test_that("bubble_plot: error for wrong class", {
  expect_error(bubble_plot(list()), "meta_reg")
})

# ── doi_plot ──────────────────────────────────────────────────────────────────

test_that("doi_plot: runs for small k (< 10)", {
  small_prop <- meta_prop(
    dat_bcg[1:9, ],
    event = "tpos",
    n = "npos",
    studylab = "author"
  )

  res <- withVisible(doi_plot(small_prop))
  expect_true(isTRUE(res$value) || is.data.frame(res$value) || is.list(res$value) || is.null(res$value))
})

test_that("doi_plot: also returns an LFK result when k >= 10", {
  result <- doi_plot(.fix_prop)
  expect_s3_class(result, "lfkindex")
  direct <- metasens::lfkindex(.fix_prop$meta$TE, .fix_prop$meta$seTE)
  expect_equal(result$lfkindex, direct$lfkindex, tolerance = 1e-12)
})

test_that("doi_plot: saves pdf for small k", {
  small_prop <- meta_prop(
    dat_bcg[1:9, ],
    event = "tpos",
    n = "npos",
    studylab = "author"
  )

  tmp <- tempfile(fileext = ".pdf")
  expect_message(with_messages(doi_plot(small_prop, save_as = "pdf", filename = tmp)),
    "saved to"
  )
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("doi_plot: custom title accepted", {
  small_prop <- meta_prop(
    dat_bcg[1:9, ],
    event = "tpos",
    n = "npos",
    studylab = "author"
  )

  res <- withVisible(doi_plot(small_prop, title = "DOI Custom"))
  expect_true(isTRUE(res$value) || is.data.frame(res$value) || is.list(res$value) || is.null(res$value))
})

test_that("doi_plot: error for wrong class", {
  expect_error(doi_plot(list()), "Only supports")
})

# ── risk-of-bias plots ────────────────────────────────────────────────────────

test_that("custom ROB plots use semantic colours by default", {
  rob <- data.frame(
    study = c("A", "B", "C"),
    d1 = c("low", "some", "high"),
    overall = c("low", "some", "high")
  )
  traffic <- plot_rob(rob, "study", tool = "Custom",
    domains = c("d1", "overall"), levels = c("low", "some", "high"))
  summary_plot <- plot_rob_summary(rob, "study", tool = "Custom",
    domains = c("d1", "overall"), levels = c("low", "some", "high"))
  expected <- c("#02C100", "#E2B007", "#BF0000")
  expect_setequal(unique(ggplot2::ggplot_build(traffic)$data[[1]]$fill), expected)
  expect_setequal(unique(ggplot2::ggplot_build(summary_plot)$data[[1]]$fill), expected)
})

test_that("ROB plots show missing judgements explicitly and control denominators", {
  rob <- data.frame(study = c("A", "B", "C"),
    d1 = c("Low", "High", NA), d2 = c("Low", "Low", "High"))
  traffic <- suppressWarnings(plot_rob(rob, "study", tool = "Custom",
    domains = c("d1", "d2"), levels = c("Low", "High")))
  expect_true("#D9D9D9" %in% unique(ggplot2::ggplot_build(traffic)$data[[1]]$fill))
  summary_all <- suppressWarnings(plot_rob_summary(rob, "study", tool = "Custom",
    domains = c("d1", "d2"), levels = c("Low", "High"),
    missing_denominator = "all"))
  summary_assessed <- suppressWarnings(plot_rob_summary(rob, "study", tool = "Custom",
    domains = c("d1", "d2"), levels = c("Low", "High"),
    missing_denominator = "assessed"))
  expect_true("Missing" %in% as.character(summary_all$data$Judgement))
  expect_false("Missing" %in% as.character(summary_assessed$data$Judgement))
  expect_null(traffic$labels$title)
  expect_equal(plot_rob(rob, "study", tool = "Custom",
    domains = c("d1", "d2"), levels = c("Low", "High"),
    missing_action = "allow", title = "Requested")$labels$title, "Requested")
})

test_that("forest_meta(rob = ) aligns ROB domains with fitted study labels", {
  fit <- suppressWarnings(meta_prop(dat_bcg, "tpos", "npos", "author"))
  labels <- fit$meta$studlab
  rob <- data.frame(
    study = rev(labels),
    domain_1 = rep(c("Low", "High"), length.out = length(labels)),
    domain_2 = rep(c("Some concerns", "Low"), length.out = length(labels)),
    overall = rep(c("Low", "High"), length.out = length(labels))
  )
  file <- tempfile(fileext = ".pdf")

  expect_invisible(.forest_rob(
    fit, rob, "study", tool = "Custom",
    domains = c("domain_1", "domain_2", "overall"),
    levels = c("Low", "Some concerns", "High"),
    domain_labels = c(
      domain_1 = "Bias arising from the first domain",
      domain_2 = "Bias arising from the second domain"
    ),
    save_as = "pdf", filename = file, width = 14, height = 10
  ))
  expect_gt(file.info(file)$size, 1000)

  expect_error(.forest_rob(
    fit, rob[-1, ], "study", tool = "Custom",
    domains = c("domain_1", "domain_2", "overall"),
    levels = c("Low", "Some concerns", "High")
  ), "missing fitted study")

  duplicated <- rbind(rob, rob[1, ])
  expect_error(.forest_rob(
    fit, duplicated, "study", tool = "Custom",
    domains = c("domain_1", "domain_2", "overall"),
    levels = c("Low", "Some concerns", "High")
  ), "duplicate study labels")

  expect_error(.forest_rob(
    fit, rob, "study", tool = "Custom",
    domains = c("domain_1", "domain_2", "overall"),
    levels = c("Low", "Some concerns", "High"),
    domain_labels = c("Unlabelled description")
  ), "one label per domain")
})

test_that(".forest_rob() names the tool in the heading and keys the domains on one line", {
  fit <- meta_prop(metapropul::dat_bcg, tpos, npos, studylab = author, duplicate_action = "make_unique")
  rob <- appraisal_template(fit)
  rob[-1] <- lapply(rob[-1], function(x) rep("Low", length(x)))
  rob <- rob[, 1:4]
  captured <- NULL; footer_drawn <- NULL
  testthat::local_mocked_bindings(.forest_draw = function(args) { captured <<- args; invisible(NULL) },
    .forest_add_footer = function(footer, ...) { footer_drawn <<- footer }, .package = "metapropul")
  suppressMessages(forest_meta(fit, rob = rob, footer = "BCG trials."))
  expect_identical(captured$rob.text, "RoB 2")
  expect_false(captured$rob.legend)
  expect_identical(footer_drawn, "BCG trials.")
  expect_identical(captured$text.addline1, "RoB 2 domains: A Randomization process; B Deviations from intended interventions; C Missing outcome data.")
  expect_identical(captured$text.addline2, "+ low   \u2212 high   ? some concerns")
  custom <- data.frame(study = rob[[1]], d1 = "Low", d2 = "High", overall = "Low")
  suppressMessages(.forest_rob(fit, custom, tool = "Custom", domains = c("d1", "d2", "overall"),
    levels = c("Low", "High"), domain_labels = c(d1 = "Blinding", d2 = "Attrition")))
  expect_identical(captured$rob.text, "Risk of bias")
  expect_identical(captured$text.addline1, "Risk of bias domains: A Blinding; B Attrition; O Overall.")
  expect_identical(metapropul:::.rob_tool_label("Custom"), NULL)
  # RoB 2 words in a plain table: the tool is named and D1, D2, D3 become its domains.
  demo <- data.frame(study = rob[[1]], D1 = "Low", D2 = "Some concerns", D3 = "High", overall = "Low")
  suppressMessages(forest_meta(fit, rob = demo))
  expect_identical(captured$rob.text, "RoB 2")
  expect_match(captured$text.addline1, "^RoB 2 domains: A Randomization process; B Deviations from intended interventions; C Missing outcome data; O Overall\\.$")
})

test_that("appraisal figures name the tool and spell the domains out in the caption", {
  fit <- meta_prop(metapropul::dat_bcg, tpos, npos, studylab = author, duplicate_action = "make_unique")
  rob <- appraisal_template(fit)
  rob[-1] <- lapply(rob[-1], function(x) rep(c("Low", "Some concerns"), length.out = length(x)))
  template <- metapropul:::.get_rob_template("ROB2", NULL, NULL, NULL, TRUE)
  fig <- metapropul:::.rob_figure_labels(names(rob)[-1], template)
  expect_identical(unname(fig$axis), c("D1", "D2", "D3", "D4", "D5", "Overall"))
  expect_match(fig$caption, "^RoB 2 domains: D1 Randomization process; D2 Deviations from intended interventions")
  p <- plot_rob(rob)
  expect_match(p$labels$caption, "^RoB 2 domains")
  expect_null(plot_rob(rob, caption = FALSE)$labels$caption)
  s <- plot_rob_summary(rob)
  expect_match(s$labels$caption, "D5 Selection of the reported result")
  # Short custom names stay on the axis; a custom tool has no tool line.
  custom <- data.frame(study = rob[[1]], Blinding = "Low", Attrition = "High", overall = "Low")
  fig2 <- metapropul:::.rob_figure_labels(c("Blinding", "Attrition", "overall"),
    metapropul:::.get_rob_template("Custom", c("Blinding", "Attrition", "overall"), c("Low", "High"), NULL, TRUE))
  expect_identical(unname(fig2$axis), c("Blinding", "Attrition", "Overall"))
  expect_null(fig2$caption)
  fig3 <- metapropul:::.rob_figure_labels(c("d1", "d2"), template, domain_labels = c("Bias from the randomisation process", "Attrition"))
  expect_identical(unname(fig3$axis), c("D1", "D2"))
  expect_match(fig3$caption, "D1 Bias from the randomisation process; D2 Attrition")
})

test_that("checklist tools (proportion studies) get appraisal headings, symbols and a key that overflows safely", {
  prop <- meta_prop(metapropul::dat_bcg, tpos, npos, studylab = author, duplicate_action = "make_unique")
  jbi <- appraisal_template(prop, tool = "JBI_PREVALENCE")
  expect_identical(names(jbi)[-1], paste0("Q", 1:9))
  jbi[-1] <- lapply(jbi[-1], function(x) rep(c("Yes", "No", "Unclear"), length.out = length(x)))
  expect_identical(metapropul:::.rob_symbols(c("Yes", "No", "Unclear", "Not applicable")), c("+", "-", "?", "?"))
  expect_identical(metapropul:::.rob_symbols(c("High", "Moderate", "Low", "Critically low"), "AMSTAR-2"), c("+", "?", "-", "-"))
  expect_identical(metapropul:::.rob_symbols(c("Low", "Moderate", "Serious", "Critical", "No information")), c("+", "?", "-", "-", "?"))
  captured <- NULL; footer_drawn <- NULL
  testthat::local_mocked_bindings(.forest_draw = function(args) { captured <<- args; invisible(NULL) },
    .forest_add_footer = function(footer, ...) { footer_drawn <<- footer }, .package = "metapropul")
  suppressMessages(forest_meta(prop, rob = jbi, tool = "JBI_PREVALENCE"))
  expect_identical(captured$rob.text, "JBI (prevalence)")
  expect_identical(captured$text.addline1, "JBI prevalence checklist: columns A\u2013I are items Q1\u2013Q9.")
  expect_identical(captured$text.addline2, "+ yes   \u2212 no   ? unclear, not applicable")
  expect_null(footer_drawn)
  # Long wording overflows into the footer and the page grows for it.
  suppressMessages(forest_meta(prop, rob = jbi, tool = "JBI_PREVALENCE",
    domain_labels = paste("Question", 1:9, "of the prevalence checklist, worded in full")))
  expect_match(captured$text.addline1, "^JBI \\(prevalence\\) domains: A Question 1")
  expect_true(!is.null(footer_drawn))
  expect_match(footer_drawn, "I Question 9")
  expect_null(getOption("metapropul.forest_extra_height"))  # restored after drawing
  # traffic lights for the same table
  p <- plot_rob(jbi, tool = "JBI_PREVALENCE")
  expect_identical(p$labels$caption, "JBI prevalence checklist: items Q1\u2013Q9.")
  expect_identical(unname(metapropul:::.rob_figure_labels(paste0("Q", 1:9),
    metapropul:::.get_rob_template("JBI_PREVALENCE", NULL, NULL, NULL, FALSE))$axis), paste0("Q", 1:9))
})
