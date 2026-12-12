# The app's tests are long-running and need 'shiny'. To keep R CMD check on
# CRAN within its 10-minute limit they are skipped there; they run locally
# and on GitHub Actions.
testthat::skip_on_cran()

# Milestone M4: the D3 Assess stage (small-study effects, heterogeneity plot,
# risk of bias). Equivalence with the legacy interface and the evidence-aware
# dependency graph are tested with the real engine.

`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x
deps <- metapropul:::.mp_assess_dependencies()
structures <- metapropul:::.mp_structures

# The retired first-generation interface is kept as a test fixture only: it is
# the oracle for the engine-call equivalence tests below.
legacy_app_file <- function() testthat::test_path("fixtures", "legacy-app.R")
app_file <- function() {
  f <- system.file("shiny", "metapropul", "app.R", package = "metapropul")
  if (!nzchar(f)) f <- testthat::test_path("..", "..", "inst", "shiny", "metapropul", "app.R")
  f
}
source_app <- function(file) { env <- new.env(parent = globalenv()); sys.source(file, envir = env); env }

host <- function(input, output, session) {
  records <- shiny::reactiveValues(list = list())
  session$userData$goto_stage <- function(stage) NULL
  data <- metapropul:::.mp_data_server("meta_data", structures = structures("meta"),
    examples = metapropul:::.mp_examples(), symbol = "my_data", row_noun = "rows")
  analyse <- metapropul:::.mp_analyse_server("meta_analyse", data = data, records = records, symbol = "my_data")
  explore <- metapropul:::.mp_explore_server("meta_explore", records = records, symbol = "my_data")
  assess <- metapropul:::.mp_assess_server("meta_assess", records = records, symbol = "my_data")
  NULL
}
run_stack <- function(expr) { expr <- substitute(expr); eval(bquote(shiny::testServer(host, .(expr))), envir = parent.frame()) }
fit_primary <- function(session, example = "bcg_proportion", structure = "prop_counts") {
  session$setInputs(`meta_data-source` = "example", `meta_data-example` = example, `meta_data-structure` = structure)
  session$setInputs(`meta_data-structure` = structure)
  session$setInputs(`meta_analyse-run` = (session$input$`meta_analyse-run` %||% 0) + 1)
}
rob_fixture <- function(n_domains = 6L) {
  fit <- suppressWarnings(metapropul::meta_prop(metapropul::dat_bcg, "tpos", "npos", "author"))
  rob <- metapropul:::.mp_rob_template("ROB2", 13L)
  rob$study <- fit$meta$studlab
  rob <- rob[, seq_len(n_domains + 1L)]
  path <- file.path(tempdir(), sprintf("rob2-%d.csv", n_domains))
  utils::write.csv(rob, path, row.names = FALSE)
  list(path = path, data = rob, upload = list(name = basename(path), datapath = path, size = file.size(path), type = ""))
}

# ---- Capability and dependency map ---------------------------------------------
test_that("assessments declare evidence-aware parents and the method set matches the engine", {
  skip_on_cran()
  expect_identical(deps$bias, "fit"); expect_identical(deps$heterogeneity, "fit")
  expect_identical(deps$rob, "rob_data"); expect_identical(deps$rob_data, character())
  expect_identical(deps$forest_rob, c("fit", "rob"))
  m <- metapropul:::.mp_assess_methods()
  expect_identical(names(m), c("small_study", "heterogeneity", "rob"))   # no Certainty: no engine capability for a primary fit
  expect_false(any(grepl("publication bias (present|absent)|no publication bias", unlist(m), ignore.case = TRUE)))
  av <- metapropul:::.mp_assess_availability(NULL)
  expect_false(av$small_study$available); expect_true(av$rob$available)
  expect_true(all(c("ROB2", "ROBINS_I", "QUADAS2") %in% metapropul:::.mp_rob_tools()))
  t <- metapropul:::.mp_rob_template("ROB2")
  expect_identical(names(t)[1], "study"); expect_identical(nrow(t), 2L)
  expect_true(all(unlist(t[-1]) %in% c("Low", "Some concerns", "High")))
})

# ---- Small-study effects: equivalence with the legacy bias_state --------------------
test_that("small-study assessment equals the legacy publication_bias call and its table", {
  skip_if_no_image_devices()
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  legacy <- source_app(legacy_app_file())
  legacy_bias <- NULL
  shiny::testServer(legacy$server, {
    session$setInputs(data_source = "example", sample = names(legacy$sample_specs)[[1L]], analysis_type = "Proportion",
      event = "tpos", n = "npos", study = "author", subgroup = "", model = "random", tau_method = "REML", ci_method = "HK",
      prediction = TRUE, prop_sm = "PLOGIT", prop_pool = "inverse", prop_incr = 0.5, prop_method_incr = "only0")
    session$setInputs(run = 1); session$setInputs(run_bias = 1)
    legacy_bias <<- bias_state()
  })
  expect_false(inherits(legacy_bias, "error"))
  run_stack({
    fit_primary(session)
    session$setInputs(`meta_assess-method_click` = "small_study")
    session$setInputs(`meta_assess-run_bias` = 1)
    rec <- assess$record("bias")
    expect_identical(rec$fun, "publication_bias")
    expect_identical(rec$engine_args$min_studies, 10L)
    expect_identical(rec$depends_on, "fit")
    expect_identical(names(rec$parents), "fit")
    expect_equal(rec$value$status, legacy_bias$status)
    expect_equal(rec$value$adjusted, legacy_bias$adjusted)
    expect_equal(rec$value$egger$statistic, legacy_bias$egger$statistic)
    expect_identical(metapropul::table_publication_bias(rec$value, output = "data"),
      metapropul::table_publication_bias(legacy_bias, output = "data"))
    expect_match(rec$code, "^bias <- publication_bias\\(fit", perl = TRUE)
    expect_match(rec$code, "table_publication_bias(bias)", fixed = TRUE)
    expect_match(rec$code, "doi_plot(fit)", fixed = TRUE)
    html <- as.character(output$`meta_assess-result`$html)
    expect_match(html, "Tests for funnel-plot asymmetry"); expect_match(html, "Funnel plot"); expect_match(html, "DOI plot")
    expect_false(grepl("publication bias (present|absent|detected)", html, ignore.case = TRUE))
    # Non-default minimum studies is frozen on the record and in the code.
    session$setInputs(`meta_assess-min_studies` = 5)   # an option change re-runs the assessment
    expect_identical(assess$record("bias")$engine_args$min_studies, 5L)
    expect_match(assess$record("bias")$code, "min_studies = 5L", fixed = TRUE)
    # Exports
    session$setInputs(`meta_assess-bias_table_format` = "csv")
    expect_identical(nrow(utils::read.csv(output$`meta_assess-download_bias_table`)), 4L)
    session$setInputs(`meta_assess-funnel_format` = "png", `meta_assess-funnel_display` = "all")
    expect_gt(file.size(output$`meta_assess-download_funnel`), 1000)
    session$setInputs(`meta_assess-doi_format` = "pdf")
    expect_gt(file.size(output$`meta_assess-download_doi`), 500)
  })
})

test_that("the heterogeneity plot record freezes the statistic and reproduces from code", {
  skip_if_no_image_devices()
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    fit_primary(session)
    session$setInputs(`meta_assess-method_click` = "heterogeneity", `meta_assess-het_stat` = "tau2")
    session$setInputs(`meta_assess-run_heterogeneity` = 1)
    rec <- assess$record("heterogeneity")
    expect_identical(rec$settings$stat, "tau2"); expect_identical(rec$depends_on, "fit")
    expect_identical(rec$code, 'plot_heterogeneity(fit, stat = "tau2")')
    session$setInputs(`meta_assess-het_stat` = "I2")   # an option change re-runs the plot
    expect_identical(assess$record("heterogeneity")$settings$stat, "I2")
    session$setInputs(`meta_assess-het_stat` = "tau2")
    primary <- records$list$fit
    code <- paste(c("library(metapropul)", primary$data_code, primary$code, rec$code), collapse = "\n")
    env <- new.env(parent = globalenv()); grDevices::pdf(NULL)
    out <- utils::capture.output(suppressWarnings(suppressMessages(eval(parse(text = code), envir = env)))); grDevices::dev.off()
    expect_true(inherits(env$fit, "meta_prop"))
    session$setInputs(`meta_assess-het_format` = "png")
    expect_gt(file.size(output$`meta_assess-download_het`), 1000)
    html <- as.character(output$`meta_assess-result`$html)
    expect_false(grepl("I² =|Tau² =|Q =", html))   # primary numbers are not duplicated here
  })
})

# ---- Risk of bias: snapshot, parent = appraisal data, legacy equivalence -------------
test_that("risk-of-bias validation equals the legacy validate_rob call and belongs to the appraisal data", {
  skip_if_no_image_devices()
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  fx <- rob_fixture(6L)
  legacy <- source_app(legacy_app_file())
  legacy_rob <- NULL
  shiny::testServer(legacy$server, {
    session$setInputs(rob_upload = fx$upload, rob_tool = "ROB2", rob_study = "study", rob_domains = names(fx$data)[-1])
    session$setInputs(run_rob = 1)
    legacy_rob <<- rob_state()
  })
  expect_false(inherits(legacy_rob$value, "error"))
  run_stack({
    fit_primary(session)
    session$setInputs(`meta_assess-method_click` = "rob", `meta_assess-rob_tool` = "ROB2")
    session$setInputs(`meta_assess-rob_upload` = fx$upload)
    expect_match(as.character(output$`meta_assess-rob_ready`$html), "Choose a column for: Study label")
    session$setInputs(`meta_assess-rob_study` = "study", `meta_assess-rob_domains` = names(fx$data)[-1])
    session$setInputs(`meta_assess-run_rob` = 1)
    rec <- assess$record("rob")
    expect_identical(rec$fun, "validate_rob")
    expect_identical(rec$depends_on, "rob_data")
    expect_identical(names(rec$parents), "rob_data")
    expect_identical(rec$engine_args$tool, "ROB2"); expect_identical(rec$engine_args$studylab, "study")
    expect_identical(rec$engine_args$domains, names(fx$data)[-1])
    expect_equal(rec$value$frequencies, legacy_rob$value$frequencies)
    expect_identical(rec$value$domains, legacy_rob$value$domains)
    expect_identical(records$list$rob_data$code, 'rob_data <- read.csv("rob2-6.csv", header = TRUE, check.names = FALSE)')
    expect_match(rec$code, '^rob <- validate_rob\\(rob_data, studylab = study, tool = "ROB2"', perl = TRUE)
    expect_match(rec$code, "plot_rob(rob_data, studylab = study", fixed = TRUE)
    # The combined forest + ROB figure is a sub-run with two parents. Whether the
    # engine can draw it for a six-domain tool depends on the installed version
    # of 'meta' (it fails with "Too few labels defined in argument 'rightlabs'"
    # under meta 7.0.0 and 8.3-0); either way the appraisal itself succeeds and
    # the interface reports the genuine outcome rather than masking it.
    html <- as.character(output$`meta_assess-result`$html)
    expect_match(html, "Risk-of-bias assessment")
    fr <- records$list[["forest_rob"]]
    if (is.null(fr)) {
      expect_match(assess$errors$forest_rob, "Too few labels")
      expect_match(html, "Combined figure could not be drawn")
    } else {
      expect_null(assess$errors$forest_rob)
      expect_identical(fr$depends_on, c("fit", "rob"))
      expect_setequal(names(fr$parents), c("fit", "rob"))
      expect_identical(fr$engine_args$domains, names(fx$data)[-1])
    }
    # Live control changes do not mutate the completed assessment.
    session$setInputs(`meta_assess-rob_tool` = "ROBINS_I", `meta_assess-rob_study` = "")
    expect_identical(assess$record("rob")$engine_args$tool, "ROB2")
    expect_identical(assess$record("rob")$engine_args$studylab, "study")
    # Exports from the frozen record
    session$setInputs(`meta_assess-rob_traffic_format` = "png")
    expect_gt(file.size(output$`meta_assess-download_rob_traffic`), 1000)
    session$setInputs(`meta_assess-rob_summary_format` = "pdf")
    expect_gt(file.size(output$`meta_assess-download_rob_summary`), 500)
    session$setInputs(`meta_assess-rob_validation_format` = "csv")
    expect_identical(nrow(utils::read.csv(output$`meta_assess-download_rob_validation`)), 6L)
  })
})

test_that("with three or fewer domains the combined forest + ROB record is created with both parents", {
  skip_if_no_image_devices()
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  fx <- rob_fixture(3L)
  run_stack({
    fit_primary(session)
    session$setInputs(`meta_assess-method_click` = "rob", `meta_assess-rob_tool` = "ROB2")
    session$setInputs(`meta_assess-rob_upload` = fx$upload)
    session$setInputs(`meta_assess-rob_study` = "study", `meta_assess-rob_domains` = names(fx$data)[-1])
    session$setInputs(`meta_assess-run_rob` = 1)
    fr <- assess$record("forest_rob")
    expect_false(is.null(fr)); expect_null(assess$errors$forest_rob)
    expect_identical(fr$depends_on, c("fit", "rob"))
    expect_setequal(names(fr$parents), c("fit", "rob"))
    # The call lives beside the record (records$after) so that it carries the session's forest style.
    expect_length(fr$code, 0L)
    fr_code <- shiny::isolate(records$after[["forest_rob"]])
    expect_match(fr_code, '^forest_meta\\(fit, rob = rob_data, studylab = study, tool = "ROB2"', perl = TRUE)
    session$setInputs(`meta_assess-forest_rob_format` = "png")
    expect_gt(file.size(output$`meta_assess-download_forest_rob`), 1000)
    primary <- records$list$fit
    code <- paste(c("library(metapropul)", primary$data_code, primary$code,
      sprintf('rob_data <- read.csv(%s, check.names = FALSE)', deparse(fx$path)), assess$record("rob")$code, fr_code), collapse = "\n")
    env <- new.env(parent = globalenv()); grDevices::pdf(NULL)
    invisible(utils::capture.output(suppressWarnings(suppressMessages(eval(parse(text = code), envir = env))))); grDevices::dev.off()
    expect_equal(env$rob$frequencies, assess$record("rob")$value$frequencies)
  })
})

# ---- Dependency graph: staleness follows evidence, not hierarchy ----------------------
test_that("refitting the primary analysis invalidates fit-dependent assessments but not the risk-of-bias appraisal", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  fx <- rob_fixture(3L)
  run_stack({
    fit_primary(session)
    session$setInputs(`meta_assess-method_click` = "small_study"); session$setInputs(`meta_assess-run_bias` = 1)
    session$setInputs(`meta_assess-method_click` = "heterogeneity"); session$setInputs(`meta_assess-run_heterogeneity` = 1)
    session$setInputs(`meta_assess-method_click` = "rob", `meta_assess-rob_tool` = "ROB2")
    session$setInputs(`meta_assess-rob_upload` = fx$upload)
    session$setInputs(`meta_assess-rob_study` = "study", `meta_assess-rob_domains` = names(fx$data)[-1])
    session$setInputs(`meta_assess-run_rob` = 1)
    expect_false(records$list$bias$stale); expect_false(records$list$rob$stale); expect_false(records$list$forest_rob$stale)
    rob_created <- records$list$rob$created

    # Primary B: random -> fixed.
    session$setInputs(`meta_analyse-model` = "fixed"); session$setInputs(`meta_analyse-run` = 2)
    # Small-study effects and the heterogeneity plot follow the fit: recomputed at once.
    expect_false(records$list$bias$stale); expect_identical(records$list$bias$parents$fit, records$list$fit$created)
    expect_false(records$list$heterogeneity$stale)
    expect_true(records$list$forest_rob$stale)    # needs the appraisal to be re-validated against the new fit
    expect_false(records$list$rob$stale)          # study-level appraisal is independent of the pooled model
    expect_false(records$list$rob_data$stale)
    expect_identical(records$list$rob$created, rob_created)
    expect_true(all(c("my_data", "rob_data", "fit", "rob", "bias", "heterogeneity") %in% names(metapropul:::.mp_records_live(records$list))))
    session$setInputs(`meta_assess-method_click` = "small_study")
    expect_false(grepl("Primary analysis changed", as.character(output$`meta_assess-result`$html), fixed = TRUE))
    session$setInputs(`meta_assess-method_click` = "rob")
    html <- as.character(output$`meta_assess-result`$html)
    expect_match(html, "Risk-of-bias assessment")
    expect_false(grepl("Appraisal data changed", html, fixed = TRUE))
    expect_match(html, "Primary analysis changed")   # only the combined forest view

    # Re-validating the appraisal replaces rob and rob_data and redraws the combined figure.
    session$setInputs(`meta_assess-run_rob` = 2)
    expect_false(records$list$rob$stale); expect_false(records$list$forest_rob$stale)
    expect_identical(records$list$forest_rob$parents$fit, records$list$fit$created)
  })
})

test_that("a failed assessment reports the reason, keeps the previous result and creates no record", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  fx <- rob_fixture(3L)
  run_stack({
    fit_primary(session)
    session$setInputs(`meta_assess-method_click` = "rob", `meta_assess-rob_tool` = "ROB2")
    session$setInputs(`meta_assess-rob_upload` = fx$upload)
    session$setInputs(`meta_assess-rob_study` = "study", `meta_assess-rob_domains` = names(fx$data)[-1])
    session$setInputs(`meta_assess-run_rob` = 1)
    first <- assess$record("rob")
    # Wrong tool for these judgements: the engine rejects them.
    session$setInputs(`meta_assess-rob_tool` = "QUADAS2")
    session$setInputs(`meta_assess-run_rob` = 2)
    expect_false(is.null(assess$errors$rob))
    expect_identical(assess$record("rob")$created, first$created)
    expect_identical(assess$record("rob")$engine_args$tool, "ROB2")
    expect_match(as.character(output$`meta_assess-rob_ready`$html), "Could not be completed")
    expect_match(as.character(output$`meta_assess-rob_ready`$html), "previous result below is unchanged")
  })
})

test_that("the shell exposes Assess after a fit; umbrella mode is unaffected", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  env <- source_app(app_file())
  code <- paste(readLines(app_file(), warn = FALSE), collapse = "\n")
  expect_match(code, '".mp_assess_server"', fixed = TRUE)
  shiny::testServer(env$server, {
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion", `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_analyse-run` = 1); session$flushReact()
    session$setInputs(stage_click = "assess")
    expect_identical(current_stage(), "assess")
    expect_match(as.character(output$`meta_assess-parent_line`$html), "Primary analysis")
    session$setInputs(mode_click = "umbrella")
    expect_match(as.character(output$status_strip$html), "Not built")
  })
})

test_that("the appraisal template carries the fitted study labels when a model exists", {
  fit <- metapropul::meta_prop(metapropul::dat_bcg, "tpos", "npos", "author", duplicate_action = "make_unique")
  t <- metapropul:::.mp_rob_template("ROB2", fit = fit)
  expect_identical(t$study, as.character(fit$meta$studlab))
  expect_true(all(is.na(unlist(t[-1]))))            # cells left for the reviewer
  expect_identical(nrow(metapropul:::.mp_rob_template("ROB2")), 2L)
})
