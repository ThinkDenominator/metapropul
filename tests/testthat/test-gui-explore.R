# The app's tests are long-running and need 'shiny'. To keep R CMD check on
# CRAN within its 10-minute limit they are skipped there; they run locally
# and on GitHub Actions.
testthat::skip_on_cran()

# Milestone M3: the D3 Explore stage (subgroups, meta-regression, influence).
# Equivalence with the legacy interface is tested at the engine-call and
# numerical-result level; the parent-run contract and staleness are tested
# with the real engine.

`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x
availability <- metapropul:::.mp_explore_availability
candidates <- metapropul:::.mp_explore_candidates
moderator_formula <- metapropul:::.mp_moderator_formula
metareg_args <- metapropul:::.mp_metareg_args
subgroup_args <- metapropul:::.mp_subgroup_args
explore_code <- metapropul:::.mp_explore_code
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
  NULL
}
run_stack <- function(expr) {
  expr <- substitute(expr)
  eval(bquote(shiny::testServer(host, .(expr))), envir = parent.frame())
}
fit_primary <- function(session, example = "bcg_odds_ratio", structure = "ratio_counts", ...) {
  session$setInputs(`meta_data-source` = "example", `meta_data-example` = example, `meta_data-structure` = structure)
  session$setInputs(`meta_data-structure` = structure)
  session$setInputs(...)
  session$setInputs(`meta_analyse-run` = (session$input$`meta_analyse-run` %||% 0) + 1)
}

# ---- Capability map and pure helpers -------------------------------------------
test_that("Explore methods derive from the frozen primary record, with requirements made explicit", {
  skip_on_cran()
  no_parent <- availability(NULL)
  expect_false(no_parent$metareg$available)
  d <- metapropul::dat_bcg; d$n_control <- d$cpos + d$cneg
  fit <- suppressWarnings(metapropul::meta_ratio(d, event.e = "tpos", n.e = "npos", event.c = "cpos", n.c = "n_control"))
  parent <- list(value = fit, engine_args = list(data = d, event.e = "tpos", n.e = "npos", event.c = "cpos",
    n.c = "n_control", studylab = NULL, subgroup = NULL, model = "random"))
  av <- availability(parent)
  expect_true(av$subgroups$available); expect_false(av$subgroups$inherited)
  expect_false(av$metareg$available)   # no study label in the primary analysis
  expect_match(av$metareg$reason, "Study label")
  expect_true(av$influence$available)
  parent$engine_args$studylab <- "author"; parent$engine_args$subgroup <- "alloc"
  av <- availability(parent)
  expect_true(av$metareg$available); expect_true(av$subgroups$inherited); expect_identical(av$subgroups$column, "alloc")
  # Candidates exclude every column already used by a mapped role.
  cand <- candidates(parent)
  expect_false(any(c("tpos", "npos", "cpos", "n_control", "author", "alloc") %in% cand))
  expect_true(all(c("ablat", "year") %in% cand))
})

test_that("moderator formulas and meta-regression arguments match the legacy call shape", {
  skip_on_cran()
  expect_identical(deparse(moderator_formula(c("ablat", "alloc"))), "~ablat + alloc")
  expect_identical(deparse(moderator_formula(c("ablat", "alloc"), interaction = TRUE)), "~ablat * alloc")
  expect_identical(deparse(moderator_formula(c("my col"))), "~`my col`")
  expect_null(moderator_formula(character()))
  d <- metapropul::dat_bcg
  fit <- suppressWarnings(metapropul::meta_prop(d, event = "tpos", n = "npos", studylab = "author"))
  parent <- list(value = fit, engine_args = list(data = d, studylab = "author"))
  a <- metareg_args(parent, c("ablat", "alloc"), reference_levels = c(alloc = "random"), center = "ablat",
    test = "knha", min_studies = 5)
  expect_identical(names(a), c("meta_object", "data", "moderators", "studylab", "center", "scale",
    "reference_levels", "test", "min_studies_per_parameter"))
  expect_identical(a$reference_levels, c(alloc = "random")); expect_identical(a$center, "ablat"); expect_null(a$scale)
  expect_identical(a$studylab, "author"); expect_identical(a$min_studies_per_parameter, 5)
  s <- subgroup_args(parent, "alloc")
  expect_identical(s$subgroup, "alloc"); expect_identical(s$data, d)
  code <- explore_code("metareg", args = a, display = list(moderator = "ablat"))
  expect_match(code, "^reg <- meta_reg\\(fit, my_data, ~ablat \\+ alloc", perl = TRUE)
  expect_match(code, 'reference_levels = c(alloc = "random")', fixed = TRUE)
  expect_match(code, 'plot_meta_reg(reg, type = "bubble", moderator = "ablat")', fixed = TRUE)
  expect_silent(parse(text = code))
})

# ---- Equivalence with the legacy interface -------------------------------------
test_that("subgroup exploration equals the legacy primary fit with a subgroup column", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  legacy <- source_app(legacy_app_file())
  legacy_fit <- NULL
  shiny::testServer(legacy$server, {
    session$setInputs(data_source = "example", sample = names(legacy$sample_specs)[[2L]], analysis_type = "Ratio",
      ratio_input = "raw", event_e = "tpos", n_e = "npos", event_c = "cpos", n_c = "n_control", study = "author",
      subgroup = "alloc", model = "random", tau_method = "REML", ci_method = "HK", prediction = TRUE, ratio_measure = "OR")
    session$setInputs(run = 1)
    legacy_fit <<- fit_state()$value
  })
  run_stack({
    fit_primary(session)
    session$setInputs(`meta_explore-method_click` = "subgroups", `meta_explore-subgroup_column` = "alloc")
    session$setInputs(`meta_explore-run_subgroups` = 1)
    rec <- explore$record("subgroups")
    expect_identical(rec$fun, "meta_ratio")
    expect_identical(rec$engine_args$subgroup, "alloc")
    expect_equal(rec$value$meta$TE.random, legacy_fit$meta$TE.random)
    expect_equal(rec$value$meta.subgroup.summary, legacy_fit$meta.subgroup.summary)
    expect_equal(rec$value$subgroup_test, legacy_fit$subgroup_test)
    expect_identical(rec$depends_on, "fit")
    expect_identical(rec$parent_created, records$list$fit$created)
    expect_match(rec$code, '^sub <- meta_ratio\\(my_data, tpos, npos, cpos, n_control, studylab = author, subgroup = alloc\\)', perl = TRUE)
    expect_match(rec$code, "table_subgroups(sub)", fixed = TRUE)
    expect_identical(shiny::isolate(records$after[["sub"]]), "forest_meta(sub)")
    # The style applied in Analyse flows into the subgroup forest and its code.
    session$setInputs(`meta_analyse-fl_study` = "Trial", `meta_analyse-forest_colour` = "darkgreen",
      `meta_analyse-forest_apply` = 1)
    expect_identical(shiny::isolate(records$after[["sub"]]), 'forest_meta(sub, study = "Trial", colour = "darkgreen")')
    expect_true(inherits(output$`meta_explore-sub_forest`, "list") || !is.null(output$`meta_explore-sub_forest`))
    html <- as.character(output$`meta_explore-result`$html)
    expect_match(html, "Test for subgroup differences")
    expect_match(html, "primary analysis of [0-9]{2}:[0-9]{2}")
  })
})

test_that("meta-regression equals the legacy reg_state with non-default settings", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  legacy <- source_app(legacy_app_file())
  legacy_reg <- NULL
  shiny::testServer(legacy$server, {
    session$setInputs(data_source = "example", sample = names(legacy$sample_specs)[[1L]], analysis_type = "Proportion",
      event = "tpos", n = "npos", study = "author", subgroup = "", model = "random", tau_method = "REML", ci_method = "HK",
      prediction = TRUE, prop_sm = "PLOGIT", prop_pool = "inverse", prop_incr = 0.5, prop_method_incr = "only0")
    session$setInputs(run = 1)
    session$setInputs(moderators = "ablat + alloc", reg_reference_levels = "alloc=random", reg_center = "ablat",
      reg_scale = character(), reg_test = "knha", min_studies_parameter = 10)
    # 13 studies / 3 coefficients is below the requested minimum of 10 by design.
    expect_warning(session$setInputs(run_reg = 1), "studies per coefficient")
    legacy_reg <<- reg_state()
  })
  expect_false(inherits(legacy_reg, "error"))
  run_stack({
    fit_primary(session, example = "bcg_proportion", structure = "prop_counts")
    session$setInputs(`meta_explore-method_click` = "metareg", `meta_explore-moderators` = c("ablat", "alloc"),
      `meta_explore-ref_alloc` = "random", `meta_explore-reg_center` = "ablat", `meta_explore-reg_test` = "knha",
      `meta_explore-min_studies` = 10)
    s <- explore$metareg_settings()
    expect_identical(s$reference_levels, c(alloc = "random")); expect_identical(s$center, "ablat"); expect_identical(s$test, "knha")
    session$setInputs(`meta_explore-run_metareg` = 1)
    rec <- explore$record("metareg")
    expect_identical(rec$fun, "meta_reg")
    expect_equal(coef(rec$value$meta), coef(legacy_reg$meta))
    expect_equal(rec$value$meta$se, legacy_reg$meta$se)
    expect_identical(rec$value$moderator_variables, legacy_reg$moderator_variables)
    expect_identical(rec$engine_args$test, "knha")
    # The record's code reproduces the fit from the imported data and the parent fit.
    primary <- records$list$fit
    code <- paste(c("library(metapropul)", primary$data_code, primary$code, rec$code), collapse = "\n")
    env <- new.env(parent = globalenv())
    suppressWarnings(suppressMessages(grDevices::pdf(NULL)))
    suppressWarnings(eval(parse(text = code), envir = env)); grDevices::dev.off()
    expect_equal(coef(env$reg$meta), coef(rec$value$meta))
    html <- as.character(output$`meta_explore-result`$html)
    expect_match(html, "Coefficients"); expect_match(html, "Knapp")
  })
})

test_that("influence tables equal the engine tables for the parent fit", {
  skip_if_no_image_devices()
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    fit_primary(session)
    session$setInputs(`meta_explore-method_click` = "influence")
    session$setInputs(`meta_explore-run_influence` = 1)
    rec <- explore$record("influence")
    fit <- records$list$fit$value
    expected <- suppressWarnings(metapropul::table_influence(fit, title = NULL))
    expect_identical(rec$value$loo_table[["_data"]], expected[["_data"]])
    expect_identical(rec$value$cumulative_table[["_data"]],
      suppressWarnings(metapropul::table_cumulative_meta(fit, title = NULL))[["_data"]])
    expect_identical(rec$code, "table_influence(fit)\ntable_cumulative_meta(fit)\nplot_baujat(fit)")
    expect_identical(shiny::isolate(records$after[["influence"]]), c("forest_influence(fit)", "forest_cumulative(fit)"))
    html <- as.character(output$`meta_explore-result`$html)
    expect_match(html, "Leave-one-out"); expect_match(html, "Cumulative"); expect_match(html, "Baujat")
    # Exports run from the record.
    session$setInputs(`meta_explore-loo_forest_format` = "png")
    expect_gt(file.size(output$`meta_explore-download_loo_forest`), 1000)
    session$setInputs(`meta_explore-baujat_format` = "pdf")
    expect_gt(file.size(output$`meta_explore-download_baujat`), 500)
    session$setInputs(`meta_explore-loo_table_format` = "csv")
    expect_identical(nrow(utils::read.csv(output$`meta_explore-download_loo_table`)), nrow(expected[["_data"]]))
  })
})

# ---- Parent-run contract: staleness and failure ---------------------------------
test_that("re-running the primary analysis makes Explore results stale and they leave the current view", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    fit_primary(session)
    session$setInputs(`meta_explore-method_click` = "subgroups", `meta_explore-subgroup_column` = "alloc")
    session$setInputs(`meta_explore-run_subgroups` = 1)
    session$setInputs(`meta_explore-method_click` = "influence"); session$setInputs(`meta_explore-run_influence` = 1)
    a_created <- records$list$fit$created
    expect_false(records$list$sub$stale); expect_false(records$list$influence$stale)
    expect_match(as.character(output$`meta_explore-result`$html), "Leave-one-out")

    # Primary B: a different model.
    session$setInputs(`meta_analyse-model` = "fixed")
    session$setInputs(`meta_analyse-run` = 2)
    expect_true(records$list$fit$created > a_created)
    expect_true(records$list$sub$stale)
    expect_false(records$list$influence$stale)   # needs no choices: recomputed with the new fit
    expect_identical(records$list$influence$parent_created, records$list$fit$created)
    html <- as.character(output$`meta_explore-result`$html)
    expect_match(html, "Leave-one-out")
    session$setInputs(`meta_explore-method_click` = "subgroups")
    expect_match(as.character(output$`meta_explore-result`$html), "Primary analysis changed")
    # Stale records are excluded from the session script's live set.
    live <- metapropul:::.mp_records_live(records$list)
    expect_setequal(names(live), c("my_data", "fit", "influence"))
    # Running again against B replaces the stale record and it reappears.
    session$setInputs(`meta_explore-run_subgroups` = 2)
    expect_false(records$list$sub$stale)
    expect_identical(records$list$sub$parent_created, records$list$fit$created)
    expect_identical(records$list$sub$engine_args$model, "fixed")
    expect_setequal(names(metapropul:::.mp_records_live(records$list)), c("my_data", "fit", "sub", "influence"))
  })
})

test_that("a failed Explore run reports the reason, keeps the previous result and creates no record", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    fit_primary(session)
    session$setInputs(`meta_explore-method_click` = "metareg", `meta_explore-moderators` = "ablat")
    session$setInputs(`meta_explore-run_metareg` = 1)
    first <- explore$record("metareg")
    expect_false(is.null(first))
    session$setInputs(`meta_explore-moderators` = "author_like_missing")
    expect_identical(explore$metareg_settings()$moderators, character(0))   # unknown columns are ignored
    # A reference level the moderator does not have: the engine rejects it.
    session$setInputs(`meta_explore-moderators` = "alloc", `meta_explore-ref_alloc` = "nope")
    expect_identical(explore$metareg_settings()$reference_levels, c(alloc = "nope"))
    session$setInputs(`meta_explore-run_metareg` = 2)
    expect_match(explore$errors$metareg, "Reference level 'nope' not found")
    expect_identical(explore$record("metareg")$created, first$created)
    expect_match(as.character(output$`meta_explore-metareg_ready`$html), "Could not be completed")
    expect_match(as.character(output$`meta_explore-metareg_ready`$html), "previous result below is unchanged")
  })
})

test_that("Explore follows the inherited-subgroup rule and does not offer tools the engine cannot run", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    # Primary analysis already includes the subgroup column. (Every role control
    # is set because no browser is bound to populate the others.)
    fit_primary(session, `meta_data-event_e` = "tpos", `meta_data-n_e` = "npos", `meta_data-event_c` = "cpos",
      `meta_data-n_c` = "n_control", `meta_data-study` = "author", `meta_data-subgroup` = "alloc")
    expect_identical(records$list$fit$engine_args$subgroup, "alloc")
    panel <- as.character(output$`meta_explore-panel`$html)
    expect_match(panel, "already includes the subgroup column")
    expect_false(grepl("meta_explore-run_subgroups", panel, fixed = TRUE))
    expect_match(as.character(output$`meta_explore-result`$html), "Subgroup column is part of the primary analysis")
    # Without a study label the meta-regression method is unavailable with a reason.
    session$setInputs(`meta_data-study` = "", `meta_data-subgroup` = "")
    session$setInputs(`meta_analyse-run` = 2)
    expect_null(records$list$fit$engine_args$studylab)
    session$setInputs(`meta_explore-method_click` = "metareg")
    expect_match(as.character(output$`meta_explore-panel`$html), "needs a study label")
    expect_match(as.character(output$`meta_explore-method_selector`$html), "mp-method-disabled")
  })
})

test_that("the shell exposes Explore only after a fit and the stage carries the module", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  env <- source_app(app_file())
  code <- paste(readLines(app_file(), warn = FALSE), collapse = "\n")
  expect_match(code, '".mp_explore_server"', fixed = TRUE)
  expect_match(code, '".mp_explore_ui"', fixed = TRUE)
  shiny::testServer(env$server, {
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion", `meta_data-structure` = "prop_counts")
    expect_match(as.character(output$stage_nav$html), "mp-stage disabled")
    session$setInputs(`meta_analyse-run` = 1)
    session$flushReact()
    session$setInputs(stage_click = "explore")
    expect_identical(current_stage(), "explore")
    expect_match(as.character(output$`meta_explore-parent_line`$html), "Based on the primary analysis")
  })
})

test_that("the subgroup picker offers grouping columns first", {
  d <- metapropul::dat_bcg
  g <- metapropul:::.mp_grouping_columns(d, names(d))
  expect_true(all(c("alloc", "region") %in% g))
  expect_false(any(c("year", "tpos", "npos", "author") %in% g))
  ch <- metapropul:::.mp_subgroup_choices(d, setdiff(names(d), "author"))
  expect_identical(names(ch)[1:2], c("Choose variable", "Grouping columns"))
  expect_true("year" %in% ch[["Other columns (not usually subgroups)"]])
})
