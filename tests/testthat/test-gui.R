# The app's tests are long-running and need 'shiny'. To keep R CMD check on
# CRAN within its 10-minute limit they are skipped there; they run locally
# and on GitHub Actions.
testthat::skip_on_cran()

# Milestone M0: run-record and code-generation helpers, and the D3 shell.

run_record <- metapropul:::.mp_run_record
records_add <- metapropul:::.mp_records_add
records_live <- metapropul:::.mp_records_live
code_call <- metapropul:::.mp_code_call
code_import <- metapropul:::.mp_code_import
session_script <- metapropul:::.mp_session_script

test_that("code generation writes the package idiom: positional unquoted columns, no defaults", {
  skip_on_cran()
  code <- code_call("meta_prop", list(
    data = data.frame(x = 1), event = "tpos", n = "npos", studylab = "author",
    subgroup = NULL, model = "random", tau_method = "REML", ci_method = "HK",
    prediction_interval = TRUE, sm = "PLOGIT", pool_method = "inverse",
    incr = 0.5, method_incr = "only0"
  ), assign_to = "fit")
  expect_identical(code, "fit <- meta_prop(my_data, tpos, npos, studylab = author)")
  expect_silent(parse(text = code))

  # Non-default values are always emitted, named.
  code2 <- code_call("meta_prop", list(data = NULL, event = "e", n = "n", incr = 0.1, model = "fixed"))
  # Without a data object nothing is positional (a bare column would land in `data`).
  expect_identical(code2, 'meta_prop(event = e, n = n, model = "fixed", incr = 0.1)')
  # A column name that is not syntactic is backticked.
  expect_match(code_call("meta_prop", list(data = "d", event = "events (n)", n = "n")), "`events \\(n\\)`")

  # Downstream calls refer to upstream results by symbol.
  code3 <- code_call("forest_influence", list(object = "ignored", title = NULL))
  expect_identical(code3, "forest_influence(fit)")
  code4 <- code_call("meta_reg", list(meta_object = "x", data = "y",
    moderators = ~ablat, test = "knha"), assign_to = "reg")
  expect_identical(code4, 'reg <- meta_reg(fit, my_data, ~ablat, test = "knha")')
  # The effect-size route of meta_ratio: columns after a gap stay named.
  code5 <- code_call("meta_ratio", list(data = "d", effect = "or", lower = "lo", upper = "hi", studylab = "study"))
  expect_identical(code5, "meta_ratio(my_data, effect = or, lower = lo, upper = hi, studylab = study)")
})

test_that("import code covers bundled, uploaded and in-session data", {
  skip_on_cran()
  expect_identical(code_import("example", dataset = "dat_bcg",
    derived = "my_data$n_control <- my_data$cpos + my_data$cneg"),
    "my_data <- metapropul::dat_bcg\nmy_data$n_control <- my_data$cpos + my_data$cneg")
  expect_identical(code_import("upload", file_name = "trials.csv"),
    'my_data <- read.csv("trials.csv", header = TRUE, check.names = FALSE)')
  expect_match(code_import("upload", file_name = "trials.csv", separator = ";"),
    'sep = ";"', fixed = TRUE)
  expect_match(code_import("upload", file_name = "trials.xlsx", sheet = 2),
    'readxl::read_excel("trials.xlsx", sheet = 2', fixed = TRUE)
  expect_identical(code_import("environment", dataset = "trials"), "my_data <- trials")
})

test_that("run records carry provenance and replacing a parent invalidates dependants", {
  skip_on_cran()
  fit <- run_record("fit", "analyse", "meta_prop",
    list(data = NULL, event = "e", n = "n"), value = list(k = 10))
  expect_s3_class(fit, "mp_run_record")
  expect_true(fit$ok)
  expect_false(fit$stale)
  expect_match(fit$code, "^fit <- meta_prop\\(", perl = TRUE)

  infl <- run_record("influence", "explore", "forest_influence",
    list(object = NULL), value = TRUE, depends_on = "fit")
  bias <- run_record("bias", "assess", "publication_bias",
    list(object = NULL), value = TRUE, depends_on = "fit")
  bias_table <- run_record("bias_table", "assess", "table_publication_bias",
    list(object = NULL), value = TRUE, depends_on = "bias")
  failed <- run_record("reg", "explore", "meta_reg", list(),
    value = simpleError("boom"), depends_on = "fit")
  expect_false(failed$ok)

  records <- list()
  for (r in list(fit, infl, bias, bias_table, failed)) records <- records_add(records, r)
  live <- records_live(records)
  expect_identical(names(live), c("fit", "influence", "bias", "bias_table"))

  # Refit the primary model: everything downstream (transitively) goes stale.
  fit2 <- run_record("fit", "analyse", "meta_prop",
    list(data = NULL, event = "e", n = "n", model = "fixed"), value = list(k = 10))
  records <- records_add(records, fit2)
  expect_true(records$influence$stale)
  expect_true(records$bias$stale)
  expect_true(records$bias_table$stale)
  expect_false(records$fit$stale)
  expect_identical(names(records_live(records)), "fit")

  # Re-running a dependant against the new fit makes it live again.
  records <- records_add(records, infl)
  expect_identical(names(records_live(records)), c("fit", "influence"))
})

test_that("the session script lists live records in dependency order under stage headings", {
  skip_on_cran()
  fit <- run_record("fit", "analyse", "meta_prop",
    list(data = NULL, event = "e", n = "n"), value = TRUE)
  # A non-NULL `object` renders as `object = fit` in the generated code (NULL
  # arguments are dropped), which the ordering assertion below relies on.
  bias <- run_record("bias", "assess", "publication_bias",
    list(object = TRUE), value = TRUE, depends_on = "fit")
  infl <- run_record("influence", "explore", "forest_influence",
    list(object = TRUE), value = TRUE, depends_on = "fit")
  records <- list()
  # Insert out of order on purpose.
  for (r in list(bias, infl, fit)) records <- records_add(records, r)
  script <- session_script(records, import_code = "my_data <- metapropul::dat_bcg",
    version = "0.1.0", date = as.Date("2026-10-01"))
  lines <- strsplit(script, "\n", fixed = TRUE)[[1L]]
  expect_identical(lines[1:2], c(
    "# Generated by the metapropul app (metapropul 0.1.0) on 2026-10-01",
    "library(metapropul)"))
  expect_lt(which(lines == "my_data <- metapropul::dat_bcg"),
    which(grepl("^fit <- meta_prop", lines)))
  expect_lt(which(grepl("^fit <- meta_prop", lines)),
    min(which(grepl("\\((object = )?fit[,)]", lines))))
  expect_true(all(c("# Primary meta-analysis", "# Explore", "# Assess") %in% lines))
  expect_silent(parse(text = script))
})

test_that("the interface is bundled and the launcher offers browser, dialog and pane", {
  skip_on_cran()
  expect_false("design" %in% names(formals(metapropul_app)))
  expect_identical(eval(formals(metapropul_app)$viewer), c("auto", "browser", "dialog", "pane"))
  launcher_body <- paste(deparse(body(metapropul_app)), deparse(body(metapropul:::.mp_app_dir)), collapse = "\n")
  expect_match(launcher_body, "requireNamespace", fixed = TRUE)
  expect_match(launcher_body, "shiny::runApp", fixed = TRUE)
  expect_match(launcher_body, "dialogViewer", fixed = TRUE)
  expect_match(launcher_body, "runGadget", fixed = TRUE)
  # The Addins menu entry is the same launcher, not a second interface.
  dcf <- system.file("rstudio", "addins.dcf", package = "metapropul")
  if (!nzchar(dcf)) dcf <- testthat::test_path("..", "..", "inst", "rstudio", "addins.dcf")
  expect_true(file.exists(dcf))
  expect_identical(unname(read.dcf(dcf)[1, "Binding"]), "metapropul_app")
  expect_false(exists("metapropul_addin", envir = asNamespace("metapropul"), inherits = FALSE))
  app <- system.file("shiny", "metapropul", "app.R", package = "metapropul")
  if (!nzchar(app)) {
    app <- testthat::test_path("..", "..", "inst", "shiny", "metapropul", "app.R")
  }
  expect_true(file.exists(app))
  expect_true(file.exists(file.path(dirname(app), "www", "metapropul.css")))
  code <- paste(readLines(app, warn = FALSE), collapse = "\n")
  # Design tokens are native bslib, not ported CSS.
  expect_match(code, "bs_theme(", fixed = TRUE)
  # Shared Think Denominator tokens (same as the GT apps).
  expect_match(code, 'primary = "#2F5D50"', fixed = TRUE)
  expect_match(code, 'success = "#2F5D50"', fixed = TRUE)
  expect_false(grepl("bootswatch", code, fixed = TRUE))
  # Product -> mode -> stage hierarchy and the safe lifecycle controls.
  # Mode labels come from the interface strings table.
  expect_match(code, 'label = txt("mode_meta")', fixed = TRUE)
  expect_match(code, 'label = txt("mode_umbrella")', fixed = TRUE)
  expect_identical(metapropul:::.mp_text("mode_meta"), "Meta-analysis")
  expect_identical(metapropul:::.mp_text("mode_umbrella"), "Umbrella review")
  expect_match(code, 'actionButton("start_over"', fixed = TRUE)
  expect_match(code, 'actionButton("close_app"', fixed = TRUE)
  expect_match(code, "shiny::stopApp", fixed = TRUE)
})

test_that("D3 shell navigates modes and stages and locks stages until a model is fitted", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  app <- system.file("shiny", "metapropul", "app.R", package = "metapropul")
  if (!nzchar(app)) {
    app <- testthat::test_path("..", "..", "inst", "shiny", "metapropul", "app.R")
  }
  env <- new.env(parent = globalenv())
  sys.source(app, envir = env)
  expect_identical(names(env$modes$meta$stages), c("data", "analyse", "explore", "assess", "report"))
  expect_identical(names(env$modes$umbrella$stages), c("data", "build", "assess", "report"))

  shiny::testServer(env$server, {
    expect_identical(state$mode, "meta")
    expect_identical(current_stage(), "data")
    nav <- as.character(output$stage_nav$html)
    expect_match(nav, "mp-stage active")
    # Explore, Assess and Report are locked before a fit.
    expect_identical(lengths(regmatches(nav, gregexpr("mp-stage disabled", nav))), 3L)
    session$setInputs(stage_click = "analyse")
    expect_identical(current_stage(), "analyse")
    # Locked stages cannot be entered through the nav because their buttons
    # carry no click handler; the state is also guarded here.
    session$setInputs(mode_click = "umbrella")
    expect_identical(state$mode, "umbrella")
    expect_identical(current_stage(), "data")
    strip <- as.character(output$status_strip$html)
    expect_match(strip, "Umbrella review")
    expect_match(strip, "Not built")
    session$setInputs(mode_click = "meta")
    expect_identical(current_stage(), "analyse")
    # Since M2 the fitted state is derived from the Analyse run record, so a
    # real fit (not a poke of state$fitted) is what unlocks the stages.
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_analyse-run` = 1)
    session$flushReact()
    nav <- as.character(output$stage_nav$html)
    expect_false(grepl("mp-stage disabled", nav, fixed = TRUE))
    expect_match(as.character(output$status_strip$html), "Fitted")
  })
})
