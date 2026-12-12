# The app's tests are long-running and need 'shiny'. To keep R CMD check on
# CRAN within its 10-minute limit they are skipped there; they run locally
# and on GitHub Actions.
testthat::skip_on_cran()

# Milestone M2: the D3 Analyse stage (primary meta-analysis).
# Engine-call equivalence with the legacy interface is tested for every data
# structure; the run-record contract (frozen result, failed runs, code that
# reproduces the fit) is tested with the real engine.

analysis_spec <- metapropul:::.mp_analysis_spec
choice_defaults <- metapropul:::.mp_choice_defaults
choice_values <- metapropul:::.mp_choice_values
analysis_args <- metapropul:::.mp_analysis_args
spec_line <- metapropul:::.mp_spec_line
headline <- metapropul:::.mp_headline
structure <- metapropul:::.mp_structure
structures <- metapropul:::.mp_structures
mapping_args <- metapropul:::.mp_mapping_args
load_example <- metapropul:::.mp_load_example
reconcile <- metapropul:::.mp_reconcile_mapping
`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x

# The retired first-generation interface is kept as a test fixture only: it is
# the oracle for the engine-call equivalence tests below.
legacy_app_file <- function() testthat::test_path("fixtures", "legacy-app.R")
app_file <- function() {
  f <- system.file("shiny", "metapropul", "app.R", package = "metapropul")
  if (!nzchar(f)) f <- testthat::test_path("..", "..", "inst", "shiny", "metapropul", "app.R")
  f
}
source_app <- function(file) { env <- new.env(parent = globalenv()); sys.source(file, envir = env); env }
drop_null <- function(x) x[!vapply(x, is.null, logical(1))]

# ---- The contract matrix ------------------------------------------------------
test_that("every structure resolves to one engine function with legacy defaults and no duplicated choices", {
  skip_on_cran()
  expected_fun <- c(prop_counts = "meta_prop", ratio_counts = "meta_ratio", ratio_ci = "meta_ratio",
    ratio_log_se = "meta_ratio", mean_raw = "meta_mean", mean_ci = "meta_mean", mean_se = "meta_mean",
    generic_se = "meta_generic", generic_variance = "meta_generic", generic_ci = "meta_generic",
    cor = "meta_cor", rate = "meta_rate")
  for (id in names(expected_fun)) {
    sp <- analysis_spec(id)
    expect_identical(sp$fun, expected_fun[[id]], label = id)
    ids <- vapply(sp$choices, `[[`, character(1), "id")
    expect_false(any(duplicated(ids)), label = id)
    # Choices never ask again for anything the mapping already fixed.
    mapped <- vapply(structure(id)$roles, function(r) r$arg %||% "", character(1))
    args <- vapply(sp$choices, function(c) c$arg %||% "", character(1))
    expect_length(intersect(mapped[nzchar(mapped)], args[nzchar(args)]), 0L)
    expect_length(intersect(names(sp$fixed), args), 0L)
    d <- choice_defaults(sp)
    expect_identical(d$model, "random"); expect_identical(d$tau_method, "REML")
    expect_identical(d$ci_method, "HK"); expect_true(d$prediction_interval)
    if (id %in% c("prop_counts", "ratio_counts", "ratio_ci", "ratio_log_se",
        "mean_raw", "mean_ci", "mean_se")) {
      expect_identical(d$subgroup_tau, "separate")
    } else expect_null(d$subgroup_tau)
  }
  expect_identical(choice_defaults(analysis_spec("prop_counts"))$sm, "PLOGIT")
  expect_identical(choice_defaults(analysis_spec("rate"))$irscale, 1000)   # legacy GUI default, not the engine's 1
  expect_identical(analysis_spec("ratio_ci")$fixed, list(effect_scale = "ratio"))
  expect_identical(analysis_spec("ratio_log_se")$fixed, list(effect_scale = "log"))
  # HR is impossible from 2x2 counts (the engine rejects it) and is not offered there.
  measure <- Filter(function(c) c$id == "measure", analysis_spec("ratio_counts")$choices)[[1]]
  expect_false("HR" %in% measure$choices)
  expect_true("HR" %in% Filter(function(c) c$id == "measure", analysis_spec("ratio_ci")$choices)[[1]]$choices)
})

test_that("values left over from another structure's controls fall back to defaults", {
  skip_on_cran()
  sp <- analysis_spec("mean_raw")
  v <- choice_values(sp, list(measure = "OR", model = "fixed", tau_method = "PM"))
  expect_identical(v$measure, "MD")
  expect_identical(v$model, "fixed"); expect_identical(v$tau_method, "PM")
})

# ---- Equivalence: engine arguments vs legacy analysis_call() -------------------
test_that("D3 engine arguments equal the legacy analysis_call for every structure and non-default choices", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  legacy <- source_app(legacy_app_file())
  columns <- c("study", "subgroup", "event", "event_e", "event_c", "n", "n_e", "n_c", "effect",
    "log_effect", "lower", "upper", "se", "variance", "mean_e", "sd_e", "mean_c", "sd_c", "cor", "person_time")
  df <- as.data.frame(stats::setNames(replicate(length(columns), c(1, 2), simplify = FALSE), columns))
  cases <- list(
    list(id = "prop_counts", legacy = list(analysis_type = "Proportion", event = "event", n = "n",
      prop_sm = "PFT", prop_pool = "inverse", prop_incr = 0.1, prop_method_incr = "all"),
      app = list(sm = "PFT", pool_method = "inverse", incr = 0.1, method_incr = "all")),
    list(id = "ratio_counts", legacy = list(analysis_type = "Ratio", ratio_input = "raw", event_e = "event_e",
      n_e = "n_e", event_c = "event_c", n_c = "n_c", ratio_measure = "RR"), app = list(measure = "RR")),
    list(id = "ratio_ci", legacy = list(analysis_type = "Ratio", ratio_input = "effect", effect = "effect",
      lower = "lower", upper = "upper", ratio_measure = "HR"), app = list(measure = "HR")),
    list(id = "ratio_log_se", legacy = list(analysis_type = "Ratio", ratio_input = "log_se",
      log_effect = "log_effect", se = "se", ratio_measure = "OR"), app = list(measure = "OR")),
    list(id = "mean_raw", legacy = list(analysis_type = "Continuous", mean_input = "raw", mean_e = "mean_e",
      sd_e = "sd_e", n_e = "n_e", mean_c = "mean_c", sd_c = "sd_c", n_c = "n_c", mean_measure = "SMD"),
      app = list(measure = "SMD")),
    list(id = "mean_ci", legacy = list(analysis_type = "Continuous", mean_input = "effect", effect = "effect",
      lower = "lower", upper = "upper", mean_measure = "MD"), app = list(measure = "MD")),
    list(id = "mean_se", legacy = list(analysis_type = "Continuous", mean_input = "effect_se", effect = "effect",
      se = "se", mean_measure = "MD"), app = list(measure = "MD")),
    list(id = "generic_se", legacy = list(analysis_type = "Generic effect", uncertainty_type = "se",
      effect = "effect", se = "se", generic_measure = "Log HR", backtransform = "exp"),
      app = list(measure = "Log HR", backtransform = "exp")),
    list(id = "generic_variance", legacy = list(analysis_type = "Generic effect", uncertainty_type = "variance",
      effect = "effect", variance = "variance", generic_measure = "Generic effect", backtransform = "identity"),
      app = list()),
    list(id = "generic_ci", legacy = list(analysis_type = "Generic effect", uncertainty_type = "ci",
      effect = "effect", lower = "lower", upper = "upper", generic_measure = "Generic effect",
      backtransform = "identity"), app = list()),
    list(id = "cor", legacy = list(analysis_type = "Correlation", cor = "cor", n = "n"), app = list()),
    list(id = "rate", legacy = list(analysis_type = "Incidence rate", event = "event", time = "person_time",
      irscale = 100, irunit = "person-months", rate_incr = 0.25, rate_method_incr = "user"),
      app = list(irscale = 100, irunit = "person-months", rate_incr = 0.25, rate_method_incr = "user"),
      map = list(person_time = "person_time"))  # legacy control id is "time"; the D3 role is "person_time"
  )
  model_variants <- list(
    list(legacy = list(model = "random", tau_method = "REML", ci_method = "HK", prediction = TRUE), app = list()),
    list(legacy = list(model = "fixed", tau_method = "DL", ci_method = "classic", prediction = FALSE),
      app = list(model = "fixed", tau_method = "DL", ci_method = "classic", prediction_interval = FALSE))
  )
  shiny::testServer(legacy$server, {
    # Example data only supply the data frame; column arguments come from inputs.
    session$setInputs(data_source = "example", sample = names(legacy$sample_specs)[[1L]])
    for (case in cases) for (variant in model_variants) {
      inputs <- c(list(study = "study", subgroup = "subgroup"), case$legacy, variant$legacy)
      do.call(session$setInputs, inputs)
      legacy_args <- analysis_call()$args
      legacy_args$data <- NULL

      s <- structure(case$id)
      m <- reconcile(c(list(study = "study", subgroup = "subgroup"), case$map,
        inputs[intersect(names(inputs), vapply(s$roles, `[[`, character(1), "id"))]), s, columns)
      sp <- analysis_spec(case$id)
      v <- choice_values(sp, c(case$app, variant$app))
      app_args <- analysis_args(sp, mapping_args(m, s), v, data = df)
      app_args$data <- NULL

      a <- drop_null(app_args); b <- drop_null(legacy_args)
      if ("subgroup_tau" %in% names(a)) b$subgroup_tau <- "separate"
      if ("hk_adhoc" %in% names(a)) b$hk_adhoc <- "none"   # the legacy interface never exposed it
      expect_identical(a[order(names(a))], b[order(names(b))], label = paste(case$id, variant$legacy$model))
      expect_identical(analysis_call()$fun, sp$fun, label = case$id)
    }
  })
})

# ---- Headline and specification line -----------------------------------------
test_that("the headline reproduces the engine summary text and the spec line is concise", {
  skip_on_cran()
  d <- metapropul::dat_bcg; d$n_control <- d$cpos + d$cneg
  fit <- suppressWarnings(metapropul::meta_ratio(d, event.e = "tpos", n.e = "npos", event.c = "cpos",
    n.c = "n_control", studylab = "author"))
  h <- headline(fit)
  printed <- utils::capture.output(summary(fit))
  expect_true(h$pooled %in% trimws(printed))
  expect_match(h$pooled, "^Pooled OR = ")
  expect_match(h$i2, "^I")
  expect_match(h$studies, "13")
  expect_identical(spec_line("ratio_counts", list(measure = "OR", model = "random", tau_method = "REML", ci_method = "HK"), 13),
    "Ratio · OR · 13 studies · random effects (REML, HK)")
  expect_identical(spec_line("prop_counts", list(sm = "PFT", model = "fixed"), 5),
    "Proportion · Freeman–Tukey · 5 studies · fixed effect")
})

# ---- Module: the run-record contract -----------------------------------------
data_server <- metapropul:::.mp_data_server
analyse_server <- metapropul:::.mp_analyse_server

# A minimal host: the Data module, a record store and the Analyse module,
# wired exactly as the D3 shell wires them.
host <- function(input, output, session) {
  records <- shiny::reactiveValues(list = list())
  session$userData$goto_stage <- function(stage) session$userData$last_goto <- stage
  data <- data_server("meta_data", structures = structures("meta"), examples = metapropul:::.mp_examples(),
    symbol = "my_data", row_noun = "rows")
  analyse <- analyse_server("meta_analyse", data = data, records = records, symbol = "my_data")
  NULL
}
run_stack <- function(expr) {
  expr <- substitute(expr)
  eval(bquote(shiny::testServer(host, .(expr))), envir = parent.frame())
}

test_that("common subgroup heterogeneity is exposed, recorded and reproducible", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    session$setInputs(`meta_data-source` = "example",
      `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_data-event` = "tpos", `meta_data-n` = "npos",
      `meta_data-study` = "author", `meta_data-subgroup` = "alloc")
    choices <- as.character(output$`meta_analyse-choices`$html)
    expect_match(choices, "Subgroup heterogeneity", fixed = TRUE)
    session$setInputs(`meta_analyse-subgroup_tau` = "common")
    expect_identical(analyse$next_args()$subgroup_tau, "common")
    expect_match(as.character(output$`meta_analyse-ready`$html),
      "common subgroup Tau\u00b2", fixed = TRUE)
    session$setInputs(`meta_analyse-run` = 1)
    rec <- analyse$record()
    expect_identical(rec$engine_args$subgroup_tau, "common")
    expect_true(rec$value$meta$tau.common)
    expect_match(rec$code, 'subgroup_tau = "common"', fixed = TRUE)
    env <- new.env(parent = globalenv())
    suppressWarnings(eval(parse(text = paste(rec$data_code, rec$code,
      sep = "\n")), envir = env))
    expect_equal(env$fit$meta$tau2.w, rec$value$meta$tau2.w,
      tolerance = 1e-12)
  })
})

test_that("Run creates a canonical primary run record that later control changes cannot mutate", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_odds_ratio",
      `meta_data-structure` = "ratio_counts")
    session$setInputs(`meta_data-structure` = "ratio_counts")
    expect_true(data$ready())
    expect_false(analyse$fitted())
    session$setInputs(`meta_analyse-measure` = "OR", `meta_analyse-model` = "random")
    session$setInputs(`meta_analyse-run` = 1)
    expect_true(analyse$fitted())
    rec <- analyse$record()
    expect_s3_class(rec, "mp_run_record")
    expect_identical(rec$fun, "meta_ratio")
    expect_identical(rec$value$meta$k, 13L)
    expect_identical(rec$depends_on, "my_data")
    expect_identical(rec$mapping$n_c, "n_control")
    expect_match(rec$code, "^# random effects, Tau\u00b2 by REML, Knapp\u2013Hartung interval \\(package defaults\\)\nfit <- meta_ratio\\(my_data, tpos, npos, cpos, n_control, studylab = author\\)", perl = TRUE)
    expect_false(grepl('measure = "OR"', rec$code, fixed = TRUE))   # the default is not written
    expect_match(rec$data_code, "my_data$n_control <- my_data$cpos + my_data$cneg", fixed = TRUE)
    expect_true(length(rec$warnings) >= 1L)   # duplicate labels made unique
    expect_identical(names(records$list), c("my_data", "fit"))
    expect_false(analyse$changed())
    estimate_before <- rec$value$meta$TE.random

    # Change controls: the record, its value and its code are untouched; the
    # UI only reports that settings changed since the run.
    session$setInputs(`meta_analyse-measure` = "RR", `meta_analyse-model` = "fixed")
    expect_true(analyse$changed())
    expect_identical(analyse$record()$value$meta$TE.random, estimate_before)
    expect_identical(analyse$record()$code, rec$code)
    expect_identical(analyse$next_args()$measure, "RR")
    expect_match(as.character(output$`meta_analyse-ready`$html), "settings changed since the last run")

    # Re-running replaces the record with the new configuration.
    session$setInputs(`meta_analyse-run` = 2)
    expect_false(analyse$changed())
    expect_match(analyse$record()$code, 'measure = "RR"', fixed = TRUE)
    expect_match(analyse$record()$code, 'model = "fixed"', fixed = TRUE)
  })
})

test_that("a failed run leaves the previous successful result intact and creates no record", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_analyse-run` = 1)
    expect_true(analyse$fitted())
    first <- analyse$record()
    # Map the events role to a text column: the engine rejects it. (All role
    # controls are set because no browser is bound to populate the rest.)
    session$setInputs(`meta_data-event` = "author", `meta_data-n` = "npos", `meta_data-study` = "author")
    expect_true(data$ready())
    session$setInputs(`meta_analyse-run` = 2)
    expect_false(is.null(analyse$last_error()))
    expect_identical(analyse$record()$created, first$created)
    expect_identical(analyse$record()$value$meta$k, first$value$meta$k)
    expect_identical(analyse$run_count(), 1L)
    expect_match(as.character(output$`meta_analyse-ready`$html), "Analysis could not be completed")
    expect_match(as.character(output$`meta_analyse-ready`$html), "previous result below is unchanged")
    # Recovering the mapping and running again succeeds and clears the error.
    session$setInputs(`meta_data-event` = "tpos", `meta_data-n` = "npos", `meta_data-study` = "author")
    session$setInputs(`meta_analyse-run` = 3)
    expect_null(analyse$last_error())
    expect_identical(analyse$run_count(), 2L)
  })
})

test_that("generated code reproduces the fitted result and the headline matches the engine", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "normand_mean_difference",
      `meta_data-structure` = "mean_raw")
    session$setInputs(`meta_data-structure` = "mean_raw")
    session$setInputs(`meta_analyse-measure` = "SMD", `meta_analyse-tau_method` = "PM")
    session$setInputs(`meta_analyse-run` = 1)
    rec <- analyse$record()
    code <- paste(c("library(metapropul)", rec$data_code, rec$code), collapse = "\n")
    expect_silent(parse(text = code))
    env <- new.env(parent = globalenv())
    suppressWarnings(eval(parse(text = code), envir = env))
    expect_equal(env$fit$meta$TE.random, rec$value$meta$TE.random)
    expect_equal(env$fit$meta$tau2, rec$value$meta$tau2)
    expect_identical(env$fit$meta$k, rec$value$meta$k)
    expect_match(rec$code, 'measure = "SMD"', fixed = TRUE)
    expect_match(rec$code, 'tau_method = "PM"', fixed = TRUE)
    html <- as.character(output$`meta_analyse-result`$html)
    expect_match(html, metapropul:::.mp_headline(rec$value)$pooled, fixed = TRUE)
    expect_match(html, "Primary result")
    expect_match(html, "Summary table")
  })
})

test_that("the Analyse stage inherits the structure and does not offer it again", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    inherited <- as.character(output$`meta_analyse-inherited`$html)
    expect_match(inherited, "Proportion — events and totals", fixed = TRUE)
    expect_match(inherited, "Change in Data")
    choices <- as.character(output$`meta_analyse-choices`$html)
    expect_false(grepl("Data structure", choices, fixed = TRUE))
    expect_false(grepl("Proportion</option>|Ratio</option>", choices))
    expect_match(choices, "Transformation")
    expect_match(choices, 'id="meta_analyse-model"')
    session$setInputs(`meta_analyse-goto_data` = 1)
    expect_identical(session$userData$last_goto, "data")
    # Before data are mapped the readiness line says what is needed, in Data.
    session$setInputs(`meta_data-event` = "")
    expect_match(as.character(output$`meta_analyse-ready`$html), "Choose a column for: Events")
    expect_match(as.character(output$`meta_analyse-ready`$html), "in Data")
  })
})

test_that("exports produce files in the advertised formats from the frozen record", {
  skip_if_no_image_devices()
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  rec <- NULL
  run_stack({
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_analyse-run` = 1)
    rec <<- analyse$record()
    # testServer runs download handlers and returns the generated file path.
    for (format in c("pdf", "png", "svg", "tiff")) {
      session$setInputs(`meta_analyse-forest_format` = format)
      path <- output$`meta_analyse-download_forest`
      expect_match(path, paste0("metapropul-forest-\\d{4}-\\d{2}-\\d{2}\\.", format, "$"), perl = TRUE)
      expect_gt(file.size(path), 1000, label = format)
    }
    session$setInputs(`meta_analyse-table_format` = "csv")
    expect_identical(nrow(utils::read.csv(output$`meta_analyse-download_table`)), 13L)
    session$setInputs(`meta_analyse-table_format` = "docx")
    docx <- tryCatch(output$`meta_analyse-download_table`, error = function(e) NULL)
    if (!is.null(docx)) expect_gt(file.size(docx), 1000)
  })
  # The download handlers call these exact helpers on the frozen record.
  open_device <- metapropul:::.mp_open_plot_device
  height <- max(7, metapropul:::.mp_forest_height(rec$value) / 110)
  for (format in c("pdf", "png", "svg", "tiff")) {
    file <- tempfile(fileext = paste0(".", format))
    open_device(file, format, 11, height)
    suppressWarnings(metapropul::forest_meta(rec$value, title = NULL))
    grDevices::dev.off()
    expect_gt(file.size(file), 1000, label = format)
  }
  csv <- tempfile(fileext = ".csv")
  utils::write.csv(rec$value$table, csv, row.names = FALSE, na = "")
  expect_identical(nrow(utils::read.csv(csv)), 13L)
  docx <- tempfile(fileext = ".docx")
  r <- tryCatch(metapropul::table_meta(rec$value, save_as = "docx", filename = docx), error = function(e) e)
  if (!inherits(r, "error")) expect_gt(file.size(docx), 1000)
})

test_that("the shell unlocks Explore, Assess and Report only after a successful fit", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  env <- source_app(app_file())
  shiny::testServer(env$server, {
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    expect_false(state$fitted$meta)
    expect_identical(lengths(regmatches(as.character(output$stage_nav$html),
      gregexpr("mp-stage disabled", as.character(output$stage_nav$html)))), 3L)
    session$setInputs(`meta_analyse-run` = 1)
    session$flushReact()
    expect_true(state$fitted$meta)
    expect_false(grepl("mp-stage disabled", as.character(output$stage_nav$html), fixed = TRUE))
    expect_match(as.character(output$status_strip$html), "Fitted")
    expect_match(as.character(output$status_strip$html), "13 studies")
    # Umbrella mode is unaffected by a meta-analysis fit.
    session$setInputs(mode_click = "umbrella")
    expect_match(as.character(output$status_strip$html), "Not built")
  })
})

test_that("the Knapp-Hartung ad hoc correction is a model choice that reaches the engine and the code", {
  skip_on_cran()
  sp <- metapropul:::.mp_analysis_spec("ratio_counts")
  ids <- vapply(sp$choices, function(ch) ch$id, character(1))
  expect_true("hk_adhoc" %in% ids)
  ch <- sp$choices[[match("hk_adhoc", ids)]]
  expect_identical(ch$default, "none")
  expect_true(ch$show_if(list(model = "random", ci_method = "HK")))
  expect_false(ch$show_if(list(model = "random", ci_method = "classic")))
  expect_false(ch$show_if(list(model = "fixed", ci_method = "HK")))
  d <- metapropul:::.mp_choice_defaults(sp)
  expect_identical(d$hk_adhoc, "none")
})

test_that("forest customisation drives the preview, the download and the code from one set of controls", {
  skip_if_no_image_devices()
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  # Pure helpers.
  fit <- metapropul::meta_prop(metapropul::dat_bcg, "tpos", "npos", "author", duplicate_action = "make_unique")
  defaults <- metapropul::forest_labels(fit)
  style <- metapropul:::.mp_forest_style_from(list(fl_study = "Trial", fl_effect = "", show_weights = FALSE,
    digits_effect = 3, colour = "black", sort = "effect"), defaults)
  expect_identical(style, list(study = "Trial", weight = FALSE, digits = 3L, colour = "black", sort = "effect"))
  code <- metapropul:::.mp_forest_code(metapropul:::.mp_forest_call_args(style, title = "BCG"))
  expect_match(code, 'title = "BCG"', fixed = TRUE)
  expect_match(code, 'study = "Trial"', fixed = TRUE)
  expect_match(code, 'sort = "effect"', fixed = TRUE)
  expect_false(grepl("list(", code, fixed = TRUE))          # flat arguments only
  expect_silent(parse(text = code))
  expect_identical(metapropul:::.mp_forest_code(list()), "forest_meta(fit)")
  # The generated call runs and equals the direct call on the captured arguments.
  captured <- NULL
  testthat::local_mocked_bindings(.forest_draw = function(args) { captured <<- args; invisible(NULL) }, .package = "metapropul")
  suppressMessages(eval(parse(text = code)[[1L]]))
  expect_identical(captured$leftlabs[[1L]], "Trial"); expect_false(captured$print.w)
  expect_identical(captured$digits, 3L); expect_identical(captured$col.square, "black")
  expect_identical(captured$sortvar, fit$meta$TE)
  # In the module.
  run_stack({
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_analyse-run` = 1)
    expect_identical(analyse$forest_code(), "forest_meta(fit)")
    session$setInputs(`meta_analyse-fl_study` = "Trial", `meta_analyse-forest_show_weights` = FALSE,
      `meta_analyse-forest_sort` = "study", `meta_analyse-forest_colour` = "darkgreen",
      `meta_analyse-plot_title` = "BCG trials")
    # Nothing changes until "Apply changes" is clicked.
    expect_false(grepl("Trial", analyse$forest_code(), fixed = TRUE))
    session$setInputs(`meta_analyse-forest_apply` = 1)
    code <- analyse$forest_code()
    expect_match(code, 'study = "Trial"', fixed = TRUE)
    expect_match(code, "weight = FALSE", fixed = TRUE)
    expect_match(code, 'sort = "study"', fixed = TRUE)
    expect_match(code, 'colour = "darkgreen"', fixed = TRUE)
    expect_match(code, 'title = "BCG trials"', fixed = TRUE)
    expect_match(as.character(output$`meta_analyse-code_fit_panel`$html), 'study = "Trial"', fixed = TRUE)
    expect_match(as.character(output$`meta_analyse-forest_export_note`$html), "sized for 13 studies", fixed = TRUE)
    session$setInputs(`meta_analyse-forest_format` = "pdf")
    expect_gt(file.size(output$`meta_analyse-download_forest`), 1000)
    # Reset returns to the package defaults at once; a later Apply reads the controls again.
    session$setInputs(`meta_analyse-forest_reset` = 1)
    expect_false(grepl("Trial|weight = FALSE", analyse$forest_code()))
    session$setInputs(`meta_analyse-fl_study` = "Study", `meta_analyse-forest_apply` = 2)
    expect_match(analyse$forest_code(), 'study = "Study"', fixed = TRUE)
  })
})

test_that("the headline carries a one-sentence reading of the pooled result", {
  d <- metapropul::dat_bcg; d$ncon <- d$cpos + d$cneg
  fit <- metapropul::meta_ratio(d, tpos, npos, cpos, ncon, studylab = author, duplicate_action = "make_unique")
  txt <- metapropul:::.mp_interpretation(fit)
  expect_match(txt, "^Lower odds of the event in the experimental group on average; the 95% CI excludes the null\\.")
  expect_match(txt, "prediction interval includes the null")
  fixed <- metapropul::meta_ratio(d, tpos, npos, cpos, ncon, studylab = author,
    duplicate_action = "make_unique", model = "fixed")
  expect_false(grepl("prediction interval", metapropul:::.mp_interpretation(fixed)))
  prop <- metapropul::meta_prop(metapropul::dat_bcg, tpos, npos, studylab = author, duplicate_action = "make_unique")
  expect_match(metapropul:::.mp_interpretation(prop), "^Pooled prevalence [0-9.]+% across 13 studies\\. A new study")
})
