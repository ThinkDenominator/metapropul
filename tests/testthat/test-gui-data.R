# The app's tests are long-running and need 'shiny'. To keep R CMD check on
# CRAN within its 10-minute limit they are skipped there; they run locally
# and on GitHub Actions.
testthat::skip_on_cran()

# Milestone M1: the D3 Data stage (Import -> Map -> Inspect).
# Equivalence with the legacy interface is tested for imported values,
# mappings passed toward the engine, templates and validation semantics.

structures <- metapropul:::.mp_structures
structure <- metapropul:::.mp_structure
examples <- metapropul:::.mp_examples
load_example <- metapropul:::.mp_load_example
read_data <- metapropul:::.mp_read_data
template <- metapropul:::.mp_template
missing_mappings <- metapropul:::.mp_missing_mappings
reconcile <- metapropul:::.mp_reconcile_mapping
mapping_args <- metapropul:::.mp_mapping_args
prepare <- metapropul:::.mp_prepare_data
inspect <- metapropul:::.mp_inspect

# The retired first-generation interface is kept as a test fixture only: it is
# the oracle for the engine-call equivalence tests below.
legacy_app_file <- function() testthat::test_path("fixtures", "legacy-app.R")
app_file <- function() {
  f <- system.file("shiny", "metapropul", "app.R", package = "metapropul")
  if (!nzchar(f)) f <- testthat::test_path("..", "..", "inst", "shiny", "metapropul", "app.R")
  f
}
source_app <- function(file) {
  env <- new.env(parent = globalenv())
  sys.source(file, envir = env)
  env
}
write_csv <- function(df, name, sep = ",") {
  path <- file.path(tempdir(), name)
  utils::write.table(df, path, sep = sep, row.names = FALSE, qmethod = "double")
  path
}
upload <- function(path) list(name = basename(path), datapath = path, size = file.size(path), type = "")

# ---- Structures and roles ---------------------------------------------------
test_that("every structure has required roles with engine arguments and the common optional roles", {
  skip_on_cran()
  meta <- structures("meta")
  expect_length(meta, 12L)
  for (s in meta) {
    required <- Filter(function(r) r$required, s$roles)
    expect_gt(length(required), 0L, label = s$id)
    expect_true(all(vapply(required, function(r) nzchar(r$arg), logical(1))), label = s$id)
    ids <- vapply(s$roles, `[[`, character(1), "id")
    expect_true(all(c("study", "subgroup", "order_by") %in% ids), label = s$id)
    expect_false(any(duplicated(ids)), label = s$id)
  }
  umbrella <- structures("umbrella")
  expect_identical(vapply(umbrella, `[[`, character(1), "dataset"), c("reviews", "overlap", "primary"))
})

# ---- Equivalence: imported values -------------------------------------------
test_that("D3 reader imports the same values as the legacy reader for csv, semicolon, tab and xlsx", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  legacy <- source_app(legacy_app_file())
  df <- data.frame(`Study name` = c("A", "B, Inc.", "C"), events = c(1L, NA, 3L),
    n = c(10, 20, 30), check.names = FALSE)
  files <- list(
    list(path = write_csv(df, "equiv.csv"), sep = ","),
    list(path = write_csv(df, "semicolon.csv", sep = ";"), sep = ";"),
    list(path = write_csv(df, "tab.txt", sep = "\t"), sep = "\t")
  )
  shiny::testServer(legacy$server, {
    for (f in files) {
      legacy_value <- read_uploaded_file(upload(f$path), header = TRUE, separator = f$sep)
      app_value <- read_data(f$path, basename(f$path), header = TRUE, separator = f$sep)
      expect_identical(app_value, legacy_value, label = f$path)
      expect_identical(names(app_value), c("Study name", "events", "n"))
    }
    # Error text is unchanged for unsupported files.
    bad <- write_csv(df, "bad.json")
    expect_error(read_data(bad, "bad.json"), "Upload a .csv, .xls, or .xlsx file.", fixed = TRUE)
    expect_error(read_uploaded_file(upload(bad)), "Upload a .csv, .xls, or .xlsx file.", fixed = TRUE)
  })
  if (requireNamespace("writexl", quietly = TRUE) && requireNamespace("readxl", quietly = TRUE)) {
    xlsx <- file.path(tempdir(), "equiv.xlsx")
    writexl::write_xlsx(df, xlsx)
    shiny::testServer(legacy$server, {
      expect_identical(read_data(xlsx, "equiv.xlsx"), read_uploaded_file(upload(xlsx)))
    })
  }
})

# ---- Equivalence: examples, mappings and the data passed toward the engine --
test_that("bundled examples give the same data and engine arguments as the legacy interface", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  legacy <- source_app(legacy_app_file())
  ex <- examples()
  shiny::testServer(legacy$server, {
    for (i in seq_along(ex)) {
      legacy_name <- names(legacy$sample_specs)[[i]]
      session$setInputs(data_source = "example", sample = legacy_name)
      spec <- legacy$sample_specs[[legacy_name]]
      session$setInputs(analysis_type = spec$type)
      # Legacy maps the example through its defaults; feed those as inputs.
      fields <- setdiff(names(spec), c("dataset", "type", "derive_control_total"))
      for (field in fields) {
        if (field == "subgroup") next  # legacy never preselects a subgroup
        do.call(session$setInputs, stats::setNames(list(spec[[field]]), field))
      }
      session$setInputs(subgroup = "", model = "random", tau_method = "REML", ci_method = "HK",
        prediction = TRUE, prop_sm = "PLOGIT", prop_pool = "inverse", prop_incr = 0.5,
        prop_method_incr = "only0", ratio_input = "raw", ratio_measure = "OR",
        mean_input = "raw", mean_measure = "MD")
      legacy_args <- analysis_call()$args

      loaded <- load_example(names(ex)[[i]])
      s <- structure(loaded$spec$structure)
      m <- reconcile(loaded$spec$mapping, s, names(loaded$data))
      app_args <- mapping_args(m, s)

      expect_identical(loaded$data, legacy_args$data, label = legacy_name)
      for (arg in names(app_args)) {
        expect_identical(app_args[[arg]], legacy_args[[arg]], label = paste(legacy_name, arg))
      }
      # Nothing that the legacy call maps from columns is missing in D3.
      legacy_column_args <- setdiff(names(legacy_args), c("data", "model", "tau_method", "ci_method",
        "prediction_interval", "sm", "pool_method", "incr", "method_incr", "measure", "effect_scale",
        "backtransform", "irscale", "irunit"))
      legacy_column_args <- legacy_column_args[!vapply(legacy_args[legacy_column_args], is.null, logical(1))]
      expect_setequal(names(app_args), legacy_column_args)
      expect_match(loaded$code, "my_data <- metapropul::", fixed = TRUE)
    }
  })
})

test_that("mapping roles map to the same engine argument names as the legacy analysis_call for every structure", {
  skip_on_cran()
  legacy_expected <- list(
    prop_counts = c("event", "n"), ratio_counts = c("event.e", "n.e", "event.c", "n.c"),
    ratio_ci = c("effect", "lower", "upper"), ratio_log_se = c("effect", "se"),
    mean_raw = c("mean.e", "sd.e", "n.e", "mean.c", "sd.c", "n.c"),
    mean_ci = c("effect", "lower", "upper"), mean_se = c("effect", "se"),
    generic_se = c("effect", "se"), generic_variance = c("effect", "variance"),
    generic_ci = c("effect", "lower", "upper"), cor = c("cor", "n"), rate = c("event", "time")
  )
  for (id in names(legacy_expected)) {
    s <- structure(id)
    required <- Filter(function(r) r$required, s$roles)
    expect_identical(vapply(required, `[[`, character(1), "arg"), legacy_expected[[id]], label = id)
  }
  # Umbrella datasets use the umbrella_review / study_overlap /
  # diagnose_umbrella_primary argument names.
  expect_identical(vapply(structure("umbrella_reviews")$roles, `[[`, character(1), "arg")[1:5],
    c("outcome", "review", "effect", "lower", "upper"))
  expect_identical(vapply(structure("umbrella_overlap")$roles, `[[`, character(1), "arg"),
    c("review", "study", "outcome", "included"))
  expect_identical(vapply(structure("umbrella_primary")$roles, `[[`, character(1), "arg"),
    c("outcome", "review", "study", "effect", "lower", "upper", "participants"))
})

# ---- Equivalence: templates and column guide --------------------------------
test_that("templates carry the same headers as the legacy input schema, in the same order", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  legacy <- source_app(legacy_app_file())
  cases <- list(
    list(id = "prop_counts", type = "Proportion"),
    list(id = "ratio_counts", type = "Ratio", ratio_input = "raw"),
    list(id = "ratio_ci", type = "Ratio", ratio_input = "effect"),
    list(id = "ratio_log_se", type = "Ratio", ratio_input = "log_se"),
    list(id = "mean_raw", type = "Continuous", mean_input = "raw"),
    list(id = "mean_ci", type = "Continuous", mean_input = "effect"),
    list(id = "mean_se", type = "Continuous", mean_input = "effect_se"),
    list(id = "generic_se", type = "Generic effect", uncertainty_type = "se"),
    list(id = "generic_variance", type = "Generic effect", uncertainty_type = "variance"),
    list(id = "generic_ci", type = "Generic effect", uncertainty_type = "ci"),
    list(id = "cor", type = "Correlation"),
    list(id = "rate", type = "Incidence rate")
  )
  shiny::testServer(legacy$server, {
    for (case in cases) {
      inputs <- case[setdiff(names(case), "id")]
      names(inputs)[names(inputs) == "type"] <- "analysis_type"
      do.call(session$setInputs, inputs)
      schema <- input_schema()
      legacy_headers <- c(schema$optional, schema$required)
      app <- template(case$id)
      expect_identical(names(app), legacy_headers, label = case$id)
      expect_identical(nrow(app), 2L)
      expect_identical(structure(case$id)$note, schema$note, label = case$id)
    }
  })
  expect_identical(names(template("umbrella_reviews")), c("outcome", "review", "effect", "lower",
    "upper", "measure", "studies", "participants", "i2", "p_value", "year", "quality", "certainty"))
  expect_identical(names(template("umbrella_overlap")), c("review", "primary_study", "outcome", "included"))
  expect_identical(names(template("umbrella_primary")), c("outcome", "review", "primary_study",
    "effect", "lower", "upper", "participants"))
})

# ---- Equivalence: validation semantics --------------------------------------
test_that("D3 missing-mapping semantics are identical to the qualified legacy helper", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  legacy <- source_app(legacy_app_file())
  ids <- c(event = "Events", n = "Total sample", study = "Study label")
  inputs <- list(
    list(event = "", n = "npos", study = "author"),
    list(event = "tpos", n = NULL, study = ""),
    list(event = "tpos", n = "npos", study = "author"),
    list()
  )
  for (inp in inputs) {
    expect_identical(missing_mappings(inp, ids), legacy$missing_mappings(inp, ids))
  }
  expect_identical(conditionMessage(metapropul:::.mp_mapping_error(c("Events", "Total sample"))),
    conditionMessage(legacy$mapping_error(c("Events", "Total sample"))))
})

# ---- Pure helpers: reconcile, prepare, inspect ------------------------------
test_that("reconcile keeps only roles of the structure and columns of the data, never the first column", {
  skip_on_cran()
  s <- structure("prop_counts")
  columns <- c("author", "tpos", "npos")
  m <- reconcile(list(event = "tpos", n = "gone", study = "author", bogus = "x"), s, columns)
  expect_identical(m$event, "tpos")
  expect_identical(m$n, "")
  expect_identical(m$study, "author")
  expect_null(m$bogus)
  expect_identical(m$subgroup, "")
  empty <- reconcile(list(), s, columns)
  expect_true(all(vapply(empty, identical, logical(1), "")))
})

test_that("row order is the only data-stage transformation and is recorded as code", {
  skip_on_cran()
  df <- data.frame(study = c("b", "a", "c"), year = c(2001, 1999, 2010), e = 1:3)
  none <- prepare(df, list(order_by = ""))
  expect_identical(none$data, df)
  expect_identical(none$code, character())
  sorted <- prepare(df, list(order_by = "year"))
  expect_identical(sorted$data$study, c("a", "b", "c"))
  expect_identical(sorted$code, 'my_data <- my_data[order(my_data[["year"]]), ]')
  env <- new.env(); env$my_data <- df
  eval(parse(text = sorted$code), envir = env)
  expect_identical(env$my_data, sorted$data)
})

test_that("inspection reports structural facts only: counts, types, missing, mismatch, duplicates", {
  skip_on_cran()
  s <- structure("prop_counts")
  df <- data.frame(
    `study name` = c("Alpha", "Beta", "Alpha", "Delta"),
    events = c(1, NA, 2.5, 50), total = c(10, 20, 30, 40), note = c("x", "y", "z", "w"),
    check.names = FALSE)
  insp <- inspect(df, list(event = "events", n = "total", study = "study name"), s)
  expect_identical(insp$rows, 4L); expect_identical(insp$columns, 4L)
  expect_true(insp$ready)
  tbl <- insp$table
  expect_identical(tbl$column[tbl$role == "Events"], "events")
  expect_identical(tbl$missing[tbl$role == "Events"], 1L)
  expect_identical(tbl$incompatible[tbl$role == "Events"], 1L)   # 2.5 is not a count
  expect_identical(tbl$type[tbl$role == "Total sample"], "integer")
  expect_identical(insp$duplicates, 1L)
  expect_match(insp$checks, "1 row where events exceed the total", all = FALSE)
  expect_false(any(grepl("valid|good|poor", unlist(insp), ignore.case = TRUE)))

  # Negative counts, zero totals, blank labels and a "non-events" column mapped as a total are called out.
  df2 <- data.frame(study = c("A", "", "C"), events = c(-1, 2, 3), cneg = c(0, 10, 10))
  insp2 <- inspect(df2, list(event = "events", n = "cneg", study = "study"), s)
  expect_match(insp2$checks, "1 row where Events is negative", all = FALSE)
  expect_match(insp2$checks, "1 row where Total sample is zero or negative", all = FALSE)
  expect_match(insp2$checks, "1 row with a blank study label", all = FALSE)
  expect_match(insp2$checks, "count of non-events", all = FALSE)

  # Text in a numeric role is counted as a mismatch, not an error.
  wrong <- inspect(df, list(event = "note", n = "total"), s)
  expect_identical(wrong$table$incompatible[wrong$table$role == "Events"], 4L)
  expect_true(wrong$ready)

  # Unmapped required roles are named with their labels.
  partial <- inspect(df, list(event = "events"), s)
  expect_false(partial$ready)
  expect_identical(partial$unmapped, "Total sample")
})

# ---- Module qualification ----------------------------------------------------
module_server <- metapropul:::.mp_data_server
run_module <- function(expr, structures_ = structures("meta"), examples_ = examples(), ...) {
  shiny::testServer(module_server, args = list(structures = structures_, examples = examples_, ...),
    expr = expr)
}

test_that("example data arrive mapped as the legacy interface maps them, with subgroup never preselected", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  shiny::testServer(module_server, args = list(structures = structures("meta"), examples = examples()), {
    session$setInputs(source = "example", example = "bcg_proportion", structure = "prop_counts")
    expect_identical(dataset()$name, "dat_bcg")
    expect_true(ready())
    expect_identical(args(), list(event = "tpos", n = "npos", studylab = "author"))
    expect_identical(mapping()$subgroup, "")
    expect_identical(record()$stage, "data")
    expect_identical(record()$code, "my_data <- metapropul::dat_bcg")
    # The odds-ratio example switches the structure and derives the control total.
    session$setInputs(example = "bcg_odds_ratio")
    session$setInputs(structure = "ratio_counts")
    expect_identical(structure()$id, "ratio_counts")
    expect_identical(args()$n.c, "n_control")
    expect_match(record()$code, "my_data$n_control <- my_data$cpos + my_data$cneg", fixed = TRUE)
    expect_true("n_control" %in% names(record()$value))
  })
})

test_that("uploads start with every required role unmapped and become ready only when mapped", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  path <- write_csv(template("prop_counts"), "correct-template.csv")
  shiny::testServer(module_server, args = list(structures = structures("meta"), examples = examples()), {
    session$setInputs(source = "upload", structure = "prop_counts", header = TRUE, separator = ",")
    session$setInputs(upload = upload(path))
    expect_identical(dataset()$name, "correct-template.csv")
    expect_false(ready())
    expect_identical(inspection()$unmapped, c("Events", "Total sample"))
    expect_identical(args(), list())
    html <- as.character(output$inspect$html)
    expect_match(html, "Choose a column for: Events, Total sample.", fixed = TRUE)
    # Map the required roles (the template's own column names); optional left absent.
    session$setInputs(event = "event", n = "n")
    expect_true(ready())
    expect_identical(args(), list(event = "event", n = "n"))
    expect_match(record()$code, 'my_data <- read.csv("correct-template.csv", header = TRUE, check.names = FALSE)', fixed = TRUE)
    # Mapping changes reconfigure the next analysis but never rewrite the data record.
    code_before <- record()$code
    session$setInputs(study = "study", subgroup = "subgroup")
    expect_identical(args(), list(event = "event", n = "n", studylab = "study", subgroup = "subgroup"))
    expect_identical(record()$code, code_before)
    session$setInputs(event = "")
    expect_false(ready())
  })
})

test_that("a wrong template is tolerated structurally and reported as mismatches, not rejected", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  path <- write_csv(template("umbrella_reviews"), "wrong-template.csv")
  shiny::testServer(module_server, args = list(structures = structures("meta"), examples = examples()), {
    session$setInputs(source = "upload", structure = "prop_counts", header = TRUE, separator = ",")
    session$setInputs(upload = upload(path))
    expect_false(ready())
    session$setInputs(event = "review", n = "outcome")
    insp <- inspection()
    expect_true(insp$ready)
    expect_identical(insp$table$incompatible[insp$table$role == "Events"], 2L)
    expect_match(as.character(output$inspect$html), "mp-flag")
  })
})

test_that("missing values, awkward names, long and duplicate labels are handled and reported", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  long <- paste(rep("Very long study label", 8), collapse = " ")
  df <- data.frame(
    `Study (first author, year)` = c(long, "Short", "Short"),
    `Events (n)` = c(5, NA, 7), `Total N` = c(50, 60, NA), check.names = FALSE)
  path <- write_csv(df, "awkward names.csv")
  shiny::testServer(module_server, args = list(structures = structures("meta"), examples = examples()), {
    session$setInputs(source = "upload", structure = "prop_counts", header = TRUE, separator = ",")
    session$setInputs(upload = upload(path))
    expect_identical(names(record()$value), c("Study (first author, year)", "Events (n)", "Total N"))
    session$setInputs(event = "Events (n)", n = "Total N", study = "Study (first author, year)")
    insp <- inspection()
    expect_true(insp$ready)
    expect_identical(insp$missing_required, 2L)
    expect_identical(insp$duplicates, 1L)
    expect_identical(args(), list(event = "Events (n)", n = "Total N", studylab = "Study (first author, year)"))
    preview <- as.character(output$preview$html)
    expect_match(preview, long, fixed = TRUE)
    expect_match(preview, 'title="Events (n)"', fixed = TRUE)
    expect_match(preview, "STUDY LABEL|Study label")
  })
})

test_that("changing the data structure keeps compatible mappings and drops the rest", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  shiny::testServer(module_server, args = list(structures = structures("meta"), examples = examples()), {
    session$setInputs(source = "example", example = "bcg_proportion", structure = "prop_counts")
    expect_identical(mapping()$study, "author")
    session$setInputs(structure = "rate")
    expect_identical(structure()$id, "rate")
    expect_identical(mapping()$study, "author")
    expect_identical(mapping()$event, "tpos")   # same role id exists in both structures
    expect_identical(mapping()$person_time, "")
    expect_false(ready())
    expect_identical(inspection()$unmapped, "Person-time")
  })
})

test_that("row order is an explicit optional mapping, applied to the record with its code", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  shiny::testServer(module_server, args = list(structures = structures("meta"), examples = examples()), {
    session$setInputs(source = "example", example = "bcg_proportion", structure = "prop_counts")
    unsorted <- record()$value$year
    session$setInputs(order_by = "year")
    expect_identical(record()$value$year, sort(unsorted))
    expect_match(record()$code, 'my_data <- my_data[order(my_data[["year"]]), ]', fixed = TRUE)
    expect_false("order_by" %in% names(args()))
    session$setInputs(order_by = "")
    expect_identical(record()$value$year, unsorted)
  })
})

test_that("switching source clears the previous dataset so it cannot be analysed under a new label", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  shiny::testServer(module_server, args = list(structures = structures("meta"), examples = examples()), {
    session$setInputs(source = "example", example = "bcg_proportion", structure = "prop_counts")
    expect_false(is.null(dataset()))
    session$setInputs(source = "upload")
    expect_null(dataset())
    expect_null(record())
    expect_false(ready())
  })
})

test_that("umbrella datasets use a fixed structure and the umbrella argument names", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  path <- write_csv(template("umbrella_reviews"), "reviews.csv")
  shiny::testServer(module_server, args = list(structures = structures("umbrella")[1],
    fixed_structure = "umbrella_reviews", symbol = "umbrella_data", row_noun = "results"), {
    session$setInputs(source = "upload", header = TRUE, separator = ",")
    session$setInputs(upload = upload(path))
    expect_identical(structure()$id, "umbrella_reviews")
    expect_false(ready())
    session$setInputs(outcome = "outcome", review = "review", effect = "effect", lower = "lower", upper = "upper",
      quality = "quality")
    expect_true(ready())
    expect_identical(args(), list(outcome = "outcome", review = "review", effect = "effect",
      lower = "lower", upper = "upper", quality = "quality"))
    expect_match(record()$code, "umbrella_data <- read.csv", fixed = TRUE)
  })
})

# ---- Shell: modes keep separate data; status strip reflects the active mode --
test_that("switching mode retains each mode's own data and never reinterprets it", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  env <- source_app(app_file())
  shiny::testServer(env$server, {
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    expect_identical(data$meta$dataset()$name, "dat_bcg")
    expect_match(as.character(output$status_strip$html), "dat_bcg")
    expect_match(as.character(output$status_strip$html), "all required roles mapped")

    session$setInputs(mode_click = "umbrella")
    expect_identical(state$mode, "umbrella")
    expect_null(data$umbrella_reviews$dataset())
    strip <- as.character(output$status_strip$html)
    expect_match(strip, "no review results")
    expect_false(grepl("dat_bcg", strip, fixed = TRUE))

    session$setInputs(mode_click = "meta")
    expect_identical(data$meta$dataset()$name, "dat_bcg")
    expect_true(data$meta$ready())
    expect_match(as.character(output$status_strip$html), "dat_bcg")
    # Nothing is fitted in M1: downstream stages stay locked in both modes.
    expect_false(state$fitted$meta); expect_false(state$fitted$umbrella)
  })
})

test_that("D3 Data stage reuses the run-record infrastructure and the legacy GUI is untouched", {
  skip_on_cran()
  app <- paste(readLines(app_file(), warn = FALSE), collapse = "\n")
  expect_match(app, '".mp_data_server"', fixed = TRUE)
  expect_true(exists(".mp_run_record", envir = asNamespace("metapropul")))
  expect_match(deparse(body(metapropul:::.mp_data_server)) |> paste(collapse = ""), ".mp_run_record", fixed = TRUE)
  expect_null(formals(metapropul_app)$design)   # one interface: no design switch
  expect_identical(eval(formals(metapropul_app)$viewer), c("auto", "browser", "dialog", "pane"))
})

# ---- Umbrella-review example data (bundled trio) ----------------------------
test_that("the bundled umbrella example tables are internally consistent", {
  key <- function(d) paste(d$review, d$outcome)
  expect_identical(nrow(umbrella_reviews), 5L)
  expect_false(anyDuplicated(key(umbrella_reviews)) > 0)
  expect_true(all(key(umbrella_overlap) %in% key(umbrella_reviews)))
  expect_true(all(key(umbrella_primary) %in% key(umbrella_reviews)))
  expect_setequal(unique(umbrella_overlap$primary_study), unique(umbrella_primary$primary_study))
  # Membership counts equal the reported number of studies per result.
  counts <- table(key(umbrella_overlap))
  expect_identical(unname(as.integer(counts[key(umbrella_reviews)])), as.integer(umbrella_reviews$studies))
  expect_true(all(umbrella_primary$lower <= umbrella_primary$effect & umbrella_primary$effect <= umbrella_primary$upper))
  expect_true(is.logical(umbrella_overlap$included) && all(umbrella_overlap$included))
  # The trio runs through the engine without pooling anything.
  umb <- umbrella_review(umbrella_reviews, "outcome", "review", "effect", "lower", "upper",
    studies = "studies", participants = "participants", i2 = "i2", p_value = "p_value",
    pred_lower = "pred_lower", pred_upper = "pred_upper", year = "year",
    quality = "quality", risk_of_bias = "risk_of_bias")
  expect_identical(nrow(umb$results), 5L)
  ov <- study_overlap(umbrella_overlap, "review", "primary_study", outcome = "outcome")
  expect_s3_class(ov, "umbrella_overlap")
})

test_that("umbrella examples load with complete mappings and the meta examples are unchanged", {
  expect_identical(names(examples()), names(examples("meta")))
  expect_identical(names(examples("umbrella")), c("umbrella_reviews", "umbrella_overlap", "umbrella_primary"))
  expect_identical(names(examples("all")), c(names(examples("meta")), names(examples("umbrella"))))
  for (id in names(examples("umbrella"))) {
    loaded <- load_example(id, symbol = "umbrella_data")
    s <- structure(loaded$spec$structure, mode = "umbrella")
    m <- reconcile(loaded$spec$mapping, s, names(loaded$data))
    required <- vapply(Filter(function(r) isTRUE(r$required), s$roles), `[[`, character(1), "id")
    expect_true(all(nzchar(unlist(m[required]))), label = id)
    expect_identical(loaded$data, as.data.frame(get(id, envir = asNamespace("metapropul"))), label = id)
    expect_match(loaded$code, sprintf("^umbrella_data <- metapropul::%s$", id))
  }
  # `included` lists only included studies and must stay unmapped by default.
  ov <- load_example("umbrella_overlap")
  expect_identical(reconcile(ov$spec$mapping, structure("umbrella_overlap", mode = "umbrella"),
    names(ov$data))$included, "")
})

test_that("the umbrella Data modules preload the example tables and the engine accepts them", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  us <- structures("umbrella")
  ex <- examples("umbrella")
  shiny::testServer(metapropul:::.mp_data_server,
    args = list(structures = us[1], examples = ex["umbrella_reviews"], fixed_structure = "umbrella_reviews",
      symbol = "umbrella_data", row_noun = "results"), {
    session$setInputs(source = "example", example = "umbrella_reviews")
    expect_identical(dataset()$name, "umbrella_reviews")
    expect_identical(dataset()$rows, 5L)
    expect_length(missing_mappings(mapping(), c(outcome = "Outcome", review = "Review", effect = "Reported effect",
      lower = "Lower 95% CI", upper = "Upper 95% CI")), 0L)
    expect_true(ready())
    expect_match(record()$code, "umbrella_data <- metapropul::umbrella_reviews", fixed = TRUE)
  })
})
