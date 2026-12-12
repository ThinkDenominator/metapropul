# The app's tests are long-running and need 'shiny'. To keep R CMD check on
# CRAN within its 10-minute limit they are skipped there; they run locally
# and on GitHub Actions.
testthat::skip_on_cran()

# Milestone M5: the D3 umbrella-review workflow (Build and Assess). Legacy
# equivalence where legacy behaviour is valid; engine truth for the GRADE
# judgements and the diagnostics-aware credibility classification, which the
# legacy interface exposed incompletely (documented exceptions).

`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x
structures <- metapropul:::.mp_structures
deps <- metapropul:::.mp_umbrella_dependencies()

# The retired first-generation interface is kept as a test fixture only: it is
# the oracle for the engine-call equivalence tests below.
legacy_app_file <- function() testthat::test_path("fixtures", "legacy-app.R")
app_file <- function() {
  f <- system.file("shiny", "metapropul", "app.R", package = "metapropul")
  if (!nzchar(f)) f <- testthat::test_path("..", "..", "inst", "shiny", "metapropul", "app.R")
  f
}
source_app <- function(file) { env <- new.env(parent = globalenv()); sys.source(file, envir = env); env }
upload <- function(path) list(name = basename(path), datapath = path, size = file.size(path), type = "")
flat <- function(x) gsub("\\s+\\)", ")", gsub("\\s+", " ", x))

# ---- Fixtures: two outcomes, three reviews, overlapping primary studies --------------
fixture <- local({
  dir <- file.path(tempdir(), "mp-umbrella"); dir.create(dir, showWarnings = FALSE)
  reviews <- data.frame(
    outcome = c("Mortality", "Mortality", "Mortality", "Readmission", "Readmission"),
    review = c("Smith 2021", "Jones 2019", "Lee 2023", "Smith 2021", "Lee 2023"),
    effect = c(0.80, 0.92, 0.78, 1.10, 1.25), lower = c(0.68, 0.78, 0.70, 0.95, 1.05), upper = c(0.94, 1.08, 0.87, 1.27, 1.49),
    measure = "RR", studies = c(12L, 8L, 15L, 6L, 9L), participants = c(5400, 3200, 8100, 1900, 2600),
    i2 = c(42, 58, 35, 61, 20), p_value = c(0.004, 0.23, 2e-7, 0.2, 0.012),
    pred_lower = c(0.55, 0.60, 0.62, 0.70, 0.90), pred_upper = c(1.15, 1.40, 0.98, 1.70, 1.75),
    year = c(2021L, 2019L, 2023L, 2021L, 2023L), quality = c("High", "Moderate", "High", "Low", "Moderate"),
    risk_of_bias = c("Low", "Some concerns", "Low", "High", "Low"), certainty = c("Moderate", "Low", "High", "Low", "Moderate"),
    rob_grade = c("not_serious", "serious", "not_serious", "very_serious", "serious"),
    stringsAsFactors = FALSE)
  studies <- paste0("S", 1:20)
  overlap <- rbind(
    data.frame(review = "Smith 2021", primary_study = studies[1:12], outcome = "Mortality"),
    data.frame(review = "Jones 2019", primary_study = studies[c(1:5, 13:15)], outcome = "Mortality"),
    data.frame(review = "Lee 2023", primary_study = studies[c(1:8, 13:19)], outcome = "Mortality"),
    data.frame(review = "Smith 2021", primary_study = studies[1:6], outcome = "Readmission"),
    data.frame(review = "Lee 2023", primary_study = studies[c(1:5, 16:19)], outcome = "Readmission"))
  overlap$included <- TRUE
  set.seed(11)
  primary <- do.call(rbind, lapply(split(overlap, list(overlap$outcome, overlap$review), drop = TRUE), function(g) {
    k <- nrow(g); base <- if (g$outcome[1] == "Mortality") log(0.8) else log(1.15)
    se <- stats::runif(k, 0.08, 0.35); yi <- stats::rnorm(k, base, 0.15 + se)
    data.frame(outcome = g$outcome, review = g$review, primary_study = g$primary_study,
      effect = round(exp(yi), 3), lower = round(exp(yi - 1.96 * se), 3), upper = round(exp(yi + 1.96 * se), 3),
      participants = round(1 / se^2 * 20))
  }))
  rownames(primary) <- NULL
  paths <- list(reviews = file.path(dir, "reviews.csv"), overlap = file.path(dir, "overlap.csv"), primary = file.path(dir, "primary.csv"))
  utils::write.csv(reviews, paths$reviews, row.names = FALSE)
  utils::write.csv(overlap, paths$overlap, row.names = FALSE)
  utils::write.csv(primary, paths$primary, row.names = FALSE)
  list(reviews = reviews, overlap = overlap, primary = primary, paths = paths)
})
review_mapping <- list(outcome = "outcome", review = "review", effect = "effect", lower = "lower", upper = "upper",
  measure = "measure", studies = "studies", participants = "participants", i2 = "i2", p_value = "p_value",
  quality = "quality", certainty = "certainty", pred_lower = "pred_lower", pred_upper = "pred_upper",
  year = "year", risk_of_bias = "risk_of_bias")
legacy_mapping <- review_mapping[c("outcome", "review", "effect", "lower", "upper", "measure", "studies", "participants", "i2", "p_value", "quality", "certainty")]

host <- function(input, output, session) {
  records <- shiny::reactiveValues(list = list())
  session$userData$goto_stage <- function(stage) NULL
  us <- structures("umbrella")
  data <- list(
    reviews = metapropul:::.mp_data_server("umbrella_reviews", structures = us[1], fixed_structure = "umbrella_reviews", symbol = "umbrella_data", row_noun = "results"),
    overlap = metapropul:::.mp_data_server("umbrella_overlap", structures = us[2], fixed_structure = "umbrella_overlap", symbol = "overlap_data", row_noun = "memberships"),
    primary = metapropul:::.mp_data_server("umbrella_primary", structures = us[3], fixed_structure = "umbrella_primary", symbol = "primary_data", row_noun = "studies"))
  build <- metapropul:::.mp_umbrella_build_server("umbrella_build", data = data$reviews, records = records, symbol = "umbrella_data")
  assess <- metapropul:::.mp_umbrella_assess_server("umbrella_assess", data = data, records = records)
  NULL
}
run_stack <- function(expr) { expr <- substitute(expr); eval(bquote(shiny::testServer(host, .(expr))), envir = parent.frame()) }
load_reviews <- function(session, mapping = review_mapping) {
  session$setInputs(`umbrella_reviews-source` = "upload", `umbrella_reviews-header` = TRUE, `umbrella_reviews-separator` = ",")
  session$setInputs(`umbrella_reviews-upload` = upload(fixture$paths$reviews))
  # Roles not in `mapping` are explicitly unmapped so a later call can narrow the mapping.
  full <- stats::setNames(as.list(rep("", length(review_mapping))), names(review_mapping))
  full[names(mapping)] <- mapping
  do.call(session$setInputs, stats::setNames(full, paste0("umbrella_reviews-", names(full))))
}
load_overlap <- function(session) {
  session$setInputs(`umbrella_overlap-source` = "upload", `umbrella_overlap-header` = TRUE, `umbrella_overlap-separator` = ",")
  session$setInputs(`umbrella_overlap-upload` = upload(fixture$paths$overlap))
  # The inclusion indicator is deliberately left unmapped: the engine treats every
  # absent review--study cell as structurally missing once an indicator is mapped,
  # so a file listing only included studies would report CCA = 100%.
  session$setInputs(`umbrella_overlap-review` = "review", `umbrella_overlap-primary_study` = "primary_study",
    `umbrella_overlap-outcome` = "outcome")
}
load_primary <- function(session) {
  session$setInputs(`umbrella_primary-source` = "upload", `umbrella_primary-header` = TRUE, `umbrella_primary-separator` = ",")
  session$setInputs(`umbrella_primary-upload` = upload(fixture$paths$primary))
  session$setInputs(`umbrella_primary-outcome` = "outcome", `umbrella_primary-review` = "review", `umbrella_primary-primary_study` = "primary_study",
    `umbrella_primary-effect` = "effect", `umbrella_primary-lower` = "lower", `umbrella_primary-upper` = "upper", `umbrella_primary-participants` = "participants")
}
build_umbrella <- function(session, n = 1) session$setInputs(`umbrella_build-run` = n)
grade_full <- function(session, ...) {
  defaults <- list(`umbrella_assess-grade_starting_certainty` = "value:high", `umbrella_assess-grade_risk_of_bias` = "column:rob_grade",
    `umbrella_assess-grade_inconsistency` = "value:serious", `umbrella_assess-grade_indirectness` = "value:not_serious",
    `umbrella_assess-grade_imprecision` = "value:not_serious", `umbrella_assess-grade_publication_bias` = "value:not_serious",
    `umbrella_assess-grade_upgrade` = "value:none")
  do.call(session$setInputs, utils::modifyList(defaults, list(...)))
}

# ---- Capability map and Data roles ------------------------------------------------
test_that("the umbrella capability map declares true parents and Data gains only optional roles", {
  skip_on_cran()
  expect_identical(deps$umbrella, "umbrella_data"); expect_identical(deps$credibility, "umbrella")
  expect_identical(deps$grade, "umbrella"); expect_identical(deps$quality, "umbrella")
  expect_identical(deps$overlap, "overlap_data"); expect_identical(deps$selection, "umbrella")
  expect_identical(deps$primary_diag, "primary_data")
  expect_identical(names(metapropul:::.mp_umbrella_methods()), c("credibility", "grade", "quality", "overlap", "selection", "primary_diag"))
  roles <- metapropul:::.mp_structure("umbrella_reviews")$roles
  ids <- vapply(roles, `[[`, character(1), "id"); required <- vapply(roles, `[[`, logical(1), "required")
  expect_identical(ids[required], c("outcome", "review", "effect", "lower", "upper"))
  expect_true(all(c("pred_lower", "pred_upper", "year", "risk_of_bias") %in% ids[!required]))
  expect_identical(vapply(roles, `[[`, character(1), "arg"), ids)   # every role maps to an umbrella_review() argument
  expect_true(all(ids %in% names(formals(metapropul::umbrella_review))))
  # GRADE: every input is required or optional provenance; nothing has a default judgement.
  gi <- metapropul:::.mp_grade_inputs()
  expect_identical(names(gi)[vapply(gi, `[[`, logical(1), "required")],
    c("starting_certainty", "risk_of_bias", "inconsistency", "indirectness", "imprecision", "publication_bias", "upgrade"))
  r <- metapropul:::.mp_grade_resolve(list(starting_certainty = "value:high", risk_of_bias = "column:rob"), columns = "rob")
  expect_identical(r$args, list(starting_certainty = "high", risk_of_bias = "rob"))
  expect_identical(r$unspecified, c("Inconsistency", "Indirectness", "Imprecision", "Publication bias", "Upgrade"))
  r <- metapropul:::.mp_grade_resolve(list(risk_of_bias = "column:missing"), columns = "rob")
  expect_true("Risk of bias" %in% r$unspecified)
})

# ---- Build: legacy equivalence, frozen record, failure ------------------------------------
test_that("Build equals the legacy umbrella_review call and creates a frozen record with complete engine_args", {
  skip_if_no_image_devices()
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  legacy <- source_app(legacy_app_file()); legacy_state <- NULL
  shiny::testServer(legacy$server, {
    session$setInputs(umbrella_source = "upload", umbrella_upload = upload(fixture$paths$reviews), u_outcome = "outcome", u_review = "review", u_effect = "effect",
      u_lower = "lower", u_upper = "upper", u_measure = "measure", u_studies = "studies", u_participants = "participants", u_i2 = "i2",
      u_p = "p_value", u_quality = "quality", u_certainty = "certainty", umbrella_scale = "ratio",
      quality_tool = "AMSTAR2", grade_start = "high", grade_rob = "not_serious", grade_inconsistency = "not_serious")
    session$setInputs(run_umbrella = 1)
    legacy_state <<- umbrella_state()
  })
  expect_false(inherits(legacy_state$value, "error"))
  run_stack({
    load_reviews(session, legacy_mapping)
    expect_match(as.character(output$`umbrella_build-ready`$html), "Ready · 5 reported results · ratio scale")
    build_umbrella(session)
    rec <- build$record()
    expect_identical(rec$fun, "umbrella_review"); expect_identical(rec$stage, "build"); expect_identical(rec$depends_on, "umbrella_data")
    expect_identical(rec$engine_args$effect_scale, "ratio"); expect_identical(rec$engine_args$duplicate_action, "warn")
    expect_identical(rec$engine_args[names(legacy_mapping)], legacy_mapping)
    expect_equal(rec$value$results, legacy_state$value$results)
    expect_identical(rec$value$mapping[!vapply(rec$value$mapping, is.null, logical(1))],
      legacy_state$value$mapping[!vapply(legacy_state$value$mapping, is.null, logical(1))])
    expect_match(rec$code, '^umbrella <- umbrella_review\\(umbrella_data, outcome = outcome, review = review, effect = effect', perl = TRUE)
    expect_match(rec$code, 'effect_scale = "ratio"', fixed = TRUE)
    expect_false(grepl("duplicate_action", rec$code, fixed = TRUE))   # engine default dropped from the code, kept in engine_args
    expect_match(rec$code, "table_umbrella(umbrella)", fixed = TRUE)
    expect_identical(names(records$list), c("umbrella_data", "umbrella"))
    expect_true(build$built())
    html <- as.character(output$`umbrella_build-result`$html)
    expect_match(html, "3 reviews · 2 outcomes · 2 outcomes reported by more than one review · ratio scale")
    table_html <- as.character(output$`umbrella_build-table`$html)
    expect_match(table_html, "reviews are not pooled")
    expect_false(grepl("Credibility|GRADE", table_html))
    # Live control changes describe the next build, not the one on screen.
    session$setInputs(`umbrella_build-effect_scale` = "identity")
    expect_true(build$changed()); expect_identical(build$record()$engine_args$effect_scale, "ratio")
    expect_match(as.character(output$`umbrella_build-ready`$html), "settings changed since the last build")
    # Identity scale with RR measures: the engine refuses; the previous build stays.
    build_umbrella(session, 2)
    expect_match(build$last_error(), "incompatible with 'effect_scale'")
    expect_identical(build$record()$created, rec$created)
    expect_match(as.character(output$`umbrella_build-ready`$html), "previous umbrella review below is unchanged")
    # Exports
    session$setInputs(`umbrella_build-table_format` = "csv")
    expect_identical(nrow(utils::read.csv(output$`umbrella_build-download_table`)), 5L)
    session$setInputs(`umbrella_build-plot_format` = "png")
    expect_gt(file.size(output$`umbrella_build-download_plot`), 1000)
  })
})

test_that("Build with the M5 optional roles and a non-default duplicate policy reproduces from its code", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    load_reviews(session)
    session$setInputs(`umbrella_build-duplicate_action` = "error")
    build_umbrella(session)
    rec <- build$record()
    expect_identical(rec$engine_args$pred_lower, "pred_lower"); expect_identical(rec$engine_args$year, "year")
    expect_identical(rec$engine_args$risk_of_bias, "risk_of_bias"); expect_identical(rec$engine_args$duplicate_action, "error")
    expect_match(rec$code, 'duplicate_action = "error"', fixed = TRUE)
    expect_false(anyNA(rec$value$results$pred.lower)); expect_false(anyNA(rec$value$results$Year))
    code <- paste(c("library(metapropul)", sprintf('umbrella_data <- read.csv(%s, check.names = FALSE)', deparse(fixture$paths$reviews)), rec$code), collapse = "\n")
    env <- new.env(parent = globalenv()); grDevices::pdf(NULL)
    invisible(utils::capture.output(suppressMessages(eval(parse(text = code), envir = env)))); grDevices::dev.off()
    expect_equal(env$umbrella$results, rec$value$results)
  })
})

# ---- Assess: credibility (engine truth with diagnostics; legacy equivalence without) ---------
test_that("credibility without diagnostics equals the legacy classification and with diagnostics follows the engine", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    load_reviews(session); build_umbrella(session)
    session$setInputs(`umbrella_assess-method_click` = "credibility")
    expect_match(as.character(output$`umbrella_assess-credibility_ready`$html), "without primary-study diagnostics")
    session$setInputs(`umbrella_assess-run_credibility` = 1)
    rec <- assess$record("credibility")
    expect_identical(rec$depends_on, "umbrella"); expect_identical(names(rec$parents), "umbrella")
    legacy_class <- metapropul::classify_umbrella(build$record()$value)   # legacy GUI: classify_umbrella(fit) with defaults
    expect_equal(rec$value, legacy_class)
    expect_true(all(!rec$value$DiagnosticsAvailable))
    expect_false(any(grepl("^Class I -|^Class II -", as.character(rec$value$EvidenceClass))))
    html <- as.character(output$`umbrella_assess-result`$html)
    expect_match(html, "5 of 5 results: largest-study, small-study or excess-significance diagnostics unavailable")
    expect_identical(rec$engine_args$strong_p, 1e-6); expect_identical(rec$engine_args$min_participants, 1000)
    expect_identical(rec$code, paste("credibility <- classify_umbrella(umbrella)",
      "table_umbrella(umbrella, classification = credibility)", "plot_umbrella(umbrella, classification = credibility)", sep = "\n"))
    # With diagnostics: engine truth (the legacy interface never linked the two).
    load_primary(session)
    session$setInputs(`umbrella_assess-method_click` = "primary_diag")
    session$setInputs(`umbrella_assess-run_primary` = 1)
    pd <- assess$record("primary_diag")
    expect_identical(pd$depends_on, "primary_data"); expect_identical(names(pd$parents), "primary_data")
    expect_identical(pd$engine_args$effect_scale, "ratio"); expect_identical(pd$engine_args$min_egger, 10L)
    direct <- metapropul::diagnose_umbrella_primary(fixture$primary, "outcome", "review", "primary_study", "effect", "lower", "upper", participants = "participants")
    expect_equal(pd$value$summary, direct$summary)
    session$setInputs(`umbrella_assess-method_click` = "credibility", `umbrella_assess-use_diagnostics` = TRUE,
      `umbrella_assess-min_participants` = 500)
    expect_match(as.character(output$`umbrella_assess-credibility_ready`$html), "with primary-study diagnostics")
    session$setInputs(`umbrella_assess-run_credibility` = 2)
    rec2 <- assess$record("credibility")
    expect_identical(rec2$depends_on, c("umbrella", "primary_diag")); expect_setequal(names(rec2$parents), c("umbrella", "primary_diag"))
    expect_equal(rec2$value, metapropul::classify_umbrella(build$record()$value, diagnostics = direct, min_participants = 500))
    expect_identical(sum(rec2$value$DiagnosticsAvailable), sum(direct$summary$SmallStudyAvailable))   # engine: small-study test needs min_egger studies
    expect_match(rec2$code, "classify_umbrella(umbrella, diagnostics = primary_diag, min_participants = 500)", fixed = TRUE)
    session$setInputs(`umbrella_assess-credibility_table_format` = "csv")
    expect_identical(nrow(utils::read.csv(output$`umbrella_assess-download_credibility_table`)), 5L)
    session$setInputs(`umbrella_assess-credibility_plot_format` = "pdf")
    expect_gt(file.size(output$`umbrella_assess-download_credibility_plot`), 500)
  })
})

# ---- Assess: GRADE — engine truth, explicit judgements, no silent defaults ------------------
test_that("GRADE requires every judgement explicitly, equals a direct grade_umbrella() call and records all effective inputs", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    load_reviews(session); build_umbrella(session)
    session$setInputs(`umbrella_assess-method_click` = "grade")
    ready <- as.character(output$`umbrella_assess-grade_ready`$html)
    expect_match(ready, "Specify: Starting certainty, Risk of bias, Inconsistency, Indirectness, Imprecision, Publication bias, Upgrade")
    expect_match(ready, "none is assumed")
    expect_true(grepl('disabled="disabled"', ready, fixed = TRUE))
    session$setInputs(`umbrella_assess-run_grade` = 1)
    expect_null(assess$record("grade"))      # a click on a disabled control never manufactures judgements
    # Two of seven (the legacy exposure) is still not ready.
    session$setInputs(`umbrella_assess-grade_starting_certainty` = "value:high", `umbrella_assess-grade_risk_of_bias` = "value:not_serious",
      `umbrella_assess-grade_inconsistency` = "value:not_serious")
    expect_match(as.character(output$`umbrella_assess-grade_ready`$html), "Specify: Indirectness, Imprecision, Publication bias, Upgrade")
    grade_full(session)
    expect_match(as.character(output$`umbrella_assess-grade_ready`$html), "Ready · starting certainty: high · risk of bias: column rob_grade · inconsistency: serious")
    session$setInputs(`umbrella_assess-run_grade` = 2)
    rec <- assess$record("grade")
    expect_identical(rec$depends_on, "umbrella")
    u <- build$record()$value
    direct <- metapropul::grade_umbrella(u, starting_certainty = "high", risk_of_bias = "rob_grade", inconsistency = "serious",
      indirectness = "not_serious", imprecision = "not_serious", publication_bias = "not_serious", upgrade = "none",
      assessment_date = rec$engine_args$assessment_date)
    expect_equal(rec$value, direct)
    expect_identical(as.character(rec$value$GRADE), c("moderate", "low", "moderate", "very_low", "low"))
    # Every effective input, including those equal to the engine default, is in the args and the code.
    expect_identical(rec$engine_args$indirectness, "not_serious"); expect_identical(rec$engine_args$upgrade, "none")
    expect_identical(rec$engine_args$assessment_date, as.character(Sys.Date()))
    for (piece in c('starting_certainty = "high"', 'risk_of_bias = "rob_grade"', 'inconsistency = "serious"', 'indirectness = "not_serious"',
      'imprecision = "not_serious"', 'publication_bias = "not_serious"', 'upgrade = "none"', sprintf('assessment_date = "%s"', Sys.Date())))
      expect_match(rec$code, piece, fixed = TRUE)
    expect_match(rec$code, "table_umbrella(umbrella, grade = grade)", fixed = TRUE)
    # Code reproduces the engine result.
    code <- paste(c("library(metapropul)", sprintf('umbrella_data <- read.csv(%s, check.names = FALSE)', deparse(fixture$paths$reviews)),
      build$record()$code, rec$code), collapse = "\n")
    env <- new.env(parent = globalenv()); grDevices::pdf(NULL)
    invisible(utils::capture.output(suppressMessages(eval(parse(text = code), envir = env)))); grDevices::dev.off()
    expect_equal(env$grade$GRADE, rec$value$GRADE)
    # The legacy two-domain call gives a different, more favourable certainty for the same data: the documented correction.
    legacy_like <- metapropul::grade_umbrella(u, starting_certainty = "high", risk_of_bias = "not_serious", inconsistency = "not_serious")
    expect_false(identical(legacy_like$GRADE, rec$value$GRADE))
    # Live changes after the run do not mutate the record; invalid judgement values fail without replacing it.
    session$setInputs(`umbrella_assess-grade_inconsistency` = "value:very_serious")
    expect_identical(assess$record("grade")$engine_args$inconsistency, "serious")
    session$setInputs(`umbrella_assess-grade_risk_of_bias` = "column:quality")   # High/Moderate/Low are not GRADE judgements
    session$setInputs(`umbrella_assess-run_grade` = 3)
    expect_match(assess$errors$grade, "GRADE domains must be")
    expect_identical(assess$record("grade")$created, rec$created)
    expect_match(as.character(output$`umbrella_assess-grade_ready`$html), "previous result below is unchanged")
    # Optional provenance: typed value and column.
    session$setInputs(`umbrella_assess-grade_risk_of_bias` = "column:rob_grade", `umbrella_assess-grade_rationale` = "text",
      `umbrella_assess-grade_rationale_text` = "Protocol section 4", `umbrella_assess-grade_assessor` = "column:review")
    session$setInputs(`umbrella_assess-run_grade` = 4)
    rec4 <- assess$record("grade")
    expect_identical(unique(rec4$value$Rationale), "Protocol section 4"); expect_identical(rec4$value$Assessor, rec4$value$Review)
    expect_match(rec4$code, 'rationale = "Protocol section 4"', fixed = TRUE)
    html <- as.character(output$`umbrella_assess-result`$html)
    expect_match(html, "Effective judgements · starting certainty: high · risk of bias: column rob_grade · inconsistency: very serious")
    expect_identical(as.character(rec4$engine_args$inconsistency), "very_serious")   # the live change made before run 4 is in effect
    expect_match(html, sprintf("Very low: %d · Low: %d", sum(rec4$value$GRADE == "very_low"), sum(rec4$value$GRADE == "low")))
    session$setInputs(`umbrella_assess-grade_table_format` = "docx")
    expect_gt(file.size(output$`umbrella_assess-download_grade_table`), 1000)
  })
})

# ---- Assess: review quality, overlap, selection ---------------------------------------------
test_that("review quality, study overlap and review selection equal the legacy calls and declare their parents", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  legacy <- source_app(legacy_app_file()); legacy_overlap <- NULL; legacy_sens <- NULL; legacy_quality <- NULL
  shiny::testServer(legacy$server, {
    session$setInputs(umbrella_source = "upload", umbrella_upload = upload(fixture$paths$reviews), u_outcome = "outcome", u_review = "review", u_effect = "effect",
      u_lower = "lower", u_upper = "upper", u_studies = "studies", u_participants = "participants", u_quality = "quality",
      umbrella_scale = "ratio", quality_tool = "ROBIS", grade_start = "high", grade_rob = "not_serious", grade_inconsistency = "not_serious")
    session$setInputs(run_umbrella = 1)
    session$setInputs(overlap_source = "upload", overlap_upload = upload(fixture$paths$overlap), o_review = "review", o_study = "primary_study", o_outcome = "outcome",
      sensitivity_strategies = c("most_comprehensive", "largest_participant_count", "highest_quality", "lowest_overlap"))
    session$setInputs(run_overlap = 1)
    legacy_overlap <<- overlap_state()$value
    legacy_sens <<- overlap_sensitivity_table()
    legacy_quality <<- tryCatch(metapropul::assess_review_quality(umbrella_fit(), tool = "ROBIS", overall = "quality"), error = function(e) e)
  })
  expect_false(inherits(legacy_overlap, "error"))
  run_stack({
    load_reviews(session); build_umbrella(session)
    # Review quality: AMSTAR 2 from the mapped column (default offered), validated.
    session$setInputs(`umbrella_assess-method_click` = "quality")
    expect_match(as.character(output$`umbrella_assess-quality_ready`$html), "Choose the overall judgement")
    expect_match(as.character(output$`umbrella_assess-quality_overall_ui`$html), 'value="column:quality" selected')   # mapped column offered as the default
    session$setInputs(`umbrella_assess-quality_overall` = "column:quality")
    expect_match(as.character(output$`umbrella_assess-quality_ready`$html), "Ready · AMSTAR 2 · overall judgement from column quality · validated")
    session$setInputs(`umbrella_assess-run_quality` = 1)
    rec <- assess$record("quality")
    expect_identical(rec$depends_on, "umbrella"); expect_identical(rec$engine_args$tool, "AMSTAR2"); expect_identical(rec$engine_args$overall, "quality")
    expect_equal(rec$value, metapropul::assess_review_quality(build$record()$value, tool = "AMSTAR2", overall = "quality"))
    expect_identical(rec$code, 'quality <- assess_review_quality(umbrella, tool = "AMSTAR2", overall = "quality")')
    # ROBIS with AMSTAR categories: the engine rejects, as in the legacy audit panel.
    expect_true(inherits(legacy_quality, "error"))
    session$setInputs(`umbrella_assess-quality_tool` = "ROBIS"); session$setInputs(`umbrella_assess-run_quality` = 2)
    expect_match(assess$errors$quality, "Invalid ROBIS overall judgement"); expect_identical(assess$record("quality")$created, rec$created)
    # Study overlap: depends on the membership data only.
    load_overlap(session)
    session$setInputs(`umbrella_assess-method_click` = "overlap")
    expect_match(as.character(output$`umbrella_assess-overlap_ready`$html), "independent of the built umbrella review")
    session$setInputs(`umbrella_assess-run_overlap` = 1)
    ov <- assess$record("overlap")
    expect_identical(ov$depends_on, "overlap_data"); expect_identical(names(ov$parents), "overlap_data")
    expect_equal(ov$value$overall, legacy_overlap$overall); expect_equal(ov$value$pairwise, legacy_overlap$pairwise)
    expect_identical(ov$engine_args[c("review", "study", "outcome")], list(review = "review", study = "primary_study", outcome = "outcome"))
    expect_identical(round(ov$value$overall$CCA.percent, 1), c(42.1, 50))
    expect_match(ov$code, '^overlap <- study_overlap\\(overlap_data, review = review, study = primary_study', perl = TRUE)
    expect_identical(records$list$overlap_data$code, sprintf('overlap_data <- read.csv("%s", header = TRUE, check.names = FALSE)', basename(fixture$paths$overlap)))
    html <- as.character(output$`umbrella_assess-result`$html)
    expect_match(html, "Overall corrected covered area"); expect_match(html, "Mortality 42.1% \\(very high\\)")
    session$setInputs(`umbrella_assess-overlap_display` = "citation_matrix", `umbrella_assess-overlap_plot_format` = "png")
    expect_gt(file.size(output$`umbrella_assess-download_overlap_plot`), 1000)
    # Review selection: the four legacy strategies equal the legacy table; the M5 strategies follow the engine.
    # Review selection with the legacy mapping (no year / risk of bias): equals the legacy table.
    session$setInputs(`umbrella_assess-method_click` = "selection")
    controls <- as.character(output$`umbrella_assess-selection_controls`$html)
    expect_match(controls, "Most recent"); expect_match(controls, "Lowest review risk of bias")   # offered: year / risk_of_bias are mapped here
    expect_match(as.character(output$`umbrella_assess-selection_ready`$html), "Choose at least one selection strategy")
    load_reviews(session, legacy_mapping); build_umbrella(session, 2)
    controls <- as.character(output$`umbrella_assess-selection_controls`$html)
    expect_match(controls, "Not available: .*Lowest review risk of bias \\(Map 'risk_of_bias' in Data")
    session$setInputs(`umbrella_assess-method_click` = "overlap"); session$setInputs(`umbrella_assess-run_overlap` = 2)
    session$setInputs(`umbrella_assess-method_click` = "selection")
    session$setInputs(`umbrella_assess-strategies` = c("most_comprehensive", "largest_participant_count", "highest_quality", "lowest_overlap"))
    session$setInputs(`umbrella_assess-run_selection` = 1)
    sel <- assess$record("selection")
    expect_identical(sel$depends_on, c("umbrella", "overlap")); expect_setequal(names(sel$parents), c("umbrella", "overlap"))
    expect_identical(sel$engine_args$missing_action, "exclude"); expect_identical(sel$engine_args$tie_break, "most_recent")
    expect_equal(as.data.frame(sel$value)[, c("Strategy", "Outcome", "Review", "SelectionScore")],
      as.data.frame(legacy_sens)[, c("Strategy", "Outcome", "Review", "SelectionScore")])
    expect_match(flat(sel$code), 'strategies = c("most_comprehensive", "largest_participant_count", "highest_quality", "lowest_overlap")', fixed = TRUE)
    expect_match(sel$code, 'missing_action = "exclude"', fixed = TRUE)
    session$setInputs(`umbrella_assess-selection_table_format` = "csv")
    expect_identical(nrow(utils::read.csv(output$`umbrella_assess-download_selection_table`)), nrow(legacy_sens))
  })
})

test_that("the M5 selection strategies follow the engine once year and risk of bias are mapped", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    load_reviews(session); build_umbrella(session)
    session$setInputs(`umbrella_assess-method_click` = "selection")
    session$setInputs(`umbrella_assess-strategies` = c("most_recent", "lowest_risk_of_bias"), `umbrella_assess-tie_break` = "first",
      `umbrella_assess-missing_action` = "warn")
    session$setInputs(`umbrella_assess-run_selection` = 1)
    sel <- assess$record("selection")
    expect_identical(sel$depends_on, "umbrella")       # no overlap parent when lowest_overlap is not chosen
    expect_null(sel$engine_args$overlap)
    direct <- metapropul::sensitivity_umbrella_overlap(build$record()$value, strategies = c("most_recent", "lowest_risk_of_bias"), tie_break = "first", missing_action = "warn")
    expect_equal(as.data.frame(sel$value), as.data.frame(direct))
    expect_identical(as.character(sel$value$Review[sel$value$Strategy == "most_recent"]), c("Lee 2023", "Lee 2023"))
    expect_match(flat(sel$code), 'selection <- sensitivity_umbrella_overlap(umbrella, strategies = c("most_recent", "lowest_risk_of_bias"), tie_break = "first", missing_action = "warn", overlap_metric = "cca")', fixed = TRUE)
  })
})

# ---- Primary-study diagnostics: non-default settings, failure --------------------------------
test_that("primary-study diagnostics freeze non-default settings and fail without replacing the previous result", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    load_primary(session)
    session$setInputs(`umbrella_assess-method_click` = "primary_diag")
    expect_match(as.character(output$`umbrella_assess-primary_ready`$html), "Ready · diagnostics within each source review from 50 primary-study estimates · ratio scale")
    session$setInputs(`umbrella_assess-primary_min_egger` = 8, `umbrella_assess-primary_method` = "DL", `umbrella_assess-primary_alpha` = 0.1)
    session$setInputs(`umbrella_assess-run_primary` = 1)
    rec <- assess$record("primary_diag")
    expect_identical(rec$engine_args$min_egger, 8L); expect_identical(rec$engine_args$method, "DL"); expect_identical(rec$engine_args$alpha, 0.1)
    direct <- metapropul::diagnose_umbrella_primary(fixture$primary, "outcome", "review", "primary_study", "effect", "lower", "upper",
      participants = "participants", method = "DL", alpha = 0.1, min_egger = 8L)
    expect_equal(rec$value$summary, direct$summary)
    expect_identical(sum(rec$value$summary$SmallStudyAvailable), 4L)
    expect_match(rec$code, 'method = "DL", alpha = 0.1', fixed = TRUE); expect_match(rec$code, "min_egger = 8L", fixed = TRUE)
    expect_match(rec$code, "primary_diag$summary", fixed = TRUE)
    # Expected effect from a reported column that is not chosen: not ready; identity scale on ratio data: engine error.
    session$setInputs(`umbrella_assess-primary_expected_effect` = "reported")
    expect_match(as.character(output$`umbrella_assess-primary_ready`$html), "Choose the reported pooled-effect column")
    session$setInputs(`umbrella_assess-primary_expected_effect` = "largest", `umbrella_assess-primary_effect_scale` = "identity",
      `umbrella_assess-primary_duplicate_action` = "precision")
    session$setInputs(`umbrella_assess-run_primary` = 2)
    rec2 <- assess$record("primary_diag")
    expect_identical(rec2$engine_args$effect_scale, "identity")   # identity is valid for these values; the engine accepts it
    expect_false(identical(rec2$value$summary$LargestStudyP, rec$value$summary$LargestStudyP))
    session$setInputs(`umbrella_assess-primary_table_format` = "csv")
    expect_identical(nrow(utils::read.csv(output$`umbrella_assess-download_primary_table`)), 5L)
  })
})

# ---- Dependency graph and mode switching -------------------------------------------------------
test_that("rebuilding invalidates umbrella-dependent assessments only; new data invalidates its own assessments", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  run_stack({
    load_reviews(session); load_overlap(session); load_primary(session); build_umbrella(session)
    session$setInputs(`umbrella_assess-method_click` = "primary_diag"); session$setInputs(`umbrella_assess-run_primary` = 1)
    session$setInputs(`umbrella_assess-method_click` = "overlap"); session$setInputs(`umbrella_assess-run_overlap` = 1)
    session$setInputs(`umbrella_assess-method_click` = "credibility", `umbrella_assess-use_diagnostics` = TRUE); session$setInputs(`umbrella_assess-run_credibility` = 1)
    session$setInputs(`umbrella_assess-method_click` = "grade"); grade_full(session); session$setInputs(`umbrella_assess-run_grade` = 1)
    session$setInputs(`umbrella_assess-method_click` = "quality", `umbrella_assess-quality_overall` = "column:quality"); session$setInputs(`umbrella_assess-run_quality` = 1)
    session$setInputs(`umbrella_assess-method_click` = "selection", `umbrella_assess-strategies` = c("most_comprehensive", "lowest_overlap")); session$setInputs(`umbrella_assess-run_selection` = 1)
    ids <- c("credibility", "grade", "quality", "overlap", "selection", "primary_diag")
    stale <- function() vapply(ids, function(id) isTRUE(records$list[[id]]$stale), logical(1))
    expect_false(any(stale()))
    live_ids <- names(metapropul:::.mp_records_live(records$list))
    expect_setequal(live_ids, c("umbrella_data", "umbrella", "primary_data", "primary_diag", "overlap_data", "overlap", "credibility", "grade", "quality", "selection"))
    expect_lt(match("umbrella", live_ids), match("credibility", live_ids)); expect_lt(match("primary_diag", live_ids), match("credibility", live_ids))
    expect_lt(match("overlap", live_ids), match("selection", live_ids))
    # Rebuild (allow duplicates): everything that depends on the umbrella review is stale; overlap and diagnostics are not.
    overlap_created <- records$list$overlap$created; diag_created <- records$list$primary_diag$created
    session$setInputs(`umbrella_build-duplicate_action` = "allow"); build_umbrella(session, 2)
    expect_identical(stale(), c(credibility = TRUE, grade = TRUE, quality = TRUE, overlap = FALSE, selection = TRUE, primary_diag = FALSE))
    expect_identical(records$list$overlap$created, overlap_created); expect_identical(records$list$primary_diag$created, diag_created)
    session$setInputs(`umbrella_assess-method_click` = "grade")
    expect_match(as.character(output$`umbrella_assess-result`$html), "Umbrella review changed · Run again")
    session$setInputs(`umbrella_assess-method_click` = "overlap")
    expect_match(as.character(output$`umbrella_assess-result`$html), "Overall corrected covered area")
    # Re-running the diagnostics invalidates credibility (its second parent) but nothing else new.
    session$setInputs(`umbrella_assess-run_grade` = 2)
    expect_false(records$list$grade$stale)
    session$setInputs(`umbrella_assess-method_click` = "primary_diag"); session$setInputs(`umbrella_assess-run_primary` = 2)
    expect_true(records$list$credibility$stale); expect_false(records$list$grade$stale); expect_false(records$list$overlap$stale)
    # Re-running overlap invalidates the selection that used it.
    session$setInputs(`umbrella_assess-method_click` = "overlap"); session$setInputs(`umbrella_assess-run_overlap` = 2)
    expect_true(records$list$selection$stale); expect_false(records$list$grade$stale)
    session$setInputs(`umbrella_assess-method_click` = "selection")
    expect_match(as.character(output$`umbrella_assess-result`$html), "Umbrella review or overlap changed")
  })
})

test_that("the shell runs the umbrella workflow beside an untouched meta-analysis workflow", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  env <- source_app(app_file())
  code <- paste(readLines(app_file(), warn = FALSE), collapse = "\n")
  expect_match(code, '".mp_umbrella_build_server"', fixed = TRUE); expect_match(code, '".mp_umbrella_assess_server"', fixed = TRUE)
  expect_false(grepl("migrate in M5", code, fixed = TRUE))
  shiny::testServer(env$server, {
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion", `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_analyse-run` = 1); session$flushReact()
    session$setInputs(mode_click = "umbrella")
    expect_match(as.character(output$status_strip$html), "Not built")
    expect_match(as.character(output$stage_nav$html), "Build the umbrella review first")
    load_reviews(session); build_umbrella(session); session$flushReact()
    expect_true(state$fitted$umbrella); expect_true(state$fitted$meta)
    expect_match(as.character(output$status_strip$html), "Built · 3 reviews · 2 outcomes")
    session$setInputs(stage_click = "assess"); expect_identical(current_stage(), "assess")
    expect_match(as.character(output$`umbrella_assess-parent_line`$html), "Umbrella review")
    session$setInputs(`umbrella_build-effect_scale` = "identity"); session$flushReact()
    expect_match(as.character(output$status_strip$html), "settings changed since build")
    session$setInputs(mode_click = "meta")
    expect_match(as.character(output$status_strip$html), "Fitted · Proportion")
    # The meta fit also brings the assessments that need no input (influence, bias, heterogeneity).
    expect_true(all(c("my_data", "fit", "umbrella_data", "umbrella") %in% names(records$list)))
  })
})

# ---- Legacy interface: bundled umbrella example without any upload -----------------------
test_that("the legacy umbrella tabs build, overlap and diagnose from the bundled example data", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  legacy <- source_app(legacy_app_file())
  built <- NULL; overlap <- NULL; primary <- NULL
  shiny::testServer(legacy$server, {
    session$setInputs(umbrella_source = "example", u_outcome = "outcome", u_review = "review", u_effect = "effect",
      u_lower = "lower", u_upper = "upper", u_measure = "measure", u_studies = "studies", u_participants = "participants",
      u_i2 = "i2", u_p = "p_value", u_quality = "quality", u_certainty = "certainty", umbrella_scale = "ratio",
      quality_tool = "AMSTAR2", grade_start = "high", grade_rob = "not_serious", grade_inconsistency = "not_serious")
    expect_identical(umbrella_data(), as.data.frame(metapropul::umbrella_reviews))
    session$setInputs(run_umbrella = 1)
    built <<- umbrella_state()$value
    session$setInputs(overlap_source = "example", o_review = "review", o_study = "primary_study", o_outcome = "outcome",
      o_included = "", overlap_plot_type = "cca", sensitivity_strategies = c("most_comprehensive", "lowest_overlap"))
    expect_identical(overlap_data(), as.data.frame(metapropul::umbrella_overlap))
    session$setInputs(run_overlap = 1)
    overlap <<- overlap_state()$value
    session$setInputs(primary_source = "example", p_outcome = "outcome", p_review = "review", p_study = "primary_study",
      p_effect = "effect", p_lower = "lower", p_upper = "upper", p_participants = "participants", primary_scale = "ratio")
    expect_identical(primary_data(), as.data.frame(metapropul::umbrella_primary))
    session$setInputs(run_primary = 1)
    primary <<- primary_state()
  })
  expect_false(inherits(built, "error")); expect_identical(nrow(built$results), 5L)
  expect_false(inherits(overlap, "error")); expect_s3_class(overlap, "umbrella_overlap")
  expect_false(inherits(primary, "error"))
})
