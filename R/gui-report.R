# Internal helpers for the Report stage (M6).
#
# Report assembles what the session has produced: the session script (every
# live record's code in dependency order, after the import code), a Quarto
# document that re-runs the same code with the results rendered, an inventory
# of the records (current, stale, failed) and the software versions needed to
# reproduce the analysis. Report never computes anything new; it reads the
# frozen run records.

# Records that belong to one mode, identified by the dataset symbols the mode
# imports. The two modes never share a record id, so this partition is exact.
#' @keywords internal
#' @noRd
.mp_mode_symbols <- function(mode = c("meta", "umbrella")) {
  mode <- match.arg(mode)
  if (identical(mode, "meta")) c("my_data", "rob_data") else c("umbrella_data", "overlap_data", "primary_data")
}

#' @keywords internal
#' @noRd
.mp_records_for_mode <- function(records, mode = c("meta", "umbrella")) {
  mode <- match.arg(mode)
  symbols <- .mp_mode_symbols(mode)
  records <- records %||% list()
  keep <- vapply(records, function(r) isTRUE(r$data_ref %in% symbols), logical(1))
  records[keep]
}

# Inventory of the records of one mode as a data frame for display.
#' @keywords internal
#' @noRd
.mp_report_inventory <- function(records, mode = c("meta", "umbrella")) {
  recs <- .mp_records_for_mode(records, mode)
  if (!length(recs)) {
    return(data.frame(Stage = character(), Result = character(), Function = character(),
      Status = character(), Created = character(), stringsAsFactors = FALSE))
  }
  stage_titles <- c(data = "Data", analyse = "Analyse", build = "Build",
    explore = "Explore", assess = "Assess", report = "Report")
  data.frame(
    Stage = unname(stage_titles[vapply(recs, function(r) r$stage, character(1))]),
    Result = vapply(recs, function(r) r$id, character(1)),
    Function = vapply(recs, function(r) paste0(r$fun, "()"), character(1)),
    Status = vapply(recs, function(r) {
      if (!isTRUE(r$ok)) "failed" else if (isTRUE(r$stale)) "stale (upstream changed)" else "current"
    }, character(1)),
    Created = vapply(recs, function(r) format(r$created, "%Y-%m-%d %H:%M:%S"), character(1)),
    stringsAsFactors = FALSE, row.names = NULL
  )
}

# Software versions as a comment block for the script and a table for the page.
#' @keywords internal
#' @noRd
.mp_report_versions <- function() {
  pkgs <- c("metapropul", "meta", "metafor", "metasens", "gt", "ggplot2")
  versions <- vapply(pkgs, function(p) {
    if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else "not installed"
  }, character(1))
  data.frame(Package = c("R", pkgs), Version = c(as.character(getRversion()), unname(versions)),
    stringsAsFactors = FALSE)
}

#' @keywords internal
#' @noRd
.mp_report_versions_comment <- function(versions = .mp_report_versions()) {
  paste0("# ", versions$Package, " ", versions$Version, collapse = "\n")
}

# The session script for one mode: header, versions, import code, then every
# live record of the mode in dependency order under stage headings.
#' @keywords internal
#' @noRd
.mp_report_script <- function(records, mode = c("meta", "umbrella"), import_code = NULL,
                              versions = .mp_report_versions(), date = Sys.Date()) {
  mode <- match.arg(mode)
  recs <- .mp_records_for_mode(records, mode)
  script <- .mp_session_script(recs, import_code = import_code,
    version = versions$Version[versions$Package == "metapropul"], date = date)
  paste(c(
    sub("\n", paste0("\n# Software used:\n", .mp_report_versions_comment(versions), "\n"), script, fixed = TRUE)
  ), collapse = "\n")
}

# A Quarto document that re-runs the session: one chunk per stage, results
# rendered. The user renders it with quarto::quarto_render() or the Render
# button in RStudio; nothing is rendered inside the app.
#' @keywords internal
#' @noRd
.mp_report_qmd <- function(records, mode = c("meta", "umbrella"), import_code = NULL,
                           title = NULL, versions = .mp_report_versions(), date = Sys.Date()) {
  mode <- match.arg(mode)
  recs <- .mp_records_live(.mp_records_for_mode(records, mode))
  title <- title %||% if (identical(mode, "meta")) "Meta-analysis report" else "Umbrella review report"
  stage_titles <- c(data = "Data", analyse = "Primary meta-analysis", build = "Umbrella review",
    explore = "Explore", assess = "Assess", report = "Report")
  stage_text <- c(
    analyse = "The pooled result, forest plot and table of the primary analysis.",
    build = "The umbrella review object: every reported result as published, never pooled across reviews.",
    explore = "Subgroups, meta-regression and influence analyses derived from the primary analysis.",
    assess = "Assessments of the evidence base: small-study effects, heterogeneity, risk of bias, credibility and certainty.")
  chunk <- function(label, code) c(sprintf("```{r %s}", label), code, "```", "")
  doc <- c(
    "---",
    sprintf('title: "%s"', title),
    sprintf('date: "%s"', format(date)),
    "format:",
    "  html:",
    "    toc: true",
    "    embed-resources: true",
    "execute:",
    "  warning: true",
    "  message: true",
    "---",
    "",
    sprintf("Generated by the metapropul app (metapropul %s). Every result below is produced by the same function calls the app ran; edit the code to change the analysis.",
      versions$Version[versions$Package == "metapropul"]),
    "",
    chunk("setup", c("library(metapropul)")),
    "## Data", "",
    if (!is.null(import_code)) chunk("data", import_code) else "Data were loaded interactively; add the import code here.\n"
  )
  current_stage <- NULL
  for (record in recs) {
    if (!identical(record$stage, current_stage)) {
      current_stage <- record$stage
      doc <- c(doc, paste("##", stage_titles[[current_stage]]), "",
        if (!is.null(stage_text[current_stage]) && !is.na(stage_text[current_stage])) c(stage_text[[current_stage]], ""))
    }
    doc <- c(doc, chunk(paste0(record$stage, "-", gsub("[^A-Za-z0-9]", "-", record$id)), record$code))
  }
  doc <- c(doc, "## Software", "", chunk("versions", c("sessionInfo()")))
  paste(doc, collapse = "\n")
}

# ---- Figure and table bundle ---------------------------------------------------
# Every current figure as PDF and PNG (300 dpi) and every table as Word and
# CSV, numbered in the order of the session script, plus the script and the
# Quarto document. The bundle is produced by running the script itself, line
# by line, in a clean environment that holds the imported data: what the
# user downloads is exactly what the script reproduces.
#' @keywords internal
#' @noRd
.mp_figure_functions <- c("forest_meta", "forest_influence", "forest_cumulative", "plot_baujat",
  "publication_bias", "doi_plot", "plot_heterogeneity", "plot_rob", "plot_rob_summary",
  "plot_meta_reg", "bubble_plot", "plot_umbrella", "plot_study_overlap")
.mp_table_functions <- c("table_meta", "table_subgroups", "table_influence", "table_cumulative_meta",
  "table_publication_bias", "table_meta_reg", "table_umbrella")

.mp_report_bundle <- function(records, mode = c("meta", "umbrella"), dir, import_code = NULL,
                              width = 11, height = NULL) {
  mode <- match.arg(mode)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  script <- .mp_report_script(records, mode = mode, import_code = import_code)
  qmd <- .mp_report_qmd(records, mode = mode, import_code = import_code)
  writeLines(script, file.path(dir, "session.R"), useBytes = TRUE)
  writeLines(qmd, file.path(dir, "report.qmd"), useBytes = TRUE)

  env <- new.env(parent = globalenv())
  live <- .mp_records_live(records)
  for (rec in live) if (identical(rec$stage, "data") && is.data.frame(rec$value)) assign(rec$id, rec$value, envir = env)
  # The data lines of the script are replaced by the objects above.
  exprs <- tryCatch(parse(text = script, keep.source = FALSE), error = function(e) expression())
  call_name <- function(e) {
    if (is.call(e) && identical(as.character(e[[1L]]), "<-") && is.call(e[[3L]])) return(as.character(e[[3L]][[1L]]))
    if (is.call(e)) as.character(e[[1L]]) else ""
  }
  written <- character()
  n <- 0L
  for (e in exprs) {
    fun <- call_name(e)
    is_data_line <- is.call(e) && identical(as.character(e[[1L]]), "<-") && exists(as.character(e[[2L]]), envir = env, inherits = FALSE) &&
      is.data.frame(get(as.character(e[[2L]]), envir = env))
    if (is_data_line || identical(fun, "library")) next
    if (fun %in% .mp_figure_functions) {
      n <- n + 1L
      base <- file.path(dir, sprintf("%02d_%s", n, fun))
      fig_height <- height %||% 8
      for (ext in c("pdf", "png")) {
        if (ext == "pdf") grDevices::pdf(paste0(base, ".pdf"), width = width, height = fig_height)
        else grDevices::png(paste0(base, ".png"), width = width, height = fig_height, units = "in", res = 300)
        ok <- tryCatch({ res <- eval(e, envir = env); if (inherits(res, "ggplot")) print(res); TRUE },
          error = function(err) FALSE)
        grDevices::dev.off()
        if (ok) written <- c(written, paste0(base, ".", ext)) else unlink(paste0(base, ".", ext))
      }
    } else if (fun %in% .mp_table_functions) {
      n <- n + 1L
      base <- file.path(dir, sprintf("%02d_%s", n, fun))
      tbl <- tryCatch(suppressMessages(eval(e, envir = env)), error = function(err) NULL)
      if (inherits(tbl, "gt_tbl")) {
        ok <- tryCatch({ gt::gtsave(tbl, paste0(base, ".docx")); TRUE }, error = function(err) FALSE)
        if (ok) written <- c(written, paste0(base, ".docx"))
        utils::write.csv(tbl[["_data"]], paste0(base, ".csv"), row.names = FALSE)
        written <- c(written, paste0(base, ".csv"))
      }
    } else {
      utils::capture.output(tryCatch(suppressMessages(suppressWarnings(eval(e, envir = env))), error = function(err) NULL))
    }
  }
  c(file.path(dir, c("session.R", "report.qmd")), written)
}

# Pack the bundle directory into one file: zip where a zip program exists,
# otherwise a gzipped tar (both open everywhere).
#' @keywords internal
#' @noRd
.mp_pack_bundle <- function(dir, file) {
  files <- list.files(dir, full.names = FALSE)
  old <- setwd(dir); on.exit(setwd(old), add = TRUE)
  zipped <- tryCatch({
    utils::zip(file, files, flags = "-q"); file.exists(file) && file.info(file)$size > 0
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!isTRUE(zipped)) utils::tar(file, files, compression = "gzip", tar = "internal")
  invisible(file)
}

# ---- Help: how to read the results -----------------------------------------------
# Short, teaching text per output, in the words of the package vignettes.
#' @keywords internal
#' @noRd
.mp_help_content <- function() {
  item <- function(title, ...) shiny::tagList(shiny::h6(title), shiny::p(...))
  shiny::div(class = "mp-help",
    shiny::p(class = "mp-note", "Every result in the app is produced by the package's exported functions; the Code button on each card shows the call, and Report assembles the whole session. Nothing is computed in the app itself."),
    item("The pooled estimate",
      "A weighted average of the study estimates. Under the random-effects model (the default) it estimates the mean of a distribution of true effects, not a single common effect. Its 95% confidence interval says how precisely that mean is known from these studies; it is not the range of effects you should expect to see."),
    item("The prediction interval",
      "The range in which the true effect of a new study, similar to those included, is expected to lie. It is the plain-language expression of heterogeneity: a pooled odds ratio of 0.70 (CI 0.60 to 0.82) with a prediction interval of 0.35 to 1.40 means the average benefit is clear but a future setting could see none. It needs at least three studies."),
    item("Heterogeneity: Q, I\u00b2 and Tau\u00b2",
      "Q tests whether the studies differ more than sampling error allows (low power with few studies, over-sensitive with many). I\u00b2 is the share of the observed variability that is beyond sampling error, a relative quantity: very large trials can show I\u00b2 of 90% with clinically trivial differences. Tau\u00b2 is the absolute between-study variance on the analysis scale; read it with the prediction interval, never I\u00b2 alone."),
    item("The forest plot",
      "One row per study: the square is the estimate (its size the weight), the line the confidence interval. The diamond is the pooled estimate with its interval; the bar below it the prediction interval. The vertical line marks no effect; the dotted line the pooled estimate."),
    item("Subgroups and meta-regression",
      "A subgroup analysis fits the model within each level and tests whether the pooled effects differ (the test for subgroup differences). Meta-regression does the same for a continuous or categorical study characteristic. Both are observational comparisons between studies, prone to confounding and chance with few studies: treat them as hypothesis-generating unless pre-specified."),
    item("Leave-one-out, cumulative and Baujat",
      "Leave-one-out repeats the analysis omitting each study in turn: a result that moves a lot depends on that study. Cumulative analysis adds studies in order (chronological, if the data are sorted by year) and shows when the estimate settled. The Baujat plot puts each study's contribution to heterogeneity against its influence on the pooled estimate; studies in the upper right do both."),
    item("Small-study effects",
      "Funnel-plot asymmetry (Egger's and Begg's tests) means smaller studies report different effects from larger ones. Publication bias is one cause; true heterogeneity, chance and differences in study quality are others. Trim-and-fill and limit meta-analysis give adjusted estimates as sensitivity analyses; neither corrects publication bias. The tests need about ten studies to mean anything."),
    item("Risk of bias",
      "The traffic-light figure shows each study's judgement per domain of the chosen tool (RoB 2 for randomised trials, ROBINS-I for non-randomised studies, QUADAS-2 for diagnostic accuracy, the JBI and Newcastle\u2013Ottawa checklists for observational and prevalence studies). Judgements inform interpretation and sensitivity analyses; they are not weights and should not be turned into a score."),
    item("Umbrella reviews",
      "An umbrella review organises published meta-analyses of one question and appraises them; it never pools across reviews. Credibility classes and GRADE grade the evidence; overlap measures (corrected covered area) show how many reviews draw on the same primary studies."),
    shiny::p(shiny::tags$a("Package documentation and worked examples", href = "https://drrubesh.github.io/metapropul/", target = "_blank", rel = "noopener noreferrer"))
  )
}

# ---- Results for a host application ------------------------------------------
# One completed result as a host sees it, available at once: the code that
# produced it (with the upstream steps it depends on, in run order) and the
# settings it used without the data or fitted objects. Nothing is re-run here.
# Figures and tables are written only when the host gave output_dir, by a
# separate R process (.mp_host_files_start), so the app never waits for them.
#' @keywords internal
#' @noRd
.mp_host_result <- function(record, records, after = NULL, mode = c("meta", "umbrella"),
                            import_code = NULL) {
  mode <- match.arg(mode)
  subset <- .mp_host_subset(record, records, after)
  list(event = "result", id = record$id, stage = record$stage, fun = record$fun,
    code = .mp_report_script(subset, mode = mode, import_code = import_code),
    settings = .mp_host_settings(record$args),
    warnings = as.character(record$warnings %||% character()),
    files = character(), time = record$created)
}

# The record with every record it depends on, directly or transitively.
#' @keywords internal
#' @noRd
.mp_host_subset <- function(record, records, after = NULL) {
  ids <- record$id
  repeat {
    deps <- unique(unlist(lapply(records[intersect(ids, names(records))], `[[`, "depends_on")))
    more <- setdiff(intersect(deps, names(records)), ids)
    if (!length(more)) break
    ids <- c(more, ids)
  }
  .mp_records_with_after(records[intersect(names(records), ids)], after)
}

# Settings without data: atomic values are kept; a data frame is reported by
# its dimensions and a fitted model by its class, never as the object.
#' @keywords internal
#' @noRd
.mp_host_settings <- function(args) {
  args <- args %||% list()
  out <- lapply(args, function(a) {
    if (is.null(a)) NULL
    else if (is.data.frame(a)) sprintf("<data frame: %d rows, %d columns>", nrow(a), ncol(a))
    else if (is.atomic(a) && length(a) <= 100L) a
    else if (is.list(a) && !is.object(a) && all(vapply(a, function(x) is.atomic(x) && length(x) <= 100L, logical(1)))) a
    else sprintf("<%s>", paste(class(a), collapse = "/"))
  })
  out[!vapply(out, is.null, logical(1))]
}

# Write one result's figures (PDF, PNG) and tables (Word, CSV) by running its
# code: the same routine as the Report bundle. Used in the background process.
#' @keywords internal
#' @noRd
.mp_host_write_files <- function(job) {
  .mp_report_bundle(job$records, mode = job$mode, dir = job$dir, import_code = job$import_code)
}

# Start writing one result's files in a separate R process and return a
# handle; the app polls it (later::later) and reports the files when ready.
# Returns NULL when the host gave no output_dir or processx is unavailable.
#' @keywords internal
#' @noRd
.mp_host_files_start <- function(record, records, after = NULL, mode = "meta", import_code = NULL,
                                 output_dir = .mp_host_get("output_dir")) {
  if (is.null(output_dir) || !requireNamespace("processx", quietly = TRUE)) return(NULL)
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  n <- length(list.dirs(output_dir, recursive = FALSE)) + 1L
  dir <- file.path(output_dir, sprintf("%03d_%s", n, gsub("[^A-Za-z0-9_]+", "_", record$id)))
  job <- list(records = .mp_host_subset(record, records, after), mode = mode, dir = dir,
    import_code = import_code)
  job_file <- tempfile("metapropul-job-", fileext = ".rds")
  result_file <- tempfile("metapropul-files-", fileext = ".rds")
  saveRDS(job, job_file)
  path <- getNamespaceInfo("metapropul", "path")
  load <- if (file.exists(file.path(path, "DESCRIPTION")) && dir.exists(file.path(path, "R")) &&
    requireNamespace("pkgload", quietly = TRUE) && !file.exists(file.path(path, "Meta", "package.rds")))
    sprintf("pkgload::load_all(%s, quiet = TRUE)", deparse(path)) else "library(metapropul)"
  script <- sprintf(paste0("%s; job <- readRDS(%s); ",
    "files <- metapropul:::.mp_host_write_files(job); saveRDS(normalizePath(files, mustWork = FALSE), %s)"),
    load, deparse(job_file), deparse(result_file))
  proc <- processx::process$new(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", script),
    stdout = NULL, stderr = NULL, cleanup = TRUE)
  list(process = proc, job_file = job_file, result_file = result_file, dir = dir)
}

# NULL while the background process runs; then the files written (possibly
# none, if it failed). Temporary job files are removed.
#' @keywords internal
#' @noRd
.mp_host_files_poll <- function(handle) {
  if (handle$process$is_alive()) return(NULL)
  files <- if (file.exists(handle$result_file)) readRDS(handle$result_file) else character()
  unlink(c(handle$job_file, handle$result_file))
  files
}
