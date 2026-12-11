# Internal helpers for the graphical interface: run records and code generation.
#
# These functions are pure (no Shiny, no side effects) so that the GUI's
# reproducibility contract -- every on-screen result carries the code that
# reproduces it -- can be unit-tested without launching the app. They are
# reached from inst/shiny/* via getFromNamespace("...", "metapropul").
#
# A run record is a plain list describing one analytical result:
#   id          symbol the generated code binds the result to ("fit", "reg", ...)
#   stage       "data", "analyse", "build", "explore", "assess" or "report"
#   fun         exported engine function that produced the value
#   args        the arguments passed, with data arguments replaced by symbols
#   depends_on  ids of upstream records (e.g. "fit" for everything downstream)
#   data_ref    symbol of the imported dataset the record uses
#   value       the engine result, or the captured condition on failure
#   warnings    character vector of captured warnings
#   code        character scalar: the R code that reproduces `value`
#   display     list of display-only options (title, plot method) -- never
#               part of `args`, shown in code for figures only
#   created     POSIXct
#   stale       TRUE once an upstream record has been replaced
#   ok          TRUE when `value` is not a condition

`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x

#' @keywords internal
#' @noRd
.mp_run_record <- function(id, stage, fun, args, value, depends_on = character(),
                           data_ref = "my_data", warnings = character(),
                           display = list(), code = NULL) {
  stopifnot(is.character(id), length(id) == 1L, nzchar(id))
  stage <- match.arg(stage, c("data", "analyse", "build", "explore", "assess", "report"))
  ok <- !inherits(value, "condition")
  if (is.null(code)) {
    code <- .mp_code_call(fun, args, assign_to = id)
  }
  structure(list(
    id = id, stage = stage, fun = fun, args = args, depends_on = depends_on,
    data_ref = data_ref, value = value, warnings = warnings, code = code,
    display = display, created = Sys.time(), stale = FALSE, ok = ok
  ), class = "mp_run_record")
}

# Add (or replace) a record in an ordered list of records. Replacing a record
# marks every record that depends on it -- directly or transitively -- as
# stale, so a refitted primary model can never be shown with diagnostics that
# were computed for its predecessor.
#' @keywords internal
#' @noRd
.mp_records_add <- function(records, record) {
  stopifnot(inherits(record, "mp_run_record"))
  records <- records %||% list()
  if (record$id %in% names(records)) {
    dependents <- .mp_records_dependents(records, record$id)
    for (dep in dependents) records[[dep]]$stale <- TRUE
  }
  records[[record$id]] <- record
  records
}

#' @keywords internal
#' @noRd
.mp_records_dependents <- function(records, id) {
  found <- character()
  frontier <- id
  while (length(frontier)) {
    next_frontier <- character()
    for (name in names(records)) {
      if (name %in% found) next
      if (any(records[[name]]$depends_on %in% frontier)) {
        found <- c(found, name)
        next_frontier <- c(next_frontier, name)
      }
    }
    frontier <- next_frontier
  }
  found
}

# Records that are current (not stale) and successful, in dependency order.
#' @keywords internal
#' @noRd
.mp_records_live <- function(records) {
  records <- Filter(function(r) isTRUE(r$ok) && !isTRUE(r$stale), records %||% list())
  if (!length(records)) return(list())
  ordered <- character()
  remaining <- names(records)
  while (length(remaining)) {
    ready <- remaining[vapply(remaining, function(name) {
      deps <- records[[name]]$depends_on
      all(deps %in% ordered | !deps %in% names(records))
    }, logical(1))]
    if (!length(ready)) stop("Circular dependency between run records.", call. = FALSE)
    ordered <- c(ordered, ready)
    remaining <- setdiff(remaining, ready)
  }
  records[ordered]
}

# Deparse one engine call in the package's own idiom: the data object and
# the column arguments positional and unquoted (meta_ratio(my_data, tpos,
# npos, cpos, ncon, studylab = author)), every other argument named, and
# arguments equal to the function's default left out unless listed in `keep`.
#' @keywords internal
#' @noRd
.mp_column_args <- c("event.e", "n.e", "event.c", "n.c", "effect", "lower", "upper", "se",
  "variance", "mean.e", "sd.e", "n.e", "mean.c", "sd.c", "n.c", "event", "n", "cor", "time",
  "studylab", "subgroup",
  # umbrella_review() and study_overlap() columns
  "outcome", "review", "studies", "participants", "i2", "p_value", "pred_lower", "pred_upper",
  "year", "quality", "risk_of_bias", "certainty", "study", "included")

# Functions whose string arguments are judgement values or names, not columns.
.mp_no_column_functions <- c("grade_umbrella", "assess_review_quality", "classify_umbrella",
  "sensitivity_umbrella_overlap")

.mp_code_call <- function(fun, args, assign_to = NULL, data_symbols = c(
                            data = "my_data", rob_data = "rob_data", rob = "rob_data",
                            meta_object = "fit", object = "fit", x = "fit"
                          ), keep = character(), drop_defaults = TRUE, width = 80L) {
  stopifnot(is.character(fun), length(fun) == 1L)
  args <- args %||% list()
  for (name in intersect(names(args), names(data_symbols))) {
    if (!is.null(args[[name]])) args[[name]] <- as.name(data_symbols[[name]])
  }
  args <- Filter(Negate(is.null), args)
  formals_list <- tryCatch(formals(getExportedValue("metapropul", fun)), error = function(e) NULL)
  if (drop_defaults && !is.null(formals_list)) {
    for (name in setdiff(names(args), keep)) {
      if (!name %in% names(formals_list)) next
      # deparse() tolerates the empty symbol of a required argument, which
      # cannot be assigned or tested directly.
      default_text <- paste(deparse(formals_list[[name]]), collapse = "")
      if (!nzchar(default_text) || identical(default_text, "NULL")) next
      default <- tryCatch(eval(parse(text = default_text)[[1L]]), error = function(e) NULL)
      # match.arg-style defaults: the first element is the effective default
      if (is.character(default) && length(default) > 1L) default <- default[[1L]]
      if (!is.null(default) && identical(args[[name]], default)) args[[name]] <- NULL
    }
  }
  # Column names unquoted (backticked by deparse when not syntactic).
  column_args <- if (fun %in% .mp_no_column_functions) character() else .mp_column_args
  for (name in intersect(names(args), column_args)) {
    v <- args[[name]]
    if (is.character(v) && length(v) == 1L && nzchar(v)) args[[name]] <- as.name(v)
  }
  # Positional prefix: the data object(s) and column arguments, in the order
  # of the function's formals, up to the first formal that is absent.
  if (!is.null(formals_list)) {
    positional <- c(names(data_symbols), column_args, "moderators")
    ordered <- intersect(names(formals_list), names(args))
    rest <- setdiff(names(args), ordered)
    args <- args[c(ordered, rest)]
    unnamed <- character()
    for (name in names(formals_list)) {
      if (!name %in% positional || !name %in% names(args)) break
      # An optional data argument (default NULL, e.g. diagnostics =) reads better named.
      if (name %in% names(data_symbols) && identical(paste(deparse(formals_list[[name]]), collapse = ""), "NULL")) break
      unnamed <- c(unnamed, name)
    }
    # studylab/subgroup (and the umbrella key columns) read better named, and
    # a named argument ends the positional run.
    unnamed <- setdiff(unnamed, c("studylab", "subgroup", "outcome", "review", "study"))
    n_pos <- 0L
    for (name in names(args)) { if (!name %in% unnamed) break; n_pos <- n_pos + 1L }
    if (n_pos > 0L) names(args)[seq_len(n_pos)] <- ""
  }
  call <- as.call(c(list(as.name(fun)), args))
  lines <- deparse(call, width.cutoff = width)
  if (!is.null(assign_to)) lines[1L] <- paste(assign_to, "<-", lines[1L])
  paste(lines, collapse = "\n")
}

# Code that recreates the imported dataset.
#' @keywords internal
#' @noRd
.mp_code_import <- function(source = c("example", "upload", "environment"),
                            dataset = NULL, file_name = NULL,
                            derived = character(), symbol = "my_data",
                            sheet = 1L, header = TRUE, separator = ",") {
  source <- match.arg(source)
  lines <- switch(source,
    example = sprintf("%s <- metapropul::%s", symbol, dataset),
    environment = sprintf("%s <- %s", symbol, dataset),
    upload = {
      file_name <- file_name %||% "your-file.csv"
      extension <- tolower(tools::file_ext(file_name))
      if (extension %in% c("xls", "xlsx")) {
        sprintf('%s <- readxl::read_excel("%s", sheet = %d, col_names = %s)',
          symbol, file_name, as.integer(sheet), if (isTRUE(header)) "TRUE" else "FALSE")
      } else {
        sep_arg <- if (identical(separator, ",")) "" else
          sprintf(', sep = "%s"', if (identical(separator, "\t")) "\\t" else separator)
        sprintf('%s <- read.csv("%s", header = %s%s, check.names = FALSE)',
          symbol, file_name, if (isTRUE(header)) "TRUE" else "FALSE", sep_arg)
      }
    }
  )
  paste(c(lines, derived), collapse = "\n")
}

# Assemble the session script from the live records.
#' @keywords internal
#' @noRd
.mp_session_script <- function(records, import_code = NULL,
                               version = as.character(utils::packageVersion("metapropul")),
                               date = Sys.Date()) {
  live <- .mp_records_live(records)
  stage_titles <- c(
    data = "Data", analyse = "Primary meta-analysis", build = "Umbrella review",
    explore = "Explore", assess = "Assess", report = "Report"
  )
  chunks <- c(
    sprintf("# Generated by the metapropul app (metapropul %s) on %s", version, format(date)),
    "library(metapropul)"
  )
  if (!is.null(import_code)) {
    chunks <- c(chunks, "", "# Data", import_code)
    # The import code already covers the Data records.
    live <- Filter(function(r) !identical(r$stage, "data"), live)
  }
  current_stage <- NULL
  for (record in live) {
    if (!identical(record$stage, current_stage)) {
      chunks <- c(chunks, "", paste("#", stage_titles[[record$stage]]))
      current_stage <- record$stage
    }
    chunks <- c(chunks, record$code)
    # Display-only follow-ups (e.g. summary(fit) and the customised forest
    # call) are never part of the engine arguments but belong in the script.
    if (length(record$display$after)) chunks <- c(chunks, record$display$after)
  }
  paste(chunks, collapse = "\n")
}

# Attach the display-only follow-ups (records$after, keyed by record id) to
# the records they belong to, for script and report generation.
#' @keywords internal
#' @noRd
.mp_records_with_after <- function(records, after = NULL) {
  records <- records %||% list()
  for (id in intersect(names(after %||% list()), names(records))) {
    records[[id]]$display$after <- after[[id]]
  }
  records
}
