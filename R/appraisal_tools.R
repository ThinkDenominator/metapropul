#' List supported risk-of-bias and critical-appraisal tools
#'
#' Lists the built-in templates available to [appraisal_template()],
#' [validate_appraisal()], and the risk-of-bias plotting functions. Checklist
#' wording is not reproduced: item columns use stable short codes and users
#' should complete them alongside the linked official instrument.
#'
#' @param family Optional family filter, for example `"JBI"`, `"CASP"`, or
#'   `"NOS"`.
#' @return A data frame with tool keys, study designs, versions, allowed
#'   judgements, scoring guidance, and official source links.
#' @export
list_appraisal_tools <- function(family = NULL) {
  tools <- .rob_templates[vapply(.rob_templates, function(x) !is.null(x$domains), logical(1))]
  out <- do.call(rbind, lapply(names(tools), function(key) {
    x <- tools[[key]]
    data.frame(
      tool = key, name = x$tool, family = x$family %||% "Risk of bias",
      design = x$design %||% NA_character_, version = x$version %||% NA_character_,
      items = length(x$domains), judgements = paste(x$levels, collapse = " | "),
      overall = isTRUE(x$has_overall), scoring = x$scoring %||% NA_character_,
      source = x$source %||% NA_character_, stringsAsFactors = FALSE
    )
  }))
  rownames(out) <- NULL
  if (!is.null(family)) out <- out[tolower(out$family) %in% tolower(family), , drop = FALSE]
  out
}

#' Create an appraisal data template
#'
#' Creates a ready-to-write data frame with one study-label column and the
#' exact item columns and allowed values required by a built-in tool.
#'
#' Item columns carry short codes (`D1`, `Q1`, `S1`, ...) rather than the
#' checklist wording, which is not bundled: fill the template alongside the
#' official instrument linked in [list_appraisal_tools()]. Figures built from
#' the template (`plot_rob()`, `forest_meta(rob = )`) label the columns with
#' the tool's domain names where these are short and public, and with the
#' codes otherwise.
#'
#' @param tool Built-in tool key (default `"ROB2"`); see
#'   [list_appraisal_tools()]. A fitted metapropul model may be given here
#'   instead: `appraisal_template(fit)` writes a RoB 2 template with one row
#'   per fitted study.
#' @param studies Study labels, a fitted metapropul model (its study labels
#'   are used), or a positive integer giving the number of
#'   placeholder studies.
#' @param studylab Name of the study-label column.
#' @return A data frame. Attributes contain the allowed judgements and source.
#' @export
appraisal_template <- function(tool = "ROB2", studies = 2L, studylab = "Study") {
  fits <- c("meta_ratio", "meta_mean", "meta_prop", "meta_generic", "meta_cor", "meta_rate")
  # appraisal_template(fit): one row per fitted study, RoB 2 by default.
  if (inherits(tool, fits)) {
    studies <- tool; tool <- "ROB2"
  }
  if (inherits(studies, fits)) studies <- as.character(studies$meta$studlab)
  template <- .get_rob_template(tool)
  if (is.null(template$domains)) stop("This tool requires user-supplied domains.", call. = FALSE)
  if (length(studies) == 1L && is.numeric(studies)) {
    if (is.na(studies) || studies < 1 || studies != as.integer(studies))
      stop("'studies' must be a positive integer or a character vector.", call. = FALSE)
    studies <- paste("Study", seq_len(as.integer(studies)))
  }
  studies <- as.character(studies)
  if (!length(studies) || anyNA(studies) || any(!nzchar(trimws(studies))) || anyDuplicated(studies))
    stop("Study labels must be unique and non-empty.", call. = FALSE)
  out <- data.frame(studies, check.names = FALSE, stringsAsFactors = FALSE)
  names(out) <- studylab
  for (domain in template$domains) out[[domain]] <- NA_character_
  attr(out, "judgements") <- template$levels
  attr(out, "source") <- template$source %||% NA_character_
  out
}

#' Validate critical-appraisal data
#'
#' This is the appraisal-focused counterpart to [validate_rob()]. It validates
#' study labels, required item columns, allowed judgements, and missing cells.
#' It does not derive an overall judgement or impose an unpublished quality
#' cut-off. For detailed Newcastle-Ottawa templates it additionally reports
#' the transparent 0--9 star count.
#'
#' @inheritParams validate_rob
#' @return An object of class `appraisal_validation`, also inheriting from
#'   `rob_validation`. It contains canonical data, frequencies, missing cells,
#'   tool metadata, and (for detailed NOS tools) study-level star totals.
#' @template column-names
#' @export
validate_appraisal <- function(rob_data, studylab, tool, domains = NULL,
                               missing_action = c("warn", "error", "allow")) {
  # Column arguments may be given unquoted (tpos) or as strings ("tpos").
  .env <- parent.frame()
  studylab <- .col_name(substitute(studylab), rob_data, .env, "studylab")
  result <- validate_rob(rob_data, studylab, tool = tool, domains = domains,
    missing_action = missing_action)
  if (identical(result$template$family, "NOS")) {
    result$scores <- data.frame(
      Study = result$data[[studylab]],
      Stars = rowSums(result$data[result$domains] == "Star", na.rm = TRUE),
      Maximum = length(result$domains), check.names = FALSE
    )
  } else result$scores <- NULL
  class(result) <- c("appraisal_validation", class(result))
  result
}

#' Summarise critical-appraisal judgements
#'
#' @param object An `appraisal_validation` object, or an appraisal data frame.
#' @inheritParams validate_appraisal
#' @return A list containing domain frequencies and percentages and, where
#'   applicable, Newcastle-Ottawa star totals. Missing judgements remain
#'   explicit in the denominator.
#' @template column-names
#' @export
summarise_appraisal <- function(object, studylab = NULL, tool = NULL,
                                domains = NULL,
                                missing_action = c("warn", "error", "allow")) {
  # Column arguments may be given unquoted (tpos) or as strings ("tpos").
  .env <- parent.frame()
  studylab <- .col_name(substitute(studylab), object, .env, "studylab")
  if (!inherits(object, "appraisal_validation")) {
    if (is.null(studylab) || is.null(tool))
      stop("Provide 'studylab' and 'tool' when 'object' is a data frame.", call. = FALSE)
    object <- validate_appraisal(object, studylab, tool, domains, missing_action)
  }
  frequencies <- object$frequencies
  frequencies$Percent <- 100 * frequencies$Studies /
    stats::ave(frequencies$Studies, frequencies$Domain, FUN = sum)
  list(frequencies = frequencies, scores = object$scores,
    tool = object$template$tool, scoring = object$template$scoring %||% NA_character_)
}

#' Plot critical-appraisal judgements
#'
#' Appraisal-oriented alias for [plot_rob()].
#' @inheritParams plot_rob
#' @return A `ggplot2` object.
#' @template column-names
#' @export
plot_appraisal <- function(rob_data, studylab, tool, domains = NULL,
                           missing_action = c("warn", "error", "allow"),
                           title = NULL) {
  # Column arguments may be given unquoted (tpos) or as strings ("tpos").
  .env <- parent.frame()
  studylab <- .col_name(substitute(studylab), rob_data, .env, "studylab")
  plot_rob(rob_data, studylab, tool = tool, domains = domains,
    missing_action = missing_action, title = title)
}

#' Plot a critical-appraisal summary
#'
#' Appraisal-oriented alias for [plot_rob_summary()].
#' @inheritParams plot_rob_summary
#' @return A `ggplot2` object.
#' @template column-names
#' @export
plot_appraisal_summary <- function(rob_data, studylab, tool, domains = NULL,
                                   as_percent = TRUE,
                                   missing_action = c("warn", "error", "allow"),
                                   missing_denominator = c("all", "assessed"),
                                   title = NULL) {
  # Column arguments may be given unquoted (tpos) or as strings ("tpos").
  .env <- parent.frame()
  studylab <- .col_name(substitute(studylab), rob_data, .env, "studylab")
  plot_rob_summary(rob_data, studylab, tool = tool, domains = domains,
    as_percent = as_percent, missing_action = missing_action,
    missing_denominator = missing_denominator, title = title)
}
