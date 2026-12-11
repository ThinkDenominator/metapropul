#' Validate risk-of-bias data
#'
#' Checks study labels, domain columns, and judgement levels against a supported
#' risk-of-bias template without creating a plot.
#'
#' @param rob_data A data frame containing study labels and judgements.
#' @param studylab Study-label column; recognised when not given (see [plot_rob()]).
#' @param tool Risk-of-bias or appraisal tool; see [plot_rob()].
#' @param domains Judgement columns; every other column when not given.
#' @param levels Optional allowed levels for a custom tool.
#' @param colours Optional custom colours.
#' @param has_overall Whether a custom tool has an overall judgement.
#' @param missing_action Handling of missing judgements: `"warn"` (default),
#'   `"error"`, or `"allow"`.
#' @return A list containing the resolved template, validated domains, and a
#'   frequency table of judgements.
#' @template column-names
#' @export
validate_rob <- function(rob_data, studylab = NULL, tool = "GENERIC", domains = NULL,
                         levels = NULL, colours = NULL, has_overall = TRUE,
                         missing_action = c("warn", "error", "allow")) {
  # Column arguments may be given unquoted (tpos) or as strings ("tpos").
  .env <- parent.frame()
  studylab <- .col_name(substitute(studylab), rob_data, .env, "studylab")
  guess <- .rob_guess(rob_data, studylab, domains, tool, levels, colours)
  studylab <- guess$studylab; domains <- guess$domains; tool <- guess$tool
  levels <- guess$levels; colours <- guess$colours
  template <- .get_rob_template(tool, domains, levels, colours, has_overall)
  if (is.null(domains)) domains <- template$domains
  if (is.null(domains) || !length(domains)) {
    stop("'domains' must be provided for this tool.", call. = FALSE)
  }
  validated <- .validate_rob_data(rob_data, studylab, domains, template,
    missing_action = missing_action)
  long <- .prepare_rob_long(validated$data, studylab, domains)
  long$Judgement <- as.character(long$Judgement)
  long$Judgement[is.na(long$Judgement)] <- "Missing"
  long$Judgement <- factor(long$Judgement,
    levels = c(template$levels, "Missing"))
  frequencies <- dplyr::count(long, Domain, Judgement, name = "Studies",
    .drop = FALSE)
  structure(list(valid = TRUE, template = template, domains = domains,
    frequencies = frequencies, data = validated$data,
    missing_judgements = validated$missing), class = "rob_validation")
}

#' Tabulate subgroup meta-analysis results
#'
#' Returns full-precision subgroup estimates and the test for subgroup
#' differences, or formats them as a `gt` table.
#'
#' @param object Any fitted metapropul meta-analysis object with a subgroup
#'   variable.
#' @param output `"gt"` or `"data"`.
#' @param digits Display precision for `output = "gt"`.
#' @param title Optional table title.
#' @param save_as One of `"viewer"`, `"docx"`, or `"pdf"`. Ignored when
#'   `output = "data"`.
#' @param filename Optional export path.
#' @return A `gt` table, invisibly when saved, or a list containing subgroup
#'   estimates and the subgroup-difference test.
#' @export
table_subgroups <- function(object, output = c("gt", "data"), digits = 3L,
                            title = NULL,
                            save_as = c("viewer", "docx", "pdf"),
                            filename = NULL) {
  if (!inherits(object, c("meta_ratio", "meta_mean", "meta_prop",
      "meta_generic", "meta_cor", "meta_rate"))) {
    stop("'object' must be a supported metapropul meta-analysis.", call. = FALSE)
  }
  output <- match.arg(output)
  save_as <- match.arg(save_as)
  estimates <- object$meta.subgroup.summary
  if (is.null(estimates) || !nrow(estimates)) {
    stop("The object does not contain a subgroup analysis.", call. = FALSE)
  }
  result <- list(estimates = estimates, test = object$subgroup_test)
  if (output == "data") return(result)
  # Same house style as table_meta(): one "estimate [95% CI]" column, the
  # prediction interval, Tau^2 with its interval, Q with df and p, I^2.
  is_prop <- inherits(object, "meta_prop")
  est_digits <- if (is_prop) 1L else min(as.integer(digits), 3L)
  suffix <- if (is_prop) "%" else ""
  tau_capped <- is.numeric(estimates$Tau2.upper) &
    !is.na(estimates$Tau2.upper) & estimates$Tau2.upper >= 100
  fmt_p <- function(p) ifelse(is.na(p), NA_character_,
    ifelse(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 3L)))
  tau_ci <- ifelse(is.na(estimates$Tau2), NA_character_, paste0(
    .fmt_est(estimates$Tau2, 4L),
    ifelse(is.na(estimates$Tau2.lower), "", paste0(" [", .fmt_est(estimates$Tau2.lower, 4L), ", ",
      ifelse(tau_capped, "\u2265 100", .fmt_est(estimates$Tau2.upper, 4L)), "]"))))
  display <- tibble::tibble(
    Subgroup = estimates$Subgroup,
    k = estimates$k,
    `Estimate [95% CI]` = .fmt_ci(estimates$Estimate, estimates$lower, estimates$upper,
      digits = est_digits, suffix = suffix),
    `p` = fmt_p(estimates$p.value),
    `Prediction interval` = ifelse(is.na(estimates$pred.lower), NA_character_,
      paste0(.fmt_est(estimates$pred.lower, est_digits), suffix, " to ",
        .fmt_est(estimates$pred.upper, est_digits), suffix)),
    tau2_ci = tau_ci,
    `Q (df)` = ifelse(is.na(estimates$Q), NA_character_,
      paste0(.fmt_est(estimates$Q, 2L), " (", estimates$Q.df, ")")),
    `Q p` = fmt_p(estimates$Q.p.value),
    i2 = ifelse(is.na(estimates$I2), NA_character_, .fmt_est(estimates$I2, 1L))
  )
  names(display)[names(display) == "tau2_ci"] <- "Tau\u00b2 [95% CI]"
  names(display)[names(display) == "i2"] <- "I\u00b2 (%)"
  effect_label <- if (is_prop) "Proportion [95% CI]" else
    if (!is.null(object$measure)) paste0(object$measure, " [95% CI]") else "Estimate [95% CI]"
  note <- if (is.null(object$subgroup_test)) {
    "Test for subgroup differences: not available."
  } else sprintf("Test for subgroup differences: Q = %s, df = %g, p %s.",
    .fmt_est(object$subgroup_test$statistic, 2L), object$subgroup_test$df,
    .fmt_pval(object$subgroup_test$p.value))
  table <- gt::gt(display) |>
    .gt_optional_title(title) |>
    gt::cols_label(`Estimate [95% CI]` = effect_label, `Q p` = "p (Q)") |>
    gt::sub_missing(columns = gt::everything(), missing_text = "\u2014") |>
    gt::tab_source_note(note)
  if (any(is.na(estimates$pred.lower) & estimates$k < 3L)) {
    table <- gt::tab_source_note(table,
      "Prediction intervals are not reported for subgroups with fewer than three studies.")
  }
  if (any(tau_capped)) {
    table <- gt::tab_source_note(table,
      "\u2265 100: the upper confidence limit of Tau\u00b2 is unbounded for this subgroup.")
  }
  if (identical(save_as, "viewer")) return(table)
  if (is.null(filename)) {
    filename <- file.path(tempdir(), paste0(
      "table_subgroups_", format(Sys.time(), "%Y%m%d%H%M%S"), ".", save_as
    ))
  }
  gt::gtsave(table, filename = filename)
  .msg("Table saved to: ", normalizePath(filename, mustWork = FALSE))
  invisible(table)
}

#' Tabulate publication-bias diagnostics
#'
#' @param object A result returned by [publication_bias()].
#' @param output `"gt"` or `"data"`.
#' @param title Optional title.
#' @return A `gt` table or data frame containing method availability, test
#'   statistics, p-values, failure reasons, and the adjusted trim-and-fill
#'   estimate on its documented display scale. Limit meta-analysis availability
#'   is reported even when no plot was requested. For trim-and-fill, `Statistic`
#'   is the number of imputed studies and no p-value is reported.
#' @export
table_publication_bias <- function(object, output = c("gt", "data"),
                                   title = NULL) {
  if (!inherits(object, "publication_bias_result")) {
    stop("'object' must be returned by publication_bias().", call. = FALSE)
  }
  output <- match.arg(output)
  if (output == "data") return(object$status)
  status <- object$status
  # The adjusted estimates carry their scale in the column heading (and a %
  # suffix for proportions); "Available"/"Reason" appear only when a method
  # could not be run.
  scale <- unique(stats::na.omit(status$DisplayScale))
  is_pct <- length(scale) == 1L && identical(scale, "percent")
  suffix <- if (is_pct) "%" else ""
  measure <- if (!is.null(object$adjusted$Measure)) object$adjusted$Measure[[1L]] else
    switch(scale[1L] %||% "analysis", ratio = "Ratio", percent = "Proportion",
      correlation = "Correlation", "incidence rate" = "Rate", "Estimate")
  adjusted_label <- paste0("Adjusted ", sub(" \\(%\\)$", "", measure), " [95% CI]")
  display <- data.frame(
    Method = c(Egger = "Egger's test", Begg = "Begg's test", TrimFill = "Trim-and-fill",
      LimitMeta = "Limit meta-analysis")[status$Method],
    Statistic = ifelse(status$Method == "TrimFill",
      ifelse(is.na(status$Statistic), NA_character_, sprintf("%d imputed", as.integer(round(status$Statistic)))),
      ifelse(is.na(status$Statistic), NA_character_, formatC(status$Statistic, format = "f", digits = 3))),
    p = ifelse(is.na(status$`p-value`), NA_character_,
      ifelse(status$`p-value` < 0.001, "< 0.001", formatC(status$`p-value`, format = "f", digits = 3))),
    Adjusted = ifelse(is.na(status$AdjustedEstimate), NA_character_,
      .fmt_ci(status$AdjustedEstimate, status$AdjustedLower, status$AdjustedUpper,
        digits = if (is_pct) 1L else 2L, suffix = suffix)),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  if (!all(status$Available)) {
    display$Available <- ifelse(status$Available, "Yes", "No")
    display$Reason <- status$Reason
  }
  names(display)[names(display) == "Adjusted"] <- adjusted_label
  gt::gt(display) |>
    .gt_optional_title(title) |>
    gt::sub_missing(columns = gt::everything(), missing_text = "\u2014") |>
    gt::tab_source_note(
      "Egger and Begg: asymmetry tests (statistic and p). Trim-and-fill (statistic = studies imputed) and limit meta-analysis: adjusted estimates as sensitivity analyses, not corrections."
    )
}
