#' Leave-one-out influence table
#'
#' Produces a publication-ready table of leave-one-out pooled estimates from a
#' any fitted metapropul meta-analysis object.
#'
#' @param object A fitted metapropul meta-analysis object.
#' @param title Optional character string for the table title. No title is
#'   added when `NULL` (the default).
#' @param include_heterogeneity Logical. Include I\eqn{^2} and Tau\eqn{^2}
#'   columns (default \code{TRUE}).
#' @param save_as One of \code{"viewer"} (default), \code{"docx"}, or
#'   \code{"pdf"}.
#' @param filename Optional file path. If \code{NULL}, a timestamped file is
#'   created in \code{tempdir()} when saving to file.
#'
#' @return A \code{gt} table, invisibly if saved to file.
#'
#' @examples
#' \donttest{
#' data(dat_bcg, package = "metapropul")
#' result <- meta_prop(
#'   data = dat_bcg,
#'   event = "tpos",
#'   n = "npos",
#'   studylab = "author"
#' )
#' table_influence(result)
#' }
#'
#' @importFrom tibble tibble
#' @importFrom tidyselect all_of
#' @export
table_influence <- function(object,
                            title = NULL,
                            include_heterogeneity = TRUE,
                            save_as = c("viewer", "docx", "pdf"),
                            filename = NULL) {
  save_as <- match.arg(save_as)

  if (!inherits(object, c("meta_prop", "meta_ratio", "meta_mean",
      "meta_generic", "meta_cor", "meta_rate"))) {
    stop(
      paste0("Object must be of class meta_prop, meta_ratio, meta_mean, ",
        "meta_generic, meta_cor, or meta_rate."),
      call. = FALSE
    )
  }

  infl_obj <- object$influence.meta

  if (is.null(infl_obj) || !inherits(infl_obj, "metainf")) {
    stop(
      "No valid influence analysis found. Ensure the object contains ",
      "a raw 'metainf' object in $influence.meta.",
      call. = FALSE
    )
  }

  required_fields <- c("studlab", "TE", "lower", "upper")
  missing_fields <- required_fields[
    !vapply(required_fields, function(x) !is.null(infl_obj[[x]]), logical(1))
  ]

  if (length(missing_fields) > 0L) {
    stop(
      sprintf(
        "Influence analysis object is missing required field(s): %s.",
        paste(missing_fields, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  keep <- !is.na(infl_obj$studlab) &
    infl_obj$studlab != " " &
    !is.na(infl_obj$TE) &
    !is.na(infl_obj$lower) &
    !is.na(infl_obj$upper)

  if (!any(keep)) {
    stop(
      "No valid leave-one-out influence results available to tabulate.",
      call. = FALSE
    )
  }

  is_prop <- inherits(object, "meta_prop")
  is_ratio <- inherits(object, "meta_ratio")

  if (is_prop) {
    bt_n <- if (object$sm == "PFT") {
      .leave_one_out_harmonic_n(object$meta$n, object$meta$studlab,
        infl_obj$studlab[keep])
    } else NULL
    est <- .backtransform_prop(infl_obj$TE[keep], object$sm, bt_n) * 100
    lower <- .backtransform_prop(infl_obj$lower[keep], object$sm, bt_n) * 100
    upper <- .backtransform_prop(infl_obj$upper[keep], object$sm, bt_n) * 100
  } else if (is_ratio) {
    est <- exp(infl_obj$TE[keep])
    lower <- exp(infl_obj$lower[keep])
    upper <- exp(infl_obj$upper[keep])
  } else if (inherits(object, "meta_cor")) {
    est <- tanh(infl_obj$TE[keep])
    lower <- tanh(infl_obj$lower[keep])
    upper <- tanh(infl_obj$upper[keep])
  } else if (inherits(object, "meta_rate")) {
    irscale <- object$settings$irscale
    est <- exp(infl_obj$TE[keep]) * irscale
    lower <- exp(infl_obj$lower[keep]) * irscale
    upper <- exp(infl_obj$upper[keep]) * irscale
  } else if (inherits(object, "meta_generic") &&
      identical(object$settings$backtransform, "exp")) {
    est <- exp(infl_obj$TE[keep])
    lower <- exp(infl_obj$lower[keep])
    upper <- exp(infl_obj$upper[keep])
  } else {
    est <- infl_obj$TE[keep]
    lower <- infl_obj$lower[keep]
    upper <- infl_obj$upper[keep]
  }

  df <- tibble::tibble(
    Study = infl_obj$studlab[keep],
    # Proportions are on the percentage scale, as in table_meta(): say so.
    `Estimate [95% CI]` = if (is_prop) .fmt_ci(est, lower, upper, digits = 1L, suffix = "%")
      else .fmt_ci(est, lower, upper, digits = if (inherits(object, c("meta_cor", "meta_generic"))) 3L else 2L)
  )

  i2_col <- "I\u00b2 (% variability)"
  tau2_col <- "Tau\u00b2"

  if (isTRUE(include_heterogeneity)) {
    if (!is.null(infl_obj$I2)) {
      df[[i2_col]] <- vapply(infl_obj$I2[keep], .format_i2, numeric(1))
    }

    if (!is.null(infl_obj$tau2)) {
      df[[tau2_col]] <- round(infl_obj$tau2[keep], 4)
    }
  }

  col_label <- switch(object$measure,
                      Proportion = "Pooled Proportion (%)",
                      "Mean Difference" = "Mean Difference [95% CI]",
                      SMD = "SMD [95% CI]",
                      OR = "Odds Ratio [95% CI]",
                      RR = "Risk Ratio [95% CI]",
                      HR = "Hazard Ratio [95% CI]",
                      Correlation = "Correlation [95% CI]",
                      "Incidence rate" = paste0("Rate per ", .fmt_scale(object$settings$irscale),
                        " [95% CI]"),
                      "Estimate [95% CI]"
  )

  gt_tbl <- gt::gt(df) |>
    .gt_optional_title(title) |>
    gt::sub_missing(columns = gt::everything(), missing_text = "\u2014") |>
    gt::cols_label(`Estimate [95% CI]` = col_label)

  if (isTRUE(include_heterogeneity) && i2_col %in% names(df)) {
    gt_tbl <- gt_tbl |>
      gt::tab_footnote(
        footnote = .i2_footnote,
        locations = gt::cells_column_labels(
          columns = tidyselect::all_of(i2_col)
        )
      )
  }

  if (identical(save_as, "viewer")) {
    return(.show_gt(gt_tbl))
  }

  ext <- switch(save_as,
                docx = "docx",
                pdf = "pdf"
  )

  if (is.null(filename)) {
    filename <- file.path(
      tempdir(),
      paste0(
        "table_influence_",
        format(Sys.time(), "%Y%m%d%H%M%S"),
        ".",
        ext
      )
    )
  }

  gt::gtsave(gt_tbl, filename = filename)
  .msg("Table saved to: ", normalizePath(filename, mustWork = FALSE))

  invisible(gt_tbl)
}
