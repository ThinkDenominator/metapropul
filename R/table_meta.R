
# Show a gt table the way the calling context expects. In the console the
# table opens in the Viewer and the object is returned invisibly (one display).
# Inside knitr/Quarto an explicit print() would emit the raw HTML as text, so
# the object is returned visibly and knitr renders it through knit_print().
.show_gt <- function(gt_tbl) {
  if (isTRUE(getOption("knitr.in.progress"))) return(gt_tbl)
  print(gt_tbl)
  invisible(gt_tbl)
}

#' Summary table for meta-analysis results
#'
#' Produces a publication-ready table from a supported metapropul
#' meta-analysis object. Includes study-level
#' estimates, a pooled row, and a footnote explaining I\eqn{^2}. When the
#' fitted analysis contains subgroups, each study's subgroup membership is
#' included as a separate column.
#'
#' @param meta_result A supported metapropul meta-analysis object.
#' @param title Optional character string for the table title. No title is
#'   added when `NULL` (the default).
#' @param save_as One of \code{"viewer"} (default), \code{"docx"} (Word), or
#'   \code{"pdf"}.
#' @param filename Optional file path. If \code{NULL}, a timestamped file is
#'   created in \code{tempdir()}.
#'
#' @return A \code{gt} table (invisibly when saving to file).
#'
#' @examples
#' \donttest{
#' data(dat_bcg, package = "metapropul")
#' result <- meta_prop(
#'   data = dat_bcg, event = "tpos", n = "npos",
#'   studylab = "author"
#' )
#' table_meta(result)
#' }
#'
#' @importFrom dplyr bind_rows
#' @importFrom tibble tibble
#' @export
table_meta <- function(meta_result,
                       title = NULL,
                       save_as = c("viewer", "docx", "pdf"),
                       filename = NULL) {
  save_as <- match.arg(save_as)

  if (!inherits(meta_result, c("meta_ratio", "meta_mean", "meta_prop",
      "meta_generic", "meta_cor", "meta_rate"))) {
    stop(
      "Only supports metapropul meta-analysis objects.",
      call. = FALSE
    )
  }

  gt_tbl <- if (inherits(meta_result, "meta_ratio")) {
    .table_meta_ratio(meta_result, title)
  } else if (inherits(meta_result, "meta_mean")) {
    .table_meta_mean(meta_result, title)
  } else if (inherits(meta_result, "meta_prop")) {
    .table_meta_prop(meta_result, title)
  } else {
    .table_meta_additional(meta_result, title)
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
      paste0("table_meta_", format(Sys.time(), "%Y%m%d%H%M%S"), ".", ext)
    )
  }

  gt::gtsave(gt_tbl, filename = filename)
  .msg("Table saved to: ", normalizePath(filename, mustWork = FALSE))
  invisible(gt_tbl)
}

#' @keywords internal
.table_meta_additional <- function(meta_result, title = NULL) {
  studies <- meta_result$table
  pooled <- meta_result$meta.summary
  display <- tibble::tibble(
    Study = c(studies$Study, "Pooled"),
    Subgroup = if (isTRUE(meta_result$subgroup))
      c(as.character(studies$subgroup), "") else NULL,
    `Weight (%)` = c(studies$weight, if (all(is.na(studies$weight))) NA_real_ else 100),
    `Estimate [95% CI]` = c(
      .fmt_ci(studies$Estimate, studies$lower, studies$upper, digits = 3L),
      paste0(.fmt_ci(pooled$Estimate, pooled$lower, pooled$upper, digits = 3L),
        "  (I\u00b2\u00a0=\u00a0", .format_i2(pooled$I2), "%)")
    )
  )
  effect_label <- if (inherits(meta_result, "meta_cor")) {
    "Correlation [95% CI]"
  } else if (inherits(meta_result, "meta_rate")) {
    paste0("Rate per ", .fmt_scale(meta_result$settings$irscale), " [95% CI]")
  } else {
    paste0(meta_result$measure, " [95% CI]")
  }
  gt::gt(display) |>
    .gt_optional_title(title) |>
    gt::cols_label(`Estimate [95% CI]` = effect_label) |>
    gt::fmt_number(columns = "Weight (%)", decimals = 1) |>
    gt::sub_missing(columns = gt::everything(), missing_text = "\u2014") |>
    gt::tab_style(style = gt::cell_text(weight = "bold"),
      locations = gt::cells_body(rows = Study == "Pooled")) |>
    gt::tab_source_note(.i2_footnote)
}

# -- Shared helpers ------------------------------------------------------------

# I-squared footnote for tables and captions: one sentence, cautionary.
.i2_footnote <- paste0(
  "I\u00b2 = percentage of total variability in the observed effects due to ",
  "between-study heterogeneity (Higgins & Thompson 2002); the amount of ",
  "heterogeneity is Tau\u00b2 and the prediction interval.")
.i2_caveat_short <- .i2_footnote

# Add a heading only when the caller explicitly requests one.
#' @keywords internal
.gt_optional_title <- function(table, title = NULL) {
  table <- table |>
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_column_labels()
    ) |>
    gt::tab_options(
      data_row.padding = gt::px(7),
      column_labels.padding = gt::px(9),
      table_body.hlines.style = "solid",
      table_body.hlines.color = "#E5E7EB"
    )
  if (!is.null(title) && length(title) == 1L && nzchar(title)) {
    gt::tab_header(table, title = title)
  } else table
}

.pooled_vals <- function(m, model) {
  if (identical(model, "random")) {
    list(est = m$TE.random, lo = m$lower.random, hi = m$upper.random)
  } else {
    list(est = m$TE.common, lo = m$lower.common, hi = m$upper.common)
  }
}

# -- .table_meta_ratio ---------------------------------------------------------
#' @noRd
.table_meta_ratio <- function(meta_result, title = NULL) {
  m <- meta_result$meta
  tbl <- meta_result$table
  k <- nrow(tbl)

  col_label <- switch(meta_result$measure,
    OR = "Odds Ratio [95% CI]",
    RR = "Risk Ratio [95% CI]",
    HR = "Hazard Ratio [95% CI]",
    "Effect [95% CI]"
  )

  df <- tibble::tibble(
    Study = tbl$Study,
    Subgroup = if (isTRUE(meta_result$subgroup))
      as.character(tbl$subgroup) else NULL,
    Events = if (!is.null(m$event.e)) {
      paste0(m$event.e, "/", m$n.e, " vs ", m$event.c, "/", m$n.c)
    } else {
      NA_character_
    },
    `Weight (%)` = round(tbl$weight, 1),
    `Estimate [95% CI]` = .fmt_ci(tbl$Estimate, tbl$lower, tbl$upper)
  )

  pv <- .pooled_vals(m, meta_result$model)

  pooled_row <- tibble::tibble(
    Study = "Pooled",
    Subgroup = if (isTRUE(meta_result$subgroup)) "" else NULL,
    Events = if (!is.null(m$event.e)) {
      paste0(sum(m$event.e, na.rm = TRUE), "/", sum(m$n.e, na.rm = TRUE), " vs ",
        sum(m$event.c, na.rm = TRUE), "/", sum(m$n.c, na.rm = TRUE))
    } else "",
    `Weight (%)` = if (all(is.na(tbl$weight))) NA_real_ else 100,
    `Estimate [95% CI]` = paste0(
      .fmt_ci(exp(pv$est), exp(pv$lo), exp(pv$hi)),
      "  (I\u00b2\u00a0=\u00a0", .format_i2(m$I2), "%)"
    )
  )

  display <- dplyr::bind_rows(df, pooled_row)
  if (all(is.na(df$Events))) display$Events <- NULL

  display |>
    gt::gt() |>
    .gt_optional_title(title) |>
    gt::cols_label(`Estimate [95% CI]` = col_label) |>
    gt::fmt_number(columns = "Weight (%)", decimals = 1) |>
    gt::sub_missing(columns = gt::everything(), missing_text = "\u2014") |>
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_body(rows = Study == "Pooled")
    ) |>
    gt::tab_footnote(
      footnote = .i2_footnote,
      locations = gt::cells_body(
        columns = `Estimate [95% CI]`,
        rows = Study == "Pooled"
      )
    )
}

# -- .table_meta_mean ----------------------------------------------------------
#' @noRd
.table_meta_mean <- function(meta_result, title = NULL) {
  m <- meta_result$meta
  tbl <- meta_result$table
  k <- nrow(tbl)

  col_label <- if (identical(meta_result$measure, "SMD")) {
    "SMD [95% CI]"
  } else {
    "Mean Difference [95% CI]"
  }

  has_arms <- !is.null(m$mean.e) && !is.null(m$sd.e)
  has_n <- !is.null(m$n.e) && !is.null(m$n.c)

  df <- tibble::tibble(
    Study = tbl$Study,
    Subgroup = if (isTRUE(meta_result$subgroup))
      as.character(tbl$subgroup) else NULL,
    `Mean (SD)` = if (has_arms) {
      paste0(
        .fmt_est(m$mean.e), " (", .fmt_est(m$sd.e), ") vs ",
        .fmt_est(m$mean.c), " (", .fmt_est(m$sd.c), ")"
      )
    } else {
      NA_character_
    },
    Total = if (has_n) m$n.e + m$n.c else NA_real_,
    `Weight (%)` = round(tbl$weight, 1),
    `Estimate [95% CI]` = .fmt_ci(tbl$Estimate, tbl$lower, tbl$upper)
  )

  pv <- .pooled_vals(m, meta_result$model)

  pooled_row <- tibble::tibble(
    Study = "Pooled",
    Subgroup = if (isTRUE(meta_result$subgroup)) "" else NULL,
    `Mean (SD)` = "",
    Total = if (has_n) sum(m$n.e + m$n.c, na.rm = TRUE) else NA_real_,
    `Weight (%)` = if (all(is.na(tbl$weight))) NA_real_ else 100,
    `Estimate [95% CI]` = paste0(
      .fmt_ci(pv$est, pv$lo, pv$hi),
      "  (I\u00b2\u00a0=\u00a0", .format_i2(m$I2), "%)"
    )
  )

  display <- dplyr::bind_rows(df, pooled_row)
  if (!has_arms) display$`Mean (SD)` <- NULL
  if (!has_n) display$Total <- NULL

  display |>
    gt::gt() |>
    .gt_optional_title(title) |>
    gt::cols_label(`Estimate [95% CI]` = col_label) |>
    gt::fmt_number(columns = "Weight (%)", decimals = 1) |>
    gt::sub_missing(columns = gt::everything(), missing_text = "\u2014") |>
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_body(rows = Study == "Pooled")
    ) |>
    gt::tab_footnote(
      footnote = .i2_footnote,
      locations = gt::cells_body(
        columns = `Estimate [95% CI]`,
        rows = Study == "Pooled"
      )
    )
}

# -- .table_meta_prop ----------------------------------------------------------
#' @noRd
.table_meta_prop <- function(meta_result, title = NULL) {
  m <- meta_result$meta
  tbl <- meta_result$table
  s <- meta_result$meta.summary
  k <- nrow(tbl)

  df <- tibble::tibble(
    Study = tbl$Study,
    Subgroup = if (isTRUE(meta_result$subgroup))
      as.character(tbl$subgroup) else NULL,
    Events = m$event,
    Total = m$n,
    `Weight (%)` = round(tbl$weight, 1),
    `Proportion [95% CI]` = .fmt_ci(tbl$Proportion, tbl$lower, tbl$upper, digits = 1L, suffix = "%")
  )

  pooled_row <- tibble::tibble(
    Study = "Pooled",
    Subgroup = if (isTRUE(meta_result$subgroup)) "" else NULL,
    Events = sum(m$event, na.rm = TRUE),
    Total = sum(m$n, na.rm = TRUE),
    `Weight (%)` = if (all(is.na(tbl$weight))) NA_real_ else 100,
    `Proportion [95% CI]` = paste0(
      .fmt_ci(s$Estimate, s$lower, s$upper, digits = 1L, suffix = "%"),
      "  (I\u00b2\u00a0=\u00a0", .format_i2(s$I2), "%)"
    )
  )

  dplyr::bind_rows(df, pooled_row) |>
    gt::gt() |>
    .gt_optional_title(title) |>
    gt::fmt_number(columns = "Weight (%)", decimals = 1) |>
    gt::sub_missing(columns = gt::everything(), missing_text = "\u2014") |>
    gt::tab_style(
      style = gt::cell_text(weight = "bold"),
      locations = gt::cells_body(rows = Study == "Pooled")
    ) |>
    gt::tab_footnote(
      footnote = .i2_footnote,
      locations = gt::cells_body(
        columns = `Proportion [95% CI]`,
        rows = Study == "Pooled"
      )
    )
}
