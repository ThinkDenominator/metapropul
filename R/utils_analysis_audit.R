# Prepare study labels and an explicit row-level inclusion audit.
#' @keywords internal
.prepare_analysis_data <- function(data, required, studylab = NULL,
                                   subgroup = NULL,
                                   missing_action = c("exclude", "error"),
                                   duplicate_action = c("warn", "error", "make_unique"),
                                   singleton_action = c("warn", "retain", "omit", "error")) {
  missing_action <- match.arg(missing_action)
  duplicate_action <- match.arg(duplicate_action)
  singleton_action <- match.arg(singleton_action)
  # Drop foreign data-frame subclasses (e.g. meta's "pairwise") so that row
  # subsetting and dplyr::bind_rows() in the audit never fail on them.
  known <- c("tbl_df", "tbl", "data.frame")
  if (!all(class(data) %in% known)) {
    data <- as.data.frame(data, stringsAsFactors = FALSE)
    class(data) <- "data.frame"
  }

  if (is.null(studylab)) {
    original_labels <- paste0("Study_", seq_len(nrow(data)))
  } else {
    if (!studylab %in% names(data)) {
      stop(sprintf("Column '%s' not found in data.", studylab), call. = FALSE)
    }
    original_labels <- as.character(data[[studylab]])
    bad_label <- is.na(original_labels) | !nzchar(trimws(original_labels))
    if (any(bad_label)) {
      stop("Study labels cannot be missing or empty.", call. = FALSE)
    }
  }

  duplicated_labels <- duplicated(original_labels) |
    duplicated(original_labels, fromLast = TRUE)
  if (any(duplicated_labels) && duplicate_action == "error") {
    stop(
      sprintf("Duplicate study label(s): %s.",
        paste(unique(original_labels[duplicated_labels]), collapse = ", ")),
      call. = FALSE
    )
  }
  if (any(duplicated_labels) && duplicate_action == "warn") {
    warning(
      sprintf(
        "Duplicate study label(s) were made unique by adding (2), (3), ...: %s.",
        paste(unique(original_labels[duplicated_labels]), collapse = ", ")
      ),
      call. = FALSE
    )
  }
  final_labels <- .make_labels_unique(original_labels)

  audit_columns <- unique(c(required, subgroup))
  complete <- stats::complete.cases(data[, audit_columns, drop = FALSE])
  finite <- rep(TRUE, nrow(data))
  for (column in required) {
    if (is.numeric(data[[column]])) {
      finite <- finite & (is.na(data[[column]]) | is.finite(data[[column]]))
    }
  }
  complete <- complete & finite
  reason <- rep(NA_character_, nrow(data))
  if (any(!complete)) {
    reason[!complete] <- vapply(which(!complete), function(i) {
      missing <- audit_columns[vapply(data[i, audit_columns, drop = FALSE],
        function(x) is.na(x[[1]]), logical(1))]
      nonfinite <- required[vapply(data[i, required, drop = FALSE],
        function(x) is.numeric(x) && !is.na(x[[1]]) && !is.finite(x[[1]]),
        logical(1))]
      parts <- c(
        if (length(missing)) paste0("Missing: ", paste(missing, collapse = ", ")),
        if (length(nonfinite)) paste0("Non-finite: ", paste(nonfinite, collapse = ", "))
      )
      paste(parts, collapse = "; ")
    }, character(1))
    if (missing_action == "error") {
      stop(
        sprintf("%d row(s) contain missing or non-finite analysis data.", sum(!complete)),
        call. = FALSE
      )
    }
    subgroup_missing <- !is.null(subgroup) && any(is.na(data[[subgroup]]))
    warning(
      if (subgroup_missing) {
        sprintf(
          paste0("%d study row(s) excluded because required analysis data ",
            "or subgroup assignments were missing or non-finite; excluded ",
            "rows are not used in either the overall or subgroup estimate."),
          sum(!complete)
        )
      } else {
        sprintf(
          "%d study row(s) excluded because required analysis data were missing or non-finite.",
          sum(!complete)
        )
      },
      call. = FALSE
    )
  }

  row_audit <- tibble::tibble(
    SourceRow = seq_len(nrow(data)),
    OriginalStudy = original_labels,
    Study = final_labels,
    Included = complete,
    Reason = reason
  )
  label_audit <- row_audit[duplicated_labels,
    c("SourceRow", "OriginalStudy", "Study"), drop = FALSE]

  list(
    data = data[complete, , drop = FALSE],
    labels = final_labels[complete],
    analysis_data = data[complete, , drop = FALSE],
    excluded_data = data[!complete, , drop = FALSE],
    exclusion_log = row_audit[!complete, , drop = FALSE],
    row_audit = row_audit,
    label_audit = label_audit,
    studylab_name = studylab,
    subgroup_name = subgroup
  )
}

# Apply singleton-subgroup policy after all other row-validity rules. This is
# deliberately separate from .prepare_analysis_data(): an invalid study can
# turn an otherwise valid subgroup into a singleton.
#' @keywords internal
.finalize_subgroups <- function(prepared, subgroup = NULL,
                                singleton_action = c("warn", "retain", "omit", "error")) {
  singleton_action <- match.arg(singleton_action)
  if (is.null(subgroup)) return(list(prepared = prepared, values = NULL))

  # Stray whitespace in a character subgroup column ("random " vs "random")
  # would otherwise create spurious levels.
  if (is.character(prepared$data[[subgroup]])) {
    prepared$data[[subgroup]] <- trimws(prepared$data[[subgroup]])
    prepared$analysis_data <- prepared$data
  }
  values <- prepared$data[[subgroup]]
  counts <- table(as.character(values))
  singleton_levels <- names(counts)[counts < 2L]
  if (length(singleton_levels) && singleton_action == "error") {
    stop(sprintf("Subgroup level(s) with fewer than two studies: %s.",
      paste(singleton_levels, collapse = ", ")), call. = FALSE)
  }
  if (length(singleton_levels) && singleton_action == "omit") {
    bad_idx <- which(as.character(values) %in% singleton_levels)
    prepared <- .audit_invalid_rows(
      prepared, bad_idx,
      sprintf("Singleton subgroup: %s", paste(singleton_levels, collapse = ", ")),
      missing_action = "exclude"
    )
    if (nrow(prepared$data) < 2L) {
      stop("Fewer than 2 studies remain after omitting singleton subgroups.",
        call. = FALSE)
    }
  }

  list(
    prepared = prepared,
    values = .validate_subgroup(prepared$data, subgroup, singleton_action)
  )
}

# Apply scientific row-validity rules after missing/non-finite auditing.
#' @keywords internal
.audit_invalid_rows <- function(prepared, bad_idx, issue, missing_action) {
  if (!length(bad_idx)) return(prepared)
  if (match.arg(missing_action, c("exclude", "error")) == "error") {
    stop(sprintf("%d study row(s) contained %s.", length(bad_idx), issue),
      call. = FALSE)
  }
  d <- prepared$data
  labels <- prepared$labels
  warning(sprintf("%d stud%s excluded (%s): %s", length(bad_idx),
    if (length(bad_idx) == 1L) "y" else "ies", issue,
    paste(labels[bad_idx], collapse = ", ")), call. = FALSE)
  keep <- setdiff(seq_len(nrow(d)), bad_idx)
  included_source_rows <- which(prepared$row_audit$Included)
  source_bad <- included_source_rows[bad_idx]
  prepared$row_audit$Included[source_bad] <- FALSE
  prepared$row_audit$Reason[source_bad] <- issue
  prepared$excluded_data <- dplyr::bind_rows(
    prepared$excluded_data, d[bad_idx, , drop = FALSE])
  prepared$exclusion_log <- prepared$row_audit[
    !prepared$row_audit$Included, , drop = FALSE]
  prepared$data <- d[keep, , drop = FALSE]
  prepared$analysis_data <- prepared$data
  prepared$labels <- labels[keep]
  prepared
}

# Extract the model's subgroup-difference test in a stable tidy form.
#' @keywords internal
.subgroup_test <- function(meta_result, model = c("random", "fixed")) {
  model <- match.arg(model)
  suffix <- if (model == "fixed") "common" else "random"
  statistic <- meta_result[[paste0("Q.b.", suffix)]]
  df <- meta_result[[paste0("df.Q.b.", suffix)]]
  p_value <- meta_result[[paste0("pval.Q.b.", suffix)]]
  method <- paste0(if (model == "fixed") "common-effect" else "random-effects",
    " subgroup difference")
  if (is.null(statistic) || !length(statistic)) return(NULL)
  tibble::tibble(
    statistic = as.numeric(statistic),
    df = as.numeric(df),
    p.value = as.numeric(p_value),
    method = method
  )
}

# ---- Knapp-Hartung guard ----------------------------------------------------
# meta's argument for the ad hoc variance correction of the Knapp-Hartung
# interval; "none" keeps the unadjusted method.
.hk_adhoc_arg <- function(hk_adhoc) {
  hk_adhoc <- match.arg(hk_adhoc, c("none", "se", "ci", "iqwig6"))
  switch(hk_adhoc, none = "", se = "se", ci = "ci", iqwig6 = "IQWiG6")
}

# Warn when an unadjusted Knapp-Hartung interval is narrower than the classic
# random-effects interval, which happens when the studies are homogeneous
# (Q below its degrees of freedom) and can collapse the interval entirely.
# TRUE when the unadjusted HK interval is narrower than the classic one; used
# by the fit-time warning and repeated by summary() as an alert.
.hk_is_narrow <- function(meta_result, hk_adhoc = "none") {
  if (!identical(hk_adhoc, "none")) return(FALSE)
  lower <- meta_result$lower.random; upper <- meta_result$upper.random
  se_classic <- meta_result$seTE.classic
  if (is.null(lower) || is.null(upper) || is.null(se_classic) ||
      any(!is.finite(c(lower[1], upper[1], se_classic[1])))) return(FALSE)
  level <- meta_result$level.ma %||% 0.95
  classic_width <- 2 * stats::qnorm(1 - (1 - level) / 2) * se_classic[1]
  (upper[1] - lower[1]) < classic_width * (1 - 1e-8)
}

.hk_narrow_warning <- function(meta_result, ci_method, hk_adhoc) {
  if (!identical(ci_method, "HK") || !identical(hk_adhoc, "none")) return(invisible(FALSE))
  lower <- meta_result$lower.random; upper <- meta_result$upper.random
  se_classic <- meta_result$seTE.classic
  if (is.null(lower) || is.null(upper) || is.null(se_classic) ||
      any(!is.finite(c(lower[1], upper[1], se_classic[1])))) return(invisible(FALSE))
  level <- meta_result$level.ma %||% 0.95
  classic_width <- 2 * stats::qnorm(1 - (1 - level) / 2) * se_classic[1]
  hk_width <- upper[1] - lower[1]
  if (.hk_is_narrow(meta_result, hk_adhoc)) {
    warning(sprintf(paste(
      "The Knapp-Hartung confidence interval is narrower than the classic",
      "random-effects interval (width %.4g versus %.4g; Q = %.2f on %d df).",
      "With homogeneous or few studies the unadjusted Knapp-Hartung interval",
      "can collapse; consider hk_adhoc = \"se\" (IQWiG ad hoc correction) or",
      "ci_method = \"classic\"."),
      hk_width, classic_width, meta_result$Q, meta_result$df.Q), call. = FALSE)
    return(invisible(TRUE))
  }
  invisible(FALSE)
}

# Stop when too few studies remain, naming the exclusion reasons so the user
# learns WHY (event > n, missing values, ...) rather than only that it happened.
.stop_too_few_studies <- function(prepared, minimum = 2L) {
  log <- prepared$exclusion_log
  reasons <- if (!is.null(log) && nrow(log)) {
    tab <- table(log$Reason)
    paste(sprintf("%d row(s): %s", as.integer(tab), names(tab)), collapse = "; ")
  } else NULL
  stop(sprintf("Fewer than %d complete studies remain for analysis%s.", minimum,
    if (is.null(reasons)) "" else paste0(" after excluding ", reasons)), call. = FALSE)
}


# Unique study labels for display: the second "Rosenthal et al" becomes
# "Rosenthal et al (2)" (not base R's "Rosenthal et al.1"). The same rule is
# used wherever labels are matched later (influence rows, meta-regression),
# so a label made unique here is recognised everywhere.
#' @keywords internal
#' @noRd
.make_labels_unique <- function(x) {
  x <- as.character(x)
  counts <- stats::ave(seq_along(x), x, FUN = seq_along)
  dup <- x %in% x[duplicated(x)]
  out <- x
  out[dup & counts > 1L] <- sprintf("%s (%d)", x[dup & counts > 1L], counts[dup & counts > 1L])
  # Guard against a collision with an existing label such as "A (2)".
  if (anyDuplicated(out)) out <- make.unique(out, sep = " #")
  out
}

# Resolve a column argument that may be given unquoted or as a string.
#
#   meta_prop(dat, tpos, npos, studylab = author)
#   meta_prop(dat, "tpos", "npos", studylab = "author")
#
# `expr` is substitute(<argument>). A bare name that matches a column of
# `data` is that column; any other expression (a string, a variable holding a
# string, NULL) is evaluated in the caller's environment as usual. A bare name
# that is neither a column nor an object gives one clear error instead of R's
# "object not found".
#' @keywords internal
#' @noRd
.col_name <- function(expr, data, env, arg) {
  if (is.null(expr)) return(NULL)
  if (is.symbol(expr)) {
    name <- as.character(expr)
    if (!nzchar(name)) {
      stop(sprintf("Argument '%s' is missing, with no default.", arg), call. = FALSE)
    }
    if (is.data.frame(data) && name %in% names(data)) {
      # A bare name that is a column wins, unless the same name is a variable
      # holding another column's name (a wrapper passing `studylab = studylab`).
      if (exists(name, envir = env)) {
        value <- get(name, envir = env)
        if (is.character(value) && length(value) == 1L && value %in% names(data)) return(value)
      }
      return(name)
    }
    if (!exists(name, envir = env)) {
      stop(sprintf(
        "'%s' is neither a column of the data nor an object in your workspace (argument '%s'). Column names may be given unquoted or as strings.",
        name, arg), call. = FALSE)
    }
  }
  eval(expr, env)
}


# Informational messages (where a plot went, what was saved, which test ran).
# Silenced with options(metapropul.quiet = TRUE); warnings and errors are
# never affected.
#' @keywords internal
#' @noRd
.msg <- function(...) {
  if (!isTRUE(getOption("metapropul.quiet", FALSE))) message(...)
  invisible(NULL)
}
