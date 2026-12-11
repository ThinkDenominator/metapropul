#' Meta-analysis of proportions
#'
#' Performs a meta-analysis of proportions using logit (\code{"PLOGIT"}) or
#' Freeman-Tukey double arcsine (\code{"PFT"}) transformation via
#' \code{meta::metaprop()}. Results are expressed as percentages on the
#' back-transformed scale. Prediction intervals, subgroup analysis, and
#' leave-one-out influence analysis are included by default.
#'
#' @param data A data frame with proportion data.
#' @param event Column name for event counts.
#' @param n Column name for total counts.
#' @param studylab Column name for study labels (optional).
#' @param subgroup Optional single character string naming a completely
#'   observed subgroup variable. At least two levels are required. Levels with
#'   only one study are allowed with a warning because their within-subgroup
#'   heterogeneity is not estimable. The default `NULL` performs no subgroup
#'   analysis. Numeric subgroup columns are treated as categorical with a
#'   warning.
#' @param model \code{"random"} (default) or \code{"fixed"}.
#' @param sm Summary measure: \code{"PLOGIT"} (logit, default) or
#'   \code{"PFT"} (Freeman-Tukey double arcsine, retained for sensitivity
#'   analysis). PFT back-transformation is sample-size dependent and may be
#'   misleading; `"PLOGIT"` is preferred for the primary analysis.
#' @param tau_method Tau\eqn{^2} estimator. Default \code{"REML"}.
#' @param ci_method CI method for the pooled estimate.
#' @param hk_adhoc Ad hoc variance correction for the Knapp-Hartung interval
#'   (`ci_method = "HK"`): `"none"` (default, the unadjusted method), `"se"`
#'   (use the classic standard error whenever it is larger; the IQWiG
#'   recommendation), `"ci"` (use the wider of the two intervals) or
#'   `"iqwig6"`. The unadjusted interval can be narrower than the classic one,
#'   or collapse to a point, when studies are homogeneous; a warning is issued
#'   when that happens.
#'   \code{"HK"} (default), \code{"classic"}, or \code{"KR"}.
#' @param prediction_interval Logical. Compute a prediction interval (default
#'   \code{TRUE}).
#' @param missing_action How incomplete analysis rows are handled: `"exclude"`
#'   records and removes them, while `"error"` stops before fitting. When a
#'   subgroup is requested, a missing subgroup assignment excludes that study
#'   from both the overall and subgroup estimates.
#' @param duplicate_action How duplicate study labels are handled: `"warn"`
#'   makes them unique and records the change, `"error"` stops, and
#'   `"make_unique"` records the change without warning.
#' @param singleton_action Handling of subgroup levels containing one study:
#'   `"warn"`, `"retain"`, `"omit"`, or `"error"`.
#' @param subgroup_tau Whether subgroup random-effects models estimate
#'   `"separate"` between-study variances (default) or use a `"common"`
#'   tau-squared across subgroups, as in the conventional RevMan analysis.
#' @param pool_method `"inverse"` for inverse-variance pooling or `"glmm"`
#'   for a random-intercept logistic GLMM. GLMM is available only with
#'   `sm = "PLOGIT"` and `model = "random"`.
#' @param verbose Logical. Print progress messages (default \code{FALSE}).
#' @param incr Non-negative continuity correction used for boundary proportions
#'   in inverse-variance models. Default `0.5`.
#' @param method_incr When to apply `incr`: `"only0"`, `"if0all"`, `"all"`,
#'   or `"user"`, following [meta::metaprop()].
#'
#' @return An object of class \code{"meta_prop"}, a list containing:
#' \describe{
#'   \item{meta}{The fitted \pkg{meta} object on its analysis scale.}
#'   \item{table}{Study estimates, confidence limits, weights, and subgroup
#'   assignments on the percentage scale. Study-level weights are `NA` for
#'   GLMM fits because that model does not define inverse-variance percentage
#'   weights.}
#'   \item{meta.summary}{The pooled estimate, confidence interval, prediction
#'   interval, I-squared, and tau-squared.}
#'   \item{meta.subgroup.summary}{One pooled row per subgroup, or \code{NULL}.}
#'   \item{influence.analysis}{A tidy leave-one-out results table.}
#'   \item{influence.meta}{The underlying \code{metainf} object.}
#'   \item{model,measure,sm,tau_method,ci_method,subgroup}{Analysis settings.}
#' }
#'
#' @details
#' The model is fitted by \code{meta::metaprop()} using inverse-variance
#' weighting. PLOGIT results are back-transformed with the inverse logit. PFT
#' results use the approximate inverse Freeman--Tukey double-arcsine transform;
#' values returned by this package are percentages. For subgroup analyses,
#' the overall model and subgroup models are taken from the same fitted object,
#' and the reported subgroup-difference test is available through
#' \code{summary()}.
#'
#' @section CSV and Excel columns:
#' Use one row per study. The event and total-sample columns must be numeric,
#' with `0 <= event <= n` and `n > 0`. A study-label column and a completely
#' observed subgroup column are optional. Column headers need not literally be
#' `event`, `n`, `studylab`, or `subgroup`; pass the actual header names to the
#' corresponding arguments.
#'
#' @examples
#' \donttest{
#' data(dat_bcg, package = "metapropul")
#' result <- meta_prop(
#'   data     = dat_bcg,
#'   event    = "tpos",
#'   n        = "npos",
#'   studylab = "author"
#' )
#' summary(result)
#' }
#'
#' @importFrom stats plogis
#' @importFrom tibble tibble
#' @template column-names
#' @export
meta_prop <- function(data,
                      event,
                      n,
                      studylab = NULL,
                      subgroup = NULL,
                      model = "random",
                      sm = "PLOGIT",
                      tau_method = "REML",
                      ci_method = "HK",
                      hk_adhoc = c("none", "se", "ci", "iqwig6"),
                      prediction_interval = TRUE,
                      missing_action = c("exclude", "error"),
                      duplicate_action = c("warn", "error", "make_unique"),
                      singleton_action = c("warn", "retain", "omit", "error"),
                      subgroup_tau = c("separate", "common"),
                      pool_method = c("inverse", "glmm"),
                      verbose = FALSE,
                      incr = 0.5,
                      method_incr = c("only0", "if0all", "all", "user")) {
  # Column arguments may be given unquoted (tpos) or as strings ("tpos").
  .env <- parent.frame()
  event <- .col_name(substitute(event), data, .env, "event")
  n <- .col_name(substitute(n), data, .env, "n")
  studylab <- .col_name(substitute(studylab), data, .env, "studylab")
  subgroup <- .col_name(substitute(subgroup), data, .env, "subgroup")
  if (verbose) .msg("Starting meta-analysis of proportions...")

  if (!requireNamespace("meta", quietly = TRUE)) {
    stop("The 'meta' package is required. Install with install.packages('meta').",
      call. = FALSE
    )
  }

  sm <- match.arg(sm, c("PLOGIT", "PFT"))
  model <- match.arg(model, c("random", "fixed"))
  pool_method <- match.arg(pool_method)
  subgroup_tau <- match.arg(subgroup_tau)
  method_incr <- match.arg(method_incr)
  ci_method <- match.arg(ci_method, c("HK", "classic", "KR"))
  hk_adhoc <- match.arg(hk_adhoc)
  tau_method <- match.arg(
    tau_method,
    c("REML", "PM", "DL", "ML", "HS", "SJ", "HE", "EB")
  )
  if (identical(sm, "PFT")) {
    warning(
      "Freeman-Tukey back-transformation is sample-size dependent and can be misleading; prefer sm = 'PLOGIT'.",
      call. = FALSE
    )
  }
  if (pool_method == "glmm" && (sm != "PLOGIT" || model != "random")) {
    stop("'pool_method = glmm' requires sm = 'PLOGIT' and model = 'random'.",
      call. = FALSE)
  }
  effective_tau_method <- if (pool_method == "glmm") "ML" else tau_method
  if (!is.numeric(incr) || length(incr) != 1L || !is.finite(incr) || incr < 0) {
    stop("'incr' must be a single non-negative finite number.", call. = FALSE)
  }

  # -- Validation ---------------------------------------------------------------
  if (!inherits(data, "data.frame")) {
    stop("'data' must be a data frame.", call. = FALSE)
  }
  if (nrow(data) < 2L) {
    stop("'data' must contain at least 2 studies.", call. = FALSE)
  }
  for (col in c(event, n)) {
    if (!col %in% names(data)) {
      stop(sprintf("Column '%s' not found in data.", col), call. = FALSE)
    }
    if (!is.numeric(data[[col]])) {
      stop(sprintf("Column '%s' must be numeric.", col), call. = FALSE)
    }
  }

  # -- Labels, exclusions & subgroup -------------------------------------------
  prepared <- .prepare_analysis_data(
    data, required = c(event, n), studylab = studylab, subgroup = subgroup,
    missing_action = missing_action, duplicate_action = duplicate_action,
    singleton_action = singleton_action
  )
  data <- prepared$data
  study_labels <- prepared$labels
  integerish <- function(x) abs(x - round(x)) <= sqrt(.Machine$double.eps)
  bad_idx <- which(data[[n]] <= 0 | data[[event]] < 0 |
    data[[event]] > data[[n]] | !integerish(data[[event]]) |
    !integerish(data[[n]]))
  if (length(bad_idx)) {
    issue <- "invalid counts (event and n must be whole numbers with 0 <= event <= n and n > 0)"
    if (match.arg(missing_action) == "error") {
      stop(sprintf("%d study row(s) contained %s.", length(bad_idx), issue),
        call. = FALSE)
    }
    warning(sprintf("%d stud%s excluded (%s): %s", length(bad_idx),
      if (length(bad_idx) == 1L) "y" else "ies", issue,
      paste(study_labels[bad_idx], collapse = ", ")), call. = FALSE)
    keep <- setdiff(seq_len(nrow(data)), bad_idx)
    included_source_rows <- which(prepared$row_audit$Included)
    source_bad <- included_source_rows[bad_idx]
    prepared$row_audit$Included[source_bad] <- FALSE
    prepared$row_audit$Reason[source_bad] <- issue
    prepared$excluded_data <- dplyr::bind_rows(
      prepared$excluded_data, data[bad_idx, , drop = FALSE])
    prepared$exclusion_log <- prepared$row_audit[
      !prepared$row_audit$Included, , drop = FALSE]
    prepared$analysis_data <- data[keep, , drop = FALSE]
    data <- data[keep, , drop = FALSE]
    study_labels <- study_labels[keep]
  }
  if (nrow(data) < 2L) .stop_too_few_studies(prepared)

  prepared$data <- data
  prepared$analysis_data <- data
  prepared$labels <- study_labels
  finalized <- .finalize_subgroups(prepared, subgroup, singleton_action)
  prepared <- finalized$prepared
  data <- prepared$data
  study_labels <- prepared$labels
  subgroup_var <- finalized$values

  # -- Fit model ----------------------------------------------------------------
  meta_result <- meta::metaprop(
    event            = data[[event]],
    n                = data[[n]],
    studlab          = study_labels,
    sm               = sm,
    method           = if (pool_method == "inverse") "Inverse" else "GLMM",
    method.tau       = effective_tau_method,
    method.random.ci = ci_method,
    adhoc.hakn.ci    = .hk_adhoc_arg(hk_adhoc),
    random           = (model == "random"),
    common           = (model == "fixed"),
    incr             = incr,
    method.incr      = method_incr,
    prediction       = prediction_interval,
    subgroup         = subgroup_var,
    subgroup.name    = if (!is.null(subgroup)) subgroup else NULL,
    tau.common       = identical(subgroup_tau, "common"),
    backtransf       = TRUE
  )
  if (model == "random") .hk_narrow_warning(meta_result, ci_method, hk_adhoc)

  # -- Back-transform helper ----------------------------------------------------
  # meta stores TE on the transformed scale (logit for PLOGIT, arcsine for PFT).
  # With backtransf = TRUE the meta object already carries back-transformed
  # values in $TE.predict etc., but for study-level TE we must transform manually.
  # PFT requires meta's sample-size-dependent inverse; PLOGIT uses plogis().
  .bt <- function(x, n_value) .backtransform_prop(x, sm, n = n_value) * 100
  pooled_n <- .harmonic_n(data[[n]])

  # -- Study-level table --------------------------------------------------------
  # Honour prediction_interval=FALSE: null out predict slots if not requested.
  if (!prediction_interval) {
    meta_result$lower.predict <- NULL
    meta_result$upper.predict <- NULL
  }
  # Use per-study TE/lower/upper vectors (not pooled scalars).
  raw_weight <- if (model == "random") meta_result$w.random else meta_result$w.common
  weight_total <- sum(raw_weight, na.rm = TRUE)
  study_weight <- if (length(raw_weight) == length(meta_result$studlab) &&
      is.finite(weight_total) && weight_total > 0) {
    raw_weight / weight_total * 100
  } else {
    if (pool_method == "glmm") {
      warning(
        paste0("Study-level percentage weights are not defined by the GLMM ",
          "proportion model and are returned as NA."),
        call. = FALSE
      )
    }
    rep(NA_real_, length(meta_result$studlab))
  }

  tidy_tbl <- tibble::tibble(
    Study = meta_result$studlab,
    Proportion = .bt(meta_result$TE, data[[n]]),
    lower = .bt(meta_result$lower, data[[n]]),
    upper = .bt(meta_result$upper, data[[n]]),
    weight = study_weight,
    subgroup = if (!is.null(subgroup)) subgroup_var else NA
  )

  # -- Subgroup summary ---------------------------------------------------------
  subgroup_n <- if (!is.null(subgroup_var)) {
    vapply(meta_result$subgroup.levels, function(g) {
      .harmonic_n(data[[n]][as.character(subgroup_var) == as.character(g)])
    }, numeric(1))
  } else NULL
  meta.subgroup.summary <- .subgroup_summary(meta_result, model,
    transform = function(x) .bt(x, subgroup_n))

  # -- Pooled summary -----------------------------------------------------------
  if (model == "random") {
    pooled_est <- meta_result$TE.random
    pooled_lower <- meta_result$lower.random
    pooled_upper <- meta_result$upper.random
    pooled_pi_lo <- if (prediction_interval) meta_result$lower.predict else NULL
    pooled_pi_hi <- if (prediction_interval) meta_result$upper.predict else NULL
  } else {
    pooled_est <- meta_result$TE.common
    pooled_lower <- meta_result$lower.common
    pooled_upper <- meta_result$upper.common
    pooled_pi_lo <- NULL
    pooled_pi_hi <- NULL
  }

  pooled <- tibble::tibble(
    Estimate = .bt(pooled_est, pooled_n),
    lower = .bt(pooled_lower, pooled_n),
    upper = .bt(pooled_upper, pooled_n),
    pred.lower = if (!is.null(pooled_pi_lo) && !is.null(pooled_pi_lo) &&
      length(pooled_pi_lo) > 0 && !is.na(pooled_pi_lo)) {
      .bt(pooled_pi_lo, pooled_n)
    } else {
      NA_real_
    },
    pred.upper = if (!is.null(pooled_pi_hi) && !is.null(pooled_pi_hi) &&
      length(pooled_pi_hi) > 0 && !is.na(pooled_pi_hi)) {
      .bt(pooled_pi_hi, pooled_n)
    } else {
      NA_real_
    },
    # I2 from meta is 0-1 scale; store as-is, display code multiplies by 100
    I2 = meta_result$I2,
    Tau2 = meta_result$tau2
  )

  # -- Influence ----------------------------------------------------------------
  inf_random <- model == "random"
  inf_common <- model == "fixed"

  influence_obj <- tryCatch(
    meta::metainf(meta_result, pooled = if (inf_random) "random" else "common"),
    error = function(e) NULL
  )

  influence_data <- if (!is.null(influence_obj)) {
    keep_rows <- influence_obj$studlab != " " & !is.na(influence_obj$TE)
    influence_n <- vapply(influence_obj$studlab[keep_rows], function(label) {
      omitted <- sub("^Omitting ", "", label)
      .harmonic_n(data[[n]][study_labels != omitted])
    }, numeric(1))
    tibble::tibble(
      Study = influence_obj$studlab[keep_rows],
      Proportion = .bt(influence_obj$TE[keep_rows], influence_n),
      lower = .bt(influence_obj$lower[keep_rows], influence_n),
      upper = .bt(influence_obj$upper[keep_rows], influence_n)
    )
  } else {
    NULL
  }

  structure(
    list(
      meta = meta_result,
      table = tidy_tbl,
      meta.summary = pooled,
      meta.subgroup.summary = meta.subgroup.summary,
      influence.analysis = influence_data,
      influence.meta = influence_obj,
      subgroup_test = .subgroup_test(meta_result, model),
      analysis_data = prepared$analysis_data,
      excluded_data = prepared$excluded_data,
      exclusion_log = prepared$exclusion_log,
      label_audit = prepared$label_audit,
      settings = list(input = "raw", prediction_interval = prediction_interval,
        studylab = studylab, subgroup = subgroup,
        pool_method = pool_method,
        weight_note = if (pool_method == "glmm")
          "Study-level percentage weights are not defined for this GLMM." else NULL,
        event = event, n = n, continuity_correction = incr,
        method_incr = method_incr,
        missing_action = match.arg(missing_action),
        duplicate_action = match.arg(duplicate_action),
        singleton_action = match.arg(singleton_action),
        subgroup_tau = subgroup_tau, hk_adhoc = hk_adhoc),
      model = model,
      measure = "Proportion",
      sm = sm,
      tau_method = effective_tau_method,
      ci_method = ci_method,
      subgroup = !is.null(subgroup)
    ),
    class = "meta_prop"
  )
}
