# Validate a subgroup variable before passing it to meta.
#' @keywords internal
.validate_subgroup <- function(data, subgroup,
                               singleton_action = c("warn", "retain", "omit", "error")) {
  singleton_action <- match.arg(singleton_action)
  if (is.null(subgroup)) {
    return(NULL)
  }
  if (!is.character(subgroup) || length(subgroup) != 1L || !nzchar(subgroup)) {
    stop("'subgroup' must be NULL or a single non-empty column name.", call. = FALSE)
  }
  if (!subgroup %in% names(data)) {
    stop(sprintf("Column '%s' not found in data.", subgroup), call. = FALSE)
  }

  values <- data[[subgroup]]
  if (is.numeric(values)) {
    warning(
      sprintf(
        "Numeric subgroup column '%s' is treated as categorical; verify that its distinct values are intended subgroup levels.",
        subgroup
      ),
      call. = FALSE
    )
  }
  observed <- values[!is.na(values)]
  levels_observed <- unique(as.character(observed))

  if (length(observed) == 0L) {
    stop("The subgroup variable contains only missing values.", call. = FALSE)
  }
  if (length(levels_observed) < 2L) {
    stop("Subgroup analysis requires at least two observed subgroup levels.",
      call. = FALSE
    )
  }
  if (anyNA(values)) {
    stop(
      sprintf(
        "The subgroup variable contains %d missing value%s; assign every study to a subgroup or remove those studies explicitly.",
        sum(is.na(values)), if (sum(is.na(values)) == 1L) "" else "s"
      ),
      call. = FALSE
    )
  }

  counts <- table(as.character(observed))
  singleton <- names(counts)[counts < 2L]
  if (length(singleton) > 0L && singleton_action == "warn") {
    warning(
      sprintf(
        "Subgroup level(s) with fewer than two studies: %s. Within-subgroup heterogeneity cannot be estimated reliably.",
        paste(singleton, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  values
}

# Extract subgroup estimates consistently from a fitted meta object.
#' @keywords internal
.subgroup_summary <- function(meta_result, model, transform = identity,
                              digits = NULL) {
  levels <- meta_result$subgroup.levels
  if (is.null(levels) || length(levels) == 0L) {
    return(NULL)
  }

  if (identical(model, "random")) {
    estimate <- meta_result$TE.random.w
    lower <- meta_result$lower.random.w
    upper <- meta_result$upper.random.w
    z_value <- meta_result$zval.random.w
    p_value <- meta_result$pval.random.w
  } else {
    estimate <- meta_result$TE.common.w
    lower <- meta_result$lower.common.w
    upper <- meta_result$upper.common.w
    z_value <- meta_result$zval.common.w
    p_value <- meta_result$pval.common.w
  }

  n_groups <- length(levels)
  group_k <- meta_result$k.w
  if (is.null(group_k) || length(group_k) != n_groups) {
    group_k <- as.integer(table(factor(meta_result$subgroup,
      levels = levels)))
  }
  prediction_available <- identical(model, "random") &&
    isTRUE(meta_result$prediction) &&
    length(meta_result$lower.predict.w) == n_groups
  pred_lower <- if (prediction_available) {
    transform(meta_result$lower.predict.w)
  } else rep(NA_real_, n_groups)
  pred_upper <- if (prediction_available) {
    transform(meta_result$upper.predict.w)
  } else rep(NA_real_, n_groups)
  # A prediction interval needs at least three studies (k - 2 degrees of
  # freedom); with two it is numerically defined but meaningless, so it is
  # not reported for such subgroups.
  too_few <- as.integer(group_k) < 3L
  pred_lower[too_few] <- NA_real_
  pred_upper[too_few] <- NA_real_
  tau_lower <- meta_result$lower.tau2.w
  tau_upper <- meta_result$upper.tau2.w
  if (is.null(tau_lower) || length(tau_lower) != n_groups) {
    tau_lower <- rep(NA_real_, n_groups)
  }
  if (is.null(tau_upper) || length(tau_upper) != n_groups) {
    tau_upper <- rep(NA_real_, n_groups)
  }

  result <- tibble::tibble(
    Subgroup = as.character(levels),
    k = as.integer(group_k),
    Estimate = transform(estimate),
    lower = transform(lower),
    upper = transform(upper),
    pred.lower = pred_lower,
    pred.upper = pred_upper,
    z = as.numeric(z_value),
    p.value = as.numeric(p_value),
    Tau2 = meta_result$tau2.w,
    Tau2.lower = as.numeric(tau_lower),
    Tau2.upper = as.numeric(tau_upper),
    Q = as.numeric(meta_result$Q.w),
    Q.df = pmax(as.integer(group_k) - 1L, 0L),
    Q.p.value = as.numeric(meta_result$pval.Q.w),
    I2 = vapply(meta_result$I2.w, .format_i2, numeric(1))
  )
  if (!is.null(digits)) {
    numeric <- vapply(result, is.numeric, logical(1))
    result[numeric] <- lapply(result[numeric], round, digits = digits)
  }
  result
}
