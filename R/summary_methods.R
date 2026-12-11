#' @keywords internal
.cat_note <- function(..., indent = 2L) {
  txt <- paste0(..., collapse = "")
  wrapped <- strwrap(
    txt,
    width = 78,
    indent = indent,
    exdent = indent
  )
  cat(paste0(wrapped, collapse = "\n"), "\n", sep = "")
}

#' @keywords internal
.cat_section <- function(title) {
  cat("\n", title, "\n", sep = "")
  cat(paste(rep("-", nchar(title)), collapse = ""), "\n", sep = "")
}

#' @keywords internal
.print_subgroup_summary <- function(x, percent = FALSE) {
  if (is.null(x) || nrow(x) == 0) {
    return(invisible(NULL))
  }

  for (i in seq_len(nrow(x))) {
    k_text <- if ("k" %in% names(x) && !is.na(x$k[i])) sprintf(" (k = %d)", as.integer(x$k[i])) else ""
    if (isTRUE(percent)) {
      cat(sprintf(
        "%s%s: %.1f%% (95%% CI: %.1f%%, %.1f%%)",
        x$Subgroup[i], k_text, x$Estimate[i], x$lower[i], x$upper[i]
      ))
    } else {
      cat(sprintf(
        "%s%s: %.2f (95%% CI: %.2f, %.2f)",
        x$Subgroup[i], k_text, x$Estimate[i], x$lower[i], x$upper[i]
      ))
    }

    if ("Tau2" %in% names(x) && !is.na(x$Tau2[i])) {
      cat(sprintf(", Tau\u00b2 = %.4f", x$Tau2[i]))
    }

    if ("I2" %in% names(x) && !is.na(x$I2[i])) {
      cat(sprintf(", I\u00b2 = %.1f%%", x$I2[i]))
    }

    if (all(c("pred.lower", "pred.upper") %in% names(x)) &&
        is.finite(x$pred.lower[i]) && is.finite(x$pred.upper[i])) {
      if (isTRUE(percent)) {
        cat(sprintf(", 95%% PI: %.1f%% to %.1f%%",
          x$pred.lower[i], x$pred.upper[i]))
      } else {
        cat(sprintf(", 95%% PI: %.2f to %.2f",
          x$pred.lower[i], x$pred.upper[i]))
      }
    }

    cat("\n")
  }

  invisible(NULL)
}

#' @keywords internal
.summary_meta_generic <- function(
  object,
  type = c("ratio", "prop", "mean", "additional"),
  ...
) {
  type <- match.arg(type)
  meta_result <- object$meta
  model <- object$model
  measure <- object$measure

  cat("\nMeta-analysis Summary\n")
  cat("----------------------\n")
  cat(sprintf("Number of studies: %d\n", meta_result$k))

  if (type != "prop" && all(c("n.e", "n.c") %in% names(meta_result))) {
    has_group_totals <- !is.null(meta_result$n.e) &&
      !is.null(meta_result$n.c) &&
      length(meta_result$n.e) > 0L &&
      length(meta_result$n.c) > 0L &&
      any(!is.na(meta_result$n.e)) &&
      any(!is.na(meta_result$n.c))

    if (isTRUE(has_group_totals)) {
      n_exp <- sum(meta_result$n.e, na.rm = TRUE)
      n_con <- sum(meta_result$n.c, na.rm = TRUE)
      total_n <- n_exp + n_con

      cat(sprintf(
        "Total observations: %s (%s experimental, %s control)\n",
        formatC(total_n, format = "d", big.mark = ","),
        formatC(n_exp, format = "d", big.mark = ","),
        formatC(n_con, format = "d", big.mark = ",")
      ))

      has_event_totals <- !is.null(meta_result$event.e) &&
        !is.null(meta_result$event.c) &&
        length(meta_result$event.e) > 0L &&
        length(meta_result$event.c) > 0L &&
        any(!is.na(meta_result$event.e)) &&
        any(!is.na(meta_result$event.c))

      if (isTRUE(has_event_totals)) {
        ev_exp <- sum(meta_result$event.e, na.rm = TRUE)
        ev_con <- sum(meta_result$event.c, na.rm = TRUE)

        cat(sprintf(
          "Total events: %s\n",
          formatC(ev_exp + ev_con, format = "d", big.mark = ",")
        ))
      }
    } else {
      cat(
        "Total observations: not available from pre-computed effect sizes\n"
      )
    }
  }

  i2_val <- NA_real_
  tau2_val <- NA_real_

  cat("\n")

  if (type == "prop") {
    s <- object$meta.summary
    pi_lower <- s$pred.lower
    pi_upper <- s$pred.upper
    i2_val <- s$I2
    tau2_val <- s$Tau2

    cat(sprintf(
      "Pooled proportion = %.1f%% (95%% CI: %.1f%%, %.1f%%)\n",
      s$Estimate, s$lower, s$upper
    ))

    if (!is.na(pi_lower) && !is.na(pi_upper)) {
      cat(sprintf(
        "Prediction interval: %.1f%% \u2013 %.1f%%\n",
        pi_lower, pi_upper
      ))
    }

    Q_val <- meta_result$Q
    df_val <- meta_result$df.Q
    pQ_val <- meta_result$pval.Q

    # GLMM proportion models can provide both Wald and likelihood-ratio
    # heterogeneity tests. Report the LRT when available; otherwise use the
    # first finite test consistently across Q, df, and p-value.
    if (length(Q_val) > 1L) {
      q_index <- if (!is.null(names(Q_val)) && "LRT" %in% names(Q_val)) {
        match("LRT", names(Q_val))
      } else {
        which(is.finite(Q_val))[1L]
      }
      Q_val <- Q_val[q_index]
      if (length(df_val) >= q_index) df_val <- df_val[q_index]
      if (length(pQ_val) >= q_index) pQ_val <- pQ_val[q_index]
    }

    if (length(Q_val) == 1L && is.finite(Q_val)) {
      cat(sprintf(
        "Q = %.2f (df = %d), p %s\n",
        Q_val, df_val, .fmt_pval(pQ_val)
      ))
    }

    cat(sprintf("I\u00b2 = %.1f%%\n", .format_i2(i2_val)))
    cat(sprintf("Tau\u00b2 = %.4f\n", tau2_val))
  } else {
    is_ratio <- measure %in% c("OR", "RR", "HR")
    i2_val <- meta_result$I2
    tau2_val <- meta_result$tau2

    if (identical(model, "random")) {
      est <- meta_result$TE.random
      lci <- meta_result$lower.random
      uci <- meta_result$upper.random
      pval <- meta_result$pval.random
      pi_low <- meta_result$lower.predict
      pi_high <- meta_result$upper.predict
    } else {
      est <- meta_result$TE.common
      lci <- meta_result$lower.common
      uci <- meta_result$upper.common
      pval <- meta_result$pval.common
      pi_low <- NA_real_
      pi_high <- NA_real_
    }
    pi_low <- if (length(pi_low) && is.finite(pi_low[[1L]])) {
      pi_low[[1L]]
    } else {
      NA_real_
    }
    pi_high <- if (length(pi_high) && is.finite(pi_high[[1L]])) {
      pi_high[[1L]]
    } else {
      NA_real_
    }

    transform <- if (is_ratio) {
      exp
    } else if (inherits(object, "meta_cor")) {
      tanh
    } else if (inherits(object, "meta_rate")) {
      function(value) exp(value) * object$settings$irscale
    } else if (inherits(object, "meta_generic") &&
      identical(object$settings$backtransform, "exp")) {
      exp
    } else {
      identity
    }

    if (!identical(transform, identity)) {
      est <- transform(est)
      lci <- transform(lci)
      uci <- transform(uci)
      pi_low <- if (!is.na(pi_low)) transform(pi_low) else NA_real_
      pi_high <- if (!is.na(pi_high)) transform(pi_high) else NA_real_
    }

    # Two decimals would print a small incidence rate (per person-year) as
    # 0.00; fall back to three significant figures when the estimate is tiny.
    # The three-significant-figure fallback is for tiny estimates on an open
    # scale (rates per person-year, small ratios). Correlations and mean
    # differences keep two decimals so that both ends of an interval print
    # alike (-0.02 - 0.60, not -0.0163 - 0.60).
    small_ok <- !inherits(object, c("meta_cor", "meta_mean")) &&
      !(inherits(object, "meta_generic") && identical(transform, identity))
    fmt <- function(x) if (small_ok && is.finite(x) && x != 0 && abs(x) < 0.05) formatC(x, digits = 3, format = "g") else sprintf("%.2f", x)
    cat(sprintf(
      "Pooled %s = %s (95%% CI: %s, %s)\n",
      measure, fmt(est), fmt(lci), fmt(uci)
    ))

    if (!is.na(pi_low) && !is.na(pi_high)) {
      cat(sprintf(
        "Prediction interval: %s \u2013 %s\n",
        fmt(pi_low), fmt(pi_high)
      ))
    }

    # A p-value tests effect = null; it is meaningful for comparative effects
    # and correlations, not for a pooled rate (and is not shown for pooled
    # proportions). Never print "p-value NA".
    if (!inherits(object, "meta_rate") && !is.null(pval) && !is.na(pval)) {
      cat(sprintf("p-value %s\n", .fmt_pval(pval)))
    }

    Q_val <- meta_result$Q
    df_val <- meta_result$df.Q
    pQ_val <- meta_result$pval.Q

    if (!is.null(Q_val) && !is.na(Q_val)) {
      cat(sprintf(
        "Q = %.2f (df = %d), p %s\n",
        Q_val, df_val, .fmt_pval(pQ_val)
      ))
    }

    cat(sprintf("I\u00b2 = %.1f%%\n", .format_i2(i2_val)))
    cat(sprintf("Tau\u00b2 = %.4f\n", tau2_val))
  }

  if (isTRUE(object$subgroup)) {
    .cat_section("Subgroup results")

    if (!is.null(object$meta.subgroup.summary)) {
      .print_subgroup_summary(object$meta.subgroup.summary,
        percent = identical(type, "prop"))
      if (identical(object$ci_method, "HK") &&
          any(object$meta.subgroup.summary$k < 3L)) {
        .cat_note(
          "Caution: Knapp-Hartung inference in subgroup(s) with fewer than ",
          "3 studies can be extremely imprecise; interpret those confidence ",
          "intervals and heterogeneity estimates cautiously."
        )
      }
    }

    if (identical(model, "random") && !is.null(meta_result$Q.b.random)) {
      cat(sprintf(
        "\nTest for subgroup differences (random): Q = %.2f, df = %d, p %s\n",
        meta_result$Q.b.random,
        meta_result$df.Q.b.random,
        .fmt_pval(meta_result$pval.Q.b.random)
      ))
    } else if (identical(model, "fixed") &&
      !is.null(meta_result$Q.b.common)) {
      cat(sprintf(
        "\nTest for subgroup differences (common): Q = %.2f, df = %d, p %s\n",
        meta_result$Q.b.common,
        meta_result$df.Q.b.common,
        .fmt_pval(meta_result$pval.Q.b.common)
      ))
    }
  }

  .cat_section("Notes")

  if (type == "prop") {
    sm_used <- if (!is.null(object$sm)) object$sm else "PLOGIT"

    if (identical(sm_used, "PLOGIT")) {
      .cat_note(
        "- Proportions pooled using logit transformation and ",
        "back-transformed to percentages."
      )
    } else if (identical(sm_used, "PFT")) {
      .cat_note(
        "- Proportions pooled using Freeman-Tukey double arcsine ",
        "transformation and back-transformed to percentages."
      )
      .cat_note("- PFT may be useful when proportions are close to 0 or 1.")
    } else {
      .cat_note(
        sprintf(
          "- Proportions pooled using %s and back-transformed ",
          sm_used
        ),
        "to percentages."
      )
    }

    .cat_note(
      "- p-value omitted for pooled proportions; focus on the ",
      "confidence interval and prediction interval."
    )
  } else {
    if (measure %in% c("OR", "RR", "HR")) {
      quantity <- switch(measure, OR = "odds", RR = "risk", HR = "hazard")
      direction <- if (is.finite(est) && est < 1) {
        sprintf("- Pooled %s < 1: lower %s in the experimental group.", measure, quantity)
      } else if (is.finite(est) && est > 1) {
        sprintf("- Pooled %s > 1: higher %s in the experimental group.", measure, quantity)
      } else {
        sprintf("- Pooled %s = 1: no difference in %s between the groups.", measure, quantity)
      }
      .cat_note(direction)
      # Zero cells: say what was done to them, since the correction changes
      # the estimate of the affected studies and the pooled result.
      if (!is.null(meta_result$event.e)) {
        double_zero <- meta_result$event.e == 0 & meta_result$event.c == 0
        zero_any <- (meta_result$event.e == 0 | meta_result$event.c == 0 |
          meta_result$event.e == meta_result$n.e | meta_result$event.c == meta_result$n.c) & !double_zero
        n_zero <- sum(zero_any, na.rm = TRUE)
        k_all <- meta_result$k.all %||% meta_result$k
        if (n_zero > 0L) {
          incr <- meta_result$incr %||% 0.5
          scope <- switch(as.character(meta_result$method.incr %||% "only0"),
            only0 = "to the zero cells of those studies",
            if0all = "to every cell of those studies",
            all = "to every cell of every study", "")
          .cat_note(sprintf(
            "- %d stud%s %s zero events in one arm (or all events in one arm): a continuity correction of %s was added %s before pooling (incr = %s, method_incr = \"%s\").",
            n_zero, if (n_zero == 1L) "y" else "ies", if (n_zero == 1L) "has" else "have",
            format(incr), scope, format(incr), as.character(meta_result$method.incr %||% "only0")))
        }
        if (is.numeric(k_all) && k_all > meta_result$k) {
          .cat_note(sprintf(
            "- %d stud%s with zero events in both arms carr%s no information about the %s and %s excluded from the pooled estimate (k = %d of %d). Use allstudies = TRUE to keep them with the continuity correction.",
            k_all - meta_result$k, if (k_all - meta_result$k == 1L) "y" else "ies",
            if (k_all - meta_result$k == 1L) "ies" else "y", measure,
            if (k_all - meta_result$k == 1L) "was" else "were", meta_result$k, k_all))
        }
      }
    } else if (inherits(object, "meta_cor")) {
      .cat_note(paste(
        "- Correlations were pooled on Fisher's z scale and are",
        "displayed on the correlation scale."
      ))
    } else if (inherits(object, "meta_rate")) {
      .cat_note(sprintf("- Incidence rates are displayed per %s %s.",
        .fmt_scale(object$settings$irscale), object$settings$irunit))
    } else if (inherits(object, "meta_generic")) {
      .cat_note(sprintf("- Generic effects use %s back-transformation.",
        object$settings$backtransform))
    } else {
      .cat_note(sprintf("- Continuous outcomes pooled as %s.", measure))
    }
  }

  if (identical(model, "random")) {
    if (!is.null(object$ci_method)) {
      hk_adhoc <- object$settings$hk_adhoc
      .cat_note(
        sprintf(
          "- Confidence interval method for random-effects model: %s%s.",
          object$ci_method,
          if (identical(object$ci_method, "HK") && !is.null(hk_adhoc) && !identical(hk_adhoc, "none"))
            sprintf(" with the '%s' ad hoc variance correction", hk_adhoc) else ""
        )
      )
    }
  } else {
    .cat_note(
      "- Common-effect model used; Tau\u00b2 is reported descriptively ",
      "but not used for weighting."
    )
  }

  if (isTRUE(object$subgroup)) {
    sub_tbl <- object$meta.subgroup.summary
    has_sub_pi <- is.data.frame(sub_tbl) && all(c("pred.lower", "pred.upper") %in% names(sub_tbl)) &&
      any(is.finite(sub_tbl$pred.lower) & is.finite(sub_tbl$pred.upper))
    if (has_sub_pi) {
      few <- is.data.frame(sub_tbl) && any(sub_tbl$k < 3L, na.rm = TRUE)
      .cat_note(
        "- Subgroup prediction intervals are shown for subgroups with at ",
        "least three studies",
        if (few) "; they are not reported for subgroups with fewer." else "."
      )
    } else {
      .cat_note(
        "- Subgroup-specific prediction intervals are not shown in this ",
        "summary."
      )
    }
  }

  # Data-handling alerts: anything that changed which rows or labels were
  # analysed is repeated here, so it is not lost once the fit-time warning
  # has scrolled away.
  excl <- object$exclusion_log
  if (is.data.frame(excl) && nrow(excl) > 0L) {
    reasons <- unique(as.character(excl$Reason))
    .cat_note(sprintf(
      "- ALERT: %d row%s excluded before pooling (%s). See object$exclusion_log.",
      nrow(excl), if (nrow(excl) == 1L) "" else "s",
      paste(reasons, collapse = "; ")))
  }
  audit <- object$label_audit
  if (is.data.frame(audit) && nrow(audit) > 0L) {
    originals <- unique(as.character(audit$OriginalStudy %||% audit$Original %||% audit[[1L]]))
    .cat_note(sprintf(
      "- ALERT: duplicate study label%s made unique by adding (2), (3), ...: %s.",
      if (length(originals) == 1L) "" else "s", paste(originals, collapse = ", ")))
  }
  if (identical(model, "random") && is.numeric(meta_result$k) && meta_result$k < 5L) {
    .cat_note(sprintf(
      "- ALERT: only %d studies: Tau\u00b2 and the prediction interval are imprecise with fewer than about 5 studies.",
      meta_result$k))
  }
  if (identical(model, "random") && identical(object$ci_method, "HK") &&
      .hk_is_narrow(meta_result, object$settings$hk_adhoc %||% "none")) {
    .cat_note(
      "- ALERT: the Knapp-Hartung interval is narrower than the classic ",
      "random-effects interval (homogeneous or few studies) and can collapse; ",
      "consider hk_adhoc = \"se\" or ci_method = \"classic\".")
  }

  cat("\nFor study-level results: object$table\n")
  invisible(object)
}

#' @keywords internal
# "= 0.012" / "< 0.001", for use after "p".
.fmt_p_sign <- function(p) {
  if (is.null(p) || is.na(p)) return("= NA")
  if (p < 0.001) "< 0.001" else sprintf("= %.3f", p)
}

.fmt_pval <- function(p) {
  if (is.null(p) || is.na(p)) {
    return("NA")
  }
  if (p < 0.001) {
    return("< 0.001")
  }
  sprintf("= %.3f", p)
}

#' @export
summary.meta_ratio <- function(object, ...) {
  .summary_meta_generic(object, type = "ratio", ...)
}

#' @export
summary.meta_mean <- function(object, ...) {
  .summary_meta_generic(object, type = "mean", ...)
}

#' @export
summary.meta_prop <- function(object, ...) {
  .summary_meta_generic(object, type = "prop", ...)
}

#' @export
print.meta_ratio <- function(x, ...) {
  summary(x, ...)
}

#' @export
print.meta_mean <- function(x, ...) {
  summary(x, ...)
}

#' @export
print.meta_prop <- function(x, ...) {
  summary(x, ...)
}


#' @export
summary.meta_reg <- function(object, ...) {
  cat("\nMeta-regression Summary\n")
  cat("------------------------\n")

  ms <- object$meta.summary
  m <- object$meta
  cat(sprintf("Number of studies: %d", ms$k_included),
    if (isTRUE(ms$k_excluded > 0)) sprintf(" (%d excluded for missing moderator values)", ms$k_excluded), "\n", sep = "")
  qm_df <- if (!is.null(m$QMdf)) m$QMdf[[1L]] else length(m$b) - as.integer(isTRUE(m$int.incl))
  cat(sprintf("Test of moderators: QM(df = %s) = %.2f, p %s\n",
    format(qm_df), ms$QM, .fmt_p_sign(ms$QM_pval)))
  cat(sprintf("Residual heterogeneity: QE(df = %s) = %.2f, p %s\n",
    format(m$k - m$p), as.numeric(m$QE), .fmt_p_sign(ms$QE_pval)))
  cat(sprintf("Tau\u00b2 without moderators = %.4f; residual Tau\u00b2 = %.4f", ms$tau2_null, ms$tau2),
    if (!is.na(ms$R2_analog)) sprintf("; R\u00b2 analog = %.1f%%", ms$R2_analog), "\n", sep = "")

  cat("\nCoefficients (model scale):\n")
  cat("---------------------------\n")

  tbl <- object$table
  bt_label <- attr(tbl, "bt_label")

  # Display copy only: three decimals for estimates, p-values in the summary
  # style. object$table keeps full precision.
  coef_show <- as.data.frame(tbl[, c("Term", "Estimate", "CI.Lower", "CI.Upper", "p.value")])
  coef_show$Estimate <- sprintf("%.3f", coef_show$Estimate)
  coef_show$CI.Lower <- sprintf("%.3f", coef_show$CI.Lower)
  coef_show$CI.Upper <- sprintf("%.3f", coef_show$CI.Upper)
  coef_show$p.value <- ifelse(is.na(coef_show$p.value), "NA",
    ifelse(coef_show$p.value < 0.001, "< 0.001", sprintf("%.3f", coef_show$p.value)))
  print(coef_show, row.names = FALSE, right = FALSE)

  show_bt <- !is.null(bt_label) &&
    !is.na(bt_label) &&
    any(tbl$backtransformable, na.rm = TRUE)

  if (isTRUE(show_bt)) {
    cat(sprintf("\nModerator effects on %s:\n", bt_label))
    cat("--------------------------------\n")

    bt_tbl <- tbl[tbl$backtransformable, , drop = FALSE]
    bt_tbl <- bt_tbl[, c("Term", "Estimate_bt", "CI.Lower_bt", "CI.Upper_bt")]
    names(bt_tbl) <- c("Term", "Estimate", "CI.Lower", "CI.Upper")
    bt_show <- as.data.frame(bt_tbl)
    bt_show$Estimate <- sprintf("%.3f", bt_show$Estimate)
    bt_show$CI.Lower <- sprintf("%.3f", bt_show$CI.Lower)
    bt_show$CI.Upper <- sprintf("%.3f", bt_show$CI.Upper)
    print(bt_show, row.names = FALSE, right = FALSE)
  }

  scale_note <- switch(
    object$measure,
    "OR" = paste(
      "- Model-scale estimates are log odds ratios.",
      "Moderator effects are back-transformed to the OR scale."
    ),
    "RR" = paste(
      "- Model-scale estimates are log risk ratios.",
      "Moderator effects are back-transformed to the RR scale."
    ),
    "HR" = paste(
      "- Model-scale estimates are log hazard ratios.",
      "Moderator effects are back-transformed to the HR scale."
    ),
    "MD" = "- Estimates are on the mean difference scale.",
    "SMD" = "- Estimates are on the standardised mean difference scale.",
    "Proportion" = if (!is.null(object$sm) &&
                       identical(object$sm, "PLOGIT")) {
      paste(
        "- Model-scale estimates are on the logit scale.",
        "Exponentiated moderator coefficients are odds ratios; use",
        "predict_meta_reg() for predicted proportions."
      )
    } else {
      paste(
        "- Proportion meta-regression output should be interpreted",
        "on the model scale used in fitting."
      )
    },
    "- Estimates are on the model's internal scale."
  )

  r2 <- object$r2_analog
  if (!is.null(r2) && !is.na(r2)) r2 <- round(r2, 1)
  tau2_null <- object$meta.summary$tau2_null
  tau2_model <- object$meta.summary$tau2

  r2_note <- if (is.null(r2) || is.na(r2)) {
    paste(
      "- R\u00b2 analog is not defined because heterogeneity",
      "in the null model was near zero."
    )
  } else if (r2 <= 0) {
    "- R\u00b2 analog = 0%: the moderators did not reduce between-study variance."
  } else {
    paste0("- R\u00b2 analog: the moderators explain ", r2, "% of the between-study variance.")
  }

  .cat_section("Notes")
  .cat_note(scale_note)
  .cat_note(
    "- The intercept is not back-transformed because it is often not ",
    "interpretable unless continuous moderators are centered."
  )
  .cat_note(
    "- In models with interactions or uncentered continuous moderators, ",
    "some coefficient-based back-transformations may be difficult to ",
    "interpret because they depend on reference values of other moderators."
  )
  .cat_note(r2_note)
  .cat_note(
    "- QE tests residual heterogeneity after accounting for moderators."
  )
  .cat_note(
    "- QM tests whether moderators jointly explain heterogeneity."
  )
  .cat_note("- Use object$meta to access the full rma() model.")

  invisible(object)
}

#' @export
print.meta_reg <- function(x, ...) {
  summary(x, ...)
}
