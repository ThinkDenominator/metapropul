#' Publication bias assessment
#'
#' Performs Egger's and Begg's tests, computes trim-and-fill, and optionally
#' displays one or more publication bias plots arranged in a grid automatically.
#'
#' @param object A meta-analysis object from \code{meta_ratio()},
#'   \code{meta_mean()}, or \code{meta_prop()}.
#' @param funnel Which funnel plot(s) to draw: any of \code{"original"},
#'   \code{"contour"}, \code{"trimfill"}, \code{"limitmeta"}; several give
#'   a panel. \code{NULL} (default) runs the tests without a plot.
#' @param plot_method Former name of \code{funnel}; still accepted.
#' @param title Optional character string used as the overall plot title
#'   (printed via \code{mtext()} above the grid). No overall title is drawn by
#'   default.
#' @param panel_titles Optional named character vector giving labels for plot
#'   methods. Panels are untitled by default.
#' @param save_as \code{"viewer"} (default), \code{"pdf"}, \code{"png"}, or
#'   \code{"tiff"}.
#' @param filename Optional filename for export.
#' @param width,height Export dimensions in inches (default 10 x 8).
#' @param min_studies Minimum number of studies required for formal asymmetry
#'   tests and trim-and-fill. The default of 10 follows conventional guidance;
#'   values below 3 are not allowed.
#'
#' @return Invisibly returns a list with Begg's test, Egger's test,
#'   trim-and-fill, and limit meta-analysis results where available.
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
#' publication_bias(result)
#' publication_bias(
#'   result,
#'   funnel = c("original", "trimfill"),
#'   title = "BCG vaccine -- publication bias"
#' )
#' }
#'
#' @importFrom graphics mtext par
#' @export
publication_bias <- function(object,
                             funnel = NULL,
                             title = NULL,
                             panel_titles = NULL,
                             save_as = c("viewer", "pdf", "png", "tiff"),
                             filename = NULL,
                             width = 10,
                             height = 8,
                             min_studies = 10L,
                             plot_method = NULL) {
  # `plot_method` is the former name of `funnel`.
  if (is.null(funnel) && !is.null(plot_method)) funnel <- plot_method
  plot_method <- funnel
  save_as <- match.arg(save_as)
  if (!is.numeric(min_studies) || length(min_studies) != 1L ||
      !is.finite(min_studies) || min_studies < 3L ||
      min_studies != as.integer(min_studies)) {
    stop("'min_studies' must be one integer of at least 3.", call. = FALSE)
  }

  if (!inherits(object, c("meta_prop", "meta_ratio", "meta_mean",
      "meta_generic", "meta_cor", "meta_rate"))) {
    stop(
      "object must be from a supported metapropul meta-analysis.",
      call. = FALSE
    )
  }

  if (!requireNamespace("meta", quietly = TRUE)) {
    stop("The 'meta' package is required.", call. = FALSE)
  }
  if (!requireNamespace("metafor", quietly = TRUE)) {
    stop("The 'metafor' package is required.", call. = FALSE)
  }
  if (!requireNamespace("metasens", quietly = TRUE)) {
    stop("The 'metasens' package is required.", call. = FALSE)
  }

  meta_obj <- object$meta
  if (!inherits(meta_obj, "meta")) {
    stop("object does not contain a valid 'meta' component.", call. = FALSE)
  }

  k <- meta_obj$k
  is_prop <- inherits(object, "meta_prop")

  if (is_prop && !identical(object$sm, "PLOGIT")) {
    stop(
      "publication_bias() currently supports meta_prop objects only when sm = 'PLOGIT'.",
      call. = FALSE
    )
  }

  if (!is.numeric(k) || length(k) != 1L || is.na(k)) {
    stop("Could not determine the number of studies in object$meta.", call. = FALSE)
  }

  results <- list()
  failures <- list()
  safely <- function(name, expression) tryCatch(expression, error = function(e) {
    failures[[name]] <<- conditionMessage(e)
    NULL
  })

  if (k < min_studies) {
    message(sprintf("Publication bias tests were not run because k < %d studies.", min_studies))
    .msg("Descriptive funnel plots remain available; consider doi_plot() as an additional sensitivity display.")
    begg <- egger <- NULL
    failures$Begg <- failures$Egger <-
      sprintf("Not run: fewer than %d studies", min_studies)
  } else {
    begg <- safely("Begg", meta::metabias(meta_obj, method.bias = "rank",
      k.min = min_studies))
    egger <- safely("Egger", meta::metabias(meta_obj, method.bias = "linreg",
      k.min = min_studies))
  }

  results$begg <- begg
  results$egger <- egger

  if (!is.null(egger)) {
    egger_z <- as.numeric(egger$statistic)[1]
    egger_p <- if (!is.null(egger$p.value)) egger$p.value else egger$pval
    egger_p <- as.numeric(egger_p)[1]
    egger_int <- tryCatch(as.numeric(egger$estimate)[1], error = function(e) NA_real_)

    if (is.finite(egger_z) && is.finite(egger_p)) {
      .msg(sprintf(
        "Egger's test: z = %.2f, p = %.4f, intercept = %.3f. This tests small-study-effect asymmetry; it does not establish publication bias.",
        egger_z, egger_p, egger_int
      ))
    } else {
      message("Egger's test result unavailable for this fitted model.")
    }

    if (is_prop) {
      .msg("Note: Egger's test was run on the logit-transformed scale for proportion data.")
    }
  }

  if (!is.null(begg)) {
    begg_z <- as.numeric(begg$statistic)[1]
    begg_p <- if (!is.null(begg$p.value)) begg$p.value else begg$pval
    begg_p <- as.numeric(begg_p)[1]

    if (is.finite(begg_z) && is.finite(begg_p)) {
      .msg(sprintf(
        "Begg's test (rank correlation): z = %.2f, p = %.4f. This tests rank asymmetry; it does not establish publication bias.",
        begg_z, begg_p
      ))
    } else {
      message("Begg's test result unavailable for this fitted model.")
    }
  }

  tf <- if (k < min_studies) {
    failures$TrimFill <- sprintf("Not run: fewer than %d studies", min_studies)
    NULL
  } else safely("TrimFill", meta::trimfill(meta_obj))

  lm_obj <- if (k < min_studies) {
    failures$LimitMeta <- sprintf("Not run: fewer than %d studies", min_studies)
    NULL
  } else safely("LimitMeta", metasens::limitmeta(meta_obj))
  # The extra class routes printing through print.metapropul_limitmeta(), so
  # `object$limitmeta` prints with only metapropul loaded (see that method).
  if (inherits(lm_obj, "limitmeta")) {
    class(lm_obj) <- unique(c("metapropul_limitmeta", class(lm_obj)))
  }
  results$limitmeta <- lm_obj

  adjusted <- NULL
  # Display transform shared by the trim-and-fill and limit meta-analysis
  # adjusted estimates (same scale as the pooled result the user sees).
  transform <- identity; measure_lbl <- object$measure %||% "Effect"
  display_scale <- "analysis"
  if (inherits(object, "meta_ratio")) {
    transform <- exp; display_scale <- "ratio"
  } else if (is_prop) {
    transform <- function(value) .backtransform_prop(value, object$sm) * 100
    measure_lbl <- "Proportion (%)"; display_scale <- "percent"
  } else if (inherits(object, "meta_generic") &&
      identical(object$settings$backtransform, "exp")) {
    transform <- exp; display_scale <- "exponentiated"
  } else if (inherits(object, "meta_cor")) {
    transform <- tanh; measure_lbl <- "Correlation"; display_scale <- "correlation"
  } else if (inherits(object, "meta_rate")) {
    transform <- function(value) exp(value) * object$settings$irscale
    measure_lbl <- paste0("Rate per ", .fmt_scale(object$settings$irscale), " ",
      object$settings$irunit); display_scale <- "incidence rate"
  }

  if (!is.null(tf)) {
    results$trimfill <- tf
    k_imputed <- tf$k0
    suffix <- if (identical(object$model, "fixed")) "common" else "random"
    analysis_values <- c(Estimate = tf[[paste0("TE.", suffix)]],
      lower = tf[[paste0("lower.", suffix)]],
      upper = tf[[paste0("upper.", suffix)]])
    display_values <- transform(analysis_values)
    adjusted <- tibble::tibble(Model = suffix, ImputedStudies = as.integer(k_imputed),
      Measure = measure_lbl, Estimate = unname(display_values[1]),
      lower = unname(display_values[2]), upper = unname(display_values[3]),
      DisplayScale = display_scale)
    .msg(sprintf("Trim-and-fill: %d studies imputed -- adjusted %s = %.3f [%.3f; %.3f]",
      k_imputed, measure_lbl, adjusted$Estimate, adjusted$lower, adjusted$upper))

    .msg("Trim-and-fill is a sensitivity analysis based on funnel symmetry; its imputed studies and adjusted estimate do not establish or correct publication bias.")
  }

  if (is_prop) {
    .msg("Note: For proportion outcomes, publication bias tests were run on the logit-transformed scale.")
  }

  if (!is.null(plot_method)) {
    plot_method <- tolower(gsub("countour", "contour", plot_method))
    plot_method <- match.arg(
      plot_method,
      choices = c("original", "trimfill", "contour", "limitmeta"),
      several.ok = TRUE
    )
    plot_method <- unique(plot_method)
    n_plots <- length(plot_method)
    default_panel_titles <- stats::setNames(rep("", 4),
      c("original", "contour", "limitmeta", "trimfill"))
    if (is.null(panel_titles)) {
      panel_titles <- default_panel_titles
    } else {
      if (is.null(names(panel_titles))) {
        if (length(panel_titles) != n_plots) {
          stop("Unnamed 'panel_titles' must have one label per plot method.",
            call. = FALSE)
        }
        names(panel_titles) <- plot_method
      }
      panel_titles <- utils::modifyList(as.list(default_panel_titles),
        as.list(panel_titles))
      panel_titles <- unlist(panel_titles, use.names = TRUE)
    }

    op <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(op), add = TRUE)

    if (!identical(save_as, "viewer")) {
      if (is.null(filename)) {
        ext <- switch(save_as,
          pdf = "pdf",
          png = "png",
          tiff = "tiff"
        )
        methods <- paste(plot_method, collapse = "_")
        filename <- file.path(
          tempdir(),
          paste0(
            "publication_bias_",
            methods,
            "_",
            format(Sys.time(), "%Y%m%d%H%M%S"),
            ".",
            ext
          )
        )
      }

      if (identical(save_as, "pdf")) {
        .open_pdf_device(filename, width = width, height = height)
      } else if (identical(save_as, "png")) {
        grDevices::png(
          filename,
          width = width,
          height = height,
          units = "in",
          res = 300
        )
      } else if (identical(save_as, "tiff")) {
        tiff_args <- list(
          filename = filename,
          width = width,
          height = height,
          units = "in",
          res = 300
        )
        if (!identical(Sys.info()[["sysname"]], "Darwin")) {
          tiff_args$compression <- "lzw"
        }
        do.call(grDevices::tiff, tiff_args)
      }

      on.exit(grDevices::dev.off(), add = TRUE)
    }

    mfrow <- if (n_plots == 1L) {
      c(1, 1)
    } else if (n_plots == 2L) {
      c(1, 2)
    } else if (n_plots == 3L) {
      c(1, 3)
    } else {
      c(2, 2)
    }

    graphics::par(mfrow = mfrow, oma = if (!is.null(title) && nzchar(title) && n_plots > 1L) c(0, 0, 3, 0) else c(0, 0, 0, 0))
    for (pm in plot_method) {
      panel_title <- unname(panel_titles[[pm]])
      if (identical(pm, "original")) {
        tryCatch(
          meta::funnel(meta_obj, main = panel_title),
          error = function(e) message("Could not plot original funnel plot: ", e$message)
        )
      }

      if (identical(pm, "trimfill")) {
        if (!is.null(tf)) {
          tryCatch(
            meta::funnel(tf, main = panel_title),
            error = function(e) message("Could not plot trim-and-fill funnel plot: ", e$message)
          )
        }
      }

      if (identical(pm, "contour")) {
        contour_method <- if (identical(object$model, "fixed")) "FE" else
          (object$tau_method %||% "REML")
        rma_obj <- tryCatch(
          metafor::rma.uni(yi = meta_obj$TE, sei = meta_obj$seTE,
            method = contour_method),
          error = function(e) NULL
        )

        if (!is.null(rma_obj)) {
          tryCatch(
            metafor::funnel(
              rma_obj,
              main = panel_title,
              level = c(90, 95, 99),
              shade = c("white", "gray85", "gray70"),
              legend = TRUE,
              xlab = .contour_xlab(object)
            ),
            error = function(e) {
              message("Could not plot contour-enhanced funnel plot: ", e$message)
            }
          )
        }
      }

      if (identical(pm, "limitmeta")) {
        if (!is.null(lm_obj)) {
          tryCatch(
            .with_meta_backtransf(metasens::funnel.limitmeta)(
              lm_obj,
              backtransf = TRUE,
              main = panel_title
            ),
            error = function(e) {
              message("Could not plot limit meta-analysis funnel plot: ", e$message)
            }
          )
        }
      }
    }

    if (!is.null(title) && nzchar(title) && n_plots > 1L) {
      graphics::mtext(title, side = 3, line = 1, outer = TRUE, font = 2, cex = 0.95)
    }

    if (!identical(save_as, "viewer")) {
      .msg(
        "Publication bias plot saved to: ",
        normalizePath(filename, mustWork = FALSE)
      )
    } else {
      .msg(
        "Publication bias plot displayed in Viewer. ",
        "Use save_as = 'pdf', 'png', or 'tiff' to export."
      )
    }
  }

  method_names <- c("Egger", "Begg", "TrimFill", "LimitMeta")
  values <- list(Egger = egger, Begg = begg, TrimFill = tf,
    LimitMeta = lm_obj)
  extract_statistic <- function(value, method) {
    if (is.null(value)) return(NA_real_)
    if (method == "TrimFill") return(as.numeric(value$k0)[1])
    if (method == "LimitMeta") return(NA_real_)
    as.numeric(value$statistic)[1]
  }
  extract_p <- function(value, method) {
    if (is.null(value) || method %in% c("TrimFill", "LimitMeta")) return(NA_real_)
    candidate <- if (!is.null(value$p.value)) value$p.value else value$pval
    as.numeric(candidate)[1]
  }
  results$status <- tibble::tibble(
    Method = method_names,
    Available = vapply(values, Negate(is.null), logical(1)),
    Statistic = vapply(method_names, function(name)
      extract_statistic(values[[name]], name), numeric(1)),
    `p-value` = vapply(method_names, function(name)
      extract_p(values[[name]], name), numeric(1)),
    Reason = vapply(method_names, function(name) {
      value <- failures[[name]]
      if (is.null(value)) NA_character_ else value
    }, character(1))
  )
  results$status$AdjustedEstimate <- NA_real_
  results$status$AdjustedLower <- NA_real_
  results$status$AdjustedUpper <- NA_real_
  results$status$DisplayScale <- NA_character_
  if (!is.null(adjusted)) {
    row <- match("TrimFill", results$status$Method)
    results$status$AdjustedEstimate[row] <- adjusted$Estimate
    results$status$AdjustedLower[row] <- adjusted$lower
    results$status$AdjustedUpper[row] <- adjusted$upper
    results$status$DisplayScale[row] <- adjusted$DisplayScale
  }
  # The limit meta-analysis adjusted estimate (Ruecker et al. 2011), on the
  # same display scale, so the status table is not an empty row for it.
  if (inherits(lm_obj, "limitmeta") && !is.null(lm_obj$TE.adjust)) {
    row <- match("LimitMeta", results$status$Method)
    lm_values <- transform(c(lm_obj$TE.adjust, lm_obj$lower.adjust, lm_obj$upper.adjust))
    results$status$AdjustedEstimate[row] <- lm_values[[1L]]
    results$status$AdjustedLower[row] <- lm_values[[2L]]
    results$status$AdjustedUpper[row] <- lm_values[[3L]]
    results$status$DisplayScale[row] <- display_scale
  }
  results$adjusted <- adjusted
  results$settings <- list(k = k, min_studies = min_studies,
    analysis_scale = if (is_prop) "logit" else "model effect scale")
  class(results) <- c("publication_bias_result", "list")
  invisible(results)
}


# metasens (up to 1.5-3 at least) calls meta's backtransf() without importing
# it and relies on meta being attached through its Depends. With only
# metapropul loaded (library(metapropul) or metapropul::), printing the stored
# limit meta-analysis therefore fails with "could not find function
# backtransf". This returns a copy of a metasens function whose enclosing
# environment makes backtransf() resolvable; the metasens namespace remains
# the parent, so everything else is unchanged. Nothing in metasens or meta is
# modified.
.with_meta_backtransf <- function(fun) {
  meta_ns <- asNamespace("meta")
  if (!exists("backtransf", envir = meta_ns, inherits = FALSE)) return(fun)
  env <- new.env(parent = environment(fun))
  env$backtransf <- get("backtransf", envir = meta_ns, inherits = FALSE)
  environment(fun) <- env
  fun
}

# Print the limit meta-analysis stored in publication_bias()$limitmeta with
# metasens's own print method, made to work without meta attached.
#' @export
print.metapropul_limitmeta <- function(x, ...) {
  method <- utils::getS3method("print", "limitmeta", envir = asNamespace("metasens"))
  .with_meta_backtransf(method)(x, ...)
  invisible(x)
}

# Axis label for the contour-enhanced funnel, which is drawn on the analysis
# (model) scale rather than the display scale of the other panels.
.contour_xlab <- function(object) {
  measure <- object$measure %||% "Effect"
  if (inherits(object, "meta_prop")) return("Logit proportion")
  if (inherits(object, "meta_cor")) return("Fisher's z")
  if (inherits(object, "meta_rate")) return("Log incidence rate")
  if (inherits(object, "meta_ratio") || isTRUE(object$settings$backtransform == "exp") ||
      measure %in% c("OR", "RR", "HR")) {
    return(paste("Log", if (identical(measure, "Generic effect")) "effect" else measure))
  }
  measure
}
