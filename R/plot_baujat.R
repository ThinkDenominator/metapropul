#' Baujat plot
#'
#' Displays each study's contribution to overall heterogeneity (x-axis) versus
#' its influence on the pooled estimate (y-axis). Studies exceeding a threshold
#' on either axis are labelled automatically to reduce overplotting.
#'
#' @param object A fitted metapropul meta-analysis object.
#' @param title Optional character string for the plot title. No title is drawn
#'   when \code{NULL} (default).
#' @param save_as One of \code{"viewer"} (default), \code{"pdf"},
#'   \code{"png"}, or \code{"tiff"}.
#' @param filename Optional file name for export.
#' @param width Width in inches (default 10).
#' @param height Height in inches (default 8).
#' @param label_threshold Numeric. A study is labelled if its x or y value
#'   exceeds \code{mean + label_threshold * sd} on that axis. Default
#'   \code{1.0}; increase for fewer labels.
#' @param pooled Pooling model used to calculate influence: \code{"auto"}
#'   follows the fitted metapropul model, while \code{"common"} and
#'   \code{"random"} request that model explicitly.
#' @param ... Currently unused; reserved for future arguments.
#'
#' @return Invisibly returns a data frame with columns \code{studlab},
#'   \code{het_contribution}, and \code{influence}.
#'
#' @examples
#' \donttest{
#' data(dat_bcg, package = "metapropul")
#' result <- meta_prop(
#'   data = dat_bcg, event = "tpos", n = "npos",
#'   studylab = "author"
#' )
#' plot_baujat(result)
#' plot_baujat(result, title = "BCG vaccine \u2014 Baujat plot")
#' }
#'
#' @importFrom graphics abline axis grid par plot text
#' @importFrom grDevices adjustcolor
#' @importFrom stats sd
#' @export
plot_baujat <- function(object,
                        title = NULL,
                        save_as = c("viewer", "pdf", "png", "tiff"),
                        filename = NULL,
                        width = 10,
                        height = 8,
                        label_threshold = 1.0,
                        pooled = c("auto", "common", "random"),
                        ...) {
  save_as <- match.arg(save_as)
  pooled <- match.arg(pooled)

  if (!inherits(object, c("meta_prop", "meta_ratio", "meta_mean",
      "meta_generic", "meta_cor", "meta_rate"))) {
    stop("Only supports fitted metapropul meta-analysis objects.",
      call. = FALSE
    )
  }

  m <- object$meta
  if (!inherits(m, "meta")) {
    stop("object$meta must be of class 'meta'.", call. = FALSE)
  }

  pooled_used <- if (identical(pooled, "auto")) {
    if (identical(object$model, "fixed") || (!isTRUE(m$random) && isTRUE(m$common))) {
      "common"
    } else {
      "random"
    }
  } else {
    pooled
  }

  # Baujat statistics are computed here (same definitions as meta::baujat(),
  # which always draws its own plot and would add a stray figure).
  baujat_data <- tryCatch(
    .baujat_stats(m, pooled_used),
    error = function(e) {
      stop("Could not compute Baujat statistics: ", e$message, call. = FALSE)
    }
  )

  k <- length(m$studlab)
  x_vals <- baujat_data$x
  y_vals <- baujat_data$y

  het_thresh <- mean(x_vals, na.rm = TRUE) +
    label_threshold * stats::sd(x_vals, na.rm = TRUE)
  inf_thresh <- mean(y_vals, na.rm = TRUE) +
    label_threshold * stats::sd(y_vals, na.rm = TRUE)
  label_vec <- x_vals > het_thresh | y_vals > inf_thresh

  # -- Device -------------------------------------------------------------------
  if (save_as != "viewer") {
    if (is.null(filename)) {
      ext <- switch(save_as,
        pdf = "pdf",
        png = "png",
        tiff = "tiff"
      )
      filename <- file.path(tempdir(), paste0(
        "baujat_plot_", format(Sys.time(), "%Y%m%d%H%M%S"), ".", ext
      ))
    }
    if (save_as == "pdf") {
      .open_pdf_device(filename, width = width, height = height)
    } else if (save_as == "png") {
      grDevices::png(filename,
        width = width, height = height,
        units = "in", res = 300
      )
    } else if (save_as == "tiff") {
      tiff_args <- list(
        filename = filename, width = width, height = height,
        units = "in", res = 300
      )
      if (Sys.info()[["sysname"]] != "Darwin") {
        tiff_args$compression <- "lzw"
      }
      do.call(grDevices::tiff, tiff_args)
    }
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  # -- Draw ---------------------------------------------------------------------
  old_scipen <- getOption("scipen")
  on.exit(options(scipen = old_scipen), add = TRUE)
  options(scipen = 999)

  plot_title <- title

  y_ticks <- pretty(range(y_vals, finite = TRUE))
  y_labels <- format(y_ticks, scientific = FALSE)
  max_nchar <- max(nchar(y_labels))
  left_mar <- max(5.5, 3.5 + max_nchar * 0.25)
  old_par <- graphics::par(mar = c(5.5, left_mar, 2.5, 4.5) + 0.1,
    xpd = NA)
  on.exit(graphics::par(old_par), add = TRUE)
  x_pad <- max(diff(range(x_vals, finite = TRUE)) * 0.12, .Machine$double.eps)
  y_pad <- max(diff(range(y_vals, finite = TRUE)) * 0.12, .Machine$double.eps)

  graphics::plot(
    x_vals, y_vals,
    pch = 19,
    col = grDevices::adjustcolor("steelblue", alpha.f = 0.7),
    cex = 0.9,
    xlab = "Contribution to overall heterogeneity",
    ylab = "Influence on overall result",
    main = plot_title,
    xlim = range(x_vals, finite = TRUE) + c(-x_pad, x_pad),
    ylim = range(y_vals, finite = TRUE) + c(-y_pad, y_pad),
    las = 1,
    yaxt = "n",
    panel.first = graphics::grid(
      lty = "dashed",
      col = grDevices::adjustcolor("grey70", 0.6)
    )
  )

  y_ticks <- graphics::axTicks(2)
  y_labels <- format(y_ticks, scientific = FALSE)
  graphics::axis(2, at = y_ticks, labels = y_labels, las = 1)

  graphics::abline(
    v = mean(x_vals, na.rm = TRUE),
    h = mean(y_vals, na.rm = TRUE),
    lty = 2, col = "grey50"
  )

  if (any(label_vec, na.rm = TRUE)) {
    # Place each label on the side that points away from the cloud of
    # unlabelled studies: above when the study is influential (high y),
    # otherwise to the right, or to the left when it sits near the right
    # edge of the plotting region. This keeps labels off neighbouring points.
    lx <- x_vals[label_vec]
    ly <- y_vals[label_vec]
    usr <- graphics::par("usr")
    near_right <- lx > usr[1L] + 0.85 * (usr[2L] - usr[1L])
    pos <- ifelse(ly > inf_thresh, 3L, ifelse(near_right, 2L, 4L))
    graphics::text(
      x      = lx,
      y      = ly,
      labels = m$studlab[label_vec],
      pos    = pos,
      cex    = 0.75,
      offset = 0.4,
      xpd    = NA
    )
  }

  if (save_as != "viewer") {
    .msg(sprintf(
      "Baujat plot saved to: %s",
      normalizePath(filename, mustWork = FALSE)
    ))
  } else {
    .msg("Baujat plot displayed in Viewer. Use save_as = 'pdf', 'png', or 'tiff' to export.")
  }

  result <- data.frame(
    studlab          = m$studlab,
    het_contribution = x_vals,
    influence        = y_vals
  )
  attr(result, "pooled") <- pooled_used
  invisible(result)
}


# Baujat (1992) statistics for a fitted meta object, as in meta::baujat():
# x = squared standardised deviation of each study from the pooled estimate
# (its contribution to Q); y = squared standardised change in the pooled
# estimate when the study is left out (its influence).
.baujat_stats <- function(m, pooled = c("random", "common")) {
  pooled <- match.arg(pooled)
  k <- length(m$TE)
  pooled_te <- if (identical(pooled, "common")) {
    m$TE.common %||% m$TE.fixed
  } else {
    m$TE.random
  }
  pooled_te <- pooled_te[[1L]]
  inf <- meta::metainf(m, pooled = pooled)
  te_inf <- inf$TE[seq_len(k)]
  se_inf <- inf$seTE[seq_len(k)]
  x <- (m$TE - pooled_te)^2 / m$seTE^2
  if (!is.null(m$exclude)) x[m$exclude] <- NA_real_
  y <- (te_inf - pooled_te)^2 / se_inf^2
  res <- data.frame(studlab = m$studlab, x = as.numeric(x), y = as.numeric(y),
    stringsAsFactors = FALSE)
  attr(res, "pooled") <- pooled
  res
}
