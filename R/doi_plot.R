#' DOI plot and LFK index for funnel asymmetry
#'
#' Displays a DOI plot and LFK index using \code{metasens::doiplot()}.
#' This is a complementary asymmetry diagnostic and should not be interpreted
#' as proof of publication bias.
#'
#' @param object Any supported metapropul meta-analysis object.
#' @param title Optional character string for the plot title. No title is
#'   drawn when `NULL` (the default).
#' @param save_as One of \code{"viewer"} (default), \code{"pdf"},
#'   \code{"png"}, or \code{"tiff"}.
#' @param filename Optional file path. If \code{NULL} and
#'   \code{save_as != "viewer"}, a timestamped file is created in
#'   \code{tempdir()}.
#' @param width,height Plot dimensions in inches (default 7\,x\,7).
#' @param ... Additional arguments passed to \code{metasens::doiplot()}.
#'
#' @return Invisibly returns the `metasens::lfkindex()` result used to draw the
#'   plot.
#'
#' @examples
#' \donttest{
#' data(dat_bcg, package = "metapropul")
#' # Use only first 9 studies so k < 10
#' small <- dat_bcg[1:9, ]
#' result <- meta_prop(
#'   data = small, event = "tpos", n = "npos",
#'   studylab = "author"
#' )
#' doi_plot(result)
#' doi_plot(result, title = "BCG vaccine (small sample) -- DOI plot")
#' }
#'
#' @importFrom graphics par
#' @export
doi_plot <- function(object,
                     title = NULL,
                     save_as = c("viewer", "pdf", "png", "tiff"),
                     filename = NULL,
                     width = 7,
                     height = 7,
                     ...) {
  save_as <- match.arg(save_as)

  if (!requireNamespace("metasens", quietly = TRUE)) {
    stop("The 'metasens' package is required.", call. = FALSE)
  }

  if (!inherits(object, c("meta_ratio", "meta_mean", "meta_prop",
      "meta_generic", "meta_cor", "meta_rate"))) {
    stop("Only supports metapropul meta-analysis objects.",
      call. = FALSE
    )
  }

  meta_obj <- object$meta
  k <- meta_obj$k

  .msg("\nDOI Plot for Publication Bias")
  .msg("--------------------------------")
  .msg("Total studies included: ", k)

  if (!is.numeric(k) || length(k) != 1L || !is.finite(k) || k < 3L) {
    stop("A DOI plot requires at least three studies.", call. = FALSE)
  }
  lfk <- tryCatch(metasens::lfkindex(meta_obj$TE, meta_obj$seTE),
    error = function(e) stop("Failed to calculate the LFK index: ",
      conditionMessage(e), call. = FALSE))

  # -- Device -------------------------------------------------------------------
  if (save_as != "viewer") {
    if (is.null(filename)) {
      ext <- switch(save_as,
        pdf = "pdf",
        png = "png",
        tiff = "tiff"
      )
      filename <- file.path(tempdir(), paste0(
        "doi_plot_", format(Sys.time(), "%Y%m%d%H%M%S"), ".", ext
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

  op <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(op), add = TRUE)
  graphics::par(mar = c(5, 5, 4, 2))

  tryCatch(
    metasens::doiplot(lfk,
      xlab = .contour_xlab(object), lfkindex = TRUE, ...
    ),
    error = function(e) message("Failed to generate DOI plot: ", e$message)
  )

  # Title via mtext so it doesn't interfere with doiplot's own layout
  plot_title <- title
  if (!is.null(plot_title) && nzchar(plot_title)) {
    graphics::mtext(plot_title, side = 3, line = 1, font = 2, cex = 0.9)
  }

  # -- Close ---------------------------------------------------------------------
  if (save_as != "viewer") {
    .msg(sprintf(
      "DOI plot saved to: %s",
      normalizePath(filename, mustWork = FALSE)
    ))
  } else {
    .msg("DOI plot displayed in Viewer. Use save_as = 'pdf', 'png', or 'tiff' to export.")
  }

  invisible(lfk)
}
