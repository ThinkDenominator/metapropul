#' Internal helper: Auto-adjust plot size for meta-analysis forest plots
#'
#' @param k Number of studies.
#' @param height Optional fixed height in inches. Overrides auto-sizing.
#' @param width Optional fixed width in inches. Overrides auto-sizing.
#' @param type Plot type: one of \code{"ratio"}, \code{"mean"}, \code{"prop"},
#'   \code{"subgroup"}, \code{"influence"}, \code{"cumulative"}.
#'
#' @return A list with \code{height}, \code{width}, \code{fontsize}, and
#'   \code{spacing}. The spacing value compresses large viewer plots while
#'   exported devices still receive enough physical height for every row.
#' @keywords internal
.auto_plot_sizing <- function(k, height = NULL, width = NULL, type = "ratio") {
  if (!is.numeric(k) || length(k) != 1 || k <= 0) {
    stop("k must be a positive number indicating the number of studies.", call. = FALSE)
  }
  # Never trade completeness or legibility for a conventional page height.
  # Large exports become taller while retaining manuscript-readable text.
  fontsize <- if (k > 100) 9L else if (k > 35) 9L else if (k > 20) 10L else 11L
  spacing <- if (k > 100) 0.85 else if (k > 50) 0.9 else 1
  row_h <- if (fontsize >= 11L) 0.22 else if (fontsize == 10L) 0.21 else 0.20
  # Height: overhead (headers, pooled row, het stats, axis) + per-row content.
  # Influence plots contain one compact header and one pooled row. A large
  # fixed overhead leaves small analyses floating in the centre of the page.
  # Cap behaviour:
  #   - Standard plots: cap at 45in (meta::forest can corrupt very tall pages)
  #   - Influence plots: no cap — user explicitly chose a large k analysis;
  #     let the PDF be as tall as needed and warn to export rather than view.
  # Keep enough room for the title, header, pooled row, and axis without
  # overwhelming the actual leave-one-out rows.
  is_influence <- identical(type, "influence")
  overhead <- if (is_influence) 1.5 else if (identical(type, "subgroup")) 7 else 3
  auto_height <- max(5, overhead + row_h * k)
  # Callers that add lines under the plot (the risk-of-bias key) ask for room.
  auto_height <- auto_height + (getOption("metapropul.forest_extra_height") %||% 0)
  # No hard cap here — forest functions apply viewer-specific caps where needed
  # Note for large k is emitted by the calling function (context-aware)
  # Width selection by type:
  #   subgroup: needs most space (subgroup column + per-group het stats)
  #   prop:     needs more than ratio/mean (effect/CI values on right)
  #   mean:     needs more than ratio — arm-level Mean (SD)/total columns
  #             are wide; BMJ layout adds even more (override applied in
  #             forest_meta_mean when layout == "bmj")
  #   large k:  benefits from extra width regardless
  is_sub <- identical(type, "subgroup")
  is_prop <- identical(type, "prop")
  is_mean <- identical(type, "mean")
  is_large <- k > 50
  # meta::forest() lays the columns out at their natural text width and
  # centres the result, so an over-wide device only adds blank margins (and
  # shrinks the figure when it is placed in a manuscript). These widths hold
  # every column without overlap at the chosen font sizes.
  auto_width <- if (is_sub && is_large) {
    13
  } else if (is_sub) {
    12
  } else if (is_prop && is_large) {
    12
  } else if (is_large || is_prop) {
    11
  } else if (is_mean) {
    13
  } else {
    11
  }
  list(
    height   = if (is.null(height)) auto_height else height,
    width    = if (is.null(width)) auto_width else width,
    fontsize = fontsize,
    spacing  = spacing
  )
}

# Can cairo_pdf() actually open a device here? capabilities("cairo") can be
# TRUE while the cairo library fails to load (for example on macOS without
# XQuartz: "failed to load cairo DLL"), so try it once and remember the answer.
.cairo_pdf_ok <- local({
  ok <- NULL
  function() {
    if (is.null(ok)) {
      ok <<- isTRUE(capabilities("cairo")) && tryCatch({
        f <- tempfile(fileext = ".pdf")
        before <- grDevices::dev.list()
        suppressWarnings(grDevices::cairo_pdf(f, width = 1, height = 1))
        opened <- setdiff(grDevices::dev.list(), before)
        if (length(opened)) grDevices::dev.off(opened[[1]])
        unlink(f)
        length(opened) > 0
      }, error = function(e) FALSE)
    }
    ok
  }
})

# Open a PDF device that keeps non-ASCII study labels (accents, dashes).
# grDevices::pdf() substitutes dots for characters outside Latin-1 on Linux
# and Windows; cairo_pdf() embeds them. Falls back to pdf() when cairo
# cannot be used.
.open_pdf_device <- function(filename, width, height) {
  if (.cairo_pdf_ok()) {
    grDevices::cairo_pdf(filename, width = width, height = height)
  } else {
    grDevices::pdf(filename, width = width, height = height)
  }
}

# The device function to hand to ggplot2::ggsave() for PDF output.
.ggsave_device <- function(save_as) {
  if (identical(save_as, "pdf") && .cairo_pdf_ok()) grDevices::cairo_pdf else NULL
}
