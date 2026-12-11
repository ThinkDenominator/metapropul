#' Influence forest plot
#'
#' Draws a leave-one-out influence forest plot from any fitted metapropul
#' meta-analysis object.
#'
#' @param object A fitted metapropul meta-analysis object.
#' @param title Optional character string printed above the plot. No title is
#'   drawn when `NULL` (the default).
#' @param layout Layout style. One of \code{"meta"} (default),
#'   \code{"JAMA"}, \code{"BMJ"}, or \code{"meta"}.
#' @param prediction Logical; if \code{TRUE}, show prediction intervals.
#'   Default is \code{FALSE}.
#' @param save_as One of \code{"viewer"} (default), \code{"pdf"},
#'   \code{"png"}, or \code{"tiff"}.
#' @param filename Optional file path. If \code{NULL} and
#'   \code{save_as != "viewer"}, a timestamped file is created in
#'   \code{tempdir()}.
#' @param width Optional plot width in inches (overrides auto-sizing).
#' @param height Optional plot height in inches (overrides auto-sizing).
#' @param ... The appearance arguments of \code{\link{forest_meta}} that
#'   apply here (\code{study}, \code{effect}, \code{ci}, \code{axis},
#'   \code{heterogeneity}, \code{digits}, \code{colour}, \code{sort},
#'   \code{footer}), then anything else for \code{meta::forest()}.
#'
#' @return Invisibly returns \code{TRUE}.
#'
#' @examples
#' \donttest{
#' data(dat_bcg, package = "metapropul")
#' result <- meta_prop(
#'   data = dat_bcg, event = "tpos", n = "npos",
#'   studylab = "author"
#' )
#' forest_influence(result)
#' forest_influence(result, title = "BCG vaccine -- leave-one-out analysis")
#' }
#'
#' @export
forest_influence <- function(object,
                             title = NULL,
                             layout = "meta",
                             prediction = FALSE,
                             save_as = c("viewer", "pdf", "png", "tiff"),
                             filename = NULL,
                             width = NULL,
                             height = NULL,
                             ...) {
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

  k <- length(infl_obj$studlab)
  sizing <- .auto_plot_sizing(
    k,
    height = height,
    width = width,
    type = "influence"
  )
  height <- sizing$height
  width <- sizing$width
  fontsize <- sizing$fontsize
  spacing <- sizing$spacing

  if (is.null(filename) && save_as != "viewer") {
    ext <- switch(
      save_as,
      pdf = "pdf",
      png = "png",
      tiff = "tiff"
    )
    filename <- file.path(
      tempdir(),
      paste0(
        "influence_plot_",
        format(Sys.time(), "%Y%m%d%H%M%S"),
        ".",
        ext
      )
    )
  }

  .forest_open(save_as, filename, width, height)
  if (save_as != "viewer") {
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  is_prop <- inherits(object, "meta_prop")
  plot_title <- title

  # Keep the raw metainf object intact. Passing prediction/print.pred to the
  # forest method is sufficient across supported meta versions; manually
  # adding prediction slots creates an internally inconsistent object under
  # meta 7.x and causes grid label indexing failures.
  plot_obj <- infl_obj

  split <- .forest_split_dots(list(...))
  flat <- split$flat; dots <- split$rest
  if (!is.null(flat$sort)) dots$sortvar <- .forest_sortvar(object, flat$sort)
  footer <- flat$footer; flat$footer <- NULL
  style <- .forest_style_from_flat(flat)
  forest_args <- list(
    x                 = plot_obj,
    layout            = layout,
    prediction        = prediction,
    print.pred        = prediction,
    smlab             = "Leave-One-Out Meta-Analysis",
    leftcols          = "studlab",
    leftlabs          = "Study",
    rightcols         = c("effect", "ci", "tau2", "tau", "I2"),
    rightlabs         = c(
      if (is_prop) "Proportion (%)" else object$measure,
      "95% CI", "Tau\u00b2", "Tau", "I\u00b2"
    ),
    just.addcols      = "right",
    squaresize        = 0.5,
    col.square        = "blue",
    col.square.lines  = "blue",
    col.diamond       = "blue",
    col.diamond.lines = "blue",
    fontsize          = fontsize,
    spacing           = spacing,
    fs.hetstat        = max(6, fontsize - 1L),
    xlab              = if (is_prop) "Proportion (%)" else NULL,
    pscale            = if (is_prop) 100 else 1
  )
  forest_args <- .forest_style(forest_args, style$labels, style$show, style$digits, style$colours)
  .forest_draw(.forest_user_args(forest_args, dots))
  if (!is.null(footer)) .forest_add_footer(footer)

  .forest_add_title(plot_title)

  if (save_as != "viewer") {
    .msg(sprintf(
      "Influence plot saved to: %s",
      normalizePath(filename, mustWork = FALSE)
    ))
  } else {
    .msg(
      "Influence plot displayed in Plots pane. Use save_as = 'pdf', ",
      "'png', or 'tiff' for publication-quality export."
    )
    if (k > 40) {
      .msg(
        "Tip: export to PDF/PNG for large plots - Viewer margins may ",
        "clip rows."
      )
    }
  }

  invisible(TRUE)
}
