#' Cumulative forest plot
#'
#' Produces a cumulative forest plot from any fitted metapropul meta-analysis
#' object. Each row shows the pooled
#' estimate after sequentially adding one more study in the order supplied.
#'
#' \strong{Study ordering:} Sort your data by publication year before fitting
#' to show when evidence first became conclusive:
#' \preformatted{
#' dat <- dat[order(dat$year), ]
#' result <- meta_ratio(data = dat, ...)
#' forest_cumulative(result)
#' }
#'
#' @param object A fitted metapropul meta-analysis object.
#' @param title Optional character string printed above the plot. No title is
#'   drawn when `NULL` (the default).
#' @param save_as One of \code{"viewer"} (default), \code{"pdf"},
#'   \code{"png"}, or \code{"tiff"}.
#' @param filename Optional file path. If \code{NULL} and
#'   \code{save_as != "viewer"}, a timestamped file is created in
#'   \code{tempdir()}.
#' @param layout Forest plot layout passed to \code{meta::forest()}. One of
#'   \code{"RevMan5"} (default), \code{"JAMA"}, \code{"BMJ"}, or
#'   \code{"meta"}.
#' @param prediction Show the prediction interval (default \code{FALSE}); a
#'   string shows it with that row text.
#' @param pooled Show the overall cumulative estimate (default \code{TRUE});
#'   a string shows it with that row text.
#' @param width Optional plot width in inches (overrides auto-sizing).
#' @param height Optional plot height in inches (overrides auto-sizing).
#' @param ... The appearance arguments of \code{\link{forest_meta}} that
#'   apply to a cumulative plot (\code{study}, \code{effect}, \code{ci},
#'   \code{axis}, \code{weight}, \code{heterogeneity}, \code{digits},
#'   \code{digits_weight}, \code{colour}, \code{colour_diamond},
#'   \code{colour_prediction}, \code{footer}), then anything else for
#'   \code{meta::forest()}.
#'
#' @return Invisibly returns \code{TRUE}.
#'
#' @examples
#' \donttest{
#' data(dat_bcg, package = "metapropul")
#' dat_bcg <- dat_bcg[order(dat_bcg$year), ]
#' result <- meta_prop(
#'   data = dat_bcg, event = "tpos", n = "npos",
#'   studylab = "author"
#' )
#' forest_cumulative(result)
#' forest_cumulative(result, title = "BCG vaccine -- cumulative evidence")
#' }
#'
#' @export
forest_cumulative <- function(object,
                              title = NULL,
                              layout = "RevMan5",
                              prediction = FALSE,
                              pooled = TRUE,
                              save_as = c("viewer", "pdf", "png", "tiff"),
                              filename = NULL,
                              width = NULL,
                              height = NULL,
                              ...) {
  save_as <- match.arg(save_as)
  split <- .forest_split_dots(list(...))
  flat <- split$flat; dots <- split$rest
  # prediction / pooled: TRUE, FALSE, or the row text.
  flat$prediction <- if (is.character(prediction)) prediction else NULL
  flat$pooled <- if (is.character(pooled)) pooled else NULL
  prediction <- !isFALSE(prediction)
  overall <- !isFALSE(pooled)
  footer <- flat$footer; flat$footer <- NULL
  style <- .forest_style_from_flat(flat)
  if (!is.null(flat$sort)) dots$sortvar <- .forest_sortvar(object, flat$sort)

  if (!inherits(object, c("meta_ratio", "meta_mean", "meta_prop",
      "meta_generic", "meta_cor", "meta_rate"))) {
    stop("Only supports fitted metapropul meta-analysis objects.",
      call. = FALSE
    )
  }

  meta_obj <- object$meta
  if (!inherits(meta_obj, "meta")) {
    stop("Meta-analysis object not found in 'meta' field.", call. = FALSE)
  }

  cum_obj <- tryCatch(
    meta::metacum(meta_obj),
    error = function(e) {
      stop("Cumulative meta-analysis failed: ", e$message, call. = FALSE)
    }
  )

  k <- length(cum_obj$studlab)

  sizing_type <- if (inherits(object, "meta_prop")) {
    "prop"
  } else if (inherits(object, "meta_mean")) {
    "mean"
  } else {
    "cumulative"
  }
  sizing <- .auto_plot_sizing(k,
    height = height, width = width,
    type = sizing_type
  )
  height <- sizing$height
  width <- sizing$width
  fontsize <- sizing$fontsize

  # -- Device -------------------------------------------------------------------
  if (is.null(filename) && save_as != "viewer") {
    ext <- switch(save_as,
      pdf = "pdf",
      png = "png",
      tiff = "tiff"
    )
    filename <- file.path(tempdir(), paste0(
      "cumulative_meta_plot_", format(Sys.time(), "%Y%m%d%H%M%S"), ".", ext
    ))
  }
  .forest_open(save_as, filename, width, height)
  if (save_as != "viewer") on.exit(grDevices::dev.off(), add = TRUE)

  # -- Plot ---------------------------------------------------------------------
  is_prop <- inherits(object, "meta_prop")
  plot_title <- title

  forest_args <- list(
    x          = cum_obj,
    prediction = prediction,
    overall    = overall,
    layout     = layout,
    fontsize   = fontsize,
    xlab       = if (is_prop) "Proportion (%)" else NULL,
    pscale     = if (is_prop) 100 else 1,
    colgap.left = grid::unit(4, "mm"),
    colgap.right = grid::unit(4, "mm"),
    colgap.forest.left = grid::unit(7, "mm"),
    colgap.forest.right = grid::unit(7, "mm"),
    fs.hetstat = fontsize,
    addrows.below.overall = 3L
  )
  # The cumulative object has no explicit column lists, so only the keys that
  # map to whole-plot settings apply here (effect, pooled, prediction, axis,
  # show, digits, colours); column headers come from meta's defaults.
  # Same default colours as forest_meta(); user colours win key by key.
  colours <- utils::modifyList(
    list(square = "blue", diamond = "blue", prediction = "darkgreen"), style$colours)
  forest_args <- .forest_style(forest_args, style$labels, style$show, style$digits, colours)
  .forest_draw(.forest_user_args(forest_args, dots))
  if (!is.null(footer)) .forest_add_footer(footer)

  .forest_add_title(plot_title)
  .forest_close(save_as, filename, k)
  invisible(TRUE)
}
