#' Forest plot for meta-analysis results
#'
#' Draws a publication-ready forest plot from any fitted metapropul model.
#' \code{forest_meta(fit)} needs nothing else; every other argument changes
#' one thing and is named for it.
#'
#' @param x A fitted metapropul meta-analysis object.
#' @param title Plot title. None by default.
#' @param footer One line of text under the plot. None by default.
#' @param study,events,total,mean,sd,person_time Column headers (strings).
#'   Only the columns the model has are drawn; a header for a column the
#'   model does not have is ignored.
#' @param experimental,control Group headers over the two arms (two-group
#'   models).
#' @param effect Header of the effect column and of the graph ("Odds Ratio",
#'   "Proportion", ...).
#' @param ci Header of the interval column.
#' @param weight Header of the weight column, or \code{FALSE} to hide it.
#' @param pooled Text of the pooled row ("Total (95% CI)"), or \code{FALSE}
#'   to draw study rows only (no pooled diamond).
#' @param prediction Text of the prediction-interval row, or \code{FALSE} to
#'   hide the prediction interval.
#' @param axis Label under the x axis.
#' @param subgroup Heading used for the subgroup blocks.
#' @param events_experimental,events_control,total_experimental,total_control,mean_experimental,mean_control,sd_experimental,sd_control
#'   Arm-specific headers; they win over \code{events}, \code{total},
#'   \code{mean} and \code{sd} for that arm.
#' @param heterogeneity \code{FALSE} hides the heterogeneity line.
#' @param pooled_totals \code{FALSE} hides the totals in the pooled row.
#' @param digits Decimals shown for estimates and intervals. The fitted
#'   numbers are unchanged.
#' @param digits_weight,digits_mean,digits_sd Decimals for weights, means and
#'   standard deviations.
#' @param colour Colour of the study squares and the pooled diamond.
#' @param colour_diamond Colour of the pooled diamond when it should differ
#'   from \code{colour}.
#' @param colour_prediction Colour of the prediction-interval bar.
#' @param sort Row order: \code{"effect"}, \code{"study"} (A to Z),
#'   \code{"weight"}, \code{"data"} (as supplied), or a vector to sort by.
#'   The package default keeps the order used by 'meta'.
#' @param rob A data frame of risk-of-bias judgements, one row per study and
#'   one column per domain, to draw as coloured cells beside the plot. The
#'   study column, the domains and the judgement scale are recognised
#'   automatically; see the "Risk of bias" section for the settings.
#' @param ... Anything else is passed to \code{\link[meta]{forest.meta}}
#'   (for example \code{xlim}, \code{layout}, \code{label.e}) and overrides
#'   the metapropul default of the same name. Also \code{save_as}
#'   (\code{"pdf"}, \code{"png"}, \code{"tiff"}), \code{filename},
#'   \code{width} and \code{height} for export, and the risk-of-bias
#'   settings below when \code{rob} is given.
#'
#' @section Risk of bias:
#' \code{forest_meta(fit, rob = rob)} adds one coloured cell per domain to
#' the right of the plot, with the tool named in the column heading
#' ("Risk of bias (RoB 2)") and a one-line key underneath naming the domains
#' (A, B, ...; O for the overall judgement) and the judgement symbols. The
#' table is usually the one written by \code{\link{appraisal_template}(fit)}
#' and filled in; any data frame with a study column and judgement columns
#' works. Study labels must match the fitted labels exactly, in any order;
#' a missing or duplicated study is an error, extra rows are dropped with a
#' warning, and at most ten non-overall domains can be drawn.
#'
#' Everything is recognised from the table, and each guess can be overridden
#' through \code{...}: \code{studylab} (the study column), \code{domains}
#' (the judgement columns; name the overall column "overall" or give it as
#' \code{overall}), \code{tool} (\code{"ROB2"}, \code{"ROBINS-I"},
#' \code{"QUADAS-2"}, ... or \code{"Custom"} with \code{levels} and
#' optional \code{colours}; see \code{\link{plot_rob}}),
#' \code{domain_labels} (the names shown in the key, named by column or one
#' per domain in order), \code{has_overall} and \code{missing_action}
#' (\code{"error"}, \code{"warn"} or \code{"allow"} for missing
#' judgements). \code{\link{plot_rob}} draws the same table as a
#' traffic-light figure on its own.
#'
#' @return Invisibly returns \code{TRUE}.
#'
#' @details
#' The class-specific method preserves the original fitted model, including
#' subgroup estimates, tau-squared estimator, and random-effects confidence
#' method. Plot width, height, font size, and row spacing are selected from the
#' study count. Large plots grow vertically rather than dropping study rows;
#' automatic typography remains readable for plots containing up to 200 studies.
#' Explicit \code{width} or \code{height} values override the corresponding
#' automatic decision. PDF export is recommended when individual study rows
#' must remain readable at large study counts.
#'
#' \code{\link{forest_labels}(x)} lists the default headers of a model, so you
#' can see what is there to rename.
#'
#' @examples
#' \donttest{
#' data(dat_bcg, package = "metapropul")
#' fit <- meta_prop(dat_bcg, tpos, npos, studylab = author, duplicate_action = "make_unique")
#' forest_meta(fit)
#' forest_meta(fit, study = "Trial", effect = "Prevalence", weight = FALSE,
#'   digits = 2, colour = "grey40", sort = "effect")
#' forest_meta(fit, save_as = "pdf", filename = file.path(tempdir(), "forest.pdf"))
#' }
#'
#' @importFrom graphics mtext
#' @importFrom stats update
#' @export
forest_meta <- function(x, title = NULL, footer = NULL,
                        study = NULL, events = NULL, total = NULL, mean = NULL, sd = NULL,
                        person_time = NULL, experimental = NULL, control = NULL,
                        effect = NULL, ci = NULL, weight = NULL, pooled = NULL,
                        prediction = NULL, axis = NULL, subgroup = NULL,
                        events_experimental = NULL, events_control = NULL,
                        total_experimental = NULL, total_control = NULL,
                        mean_experimental = NULL, mean_control = NULL,
                        sd_experimental = NULL, sd_control = NULL,
                        heterogeneity = NULL, pooled_totals = NULL,
                        digits = NULL, digits_weight = NULL, digits_mean = NULL, digits_sd = NULL,
                        colour = NULL, colour_diamond = NULL, colour_prediction = NULL,
                        sort = NULL, rob = NULL, ...) {
  if (!inherits(x, c("meta_ratio", "meta_mean", "meta_prop", "meta_generic", "meta_cor", "meta_rate"))) {
    stop("'x' must be a supported metapropul meta-analysis object.", call. = FALSE)
  }
  flat <- list(
    study = study, events = events, total = total, mean = mean, sd = sd, person_time = person_time,
    experimental = experimental, control = control, effect = effect, ci = ci, weight = weight,
    pooled = pooled, prediction = prediction, axis = axis, subgroup = subgroup,
    events_experimental = events_experimental, events_control = events_control,
    total_experimental = total_experimental, total_control = total_control,
    mean_experimental = mean_experimental, mean_control = mean_control,
    sd_experimental = sd_experimental, sd_control = sd_control,
    heterogeneity = heterogeneity, pooled_totals = pooled_totals,
    digits = digits, digits_weight = digits_weight, digits_mean = digits_mean, digits_sd = digits_sd,
    colour = colour, colour_diamond = colour_diamond, colour_prediction = colour_prediction)
  style <- .forest_style_from_flat(flat)
  # The risk-of-bias column arguments may be given unquoted through `...`
  # (forest_meta(fit, rob = rob, studylab = study)); everything else is
  # evaluated as usual.
  .env <- parent.frame()
  dot_exprs <- as.list(substitute(list(...)))[-1L]
  dots <- lapply(seq_along(dot_exprs), function(i) {
    nm <- names(dot_exprs)[i] %||% ""
    if (!is.null(rob) && nm %in% c("studylab", "overall")) .col_name(dot_exprs[[i]], rob, .env, nm)
    else eval(dot_exprs[[i]], .env)
  })
  names(dots) <- names(dot_exprs)
  # The list-style keys of the lower-level functions (labels = list(...),
  # show = , digits = , colours = ) are merged into the flat style rather
  # than passed twice.
  for (nm in intersect(names(dots), c("labels", "show", "digits", "colours"))) {
    if (is.list(dots[[nm]])) style[[nm]] <- utils::modifyList(style[[nm]], dots[[nm]])
    dots[[nm]] <- NULL
  }
  if (!is.null(sort)) dots$sortvar <- .forest_sortvar(x, sort)
  if (!is.null(rob)) {
    # Risk-of-bias cells beside the plot: .forest_rob() with the style passed on.
    # .forest_rob()'s own arguments (studylab, colours, ...) are named explicitly
    # so that the flat keys 'study' and 'colour' cannot partially match them;
    # tool settings given through `...` (domains =, levels =, ...) still win.
    rob_args <- c(list(studylab = NULL, colours = NULL, domains = NULL, overall = NULL),
      flat[!vapply(flat, is.null, logical(1))], dots)
    rob_args <- rob_args[!duplicated(names(rob_args), fromLast = TRUE)]
    return(do.call(.forest_rob, c(list(x, rob, title = title, footer = footer), rob_args)))
  }
  if (inherits(x, "meta_ratio")) {
    do.call(forest_meta_ratio, c(list(x, title = title, footer = footer), style, dots))
  } else if (inherits(x, "meta_mean")) {
    do.call(forest_meta_mean, c(list(x, title = title, footer = footer), style, dots))
  } else if (inherits(x, "meta_prop")) {
    do.call(forest_meta_prop, c(list(x, title = title, footer = footer), style, dots))
  } else {
    do.call(.forest_meta_additional, c(list(x, title = title, footer = footer), style, dots))
  }
}

# Arguments supplied through `...` override the defaults of the same name, so
# forest_meta(fit, label.e = "Vaccinated") relabels a column instead of failing
# with "formal argument matched by multiple actual arguments".
.forest_user_args <- function(defaults, dots) {
  if (!length(dots)) return(defaults)
  if (is.null(names(dots)) || any(!nzchar(names(dots)))) {
    stop("Additional forest-plot arguments must be named, e.g. label.e = \"Treatment\".", call. = FALSE)
  }
  utils::modifyList(defaults, dots, keep.null = TRUE)
}

#' @keywords internal
.forest_meta_additional <- function(x, title = NULL,
                                    save_as = c("viewer", "pdf", "png", "tiff"),
                                    filename = NULL, width = NULL, height = NULL,
                                    layout = "meta",
                                    footer = NULL,
                                    labels = NULL, show = NULL, digits = NULL, colours = NULL,
                                    ...) {
  save_as <- match.arg(save_as)
  title <- title %||% labels$title
  footer <- footer %||% labels$footer
  k <- x$meta$k
  has_subgroup <- isTRUE(x$subgroup)
  sizing <- .auto_plot_sizing(k, width = width, height = height,
    type = if (has_subgroup) "subgroup" else "ratio")
  if (is.null(filename) && save_as != "viewer") filename <- .forest_filename(save_as)
  if (save_as != "viewer") .forest_open(save_as, filename, sizing$width, sizing$height)
  on.exit(if (save_as != "viewer") {
    grDevices::dev.off()
    .forest_close(save_as, filename, k)
  }, add = TRUE)
  weight_col <- if (identical(x$model, "fixed")) "w.common" else "w.random"
  leftcols <- "studlab"
  leftlabs <- "Study"
  if (inherits(x, "meta_cor") && "n" %in% names(x$meta)) {
    leftcols <- c("studlab", "n")
    leftlabs <- c("Study", "Total")
  } else if (inherits(x, "meta_rate") &&
      all(c("event", "time") %in% names(x$meta))) {
    leftcols <- c("studlab", "event", "time")
    leftlabs <- c("Study", "Events", "Person-time")
  }
  forest_args <- list(
    x = x$meta, leftcols = leftcols, leftlabs = leftlabs,
    rightcols = c("effect", "ci", weight_col),
    rightlabs = c(x$measure, "95% CI", "Weight"),
    layout = .resolve_layout(layout, k, type = "ratio"),
    prediction = identical(x$model, "random"),
    print.I2 = TRUE, print.tau2 = TRUE, print.Q = TRUE,
    fontsize = sizing$fontsize, fs.hetstat = sizing$fontsize,
    colgap.forest.left = grid::unit(6, "mm"),
    colgap.forest.right = grid::unit(6, "mm"),
    spacing = if (save_as == "viewer") sizing$spacing else 1,
    addrows.below.overall = .forest_bottom_rows(k, has_subgroup)
  )
  forest_args <- .forest_style(forest_args, labels, show, digits, colours)
  .forest_draw(.forest_user_args(forest_args, list(...)))
  .forest_add_title(title)
  .forest_add_footer(footer)
  if (save_as == "viewer") {
    .msg("Forest plot displayed in Viewer. Use save_as = 'pdf', 'png', or 'tiff' to export.")
  }
  invisible(TRUE)
}

# -- internal helpers ------------------------------------------------------

.forest_filename <- function(save_as) {
  ext <- switch(
    save_as,
    pdf = "pdf",
    png = "png",
    tiff = "tiff"
  )

  file.path(
    tempdir(),
    paste0(
      "forest_plot_",
      format(Sys.time(), "%Y%m%d%H%M%S"),
      ".",
      ext
    )
  )
}

.forest_open <- function(save_as, filename, width, height) {
  if (save_as == "pdf") {
    .open_pdf_device(filename, width = width, height = height)
  } else if (save_as == "png") {
    grDevices::png(
      filename,
      width = width,
      height = height,
      units = "in",
      res = 300
    )
  } else if (save_as == "tiff") {
    tiff_args <- list(
      filename = filename,
      width = width,
      height = height,
      units = "in",
      res = 300
    )

    if (Sys.info()[["sysname"]] != "Darwin") {
      tiff_args$compression <- "lzw"
    }

    do.call(grDevices::tiff, tiff_args)
  }
}

.forest_close <- function(save_as, filename, k) {
  if (save_as != "viewer") {
    .msg(sprintf(
      "Forest plot saved to: %s",
      normalizePath(filename, mustWork = FALSE)
    ))
  } else {
    .msg(
      "Forest plot displayed in Viewer. Use save_as = 'pdf' or 'png' ",
      "for publication-quality export."
    )

    if (k > 40) {
      .msg(
        "Tip: export to PDF/PNG for large plots - Viewer margins may ",
        "clip rows."
      )
    }
  }
}

.forest_byvar <- function(x) {
  tbl <- x$table

  if (isTRUE(x$subgroup) && !all(is.na(tbl$subgroup))) {
    v <- tbl$subgroup
    attr(v, "label") <- "Subgroup"
    v
  } else {
    NULL
  }
}

.forest_add_title <- function(title) {
  if (!is.null(title) && nzchar(title)) {
    grid::grid.text(
      title,
      x = grid::unit(0.5, "npc"),
      y = grid::unit(0.99, "npc"),
      gp = grid::gpar(fontface = "bold", fontsize = 11)
    )
  }
}

.forest_add_footer <- function(footer, line = 2) {
  if (!is.null(footer) && length(footer) == 1L && nzchar(footer)) {
    # Each line wraps on its own, so a caller may stack lines with "\n".
    footer <- paste(unlist(lapply(strsplit(footer, "\n", fixed = TRUE)[[1L]],
      strwrap, width = 150)), collapse = "\n")
    grid::grid.text(
      footer,
      x = grid::unit(5, "mm"),
      y = grid::unit(line, "lines"),
      just = c("left", "bottom"),
      gp = grid::gpar(fontsize = 7)
    )
  }
}

.forest_bottom_rows <- function(k, has_subgroup = FALSE) {
  if (has_subgroup) {
    # meta::forest already allocates the axis and subgroup-test rows. Two
    # additional rows keep the overall statistics clear without creating a
    # conspicuous gap below the axis.
    return(4L)
  }

  if (k <= 10) {
    return(2L)
  }

  # With the smaller typography used for medium and large meta-analyses,
  # meta::forest() otherwise places the x-axis label immediately above the
  # heterogeneity line. Four rows keep the axis, I2/tau2/Q statistics and page
  # margin visually distinct without introducing a conspicuous blank block.
  4L
}

# --- ROB helpers ----------------------------------------------------------

.forest_match_rob <- function(meta_studlab,
                              rob_data = NULL,
                              rob_studylab = NULL,
                              rob_overall = "overall",
                              rob_style = c("text", "short")) {
  rob_style <- match.arg(rob_style)

  if (is.null(rob_data)) {
    return(NULL)
  }

  if (!inherits(rob_data, "data.frame")) {
    stop("'rob_data' must be a data frame.", call. = FALSE)
  }

  if (is.null(rob_studylab) || !nzchar(rob_studylab)) {
    stop(
      "Please provide 'rob_studylab' when 'rob_data' is supplied.",
      call. = FALSE
    )
  }

  if (!rob_studylab %in% names(rob_data)) {
    stop(
      sprintf("Column '%s' not found in rob_data.", rob_studylab),
      call. = FALSE
    )
  }

  if (!rob_overall %in% names(rob_data)) {
    stop(
      sprintf("Column '%s' not found in rob_data.", rob_overall),
      call. = FALSE
    )
  }

  meta_labels <- as.character(meta_studlab)
  rob_labels <- as.character(rob_data[[rob_studylab]])

  idx <- match(meta_labels, rob_labels)

  rob_vals <- rep("", length(meta_labels))
  rob_vals[!is.na(idx)] <- as.character(rob_data[[rob_overall]][idx[!is.na(idx)]])

  if (rob_style == "short") {
    rob_vals <- dplyr::recode(
      rob_vals,
      "Low" = "L",
      "Some concerns" = "SC",
      "High" = "H",
      .default = rob_vals
    )
  }

  data.frame(
    studlab = meta_labels,
    rob_text = rob_vals,
    stringsAsFactors = FALSE
  )
}

# -- Layout resolution -----------------------------------------------------

.resolve_layout <- function(layout, k, type = c("ratio", "mean")) {
  type <- match.arg(type)
  lo <- tolower(layout)

  if (type == "ratio") {
    if (k > 30) {
      if (lo != "meta") {
        .msg(sprintf(
          paste0(
            "Note: Layout switched from '%s' to 'meta' for ",
                "k = %d > 30."
          ),
          layout,
          k
        ))
      }
      return("meta")
    }

    if (lo %in% c("revman5", "meta")) {
      return("meta")
    }
  } else {
    if (lo == "revman5" && k > 30) {
      .msg(sprintf(
        "Note: Layout switched from '%s' to 'meta' for k = %d > 30.",
        layout,
        k
      ))
      return("meta")
    }
  }

  lo
}

# -- forest_meta_ratio -----------------------------------------------------

#' @noRd
forest_meta_ratio <- function(x,
                              title = NULL,
                              filename = NULL,
                              save_as = c("viewer", "pdf", "png", "tiff"),
                              layout = "meta",
                              height = NULL,
                              width = NULL,
                              rob_data = NULL,
                              rob_studylab = NULL,
                              rob_overall = "overall",
                              show_rob = FALSE,
                              rob_style = c("text", "short"),
                              rob_colname = "ROB",
                              footer = NULL,
                              labels = NULL, show = NULL, digits = NULL, colours = NULL,
                              ...) {
  if (!inherits(x, "meta_ratio")) {
    stop("Input must be a 'meta_ratio' object.", call. = FALSE)
  }

  save_as <- match.arg(save_as)
  rob_style <- match.arg(rob_style)
  title <- title %||% labels$title
  footer <- footer %||% labels$footer

  m <- x$meta
  k <- length(m$studlab)
  byvar <- .forest_byvar(x)
  has_subgroup <- !is.null(byvar)

  rob_df <- if (show_rob) {
    .forest_match_rob(
      meta_studlab = m$studlab,
      rob_data = rob_data,
      rob_studylab = rob_studylab,
      rob_overall = rob_overall,
      rob_style = rob_style
    )
  } else {
    NULL
  }
  has_rob <- isTRUE(show_rob) && !is.null(rob_df)

  sizing <- .auto_plot_sizing(
    k,
    height,
    width,
    type = if (has_subgroup) "subgroup" else "ratio"
  )

  height <- sizing$height
  width <- sizing$width
  fontsize <- sizing$fontsize
  spacing <- if (save_as == "viewer") sizing$spacing else 1
  bottom_rows <- .forest_bottom_rows(k, has_subgroup)

  if (has_rob && is.null(match.call()$width)) {
    width <- width + 1.5
  }

  if (save_as == "viewer" && height > 45) {
    height <- 45

    if (is.null(match.call()$height)) {
      .msg(sprintf(
        paste0(
          "Note: k = %d is large - plot capped at 45in for Viewer. ",
          "Use save_as = 'pdf' for the full plot."
        ),
        k
      ))
    }
  }

  if (is.null(filename) && save_as != "viewer") {
    filename <- .forest_filename(save_as)
  }

  .forest_open(save_as, filename, width, height)

  if (save_as != "viewer") {
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  or_label <- switch(
    x$measure,
    OR = "Odds Ratio",
    RR = "Risk Ratio",
    HR = "Hazard Ratio",
    "Effect Size"
  )

  effective_layout <- .resolve_layout(layout, k, type = "ratio")
  plot_title <- title

  plot_obj <- m

  if (has_rob) {
    plot_obj$data <- rob_df
    weight_col <- if (identical(x$model, "fixed")) "w.common" else "w.random"
    rightcols <- c("effect", "ci", weight_col, "rob_text")
    rightlabs <- c(or_label, "95% CI", "Weight", rob_colname)
  } else {
    weight_col <- if (identical(x$model, "fixed")) "w.common" else "w.random"
    rightcols <- c("effect", "ci", weight_col)
    rightlabs <- c(or_label, "95% CI", "Weight")
  }

  ratio_leftcols <- if (identical(x$settings$input, "raw")) {
    c("studlab", "event.e", "n.e", "event.c", "n.c")
  } else {
    "studlab"
  }
  ratio_leftlabs <- if (length(ratio_leftcols) == 1L) "Study" else
    c("Study", "Events", "Total", "Events", "Total")

  forest_args <- list(
      x = plot_obj,
      sortvar = m$TE,
      leftcols = ratio_leftcols,
      leftlabs = ratio_leftlabs,
      label.e = "Exp",
      label.c = "Ctrl",
      rightcols = rightcols,
      rightlabs = rightlabs,
      print.w = TRUE,
      pooled.totals = TRUE,
      text.random = "Total (95% CI)",
      text.common = "Total (95% CI)",
      prediction = identical(x$model, "random") &&
        !identical(x$settings$prediction_interval, FALSE),
      print.pred = identical(x$model, "random") &&
        !identical(x$settings$prediction_interval, FALSE),
      print.I2 = TRUE,
      print.tau2 = TRUE,
      print.Q = TRUE,
      smlab = or_label,
      fontsize = fontsize,
      spacing = spacing,
      fs.hetstat = fontsize,
      colgap.forest.left = grid::unit(6, "mm"),
      colgap.forest.right = grid::unit(6, "mm"),
      addrows.below.left = if (has_subgroup) 0L else 1L,
      addrows.below.overall = bottom_rows,
      col.square = "blue",
      col.square.lines = "blue",
      col.diamond = "blue",
      col.diamond.lines = "blue",
      col.predict = "darkgreen",
      layout = effective_layout,
      refline = 1,
      logscale = TRUE
  )

  forest_args <- .forest_style(forest_args, labels, show, digits, colours)
  .forest_draw(.forest_user_args(forest_args, list(...)))

  .forest_add_title(plot_title)
  .forest_add_footer(footer)
  if (has_rob && rob_style == "short") {
    .forest_add_footer(
      "ROB: L low   SC some concerns   H high",
      line = if (is.null(footer)) 2 else 3.5
    )
  }
  .forest_close(save_as, filename, k)
  invisible(TRUE)
}

# -- forest_meta_mean ------------------------------------------------------

#' @noRd
forest_meta_mean <- function(x,
                             title = NULL,
                             filename = NULL,
                             save_as = c("viewer", "pdf", "png", "tiff"),
                             layout = "meta",
                             height = NULL,
                             width = NULL,
                             rob_data = NULL,
                             rob_studylab = NULL,
                             rob_overall = "overall",
                             show_rob = FALSE,
                             rob_style = c("text", "short"),
                              rob_colname = "ROB",
                              footer = NULL,
                              labels = NULL, show = NULL, digits = NULL, colours = NULL,
                              ...) {
  if (!inherits(x, "meta_mean")) {
    stop("Input must be a 'meta_mean' object.", call. = FALSE)
  }

  save_as <- match.arg(save_as)
  rob_style <- match.arg(rob_style)
  title <- title %||% labels$title
  footer <- footer %||% labels$footer

  m <- x$meta
  k <- length(m$studlab)
  byvar <- .forest_byvar(x)
  has_subgroup <- !is.null(byvar)
  user_width <- width

  rob_df <- if (show_rob) {
    .forest_match_rob(
      meta_studlab = m$studlab,
      rob_data = rob_data,
      rob_studylab = rob_studylab,
      rob_overall = rob_overall,
      rob_style = rob_style
    )
  } else {
    NULL
  }
  has_rob <- !is.null(rob_df)

  sizing <- .auto_plot_sizing(
    k,
    height,
    width,
    type = if (has_subgroup) "subgroup" else "mean"
  )

  height <- sizing$height
  width <- sizing$width
  fontsize <- sizing$fontsize
  spacing <- if (save_as == "viewer") sizing$spacing else 1
  bottom_rows <- .forest_bottom_rows(k, has_subgroup)

  if (has_rob && is.null(match.call()$width)) {
    width <- width + 1.5
  }

  if (save_as == "viewer" && height > 45) {
    height <- 45

    if (is.null(match.call()$height)) {
      .msg(sprintf(
        paste0(
          "Note: k = %d is large - plot capped at 45in for Viewer. ",
          "Use save_as = 'pdf' for the full plot."
        ),
        k
      ))
    }
  }

  if (is.null(user_width) && tolower(layout) == "bmj") {
    width <- max(width, 13)
  }

  if (is.null(filename) && save_as != "viewer") {
    filename <- .forest_filename(save_as)
  }

  .forest_open(save_as, filename, width, height)

  if (save_as != "viewer") {
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  smlab <- if (identical(x$measure, "SMD")) {
    "SMD"
  } else {
    "Mean Difference"
  }

  effective_layout <- .resolve_layout(layout, k, type = "mean")
  plot_title <- title

  plot_obj <- m

  if (has_rob) {
    plot_obj$data <- rob_df
    weight_col <- if (identical(x$model, "fixed")) "w.common" else "w.random"
    rightcols <- c("effect", "ci", weight_col, "rob_text")
    rightlabs <- c(smlab, "95% CI", "Weight", rob_colname)
  } else {
    weight_col <- if (identical(x$model, "fixed")) "w.common" else "w.random"
    rightcols <- c("effect", "ci", weight_col)
    rightlabs <- c(smlab, "95% CI", "Weight")
  }

  mean_leftcols <- if (identical(x$settings$input, "raw")) {
    c("studlab", "n.e", "mean.e", "sd.e", "n.c", "mean.c", "sd.c")
  } else {
    "studlab"
  }
  mean_leftlabs <- if (length(mean_leftcols) == 1L) "Study" else
    c("Study", "Total", "Mean", "SD", "Total", "Mean", "SD")

  mean_args <- list(
    x = plot_obj,
    sortvar = m$TE,
    leftcols = mean_leftcols,
    leftlabs = mean_leftlabs,
    rightcols = rightcols,
    rightlabs = rightlabs,
    print.w = TRUE,
    digits.mean = 2,
    digits.sd = 2,
    label.e = "Experimental",
    label.c = "Control",
    text.random = "Total (95% CI)",
    text.common = "Total (95% CI)",
    prediction = identical(x$model, "random") &&
      !identical(x$settings$prediction_interval, FALSE),
    print.pred = identical(x$model, "random") &&
      !identical(x$settings$prediction_interval, FALSE),
    print.I2 = TRUE,
    print.tau2 = TRUE,
    print.Q = TRUE,
    smlab = smlab,
    fontsize = fontsize,
    spacing = spacing,
    fs.hetstat = fontsize,
    colgap.forest.left = grid::unit(6, "mm"),
    colgap.forest.right = grid::unit(6, "mm"),
    addrows.below.left = if (has_subgroup) 0L else 1L,
    addrows.below.overall = bottom_rows,
    col.square = "blue",
    col.square.lines = "blue",
    col.diamond = "blue",
    col.diamond.lines = "blue",
    col.predict = "darkgreen",
    layout = effective_layout,
    refline = 0
  )

  mean_args <- .forest_style(mean_args, labels, show, digits, colours)
  .forest_draw(.forest_user_args(mean_args, list(...)))

  .forest_add_title(plot_title)
  .forest_add_footer(footer)
  if (has_rob && rob_style == "short") {
    .forest_add_footer(
      "ROB: L low   SC some concerns   H high",
      line = if (is.null(footer)) 2 else 3.5
    )
  }
  .forest_close(save_as, filename, k)
  invisible(TRUE)
}

# -- forest_meta_prop ------------------------------------------------------

#' @noRd
forest_meta_prop <- function(x,
                             title = NULL,
                             filename = NULL,
                             save_as = c("viewer", "pdf", "png", "tiff"),
                             layout = "meta",
                             height = NULL,
                             width = NULL,
                             rob_data = NULL,
                             rob_studylab = NULL,
                             rob_overall = "overall",
                             show_rob = FALSE,
                             rob_style = c("text", "short"),
                              rob_colname = "ROB",
                              footer = NULL,
                              labels = NULL, show = NULL, digits = NULL, colours = NULL,
                              ...) {
  if (!inherits(x, "meta_prop")) {
    stop("Input must be a 'meta_prop' object.", call. = FALSE)
  }

  save_as <- match.arg(save_as)
  rob_style <- match.arg(rob_style)
  title <- title %||% labels$title
  footer <- footer %||% labels$footer

  m <- x$meta
  k <- length(m$studlab)
  byvar <- .forest_byvar(x)
  has_subgroup <- !is.null(byvar)

  rob_df <- if (show_rob) {
    .forest_match_rob(
      meta_studlab = m$studlab,
      rob_data = rob_data,
      rob_studylab = rob_studylab,
      rob_overall = rob_overall,
      rob_style = rob_style
    )
  } else {
    NULL
  }
  has_rob <- !is.null(rob_df)

  sizing <- .auto_plot_sizing(
    k,
    height,
    width,
    type = if (has_subgroup) "subgroup" else "prop"
  )

  height <- sizing$height
  width <- sizing$width
  fontsize <- sizing$fontsize
  spacing <- if (save_as == "viewer") sizing$spacing else 1
  bottom_rows <- .forest_bottom_rows(k, has_subgroup)

  if (has_rob && is.null(match.call()$width)) {
    width <- width + 1.5
  }

  if (save_as == "viewer" && height > 45) {
    height <- 45

    if (is.null(match.call()$height)) {
      .msg(sprintf(
        paste0(
          "Note: k = %d is large - plot capped at 45in for Viewer. ",
          "Use save_as = 'pdf' for the full plot."
        ),
        k
      ))
    }
  }

  if (is.null(filename) && save_as != "viewer") {
    filename <- .forest_filename(save_as)
  }

  .forest_open(save_as, filename, width, height)

  if (save_as != "viewer") {
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  # The meta object stores limits on the transformed scale (for example,
  # logits). Back-transform before deriving a percentage axis; otherwise
  # boundary studies can yield an infinite viewport scale.
  forest_bt_n <- if (m$sm == "PFT") m$n else NULL
  pooled_bt_n <- if (m$sm == "PFT") .harmonic_n(m$n) else NULL
  upper_ci_max <- max(.backtransform_prop(m$upper, m$sm, forest_bt_n), na.rm = TRUE) * 100
  predict_upper <- if (!is.null(m$upper.predict)) {
    max(.backtransform_prop(m$upper.predict, m$sm, pooled_bt_n), na.rm = TRUE) * 100
  } else {
    0
  }

  xlim_max <- ceiling(max(upper_ci_max, predict_upper) / 5) * 5
  xlim_max <- min(100, max(xlim_max, 10))

  plot_title <- title

  plot_obj <- m

  weight_col <- if (identical(x$model, "fixed")) "w.common" else "w.random"
  # GLMM proportion models carry no inverse-variance study weights (meta
  # leaves them NA): omit the empty column rather than print blanks.
  has_weights <- !all(is.na(m[[weight_col]]))
  if (has_rob) {
    plot_obj$data <- rob_df
    rightcols <- c("effect", "ci", if (has_weights) weight_col, "rob_text")
    rightlabs <- c("Proportion", "95% CI", if (has_weights) "Weight", rob_colname)
  } else {
    rightcols <- c("effect", "ci", if (has_weights) weight_col)
    rightlabs <- c("Proportion", "95% CI", if (has_weights) "Weight")
  }

  prop_args <- list(
    x = plot_obj,
    print.tau2 = TRUE,
    print.Q = TRUE,
    print.pval.Q = TRUE,
    print.I2 = TRUE,
    print.w = has_weights,
    pooled.totals = TRUE,
    prediction = identical(x$model, "random") &&
      !identical(x$settings$prediction_interval, FALSE),
    print.pred = identical(x$model, "random") &&
      !identical(x$settings$prediction_interval, FALSE),
    # Square sizes follow the same model as the printed weight column.
    weight.study = if (identical(x$model, "fixed")) "common" else "random",
    leftcols = c("studlab", "event", "n"),
    leftlabs = c("Study", "Events", "Total"),
    rightcols = rightcols,
    rightlabs = rightlabs,
    xlab = "Proportion (%)",
    smlab = "",
    text.random = "Total (95% CI)",
    text.common = "Total (95% CI)",
    xlim = c(0, xlim_max),
    pscale = 100,
    squaresize = 0.5,
    fontsize = fontsize,
    spacing = spacing,
    fs.hetstat = fontsize,
    colgap.forest.left = grid::unit(7, "mm"),
    colgap.forest.right = grid::unit(7, "mm"),
    addrows.below.left = if (has_subgroup) 0L else 1L,
    addrows.below.overall = bottom_rows,
    col.square = "blue",
    col.square.lines = "blue",
    col.diamond = "blue",
    col.diamond.lines = "blue",
    col.predict = "darkgreen",
    layout = .resolve_layout(layout, k, type = "ratio"),
    digits = 2,
    refline = 0
  )

  prop_args <- .forest_style(prop_args, labels, show, digits, colours)
  .forest_draw(.forest_user_args(prop_args, list(...)))

  .forest_add_title(plot_title)
  .forest_add_footer(footer)
  if (has_rob && rob_style == "short") {
    .forest_add_footer(
      "ROB: L low   SC some concerns   H high",
      line = if (is.null(footer)) 2 else 3.5
    )
  }
  .forest_close(save_as, filename, k)
  invisible(TRUE)
}
