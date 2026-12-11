# Semantic forest-plot customisation -------------------------------------------
#
# Users describe WHAT to change ("the study column header", "hide the
# weights", "two decimals", "grey squares") with stable, family-independent
# keys; the helpers below translate them into the positional meta::forest()
# arguments (leftlabs/rightlabs positions, label.e/label.c, smlab, text.random,
# print.w, digits.*, col.*) that each family has already assembled. Nothing
# here touches the fitted model or any number: labels, visibility, display
# precision and colours only. All four arguments default to NULL, which leaves
# the metapropul defaults - and therefore every existing plot - unchanged.

# Keys, in the order forest_labels() reports them.
.forest_label_keys <- c(
  "title", "footer", "study", "events", "total", "mean", "sd", "person_time",
  "experimental", "control", "effect", "ci", "weight", "pooled", "prediction",
  "axis", "subgroup", "rob",
  # Arm-specific headers (advanced): win over `events`/`total`/`mean`/`sd`.
  "events_experimental", "events_control", "total_experimental", "total_control",
  "mean_experimental", "mean_control", "sd_experimental", "sd_control"
)
.forest_show_keys <- c("weights", "heterogeneity", "prediction", "overall", "pooled_totals")
.forest_digits_keys <- c("effect", "weight", "mean", "sd", "pvalue", "tau2", "i2")
.forest_colour_keys <- c("square", "square_lines", "diamond", "diamond_lines", "prediction")

# Semantic key of a meta::forest() column name, plus the arm it belongs to.
.forest_col_key <- function(column) {
  arm <- if (grepl("\\.e$", column)) "experimental" else if (grepl("\\.c$", column)) "control" else NA_character_
  base <- sub("\\.(e|c)$", "", column)
  key <- switch(base,
    studlab = "study", event = "events", n = "total", mean = "mean", sd = "sd",
    time = "person_time", effect = "effect", ci = "ci", w.random = "weight",
    w.common = "weight", w.fixed = "weight", rob_text = "rob", NA_character_)
  list(key = key, arm = arm)
}

.forest_check_keys <- function(value, allowed, what) {
  if (is.null(value) || (is.list(value) && !length(value))) return(list())
  if (!is.list(value) || is.null(names(value)) || any(!nzchar(names(value)))) {
    stop(sprintf("'%s' must be a named list, e.g. %s = list(%s = ...).", what, what, allowed[[3L]]), call. = FALSE)
  }
  unknown <- setdiff(names(value), allowed)
  if (length(unknown)) {
    stop(sprintf("Unknown %s key(s): %s. Use: %s.", what, paste(unknown, collapse = ", "),
      paste(allowed, collapse = ", ")), call. = FALSE)
  }
  value
}

# Relabel the header vector of one side (left or right) from semantic keys.
.forest_relabel_side <- function(cols, labs, labels) {
  if (is.null(cols) || !length(cols)) return(labs)
  for (i in seq_along(cols)) {
    info <- .forest_col_key(cols[[i]])
    if (is.na(info$key)) next
    specific <- if (!is.na(info$arm)) paste(info$key, info$arm, sep = "_") else NA_character_
    value <- if (!is.na(specific) && !is.null(labels[[specific]])) labels[[specific]] else labels[[info$key]]
    if (!is.null(value)) labs[[i]] <- as.character(value)
  }
  labs
}

# Apply labels, show, digits and colours to an assembled meta::forest()
# argument list. Returns the modified list.
.forest_style <- function(args, labels = NULL, show = NULL, digits = NULL, colours = NULL) {
  labels <- .forest_check_keys(labels, .forest_label_keys, "labels")
  show <- .forest_check_keys(show, .forest_show_keys, "show")
  digits <- .forest_check_keys(digits, .forest_digits_keys, "digits")
  colours <- .forest_check_keys(colours, .forest_colour_keys, "colours")

  # ---- labels
  args$leftlabs <- .forest_relabel_side(args$leftcols, args$leftlabs, labels)
  args$rightlabs <- .forest_relabel_side(args$rightcols, args$rightlabs, labels)
  if (!is.null(labels$experimental)) args$label.e <- labels$experimental
  if (!is.null(labels$control)) args$label.c <- labels$control
  if (!is.null(labels$effect) && !is.null(args$smlab)) args$smlab <- labels$effect
  if (!is.null(labels$effect) && is.null(args$smlab)) args$smlab <- labels$effect
  if (!is.null(labels$pooled)) {
    args$text.random <- labels$pooled
    args$text.common <- labels$pooled
  }
  if (!is.null(labels$prediction)) args$text.predict <- labels$prediction
  if (!is.null(labels$axis)) args$xlab <- labels$axis
  if (!is.null(labels$subgroup)) args$subgroup.name <- labels$subgroup

  # ---- show
  if (isFALSE(show$weights)) {
    drop <- vapply(args$rightcols, function(col) identical(.forest_col_key(col)$key, "weight"), logical(1))
    if (any(drop)) {
      args$rightcols <- args$rightcols[!drop]
      args$rightlabs <- args$rightlabs[!drop]
    }
    args$print.w <- FALSE
  }
  if (isFALSE(show$heterogeneity)) {
    args$print.I2 <- FALSE; args$print.tau2 <- FALSE; args$print.Q <- FALSE
    args$print.pval.Q <- FALSE; args$hetstat <- FALSE
  }
  if (isFALSE(show$prediction)) {
    args$prediction <- FALSE; args$print.pred <- FALSE
  }
  if (isFALSE(show$overall)) {
    args$overall <- FALSE; args$overall.hetstat <- FALSE
  }
  if (!is.null(show$pooled_totals)) args$pooled.totals <- isTRUE(show$pooled_totals)

  # ---- digits (display precision only; the fitted numbers are untouched)
  digit_map <- c(effect = "digits", weight = "digits.weight", mean = "digits.mean",
    sd = "digits.sd", pvalue = "digits.pval", tau2 = "digits.tau2", i2 = "digits.I2")
  for (key in names(digits)) {
    value <- digits[[key]]
    if (!is.numeric(value) || length(value) != 1L || is.na(value) || value < 0 || value != round(value)) {
      stop(sprintf("digits$%s must be a single non-negative whole number.", key), call. = FALSE)
    }
    args[[digit_map[[key]]]] <- as.integer(value)
  }

  # ---- colours
  # Written with meta's long-standing names; .forest_draw() translates them
  # where the installed meta expects col.bg / col.border (forest.metacum in
  # meta >= 9.0, which ignores col.square with a warning).
  if (!is.null(colours$square)) {
    args$col.square <- colours$square
    args$col.square.lines <- colours$square_lines %||% colours$square
  } else if (!is.null(colours$square_lines)) {
    args$col.square.lines <- colours$square_lines
  }
  if (!is.null(colours$diamond)) {
    args$col.diamond <- colours$diamond
    args$col.diamond.lines <- colours$diamond_lines %||% colours$diamond
  } else if (!is.null(colours$diamond_lines)) {
    args$col.diamond.lines <- colours$diamond_lines
  }
  if (!is.null(colours$prediction)) args$col.predict <- colours$prediction
  args
}

# Single call site for meta::forest(), so tests can capture the final
# arguments instead of reading rendered files.
.forest_draw <- function(args) {
  # A p-value that underflowed to exactly 0 would print as "p = 0"; nudge it
  # so that meta prints "p < 0.0001" like every other tiny p-value.
  for (nm in grep("^pval", names(args$x), value = TRUE)) {
    v <- args$x[[nm]]
    if (is.numeric(v) && any(!is.na(v) & v == 0)) { v[!is.na(v) & v == 0] <- 1e-300; args$x[[nm]] <- v }
  }
  # meta >= 9.0: forest.metacum() and forest.metainf() take the square colours as col.bg /
  # col.border and warns that col.square / col.square.lines are ignored,
  # while forest.meta() still accepts the long-standing names. Translate at
  # this single call site so the family defaults stay portable.
  new_names <- utils::packageVersion("meta") >= "9.0.0" ||
    exists("drop_from_dots", envir = asNamespace("meta"), inherits = FALSE)
  if (inherits(args$x, c("metacum", "metainf")) && new_names) {
    if (!is.null(args$col.square) && is.null(args$col.bg)) args$col.bg <- args$col.square
    if (!is.null(args$col.square.lines) && is.null(args$col.border)) args$col.border <- args$col.square.lines
    args$col.square <- NULL
    args$col.square.lines <- NULL
  }
  # meta 9.0-0: the method description under the plot fails for a model
  # without a prediction interval that still carries df.predict (GLMM
  # proportions). The drawn copy does not need it when no interval is shown.
  if (inherits(args$x, "meta") && !isTRUE(args$x$prediction) && !isTRUE(args$prediction)) {
    # Exactly the two fields meta:::gm() copies into its prediction table.
    args$x[intersect(c("df.predict", "adhoc.hakn.pi"), names(args$x))] <- NULL
  }
  # meta 9.0-0: when the number of risk-of-bias columns equals the number of
  # right-hand labels, forest.meta() matches the labels to the judgement
  # columns and fails ("NAs are not allowed in subscripted assignments").
  # Naming the judgement columns in rightcols (as meta names them internally:
  # RoB.A, RoB.B, ..., RoB.O) breaks the tie and draws the same figure.
  rb <- args$x$rob
  if (inherits(rb, "data.frame") && !is.null(args$rightcols) && !is.null(args$rightlabs) &&
      utils::packageVersion("meta") >= "9.0.0") {
    short <- setdiff(colnames(rb), c("Study", "studlab", "Weight"))
    short[short == "Overall"] <- "O"
    robcols <- gsub(" ", "_", paste0("RoB.", short))
    if (length(robcols) && length(robcols) == length(args$rightlabs) &&
        !any(robcols %in% args$rightcols)) {
      args$rightcols <- c(args$rightcols, robcols)
      args$rightlabs <- c(args$rightlabs, short)
    }
  }
  # meta 9.0-0 prints a "Details of meta-analysis methods" block under every
  # forest plot by default (forest.details). metapropul keeps its forest
  # plots as before: details = FALSE unless the caller passes details = TRUE
  # (forest_meta(fit, details = TRUE) reaches meta through `...`). Set only
  # when meta's forest method for this object has a `details` argument, so a
  # meta version or method without it is left untouched.
  if (is.null(args$details) && .forest_has_details(args$x)) args$details <- FALSE
  do.call(meta::forest, args)
}

# Can `details` be given to meta's forest method for `x`? Yes when meta's
# main forest.meta() has a `details` argument and the method for this object
# either takes `details` itself or accepts `...` (meta 9's forest.metainf()
# and forest.metacum() pass `...` on to forest.meta()). A meta version whose
# forest.meta() has no `details` argument is left untouched. The tests check
# that the block disappears and that meta reports no ignored argument.
.forest_has_details <- function(x) {
  ns <- asNamespace("meta")
  main <- tryCatch(utils::getS3method("forest", "meta", envir = ns), error = function(e) NULL)
  if (is.null(main) || !"details" %in% names(formals(main))) return(FALSE)
  for (cls in class(x)) {
    method <- tryCatch(utils::getS3method("forest", cls, envir = ns), error = function(e) NULL)
    if (!is.null(method)) return(any(c("details", "...") %in% names(formals(method))))
  }
  FALSE
}

#' Default forest-plot labels of a fitted model
#'
#' Returns the labels a forest plot of \code{x} uses by default, keyed by
#' meaning rather than by position, so that you can see what is editable and
#' pass a changed copy to \code{forest_meta(x, labels = ...)}. Only the keys
#' that apply to the model family are returned: a proportion model has no
#' experimental or control group, a correlation model has no event column.
#'
#' @param x A fitted metapropul meta-analysis object.
#'
#' @return A named list of character strings. Keys: \code{study},
#'   \code{events}, \code{total}, \code{mean}, \code{sd},
#'   \code{person_time}, \code{experimental}, \code{control},
#'   \code{effect}, \code{ci}, \code{weight}, \code{pooled},
#'   \code{prediction}, \code{axis} (\code{""} when the axis has no label by
#'   default), \code{subgroup} (when the model has subgroups), \code{title}
#'   and \code{footer} (\code{""} = none). The same keys
#'   are accepted by the \code{labels} argument of \code{\link{forest_meta}},
#'   \code{\link{forest_cumulative}} and \code{forest_meta(rob = )}; arm-specific
#'   keys (\code{events_experimental}, \code{total_control}, ...) are accepted
#'   there as well.
#'
#' @examples
#' fit <- meta_prop(dat_bcg, tpos, npos, studylab = author, duplicate_action = "make_unique")
#' forest_labels(fit)
#' \donttest{
#' forest_meta(fit, study = "Trial", effect = "Prevalence")
#' }
#' @seealso \code{\link{forest_meta}}
#' @export
forest_labels <- function(x) {
  if (!inherits(x, c("meta_ratio", "meta_mean", "meta_prop", "meta_generic", "meta_cor", "meta_rate"))) {
    stop("'x' must be a fitted metapropul meta-analysis object.", call. = FALSE)
  }
  raw <- identical(x$settings$input, "raw")
  labs <- list(study = "Study")
  if (inherits(x, "meta_ratio")) {
    if (raw) labs <- c(labs, list(events = "Events", total = "Total"))
    labs <- c(labs, list(experimental = "Exp", control = "Ctrl",
      effect = switch(x$measure, OR = "Odds Ratio", RR = "Risk Ratio", HR = "Hazard Ratio", "Effect Size")))
  } else if (inherits(x, "meta_mean")) {
    if (raw) labs <- c(labs, list(total = "Total", mean = "Mean", sd = "SD"))
    labs <- c(labs, list(experimental = "Experimental", control = "Control",
      effect = if (identical(x$measure, "SMD")) "SMD" else "Mean Difference"))
  } else if (inherits(x, "meta_prop")) {
    labs <- c(labs, list(events = "Events", total = "Total", effect = "Proportion"))
  } else if (inherits(x, "meta_cor")) {
    if ("n" %in% names(x$meta)) labs <- c(labs, list(total = "Total"))
    labs <- c(labs, list(effect = x$measure))
  } else if (inherits(x, "meta_rate")) {
    if (all(c("event", "time") %in% names(x$meta))) labs <- c(labs, list(events = "Events", person_time = "Person-time"))
    labs <- c(labs, list(effect = x$measure))
  } else {
    labs <- c(labs, list(effect = x$measure))
  }
  labs <- c(labs, list(ci = "95% CI", weight = "Weight", pooled = "Total (95% CI)",
    prediction = "Prediction interval",
    axis = if (inherits(x, "meta_prop")) "Proportion (%)" else ""))
  if (isTRUE(x$subgroup)) labs$subgroup <- x$meta$subgroup.name %||% "Subgroup"
  c(labs, list(title = "", footer = ""))
}

# Flat arguments (what the user types) -> the four internal lists that
# .forest_style() applies. NULLs are dropped, so an untouched argument leaves
# the default alone. `weight`, `pooled` and `prediction` take a string (new
# text) or FALSE (hide).
.forest_flat_label_keys <- c("study", "events", "total", "mean", "sd", "person_time",
  "experimental", "control", "effect", "ci", "axis", "subgroup",
  "events_experimental", "events_control", "total_experimental", "total_control",
  "mean_experimental", "mean_control", "sd_experimental", "sd_control")
.forest_flat_poly_keys <- c(weight = "weights", pooled = "overall", prediction = "prediction")
.forest_flat_switch_keys <- c(heterogeneity = "heterogeneity", pooled_totals = "pooled_totals")
.forest_flat_digit_keys <- c(digits = "effect", digits_weight = "weight", digits_mean = "mean", digits_sd = "sd")
.forest_flat_names <- c(.forest_flat_label_keys, names(.forest_flat_poly_keys),
  names(.forest_flat_switch_keys), names(.forest_flat_digit_keys),
  "colour", "colour_diamond", "colour_prediction", "sort", "rob", "footer")

.forest_style_from_flat <- function(flat) {
  flat <- flat[!vapply(flat, is.null, logical(1))]
  labels <- list(); show <- list()
  for (nm in intersect(names(flat), .forest_flat_label_keys)) {
    value <- flat[[nm]]
    if (!is.character(value) || length(value) != 1L) {
      stop(sprintf("'%s' must be a single string (the new header or label).", nm), call. = FALSE)
    }
    labels[[nm]] <- value
  }
  for (nm in intersect(names(flat), names(.forest_flat_poly_keys))) {
    value <- flat[[nm]]
    if (isFALSE(value)) {
      show[[.forest_flat_poly_keys[[nm]]]] <- FALSE
    } else if (isTRUE(value)) {
      show[[.forest_flat_poly_keys[[nm]]]] <- TRUE
    } else if (is.character(value) && length(value) == 1L) {
      labels[[nm]] <- value
    } else {
      stop(sprintf("'%s' must be a string (new text) or FALSE (hide).", nm), call. = FALSE)
    }
  }
  for (nm in intersect(names(flat), names(.forest_flat_switch_keys))) {
    value <- flat[[nm]]
    if (!is.logical(value) || length(value) != 1L || is.na(value)) {
      stop(sprintf("'%s' must be TRUE or FALSE.", nm), call. = FALSE)
    }
    show[[.forest_flat_switch_keys[[nm]]]] <- value
  }
  digits <- list()
  for (nm in intersect(names(flat), names(.forest_flat_digit_keys))) {
    digits[[.forest_flat_digit_keys[[nm]]]] <- flat[[nm]]
  }
  colours <- list()
  if (!is.null(flat$colour)) {
    colours$square <- flat$colour
    colours$diamond <- flat$colour_diamond %||% flat$colour
  } else if (!is.null(flat$colour_diamond)) {
    colours$diamond <- flat$colour_diamond
  }
  if (!is.null(flat$colour_prediction)) colours$prediction <- flat$colour_prediction
  list(labels = labels, show = show, digits = digits, colours = colours)
}

# Pull the flat appearance arguments out of `...` (for forest_cumulative(),
# forest_influence() and .forest_rob(), which share forest_meta()'s vocabulary).
.forest_split_dots <- function(dots) {
  flat <- dots[intersect(names(dots), .forest_flat_names)]
  rest <- dots[setdiff(names(dots), .forest_flat_names)]
  list(flat = flat, rest = rest)
}

# Row order for a forest plot: a keyword or a vector to sort by.
.forest_sortvar <- function(x, sort) {
  m <- x$meta
  if (is.character(sort) && length(sort) == 1L &&
      sort %in% c("default", "effect", "study", "weight", "data")) {
    return(switch(sort,
      effect = m$TE, study = m$studlab,
      weight = if (identical(x$model, "fixed")) m$w.common else m$w.random,
      data = seq_along(m$TE), NULL))
  }
  if (length(sort) != length(m$TE)) {
    stop(sprintf("'sort' must be \"effect\", \"study\", \"weight\", \"data\" or a vector with one value per study (%d).",
      length(m$TE)), call. = FALSE)
  }
  sort
}
