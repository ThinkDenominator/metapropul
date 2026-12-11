# Internal helpers for the D3 Analyse stage.
#
# The M1 -> M2 contract: the data structure chosen in Data fixes the engine
# function, the mapped column arguments and any argument the structure
# determines (for example effect_scale). Analyse exposes only the choices that
# remain genuinely selectable for that structure. Defaults are the legacy
# interface's defaults so that engine calls stay equivalent.
#
# A choice is a list:
#   id       control id and (usually) engine argument name
#   arg      engine argument the value is passed to (NULL for display-only)
#   label    label shown to the user
#   type     "radio" | "select" | "checkbox" | "numeric" | "text"
#   choices  named vector for radio/select
#   default  legacy interface default
#   group    "method" (structure-specific, shown first) | "model" | "options"
#   show_if  optional function(values) -> logical; hidden controls still pass
#            their value, as the legacy conditionalPanel did
#   note     optional one-sentence explanation shown on demand

.mp_choice <- function(id, label, type, default, choices = NULL, arg = id,
                       group = "method", show_if = NULL, note = NULL,
                       requires_subgroup = FALSE) {
  list(id = id, arg = arg, label = label, type = type, choices = choices,
    default = default, group = group, show_if = show_if, note = note,
    requires_subgroup = requires_subgroup)
}

.mp_model_choices <- function(include_subgroup_tau = FALSE) {
  choices <- list(.mp_choice("model", "Model", "radio", "random",
    c("Random effects" = "random", "Fixed effect" = "fixed"), group = "model",
    note = "Random effects allow the true effect to differ between studies; fixed effect assumes one common effect."),
  .mp_choice("tau_method", "Between-study variance", "select", "REML",
    c("REML" = "REML", "Paule\u2013Mandel" = "PM", "DerSimonian\u2013Laird" = "DL", "ML" = "ML", "Sidik\u2013Jonkman" = "SJ"),
    group = "model", show_if = function(v) identical(v$model, "random")),
  .mp_choice("ci_method", "Random-effects inference", "select", "HK",
    c("Knapp\u2013Hartung" = "HK", "Classic" = "classic", "Kenward\u2013Roger" = "KR"),
    group = "model", show_if = function(v) identical(v$model, "random")),
  .mp_choice("hk_adhoc", "Knapp\u2013Hartung correction", "select", "none",
    c("None" = "none", "Ad hoc SE (IQWiG)" = "se", "Wider of HK and classic CI" = "ci", "IQWiG 6" = "iqwig6"),
    group = "model", show_if = function(v) identical(v$model, "random") && identical(v$ci_method %||% "HK", "HK"),
    note = "Guards against the Knapp\u2013Hartung interval collapsing when studies are homogeneous; the engine warns when that happens."),
  .mp_choice("prediction_interval", "Prediction interval", "checkbox", TRUE, group = "model",
    note = "The range in which the effect of a new study is expected to fall; reported with random-effects models.")
  )
  if (include_subgroup_tau) choices <- append(choices, list(
    .mp_choice("subgroup_tau", "Subgroup heterogeneity", "radio", "separate",
      c("Separate Tau-squared" = "separate", "Common Tau-squared (RevMan style)" = "common"),
      group = "model", requires_subgroup = TRUE,
      show_if = function(v) identical(v$model, "random"),
      note = "Choose whether each subgroup estimates its own between-study variance or all subgroups share one Tau-squared.")))
  choices
}

# ---- The contract matrix ----------------------------------------------------
#' @keywords internal
#' @noRd
.mp_analysis_spec <- function(structure) {
  if (is.character(structure)) structure <- .mp_structure(structure)
  id <- structure$id
  model <- .mp_model_choices()
  core_model <- .mp_model_choices(include_subgroup_tau = TRUE)
  continuity <- function(incr_id = "incr", method_id = "method_incr", show_if = NULL) list(
    .mp_choice(incr_id, "Continuity correction", "numeric", 0.5, arg = "incr", group = "options",
      show_if = show_if, note = "Added to cells of studies with zero events before pooling."),
    .mp_choice(method_id, "Apply correction to", "select", "only0", arg = "method_incr", group = "options",
      choices = c("Only studies with a boundary count" = "only0",
        "All studies if any boundary exists" = "if0all", "All studies" = "all"),
      show_if = show_if)
  )
  spec <- switch(id,
    prop_counts = list(fun = "meta_prop", fixed = list(), choices = c(list(
      .mp_choice("sm", "Transformation", "select", "PLOGIT",
        c("Logit (recommended)" = "PLOGIT", "Freeman\u2013Tukey sensitivity" = "PFT"),
        note = "Scale on which proportions are pooled. Freeman\u2013Tukey is offered as a sensitivity analysis."),
      .mp_choice("pool_method", "Pooling method", "select", "inverse",
        c("Inverse variance" = "inverse", "Logistic GLMM" = "glmm"))),
      continuity(show_if = function(v) identical(v$pool_method, "inverse")), core_model)),
    ratio_counts = list(fun = "meta_ratio", fixed = list(), choices = c(list(
      # HR cannot be derived from counts: the engine rejects it, so it is not offered.
      .mp_choice("measure", "Effect measure", "radio", "OR",
        c("Odds ratio" = "OR", "Risk ratio" = "RR"))), core_model)),
    ratio_ci = list(fun = "meta_ratio", fixed = list(effect_scale = "ratio"), choices = c(list(
      .mp_choice("measure", "Effect measure", "radio", "OR",
        c("Odds ratio" = "OR", "Risk ratio" = "RR", "Hazard ratio" = "HR"))), core_model)),
    ratio_log_se = list(fun = "meta_ratio", fixed = list(effect_scale = "log"), choices = c(list(
      .mp_choice("measure", "Effect measure", "radio", "OR",
        c("Odds ratio" = "OR", "Risk ratio" = "RR", "Hazard ratio" = "HR"))), core_model)),
    mean_raw = , mean_ci = , mean_se = list(fun = "meta_mean", fixed = list(), choices = c(list(
      .mp_choice("measure", "Effect measure", "radio", "MD",
        c("Mean difference" = "MD", "Standardised mean difference" = "SMD"))), core_model)),
    generic_se = , generic_variance = , generic_ci = list(fun = "meta_generic", fixed = list(), choices = c(list(
      .mp_choice("backtransform", "Display scale", "radio", "identity",
        c("Identity" = "identity", "Exponentiate" = "exp"),
        note = "Choose Exponentiate when the effects are log ratios."),
      .mp_choice("measure", "Effect label", "text", "Generic effect", group = "options")), model)),
    cor = list(fun = "meta_cor", fixed = list(), choices = model),
    rate = list(fun = "meta_rate", fixed = list(), choices = c(list(
      .mp_choice("irscale", "Display rate per", "numeric", 1000, group = "options"),
      .mp_choice("irunit", "Person-time unit", "text", "person-years", group = "options")),
      continuity("rate_incr", "rate_method_incr"), model)),
    stop("No analysis specification for structure: ", id, call. = FALSE)
  )
  if (identical(id, "rate")) {
    # The legacy interface also offered "No studies" for incidence rates.
    i <- which(vapply(spec$choices, function(c) identical(c$id, "rate_method_incr"), logical(1)))
    spec$choices[[i]]$choices <- c(
      "Studies with a zero event count" = "only0",
      "All studies when any study has zero events" = "if0all",
      "All studies" = "all", "No studies" = "user")
  }
  spec$structure <- structure$id
  spec
}

#' @keywords internal
#' @noRd
.mp_choice_defaults <- function(spec) {
  stats::setNames(lapply(spec$choices, `[[`, "default"), vapply(spec$choices, `[[`, character(1), "id"))
}

# Resolve the values of all choices from a list of inputs, falling back to
# defaults (as the legacy interface's %||% defaults did).
#' @keywords internal
#' @noRd
.mp_choice_values <- function(spec, input) {
  values <- .mp_choice_defaults(spec)
  for (choice in spec$choices) {
    value <- input[[choice$id]]
    if (is.null(value)) next
    # A value left over from another structure's control set is ignored.
    if (!is.null(choice$choices) && !value %in% choice$choices) next
    values[[choice$id]] <- value
  }
  values
}

# The complete engine call implied by the mapped data and the chosen values.
# Argument names and values match the legacy analysis_call() for the same
# inputs; `data` is passed through unchanged (a symbol in generated code).
#' @keywords internal
#' @noRd
.mp_analysis_args <- function(spec, mapping_args, values, data = quote(my_data)) {
  args <- list(data = data)
  for (name in c("studylab", "subgroup")) args[name] <- list(mapping_args[[name]])
  column_args <- mapping_args[setdiff(names(mapping_args), c("studylab", "subgroup"))]
  args <- c(args, column_args, spec$fixed)
  for (choice in spec$choices) {
    if (is.null(choice$arg)) next
    args[[choice$arg]] <- values[[choice$id]]
  }
  args
}

# One-line specification for the readiness line and the status strip.
#' @keywords internal
#' @noRd
.mp_spec_line <- function(structure, values, k = NULL, has_subgroup = FALSE) {
  if (is.character(structure)) structure <- .mp_structure(structure)
  measure <- values$measure
  parts <- c(
    structure$type,
    if (!is.null(measure) && !identical(structure$type, "Generic effect")) measure,
    if (!is.null(values$sm)) if (identical(values$sm, "PFT")) "Freeman\u2013Tukey" else "logit",
    if (!is.null(k)) sprintf("%d studies", k),
    if (identical(values$model, "fixed")) "fixed effect" else
      sprintf("random effects (%s, %s)", values$tau_method %||% "REML", values$ci_method %||% "HK"),
    if (isTRUE(has_subgroup) && identical(values$subgroup_tau, "common")) "common subgroup Tau\u00b2"
  )
  paste(parts, collapse = " \u00b7 ")
}

# Headline numbers exactly as the engine's summary() prints them. Parsing the
# engine's own text keeps the card equivalent to summary(fit) by construction;
# a structured accessor in the engine would be the cleaner long-term source.
#' @keywords internal
#' @noRd
.mp_headline <- function(fit) {
  lines <- utils::capture.output(summary(fit))
  pick <- function(pattern) {
    hit <- grep(pattern, lines, value = TRUE, perl = TRUE)
    if (length(hit)) trimws(hit[[1L]]) else NA_character_
  }
  pooled <- pick("^Pooled ")
  list(
    pooled = pooled,
    estimate = sub(" \\(95% CI.*$", "", pooled),
    ci = sub("^.*\\((95% CI[^)]*)\\).*$", "\\1", pooled),
    prediction = sub("^Prediction interval: ", "", pick("^Prediction interval")),
    p_value = pick("^p-value"),
    q = pick("^Q = "),
    i2 = pick("^I\u00b2 = |^I<U\\+00B2> = "),
    tau2 = pick("^Tau\u00b2 = |^Tau<U\\+00B2> = "),
    studies = pick("^Number of studies"),
    observations = pick("^Total observations"),
    events = pick("^Total events"),
    subgroup_test = pick("^Test for subgroup differences")
  )
}

# Forest-plot height (pixels at res 110) used by the legacy interface.
#' @keywords internal
#' @noRd
.mp_forest_height <- function(fit, type = c("forest", "influence")) {
  type <- match.arg(type)
  k <- fit$meta$k %||% 10
  has_subgroup <- !is.null(fit$meta.subgroup.summary) && nrow(fit$meta.subgroup.summary) > 0L
  subgroup_rows <- if (has_subgroup && type == "forest") 8L else 0L
  # Leave-one-out and cumulative forests have one header and one pooled row,
  # no subgroup blocks and no prediction row: a tighter preview.
  overhead <- if (type == "influence") 200 else 330
  max(if (type == "influence") 420 else 600, min(6000, overhead + 32 * (k + subgroup_rows)))
}

# Forest plots on screen. meta::forest() lays its columns out at their
# natural text width, so a device narrower than that crops the study labels
# and the pooled row on the left. The preview is therefore drawn at the size
# of the downloaded figure (width_in inches at res pixels per inch) and shown
# scaled to its card (CSS max-width: 100%), never cropped. When the card is
# wider than that, the same figure is drawn larger (higher resolution, same
# layout), up to 1.6 times, so a wide window is used. The image is a temporary PNG in
# tempdir() at the screen's pixel ratio. Display only: downloads are drawn
# separately at their own fixed size.
#' @keywords internal
#' @noRd
.mp_forest_image <- function(draw, height_px, session, output_id, width_in = 11, res = 110,
                             alt = "Forest plot") {
  natural <- width_in * res
  card <- session$clientData[[paste0("output_", session$ns(output_id), "_width")]]
  card <- if (is.numeric(card) && length(card) == 1L && is.finite(card) && card > 0) card else natural
  # A wider card enlarges the same figure (same layout as the download,
  # drawn at a higher resolution), so the plot fills the card instead of
  # sitting centred in blank margins.
  scale <- max(1, min(card / natural, 1.6))
  width <- round(natural * scale)
  height <- round(height_px * scale)
  ratio <- session$clientData$pixelratio
  ratio <- if (is.numeric(ratio) && length(ratio) == 1L && is.finite(ratio) && ratio > 0) min(ratio, 3) else 1
  # shiny::plotPNG() opens the same device renderPlot() uses (ragg when
  # installed, otherwise png()), so the preview looks as it did before.
  file <- shiny::plotPNG(function() draw(), filename = tempfile("metapropul-preview-", fileext = ".png"),
    width = round(width * ratio), height = round(height * ratio), res = res * scale * ratio)
  list(src = file, width = width, height = height, contentType = "image/png", alt = alt,
    class = "mp-plot-img", `data-natural-width` = natural)
}

# Open a graphics device for export (identical to the legacy interface).
#' @keywords internal
#' @noRd
.mp_open_plot_device <- function(file, format, width, height) {
  if (format == "pdf") {
    grDevices::pdf(file, width = width, height = height)
  } else if (format == "svg") {
    grDevices::svg(file, width = width, height = height)
  } else if (format == "png") {
    grDevices::png(file, width = width, height = height, units = "in", res = 300)
  } else {
    args <- list(filename = file, width = width, height = height, units = "in", res = 300)
    if (Sys.info()[["sysname"]] != "Darwin") args$compression <- "lzw"
    do.call(grDevices::tiff, args)
  }
}

# ---- Forest-plot customisation (flat forest_meta() arguments) ---------------
#
# The Analyse result card offers forest_meta()'s appearance arguments. These
# helpers are pure: `values` is a named list of the control values (fl_<key>
# for headers, show_<key> logicals, digits_effect / digits_weight, sort,
# colour, title), and the result is the flat argument list that the preview,
# the download and the generated code all use.

#' @keywords internal
#' @noRd
.mp_forest_style_from <- function(values, defaults) {
  optional <- function(x) if (is.null(x) || !nzchar(trimws(as.character(x)))) NULL else trimws(as.character(x))
  args <- list()
  for (key in setdiff(names(defaults), c("title", "footer"))) {
    value <- optional(values[[paste0("fl_", key)]])
    if (!is.null(value)) args[[key]] <- value
  }
  footer <- optional(values$fl_footer)
  if (!is.null(footer)) args$footer <- footer
  if (isFALSE(values$show_weights)) args$weight <- FALSE
  if (isFALSE(values$show_heterogeneity)) args$heterogeneity <- FALSE
  if (isFALSE(values$show_prediction)) args$prediction <- FALSE
  d_eff <- suppressWarnings(as.numeric(values$digits_effect %||% NA))
  d_wt <- suppressWarnings(as.numeric(values$digits_weight %||% NA))
  if (is.finite(d_eff)) args$digits <- as.integer(d_eff)
  if (is.finite(d_wt)) args$digits_weight <- as.integer(d_wt)
  colour <- values$colour %||% "blue"
  if (!identical(colour, "blue")) args$colour <- colour
  sort <- values$sort %||% "default"
  if (!identical(sort, "default")) args$sort <- sort
  args
}

# Arguments for forest_meta() beyond the fitted object: the flat appearance
# arguments plus the title. The same list is used for drawing and for code.
#' @keywords internal
#' @noRd
.mp_forest_call_args <- function(style, sort = NULL, title = NULL, fit = NULL) {
  args <- list()
  if (!is.null(title) && nzchar(trimws(title))) args$title <- trimws(title)
  args <- c(args, style)
  if (!is.null(sort) && !identical(sort, "default")) args$sort <- sort
  args
}

# The forest_meta() call as code: one flat argument per line.
#' @keywords internal
#' @noRd
.mp_forest_code <- function(args, fun = "forest_meta", object = "fit") {
  parts <- vapply(names(args), function(nm) paste0(nm, " = ", deparse(args[[nm]])), character(1))
  if (!length(parts)) return(sprintf("%s(%s)", fun, object))
  one_line <- sprintf("%s(%s, %s)", fun, object, paste(parts, collapse = ", "))
  if (nchar(one_line) <= 80L) return(one_line)
  sprintf("%s(%s,\n  %s)", fun, object, paste(parts, collapse = ",\n  "))
}

# The applied style is shared by every forest plot of the session: the
# subgroup, cumulative and influence forests and the forest with risk-of-bias
# cells all use it, so one analysis has one look. Cumulative and influence
# forests take only the keys that mean something on their layouts.
#' @keywords internal
#' @noRd
.mp_style_shared_keys <- c("effect", "ci", "weight", "pooled", "prediction", "axis", "heterogeneity",
  "pooled_totals", "digits", "digits_weight", "colour", "colour_diamond", "colour_prediction", "footer")

.mp_style_for <- function(style, fun = "forest_meta") {
  style <- style %||% list()
  if (identical(fun, "forest_meta")) return(style)
  style[intersect(names(style), .mp_style_shared_keys)]
}

# What the download will be, stated before the click: the preview is scaled
# to the window, the file is sized for publication and grows with k.
#' @keywords internal
#' @noRd
.mp_forest_export_note <- function(fit, height_px) {
  k <- fit$meta$k %||% 0
  height_in <- max(7, height_px / 110)
  note <- sprintf(
    "Download: 11 \u00d7 %.0f in (PNG/TIFF at 300 dpi), sized for %d studies. The preview is scaled to this window.",
    height_in, k)
  if (k > 30) note <- paste(note,
    "With more than 30 studies the figure is tall; for a manuscript consider a subgroup or a sorted subset, or place the PDF in landscape on its own page.")
  note
}

# One comment line above the fit call stating the model in words, so that
# the call itself can stay minimal (defaults are not written out).
#' @keywords internal
#' @noRd
.mp_model_comment <- function(spec, values) {
  defaults <- list(model = "random", tau_method = "REML", ci_method = "HK")
  model <- if (identical(values$model, "fixed")) "fixed effect" else
    sprintf("random effects, Tau\u00b2 by %s, %s interval", values$tau_method %||% "REML",
      if (identical(values$ci_method %||% "HK", "HK")) "Knapp\u2013Hartung" else "Wald")
  all_default <- all(vapply(names(defaults), function(k) is.null(values[[k]]) || identical(values[[k]], defaults[[k]]), logical(1)))
  paste0("# ", model, if (all_default) " (package defaults)" else "")
}

# One plain sentence under the pooled estimate: direction, whether the
# confidence interval excludes the null, and what the prediction interval
# says about a new study. Built from the fitted object, never from the words
# of summary(), so it cannot drift from the numbers.
#' @keywords internal
#' @noRd
.mp_interpretation <- function(fit) {
  m <- fit$meta
  if (is.null(m)) return(NULL)
  random <- !identical(fit$model, "fixed")
  est <- if (random) m$TE.random else m$TE.common
  lo <- if (random) m$lower.random else m$lower.common
  hi <- if (random) m$upper.random else m$upper.common
  pi_lo <- if (random && length(m$lower.predict)) m$lower.predict[[1L]] else NA_real_
  pi_hi <- if (random && length(m$upper.predict)) m$upper.predict[[1L]] else NA_real_
  if (!length(est) || is.na(est)) return(NULL)
  measure <- fit$measure %||% ""
  if (inherits(fit, "meta_prop")) {
    s <- fit$meta.summary
    spread <- if (!is.na(s$pred.lower) && !is.na(s$pred.upper))
      sprintf("A new study of this kind could find anywhere between %.1f%% and %.1f%%.", s$pred.lower, s$pred.upper)
    else NULL
    return(paste(sprintf("Pooled prevalence %.1f%% across %d studies.", s$Estimate, m$k), spread))
  }
  null <- 0
  below <- est < null
  direction <- if (measure %in% c("OR", "RR", "HR")) {
    what <- c(OR = "odds of the event", RR = "risk of the event",
              HR = "hazard (rate of the event over follow-up)")[[measure]]
    sprintf("%s %s in the experimental group on average", if (below) "Lower" else "Higher", what)
  } else if (measure %in% c("MD", "SMD")) {
    sprintf("%s mean in the experimental group on average", if (below) "Lower" else "Higher")
  } else if (inherits(fit, "meta_cor")) {
    sprintf("A %s correlation on average", if (below) "negative" else "positive")
  } else {
    sprintf("Pooled effect %s the null on average", if (below) "below" else "above")
  }
  ci_excl <- lo > null || hi < null
  ci_text <- if (ci_excl) "the 95% CI excludes the null" else "the 95% CI includes the null"
  pi_text <- if (is.na(pi_lo) || is.na(pi_hi)) NULL else if (pi_lo > null || pi_hi < null)
    "The prediction interval also excludes the null: a new study of this kind would be expected to show the same direction."
  else "The prediction interval includes the null: a new study of this kind could show no effect, or the opposite."
  paste(c(paste0(direction, "; ", ci_text, "."), pi_text), collapse = " ")
}
