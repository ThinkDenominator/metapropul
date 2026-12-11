# Internal helpers for the D3 Assess stage (M4).
#
# Assess asks: what limitations, asymmetry, heterogeneity or quality concerns
# should I examine in this evidence base? Capabilities are grouped by the
# question, and each assessment declares its TRUE parent(s) so that staleness
# follows evidence semantics rather than a fixed hierarchy:
#
#   Small-study effects   publication_bias() [Egger, Begg tests; trim-and-fill;
#                         limit meta-analysis], funnel plots (original, contour,
#                         trim-and-fill, limit), doi_plot() [DOI plot, LFK index]
#                         -> parent: the primary fit
#   Heterogeneity         plot_heterogeneity() [leave-one-out I2 / tau2]
#                         -> parent: the primary fit (Q, I2, tau2 themselves are
#                            already on the primary result; not repeated here)
#   Risk of bias          validate_rob(), plot_rob(), plot_rob_summary()
#                         -> parent: the imported appraisal data (study-level
#                            judgements; independent of the pooled model)
#                         forest_meta(rob = ) -> parents: the primary fit AND the
#                            validated appraisal (the only model-dependent view)
#   Certainty (GRADE)     no engine capability for a conventional meta-analysis;
#                         grade_umbrella() belongs to umbrella-review mode.
#
# Language: the UI reports what the engine estimates or tests (a funnel plot,
# a test for funnel-plot asymmetry, a trim-and-fill adjusted estimate). It
# never states that publication bias is present or absent.

#' @keywords internal
#' @noRd
.mp_assess_methods <- function() list(
  small_study = list(
    label = "Small-study effects",
    question = "Do smaller studies report different effects from larger ones?",
    parents = "fit",
    help = "Three different things are shown. A funnel plot is a picture: each study's estimate against its precision, which should look roughly symmetric if smaller studies do not differ systematically. Egger's and Begg's tests are statistical tests for asymmetry of that plot; with fewer than ten studies they have little power and the engine withholds them by default. Trim-and-fill and limit meta-analysis are sensitivity procedures that estimate what the pooled effect would be if asymmetry were corrected. Asymmetry can arise from publication bias, but also from true heterogeneity, chance, or methodological differences between small and large studies."
  ),
  heterogeneity = list(
    label = "Heterogeneity",
    question = "Which studies contribute most to the between-study variation?",
    parents = "fit",
    help = "The primary result already reports Q, I\u00b2 and \u03c4\u00b2. This plot re-estimates the chosen statistic with each study left out in turn, so a bar that drops well below the others marks a study that drives the heterogeneity. I\u00b2 is a proportion of observed variability, not a measure of its clinical importance; \u03c4\u00b2 and the prediction interval speak to magnitude."
  ),
  rob = list(
    label = "Risk of bias",
    question = "How were the included studies judged on risk of bias?",
    parents = "rob_data",
    help = "Reviewer judgements are imported one row per study with one column per domain of the chosen appraisal tool. The engine validates the judgements against the tool's allowed categories and draws a traffic-light plot (one row per study) and a summary plot (the share of studies at each judgement per domain). These describe the appraisal; they are independent of which pooled model was fitted. The combined forest + risk-of-bias figure is the only view that also depends on the primary analysis."
  )
)

# ---- Dependency map ---------------------------------------------------------
# Each record id -> the record ids it depends on (used for depends_on).
#' @keywords internal
#' @noRd
.mp_assess_dependencies <- function() list(
  bias = "fit",
  heterogeneity = "fit",
  rob_data = character(),
  rob = "rob_data",
  forest_rob = c("fit", "rob")
)

#' @keywords internal
#' @noRd
.mp_assess_availability <- function(parent, rob_record = NULL) {
  has_fit <- !is.null(parent)
  list(
    small_study = list(available = has_fit, reason = if (!has_fit) "Run the primary analysis first."),
    heterogeneity = list(available = has_fit, reason = if (!has_fit) "Run the primary analysis first."),
    rob = list(available = TRUE)
  )
}

# ---- Small-study effects -----------------------------------------------------
#' @keywords internal
#' @noRd
.mp_bias_args <- function(parent, min_studies = 10L) {
  list(object = parent$value, funnel = NULL, title = NULL, min_studies = as.integer(min_studies))
}

.mp_funnel_methods <- function() c(
  "Funnel plot" = "original", "Contour-enhanced funnel plot" = "contour",
  "Trim-and-fill funnel plot" = "trimfill", "Limit meta-analysis funnel plot" = "limitmeta")

#' @keywords internal
#' @noRd
.mp_bias_code <- function(args, display = list(methods = "original")) {
  call_args <- args; call_args$funnel <- NULL; call_args$title <- NULL
  call_args$funnel <- display$methods
  paste(c(
    .mp_code_call("publication_bias", call_args, assign_to = "bias", keep = c("min_studies", "funnel")),
    "table_publication_bias(bias)",
    "doi_plot(fit)"
  ), collapse = "\n")
}

# ---- Heterogeneity -----------------------------------------------------------
#' @keywords internal
#' @noRd
.mp_heterogeneity_args <- function(parent, stat = "I2") list(object = parent$value, stat = stat, title = NULL)

#' @keywords internal
#' @noRd
.mp_heterogeneity_code <- function(args) {
  call_args <- args; call_args$title <- NULL
  .mp_code_call("plot_heterogeneity", call_args, keep = "stat")
}

# ---- Risk of bias --------------------------------------------------------------
#' @keywords internal
#' @noRd
.mp_rob_tools <- function() {
  catalogue <- getExportedValue("metapropul", "list_appraisal_tools")()
  # Shown by the name used in the figures ("RoB 2", "ROBINS-I", "JBI prevalence checklist").
  shown <- vapply(catalogue$name, function(nm) .rob_tool_label(nm) %||% nm, character(1))
  stats::setNames(catalogue$tool, shown)
}

# Template for a tool, as the legacy interface produced it (engine template
# with allowed judgements cycled through the domain columns).
#' @keywords internal
#' @noRd
.mp_rob_template <- function(tool, studies = 2L, fit = NULL) {
  make <- getExportedValue("metapropul", "appraisal_template")
  built_in <- tryCatch(
    if (!is.null(fit)) make(tool, studies = fit, studylab = "study") else make(tool, studies = studies, studylab = "study"),
    error = function(e) NULL)
  if (is.null(built_in)) stop("No template is available for tool '", tool, "'.", call. = FALSE)
  if (is.null(fit)) {
    # Example rows: cycle the allowed judgements so the file shows the words.
    allowed <- attr(built_in, "judgements")
    for (domain in names(built_in)[-1]) built_in[[domain]] <- rep(allowed, length.out = nrow(built_in))
  }
  built_in
}

#' @keywords internal
#' @noRd
.mp_rob_args <- function(rob_data, studylab, tool, domains) {
  list(rob_data = rob_data, studylab = studylab, tool = tool, domains = domains)
}

#' @keywords internal
#' @noRd
.mp_rob_code <- function(args, with_forest = FALSE) {
  call_args <- .mp_rob_code_args(args)
  paste(c(
    .mp_code_call("validate_rob", call_args, assign_to = "rob"),
    .mp_code_call("plot_rob", call_args),
    .mp_code_call("plot_rob_summary", call_args),
    if (with_forest) .mp_forest_rob_code(args)
  ), collapse = "\n")
}

# The tool's own domain columns need not be spelled out in the code.
#' @keywords internal
#' @noRd
.mp_rob_code_args <- function(args) {
  template <- tryCatch(.get_rob_template(args$tool %||% "GENERIC"), error = function(e) NULL)
  if (!is.null(template$domains) && identical(as.character(args$domains), template$domains)) args$domains <- NULL
  args
}

#' @keywords internal
#' @noRd
.mp_forest_rob_code <- function(args, style = list()) {
  call_args <- .mp_rob_code_args(args)
  .mp_code_call("forest_meta", c(list(x = quote(fit), rob = call_args$rob_data),
    call_args[setdiff(names(call_args), "rob_data")], style %||% list()))
}

# Frequencies table of a validate_rob() result as a wide data frame.
#' @keywords internal
#' @noRd
.mp_rob_frequency_table <- function(validated) {
  freq <- as.data.frame(validated$frequencies)
  wide <- stats::reshape(freq, idvar = "Domain", timevar = "Judgement", direction = "wide")
  names(wide) <- sub("^Studies\\.", "", names(wide))
  rownames(wide) <- NULL
  wide
}

# One sentence reading the small-study assessment: what the tests found and
# what they can and cannot establish.
#' @keywords internal
#' @noRd
.mp_bias_interpretation <- function(result) {
  st <- result$status
  if (is.null(st)) return(NULL)
  egger <- st[st$Method == "Egger", ]
  if (!nrow(egger) || !isTRUE(egger$Available)) {
    return("Asymmetry tests were not run (too few studies); the funnel plot is descriptive only.")
  }
  p <- egger$`p-value`
  found <- if (!is.na(p) && p < 0.05) "Egger's test suggests funnel asymmetry" else
    "Egger's test does not suggest funnel asymmetry"
  tf <- st[st$Method == "TrimFill", ]
  adj <- if (nrow(tf) && isTRUE(tf$Available) && !is.na(tf$AdjustedEstimate))
    sprintf(" Trim-and-fill imputes %d studies; its adjusted estimate is a sensitivity analysis.", as.integer(round(tf$Statistic)))
  else ""
  paste0(found, sprintf(" (p %s).", if (is.na(p)) "not available" else if (p < 0.001) "< 0.001" else sprintf("= %.3f", p)),
    " Asymmetry can reflect publication bias, but also true heterogeneity or chance; it does not establish it.", adj)
}
