# Internal helpers for the D3 umbrella-review workflow (M5): Build and Assess.
#
# Umbrella review -> Data (M1) -> Build -> Assess. Build constructs the
# umbrella_review() evidence object: one row per reported meta-analysis
# result, no pooling. Assess answers questions about that evidence; each
# assessment declares its TRUE parent(s) so that staleness follows evidence
# semantics rather than a fixed hierarchy:
#
#   credibility   classify_umbrella()            -> umbrella (+ primary_diag)
#   grade         grade_umbrella()               -> umbrella
#   quality       assess_review_quality()        -> umbrella
#   overlap       study_overlap()                -> overlap_data (not Build)
#   selection     sensitivity_umbrella_overlap() -> umbrella (+ overlap)
#   primary_diag  diagnose_umbrella_primary()    -> primary_data (not Build)
#
# GRADE: the legacy interface exposed two of the six reviewer judgements and
# silently supplied "not_serious" for the other four. Here every judgement is
# explicit: a mapped review-results column or one value chosen by the user;
# an unspecified judgement blocks readiness, it is never defaulted.

#' @keywords internal
#' @noRd
.mp_umbrella_symbols <- function(dataset = "umbrella_data") c(
  data = dataset, object = "umbrella", overlap = "overlap", diagnostics = "primary_diag")

#' @keywords internal
#' @noRd
.mp_umbrella_dependencies <- function() list(
  umbrella = "umbrella_data",
  credibility = "umbrella",          # + "primary_diag" when diagnostics are used
  grade = "umbrella",
  quality = "umbrella",
  overlap = "overlap_data",
  selection = "umbrella",            # + "overlap" when lowest_overlap is chosen
  primary_diag = "primary_data"
)

#' @keywords internal
#' @noRd
.mp_umbrella_methods <- function() list(
  credibility = list(
    label = "Credibility",
    question = "How statistically credible is each reported result?",
    help = "An Ioannidis-style classification of each reported meta-analysis on its own: Class I (convincing) to Class IV (weak), or not significant. It is a quantitative credibility grading, not GRADE and not a quality appraisal. Classes I and II need largest-study, small-study and excess-significance diagnostics, which come from the primary-study estimates; without them those classes cannot be reached and the table says so. Class I additionally needs a reported prediction interval."
  ),
  grade = list(
    label = "Certainty (GRADE)",
    question = "What certainty do the reviewers' judgements give each result?",
    help = "The final GRADE certainty is calculated from judgements you supply: a starting certainty, five downgrade domains (risk of bias, inconsistency, indirectness, imprecision, publication bias) and an optional upgrade. Nothing is inferred from statistics and nothing is assumed: each judgement comes from a column of the review-results data or from one value chosen here. A judgement left unspecified blocks the run; it is never treated as 'not serious'."
  ),
  quality = list(
    label = "Review quality",
    question = "How were the reviews themselves appraised?",
    help = "Stores the AMSTAR 2 or ROBIS overall judgement for each review result and validates it against the tool's conventional categories. The judgements are the reviewers' own; nothing is scored here."
  ),
  overlap = list(
    label = "Study overlap",
    question = "How much do the reviews share primary studies?",
    help = "Corrected covered area (CCA) and pairwise overlap from the review\u2013study membership data. Slight (\u22645%), moderate (\u226410%), high (\u226415%) and very high (>15%) follow the conventional CCA bands. This assessment depends only on the membership data, not on the built umbrella review. Map an inclusion indicator only when the file lists every eligible review\u2013study pair (FALSE for eligible but not included): once an indicator is mapped, every pair absent from the file counts as structurally missing, so a file that lists only included studies would report CCA = 100%."
  ),
  selection = list(
    label = "Review selection",
    question = "Which review would each prespecified strategy select per outcome?",
    help = "When several reviews report the same outcome, a prespecified strategy chooses one. This compares strategies side by side; it does not pool reviews. Strategies that need a column you have not mapped (publication year, review risk of bias) are not offered. 'Lowest overlap' needs the study-overlap assessment."
  ),
  primary_diag = list(
    label = "Primary-study diagnostics",
    question = "Within each source review, do the largest-study, small-study and excess-significance diagnostics raise concerns?",
    help = "Reconstructs diagnostics separately inside every outcome\u2013review group of the primary-study estimates: the largest study's own significance, Egger's small-study test (when enough studies), and the excess-significance test. Primary studies from different reviews are never combined. The summary can feed the credibility classification."
  )
)

# ---- Build -----------------------------------------------------------------
#' @keywords internal
#' @noRd
.mp_umbrella_build_args <- function(data, mapping_args, effect_scale = "ratio", duplicate_action = "warn") {
  c(list(data = data), mapping_args, list(effect_scale = effect_scale, duplicate_action = duplicate_action))
}

#' @keywords internal
#' @noRd
.mp_umbrella_build_code <- function(args) {
  code_args <- args; code_args$data <- quote(umbrella_data)
  paste(c(
    .mp_code_call("umbrella_review", code_args, assign_to = "umbrella",
      data_symbols = .mp_umbrella_symbols(), keep = "effect_scale"),
    "table_umbrella(umbrella)",
    "plot_umbrella(umbrella)"
  ), collapse = "\n")
}

#' @keywords internal
#' @noRd
.mp_umbrella_headline <- function(object) {
  s <- object$summary
  sprintf("%d review%s \u00b7 %d outcome%s \u00b7 %d outcome%s reported by more than one review \u00b7 %s scale",
    s$reviews, if (s$reviews == 1L) "" else "s", s$outcomes, if (s$outcomes == 1L) "" else "s",
    s$outcomes_with_multiple_reviews, if (s$outcomes_with_multiple_reviews == 1L) "" else "s",
    object$settings$effect_scale)
}

# ---- Credibility ---------------------------------------------------------------
#' @keywords internal
#' @noRd
.mp_credibility_defaults <- function() list(strong_p = 1e-6, highly_suggestive_p = 1e-6,
  suggestive_p = 1e-3, nominal_p = 0.05, min_participants = 1000, max_i2 = 50)

#' @keywords internal
#' @noRd
.mp_credibility_args <- function(umbrella, diagnostics = NULL, settings = list()) {
  s <- utils::modifyList(.mp_credibility_defaults(), settings[intersect(names(settings), names(.mp_credibility_defaults()))])
  c(list(object = umbrella, diagnostics = diagnostics), s)
}

#' @keywords internal
#' @noRd
.mp_credibility_code <- function(args) {
  paste(c(
    .mp_code_call("classify_umbrella", args, assign_to = "credibility", data_symbols = .mp_umbrella_symbols()),
    "table_umbrella(umbrella, classification = credibility)",
    "plot_umbrella(umbrella, classification = credibility)"
  ), collapse = "\n")
}

# ---- Certainty (GRADE) -------------------------------------------------------------
#' @keywords internal
#' @noRd
.mp_grade_levels <- function() list(
  starting_certainty = c("High" = "high", "Moderate" = "moderate", "Low" = "low", "Very low" = "very_low"),
  domain = c("Not serious" = "not_serious", "Serious" = "serious", "Very serious" = "very_serious"),
  upgrade = c("None" = "none", "One level" = "one", "Two levels" = "two")
)

# The GRADE inputs in engine order. `kind` selects the allowed values; `required`
# inputs must be specified (column or value) before the assessment is ready.
#' @keywords internal
#' @noRd
.mp_grade_inputs <- function() list(
  starting_certainty = list(label = "Starting certainty", kind = "starting_certainty", required = TRUE,
    note = "High for randomised evidence, low for observational evidence, unless the reviews state otherwise."),
  risk_of_bias = list(label = "Risk of bias", kind = "domain", required = TRUE),
  inconsistency = list(label = "Inconsistency", kind = "domain", required = TRUE),
  indirectness = list(label = "Indirectness", kind = "domain", required = TRUE),
  imprecision = list(label = "Imprecision", kind = "domain", required = TRUE),
  publication_bias = list(label = "Publication bias", kind = "domain", required = TRUE),
  upgrade = list(label = "Upgrade", kind = "upgrade", required = TRUE,
    note = "Large effect, dose\u2013response or plausible confounding that would reduce the effect."),
  rationale = list(label = "Rationale", kind = "text", required = FALSE),
  assessor = list(label = "Assessor", kind = "text", required = FALSE)
)

# Choices for one GRADE control: "" (not specified), one explicit value, or a
# column of the review-results data. Encoded "value:<v>" / "column:<name>".
#' @keywords internal
#' @noRd
.mp_grade_choices <- function(kind, columns) {
  levels <- .mp_grade_levels()
  value_choices <- if (kind %in% names(levels)) stats::setNames(paste0("value:", levels[[kind]]), names(levels[[kind]])) else NULL
  column_choices <- if (length(columns)) stats::setNames(paste0("column:", columns), columns) else NULL
  out <- list("Not specified" = "")
  if (!is.null(value_choices)) out[["One judgement for every result"]] <- value_choices
  if (!is.null(column_choices)) out[["From a column of the review results"]] <- column_choices
  out
}

# Resolve the encoded control values into engine arguments. Returns
# list(args = <named list of resolved values>, unspecified = <labels>).
#' @keywords internal
#' @noRd
.mp_grade_resolve <- function(selection, text_values = list(), columns = character()) {
  inputs <- .mp_grade_inputs(); args <- list(); unspecified <- character()
  for (name in names(inputs)) {
    info <- inputs[[name]]; sel <- selection[[name]] %||% ""
    if (!nzchar(sel)) {
      if (isTRUE(info$required)) unspecified <- c(unspecified, info$label)
      next
    }
    if (startsWith(sel, "column:")) {
      column <- sub("^column:", "", sel)
      if (!column %in% columns) { unspecified <- c(unspecified, info$label); next }
      args[[name]] <- column
    } else if (startsWith(sel, "value:")) {
      args[[name]] <- sub("^value:", "", sel)
    } else if (identical(sel, "text")) {
      value <- trimws(text_values[[name]] %||% "")
      if (nzchar(value)) args[[name]] <- value
    }
  }
  list(args = args, unspecified = unspecified)
}

#' @keywords internal
#' @noRd
.mp_grade_args <- function(umbrella, resolved, assessment_date = Sys.Date()) {
  c(list(object = umbrella), resolved, list(assessment_date = as.character(assessment_date)))
}

#' @keywords internal
#' @noRd
.mp_grade_code <- function(args) {
  keep <- c(names(.mp_grade_inputs()), "assessment_date")
  paste(c(
    .mp_code_call("grade_umbrella", args, assign_to = "grade", data_symbols = .mp_umbrella_symbols(), keep = keep),
    "table_umbrella(umbrella, grade = grade)"
  ), collapse = "\n")
}

# One line describing the effective GRADE inputs (for the ready line and headline).
#' @keywords internal
#' @noRd
.mp_grade_summary <- function(resolved, columns) {
  inputs <- .mp_grade_inputs()
  parts <- vapply(names(resolved), function(name) {
    value <- resolved[[name]]
    shown <- if (value %in% columns && inputs[[name]]$kind != "text") paste0("column ", value)
      else if (inputs[[name]]$kind == "text") "recorded" else gsub("_", " ", value)
    paste0(tolower(inputs[[name]]$label), ": ", shown)
  }, character(1))
  paste(parts, collapse = " \u00b7 ")
}

# ---- Review quality ----------------------------------------------------------------
#' @keywords internal
#' @noRd
.mp_quality_tools <- function() c("AMSTAR 2" = "AMSTAR2", "ROBIS" = "ROBIS")

#' @keywords internal
#' @noRd
.mp_quality_levels <- function(tool) if (identical(tool, "ROBIS"))
  c("Low" = "low", "High" = "high", "Unclear" = "unclear") else
  c("High" = "high", "Moderate" = "moderate", "Low" = "low", "Critically low" = "critically low")

#' @keywords internal
#' @noRd
.mp_quality_choices <- function(tool, columns) {
  out <- list("Not specified" = "")
  if (length(columns)) out[["From a column of the review results"]] <- stats::setNames(paste0("column:", columns), columns)
  lv <- .mp_quality_levels(tool)
  out[["One judgement for every result"]] <- stats::setNames(paste0("value:", lv), names(lv))
  out
}

#' @keywords internal
#' @noRd
.mp_quality_args <- function(umbrella, tool, overall, validate = TRUE) {
  list(object = umbrella, tool = tool, overall = overall, validate = validate)
}

#' @keywords internal
#' @noRd
.mp_quality_code <- function(args) {
  .mp_code_call("assess_review_quality", args, assign_to = "quality", data_symbols = .mp_umbrella_symbols(),
    keep = c("tool", "overall"))
}

# ---- Study overlap -----------------------------------------------------------------
#' @keywords internal
#' @noRd
.mp_overlap_args <- function(data, mapping_args) c(list(data = data), mapping_args)

#' @keywords internal
#' @noRd
.mp_overlap_code <- function(args, display = "cca") {
  code_args <- args; code_args$data <- quote(overlap_data)
  paste(c(
    .mp_code_call("study_overlap", code_args, assign_to = "overlap", data_symbols = .mp_umbrella_symbols("overlap_data")),
    "overlap$overall",
    "overlap$pairwise",
    sprintf('plot_study_overlap(overlap, type = "%s")', display)
  ), collapse = "\n")
}

#' @keywords internal
#' @noRd
.mp_overlap_displays <- function() c("CCA matrix" = "cca", "CCA summary" = "cca_summary",
  "Citation matrix" = "citation_matrix", "Jaccard matrix" = "jaccard")

# ---- Review selection -------------------------------------------------------------------
#' @keywords internal
#' @noRd
.mp_selection_strategies <- function(umbrella = NULL, has_overlap = FALSE) {
  all <- list(
    most_comprehensive = list(label = "Most comprehensive (most studies)", needs = "studies"),
    largest_participant_count = list(label = "Largest participant count", needs = "participants"),
    highest_quality = list(label = "Highest review quality", needs = "quality"),
    lowest_risk_of_bias = list(label = "Lowest review risk of bias", needs = "risk_of_bias"),
    most_recent = list(label = "Most recent", needs = "year"),
    lowest_overlap = list(label = "Lowest overlap with other reviews", needs = "overlap")
  )
  mapped <- if (is.null(umbrella)) character() else names(Filter(Negate(is.null), umbrella$mapping))
  for (name in names(all)) {
    need <- all[[name]]$needs
    all[[name]]$available <- if (identical(need, "overlap")) isTRUE(has_overlap) else need %in% mapped
    all[[name]]$reason <- if (identical(need, "overlap")) "Run the study-overlap assessment first." else
      sprintf("Map '%s' in Data to enable this strategy.", need)
  }
  all
}

#' @keywords internal
#' @noRd
.mp_selection_args <- function(umbrella, strategies, overlap = NULL, tie_break = "most_recent",
                               missing_action = "exclude", overlap_metric = "cca") {
  list(object = umbrella, overlap = overlap, strategies = strategies, tie_break = tie_break,
    missing_action = missing_action, overlap_metric = overlap_metric)
}

#' @keywords internal
#' @noRd
.mp_selection_code <- function(args) {
  .mp_code_call("sensitivity_umbrella_overlap", args, assign_to = "selection",
    data_symbols = .mp_umbrella_symbols(), keep = c("strategies", "missing_action", "tie_break", "overlap_metric"))
}

# ---- Primary-study diagnostics -------------------------------------------------------
#' @keywords internal
#' @noRd
.mp_primary_defaults <- function() list(effect_scale = "ratio", ci_level = 0.95, method = "REML",
  alpha = 0.05, expected_effect = "largest", reported_effect = NULL, min_egger = 10L, duplicate_action = "error")

#' @keywords internal
#' @noRd
.mp_primary_args <- function(data, mapping_args, settings = list()) {
  d <- .mp_primary_defaults()
  s <- utils::modifyList(d, settings[intersect(names(settings), names(d))])
  if (!identical(s$expected_effect, "reported")) s$reported_effect <- NULL
  s$min_egger <- as.integer(s$min_egger)
  c(list(data = data), mapping_args, s)
}

#' @keywords internal
#' @noRd
.mp_primary_code <- function(args) {
  code_args <- args; code_args$data <- quote(primary_data)
  paste(c(
    .mp_code_call("diagnose_umbrella_primary", code_args, assign_to = "primary_diag",
      data_symbols = .mp_umbrella_symbols("primary_data"), keep = c("effect_scale", "expected_effect")),
    "primary_diag$summary"
  ), collapse = "\n")
}

# ---- Shared ---------------------------------------------------------------------------
# A plain HTML table from a data frame (numbers rounded), for result surfaces.
#' @keywords internal
#' @noRd
.mp_html_table <- function(df, digits = 3L, max_rows = 500L) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  if (nrow(df) > max_rows) df <- utils::head(df, max_rows)
  fmt <- function(x) {
    if (is.numeric(x)) {
      whole <- all(is.na(x) | x == round(x))
      ifelse(is.na(x), "", if (whole) format(x, scientific = FALSE, trim = TRUE) else
        formatC(signif(x, digits), format = "g", digits = digits))
    }
    else if (is.logical(x)) ifelse(is.na(x), "", ifelse(x, "Yes", "No"))
    else ifelse(is.na(x), "", as.character(x))
  }
  cells <- lapply(df, fmt)
  shiny::div(class = "mp-table-scroll", shiny::tags$table(class = "mp-inspect-table",
    shiny::tags$thead(shiny::tags$tr(lapply(names(df), shiny::tags$th))),
    shiny::tags$tbody(lapply(seq_len(nrow(df)), function(i)
      shiny::tags$tr(lapply(names(df), function(col) shiny::tags$td(cells[[col]][i])))))))
}
