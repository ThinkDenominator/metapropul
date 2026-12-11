# Internal helpers for the D3 Data stage: data structures, readers, templates,
# mapping semantics and structural inspection. Pure functions (no Shiny) so
# that import, mapping and inspection can be unit-tested and compared with the
# legacy interface. Reached from inst/shiny/metapropul via
# getFromNamespace("...", "metapropul").

# ---- Data structures --------------------------------------------------------
#
# A "structure" is what the user chooses in Data > Map: the evidence unit and
# the arrangement of its columns. Each structure lists its roles. A role has
#   id        the control id and template header (matches the legacy schema)
#   label     the label shown to the user
#   arg       the engine argument the mapped column is passed to
#   kind      value kind used for structural checks:
#             count | positive | numeric | correlation | probability |
#             text | logical | any
#   required  TRUE for roles that must be mapped before analysis
#   note      one sentence shown on demand (the role's "i")
# The engine remains the arbiter of validity; these checks are structural.

.mp_role <- function(id, label, arg = id, kind = "numeric", required = TRUE, note = NULL) {
  list(id = id, label = label, arg = arg, kind = kind, required = required, note = note)
}

.mp_common_roles <- function() list(
  .mp_role("study", "Study label", "studylab", "text", FALSE,
    "Identifies each study in tables and forest plots. Needed for meta-regression and for matching risk-of-bias judgements."),
  .mp_role("subgroup", "Subgroup", "subgroup", "any", FALSE,
    "A categorical column for subgroup analysis. Never preselected: subgroup pooling must be an explicit choice."),
  .mp_role("order_by", "Row order", NULL, "any", FALSE,
    "Sorts the analysis dataset by this column (ascending) before fitting, for example by year for a chronological cumulative meta-analysis. The code records the sort.")
)

#' @keywords internal
#' @noRd
.mp_structures <- function(mode = c("meta", "umbrella")) {
  mode <- match.arg(mode)
  if (identical(mode, "meta")) {
    common <- .mp_common_roles()
    meta_structure <- function(id, type, format, label, roles, note) list(
      id = id, type = type, format = format, label = label,
      roles = c(roles, common), note = note, dataset = "analysis"
    )
    list(
      meta_structure("prop_counts", "Proportion", "raw", "Proportion \u2014 events and totals", list(
        .mp_role("event", "Events", "event", "count"),
        .mp_role("n", "Total sample", "n", "count")),
        "event and n must be whole numbers with 0 <= event <= n and n > 0. Boundary values 0/n and n/n are valid."),
      meta_structure("ratio_counts", "Ratio", "raw", "Ratio \u2014 2 \u00d7 2 counts", list(
        .mp_role("event_e", "Treatment events", "event.e", "count"),
        .mp_role("n_e", "Treatment total", "n.e", "count"),
        .mp_role("event_c", "Control events", "event.c", "count"),
        .mp_role("n_c", "Control total", "n.c", "count")),
        "Use treatment and control event counts. OR and RR can be calculated; HR cannot."),
      meta_structure("ratio_ci", "Ratio", "effect", "Ratio \u2014 ratio and 95% CI", list(
        .mp_role("effect", "Effect estimate", "effect", "positive"),
        .mp_role("lower", "Lower 95% CI", "lower", "positive"),
        .mp_role("upper", "Upper 95% CI", "upper", "positive")),
        "Enter OR, RR, or HR and its confidence limits on the ratio scale; every value must be positive."),
      meta_structure("ratio_log_se", "Ratio", "log_se", "Ratio \u2014 log ratio and SE", list(
        .mp_role("log_effect", "Log effect estimate", "effect", "numeric"),
        .mp_role("se", "Standard error of log effect", "se", "positive")),
        "Enter log(OR), log(RR), or log(HR) and its standard error\u2014not the ratio itself."),
      meta_structure("mean_raw", "Continuous", "raw", "Continuous \u2014 group summaries", list(
        .mp_role("mean_e", "Treatment mean", "mean.e", "numeric"),
        .mp_role("sd_e", "Treatment SD", "sd.e", "positive"),
        .mp_role("n_e", "Treatment total", "n.e", "count"),
        .mp_role("mean_c", "Control mean", "mean.c", "numeric"),
        .mp_role("sd_c", "Control SD", "sd.c", "positive"),
        .mp_role("n_c", "Control total", "n.c", "count")),
        "SDs and sample sizes must be positive; use one row per independent study comparison."),
      meta_structure("mean_ci", "Continuous", "effect", "Continuous \u2014 effect and 95% CI", list(
        .mp_role("effect", "Effect estimate", "effect", "numeric"),
        .mp_role("lower", "Lower 95% CI", "lower", "numeric"),
        .mp_role("upper", "Upper 95% CI", "upper", "numeric")),
        "Enter an MD or SMD and confidence limits on the same scale."),
      meta_structure("mean_se", "Continuous", "effect_se", "Continuous \u2014 effect and SE", list(
        .mp_role("effect", "Effect estimate", "effect", "numeric"),
        .mp_role("se", "Standard error", "se", "positive")),
        "Enter an MD or SMD and a strictly positive standard error."),
      meta_structure("generic_se", "Generic effect", "se", "Generic effect \u2014 effect and SE", list(
        .mp_role("effect", "Effect estimate", "effect", "numeric"),
        .mp_role("se", "Standard error", "se", "positive")),
        "Effects must be on the analysis scale. Choose Exponentiate when supplying log-ratio effects."),
      meta_structure("generic_variance", "Generic effect", "variance", "Generic effect \u2014 effect and variance", list(
        .mp_role("effect", "Effect estimate", "effect", "numeric"),
        .mp_role("variance", "Variance", "variance", "positive")),
        "Effects must be on the analysis scale. Choose Exponentiate when supplying log-ratio effects."),
      meta_structure("generic_ci", "Generic effect", "ci", "Generic effect \u2014 effect and 95% CI", list(
        .mp_role("effect", "Effect estimate", "effect", "numeric"),
        .mp_role("lower", "Lower 95% CI", "lower", "numeric"),
        .mp_role("upper", "Upper 95% CI", "upper", "numeric")),
        "Effects must be on the analysis scale. Choose Exponentiate when supplying log-ratio effects."),
      meta_structure("cor", "Correlation", "raw", "Correlation \u2014 r and sample size", list(
        .mp_role("cor", "Correlation", "cor", "correlation"),
        .mp_role("n", "Sample size", "n", "count")),
        "Correlations must be strictly between -1 and 1 and sample sizes must exceed 3."),
      meta_structure("rate", "Incidence rate", "raw", "Incidence rate \u2014 events and person-time", list(
        .mp_role("event", "Events", "event", "count"),
        .mp_role("person_time", "Person-time", "time", "positive")),
        paste("Events must be whole, non-negative counts and person-time must be positive.",
          "Zero-event studies are valid; the selected continuity-correction policy is reported with the model."))
    )
  } else {
    umbrella_structure <- function(id, dataset, label, roles, note) list(
      id = id, type = "Umbrella", format = dataset, label = label, roles = roles,
      note = note, dataset = dataset
    )
    list(
      umbrella_structure("umbrella_reviews", "reviews", "Review results \u2014 one row per reported meta-analysis", list(
        .mp_role("outcome", "Outcome", "outcome", "text"),
        .mp_role("review", "Review", "review", "text"),
        .mp_role("effect", "Reported effect", "effect", "numeric"),
        .mp_role("lower", "Lower 95% CI", "lower", "numeric"),
        .mp_role("upper", "Upper 95% CI", "upper", "numeric"),
        .mp_role("measure", "Effect measure", "measure", "text", FALSE),
        .mp_role("studies", "Number of studies", "studies", "count", FALSE),
        .mp_role("participants", "Participants", "participants", "count", FALSE),
        .mp_role("i2", "I-squared", "i2", "numeric", FALSE),
        .mp_role("p_value", "p-value", "p_value", "probability", FALSE),
        .mp_role("quality", "Review quality", "quality", "text", FALSE),
        .mp_role("certainty", "GRADE certainty", "certainty", "text", FALSE),
        # Added in M5 (optional, additive): umbrella_review() arguments the
        # legacy interface never exposed. They are the only route to the
        # prediction-interval criterion of Class I credibility and to the
        # "most recent" / "lowest risk of bias" review-selection strategies.
        .mp_role("pred_lower", "Prediction interval, lower", "pred_lower", "numeric", FALSE,
          "Lower limit of the reported prediction interval. Needed, with the upper limit, for the Class I credibility criterion."),
        .mp_role("pred_upper", "Prediction interval, upper", "pred_upper", "numeric", FALSE,
          "Upper limit of the reported prediction interval."),
        .mp_role("year", "Publication year", "year", "count", FALSE,
          "Year of the review. Enables the 'most recent' review-selection strategy."),
        .mp_role("risk_of_bias", "Review risk of bias", "risk_of_bias", "text", FALSE,
          "Reviewer-supplied risk-of-bias judgement for the review (low / some concerns / high). Enables the 'lowest risk of bias' selection strategy.")),
        "Required: outcome, review, effect, lower and upper. One row is one reported meta-analysis result; reviews are not pooled together."),
      umbrella_structure("umbrella_overlap", "overlap", "Review\u2013study membership \u2014 one row per review\u2013primary-study membership", list(
        .mp_role("review", "Review", "review", "text"),
        .mp_role("primary_study", "Primary study", "study", "text"),
        .mp_role("outcome", "Outcome", "outcome", "text", FALSE),
        .mp_role("included", "Included indicator", "included", "logical", FALSE)),
        "Long format: one row per review\u2013primary-study membership. Outcome and TRUE/FALSE inclusion columns are optional."),
      umbrella_structure("umbrella_primary", "primary", "Primary-study estimates \u2014 one row per study within each review", list(
        .mp_role("outcome", "Outcome", "outcome", "text"),
        .mp_role("review", "Source review", "review", "text"),
        .mp_role("primary_study", "Primary study", "study", "text"),
        .mp_role("effect", "Study effect", "effect", "numeric"),
        .mp_role("lower", "Lower 95% CI", "lower", "numeric"),
        .mp_role("upper", "Upper 95% CI", "upper", "numeric"),
        .mp_role("participants", "Participants", "participants", "count", FALSE)),
        "Required: outcome, source review, primary study, effect, lower and upper. Each source review needs at least two unique primary studies.")
    )
  }
}

#' @keywords internal
#' @noRd
.mp_structure <- function(id, mode = NULL) {
  modes <- if (is.null(mode)) c("meta", "umbrella") else mode
  for (m in modes) {
    structures <- .mp_structures(m)
    for (s in structures) if (identical(s$id, id)) return(s)
  }
  stop("Unknown data structure: ", id, call. = FALSE)
}

.mp_roles <- function(structure, required = NULL) {
  roles <- structure$roles
  if (!is.null(required)) roles <- Filter(function(r) identical(r$required, required), roles)
  roles
}

# ---- Bundled examples ---------------------------------------------------------
# Meta-analysis examples carry the specifications of the legacy interface.
# Umbrella-review examples (M5 follow-up) are the three bundled tables of the
# synthetic umbrella data set, one per upload of the umbrella Data stage; their
# mappings name every column of the table except `included`, which lists only
# included studies and must therefore stay unmapped (see ?umbrella_overlap).
#' @keywords internal
#' @noRd
.mp_examples <- function(mode = c("meta", "umbrella", "all")) {
  mode <- match.arg(mode)
  examples <- c(
    if (mode %in% c("meta", "all")) .mp_meta_examples(),
    if (mode %in% c("umbrella", "all")) .mp_umbrella_examples()
  )
  examples
}

#' @keywords internal
#' @noRd
.mp_umbrella_examples <- function() list(
  umbrella_reviews = list(
    label = "Example umbrella review \u2014 review results",
    dataset = "umbrella_reviews", structure = "umbrella_reviews",
    mapping = list(outcome = "outcome", review = "review", effect = "effect",
      lower = "lower", upper = "upper", measure = "measure", studies = "studies",
      participants = "participants", i2 = "i2", p_value = "p_value",
      quality = "quality", certainty = "certainty", pred_lower = "pred_lower",
      pred_upper = "pred_upper", year = "year", risk_of_bias = "risk_of_bias")
  ),
  umbrella_overlap = list(
    label = "Example umbrella review \u2014 review\u2013study membership",
    dataset = "umbrella_overlap", structure = "umbrella_overlap",
    mapping = list(review = "review", primary_study = "primary_study",
      outcome = "outcome", included = "")
  ),
  umbrella_primary = list(
    label = "Example umbrella review \u2014 primary-study estimates",
    dataset = "umbrella_primary", structure = "umbrella_primary",
    mapping = list(outcome = "outcome", review = "review", primary_study = "primary_study",
      effect = "effect", lower = "lower", upper = "upper", participants = "participants")
  )
)

#' @keywords internal
#' @noRd
.mp_meta_examples <- function() list(
  bcg_proportion = list(
    label = "BCG vaccine \u2014 proportion",
    dataset = "dat_bcg", structure = "prop_counts",
    mapping = list(event = "tpos", n = "npos", study = "author", subgroup = "")
  ),
  bcg_odds_ratio = list(
    label = "BCG vaccine \u2014 odds ratio",
    dataset = "dat_bcg", structure = "ratio_counts", derive_control_total = TRUE,
    mapping = list(event_e = "tpos", n_e = "npos", event_c = "cpos", n_c = "n_control",
      study = "author", subgroup = "")
  ),
  normand_mean_difference = list(
    label = "Normand 1999 \u2014 mean difference",
    dataset = "dat_normand1999", structure = "mean_raw",
    mapping = list(mean_e = "m1i", sd_e = "sd1i", n_e = "n1i",
      mean_c = "m2i", sd_c = "sd2i", n_c = "n2i", study = "study", subgroup = "")
  )
)

#' @keywords internal
#' @noRd
.mp_example_choices <- function(examples = .mp_examples()) {
  stats::setNames(names(examples), vapply(examples, `[[`, character(1), "label"))
}

.mp_load_example <- function(id, symbol = "my_data") {
  spec <- .mp_examples("all")[[id]]
  if (is.null(spec)) stop("Unknown example: ", id, call. = FALSE)
  env <- new.env(parent = emptyenv())
  utils::data(list = spec$dataset, package = "metapropul", envir = env)
  dat <- as.data.frame(env[[spec$dataset]], stringsAsFactors = FALSE)
  derived <- character()
  if (isTRUE(spec$derive_control_total)) {
    dat$n_control <- dat$cpos + dat$cneg
    derived <- "my_data$n_control <- my_data$cpos + my_data$cneg"
  }
  list(data = dat, spec = spec, derived = derived,
    code = .mp_code_import("example", dataset = spec$dataset, derived = derived, symbol = symbol))
}

# ---- Reader (same behaviour as the legacy interface) ------------------------
#' @keywords internal
#' @noRd
.mp_read_data <- function(path, name = basename(path), header = TRUE,
                          separator = ",", sheet = 1L) {
  extension <- tolower(tools::file_ext(name %||% ""))
  if (extension %in% c("xls", "xlsx")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Install the 'readxl' package to import Excel workbooks.", call. = FALSE)
    }
    return(as.data.frame(
      readxl::read_excel(path, sheet = sheet, col_names = isTRUE(header)),
      stringsAsFactors = FALSE, check.names = FALSE
    ))
  }
  if (!extension %in% c("csv", "txt", "tsv")) {
    stop("Upload a .csv, .xls, or .xlsx file.", call. = FALSE)
  }
  utils::read.table(path, header = isTRUE(header), sep = separator,
    quote = "\"", comment.char = "", check.names = FALSE,
    stringsAsFactors = FALSE)
}

# ---- Templates (same headers and example values as the legacy interface) ---
.mp_template_values <- function() list(
  study = c("Study 1", "Study 2"), subgroup = c("Group A", "Group B"),
  event = c(10, 15), event_e = c(10, 15), event_c = c(18, 20),
  n = c(100, 120), n_e = c(100, 120), n_c = c(100, 125),
  effect = c(0.80, 1.20), log_effect = c(-0.223, 0.182),
  lower = c(0.60, 0.90), upper = c(1.07, 1.60), se = c(0.10, 0.12),
  variance = c(0.01, 0.0144), mean_e = c(12.1, 10.8),
  sd_e = c(3.2, 2.9), mean_c = c(14.0, 12.2), sd_c = c(3.5, 3.1),
  cor = c(0.25, 0.40), person_time = c(1250, 1780)
)

#' @keywords internal
#' @noRd
.mp_template <- function(structure) {
  if (is.character(structure)) structure <- .mp_structure(structure)
  if (identical(structure$type, "Umbrella")) {
    return(switch(structure$dataset,
      reviews = data.frame(
        outcome = c("Mortality", "Mortality"), review = c("Review A", "Review B"),
        effect = c(0.80, 0.92), lower = c(0.68, 0.78), upper = c(0.94, 1.08),
        measure = c("RR", "RR"), studies = c(12, 8), participants = c(5400, 3200),
        i2 = c(42, 58), p_value = c(0.004, 0.23), year = c(2024, 2022),
        quality = c("High", "Moderate"), certainty = c("Moderate", "Low"),
        check.names = FALSE),
      overlap = data.frame(
        review = c("Review A", "Review A", "Review B", "Review B"),
        primary_study = c("Study 1", "Study 2", "Study 1", "Study 3"),
        outcome = rep("Mortality", 4), included = c(TRUE, TRUE, TRUE, TRUE)),
      primary = data.frame(
        outcome = rep("Mortality", 4), review = rep("Review A", 4),
        primary_study = paste("Study", 1:4), effect = c(0.75, 0.90, 0.82, 1.05),
        lower = c(0.58, 0.70, 0.64, 0.80), upper = c(0.97, 1.16, 1.05, 1.38),
        participants = c(900, 650, 720, 480))
    ))
  }
  # Legacy order: optional study and subgroup first, then the required roles.
  required <- vapply(.mp_roles(structure, TRUE), `[[`, character(1), "id")
  headers <- c("study", "subgroup", required)
  values <- .mp_template_values()
  columns <- stats::setNames(lapply(headers, function(h) values[[h]] %||% c(1, 2)), headers)
  as.data.frame(columns, check.names = FALSE)
}

# ---- Mapping semantics (same as the qualified legacy missing_mappings()) ----
#' @keywords internal
#' @noRd
.mp_missing_mappings <- function(input, ids) {
  unmapped <- vapply(names(ids), function(id) {
    value <- input[[id]]
    is.null(value) || !nzchar(value)
  }, logical(1))
  unname(ids[unmapped])
}

#' @keywords internal
#' @noRd
.mp_mapping_error <- function(labels) {
  if (!length(labels)) return(NULL)
  simpleError(paste0("Choose a column for: ", paste(labels, collapse = ", "), "."))
}

# Required role ids -> labels for a structure, in the form missing_mappings() takes.
.mp_required_ids <- function(structure) {
  roles <- .mp_roles(structure, TRUE)
  stats::setNames(vapply(roles, `[[`, character(1), "label"),
    vapply(roles, `[[`, character(1), "id"))
}

# Keep only mapping entries that are roles of `structure` and columns of `data`.
#' @keywords internal
#' @noRd
.mp_reconcile_mapping <- function(mapping, structure, columns) {
  role_ids <- vapply(structure$roles, `[[`, character(1), "id")
  mapping <- mapping %||% list()
  out <- stats::setNames(vector("list", length(role_ids)), role_ids)
  for (id in role_ids) {
    value <- mapping[[id]]
    out[[id]] <- if (!is.null(value) && nzchar(value) && value %in% columns) value else ""
  }
  out
}

# Engine arguments implied by a mapping: the same names the legacy
# analysis_call() passes (event.e, n.e, ..., studylab, subgroup). Empty
# optional roles are dropped; `order_by` is a data-stage role and is not an
# engine argument.
#' @keywords internal
#' @noRd
.mp_mapping_args <- function(mapping, structure) {
  args <- list()
  for (role in structure$roles) {
    if (is.null(role$arg)) next
    value <- mapping[[role$id]]
    if (is.null(value) || !nzchar(value)) next
    args[[role$arg]] <- value
  }
  args
}

# Apply the data-stage transformations (currently only an optional ascending
# row order) and return the data plus the code that reproduces it.
#' @keywords internal
#' @noRd
.mp_prepare_data <- function(data, mapping, symbol = "my_data") {
  order_by <- mapping[["order_by"]]
  if (is.null(order_by) || !nzchar(order_by) || !order_by %in% names(data)) {
    return(list(data = data, code = character()))
  }
  list(
    data = data[order(data[[order_by]]), , drop = FALSE],
    code = sprintf("%s <- %s[order(%s[[\"%s\"]]), ]", symbol, symbol, symbol, order_by)
  )
}

# ---- Structural inspection --------------------------------------------------
# Objective facts about the data and the mapping. No statistical judgement:
# the output says what is present, missing, duplicated or structurally
# incompatible with a role; it never says the evidence is good or bad.

.mp_detected_type <- function(x) {
  if (is.logical(x)) return("logical")
  if (is.numeric(x)) return(if (all(is.na(x) | x == round(x))) "integer" else "numeric")
  if (inherits(x, c("Date", "POSIXt"))) return("date")
  if (is.factor(x)) return("category")
  "text"
}

.mp_incompatible <- function(x, kind) {
  if (identical(kind, "any") || identical(kind, "text")) return(0L)
  present <- !is.na(x)
  if (identical(kind, "logical")) {
    ok <- is.logical(x) | (is.character(x) & toupper(x) %in% c("TRUE", "FALSE")) |
      (is.numeric(x) & x %in% c(0, 1))
    return(sum(present & !ok))
  }
  if (!is.numeric(x)) {
    numeric <- suppressWarnings(as.numeric(as.character(x)))
    return(sum(present & is.na(numeric)) + .mp_incompatible(numeric, kind))
  }
  bad <- switch(kind,
    count = x < 0 | x != round(x),
    positive = x <= 0,
    correlation = x <= -1 | x >= 1,
    probability = x < 0 | x > 1,
    numeric = !is.finite(x),
    rep(FALSE, length(x))
  )
  sum(present & bad)
}

#' @keywords internal
#' @noRd
.mp_inspect <- function(data, mapping, structure) {
  mapping <- .mp_reconcile_mapping(mapping, structure, names(data))
  roles <- structure$roles
  rows <- lapply(roles, function(role) {
    column <- mapping[[role$id]]
    mapped <- nzchar(column)
    x <- if (mapped) data[[column]] else NULL
    data.frame(
      role = role$label, required = role$required, column = if (mapped) column else NA_character_,
      type = if (mapped) .mp_detected_type(x) else NA_character_,
      missing = if (mapped) sum(is.na(x)) else NA_integer_,
      incompatible = if (mapped) .mp_incompatible(x, role$kind) else NA_integer_,
      stringsAsFactors = FALSE
    )
  })
  table <- do.call(rbind, rows)
  required_ids <- .mp_required_ids(structure)
  unmapped <- .mp_missing_mappings(mapping, required_ids)

  checks <- character()
  study_column <- mapping[["study"]] %||% mapping[["primary_study"]] %||% ""
  duplicates <- 0L
  if (nzchar(study_column)) {
    labels <- data[[study_column]]
    duplicates <- sum(duplicated(labels[!is.na(labels)]))
    if (duplicates > 0L) checks <- c(checks, sprintf(
      "%d duplicate %s value%s.", duplicates, mapping_label(structure, if (nzchar(mapping[["study"]] %||% "")) "study" else "primary_study"),
      if (duplicates == 1L) "" else "s"))
  }
  pair <- function(lo, hi, text) {
    a <- mapping[[lo]]; b <- mapping[[hi]]
    if (nzchar(a %||% "") && nzchar(b %||% "") && is.numeric(data[[a]]) && is.numeric(data[[b]])) {
      n_bad <- sum(data[[a]] > data[[b]], na.rm = TRUE)
      if (n_bad > 0L) checks <<- c(checks, sprintf("%d row%s where %s.", n_bad, if (n_bad == 1L) "" else "s", text))
    }
  }
  pair("event", "n", "events exceed the total")
  pair("event_e", "n_e", "treatment events exceed the treatment total")
  pair("event_c", "n_c", "control events exceed the control total")
  pair("lower", "upper", "the lower limit exceeds the upper limit")
  pair("lower", "effect", "the lower limit exceeds the effect")
  pair("effect", "upper", "the effect exceeds the upper limit")
  # Counts must be non-negative and totals positive; a blank label is a row
  # the engine cannot name; a total column called "...neg..." is usually a
  # count of non-events rather than a total.
  count_of <- function(id, test, text) {
    a <- mapping[[id]]
    if (nzchar(a %||% "") && is.numeric(data[[a]])) {
      n_bad <- sum(test(data[[a]]), na.rm = TRUE)
      if (n_bad > 0L) checks <<- c(checks, sprintf("%d row%s where %s.", n_bad, if (n_bad == 1L) "" else "s", text))
    }
  }
  for (id in c("event", "event_e", "event_c")) count_of(id, function(x) x < 0, paste(mapping_label(structure, id), "is negative"))
  for (id in c("n", "n_e", "n_c", "time")) count_of(id, function(x) x <= 0, paste(mapping_label(structure, id), "is zero or negative"))
  for (id in c("se", "sd_e", "sd_c")) count_of(id, function(x) x <= 0, paste(mapping_label(structure, id), "is zero or negative"))
  if (nzchar(study_column)) {
    blank <- sum(is.na(data[[study_column]]) | !nzchar(trimws(as.character(data[[study_column]]))))
    if (blank > 0L) checks <- c(checks, sprintf("%d row%s with a blank study label.", blank, if (blank == 1L) "" else "s"))
  }
  for (id in c("n", "n_e", "n_c")) {
    a <- mapping[[id]]
    if (nzchar(a %||% "") && grepl("neg|non|fail", tolower(a))) checks <- c(checks, sprintf(
      "'%s' is mapped as %s but its name suggests a count of non-events; if so, the total is events + non-events (add it as a derived column).",
      a, mapping_label(structure, id)))
  }

  list(
    rows = nrow(data), columns = ncol(data), table = table,
    unmapped = unmapped, duplicates = duplicates, checks = checks,
    missing_required = sum(table$missing[table$required & !is.na(table$missing)]),
    incompatible_required = sum(table$incompatible[table$required & !is.na(table$incompatible)]),
    ready = length(unmapped) == 0L
  )
}

mapping_label <- function(structure, id) {
  for (role in structure$roles) if (identical(role$id, id)) return(role$label)
  id
}
