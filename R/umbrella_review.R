#' Construct an umbrella-review evidence object
#'
#' Organises results reported by systematic reviews and meta-analyses without
#' pooling them. Each input row remains a separate research synthesis.
#'
#' @param data A data frame with one row per reported meta-analysis result.
#' @param outcome,review Column names identifying the outcome and review.
#' @param effect,lower,upper Columns containing the reported estimate and CI.
#' @param measure Optional column identifying the reported effect measure, such
#'   as `"OR"`, `"RR"`, or `"MD"`.
#' @param studies,participants,i2,p_value,pred_lower,pred_upper,year Optional
#'   columns containing reported review characteristics and statistics.
#' @param quality,risk_of_bias,certainty Optional columns containing AMSTAR 2,
#'   ROBIS, or GRADE results supplied by reviewers.
#' @param effect_scale `"ratio"` or `"identity"`.
#' @param duplicate_action Handling of repeated outcome--review records:
#'   `"warn"`, `"error"`, or `"allow"`.
#'
#' @return An `umbrella_review` object containing standardised review-level
#'   results and metadata. No new pooled estimate is calculated.
#' @section CSV and Excel columns:
#' Use one row per reported meta-analysis result. Outcome, review, effect,
#' lower-limit, and upper-limit columns are required. Effect limits must be
#' ordered, have non-zero width, and ratio-scale values must be positive.
#' Study and participant counts must be whole numbers; study counts must be
#' positive. Reported prediction intervals require both limits. All other
#' mapped review characteristics are optional.
#' @template column-names
#' @export
umbrella_review <- function(data, outcome, review, effect, lower, upper,
                            studies = NULL, participants = NULL, i2 = NULL,
                            p_value = NULL, pred_lower = NULL, pred_upper = NULL,
                            year = NULL, quality = NULL, risk_of_bias = NULL,
                            certainty = NULL, measure = NULL,
                            effect_scale = c("ratio", "identity"),
                            duplicate_action = c("warn", "error", "allow")) {
  # Column arguments may be given unquoted (tpos) or as strings ("tpos").
  .env <- parent.frame()
  outcome <- .col_name(substitute(outcome), data, .env, "outcome")
  review <- .col_name(substitute(review), data, .env, "review")
  effect <- .col_name(substitute(effect), data, .env, "effect")
  lower <- .col_name(substitute(lower), data, .env, "lower")
  upper <- .col_name(substitute(upper), data, .env, "upper")
  studies <- .col_name(substitute(studies), data, .env, "studies")
  participants <- .col_name(substitute(participants), data, .env, "participants")
  i2 <- .col_name(substitute(i2), data, .env, "i2")
  p_value <- .col_name(substitute(p_value), data, .env, "p_value")
  pred_lower <- .col_name(substitute(pred_lower), data, .env, "pred_lower")
  pred_upper <- .col_name(substitute(pred_upper), data, .env, "pred_upper")
  year <- .col_name(substitute(year), data, .env, "year")
  quality <- .col_name(substitute(quality), data, .env, "quality")
  risk_of_bias <- .col_name(substitute(risk_of_bias), data, .env, "risk_of_bias")
  certainty <- .col_name(substitute(certainty), data, .env, "certainty")
  measure <- .col_name(substitute(measure), data, .env, "measure")
  if (!inherits(data, "data.frame")) stop("'data' must be a data frame.", call. = FALSE)
  if (nrow(data) < 1L) stop("'data' must contain at least one reported meta-analysis.", call. = FALSE)
  effect_scale <- match.arg(effect_scale)
  duplicate_action <- match.arg(duplicate_action)
  mapping <- list(outcome = outcome, review = review, effect = effect,
    lower = lower, upper = upper, measure = measure, studies = studies, participants = participants,
    i2 = i2, p_value = p_value, pred_lower = pred_lower,
    pred_upper = pred_upper, year = year, quality = quality,
    risk_of_bias = risk_of_bias, certainty = certainty)
  columns <- unlist(mapping, use.names = FALSE)
  columns <- columns[!is.na(columns) & nzchar(columns)]
  missing_columns <- setdiff(columns, names(data))
  if (length(missing_columns)) stop("Column(s) not found: ",
    paste(missing_columns, collapse = ", "), call. = FALSE)
  for (column in c(effect, lower, upper)) {
    if (!is.numeric(data[[column]])) stop(sprintf("Column '%s' must be numeric.", column), call. = FALSE)
  }
  invalid <- !is.finite(data[[effect]]) | !is.finite(data[[lower]]) |
    !is.finite(data[[upper]]) | data[[lower]] >= data[[upper]] |
    data[[lower]] > data[[effect]] | data[[effect]] > data[[upper]]
  if (effect_scale == "ratio") invalid <- invalid | data[[lower]] <= 0 |
    data[[effect]] <= 0 | data[[upper]] <= 0
  if (any(invalid)) stop("Reported effects must have finite ordered limits; ratio estimates must be positive.", call. = FALSE)
  outcome_value <- as.character(data[[outcome]])
  review_value <- as.character(data[[review]])
  if (anyNA(outcome_value) || anyNA(review_value) ||
      any(!nzchar(outcome_value)) || any(!nzchar(review_value))) {
    stop("Outcome and review identifiers cannot be missing or empty.", call. = FALSE)
  }
  duplicate_key <- duplicated(paste(outcome_value, review_value, sep = "\r")) |
    duplicated(paste(outcome_value, review_value, sep = "\r"), fromLast = TRUE)
  if (any(duplicate_key) && duplicate_action == "error") {
    stop("Repeated outcome--review records were found.", call. = FALSE)
  }
  if (any(duplicate_key) && duplicate_action == "warn") {
    warning("Repeated outcome--review records were retained; verify that they represent distinct analyses.",
      call. = FALSE)
  }
  optional <- function(name, default = NA) {
    column <- mapping[[name]]
    if (is.null(column)) rep(default, nrow(data)) else data[[column]]
  }
  # Reported p-values are often text ("<0.001", "p = 0.03", "NS"); parse the
  # numeric part and record the bound so the audit shows what was assumed.
  p_reported <- optional("p_value", NA_real_)
  p_parsed <- .parse_reported_p(p_reported)
  if (!is.null(p_parsed$note)) .msg(p_parsed$note)
  null <- if (effect_scale == "ratio") 1 else 0
  conclusion <- ifelse(data[[upper]] < null, "CI below null",
    ifelse(data[[lower]] > null, "CI above null", "CI includes null"))
  results <- tibble::tibble(
    Outcome = outcome_value, Review = review_value,
    Measure = as.character(optional("measure", NA_character_)),
    Estimate = data[[effect]], lower = data[[lower]], upper = data[[upper]],
    Studies = optional("studies", NA_integer_),
    Participants = optional("participants", NA_real_), I2 = optional("i2", NA_real_),
    p.value = p_parsed$value, pred.lower = optional("pred_lower", NA_real_),
    pred.upper = optional("pred_upper", NA_real_), Year = optional("year", NA_integer_),
    Quality = as.character(optional("quality", NA_character_)),
    RiskOfBias = as.character(optional("risk_of_bias", NA_character_)),
    Certainty = as.character(optional("certainty", NA_character_)),
    Conclusion = conclusion, SourceRow = seq_len(nrow(data))
  )
  numeric_fields <- c("Studies", "Participants", "I2", "p.value", "pred.lower", "pred.upper", "Year")
  for (field in numeric_fields) {
    if (!is.numeric(results[[field]])) stop(sprintf("Mapped field '%s' must be numeric.", field), call. = FALSE)
    if (any(!is.na(results[[field]]) & !is.finite(results[[field]]))) {
      stop(sprintf("Mapped field '%s' must be finite or missing.", field), call. = FALSE)
    }
  }
  if (any(results$Studies < 1 | results$Studies != floor(results$Studies), na.rm = TRUE) ||
      any(results$Participants < 0 | results$Participants != floor(results$Participants), na.rm = TRUE)) {
    stop("Study counts must be positive whole numbers and participant counts must be non-negative whole numbers.", call. = FALSE)
  }
  if (any(results$I2 < 0 | results$I2 > 100, na.rm = TRUE)) {
    stop("I-squared values must lie between 0 and 100.", call. = FALSE)
  }
  if (any(!is.na(results$I2)) && all(results$I2[!is.na(results$I2)] <= 1)) {
    warning("Every mapped I-squared value is at most 1; the column is used as a percentage (0-100). If the values are proportions, multiply them by 100 before mapping.", call. = FALSE)
  }
  if (any(results$p.value < 0 | results$p.value > 1, na.rm = TRUE)) {
    stop("Reported p-values must lie between 0 and 1.", call. = FALSE)
  }
  one_prediction_limit <- xor(is.na(results$pred.lower), is.na(results$pred.upper))
  if (any(one_prediction_limit)) {
    stop("Prediction intervals require both lower and upper limits.", call. = FALSE)
  }
  complete_prediction <- !is.na(results$pred.lower) & !is.na(results$pred.upper)
  invalid_prediction <- complete_prediction & results$pred.lower >= results$pred.upper
  if (effect_scale == "ratio") {
    invalid_prediction <- invalid_prediction | (complete_prediction &
      (results$pred.lower <= 0 | results$pred.upper <= 0))
  }
  if (any(invalid_prediction)) {
    stop("Prediction intervals must have finite ordered limits and ratio-scale limits must be positive.", call. = FALSE)
  }
  known_measures <- unique(stats::na.omit(results$Measure))
  if (length(known_measures) > 0L) {
    incompatible <- if (effect_scale == "ratio")
      !toupper(known_measures) %in% c("OR", "RR", "HR", "IRR", "ROM") else
      toupper(known_measures) %in% c("OR", "RR", "HR", "IRR", "ROM")
    if (any(incompatible)) {
      stop("The supplied effect measure is incompatible with 'effect_scale'.",
        call. = FALSE)
    }
  }
  structure(list(results = results, data = data, mapping = mapping,
    settings = list(effect_scale = effect_scale, null = null,
      duplicate_action = duplicate_action),
    summary = list(reviews = length(unique(review_value)),
      outcomes = length(unique(outcome_value)),
      outcomes_with_multiple_reviews = sum(table(outcome_value) > 1L))),
    class = "umbrella_review")
}

#' Quantify primary-study overlap across reviews
#'
#' Calculates the corrected covered area (CCA), pairwise overlap, and citation
#' matrix from long-format review--primary-study membership data.
#'
#' @param data A data frame with one row per review--study membership.
#' @param review,study Columns identifying reviews and primary studies.
#' @param outcome Optional outcome column for outcome-specific CCA.
#' @param included Optional column containing inclusion indicators. Use
#'   `TRUE`/`1` for an included primary study, `FALSE`/`0` when the study was
#'   eligible but not included, and `NA` for structural missingness (for
#'   example, when a study was not eligible for a review). When omitted, every
#'   row is treated as an included review--study membership.
#' @return An `umbrella_overlap` object with CCA summaries, pairwise measures,
#'   and outcome-specific logical citation matrices in `matrices`. The
#'   convenience element `matrix` is populated only when there is one outcome;
#'   it is `NULL` for multi-outcome input to prevent accidental mixing of
#'   outcome-specific memberships.
#' @section CSV and Excel columns:
#' Use long format with one row per review--primary-study membership. Review
#' and study identifiers are required. Outcome and an inclusion indicator are
#' optional; inclusion values may only be `TRUE`/`FALSE`, `1`/`0`, or `NA`.
#' @template column-names
#' @export
study_overlap <- function(data, review, study, outcome = NULL, included = NULL) {
  # Column arguments may be given unquoted (tpos) or as strings ("tpos").
  .env <- parent.frame()
  review <- .col_name(substitute(review), data, .env, "review")
  study <- .col_name(substitute(study), data, .env, "study")
  outcome <- .col_name(substitute(outcome), data, .env, "outcome")
  included <- .col_name(substitute(included), data, .env, "included")
  if (!inherits(data, "data.frame")) stop("'data' must be a data frame.", call. = FALSE)
  columns <- Filter(Negate(is.null), c(review, study, outcome, included))
  missing_columns <- setdiff(columns, names(data))
  if (length(missing_columns)) stop("Column(s) not found: ", paste(missing_columns, collapse = ", "), call. = FALSE)
  clean <- unique(data[, columns, drop = FALSE])
  review_value <- trimws(as.character(clean[[review]]))
  study_value <- trimws(as.character(clean[[study]]))
  if (anyNA(review_value) || anyNA(study_value) || any(!nzchar(review_value)) ||
      any(!nzchar(study_value))) {
    stop("Review and study identifiers cannot be missing or empty.", call. = FALSE)
  }
  clean[[review]] <- review_value
  clean[[study]] <- study_value
  clean <- unique(clean)
  if (!is.null(included)) {
    indicator <- clean[[included]]
    if (is.character(indicator) || is.factor(indicator)) {
      key <- tolower(trimws(as.character(indicator)))
      mapped <- ifelse(key %in% c("yes", "y", "true", "t", "1", "included"), TRUE,
        ifelse(key %in% c("no", "n", "false", "f", "0", "excluded", "not included"), FALSE, NA))
      unknown <- !is.na(indicator) & nzchar(key) & is.na(mapped)
      if (any(unknown)) stop(sprintf("'included' must contain TRUE/FALSE, 1/0, yes/no, or NA; found: %s.",
        paste(unique(indicator[unknown]), collapse = ", ")), call. = FALSE)
      indicator <- mapped
    }
    valid <- is.na(indicator) | indicator %in% c(TRUE, FALSE, 1, 0)
    if (!all(valid)) stop("'included' must contain only TRUE/FALSE, 1/0, yes/no, or NA.", call. = FALSE)
    clean$.included <- as.logical(indicator)
    if (all(clean$.included, na.rm = TRUE) && !anyNA(clean$.included)) {
      warning("Every row of 'included' is TRUE: review-study pairs absent from the data are then treated as structurally missing and the corrected covered area can reach 100%. Map an inclusion indicator only when the data list every eligible pair (FALSE for eligible but not included); otherwise leave it unmapped.", call. = FALSE)
    }
    key_columns <- Filter(Negate(is.null), c(review, study, outcome))
    duplicate_keys <- duplicated(clean[key_columns]) |
      duplicated(clean[key_columns], fromLast = TRUE)
    if (any(duplicate_keys)) {
      stop("Each review--study--outcome cell must have one inclusion value.", call. = FALSE)
    }
  } else {
    clean$.included <- TRUE
  }
  clean$.group <- if (is.null(outcome)) "Overall" else trimws(as.character(clean[[outcome]]))
  if (anyNA(clean$.group) || any(!nzchar(clean$.group))) {
    stop("Outcome identifiers cannot be missing or empty.", call. = FALSE)
  }
  interpret <- function(x) ifelse(is.na(x), NA_character_, ifelse(x <= 0.05, "Slight",
    ifelse(x <= 0.10, "Moderate", ifelse(x <= 0.15, "High", "Very high"))))
  make_matrix <- function(d) {
    studies <- sort(unique(as.character(d[[study]])))
    reviews <- sort(unique(as.character(d[[review]])))
    out <- matrix(if (is.null(included)) FALSE else NA,
      nrow = length(studies), ncol = length(reviews),
      dimnames = list(studies, reviews))
    out[cbind(match(as.character(d[[study]]), studies),
      match(as.character(d[[review]]), reviews))] <- d$.included
    out
  }
  cca_from_matrix <- function(mat) {
    included_cells <- !is.na(mat) & mat
    active_rows <- rowSums(included_cells) > 0L
    active_cols <- colSums(included_cells) > 0L
    mat <- mat[active_rows, active_cols, drop = FALSE]
    N <- sum(!is.na(mat) & mat)
    r <- nrow(mat)
    c <- ncol(mat)
    structural <- sum(is.na(mat))
    denominator <- r * c - r - structural
    cca <- if (c > 1L && r > 1L && denominator > 0L)
      (N - r) / denominator else NA_real_
    list(N = N, r = r, c = c, structural = structural, CCA = cca, matrix = mat)
  }
  group_matrices <- lapply(split(clean, clean$.group), make_matrix)
  overall <- dplyr::bind_rows(lapply(names(group_matrices), function(label) {
    values <- cca_from_matrix(group_matrices[[label]])
    cca <- values$CCA
    tibble::tibble(Outcome = label, Occurrences = values$N,
      UniqueStudies = values$r, Reviews = values$c,
      StructuralMissing = values$structural, CCA = cca,
      CCA.percent = 100 * cca, Interpretation = interpret(cca))
  }))
  pairs <- list()
  for (label in names(group_matrices)) {
    mat <- group_matrices[[label]]
    ids <- colnames(mat)
    if (length(ids) < 2L) next
    for (pair in utils::combn(ids, 2, simplify = FALSE)) {
      pair_values <- cca_from_matrix(mat[, pair, drop = FALSE])
      pair_mat <- pair_values$matrix
      pair_included <- !is.na(pair_mat) & pair_mat
      shared <- if (nrow(pair_mat)) sum(rowSums(pair_included) == 2L) else 0L
      union_n <- pair_values$r
      occurrences <- pair_values$N
      pair_cca <- pair_values$CCA
      sizes <- if (ncol(pair_mat)) colSums(pair_included) else c(0L, 0L)
      pairs[[length(pairs) + 1L]] <- tibble::tibble(Outcome = label,
        Review1 = pair[1], Review2 = pair[2], Shared = shared, Union = union_n,
        Occurrences = occurrences, Reviews = 2L,
        StructuralMissing = pair_values$structural,
        Jaccard = if (union_n > 0L) shared / union_n else NA_real_, CCA = pair_cca,
        CCA.percent = 100 * pair_cca,
        Overlap.minimum = if (length(sizes) && min(sizes) > 0L)
          shared / min(sizes) else NA_real_)
    }
  }
  pairwise <- if (length(pairs)) dplyr::bind_rows(pairs) else tibble::tibble(
    Outcome = character(), Review1 = character(), Review2 = character(), Shared = integer(),
    Union = integer(), Occurrences = integer(), Reviews = integer(),
    StructuralMissing = integer(),
    Jaccard = numeric(), CCA = numeric(), CCA.percent = numeric(),
    Overlap.minimum = numeric())
  matrices <- group_matrices
  matrix <- if (length(matrices) == 1L) matrices[[1L]] else NULL
  structure(list(overall = overall, pairwise = pairwise, matrix = matrix,
    matrices = matrices,
    data = clean, mapping = list(review = review, study = study,
      outcome = outcome, included = included)),
    class = "umbrella_overlap")
}

#' @export
print.umbrella_review <- function(x, ...) {
  cat("\nUmbrella review\n---------------\n")
  cat("Systematic reviews/meta-analyses:", x$summary$reviews, "\n")
  cat("Outcomes:", x$summary$outcomes, "\n")
  cat("Outcomes represented by multiple reviews:",
    x$summary$outcomes_with_multiple_reviews, "\n")
  cat("Effect scale:", x$settings$effect_scale, "\n")
  # One line per reported result, as recorded: nothing is pooled across reviews.
  r <- x$results
  if (is.data.frame(r) && nrow(r)) {
    cat("\nReported results (as published; not pooled)\n")
    shown <- data.frame(
      Outcome = r$Outcome,
      Review = r$Review,
      `Estimate [95% CI]` = sprintf("%.2f [%.2f; %.2f]", r$Estimate, r$lower, r$upper),
      k = ifelse(is.na(r$Studies), "", as.character(r$Studies)),
      `I2 (%)` = ifelse(is.na(r$I2), "", sprintf("%.0f", r$I2)),
      `p` = ifelse(is.na(r$p.value), "", ifelse(r$p.value < 0.001, "< 0.001", sprintf("%.3f", r$p.value))),
      check.names = FALSE, stringsAsFactors = FALSE)
    if ("Measure" %in% names(r) && any(!is.na(r$Measure))) shown$Measure <- ifelse(is.na(r$Measure), "", r$Measure)
    print(shown, row.names = FALSE, right = FALSE)
  }
  invisible(x)
}


# Parse reported p-values that may arrive as text. Returns the numeric values
# and a note describing any bounds that were taken at face value.
.parse_reported_p <- function(x) {
  if (is.numeric(x) || all(is.na(x))) return(list(value = as.numeric(x), note = NULL))
  raw <- trimws(as.character(x))
  value <- suppressWarnings(as.numeric(raw))
  bounded <- is.na(value) & !is.na(raw) & nzchar(raw)
  cleaned <- tolower(gsub("^\\s*p\\s*[=:]?\\s*", "", raw[bounded]))
  less <- grepl("^(<|\\u2264|<=)", cleaned)
  numeric_part <- suppressWarnings(as.numeric(gsub("^(<=|>=|<|>|\\u2264|\\u2265)\\s*", "", cleaned)))
  value[bounded] <- numeric_part
  still_bad <- bounded & is.na(value)
  if (any(still_bad)) {
    stop(sprintf("Reported p-value(s) could not be read as numbers: %s. Use numbers (for example 0.001 for '<0.001').",
      paste(unique(raw[still_bad]), collapse = ", ")), call. = FALSE)
  }
  n_bound <- sum(less)
  note <- if (any(bounded)) sprintf("%d reported p-value(s) were given as text and read as numbers%s.", sum(bounded),
    if (n_bound) sprintf("; %d of them were bounds (e.g. '%s') and were taken as the bound itself, which is conservative for '<'",
      n_bound, raw[bounded][less][1]) else "") else NULL
  list(value = value, note = note)
}
