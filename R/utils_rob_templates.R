#' @keywords internal
.rob_templates <- list(
  ROB2 = list(
    tool = "ROB2",
    domains = c(
      "Randomization process",
      "Deviations from intended interventions",
      "Missing outcome data",
      "Measurement of the outcome",
      "Selection of the reported result",
      "Overall"
    ),
    levels = c("Low", "Some concerns", "High"),
    colours = c(
      "Low" = "#02C100",
      "Some concerns" = "#E2DF07",
      "High" = "#BF0000"
    ),
    has_overall = TRUE
  ),
  ROBINS_I = list(
    tool = "ROBINS-I",
    domains = c(
      "Confounding",
      "Selection of participants",
      "Classification of interventions",
      "Deviations from intended interventions",
      "Missing data",
      "Measurement of outcomes",
      "Selection of reported result",
      "Overall"
    ),
    levels = c(
      "Low",
      "Moderate",
      "Serious",
      "Critical",
      "No information"
    ),
    colours = c(
      "Low" = "#02C100",
      "Moderate" = "#E2DF07",
      "Serious" = "#E67E22",
      "Critical" = "#BF0000",
      "No information" = "#BDBDBD"
    ),
    has_overall = TRUE
  ),
  QUADAS2 = list(
    tool = "QUADAS-2",
    domains = c(
      "Patient selection",
      "Index test",
      "Reference standard",
      "Flow and timing",
      "Applicability: patient selection",
      "Applicability: index test",
      "Applicability: reference standard"
    ),
    levels = c("Low", "High", "Unclear"),
    colours = c(
      "Low" = "#02C100",
      "High" = "#BF0000",
      "Unclear" = "#BDBDBD"
    ),
    has_overall = FALSE
  ),
  QUIPS = list(
    tool = "QUIPS",
    domains = c(
      "Study participation",
      "Study attrition",
      "Prognostic factor measurement",
      "Outcome measurement",
      "Study confounding",
      "Statistical analysis and reporting",
      "Overall"
    ),
    levels = c("Low", "Moderate", "High"),
    colours = c(
      "Low" = "#02C100",
      "Moderate" = "#E2DF07",
      "High" = "#BF0000"
    ),
    has_overall = TRUE
  ),
  ROBIS = list(
    tool = "ROBIS",
    domains = c(
      "Study eligibility criteria",
      "Identification and selection of studies",
      "Data collection and study appraisal",
      "Synthesis and findings",
      "Overall"
    ),
    levels = c("Low", "High", "Unclear"),
    colours = c(
      "Low" = "#02C100",
      "High" = "#BF0000",
      "Unclear" = "#BDBDBD"
    ),
    has_overall = TRUE
  ),
  AMSTAR2 = list(
    tool = "AMSTAR-2",
    domains = NULL,
    levels = c("High", "Moderate", "Low", "Critically low"),
    colours = c(
      "High" = "#02C100",
      "Moderate" = "#E2DF07",
      "Low" = "#E67E22",
      "Critically low" = "#BF0000"
    ),
    has_overall = TRUE
  ),
  NOS = list(
    tool = "NOS",
    domains = NULL,
    levels = c("Good", "Fair", "Poor"),
    colours = c(
      "Good" = "#02C100",
      "Fair" = "#E2DF07",
      "Poor" = "#BF0000"
    ),
    has_overall = TRUE
  ),
  NOS_COHORT = list(
    tool = "Newcastle-Ottawa Scale: cohort",
    family = "NOS", design = "Cohort", version = "Original scale",
    source = "https://ohri.ca/en/who-we-are/core-facilities-and-platforms/ottawa-methods-centre/newcastle-ottawa-scale",
    domains = c(paste0("Selection ", 1:4), paste0("Comparability ", 1:2),
      paste0("Outcome ", 1:3)),
    levels = c("Star", "No star"),
    colours = c("Star" = "#159947", "No star" = "#D9D9D9"),
    has_overall = FALSE, scoring = "Sum of awarded stars (maximum 9)."
  ),
  NOS_CASE_CONTROL = list(
    tool = "Newcastle-Ottawa Scale: case-control",
    family = "NOS", design = "Case-control", version = "Original scale",
    source = "https://ohri.ca/en/who-we-are/core-facilities-and-platforms/ottawa-methods-centre/newcastle-ottawa-scale",
    domains = c(paste0("Selection ", 1:4), paste0("Comparability ", 1:2),
      paste0("Exposure ", 1:3)),
    levels = c("Star", "No star"),
    colours = c("Star" = "#159947", "No star" = "#D9D9D9"),
    has_overall = FALSE, scoring = "Sum of awarded stars (maximum 9)."
  ),
  JBI_COHORT = list(
    tool = "JBI cohort checklist", family = "JBI", design = "Cohort",
    version = "Current checklist; accessed 2026",
    source = "https://jbi.global/critical-appraisal-tools",
    domains = paste0("Q", 1:11), levels = c("Yes", "No", "Unclear", "Not applicable"),
    colours = c("Yes" = "#159947", "No" = "#C62828", "Unclear" = "#F2B134",
      "Not applicable" = "#BDBDBD"), has_overall = FALSE,
    scoring = "No package-defined overall score or cut-off."
  ),
  JBI_CASE_CONTROL = list(
    tool = "JBI case-control checklist", family = "JBI", design = "Case-control",
    version = "Current checklist; accessed 2026",
    source = "https://jbi.global/critical-appraisal-tools",
    domains = paste0("Q", 1:10), levels = c("Yes", "No", "Unclear", "Not applicable"),
    colours = c("Yes" = "#159947", "No" = "#C62828", "Unclear" = "#F2B134",
      "Not applicable" = "#BDBDBD"), has_overall = FALSE,
    scoring = "No package-defined overall score or cut-off."
  ),
  JBI_CROSS_SECTIONAL = list(
    tool = "JBI analytical cross-sectional tool", family = "JBI",
    design = "Analytical cross-sectional", version = "Revised 2026",
    source = "https://jbi.global/critical-appraisal-tools",
    domains = paste0("Q", 1:8), levels = c("Yes", "No", "Unclear", "Not applicable"),
    colours = c("Yes" = "#159947", "No" = "#C62828", "Unclear" = "#F2B134",
      "Not applicable" = "#BDBDBD"), has_overall = FALSE,
    scoring = "No package-defined overall score or cut-off."
  ),
  JBI_PREVALENCE = list(
    tool = "JBI prevalence checklist", family = "JBI", design = "Prevalence",
    version = "Current checklist; accessed 2026",
    source = "https://jbi.global/critical-appraisal-tools",
    domains = paste0("Q", 1:9), levels = c("Yes", "No", "Unclear", "Not applicable"),
    colours = c("Yes" = "#159947", "No" = "#C62828", "Unclear" = "#F2B134",
      "Not applicable" = "#BDBDBD"), has_overall = FALSE,
    scoring = "No package-defined overall score or cut-off."
  ),
  JBI_CASE_SERIES = list(
    tool = "JBI case-series checklist", family = "JBI", design = "Case series",
    version = "Current checklist; accessed 2026",
    source = "https://jbi.global/critical-appraisal-tools",
    domains = paste0("Q", 1:10), levels = c("Yes", "No", "Unclear", "Not applicable"),
    colours = c("Yes" = "#159947", "No" = "#C62828", "Unclear" = "#F2B134",
      "Not applicable" = "#BDBDBD"), has_overall = FALSE,
    scoring = "No package-defined overall score or cut-off."
  ),
  JBI_QUASI_EXPERIMENTAL = list(
    tool = "JBI quasi-experimental tool", family = "JBI", design = "Quasi-experimental",
    version = "Revised 2024", source = "https://jbi.global/critical-appraisal-tools",
    domains = paste0("Q", 1:9), levels = c("Yes", "No", "Unclear", "Not applicable"),
    colours = c("Yes" = "#159947", "No" = "#C62828", "Unclear" = "#F2B134",
      "Not applicable" = "#BDBDBD"), has_overall = FALSE,
    scoring = "No package-defined overall score or cut-off."
  ),
  CASP_RCT = list(
    tool = "CASP randomised controlled trial checklist", family = "CASP", design = "RCT",
    version = "Current checklist; accessed 2026", source = "https://casp-uk.net/casp-tools-checklists/",
    domains = paste0("Q", 1:11), levels = c("Yes", "No", "Can't tell"),
    colours = c("Yes" = "#159947", "No" = "#C62828", "Can't tell" = "#F2B134"),
    has_overall = FALSE, scoring = "No package-defined overall score or cut-off."
  ),
  CASP_COHORT = list(
    tool = "CASP cohort study checklist", family = "CASP", design = "Cohort",
    version = "Current checklist; accessed 2026", source = "https://casp-uk.net/casp-tools-checklists/",
    domains = paste0("Q", 1:12), levels = c("Yes", "No", "Can't tell"),
    colours = c("Yes" = "#159947", "No" = "#C62828", "Can't tell" = "#F2B134"),
    has_overall = FALSE, scoring = "No package-defined overall score or cut-off."
  ),
  CASP_CASE_CONTROL = list(
    tool = "CASP case-control study checklist", family = "CASP", design = "Case-control",
    version = "Current checklist; accessed 2026", source = "https://casp-uk.net/casp-tools-checklists/",
    domains = paste0("Q", 1:11), levels = c("Yes", "No", "Can't tell"),
    colours = c("Yes" = "#159947", "No" = "#C62828", "Can't tell" = "#F2B134"),
    has_overall = FALSE, scoring = "No package-defined overall score or cut-off."
  ),
  CASP_SYSTEMATIC_REVIEW = list(
    tool = "CASP systematic review checklist", family = "CASP", design = "Systematic review",
    version = "Current checklist; accessed 2026", source = "https://casp-uk.net/casp-tools-checklists/",
    domains = paste0("Q", 1:10), levels = c("Yes", "No", "Can't tell"),
    colours = c("Yes" = "#159947", "No" = "#C62828", "Can't tell" = "#F2B134"),
    has_overall = FALSE, scoring = "No package-defined overall score or cut-off."
  ),
  GENERIC = list(
    tool = "Generic",
    domains = NULL,
    levels = c("Low", "Some concerns", "High"),
    colours = c(
      "Low" = "#02C100",
      "Some concerns" = "#E2DF07",
      "High" = "#BF0000"
    ),
    has_overall = TRUE
  )
)

#' @keywords internal
.default_custom_rob_colours <- function(levels) {
  colours <- stats::setNames(scales::hue_pal()(length(levels)), levels)
  keys <- tolower(trimws(gsub("[_-]+", " ", levels)))
  semantic <- c(
    "low" = "#02C100", "good" = "#02C100",
    "some" = "#E2B007", "some concerns" = "#E2B007",
    "moderate" = "#E2B007", "fair" = "#E2B007",
    "unclear" = "#BDBDBD", "no information" = "#BDBDBD",
    "serious" = "#E67E22",
    "high" = "#BF0000", "critical" = "#7F0000", "poor" = "#BF0000"
  )
  matched <- match(keys, names(semantic))
  colours[!is.na(matched)] <- unname(semantic[matched[!is.na(matched)]])
  colours
}

#' @keywords internal
.get_rob_template <- function(tool = "GENERIC",
                              domains = NULL,
                              levels = NULL,
                              colours = NULL,
                              has_overall = TRUE) {
  tool_key <- toupper(gsub("-", "_", tool))

  # Judgement levels or colours given with the generic tool mean the user
  # wants their own scale: treat as a custom tool rather than ignoring them.
  if (identical(tool_key, "GENERIC") && (!is.null(levels) || !is.null(colours))) {
    if (is.null(levels)) levels <- .rob_templates$GENERIC$levels
    tool_key <- "CUSTOM"
  }

  if (identical(tool_key, "CUSTOM")) {
    if (is.null(domains) || length(domains) == 0L) {
      stop(
        "'domains' must be provided when tool = 'Custom'.",
        call. = FALSE
      )
    }

    if (is.null(levels) || length(levels) == 0L) {
      stop(
        "'levels' must be provided when tool = 'Custom'.",
        call. = FALSE
      )
    }
    domains <- as.character(domains)
    levels <- as.character(levels)
    if (anyNA(domains) || any(!nzchar(trimws(domains))) || anyDuplicated(domains)) {
      stop("'domains' must contain unique, non-empty column names.", call. = FALSE)
    }
    if (anyNA(levels) || any(!nzchar(trimws(levels))) ||
        anyDuplicated(tolower(trimws(levels)))) {
      stop("'levels' must contain unique, non-empty judgements.", call. = FALSE)
    }
    levels <- trimws(levels)

    if (is.null(colours)) {
      colours <- .default_custom_rob_colours(levels)
    } else {
      # Unnamed colours are taken in the order of `levels`.
      if (is.null(names(colours)) && length(colours) == length(levels)) {
        names(colours) <- levels
      }
      if (is.null(names(colours)) || anyDuplicated(names(colours)) ||
          !all(levels %in% names(colours))) {
        stop("'colours' must be named for every judgement level (or given unnamed, one per level, in the order of 'levels').", call. = FALSE)
      }
      colours <- colours[levels]
      invalid_colour <- !vapply(colours, function(value) {
        tryCatch({ grDevices::col2rgb(value); TRUE }, error = function(e) FALSE)
      }, logical(1))
      if (any(invalid_colour)) stop("'colours' contains an invalid colour.", call. = FALSE)
    }

    return(list(
      tool = "Custom",
      domains = domains,
      levels = levels,
      colours = colours,
      has_overall = has_overall
    ))
  }

  if (!tool_key %in% names(.rob_templates)) {
    stop(
      sprintf("Unsupported ROB tool: '%s'.", tool),
      call. = FALSE
    )
  }

  .rob_templates[[tool_key]]
}

#' @keywords internal
.validate_rob_data <- function(rob_data,
                               studylab,
                               domains,
                               template,
                               missing_action = c("warn", "error", "allow")) {
  missing_action <- match.arg(missing_action, c("warn", "error", "allow"))
  if (!inherits(rob_data, "data.frame")) {
    stop("'rob_data' must be a data frame.", call. = FALSE)
  }

  if (!studylab %in% names(rob_data)) {
    stop(
      sprintf("Column '%s' not found in rob_data.", studylab),
      call. = FALSE
    )
  }
  if (!length(domains) || anyNA(domains) || any(!nzchar(domains)) ||
      anyDuplicated(domains)) {
    stop("'domains' must contain unique, non-empty column names.", call. = FALSE)
  }
  if (studylab %in% domains) {
    stop("The study-label column cannot also be a ROB domain.", call. = FALSE)
  }

  missing_domains <- domains[!domains %in% names(rob_data)]
  if (length(missing_domains) > 0L) {
    stop(
      sprintf(
        "ROB domain column(s) not found: %s",
        paste(missing_domains, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  labels <- trimws(as.character(rob_data[[studylab]]))
  if (anyNA(labels) || any(!nzchar(labels))) {
    stop("Study labels cannot be missing or empty.", call. = FALSE)
  }
  if (anyDuplicated(labels)) {
    stop("'rob_data' contains duplicate study labels.", call. = FALSE)
  }
  canonical <- rob_data
  canonical[[studylab]] <- labels
  level_keys <- tolower(trimws(template$levels))
  for (domain in domains) {
    values <- as.character(canonical[[domain]])
    values[!is.na(values) & !nzchar(trimws(values))] <- NA_character_   # "" is a missing cell
    present <- !is.na(values)
    keys <- tolower(trimws(values[present]))
    matched <- match(keys, level_keys)
    # Common shorthand used in data files (e.g. "some" for "Some concerns").
    synonyms <- c("some" = "some concerns", "some concern" = "some concerns",
      "concerns" = "some concerns")
    unmatched <- is.na(matched) & keys %in% names(synonyms)
    matched[unmatched] <- match(synonyms[keys[unmatched]], level_keys)
    if (anyNA(matched)) {
      bad <- unique(values[present][is.na(matched)])
      stop(sprintf("Invalid ROB level(s): %s. Allowed: %s", paste(bad, collapse = ", "),
        paste(template$levels, collapse = ", ")), call. = FALSE)
    }
    values[present] <- template$levels[matched]
    canonical[[domain]] <- values
  }

  missing_cells <- which(is.na(canonical[, domains, drop = FALSE]), arr.ind = TRUE)
  if (nrow(missing_cells)) {
    message <- sprintf("%d missing ROB judgement(s) across %d study/domain cell(s).",
      nrow(missing_cells), nrow(missing_cells))
    if (missing_action == "error") stop(message, call. = FALSE)
    if (missing_action == "warn") warning(message, call. = FALSE)
  }

  vals <- unique(unlist(canonical[, domains, drop = FALSE]))
  vals <- vals[!is.na(vals)]

  bad_vals <- setdiff(as.character(vals), template$levels)
  if (length(bad_vals) > 0L) {
    stop(
      sprintf(
        "Invalid ROB level(s): %s",
        paste(bad_vals, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  missing_table <- if (nrow(missing_cells)) tibble::tibble(
    Study = labels[missing_cells[, "row"]],
    Domain = domains[missing_cells[, "col"]]) else
    tibble::tibble(Study = character(), Domain = character())
  invisible(list(data = canonical, missing = missing_table))
}

#' @keywords internal
.prepare_rob_long <- function(rob_data,
                              studylab,
                              domains) {
  out <- tidyr::pivot_longer(
    rob_data,
    cols = dplyr::all_of(domains),
    names_to = "Domain",
    values_to = "Judgement"
  )

  names(out)[names(out) == studylab] <- "Study"
  out
}

# Recognise the parts of a risk-of-bias table the user did not name --------
#
# plot_rob(rob) and forest_meta(fit, rob = rob) work with no further
# arguments: the study column, the domain columns and the judgement scale
# are recognised from the data. Explicit arguments always win.

# Known judgement vocabularies, most specific first. A table whose
# judgements all fall inside one vocabulary is given that scale.
.rob_known_scales <- list(
  rob2 = c("Low", "Some concerns", "High"),
  robins = c("Low", "Moderate", "Serious", "Critical", "No information"),
  quadas = c("Low", "High", "Unclear"),
  checklist = c("Yes", "No", "Unclear"),
  nos = c("Star", "No star"),
  quality = c("Good", "Fair", "Poor")
)

#' @keywords internal
#' @noRd
.rob_guess <- function(rob_data, studylab = NULL, domains = NULL, tool = "GENERIC",
                       levels = NULL, colours = NULL, fit = NULL) {
  if (!inherits(rob_data, "data.frame")) stop("'rob_data' must be a data frame.", call. = FALSE)
  nms <- names(rob_data)
  if (is.null(studylab)) {
    candidate <- NULL
    if (!is.null(fit) && !is.null(fit$meta$studlab)) {
      labs <- as.character(fit$meta$studlab)
      hits <- vapply(nms, function(nm) sum(as.character(rob_data[[nm]]) %in% labs), integer(1))
      if (any(hits > 0L)) candidate <- nms[which.max(hits)]
    }
    if (is.null(candidate)) {
      named <- nms[grepl("^(study|studies|trial|author|label|id|name)", tolower(nms))]
      if (length(named)) candidate <- named[[1L]]
    }
    if (is.null(candidate)) {
      unique_text <- vapply(nms, function(nm) {
        v <- rob_data[[nm]]; (is.character(v) || is.factor(v)) && !anyDuplicated(v)
      }, logical(1))
      if (any(unique_text)) candidate <- nms[which(unique_text)[[1L]]]
    }
    if (is.null(candidate)) {
      stop("Could not recognise the study column in the risk-of-bias table; give it with studylab =.", call. = FALSE)
    }
    studylab <- candidate
  }
  tool_key <- toupper(gsub("-", "_", tool))
  if (is.null(domains) && tool_key %in% c("GENERIC", "CUSTOM")) {
    domains <- setdiff(nms, studylab)
    domains <- domains[vapply(domains, function(nm) {
      v <- rob_data[[nm]]; is.character(v) || is.factor(v) || is.logical(v)
    }, logical(1))]
    if (!length(domains)) {
      stop("No judgement columns found beside the study column; give them with domains =.", call. = FALSE)
    }
  }
  # Judgement scale: only when the user left it to the generic tool.
  if (tool_key == "GENERIC" && is.null(levels) && is.null(colours) && !is.null(domains)) {
    observed <- unique(tolower(trimws(unlist(lapply(domains, function(d) as.character(rob_data[[d]]))))))
    observed <- observed[!is.na(observed) & nzchar(observed)]
    observed[observed %in% c("some", "some concern", "concerns")] <- "some concerns"
    fits <- vapply(.rob_known_scales, function(scale) all(observed %in% tolower(scale)), logical(1))
    if (any(fits)) {
      scale <- .rob_known_scales[[which(fits)[[1L]]]]
      if (!identical(scale, .rob_known_scales$rob2)) {
        tool <- "Custom"; levels <- scale
      }
    }
  }
  list(studylab = studylab, domains = domains, tool = tool, levels = levels, colours = colours)
}

# Axis labels and the caption for the appraisal figures. Long domain names
# (the built-in tools' questions) become D1, D2, ... on the axis and are
# spelled out in the caption together with the tool, as a journal figure
# expects; short custom column names are shown as they are. `domain_labels`
# overrides the names, named by column or in order.
#' @keywords internal
#' @noRd
.rob_figure_labels <- function(domains, template, domain_labels = NULL, max_axis = 16L) {
  is_overall <- tolower(domains) == "overall"
  tool_name <- .rob_tool_label(template$tool, template$levels)
  names_full <- .rob_domain_names(domains, template, tool_name)
  if (!is.null(domain_labels)) {
    if (!is.character(domain_labels)) stop("'domain_labels' must be a character vector.", call. = FALSE)
    if (!is.null(names(domain_labels)) && all(nzchar(names(domain_labels)))) {
      hit <- match(domains, names(domain_labels))
      names_full[!is.na(hit)] <- domain_labels[hit[!is.na(hit)]]
    } else if (length(domain_labels) == sum(!is_overall)) {
      names_full[!is_overall] <- unname(domain_labels)
    } else {
      stop(sprintf("'domain_labels' must be named by domain column or give one label per domain (%d).",
        sum(!is_overall)), call. = FALSE)
    }
  }
  codes <- names_full
  long <- any(nchar(names_full[!is_overall]) > max_axis)
  if (long) codes[!is_overall] <- paste0("D", seq_len(sum(!is_overall)))
  key <- if (long) paste(paste(codes[!is_overall], names_full[!is_overall]), collapse = "; ") else NULL
  numbered <- grepl("^[A-Za-z]{1,2}[0-9]+$", names_full[!is_overall])
  short <- .rob_tool_short(template)
  caption <- if (long) paste0(short, " domains: ", key, ".") else
    if (all(numbered) && sum(!is_overall) > 1L) paste0(.rob_tool_long(template), ": items ",
      names_full[!is_overall][[1L]], "\u2013", names_full[!is_overall][[sum(!is_overall)]], ".") else
    if (!short %in% c("Appraisal", "Risk of bias")) paste0(short, ".") else NULL
  if (!is.null(caption) && !nzchar(caption)) caption <- NULL
  list(axis = stats::setNames(codes, domains), caption = caption)
}
