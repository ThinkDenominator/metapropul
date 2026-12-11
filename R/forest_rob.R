# Combined forest plot and risk-of-bias cells: the long form behind
# forest_meta(fit, rob = ...). Internal since 1.0.0; the user-facing
# documentation lives in forest_meta()'s "Risk of bias" section.
#
# Arguments beyond forest_meta()'s: studylab (study column in rob_data,
# recognised when NULL), tool, domains, overall, levels, colours, has_overall,
# domain_labels (names shown in the key), new, missing_action.
#' @keywords internal
#' @noRd
.forest_rob <- function(x,
                       rob_data,
                       studylab = NULL,
                       tool = "GENERIC",
                       domains = NULL,
                       overall = NULL,
                       levels = NULL,
                       colours = NULL,
                       has_overall = TRUE,
                       title = NULL,
                       domain_labels = NULL,
                       new = TRUE,
                       missing_action = c("error", "warn", "allow"),
                       ...) {
  # Column arguments may be given unquoted (tpos) or as strings ("tpos").
  .env <- parent.frame()
  studylab <- .col_name(substitute(studylab), rob_data, .env, "studylab")
  guess <- .rob_guess(rob_data, studylab, domains, tool, levels, colours, fit = x)
  studylab <- guess$studylab; domains <- guess$domains; tool <- guess$tool
  levels <- guess$levels; colours <- guess$colours
  overall <- .col_name(substitute(overall), rob_data, .env, "overall")
  missing_action <- match.arg(missing_action)
  if (!inherits(x, c("meta_ratio", "meta_mean", "meta_prop",
      "meta_generic", "meta_cor", "meta_rate"))) {
    stop("'x' must be a supported metapropul meta-analysis object.", call. = FALSE)
  }

  template <- .get_rob_template(tool, domains, levels, colours, has_overall)
  if (is.null(domains)) domains <- template$domains
  if (is.null(domains) || !length(domains)) {
    stop("'domains' must be provided for this tool.", call. = FALSE)
  }
  validated <- .validate_rob_data(rob_data, studylab, domains, template,
    missing_action = missing_action)
  rob_data <- validated$data

  meta_labels <- as.character(x$meta$studlab)
  rob_labels <- as.character(rob_data[[studylab]])
  if (anyDuplicated(rob_labels)) {
    stop("'rob_data' contains duplicate study labels.", call. = FALSE)
  }
  missing_labels <- setdiff(meta_labels, rob_labels)
  if (length(missing_labels)) {
    stop(sprintf("Risk-of-bias data are missing fitted study label(s): %s",
      paste(missing_labels, collapse = ", ")), call. = FALSE)
  }
  extra_labels <- setdiff(rob_labels, meta_labels)
  if (length(extra_labels)) {
    warning(sprintf("Ignoring risk-of-bias row(s) not present in the model: %s",
      paste(extra_labels, collapse = ", ")), call. = FALSE)
  }

  if (is.null(overall)) {
    detected <- domains[tolower(domains) == "overall"]
    if (length(detected)) overall <- detected[[1L]]
  }
  if (!is.null(overall) && !overall %in% domains) {
    stop("'overall' must also be included in 'domains'.", call. = FALSE)
  }
  item_domains <- setdiff(domains, overall %||% character())
  if (!length(item_domains)) {
    stop("At least one non-overall ROB domain is required.", call. = FALSE)
  }
  if (length(item_domains) > 10L) {
    stop(sprintf(paste("A maximum of ten non-overall ROB domains can be drawn beside a forest plot",
      "(meta::rob() limit); %d were requested. Pass a subset in 'domains' (for example the",
      "overall judgement and the key items) and use plot_rob() for the full checklist."), length(item_domains)), call. = FALSE)
  }

  ordered <- rob_data[match(meta_labels, rob_labels), , drop = FALSE]
  args <- stats::setNames(as.list(ordered[item_domains]),
    paste0("item", seq_along(item_domains)))
  args$studlab <- meta_labels
  if (!is.null(overall)) args$overall <- ordered[[overall]]
  args$data <- x$meta
  args$domains <- item_domains
  args$categories <- template$levels
  args$col <- unname(template$colours[template$levels])
  args$symbols <- .rob_symbols(template$levels, template$tool)
  args$warn <- FALSE

  combined <- x
  combined$meta <- do.call(meta::rob, args)

  # Heading over the cells: the tool's short name. Key under the plot, two
  # lines in a fixed pattern: what the columns are, then what the symbols mean.
  short <- .rob_tool_short(template)
  rob_heading <- short
  shown <- .rob_domain_names(item_domains, template, .rob_tool_label(template$tool, template$levels))
  if (!is.null(domain_labels)) {
    if (!is.character(domain_labels)) stop("'domain_labels' must be a character vector.", call. = FALSE)
    if (!is.null(names(domain_labels)) && all(nzchar(names(domain_labels)))) {
      hit <- match(item_domains, names(domain_labels))
      shown[!is.na(hit)] <- domain_labels[hit[!is.na(hit)]]
    } else if (length(domain_labels) == length(item_domains)) {
      shown <- unname(domain_labels)
    } else {
      stop(sprintf("'domain_labels' must be named by domain column or give one label per domain (%d).",
        length(item_domains)), call. = FALSE)
    }
  }
  letters_used <- LETTERS[seq_along(item_domains)]
  numbered <- grepl("^[A-Za-z]{1,2}[0-9]+$", shown)
  if (all(numbered) && length(shown) > 1L) {
    # Items such as Q1..Q9: one clause instead of nine.
    line_domains <- sprintf("%s: columns %s\u2013%s are items %s\u2013%s%s.",
      .rob_tool_long(template), letters_used[[1L]], letters_used[[length(letters_used)]],
      shown[[1L]], shown[[length(shown)]], if (!is.null(overall)) "; O overall" else "")
  } else {
    line_domains <- sprintf("%s domains: %s%s.", short,
      paste(paste(letters_used, shown), collapse = "; "),
      if (!is.null(overall)) "; O Overall" else "")
  }
  symbols <- ifelse(args$symbols == "-", "\u2212", args$symbols)
  groups <- split(tolower(template$levels), factor(symbols, levels = c("+", "\u2212", "?")))
  groups <- groups[lengths(groups) > 0L]
  line_levels <- paste(paste(names(groups), vapply(groups, paste, character(1), collapse = ", ")),
    collapse = "   ")
  # Each key line wraps on its own at the page width; the first two lines go
  # into meta's additional lines, anything beyond (long domain_labels)
  # continues in the footer, and the auto-sized page grows to hold it.
  key_lines <- c(strwrap(line_domains, width = 150), line_levels)
  dots <- list(...)
  # A footer given by the caller (forest_meta(fit, rob = ..., footer = ...))
  # keeps its usual place at the foot of the page, after any key overflow.
  footer <- paste(c(key_lines[-(1:2)], dots$footer), collapse = "\n")
  if (!nzchar(footer)) footer <- NULL
  dots <- dots[setdiff(names(dots), "footer")]   # also drops an explicit footer = NULL
  if (is.null(dots$text.addline1)) dots$text.addline1 <- key_lines[[1L]]
  if (is.null(dots$text.addline2) && length(key_lines) > 1L) dots$text.addline2 <- key_lines[[2L]]
  if (is.null(dots$fs.addline)) dots$fs.addline <- 8
  # The key must not widen the study-label column.
  if (is.null(dots$calcwidth.addline)) dots$calcwidth.addline <- FALSE
  # Room for the key and the footer on an auto-sized page.
  extra_height <- 0.4 + 0.15 * length(strsplit(footer %||% "", "\n", fixed = TRUE)[[1L]])
  old_opt <- options(metapropul.forest_extra_height = extra_height)
  on.exit(options(old_opt), add = TRUE)
  if (is.null(dots$rob.text)) dots$rob.text <- rob_heading
  if (is.null(dots$rob.legend)) dots$rob.legend <- FALSE
  # meta draws the judgement columns immediately after the weight column; a
  # wider right-hand gap keeps the "Weight" header off the domain letters.
  if (is.null(dots$colgap.right)) dots$colgap.right <- grid::unit(5, "mm")
  # options(metapropul.debug = TRUE) lets the original error through with its
  # call stack (for traceback()) instead of the plain message below.
  if (isTRUE(getOption("metapropul.debug"))) {
    return(do.call(forest_meta, c(list(combined, title = title, footer = footer, new = new), dots)))
  }
  tryCatch(
    do.call(forest_meta, c(list(combined, title = title, footer = footer, new = new), dots)),
    error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("Too few labels|subscript out of bounds", msg)) {
        stop(sprintf(paste(
          "forest_meta(rob = ): the installed 'meta' package (%s) could not draw %d",
          "risk-of-bias domain(s)%s in the forest plot (meta reported: %s).",
          "Update 'meta', reduce the domains shown, or present plot_rob()",
          "alongside forest_meta()."),
          as.character(utils::packageVersion("meta")), length(item_domains),
          if (isTRUE(x$subgroup)) " on a subgroup model" else "", msg),
          call. = FALSE)
      }
      stop(conditionMessage(e), call. = FALSE)
    }
  )
}

# Can the installed 'meta' draw a rob() forest with this many item domains
# (and a subgroup)? Used by tests to skip version-dependent expectations.
#' @keywords internal
#' @noRd
.meta_can_forest_rob <- function(n_items = 1L, subgroup = FALSE) {
  k <- 6L
  d <- data.frame(event = c(2L, 3L, 4L, 5L, 6L, 7L), n = rep(20L, k),
    studlab = paste0("S", seq_len(k)), g = rep(c("a", "b"), length.out = k))
  m <- tryCatch(suppressWarnings(if (subgroup)
    meta::metaprop(event = d$event, n = d$n, studlab = d$studlab, subgroup = d$g, sm = "PLOGIT")
    else meta::metaprop(event = d$event, n = d$n, studlab = d$studlab, sm = "PLOGIT")), error = function(e) NULL)
  if (is.null(m)) return(FALSE)
  args <- stats::setNames(rep(list(rep("Low", k)), n_items), paste0("item", seq_len(n_items)))
  args <- c(args, list(data = m, categories = c("Low", "High"), col = c("green", "red"),
    symbols = c("+", "-"), warn = FALSE))
  r <- tryCatch({
    grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
    # Same column specification as forest_meta() uses.
    suppressWarnings(meta::forest(do.call(meta::rob, args), rightcols = c("effect", "ci", "w.random"),
      rightlabs = c("Proportion", "95% CI", "Weight")))
    TRUE
  }, error = function(e) FALSE)
  isTRUE(r)
}

# Display name of an appraisal tool for headings ("RoB 2"); NULL for the
# generic and custom tools unless their judgement words are RoB 2's (the
# phrase "Some concerns" belongs to no other tool).
#' @keywords internal
#' @noRd
.rob_tool_label <- function(tool, levels = NULL) {
  if (is.null(tool)) return(NULL)
  key <- toupper(gsub("[-_ ]", "", tool))
  if (key %in% c("GENERIC", "CUSTOM")) {
    if (!is.null(levels) && setequal(tolower(levels), tolower(.rob_known_scales$rob2))) return("RoB 2")
    return(NULL)
  }
  switch(key,
    ROB2 = "RoB 2", ROBINSI = "ROBINS-I", ROBINSE = "ROBINS-E", QUADAS2 = "QUADAS-2",
    NOS = "Newcastle-Ottawa", AMSTAR2 = "AMSTAR 2", tool)
}

# Domain names for the key. Columns called D1, D2, ... (the robvis convention)
# are mapped, in order, to the named tool's domains when the tool is known.
#' @keywords internal
#' @noRd
.rob_domain_names <- function(domains, template, tool_name = NULL) {
  shown <- .rob_domain_labels(domains)
  coded <- grepl("^[Dd][0-9]+$", domains)
  if (!is.null(tool_name) && any(coded)) {
    known <- template$domains
    if (is.null(known) && identical(tool_name, "RoB 2")) known <- .rob_templates$ROB2$domains
    known <- known[tolower(known) != "overall"]
    idx <- as.integer(sub("^[Dd]", "", domains[coded]))
    ok <- !is.na(idx) & idx >= 1L & idx <= length(known)
    shown[coded][ok] <- known[idx[ok]]
  }
  shown
}

# Symbols printed in the judgement cells: + favourable, \u2212 unfavourable,
# ? unclear or not applicable. AMSTAR 2's scale runs the other way (high
# confidence is favourable), and "critically low" is unfavourable.
#' @keywords internal
#' @noRd
.rob_symbols <- function(levels, tool = NULL) {
  key <- tolower(levels)
  amstar <- identical(toupper(gsub("[-_ ]", "", tool %||% "")), "AMSTAR2")
  if (amstar) {
    return(ifelse(key == "high", "+", ifelse(key == "moderate", "?", "-")))
  }
  good <- key %in% c("low", "good", "yes", "star") | grepl("^low risk", key)
  bad <- key %in% c("high", "serious", "critical", "critically low", "poor", "no", "no star") |
    grepl("^high risk", key)
  ifelse(good, "+", ifelse(bad, "-", "?"))
}

# Short tool name for the column heading, long name for the key.
#' @keywords internal
#' @noRd
.rob_tool_short <- function(template) {
  key <- toupper(gsub("[-_ ]", "", template$tool %||% ""))
  design <- template$design
  family <- toupper(template$family %||% "")
  if (key %in% c("GENERIC", "CUSTOM", "")) {
    lv <- tolower(template$levels %||% character())
    if (setequal(lv, tolower(.rob_known_scales$rob2))) return("RoB 2")
    if (any(lv %in% c("yes", "star", "good"))) return("Appraisal")
    return("Risk of bias")
  }
  base <- switch(key, ROB2 = "RoB 2", ROBINSI = "ROBINS-I", ROBINSE = "ROBINS-E", QUADAS2 = "QUADAS-2",
    QUIPS = "QUIPS", ROBIS = "ROBIS", AMSTAR2 = "AMSTAR 2", NOS = "NOS", NULL)
  if (!is.null(base)) return(base)
  if (family %in% c("JBI", "CASP", "NOS") && !is.null(design)) return(paste0(family, " (", tolower(design), ")"))
  template$tool
}

#' @keywords internal
#' @noRd
.rob_tool_long <- function(template) {
  key <- toupper(gsub("[-_ ]", "", template$tool %||% ""))
  if (key %in% c("GENERIC", "CUSTOM", "")) return(.rob_tool_short(template))
  template$tool
}
