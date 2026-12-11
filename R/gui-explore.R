# Internal helpers for the D3 Explore stage (M3).
#
# Explore interrogates the fitted primary meta-analysis. Every Explore result
# derives from the frozen primary run record (its complete engine arguments),
# never from live Analyse controls. Three questions, mapped to the engine:
#
#   Subgroups     Does the effect differ between groups of studies?
#                 -> the primary engine call with `subgroup = <column>`
#                    (subgroup analysis is model-defining in this engine)
#   Meta-regression  Do study-level moderators explain the effect?
#                 -> meta_reg(meta_object = fit, data, moderators = ~ ..., studylab, ...)
#   Influence & sensitivity  What happens to the estimate if studies are
#                 omitted, accumulated, or weighed by their contribution?
#                 -> forest_influence / table_influence (leave-one-out),
#                    forest_cumulative / table_cumulative_meta (cumulative),
#                    plot_baujat (contribution to heterogeneity and influence)
#
# Small-study effects and publication bias are an assessment of the evidence
# base and stay in Assess.

#' @keywords internal
#' @noRd
.mp_explore_methods <- function() list(
  subgroups = list(
    label = "Subgroups",
    question = "Does the effect differ between groups of studies?",
    help = "Studies are split by a categorical column and pooled within each group with the same model as the primary analysis. The test for subgroup differences asks whether the group estimates differ more than sampling error alone would produce. Subgroup findings are observational comparisons between studies, not randomised comparisons."
  ),
  metareg = list(
    label = "Meta-regression",
    question = "Do study-level characteristics explain the effect?",
    help = "A regression of the study effects on one or more study-level moderators, weighted by precision, with the same between-study model family as the primary analysis. Coefficients describe how the effect changes per unit (or per level) of a moderator. With few studies per coefficient the estimates are unstable; the engine reports this."
  ),
  influence = list(
    label = "Influence & sensitivity",
    question = "What happens to the estimate when studies are omitted, accumulated or weighed?",
    help = "Leave-one-out repeats the analysis omitting each study in turn. Cumulative analysis adds studies in their row order (set Row order in Data for a chronological sequence). The Baujat plot shows each study's contribution to heterogeneity against its influence on the pooled estimate. These are robustness checks, not rules for excluding studies."
  )
)

# Availability of each method for a given primary record.
#' @keywords internal
#' @noRd
.mp_explore_availability <- function(parent) {
  if (is.null(parent)) {
    none <- list(available = FALSE, reason = "Run the primary analysis first.")
    return(list(subgroups = none, metareg = none, influence = none))
  }
  args <- parent$engine_args
  list(
    subgroups = list(available = TRUE, inherited = !is.null(args$subgroup) && nzchar(args$subgroup),
      column = args$subgroup),
    metareg = if (is.null(args$studylab) || !nzchar(args$studylab)) list(available = FALSE,
      reason = "Meta-regression needs a study label. Map Study label in Data and run the primary analysis again.")
      else list(available = TRUE),
    influence = list(available = TRUE)
  )
}

# Columns of the analysis data that can serve as subgroup or moderator:
# everything not already used by a mapped role.
#' @keywords internal
#' @noRd
.mp_explore_candidates <- function(parent) {
  data <- parent$engine_args$data
  used <- unlist(parent$engine_args[setdiff(names(parent$engine_args), "data")])
  used <- used[vapply(used, is.character, logical(1))]
  setdiff(names(data), used)
}

# Columns that can group studies: 2 to 10 distinct values, each level with
# at least one study, text/factor/logical or a few integer codes. Offered first
# in the subgroup picker; everything else is listed under "Other columns".
#' @keywords internal
#' @noRd
.mp_grouping_columns <- function(data, columns = names(data), max_levels = 10L) {
  ok <- vapply(columns, function(nm) {
    v <- data[[nm]]; v <- v[!is.na(v)]
    n <- length(unique(v))
    if (n < 2L || n > max_levels) return(FALSE)
    is.character(v) || is.factor(v) || is.logical(v) ||
      (is.numeric(v) && all(v == round(v)) && n <= 6L)
  }, logical(1))
  columns[ok]
}

#' @keywords internal
#' @noRd
.mp_subgroup_choices <- function(data, columns) {
  grouping <- .mp_grouping_columns(data, columns)
  other <- setdiff(columns, grouping)
  choices <- list()
  if (length(grouping)) choices[["Grouping columns"]] <- grouping
  if (length(other)) choices[["Other columns (not usually subgroups)"]] <- other
  if (!length(choices)) return(c("Choose variable" = ""))
  c(list("Choose variable" = ""), choices)
}

# ---- Subgroups ---------------------------------------------------------------
#' @keywords internal
#' @noRd
.mp_subgroup_args <- function(parent, column) {
  args <- parent$engine_args
  args$subgroup <- column
  args
}

# ---- Meta-regression ---------------------------------------------------------
#' @keywords internal
#' @noRd
.mp_moderator_formula <- function(moderators, interaction = FALSE) {
  moderators <- moderators[nzchar(moderators)]
  if (!length(moderators)) return(NULL)
  terms <- vapply(moderators, function(m) if (make.names(m) == m) m else paste0("`", m, "`"), character(1))
  rhs <- if (isTRUE(interaction) && length(terms) == 2L) paste(terms, collapse = " * ") else paste(terms, collapse = " + ")
  stats::as.formula(paste("~", rhs))
}

# Arguments equivalent to the legacy reg_state() call for the same choices.
#' @keywords internal
#' @noRd
.mp_metareg_args <- function(parent, moderators, interaction = FALSE, reference_levels = NULL,
                             center = NULL, scale = NULL, test = "z", min_studies = 10) {
  reference_levels <- reference_levels[!is.na(reference_levels) & nzchar(reference_levels)]
  list(
    meta_object = parent$value,
    data = parent$engine_args$data,
    moderators = .mp_moderator_formula(moderators, interaction),
    studylab = parent$engine_args$studylab,
    center = if (length(center)) center else NULL,
    scale = if (length(scale)) scale else NULL,
    reference_levels = if (length(reference_levels)) reference_levels else NULL,
    test = test,
    min_studies_per_parameter = min_studies
  )
}

# Levels of a candidate moderator (for the reference-level control).
#' @keywords internal
#' @noRd
.mp_moderator_levels <- function(data, column) {
  x <- data[[column]]
  if (is.numeric(x) || is.logical(x)) return(NULL)
  lv <- if (is.factor(x)) levels(x) else sort(unique(as.character(x[!is.na(x)])))
  lv
}

# ---- Influence & sensitivity -------------------------------------------------
# Inventory, grouped by the question each tool answers.
#' @keywords internal
#' @noRd
.mp_influence_tools <- function() list(
  loo = list(label = "Leave-one-out", functions = c("forest_influence", "table_influence"),
    help = "Each row repeats the meta-analysis with that study omitted. Large shifts in the pooled estimate or in heterogeneity point to studies that drive the result. Use it to judge robustness, not as an automatic exclusion rule."),
  cumulative = list(label = "Cumulative", functions = c("forest_cumulative", "table_cumulative_meta"),
    help = "Studies are added one at a time in their row order and the pooled estimate is recomputed after each addition. With rows ordered by year this shows how the evidence evolved; with another order it shows sensitivity to accumulation."),
  baujat = list(label = "Baujat plot", functions = "plot_baujat",
    help = "Horizontal axis: each study's contribution to the overall heterogeneity statistic. Vertical axis: its influence on the pooled estimate (how much the estimate moves when the study is omitted). Studies in the upper right both add heterogeneity and pull the estimate.")
)

# Code for an Explore record, with enough context to run on its own.
#' @keywords internal
#' @noRd
.mp_explore_code <- function(method, fun = NULL, args = NULL, display = list()) {
  switch(method,
    subgroups = {
      # The forest call follows in records$after (it carries the session's forest style).
      paste(c(
        .mp_code_call(fun, args, assign_to = "sub"),
        "table_subgroups(sub)"
      ), collapse = "\n")
    },
    metareg = {
      paste(c(
        .mp_code_call("meta_reg", args[setdiff(names(args), "studylab")], assign_to = "reg"),
        "table_meta_reg(reg)",
        if (!is.null(display$moderator)) sprintf('plot_meta_reg(reg, type = "bubble", moderator = "%s")', display$moderator),
        'plot_meta_reg(reg, type = "residual")',
        'plot_meta_reg(reg, type = "fitted")',
        'plot_meta_reg(reg, type = "influence")',
        "diagnose_meta_reg(reg)"
      ), collapse = "\n")
    },
    # The two forest calls follow in records$after (they carry the forest style).
    influence = paste(c(
      "table_influence(fit)", "table_cumulative_meta(fit)", "plot_baujat(fit)"
    ), collapse = "\n")
  )
}
