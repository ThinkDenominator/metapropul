#' Traffic-light plot for risk of bias or study appraisal
#'
#' Creates a study-by-domain traffic-light plot for risk-of-bias or
#' critical appraisal judgements.
#'
#' @param rob_data A data frame containing study labels and judgement
#'   columns.
#' @param studylab The study-label column, unquoted or as a string. When not
#'   given it is recognised (a column named study/trial/author/label/id, or
#'   the first text column with unique values).
#' @param tool Character string specifying the ROB or appraisal tool.
#'   Supported values include \code{"ROB2"}, \code{"ROBINS-I"},
#'   \code{"QUADAS2"}, \code{"QUIPS"}, \code{"ROBIS"},
#'   \code{"AMSTAR2"}, \code{"NOS"}, \code{"GENERIC"}, and
#'   \code{"Custom"}. Detailed quantitative appraisal templates include
#'   \code{"NOS_COHORT"}, \code{"NOS_CASE_CONTROL"}, \code{"JBI_COHORT"},
#'   \code{"JBI_CASE_CONTROL"}, \code{"JBI_CROSS_SECTIONAL"},
#'   \code{"JBI_PREVALENCE"}, \code{"JBI_CASE_SERIES"},
#'   \code{"JBI_QUASI_EXPERIMENTAL"}, \code{"CASP_RCT"},
#'   \code{"CASP_COHORT"}, \code{"CASP_CASE_CONTROL"}, and
#'   \code{"CASP_SYSTEMATIC_REVIEW"}. See [list_appraisal_tools()].
#' @param domains The judgement columns. When not given: the template's
#'   domains for a named tool, otherwise every column except the study
#'   column. With the default tool the judgement scale is recognised from
#'   the values (RoB 2, ROBINS-I, QUADAS-2, Yes/No/Unclear, NOS stars,
#'   Good/Fair/Poor), so \code{plot_rob(rob)} usually needs nothing else.
#' @param levels Optional character vector of allowed judgement levels
#'   when \code{tool = "Custom"}.
#' @param colours Optional named character vector of colours when
#'   \code{tool = "Custom"}. If omitted, common judgements such as low, some
#'   concerns, and high receive semantic green, amber, and red colours;
#'   unrecognised levels receive a distinct qualitative palette.
#' @param has_overall Logical; used only when \code{tool = "Custom"} to
#'   indicate whether an overall judgement is expected.
#' @param missing_action Handling of missing judgements: `"warn"` (default),
#'   `"error"`, or `"allow"`. Missing cells are displayed in grey when allowed.
#' @param title Optional plot title. No title is drawn by default.
#' @param domain_labels Optional character vector with the domain names,
#'   named by judgement column or one per (non-overall) domain in order. By
#'   default the column names are used.
#' @param caption Logical; draw the caption that names the tool and spells
#'   out the domains (default `TRUE`). Domain names longer than 16 characters
#'   are shown as D1, D2, ... on the axis and written in full in the caption,
#'   so that a built-in tool's questions never crowd the figure.
#'
#' @return A \pkg{ggplot2} object.
#'
#' @examples
#' \donttest{
#' rob_df <- data.frame(
#'   study = c("Study 1", "Study 2", "Study 3"),
#'   randomisation = c("Low", "High", "Low"),
#'   blinding = c("Some concerns", "Low", "Low"),
#'   overall = c("Low", "High", "Low")
#' )
#' plot_rob(rob_df)                       # study column, domains and scale recognised
#' plot_rob(rob_df)
#' plot_rob(rob_df, domains = c("randomisation", "overall"))   # a subset
#' }
#'
#' @export
plot_rob <- function(rob_data,
                     studylab = NULL,
                     tool = "GENERIC",
                     domains = NULL,
                     levels = NULL,
                     colours = NULL,
                     has_overall = TRUE,
                     missing_action = c("warn", "error", "allow"),
                     title = NULL, domain_labels = NULL, caption = TRUE) {
  # Column arguments may be given unquoted (tpos) or as strings ("tpos").
  .env <- parent.frame()
  studylab <- .col_name(substitute(studylab), rob_data, .env, "studylab")
  guess <- .rob_guess(rob_data, studylab, domains, tool, levels, colours)
  studylab <- guess$studylab; domains <- guess$domains; tool <- guess$tool
  levels <- guess$levels; colours <- guess$colours
  template <- .get_rob_template(
    tool = tool,
    domains = domains,
    levels = levels,
    colours = colours,
    has_overall = has_overall
  )

  if (is.null(domains)) {
    domains <- template$domains
  }

  if (is.null(domains) || length(domains) == 0L) {
    stop(
      "'domains' must be provided for this tool.",
      call. = FALSE
    )
  }

  validated <- .validate_rob_data(
    rob_data = rob_data,
    studylab = studylab,
    domains = domains,
    template = template,
    missing_action = missing_action
  )

  plot_df <- .prepare_rob_long(
    rob_data = validated$data,
    studylab = studylab,
    domains = domains
  )

  judgement <- as.character(plot_df$Judgement)
  judgement[is.na(judgement)] <- "Missing"
  plot_df$Judgement <- factor(judgement,
    levels = c(template$levels, "Missing"))

  plot_df$Domain <- factor(plot_df$Domain, levels = domains)
  fig <- .rob_figure_labels(domains, template, domain_labels)
  plot_df$Study <- factor(
    plot_df$Study,
    levels = rev(unique(as.character(validated$data[[studylab]])))
  )

  ggplot2::ggplot(
    plot_df,
    ggplot2::aes(
      x = Domain,
      y = Study,
      fill = Judgement
    )
  ) +
    ggplot2::geom_tile(
      colour = "white",
      linewidth = 0.6
    ) +
    ggplot2::scale_fill_manual(
      values = c(template$colours, Missing = "#D9D9D9"),
      # Every judgement level stays in the key; "Missing" only when it occurs.
      breaks = c(template$levels, if (any(judgement == "Missing")) "Missing"),
      drop = FALSE
    ) +
    ggplot2::coord_equal() +
    ggplot2::scale_x_discrete(labels = fig$axis, position = "top") +
    ggplot2::labs(
      x = NULL,
      y = NULL,
      fill = "Judgement",
      title = title,
      caption = if (isTRUE(caption)) .rob_wrap_caption(fig$caption) else NULL
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(face = "bold", size = 10),
      axis.text.y = ggplot2::element_text(size = 10),
      plot.caption = ggplot2::element_text(hjust = 0, size = 8.5, colour = "grey30",
        margin = ggplot2::margin(t = 8)),
      plot.caption.position = "plot"
    )
}

# Wrap a caption to a figure-friendly width.
#' @keywords internal
#' @noRd
.rob_wrap_caption <- function(x, width = 110) {
  if (is.null(x)) return(NULL)
  paste(strwrap(x, width = width), collapse = "\n")
}


# Axis labels for the traffic-light plot: column names are kept as the user
# supplied them, except the overall judgement, which is shown as "Overall" to
# match the title-case domain names of the built-in templates.
.rob_domain_labels <- function(x) {
  x <- as.character(x)
  ifelse(tolower(x) == "overall", "Overall", x)
}
