#' Summary plot for risk of bias or study appraisal
#'
#' Creates a stacked summary plot showing the distribution of judgement
#' levels across domains.
#'
#' @param rob_data A data frame containing study labels and judgement
#'   columns.
#' @param studylab The study-label column, unquoted or as a string. When not
#'   given it is recognised (a column named study/trial/author/label/id, or
#'   the first text column with unique values).
#' @param tool Character string specifying the ROB or appraisal tool.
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
#' @param has_overall Logical; used only when \code{tool = "Custom"}.
#' @param as_percent Logical; if \code{TRUE}, bars are shown as
#'   percentages. If \code{FALSE}, raw counts are shown.
#' @param missing_action Handling of missing judgements: `"warn"` (default),
#'   `"error"`, or `"allow"`.
#' @param missing_denominator For percentage summaries, `"all"` includes
#'   missing judgements as an explicit grey segment; `"assessed"` excludes
#'   them from each domain denominator.
#' @param title Optional plot title. No title is drawn by default.
#' @inheritParams plot_rob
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
#' plot_rob_summary(rob_df)                       # percentages per domain
#' plot_rob_summary(rob_df, as_percent = FALSE)   # counts
#' }
#'
#' @importFrom ggplot2 aes coord_flip geom_col ggplot labs
#' @importFrom ggplot2 scale_fill_manual scale_y_continuous theme_minimal
#' @template column-names
#' @export
plot_rob_summary <- function(rob_data,
                             studylab = NULL,
                             tool = "GENERIC",
                             domains = NULL,
                             levels = NULL,
                             colours = NULL,
                             has_overall = TRUE,
                             as_percent = TRUE,
                             missing_action = c("warn", "error", "allow"),
                             missing_denominator = c("all", "assessed"),
                             title = NULL, domain_labels = NULL, caption = TRUE) {
  # Column arguments may be given unquoted (tpos) or as strings ("tpos").
  .env <- parent.frame()
  studylab <- .col_name(substitute(studylab), rob_data, .env, "studylab")
  guess <- .rob_guess(rob_data, studylab, domains, tool, levels, colours)
  studylab <- guess$studylab; domains <- guess$domains; tool <- guess$tool
  levels <- guess$levels; colours <- guess$colours
  missing_denominator <- match.arg(missing_denominator)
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

  if (missing_denominator == "assessed") {
    plot_df <- plot_df[!is.na(plot_df$Judgement), , drop = FALSE]
  }
  judgement <- as.character(plot_df$Judgement)
  judgement[is.na(judgement)] <- "Missing"
  plot_df$Judgement <- factor(judgement,
    levels = c(template$levels, "Missing"))

  fig <- .rob_figure_labels(domains, template, domain_labels)
  sum_df <- plot_df |>
    dplyr::count(Domain, Judgement, name = "n") |>
    dplyr::group_by(Domain) |>
    dplyr::mutate(prop = n / sum(n)) |>
    dplyr::ungroup()

  if (isTRUE(as_percent)) {
    p <- ggplot2::ggplot(
      sum_df,
      ggplot2::aes(
        x = Domain,
        y = prop,
        fill = Judgement
      )
    ) +
      ggplot2::geom_col(width = 0.75) +
      ggplot2::coord_flip() +
      ggplot2::scale_fill_manual(
        values = c(template$colours, Missing = "#D9D9D9"),
        drop = FALSE
      ) +
      ggplot2::scale_y_continuous(
        labels = scales::percent
      ) +
      ggplot2::scale_x_discrete(labels = fig$axis, limits = rev(domains)) +
      ggplot2::labs(
        x = NULL,
        y = "Percentage",
        fill = "Judgement",
        title = title,
        caption = if (isTRUE(caption)) .rob_wrap_caption(fig$caption) else NULL
      ) +
      ggplot2::theme_minimal(base_size = 11) +
      .rob_caption_theme()
  } else {
    p <- ggplot2::ggplot(
      sum_df,
      ggplot2::aes(
        x = Domain,
        y = n,
        fill = Judgement
      )
    ) +
      ggplot2::geom_col(width = 0.75) +
      ggplot2::coord_flip() +
      ggplot2::scale_fill_manual(
        values = c(template$colours, Missing = "#D9D9D9"),
        drop = FALSE
      ) +
      ggplot2::scale_x_discrete(labels = fig$axis, limits = rev(domains)) +
      ggplot2::labs(
        x = NULL,
        y = "Count",
        fill = "Judgement",
        title = title,
        caption = if (isTRUE(caption)) .rob_wrap_caption(fig$caption) else NULL
      ) +
      ggplot2::theme_minimal(base_size = 11) +
      .rob_caption_theme()
  }

  p
}

#' @keywords internal
#' @noRd
.rob_caption_theme <- function() {
  ggplot2::theme(
    plot.caption = ggplot2::element_text(hjust = 0, size = 8.5, colour = "grey30",
      margin = ggplot2::margin(t = 8)),
    plot.caption.position = "plot"
  )
}
