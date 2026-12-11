# Interface text of the graphical interface, in one place.
#
# Every label, button, tooltip and message of the app shell, the view tools
# and the Data sources is read from this list through .mp_text(key), so the
# interface can later be translated (td-i18n) by replacing the values, not
# the code. Values may contain sprintf() placeholders, filled from `...`.
# Stage modules still carry some of their text inline; they move here as
# they are converted (see NEWS).
#' @keywords internal
#' @noRd
.mp_strings <- list(
  # Shell
  app_title = "metapropul",
  app_badge = "App",
  mode_meta = "Meta-analysis",
  mode_umbrella = "Umbrella review",
  stage_data = "Data",
  stage_analyse = "Analyse",
  stage_explore = "Explore",
  stage_assess = "Assess",
  stage_report = "Report",
  stage_build = "Build",
  locked_meta = "Run the primary analysis first.",
  locked_umbrella = "Build the umbrella review first.",
  help = "How to read the results",
  start_over = "Start over",
  close_app = "Close app",
  start_over_title = "Start a new analysis?",
  start_over_body = "This clears the current selections and results.",
  cancel = "Cancel",
  close = "Close",
  aria_stages = "Stages",
  # Status strip
  status_mode = "Mode: ",
  status_data = "Data: ",
  status_mapping = "Mapping: ",
  status_none_loaded = "none loaded",
  status_no_reviews = "no review results",
  status_rows = "%s \u00b7 %d rows",
  status_results = "%s \u00b7 %d results%s",
  status_optional_files = " (+%d optional file%s)",
  status_all_mapped = "all required roles mapped",
  status_unmapped = "%d required role%s unmapped",
  status_fitted = "Fitted \u00b7 %s",
  status_built = "Built \u00b7 %s",
  status_changed_run = " \u00b7 settings changed since run",
  status_changed_build = " \u00b7 settings changed since build",
  status_not_fitted = "Not fitted",
  status_not_built = "Not built",
  status_hint_meta = "Explore, Assess and Report unlock once a model is fitted.",
  status_hint_umbrella = "Assess and Report unlock once the umbrella review is built.",
  umbrella_data_note = "Review results are required. Review\u2013study membership and primary-study estimates are optional and are used by Assess. Reviews are never pooled together.",
  umbrella_tab_reviews = "Review results",
  umbrella_tab_overlap = "Review\u2013study membership",
  umbrella_tab_primary = "Primary-study estimates",
  # View tools (also used by the browser script, through window.mpHost.text)
  aria_view = "View",
  focus_on = "Focus results",
  focus_off = "Show setup",
  focus_title_on = "Hide the setup panels and give the results the full width",
  focus_title_off = "Show the setup panels again",
  shortcut_focus = "Ctrl+Shift+F",
  fit = "Fit",
  fit_title = "Fit the result to the space (screen only; exports are not affected)",
  focus = "Focus",
  alone = "View alone",
  customise = "Customise",
  customise_title = "Customise the presentation of this result (no refit)",
  options = "Options",
  options_title = "Analysis options (they need Run)",
  alone_open = "View this result alone (Esc to return)",
  alone_close = "Return to the page (Esc)",
  alone_aria = "View this result alone",
  # Data sources
  data_source_host = "Data from the host application"
)

#' @keywords internal
#' @noRd
.mp_text <- function(key, ...) {
  value <- .mp_strings[[key]]
  if (is.null(value)) stop(sprintf("Unknown interface text key '%s'.", key), call. = FALSE)
  if (...length()) sprintf(value, ...) else value
}

# The strings the browser script needs, as a JavaScript object literal.
#' @keywords internal
#' @noRd
.mp_text_js <- function(keys = c("focus_on", "focus_off", "focus_title_on", "focus_title_off",
                                 "shortcut_focus", "alone_open", "alone_close", "alone_aria",
                                 "fit", "fit_title", "focus", "alone", "customise", "customise_title",
                                 "options", "options_title")) {
  esc <- function(x) gsub("([\"\\\\])", "\\\\\\1", x)
  paste0("{", paste(sprintf("%s: \"%s\"", keys, esc(vapply(keys, .mp_text, character(1)))), collapse = ", "), "}")
}
