#' Launch the metapropul graphical interface
#'
#' Starts the metapropul application: one interface, organised as an
#' evidence-synthesis workflow with two modes. *Meta-analysis* moves through
#' Data (import, map, inspect), Analyse (model, measure, pooled result, forest
#' plot and table), Explore (subgroups, meta-regression, influence and
#' cumulative analyses), Assess (small-study effects, heterogeneity, risk of
#' bias) and Report (session script and exports). *Umbrella review* moves
#' through Data, Build, Assess (credibility, GRADE, review quality, study
#' overlap, primary-study diagnostics) and Report. Every result is produced by
#' the package's exported functions and carries the R code that reproduces it;
#' the interface implements no statistics of its own.
#'
#' The same interface opens in the system browser, in an RStudio dialog
#' window, or in the RStudio Viewer pane. The *Addins > metapropul* menu entry
#' calls this function with the default `viewer = "auto"`, which chooses the
#' dialog window inside RStudio and the browser elsewhere.
#'
#' @param viewer Where the interface opens: `"auto"` (default; a 1200 x 800
#'   dialog window inside RStudio, otherwise the system browser),
#'   `"browser"`, `"dialog"` or `"pane"` (the RStudio Viewer pane). Outside
#'   RStudio, `"dialog"` and `"pane"` fall back to the browser.
#' @param launch.browser Passed to [shiny::runApp()] when the interface opens
#'   in the browser. Use `FALSE` when embedding or testing.
#' @param host Host address on which to serve the application.
#' @param port Optional TCP port. When `NULL`, Shiny chooses an available port.
#' @param ... Additional arguments passed to [shiny::runApp()] (browser only).
#' @param data Optional data frame to analyse. The Data stage then opens on
#'   it (*Data from the host*), so the user does not import the file again.
#'   Upload and the other sources stay available.
#' @param profile,theme Display settings for an application that embeds the
#'   interface; see *Screen layout*. `NULL` (default) leaves the options
#'   `metapropul.app_profile` and `metapropul.app_theme` in charge.
#' @param output_dir Optional directory. When given, the figures and tables
#'   of each completed result are written there (one numbered folder per
#'   result) by a separate R process, and reported to `on_result`. When
#'   `NULL` (default) no result files are written; the app's own temporary
#'   files stay in [tempdir()].
#' @param on_result Optional function called for each completed result, at
#'   once, with a list: `event = "result"`, `id`, `stage`, `fun`, `code` (the
#'   R code that produced the result, including its upstream steps),
#'   `settings` (the arguments used, without the data), `warnings`, `files`
#'   (empty) and `time`. When `output_dir` is set it is called a second time
#'   for the same `id` with `event = "files"` and `files`: the figures (PDF,
#'   PNG) and tables (Word, CSV) made by running `code`. The app does not
#'   wait for the files.
#'
#' @return Called for its side effect. The value returned by
#'   [shiny::runApp()] or [shiny::runGadget()] is returned invisibly when the
#'   application stops.
#'
#' @details
#' `shiny` and `bslib` are optional dependencies because they are required only
#' for the graphical interface. The optional `readxl` package enables Excel
#' imports. Install them with
#' `install.packages(c("shiny", "bslib", "readxl"))` if needed.
#'
#' @section Screen layout:
#' Results use the full window width. *Focus results* (or Ctrl+Shift+F) hides
#' the setup panels; the zoom buttons (Fit, 100, 125, 150 %) and the expand
#' button on each result card change only the screen view, never an exported
#' file. Applications that embed the interface can set
#' `options(metapropul.app_profile = "ondru")` (no app title or Close button,
#' one compact bar, full height), `options(metapropul.app_theme = "light")`,
#' `"dark"` or `"system"` (the default; the app chrome only), and
#' `options(metapropul.app_topbar = FALSE)` before launching, or pass
#' `?profile=ondru&theme=dark&topbar=0` in the page address.
#'
#' @examples
#' \dontrun{
#' metapropul_app()                      # dialog window in RStudio, browser elsewhere
#' metapropul_app(viewer = "browser")
#' }
#'
#' @export
metapropul_app <- function(viewer = c("auto", "browser", "dialog", "pane"),
                           launch.browser = getOption("viewer", TRUE),
                           host = getOption("shiny.host", "127.0.0.1"),
                           port = getOption("shiny.port"),
                           ...,
                           data = NULL,
                           profile = NULL,
                           theme = NULL,
                           output_dir = NULL,
                           on_result = NULL) {
  viewer_given <- !missing(viewer)
  viewer <- match.arg(viewer)
  app_dir <- .mp_app_dir()

  # Host settings for this run only; restored when the app stops.
  if (!is.null(profile)) profile <- .mp_app_profile(profile)
  if (!is.null(theme)) theme <- .mp_app_theme(theme)
  if (!is.null(on_result) && !is.function(on_result)) {
    stop("'on_result' must be a function of one argument (a list describing the result).", call. = FALSE)
  }
  if (!is.null(output_dir)) {
    if (!is.character(output_dir) || length(output_dir) != 1L || !nzchar(output_dir)) {
      stop("'output_dir' must be the path of one directory.", call. = FALSE)
    }
    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  }
  data_name <- if (is.null(data)) NULL else paste(deparse(substitute(data), width.cutoff = 500L), collapse = "")
  if (!is.null(data) && !is.data.frame(data)) stop("'data' must be a data frame.", call. = FALSE)
  old_options <- options(
    metapropul.app_profile = profile %||% getOption("metapropul.app_profile"),
    metapropul.app_theme = theme %||% getOption("metapropul.app_theme"))
  on.exit(options(old_options), add = TRUE)
  .mp_host_set(data = data, data_name = data_name, output_dir = output_dir, on_result = on_result)
  on.exit(.mp_host_clear(), add = TRUE)

  # A host (or any caller) that turns the browser off wants a server only.
  if (!viewer_given && (identical(launch.browser, FALSE) ||
      identical(.mp_app_profile(), "ondru"))) viewer <- "browser"
  if (identical(.mp_app_profile(), "ondru") && missing(launch.browser)) launch.browser <- FALSE
  if (identical(viewer, "auto")) {
    viewer <- if (.mp_in_rstudio()) "dialog" else "browser"
  }

  if (identical(viewer, "browser")) {
    return(invisible(shiny::runApp(
      appDir = app_dir,
      launch.browser = launch.browser,
      host = host,
      port = port,
      ...
    )))
  }
  # Dialog window or Viewer pane, as the GT Regression and GT Stats apps offer
  # through their RStudio add-ins. Outside RStudio shiny falls back to the
  # browser on its own. The window already carries the title, so the app's
  # own brand is not repeated (display profile "rstudio") unless a host has
  # chosen a profile.
  if (is.null(getOption("metapropul.app_profile"))) options(metapropul.app_profile = "rstudio")
  window <- if (identical(viewer, "dialog")) {
    shiny::dialogViewer("metapropul", width = 1200, height = 800)
  } else {
    shiny::paneViewer(minHeight = "maximize")
  }
  invisible(shiny::runGadget(shiny::shinyAppDir(app_dir), viewer = window, stopOnCancel = TRUE))
}

# TRUE when running inside RStudio (rstudioapi is a suggested package).
.mp_in_rstudio <- function() {
  requireNamespace("rstudioapi", quietly = TRUE) && isTRUE(tryCatch(rstudioapi::isAvailable(), error = function(e) FALSE))
}

# Locate the interface files, checking the optional packages they need.
# Supports devtools::load_all() before the package has been installed.
.mp_app_dir <- function() {
  for (package in c("shiny", "bslib")) {
    if (!requireNamespace(package, quietly = TRUE)) {
      stop(
        "The '", package, "' package is required for the graphical interface. ",
        "Install it with install.packages('", package, "').",
        call. = FALSE
      )
    }
  }
  app_dir <- system.file("shiny", "metapropul", package = "metapropul")
  if (!nzchar(app_dir)) {
    candidate <- file.path("inst", "shiny", "metapropul")
    if (file.exists(file.path(candidate, "app.R"))) {
      app_dir <- normalizePath(candidate)
    } else {
      stop("Could not locate the metapropul graphical interface.", call. = FALSE)
    }
  }
  app_dir
}

# ---- Display settings for hosts (presentation only) -------------------------
# A host that embeds the app (for example the Ondru desktop application) sets
# these options before launching, or passes the same values in the page URL
# (?profile=ondru&theme=dark&topbar=0). They change the app's chrome only:
# no menu, method, default or exported output depends on them.
#   metapropul.app_profile  "standalone" (default), "rstudio" (no brand: the
#                           window title already names the app) or "ondru"
#                           (no brand, no Close button, one compact bar,
#                           full-height layout)
#   metapropul.app_theme    "system" (default: follow the operating system),
#                           "light" or "dark"; affects the app chrome only
#   metapropul.app_topbar   TRUE (default) or FALSE: fold the top bar into the
#                           stage bar
#   metapropul.app_alone    "page" (default) or "host": who shows a result
#                           opened with "view alone"
.mp_app_profiles <- c("standalone", "rstudio", "ondru")
.mp_app_themes <- c("system", "light", "dark")

.mp_app_profile <- function(profile = getOption("metapropul.app_profile", "standalone")) {
  profile <- tolower(trimws(as.character(profile %||% "standalone")[1L]))
  if (is.na(profile) || !profile %in% .mp_app_profiles) "standalone" else profile
}

.mp_app_theme <- function(theme = getOption("metapropul.app_theme", "system")) {
  theme <- tolower(trimws(as.character(theme %||% "system")[1L]))
  if (is.na(theme) || !theme %in% .mp_app_themes) "system" else theme
}

# NULL when the host has not decided (the profile's own default applies).
.mp_app_topbar <- function(topbar = getOption("metapropul.app_topbar")) {
  if (is.null(topbar)) return(NULL)
  value <- suppressWarnings(as.logical(topbar)[1L])
  if (is.na(value)) NULL else value
}

# The settings as a small JavaScript object for the page (values are drawn
# from the fixed lists above, so no escaping is needed).
.mp_app_host_js <- function() {
  topbar <- .mp_app_topbar()
  sprintf("window.mpHost = {profile: \"%s\", theme: \"%s\", topbar: %s, alone: \"%s\", text: %s};",
    .mp_app_profile(), .mp_app_theme(),
    if (is.null(topbar)) "null" else if (topbar) "true" else "false",
    .mp_app_alone(), .mp_text_js())
}

# "page" (default): a result viewed alone fills the app window. "host": the
# app sends the result to the host (window message and window.metapropulHost)
# so the host can show it in a window of its own.
.mp_app_alone <- function(alone = getOption("metapropul.app_alone", "page")) {
  alone <- tolower(trimws(as.character(alone %||% "page")[1L]))
  if (is.na(alone) || !alone %in% c("page", "host")) "page" else alone
}

# ---- Host registry (data, output folder, result callback) --------------------
# Set by metapropul_app() for the duration of one run and read by the app.
.mp_host <- new.env(parent = emptyenv())

.mp_host_set <- function(data = NULL, data_name = NULL, output_dir = NULL, on_result = NULL) {
  assign("data", data, envir = .mp_host)
  assign("data_name", data_name, envir = .mp_host)
  assign("output_dir", output_dir, envir = .mp_host)
  assign("on_result", on_result, envir = .mp_host)
  invisible(NULL)
}

.mp_host_clear <- function() .mp_host_set()

.mp_host_get <- function(name) {
  if (exists(name, envir = .mp_host, inherits = FALSE)) get(name, envir = .mp_host, inherits = FALSE) else NULL
}

# The host's data for the Data stage, or NULL.
.mp_host_data <- function() {
  d <- .mp_host_get("data")
  if (!is.data.frame(d)) return(NULL)
  name <- .mp_host_get("data_name") %||% "host_data"
  if (!nzchar(name) || !grepl("^[A-Za-z.][A-Za-z0-9._]*$", name)) name <- "host_data"
  list(data = as.data.frame(d, stringsAsFactors = FALSE), name = name)
}

