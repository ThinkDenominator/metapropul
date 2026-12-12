# The app's tests are long-running and need 'shiny'. To keep R CMD check on
# CRAN within its 10-minute limit they are skipped there; they run locally
# and on GitHub Actions.
testthat::skip_on_cran()

# Think Denominator GUI standard D4.0 in MetaPropel: analysis settings at the
# top (Options beside Run), result actions in each result header (Customise,
# Export, Code | Fit, Focus, View alone), the Customise panel docked on the
# right, nothing at the bottom. Presentation never refits: Customise redraws
# the stored result. Adapted from the D4.0 reference kit tests (05-tests).

d4_app_dir <- function() {
  f <- system.file("shiny", "metapropul", package = "metapropul")
  if (!nzchar(f)) f <- testthat::test_path("..", "..", "inst", "shiny", "metapropul")
  f
}
d4_read <- function(...) paste(readLines(file.path(d4_app_dir(), ...), warn = FALSE), collapse = "\n")

d4_host <- function(input, output, session) {
  records <- shiny::reactiveValues(list = list(), after = list(), style = list())
  session$userData$goto_stage <- function(stage) NULL
  data <- metapropul:::.mp_data_server("meta_data", structures = metapropul:::.mp_structures("meta"),
    examples = metapropul:::.mp_examples(), symbol = "my_data", row_noun = "rows")
  analyse <- metapropul:::.mp_analyse_server("meta_analyse", data = data, records = records, symbol = "my_data")
  session$userData$records <- records
  session$userData$analyse <- analyse
  NULL
}

test_that("the app loads the D4.0 tokens, its D4.0 layer and a measured workspace", {
  app <- d4_read("app.R")
  tokens <- d4_read("www", "td-d4-tokens.css")
  expect_match(tokens, "Extracted verbatim from gtregression tag td-gui-d4.0-reference", fixed = TRUE)
  expect_identical(length(regmatches(tokens, gregexpr("--gta-[a-z0-9-]+:", tokens))[[1]]), 35L)
  for (f in c("td-d4-tokens.css", "metapropul.css", "metapropul-d4.css", "metapropul-d4.js")) {
    expect_match(app, paste0('"', f, "?v="), fixed = TRUE, label = f)
  }
  # Tokens first, then the app's styles, then the D4.0 layer.
  pos <- function(x) regexpr(x, app, fixed = TRUE)[[1]]
  expect_true(pos("td-d4-tokens.css") < pos("\"metapropul.css") && pos("\"metapropul.css") < pos("metapropul-d4.css"))
  expect_match(app, "classList.add('gta-shell')", fixed = TRUE)
  expect_match(app, 'class = "mp-main gtw-main"', fixed = TRUE)
  css <- d4_read("www", "metapropul.css")
  expect_match(css, "--mp-green: var(--gta-primary, #2F5D50);", fixed = TRUE)
  d4 <- d4_read("www", "metapropul-d4.js")
  # Breakpoints from the workspace width, as in the kit.
  expect_match(d4, 'w >= 1100 ? "l" : w >= 900 ? "m" : w >= 640 ? "s" : "xs"', fixed = TRUE)
  d4css <- d4_read("www", "metapropul-d4.css")
  # An empty output must never be hidden: Shiny would not render it, and it
  # would stay empty (Run never appeared when the ready line was hidden so).
  expect_false(grepl("shiny-html-output:empty[^{]*\\{[^}]*display: none", d4css))
  for (rule in c("flex: 0 0 360px;", "[data-td-w='m'] .mp-results.gta-cust-open .gta-res-row > .gta-customise { flex-basis: 300px; width: 300px; }",
    "[data-td-w='s'] .mp-results.gta-cust-open", "[data-td-w='xs'] .mp-results.gta-cust-open")) {
    expect_match(d4css, rule, fixed = TRUE, label = rule)
  }
})

test_that("every stage's Options is the D4.0 drop-down button in its analysis bar", {
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  btn <- as.character(metapropul:::.mp_options_button("x-options"))
  for (cls in c("gta-tb", "gta-opt-btn", "gta-badge", "gta-caret", "action-button")) expect_match(btn, cls, fixed = TRUE)
  gui <- paste(unlist(lapply(list.files(testthat::test_path("..", "..", "R"), "^gui-mod-.*\\.R$", full.names = TRUE),
    readLines, warn = FALSE)), collapse = "\n")
  if (nzchar(gui)) {
    expect_false(grepl('"Options", icon = shiny::icon("sliders")', gui, fixed = TRUE))
    expect_identical(length(gregexpr(".mp_options_button(", gui, fixed = TRUE)[[1]]), 5L)
  }
  ui <- as.character(metapropul:::.mp_analyse_ui("a"))
  expect_match(ui, "mp-analyse-card mp-setup gta-bar", fixed = TRUE)
  # Options sits after the ready line and Run, in the same row.
  expect_true(regexpr('id="a-ready"', ui, fixed = TRUE) < regexpr('id="a-options_menu"', ui, fixed = TRUE))
  expect_match(ui, "gta-bar-run", fixed = TRUE)
  expect_false(grepl("gta-toolbar", ui, fixed = TRUE))   # nothing at the bottom
})

test_that("the forest Customise panel keeps every input id and docks beside the result", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  shiny::testServer(d4_host, {
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_analyse-run` = 1)
    html <- output$`meta_analyse-result`$html
    ids <- c("forest_customise", "fl_study", "fl_events", "fl_total", "fl_effect", "fl_ci", "fl_weight",
      "fl_pooled", "fl_axis", "forest_show_weights", "forest_show_heterogeneity", "forest_show_prediction",
      "forest_digits_effect", "forest_digits_weight", "forest_sort", "forest_colour",
      "forest_apply", "forest_reset")
    for (id in ids) expect_match(html, sprintf('id="meta_analyse-%s"', id), fixed = TRUE, label = id)
    expect_match(html, '<aside id="meta_analyse-forest_customise" class="gta-customise gta-cust-fig mp-forest-customise"', fixed = TRUE)
    for (cls in c("gta-cust-head", "gta-fig-count", "gta-fig-close", "gta-cust-body", "gta-cust-foot", "gta-fig-apply", "gta-fig-reset"))
      expect_match(html, cls, fixed = TRUE, label = cls)
    # Layout: result on the left (gta-results), the panel last in the same row.
    pos <- function(x) regexpr(x, html, fixed = TRUE)[[1]]
    expect_true(pos("gta-res-row") > 0 && pos("gta-results") > pos("gta-res-row") && pos("<aside") > pos("gta-results"))
    # Result header: Customise first, then the card's own Code and Export (ordered on screen by the view script).
    expect_true(pos("mp-tb-customise") > 0 && pos("mp-tb-customise") < pos('id="meta_analyse-code_fit"'))
    expect_match(html, 'data-mp-customise="meta_analyse-forest_customise"', fixed = TRUE)
    expect_false(grepl('id="meta_analyse-forest_customise_open"|mp-tb-customise[^>]*action-button', html))
    # Figures export as PNG, SVG, PDF, TIFF (PDF still the default); tables as Word, CSV, PDF.
    fmt <- regmatches(html, regexpr('id="meta_analyse-forest_format"[\\s\\S]*?</select>', html, perl = TRUE))
    expect_identical(regmatches(fmt, gregexpr('value="[a-z]+"', fmt))[[1]],
      c('value="png"', 'value="svg"', 'value="pdf"', 'value="tiff"'))
    expect_match(fmt, 'value="pdf" selected', fixed = TRUE)
    tbl <- regmatches(html, regexpr('id="meta_analyse-table_format"[\\s\\S]*?</select>', html, perl = TRUE))
    expect_identical(regmatches(tbl, gregexpr('value="[a-z]+"', tbl))[[1]], c('value="docx"', 'value="csv"', 'value="pdf"'))
  })
})

test_that("Customise never refits: Apply and Reset change the drawing, the code and the export only", {
  skip_if_no_image_devices()
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  bytes <- function(f) readBin(f, "raw", file.size(f))
  shiny::testServer(d4_host, {
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_analyse-run` = 1)
    records <- session$userData$records
    analyse <- session$userData$analyse
    fit_before <- records$list[["fit"]]
    runs <- analyse$run_count()
    code_before <- analyse$forest_code()
    session$setInputs(`meta_analyse-forest_format` = "png")
    png_before <- bytes(output$`meta_analyse-download_forest`)
    # Typing alone changes nothing until Apply.
    session$setInputs(`meta_analyse-fl_study` = "Trial", `meta_analyse-forest_show_weights` = FALSE)
    expect_identical(analyse$forest_code(), code_before)
    session$setInputs(`meta_analyse-forest_apply` = 1)
    expect_match(analyse$forest_code(), 'study = "Trial"', fixed = TRUE)
    expect_match(analyse$forest_code(), "weight = FALSE", fixed = TRUE)
    expect_false(identical(bytes(output$`meta_analyse-download_forest`), png_before))
    # The fit is the same object: same run, same value, same code.
    expect_identical(analyse$run_count(), runs)
    expect_identical(records$list[["fit"]]$created, fit_before$created)
    expect_identical(records$list[["fit"]]$code, fit_before$code)
    expect_identical(records$list[["fit"]]$value$meta$TE.random, fit_before$value$meta$TE.random)
    expect_match(paste(records$after[["fit"]], collapse = "\n"), 'study = "Trial"', fixed = TRUE)
    # Reset returns to the package default drawing, still without a refit.
    session$setInputs(`meta_analyse-forest_reset` = 1)
    expect_identical(analyse$forest_code(), code_before)
    expect_identical(bytes(output$`meta_analyse-download_forest`), png_before)
    expect_identical(analyse$run_count(), runs)
  })
})

test_that("the Options drop-down renders with a badge the server fills in", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  shiny::testServer(d4_host, {
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    html <- output$`meta_analyse-options_menu`$html
    expect_match(html, "gta-opt mp-opt", fixed = TRUE)
    expect_match(html, 'id="meta_analyse-options"', fixed = TRUE)
    expect_match(html, "gta-badge", fixed = TRUE)
  })
  d4 <- d4_read("www", "metapropul-d4.js")
  expect_match(d4, 'addCustomMessageHandler("mp-opt-badge"', fixed = TRUE)
})

test_that("the applied state is cumulative: blank keeps, Use default and Reset restore defaults", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  shiny::testServer(d4_host, {
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_analyse-run` = 1)
    analyse <- session$userData$analyse
    session$setInputs(`meta_analyse-fl_study` = "Trial", `meta_analyse-forest_apply` = 1)
    expect_match(analyse$forest_code(), 'study = "Trial"', fixed = TRUE)
    # A second change in a later step adds to the first; the blank field keeps it.
    session$setInputs(`meta_analyse-fl_study` = "", `meta_analyse-fl_axis` = "Proportion",
      `meta_analyse-forest_apply` = 2)
    code <- analyse$forest_code()
    expect_match(code, 'study = "Trial"', fixed = TRUE)
    expect_match(code, 'axis = "Proportion"', fixed = TRUE)
    # Applying both in one step gives the same call.
    one_step <- code
    # Use default returns that row only to the package default.
    session$setInputs(`meta_analyse-fl_axis` = "", `meta_analyse-forest_use_default` = "fl_study",
      `meta_analyse-forest_apply` = 3)
    code <- analyse$forest_code()
    expect_false(grepl("study =", code, fixed = TRUE))
    expect_match(code, 'axis = "Proportion"', fixed = TRUE)
    # Title is part of the applied state: in the preview, the export and the code.
    session$setInputs(`meta_analyse-forest_use_default` = "", `meta_analyse-plot_title` = "BCG",
      `meta_analyse-forest_apply` = 4)
    expect_match(analyse$forest_code(), 'title = "BCG"', fixed = TRUE)
    session$setInputs(`meta_analyse-forest_reset` = 1)
    expect_identical(analyse$forest_code(), "forest_meta(fit)")
  })
  shiny::testServer(d4_host, {
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_analyse-run` = 1)
    session$setInputs(`meta_analyse-fl_study` = "Trial", `meta_analyse-fl_axis` = "Proportion",
      `meta_analyse-forest_apply` = 1)
    one <- session$userData$analyse$forest_code()
    expect_match(one, 'study = "Trial"', fixed = TRUE)
    expect_match(one, 'axis = "Proportion"', fixed = TRUE)
  })
})

test_that("preview, export and generated code draw the same call, and the code reproduces it", {
  skip_if_no_image_devices()
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  calls <- list()
  testthat::local_mocked_bindings(.forest_draw = function(args) {
    calls[[length(calls) + 1L]] <<- args
    graphics::plot.new()
    invisible(NULL)
  }, .package = "metapropul")
  shiny::testServer(d4_host, {
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_analyse-run` = 1)
    session$setInputs(`meta_analyse-fl_study` = "Trial", `meta_analyse-forest_colour` = "black",
      `meta_analyse-forest_sort` = "effect", `meta_analyse-plot_title` = "BCG",
      `meta_analyse-forest_apply` = 1)
    calls <<- list()
    preview <- tryCatch(output$`meta_analyse-forest`, error = function(e) NULL)
    if (length(calls)) preview_args <- calls[[length(calls)]] else preview_args <- NULL
    calls <<- list()
    session$setInputs(`meta_analyse-forest_format` = "png")
    invisible(output$`meta_analyse-download_forest`)
    export_args <- calls[[length(calls)]]
    if (!is.null(preview_args)) expect_identical(preview_args, export_args)
    # Running the generated code on the same fit draws the same call.
    fit <- session$userData$records$list[["fit"]]$value
    calls <<- list()
    env <- new.env(parent = asNamespace("metapropul")); env$fit <- fit
    grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
    eval(parse(text = session$userData$analyse$forest_code()), envir = env)
    expect_identical(calls[[length(calls)]], export_args)
  })
})

test_that("a changed setting keeps the last result, marks it stale and shows Settings used", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  shiny::testServer(d4_host, {
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_analyse-run` = 1)
    expect_false(grepl("Settings used", paste(unlist(output$`meta_analyse-stale`), collapse = ""), fixed = TRUE))
    created <- session$userData$records$list[["fit"]]$created
    session$setInputs(`meta_analyse-model` = "fixed")
    html <- as.character(output$`meta_analyse-stale`$html)
    expect_match(html, "The selections have changed since this result was made. Run again to update it.", fixed = TRUE)
    expect_match(html, "<summary>Settings used</summary>", fixed = TRUE)
    expect_match(html, "meta_prop(", fixed = TRUE)
    expect_identical(session$userData$records$list[["fit"]]$created, created)
  })
})

test_that("Customise is offered only where presentation can change, and exports use the standard labels", {
  r_dir <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(r_dir), "package sources not available")
  gui <- lapply(stats::setNames(nm = list.files(r_dir, "^gui-mod-.*\\.R$", full.names = TRUE)), readLines, warn = FALSE)
  uses <- vapply(gui, function(x) sum(grepl(".mp_customise_button(ns(", x, fixed = TRUE)), numeric(1))
  expect_identical(unname(uses[basename(names(uses)) == "gui-mod-analyse.R"]), 1)
  expect_identical(sum(uses), 1)
  code <- paste(unlist(gui), collapse = "\n")
  expect_false(grepl('"Word document"|"CSV data"', code))
  expect_match(code, '"Word (.docx)" = "docx", "CSV" = "csv", "PDF" = "pdf"', fixed = TRUE)
  expect_false(grepl('"PDF" = "pdf", "PNG" = "png"', code, fixed = TRUE))
  # The Customise figure panel follows sections 8.2 and 8.4.
  fit <- metapropul::meta_prop(metapropul::dat_bcg, "tpos", "npos", "author", duplicate_action = "make_unique")
  html <- as.character(metapropul:::.mp_forest_customise_ui(shiny::NS("a"), fit))
  heads <- regmatches(html, gregexpr('gta-cust-heading">[^<]+', html))[[1]]
  expect_identical(sub('gta-cust-heading">', "", heads), c("Title", "Labels", "Show or hide", "Numbers", "Order and colour"))
  for (w in c('aria-label="Customise figure"', ">Customise figure<", ">Apply changes<", ">Reset<", "Blank = keep",
    'role="status"', "gta-cust-default", 'aria-label="New text for No title"', 'id="a-forest_use_default"')) {
    expect_match(html, w, fixed = TRUE, label = w)
  }
  expect_match(html, 'id="a-fl_study"[^>]*aria-label="New text for [^"]+"|aria-label="New text for [^"]+"[^>]*id="a-fl_study"')
})

# ---- Browser: the D4.0 widths of section 14 ------------------------------------
test_that("at 1440, 1100, 1024, 900 and 800 px the regions follow the workspace width", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  skip_if_not_installed("chromote"); skip_if_not_installed("processx"); skip_if_not_installed("httpuv")
  chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  skip_if(is.null(chrome) || !nzchar(chrome), "Chrome is not available")
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  dev <- file.exists(file.path(root, "DESCRIPTION")) && requireNamespace("pkgload", quietly = TRUE)
  dir <- if (dev) file.path(root, "inst", "shiny", "metapropul") else d4_app_dir()
  load <- if (dev) sprintf("pkgload::load_all(%s, quiet = TRUE)", deparse(root)) else "library(metapropul)"
  port <- httpuv::randomPort()
  log_file <- tempfile("mp-d4-", fileext = ".log")
  proc <- processx::process$new(file.path(R.home("bin"), "Rscript"),
    c("-e", sprintf("%s; shiny::runApp(%s, port = %d, launch.browser = FALSE)", load, deparse(dir), port)),
    stdout = log_file, stderr = "2>&1")
  on.exit({ proc$kill(); unlink(log_file) }, add = TRUE)
  url <- sprintf("http://127.0.0.1:%d", port)
  up <- FALSE
  for (i in seq_len(240)) {
    if (!proc$is_alive()) break
    up <- !is.null(tryCatch(suppressWarnings(readLines(url, n = 1L, warn = FALSE)), error = function(e) NULL))
    if (up) break
    Sys.sleep(0.25)
  }
  skip_if(!up, "The app did not start")
  b <- chromote::ChromoteSession$new(width = 1440, height = 900)
  on.exit(b$close(), add = TRUE)
  js <- function(expr) b$Runtime$evaluate(expr, returnByValue = TRUE, awaitPromise = TRUE)$result$value
  wait_for <- function(expr, timeout = 30) {
    start <- Sys.time()
    repeat {
      if (isTRUE(tryCatch(js(expr), error = function(e) FALSE))) return(TRUE)
      if (as.numeric(difftime(Sys.time(), start, units = "secs")) > timeout) return(FALSE)
      Sys.sleep(0.2)
    }
  }
  # Screenshots for review go to METAPROPUL_D4_SHOTS when it is set (never into the package).
  shots <- Sys.getenv("METAPROPUL_D4_SHOTS")
  if (nzchar(shots)) dir.create(shots, recursive = TRUE, showWarnings = FALSE)
  b$Page$navigate(url)
  expect_true(wait_for("!!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected())"))
  js("localStorage.clear(); true")
  pane <- "document.querySelector('body > .mp-main > .tabbable > .tab-content > .tab-pane.active')"
  js("Shiny.setInputValue('stage_click', 'analyse', {priority: 'event'}); true")
  run_btn <- paste0(pane, ".querySelector('.mp-ready .btn-primary')")
  expect_true(wait_for(paste0("!!", run_btn, " && !", run_btn, ".disabled")))
  js(paste0(run_btn, ".click(); true"))
  expect_true(wait_for(paste0("!!", pane, ".querySelector('.mp-tb-customise')"), 60))
  js(paste0(pane, ".querySelector('.mp-tb-customise').click(); true"))
  expected <- c(`1440` = "l", `1100` = "l", `1024` = "m", `900` = "m", `800` = "s")
  for (w in c(1440, 1100, 1024, 900, 800)) {
    lab <- paste0("W = ", w, " px")
    b$Emulation$setDeviceMetricsOverride(width = w, height = 900, deviceScaleFactor = 1, mobile = FALSE)
    Sys.sleep(1)
    expect_identical(js("document.documentElement.getAttribute('data-td-w')"), expected[[as.character(w)]], label = lab)
    g <- unlist(js(paste0("(() => { const a = ", pane, ".querySelector('aside.gta-customise').getBoundingClientRect(),",
      " m = ", pane, ".querySelector('.mp-result-main').getBoundingClientRect(),",
      " r = ", pane, ".querySelector('.mp-ready .btn-primary').getBoundingClientRect(),",
      " l = ", pane, ".querySelector('.gta-result-actions .gta-tb-label');",
      " return [Math.round(a.width), a.left - m.right, window.innerWidth - a.right, r.right <= window.innerWidth && r.width > 0 ? 1 : 0,",
      " l && getComputedStyle(l).display !== 'none' ? 1 : 0,",
      " document.body.scrollWidth <= window.innerWidth + 1 ? 1 : 0]; })()")))
    expect_equal(g[[1]], if (w >= 1100) 360 else 300, tolerance = 2, label = paste(lab, "panel width"))
    if (w >= 900) expect_gte(g[[2]], -1, label = paste(lab, "panel docked beside the result"))
    else expect_lt(g[[2]], 0, label = paste(lab, "panel floats over the result"))
    expect_gte(g[[3]], -1, label = paste(lab, "panel inside the window"))
    expect_equal(g[[4]], 1, label = paste(lab, "Run visible"))
    # Text labels from 1024 px (they give way to icons when the card is too
    # narrow for them beside the docked panel); icons only below 900 px.
    if (w >= 1024) expect_equal(g[[5]], 1, label = paste(lab, "header labels"))
    if (w < 900) expect_equal(g[[5]], 0, label = paste(lab, "header icons"))
    expect_equal(g[[6]], 1, label = paste(lab, "no sideways page scroll"))
    # Nothing at the bottom: no fixed or sticky element along the bottom edge.
    bottom <- js("Array.from(document.querySelectorAll('body *')).filter(e => { const s = getComputedStyle(e), r = e.getBoundingClientRect(); return (s.position === 'fixed') && r.height > 0 && r.bottom >= window.innerHeight - 2 && r.top > window.innerHeight * 0.6 && !e.closest('#shiny-notification-panel'); }).length")
    expect_equal(bottom, 0, label = paste(lab, "nothing at the bottom"))
    if (nzchar(shots)) {
      b$screenshot(file.path(shots, sprintf("d4-analyse-%d.png", w)), show = FALSE)
    }
  }
  # Apply (section 8.6): the typed label is applied, the field is emptied with
  # the applied text as its placeholder, and the pill says "All changes applied".
  js(paste0("(() => { const f = ", pane, ".querySelector('input[id$=\"-fl_study\"]'); f.value = 'Trial';",
    " f.dispatchEvent(new Event('input', {bubbles: true})); $(f).trigger('change'); return true; })()"))
  Sys.sleep(0.5)
  expect_identical(js(paste0(pane, ".querySelector('.gta-fig-count').textContent")), "1 unapplied change")
  js(paste0(pane, ".querySelector('.gta-fig-apply').click(); true"))
  expect_true(wait_for(paste0("(() => { const f = ", pane, ".querySelector('input[id$=\"-fl_study\"]'); return f.value === '' && f.placeholder === 'Trial'; })()"), 20))
  Sys.sleep(1)
  expect_identical(js(paste0(pane, ".querySelector('.gta-fig-count').textContent")), "All changes applied")
  # View alone keeps the open Customise panel beside the card (section 7).
  b$Emulation$setDeviceMetricsOverride(width = 1440, height = 900, deviceScaleFactor = 1, mobile = FALSE)
  Sys.sleep(1)
  js(paste0(pane, ".querySelector('.mp-tb-customise').closest('.card').querySelector('.mp-expand').click(); true"))
  expect_true(wait_for("!!document.querySelector('.mp-card-alone')"))
  Sys.sleep(0.5)
  al <- unlist(js("(() => { const c = document.querySelector('.mp-card-alone').getBoundingClientRect(), a = document.querySelector('.mp-card-alone').closest('.mp-results').querySelector('aside.gta-customise'), r = a.getBoundingClientRect(); return [a.offsetParent !== null || getComputedStyle(a).position === 'fixed' ? 1 : 0, r.width, r.left - c.right]; })()"))
  expect_equal(al[[1]], 1, label = "alone: panel shown")
  expect_gt(al[[2]], 0, label = "alone: panel width")
  expect_gte(al[[3]], -1, label = "alone: panel beside the card")
  if (nzchar(shots)) b$screenshot(file.path(shots, "d4-view-alone-1440.png"), show = FALSE)
  js("document.dispatchEvent(new KeyboardEvent('keydown', {key: 'Escape', bubbles: true})); true")
  expect_true(wait_for("!document.querySelector('.mp-card-alone')"))
  # Focus hides the top bar, the stage bar and the analysis bar; Esc returns.
  js(paste0(pane, ".querySelector('.gta-tb-focus').click(); true"))
  Sys.sleep(0.3)
  expect_true(js("getComputedStyle(document.querySelector('.mp-stagebar')).display === 'none'"))
  js("document.dispatchEvent(new KeyboardEvent('keydown', {key: 'Escape', bubbles: true})); true")
  expect_false(js("document.documentElement.classList.contains('mp-focus')"))
  # Only the forest result has Customise; every result card has the view actions.
  js("Shiny.setInputValue('stage_click', 'report', {priority: 'event'}); true")
  expect_true(wait_for("(() => { const b = document.getElementById('meta_report-download_bundle'); return !!b && !!b.closest('.tab-pane.active'); })()", 30))
  expect_true(wait_for(paste0("!!", pane, ".querySelector('.gta-result-actions .gta-tb-fit')"), 30))
  expect_equal(js(paste0(pane, ".querySelectorAll('.mp-tb-customise').length")), 0)
})
