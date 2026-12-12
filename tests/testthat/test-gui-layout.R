# The app's tests are long-running and need 'shiny'. To keep R CMD check on
# CRAN within its 10-minute limit they are skipped there; they run locally
# and on GitHub Actions.
testthat::skip_on_cran()

# Results-first presentation of the app: focus mode, fluid results, screen
# zoom, "view alone", responsive chrome, host profiles and light/dark chrome.
# All of it is presentation: the tests below also check that none of it can
# reach R, and that exported files do not change.

app_dir <- function() {
  f <- system.file("shiny", "metapropul", package = "metapropul")
  if (!nzchar(f)) f <- testthat::test_path("..", "..", "inst", "shiny", "metapropul")
  f
}
read_text <- function(...) paste(readLines(file.path(app_dir(), ...), warn = FALSE), collapse = "\n")

test_that("the view tools are plain buttons that never reach the server", {
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  app <- read_text("app.R")
  js <- read_text("www", "metapropul.js")
  d4 <- read_text("www", "metapropul-d4.js")
  # D4.0: Fit, Focus and View alone are in each result header, made by the
  # view script; the stage bar no longer carries its own copy.
  expect_false(grepl("mp-view-tools|mp_focus_toggle|data-mp-zoom-set", app))
  for (cls in c("gta-tb-fit", "gta-tb-focus", "mp-expand", "gta-ra-sep")) expect_match(js, cls, fixed = TRUE)
  # Not Shiny inputs: the view script never calls Shiny, and the D4.0 script
  # only receives the Options badge (it never sets an input).
  expect_false(grepl("Shiny\\.", js))
  expect_false(grepl("setInputValue|Shiny\\.onInputChange", d4))
  r_files <- list.files(testthat::test_path("..", "..", "R"), pattern = "^gui.*\\.R$", full.names = TRUE)
  if (length(r_files)) {
    server_code <- paste(unlist(lapply(r_files, readLines, warn = FALSE)), collapse = "\n")
    expect_false(grepl("input\\$mp_(zoom|focus)|input\\[\\[\"mp_(zoom|focus)", server_code))
  }
})

test_that("focus mode toggles from the button and Ctrl+Shift+F, is remembered and is not tied to Run", {
  js <- read_text("www", "metapropul.js")
  expect_match(js, "e.ctrlKey && e.shiftKey", fixed = TRUE)
  expect_match(js, 'store.set("metapropul.focus"', fixed = TRUE)
  expect_match(js, 'store.get("metapropul.focus")', fixed = TRUE)
  expect_match(js, 'store.set("metapropul.zoom"', fixed = TRUE)
  # Nothing in the app sets focus mode, so a run never collapses the setup:
  # only the view script toggles the "mp-focus" class (button or shortcut).
  app <- read_text("app.R")
  expect_false(grepl('"mp-focus"', app, fixed = TRUE))
  gui_files <- list.files(testthat::test_path("..", "..", "R"), pattern = "^gui.*\\.R$", full.names = TRUE)
  if (length(gui_files)) {
    gui_code <- paste(unlist(lapply(gui_files, readLines, warn = FALSE)), collapse = "\n")
    expect_false(grepl("mp-focus", gui_code, fixed = TRUE))
  }
  expect_match(js, 'root.classList.toggle("mp-focus", on)', fixed = TRUE)
  css <- read_text("www", "metapropul.css")
  expect_match(css, ".mp-focus .mp-setup { display: none !important; }", fixed = TRUE)
})

test_that("every stage marks its setup panel and its results", {
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  html <- function(x) as.character(x)
  for (ui in list(metapropul:::.mp_analyse_ui("a"), metapropul:::.mp_explore_ui("e"),
    metapropul:::.mp_assess_ui("s"), metapropul:::.mp_umbrella_build_ui("b"),
    metapropul:::.mp_umbrella_assess_ui("u"))) {
    h <- html(ui)
    expect_match(h, "mp-setup", fixed = TRUE)
    expect_match(h, 'class="mp-results"', fixed = TRUE)
  }
  data <- html(metapropul:::.mp_data_ui("d", examples = metapropul:::.mp_examples(),
    structures = metapropul:::.mp_structures("meta")))
  expect_match(data, "mp-import-card mp-setup", fixed = TRUE)
  expect_match(data, "mp-data-row mp-side-grid mp-setup", fixed = TRUE)
  expect_match(data, "mp-preview-card mp-result-card", fixed = TRUE)
  expect_match(html(metapropul:::.mp_report_ui("r")), 'class="mp-results"', fixed = TRUE)
})

test_that("results are fluid, zoom is screen-only and side panels stack at 1280 px", {
  css <- read_text("www", "metapropul.css")
  expect_false(grepl("max-width: 1480px", css, fixed = TRUE))
  expect_match(css, "--mp-max-width: none;", fixed = TRUE)
  expect_match(css, '[data-mp-zoom="125"] .mp-results', fixed = TRUE)
  expect_match(css, '[data-mp-zoom="150"] .mp-results', fixed = TRUE)
  expect_match(css, "@media (max-width: 1280px) {\n  .mp-side-grid > * { grid-column: 1 / -1 !important; }", fixed = TRUE)
  expect_match(css, ".mp-ready .btn, .mp-ready .shiny-download-link { flex: 0 0 auto;", fixed = TRUE)
  expect_match(css, ".mp-card-alone {", fixed = TRUE)
  expect_match(css, '[data-mp-theme="dark"] {', fixed = TRUE)
})

test_that("host display settings resolve to the fixed profiles and themes", {
  withr::with_options(list(metapropul.app_profile = NULL, metapropul.app_theme = NULL,
    metapropul.app_topbar = NULL, metapropul.app_alone = NULL), {
    expect_identical(metapropul:::.mp_app_profile(), "standalone")
    expect_identical(metapropul:::.mp_app_theme(), "system")
    expect_null(metapropul:::.mp_app_topbar())
    expect_match(metapropul:::.mp_app_host_js(),
      'window.mpHost = {profile: "standalone", theme: "system", topbar: null, alone: "page", text: {', fixed = TRUE)
  })
  withr::with_options(list(metapropul.app_profile = "Ondru", metapropul.app_theme = "dark",
    metapropul.app_topbar = FALSE), {
    expect_identical(metapropul:::.mp_app_profile(), "ondru")
    expect_identical(metapropul:::.mp_app_theme(), "dark")
    expect_false(metapropul:::.mp_app_topbar())
    expect_match(metapropul:::.mp_app_host_js(),
      'window.mpHost = {profile: "ondru", theme: "dark", topbar: false, alone: "page", text: {', fixed = TRUE)
  })
  # Anything else falls back to the standalone app: no arbitrary text reaches the page.
  withr::with_options(list(metapropul.app_profile = "<script>", metapropul.app_theme = "neon",
    metapropul.app_topbar = "maybe"), {
    expect_identical(metapropul:::.mp_app_profile(), "standalone")
    expect_identical(metapropul:::.mp_app_theme(), "system")
    expect_null(metapropul:::.mp_app_topbar())
  })
  css <- read_text("www", "metapropul.css")
  expect_match(css, ".mp-profile-ondru .btn-close-app { display: none; }", fixed = TRUE)
  expect_match(css, ".mp-no-topbar .mp-topbar { display: none; }", fixed = TRUE)
})

test_that("exports are byte-identical whatever the screen view", {
  skip_if_no_image_devices()
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  host <- function(input, output, session) {
    records <- shiny::reactiveValues(list = list(), after = list(), style = list())
    session$userData$goto_stage <- function(stage) NULL
    data <- metapropul:::.mp_data_server("meta_data", structures = metapropul:::.mp_structures("meta"),
      examples = metapropul:::.mp_examples(), symbol = "my_data", row_noun = "rows")
    metapropul:::.mp_analyse_server("meta_analyse", data = data, records = records, symbol = "my_data")
    NULL
  }
  bytes <- function(f) readBin(f, "raw", file.size(f))
  shiny::testServer(host, {
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_analyse-run` = 1)
    session$setInputs(`meta_analyse-forest_format` = "png", `meta_analyse-table_format` = "csv")
    forest_1 <- bytes(output$`meta_analyse-download_forest`)
    table_1 <- bytes(output$`meta_analyse-download_table`)
    # Even if a host sent view settings as inputs, the server would ignore them.
    session$setInputs(mp_zoom = "150", mp_focus = TRUE)
    expect_identical(bytes(output$`meta_analyse-download_forest`), forest_1)
    expect_identical(bytes(output$`meta_analyse-download_table`), table_1)
  })
})

# ---- In a real browser at 1024, 1280 and 1920 px ------------------------------
test_that("at 1024, 1280 and 1920 px Run stays visible, results fill the width and focus mode works", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  skip_if_not_installed("chromote"); skip_if_not_installed("processx"); skip_if_not_installed("httpuv")
  chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  skip_if(is.null(chrome) || !nzchar(chrome), "Chrome is not available")

  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  dev <- file.exists(file.path(root, "DESCRIPTION")) && requireNamespace("pkgload", quietly = TRUE)
  dir <- if (dev) file.path(root, "inst", "shiny", "metapropul") else app_dir()
  load <- if (dev) sprintf("pkgload::load_all(%s, quiet = TRUE)", deparse(root)) else "library(metapropul)"
  port <- httpuv::randomPort()
  log_file <- tempfile("mp-app-", fileext = ".log")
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
  skip_if(!up, paste("The app did not start:", paste(readLines(log_file, warn = FALSE), collapse = " ")))

  b <- chromote::ChromoteSession$new(width = 1920, height = 1000)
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
  open_app <- function() {
    b$Page$navigate(url)
    expect_true(wait_for("!!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected())"))
    expect_true(wait_for("!!document.querySelector('#stage_nav .mp-stage')"))
  }
  stage <- function(key) js(sprintf("Shiny.setInputValue('stage_click', '%s', {priority: 'event'}); true", key))
  pane <- "document.querySelector('body > .mp-main > .tabbable > .tab-content > .tab-pane.active')"
  run_btn <- paste0(pane, ".querySelector('.mp-ready .btn-primary')")

  open_app()
  js("localStorage.clear(); true")

  for (w in c(1024, 1280, 1920)) {
    b$Emulation$setDeviceMetricsOverride(width = w, height = 900, deviceScaleFactor = 1, mobile = FALSE)
    open_app()
    lab <- paste0(w, " px")

    # Data stage: Map and Check sit side by side only above 1280 px.
    expect_true(wait_for(paste0(pane, ".querySelectorAll('.mp-data-row > *').length >= 2")), label = lab)
    lefts <- js(paste0("Array.from(", pane, ".querySelectorAll('.mp-data-row > *')).map(e => Math.round(e.getBoundingClientRect().left))"))
    if (w <= 1280) expect_identical(length(unique(unlist(lefts))), 1L, label = lab)
    else expect_gt(length(unique(unlist(lefts))), 1L, label = lab)

    # Analyse: Run is fully inside the window and nothing scrolls sideways.
    stage("analyse")
    expect_true(wait_for(paste0("!!", run_btn, " && !", run_btn, ".disabled")), label = lab)
    rect <- js(paste0("(() => { const r = ", run_btn, ".getBoundingClientRect(); return [r.left, r.right, r.width, window.innerWidth]; })()"))
    rect <- unlist(rect)
    expect_gt(rect[[3]], 0, label = lab)
    expect_gte(rect[[1]], 0, label = lab)
    expect_lte(rect[[2]], rect[[4]], label = lab)
    expect_true(js("(() => { const t = document.querySelector('body > .mp-main > .tabbable'); return t.scrollWidth <= t.clientWidth + 1; })()"), label = lab)

    # Run, then the forest plot fills the results column.
    js(paste0(run_btn, ".click(); true"))
    img <- paste0(pane, ".querySelector('.mp-results .mp-plot-box img')")
    shown <- wait_for(paste0("!!", img, " && ", img, ".complete && ", img, ".naturalWidth > 0"), 60)
    if (!shown) {
      # Say why: the app's own messages and what the page shows instead.
      app_err <- paste(utils::tail(readLines(log_file, warn = FALSE), 30), collapse = "\n")
      page <- js(paste0("(() => { const o = ", pane, ".querySelector('.mp-plot-box .shiny-image-output');",
        " return o ? o.className + ' | ' + o.innerText.slice(0, 300) : 'no image output in the page'; })()"))
      fail(paste0(lab, ": the forest plot image did not appear.\nPage: ", page, "\nApp stderr:\n", app_err))
      next
    }
    # The first image is drawn before the browser has reported the card
    # width; R then redraws it at the card width. Wait for that redraw.
    ratio_js <- paste0("(() => ", img, ".getBoundingClientRect().width / window.innerWidth)()")
    wait_for(paste0(ratio_js, " > 0.85"), 20)
    ratio <- js(ratio_js)
    expect_gt(ratio, 0.85, label = lab)
    # Fit: the whole forest plot is inside its card, drawn at least at its download width.
    fit <- unlist(js(paste0("(() => { const i = ", img, ", b = i.closest('.mp-plot-box').getBoundingClientRect(), r = i.getBoundingClientRect();",
      " return [r.left - b.left, b.right - r.right, i.naturalWidth / (window.devicePixelRatio || 1)]; })()")))
    expect_gte(fit[[1]], -1, label = lab); expect_gte(fit[[2]], -1, label = lab)
    expect_gte(fit[[3]], 1209, label = lab)
    # 125 % and 150 %: larger, never cut off: the image starts at the left edge
    # of its box, the box scrolls to its full width, and the page itself does
    # not scroll sideways.
    for (zoom in c("125", "150")) {
      js(sprintf("metapropulView.setZoom('%s', false); true", zoom))
      Sys.sleep(1)
      z <- unlist(js(paste0("(() => { const i = ", img, ", box = i.closest('.mp-plot-box'), b = box.getBoundingClientRect(), r = i.getBoundingClientRect(),",
        " t = document.querySelector('body > .mp-main > .tabbable');",
        " return [r.left - b.left, (box.scrollWidth - i.offsetWidth), t.scrollWidth - t.clientWidth, i.offsetWidth >= i.width - 1 ? 1 : 0]; })()")))
      zl <- paste(lab, zoom, "%")
      expect_gte(z[[1]], -1, label = zl)   # not cut off on the left
      expect_gte(z[[2]], -1, label = zl)   # the whole image is reachable by scrolling
      expect_lte(z[[3]], 1, label = zl)    # no sideways page scroll
      expect_equal(z[[4]], 1, label = zl)
    }
    js("metapropulView.setZoom('fit', false); true")

    # View alone: the forest card fills the window on an opaque backdrop; the
    # Customise panel stays in the page (never over the plot).
    # D4.0 Customise: the panel docks at the right of the result, inside the
    # window, and closes again; opening it sets no input (nothing reruns).
    runs <- js("Shiny.shinyapp.$inputValues['meta_analyse-run:shiny.action'] || Shiny.shinyapp.$inputValues['meta_analyse-run']")
    js(paste0(pane, ".querySelector('.mp-results .mp-tb-customise').click(); true"))
    expect_true(wait_for(paste0("(() => { const a = ", pane, ".querySelector('aside.gta-customise'); return !!a && a.offsetParent !== null; })()")), label = lab)
    Sys.sleep(0.5)
    cu <- unlist(js(paste0("(() => { const a = ", pane, ".querySelector('aside.gta-customise').getBoundingClientRect(),",
      " m = ", pane, ".querySelector('.mp-result-main').getBoundingClientRect();",
      " return [a.left - m.right, window.innerWidth - a.right, a.width, document.documentElement.getAttribute('data-td-w') === 'l' ? 360 : 300]; })()")))
    expect_gte(cu[[1]], -1, label = paste(lab, "customise right of result"))
    expect_gte(cu[[2]], -1, label = paste(lab, "customise inside window"))
    expect_equal(cu[[3]], cu[[4]], tolerance = 2, label = paste(lab, "customise width"))
    expect_identical(js("Shiny.shinyapp.$inputValues['meta_analyse-run:shiny.action'] || Shiny.shinyapp.$inputValues['meta_analyse-run']"), runs, label = lab)
    js(paste0(pane, ".querySelector('aside.gta-customise .gta-fig-close').click(); true"))
    expect_true(wait_for(paste0(pane, ".querySelector('aside.gta-customise').offsetParent === null")), label = lab)

    js(paste0(pane, ".querySelector('.mp-results .card .mp-expand').click(); true"))
    expect_true(wait_for("!!document.querySelector('.mp-card-alone')"), label = lab)
    Sys.sleep(0.5)
    al <- unlist(js(paste0("(() => { const c = document.querySelector('.mp-card-alone'), cs = getComputedStyle(c),",
      " i = c.querySelector('.mp-plot-box img'), cu = c.querySelector('.mp-forest-customise'),",
      " ib = i.getBoundingClientRect(), cb = cu ? cu.getBoundingClientRect() : {top: 1e6};",
      " const opaque = /rgb\\(/.test(cs.backgroundColor) && !/rgba\\(.*, 0\\)/.test(cs.backgroundColor) && /^rgb\\(\\d/.test(cs.boxShadow.replace(/^.*?(rgba?\\([^)]*\\)).*$/, '$1')) ? 1 : 0;",
      " return [cs.position === 'fixed' ? 1 : 0, opaque, cb.top - ib.bottom, ib.right - c.getBoundingClientRect().right]; })()")))
    expect_equal(al[[1]], 1, label = paste(lab, "alone fixed"))
    expect_equal(al[[2]], 1, label = paste(lab, "alone opaque"))
    expect_gte(al[[3]], 0, label = paste(lab, "customise not over the plot"))
    expect_lte(al[[4]], 1, label = paste(lab, "plot inside card"))
    js("document.dispatchEvent(new KeyboardEvent('keydown', {key: 'Escape', bubbles: true})); true")
    expect_true(wait_for("!document.querySelector('.mp-card-alone')"), label = lab)

    # The setup panel is still open after Run (no automatic collapse).
    expect_false(js("document.documentElement.classList.contains('mp-focus')"), label = lab)
    expect_true(js(paste0(pane, ".querySelector('.mp-setup').offsetParent !== null")), label = lab)

    # Ctrl+Shift+F hides the setup and is remembered across a reload.
    js("document.dispatchEvent(new KeyboardEvent('keydown', {key: 'F', code: 'KeyF', ctrlKey: true, shiftKey: true, bubbles: true})); true")
    expect_true(js("document.documentElement.classList.contains('mp-focus')"), label = lab)
    expect_true(js(paste0(pane, ".querySelector('.mp-setup').offsetParent === null")), label = lab)
    open_app()
    expect_true(js("document.documentElement.classList.contains('mp-focus')"), label = lab)
    js(paste0(pane, ".querySelector('.gta-tb-focus').click(); true"))
    expect_false(js("document.documentElement.classList.contains('mp-focus')"), label = lab)
  }
})

# ---- Forest previews: drawn at the download size, never cropped ---------------
test_that("forest previews are drawn at their natural size and grow with a wide card", {
  skip_if_not_installed("shiny")
  fake <- function(card, ratio = 1) list(ns = function(id) paste0("m-", id),
    clientData = stats::setNames(list(card, ratio), c("output_m-forest_width", "pixelratio")))
  draw <- function() graphics::plot(1:3)
  narrow <- metapropul:::.mp_forest_image(draw, 700, fake(958), "forest", width_in = 11, res = 110)
  on.exit(unlink(narrow$src), add = TRUE)
  expect_identical(narrow$width, 1210)        # natural: scaled down on screen, not cropped
  expect_identical(narrow$height, 700)
  expect_true(file.exists(narrow$src))
  expect_identical(narrow$class, "mp-plot-img")
  wide <- metapropul:::.mp_forest_image(draw, 700, fake(1800), "forest")
  on.exit(unlink(wide$src), add = TRUE)
  expect_identical(wide$width, 1800)          # a wide card is used: the same figure, enlarged
  expect_identical(wide$height, round(700 * 1800 / 1210))
  huge <- metapropul:::.mp_forest_image(draw, 700, fake(4000, 2), "forest")
  on.exit(unlink(huge$src), add = TRUE)
  expect_identical(huge$width, 1936)          # up to 1.6 times the natural width
  expect_true(startsWith(normalizePath(huge$src), normalizePath(tempdir())))
  unknown <- metapropul:::.mp_forest_image(draw, 700, list(ns = function(id) id, clientData = list()), "forest")
  on.exit(unlink(unknown$src), add = TRUE)
  expect_identical(unknown$width, 1210)
  # Only GUI code draws previews this way; the exported plotting API is untouched.
  css <- read_text("www", "metapropul.css")
  expect_match(css, '[data-mp-zoom="fit"] .mp-plot-box img', fixed = TRUE)
  expect_match(css, ".mp-plot-box { width: 100%; max-width: 100%; overflow-x: auto;", fixed = TRUE)
})

# ---- Host contract (Ondru) ---------------------------------------------------
test_that("metapropul_app() keeps its positional arguments and adds named host arguments", {
  args <- names(formals(metapropul::metapropul_app))
  expect_identical(args[1:5], c("viewer", "launch.browser", "host", "port", "..."))
  expect_identical(args[6:10], c("data", "profile", "theme", "output_dir", "on_result"))
  expect_error(metapropul::metapropul_app(data = 1:3), "'data' must be a data frame")
  expect_error(metapropul::metapropul_app(on_result = "x"), "'on_result' must be a function")
})

test_that("the interface text lives in one table", {
  expect_type(metapropul:::.mp_strings, "list")
  expect_true(all(vapply(metapropul:::.mp_strings, is.character, logical(1))))
  expect_identical(metapropul:::.mp_text("status_rows", "bcg", 13L), "bcg · 13 rows")
  expect_error(metapropul:::.mp_text("no_such_key"), "Unknown interface text key")
  app <- read_text("app.R")
  for (s in c('"How to read the results"', '"Start over"', '"Close app"', '"Focus results"', '"Not fitted"')) {
    expect_false(grepl(s, app, fixed = TRUE), label = s)
  }
  js <- read_text("www", "metapropul.js")
  expect_match(js, "host.text", fixed = TRUE)
})

test_that("a host's data frame opens in the Data stage without an upload", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib")
  host_data <- list(data = metapropul::dat_bcg, name = "trial_data")
  ui <- as.character(metapropul:::.mp_data_ui("meta_data", examples = metapropul:::.mp_examples(),
    structures = metapropul:::.mp_structures("meta"), host_data = host_data))
  expect_match(ui, "Data from the host application", fixed = TRUE)
  expect_match(ui, 'value="host" checked', fixed = TRUE)
  expect_match(ui, 'value="upload"', fixed = TRUE)   # upload stays available
  shiny::testServer(metapropul:::.mp_data_server, args = list(structures = metapropul:::.mp_structures("meta"),
    examples = metapropul:::.mp_examples(), symbol = "my_data", host_data = host_data), {
    session$setInputs(source = "host")
    expect_match(as.character(output$dataset_line$html), "trial_data", fixed = TRUE)
  })
})

test_that("each completed result reaches the host at once; files are optional and written separately", {
  skip_on_cran()
  skip_if_not_installed("shiny"); skip_if_not_installed("bslib"); skip_if_not_installed("gt")
  out <- file.path(tempdir(), "mp-host-test")
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  info <- NULL; files <- NULL; none <- "unset"
  host <- function(input, output, session) {
    records <- shiny::reactiveValues(list = list(), after = list(), style = list())
    session$userData$goto_stage <- function(stage) NULL
    data <- metapropul:::.mp_data_server("meta_data", structures = metapropul:::.mp_structures("meta"),
      examples = metapropul:::.mp_examples(), symbol = "my_data", row_noun = "rows")
    metapropul:::.mp_analyse_server("meta_analyse", data = data, records = records, symbol = "my_data")
    NULL
  }
  shiny::testServer(host, {
    session$setInputs(`meta_data-source` = "example", `meta_data-example` = "bcg_proportion",
      `meta_data-structure` = "prop_counts")
    session$setInputs(`meta_analyse-run` = 1)
    recs <- shiny::isolate(records$list)
    after <- shiny::isolate(records$after)
    # Immediate: code and settings, nothing re-run, no files.
    elapsed <- system.time(info <<- metapropul:::.mp_host_result(recs[["fit"]], recs, after, mode = "meta"))[["elapsed"]]
    expect_lt(elapsed, 2)
    # Without output_dir no background job is started.
    none <<- metapropul:::.mp_host_files_start(recs[["fit"]], recs, after, output_dir = NULL)
    # The routine the background process runs, here in-process.
    files <<- metapropul:::.mp_host_write_files(list(records = metapropul:::.mp_host_subset(recs[["fit"]], recs, after),
      mode = "meta", dir = out, import_code = NULL))
  })
  expect_identical(info$event, "result")
  expect_identical(info$id, "fit")
  expect_match(info$code, "meta_prop(", fixed = TRUE)
  expect_length(info$files, 0L)
  expect_false(any(vapply(info$settings, function(x) is.data.frame(x) || is.object(x), logical(1))))
  expect_null(none)
  expect_true(all(file.exists(files)))
  # The primary result's code draws the forest plot: PDF and PNG.
  expect_true(any(grepl("\\.png$", files)) && any(grepl("\\.pdf$", files)))
  expect_true(all(startsWith(normalizePath(files), normalizePath(out))))
})

test_that("inside a host the app has no Close button and never stops R by itself", {
  app <- read_text("app.R")
  expect_match(app, 'if (!identical(mp_internal(".mp_app_profile")(), "ondru"))', fixed = TRUE)
  expect_false(grepl("\\bquit\\(|\\bq\\(", app))
  expect_false(grepl("https?://", read_text("www", "metapropul.js")))
  expect_false(grepl("https?://", read_text("www", "metapropul.css")))
})
