# metapropul graphical interface.
#
# Hierarchy: product -> evidence-synthesis mode -> stage -> method ->
# specification -> result -> contextual tools.
#
# This file is the shell: design tokens, the top bar (brand, mode switch,
# actions), the per-mode stage navigation, the status strip and the stage
# pages. The stages themselves are Shiny modules in the package namespace
# (R/gui-mod-*.R); every result they produce is a frozen run record carrying
# the complete engine arguments and the R code that reproduces it
# (R/gui-code.R). The interface implements no statistics of its own.

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
})

`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x
mp_internal <- function(name) getFromNamespace(name, "metapropul")
# Interface text comes from one table (R/gui-strings.R), ready for translation.
txt <- mp_internal(".mp_text")
# Data handed over by a host application (metapropul_app(data = )), or NULL.
host_data <- mp_internal(".mp_host_data")()

# ---- Design tokens (GT family identity, implemented natively in bslib) ------
mp_theme <- bs_theme(
  version = 5,
  preset = "shiny",
  # GT Analysis shared design tokens (D3.0): the same values as the GT
  # Regression and GT Stats shells (--gta-*), so the three apps read as one.
  bg = "#FFFFFF", fg = "#2C2D2B",
  primary = "#2F5D50", secondary = "#6A6C67", success = "#2F5D50",
  warning = "#9A5B0B", danger = "#A1362A", info = "#2F5D50",
  base_font = font_collection("-apple-system", "BlinkMacSystemFont", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
  heading_font = font_collection("-apple-system", "BlinkMacSystemFont", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
  code_font = font_collection("Menlo", "Consolas", "Liberation Mono", "monospace"),
  "font-size-base" = "0.8125rem",
  "line-height-base" = 1.45,
  "border-color" = "#E1E2DD",
  "border-radius" = "4px",
  "border-radius-sm" = "3px",
  "border-radius-lg" = "6px",
  "card-border-color" = "#E1E2DD",
  "card-cap-bg" = "#FFFFFF",
  "input-border-color" = "#C8C9C4",
  "input-focus-border-color" = "#2F5D50",
  "focus-ring-color" = "rgba(47, 93, 80, .35)",
  "btn-font-weight" = 600
)

# ---- Modes and stages -------------------------------------------------------
modes <- list(
  meta = list(
    label = txt("mode_meta"),
    stages = c(data = txt("stage_data"), analyse = txt("stage_analyse"), explore = txt("stage_explore"),
      assess = txt("stage_assess"), report = txt("stage_report")),
    # Stages that require a fitted primary model before they open.
    requires_fit = c("explore", "assess", "report")
  ),
  umbrella = list(
    label = txt("mode_umbrella"),
    stages = c(data = txt("stage_data"), build = txt("stage_build"), assess = txt("stage_assess"), report = txt("stage_report")),
    requires_fit = c("assess", "report")
  )
)


# ---- UI helpers (component vocabulary) --------------------------------------
help_icon <- function(text, title = "How to read this") {
  popover(
    tags$span(class = "mp-help-icon", icon("circle-info"), `aria-label` = title),
    text, title = title, placement = "right"
  )
}

card_tools <- function(key, code = TRUE, export = TRUE) {
  div(class = "mp-card-tools",
    if (code) actionButton(paste0("code_", key), "Code",
      class = "btn btn-outline-secondary btn-sm", disabled = "disabled"),
    if (export) actionButton(paste0("export_", key), "Export",
      class = "btn btn-outline-secondary btn-sm", disabled = "disabled")
  )
}

result_card <- function(title, ..., help = NULL, tools = TRUE) {
  key <- gsub("[^a-z0-9]+", "_", tolower(title))
  if (isTRUE(tools)) tools <- card_tools(key)
  if (isFALSE(tools)) tools <- NULL
  card(
    card_header(div(class = "mp-card-header-row",
      span(title, if (!is.null(help)) help_icon(help)), tools)),
    ...
  )
}

empty_state <- function(title, text) {
  div(class = "mp-empty", div(class = "mp-empty-title", title), div(text))
}

page_frame <- function(title, ..., fill = FALSE) {
  div(class = paste("mp-page", if (fill) "mp-page-fill"), h1(class = "mp-page-title", title), ...)
}

# ---- Stage placeholders -----------------------------------------------------
meta_structures <- mp_internal(".mp_structures")("meta")
umbrella_structures <- mp_internal(".mp_structures")("umbrella")
meta_examples <- mp_internal(".mp_examples")()
umbrella_examples <- mp_internal(".mp_examples")("umbrella")
data_ui <- mp_internal(".mp_data_ui")

meta_data_page <- page_frame(txt("stage_data"), fill = TRUE,
  data_ui("meta_data", examples = meta_examples, structures = meta_structures, row_noun = "rows",
    host_data = host_data)
)

analyse_ui <- mp_internal(".mp_analyse_ui")
meta_analyse_page <- page_frame(txt("stage_analyse"), analyse_ui("meta_analyse"))

umbrella_data_page <- page_frame(txt("stage_data"), fill = TRUE,
  p(class = "mp-note", txt("umbrella_data_note")),
  navset_underline(
    id = "umbrella_datasets",
    nav_panel(txt("umbrella_tab_reviews"), data_ui("umbrella_reviews", examples = umbrella_examples["umbrella_reviews"],
      structures = umbrella_structures[1], fixed_structure = "umbrella_reviews", row_noun = "results")),
    nav_panel(txt("umbrella_tab_overlap"), data_ui("umbrella_overlap", examples = umbrella_examples["umbrella_overlap"],
      structures = umbrella_structures[2], fixed_structure = "umbrella_overlap", row_noun = "memberships")),
    nav_panel(txt("umbrella_tab_primary"), data_ui("umbrella_primary", examples = umbrella_examples["umbrella_primary"],
      structures = umbrella_structures[3], fixed_structure = "umbrella_primary", row_noun = "studies"))
  )
)

umbrella_build_page <- page_frame(txt("stage_build"), mp_internal(".mp_umbrella_build_ui")("umbrella_build"))

# ---- Page assembly ----------------------------------------------------------
ui <- page_fillable(
  theme = mp_theme,
  padding = 0, gap = 0,
  title = txt("app_title"),
  tags$head(
    # A per-launch query defeats stale cached stylesheets in RStudio's dialog
    # and Viewer pane after the package is updated.
    # Think Denominator GUI standard D4.0: the shared design tokens (verbatim
    # from the reference kit), then the app's own styles and its D4.0 layer.
    tags$script(HTML("document.documentElement.classList.add('gta-shell');")),
    tags$link(rel = "stylesheet", type = "text/css",
      href = paste0("td-d4-tokens.css?v=", as.integer(Sys.time()))),
    tags$link(rel = "stylesheet", type = "text/css",
      href = paste0("metapropul.css?v=", as.integer(Sys.time()))),
    tags$link(rel = "stylesheet", type = "text/css",
      href = paste0("metapropul-d4.css?v=", as.integer(Sys.time()))),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    # Display settings chosen by the host (profile, theme, top bar); the view
    # script applies them, then focus mode, zoom and "view alone". All of this
    # stays in the browser: none of it reaches R or the exported files.
    tags$script(HTML(mp_internal(".mp_app_host_js")())),
    tags$script(src = paste0("metapropul.js?v=", as.integer(Sys.time()))),
    tags$script(src = paste0("metapropul-d4.js?v=", as.integer(Sys.time()))),
    tags$script(HTML("$(function(){Shiny.addCustomMessageHandler('mp-toggle-choice', function(m){var el=document.querySelector('.mp-choice[data-choice=\"'+m.id+'\"]'); if(el){el.classList.toggle('mp-choice-hidden', !m.show);}}); Shiny.addCustomMessageHandler('mp-scroll-to', function(m){var el=document.getElementById(m.id); if(el){el.scrollIntoView({behavior:'smooth', block:'start'});}}); $(document).on('keydown', 'input, select', function(e){ if(e.key==='Enter' && !$(this).closest('.selectize-control').length){ var cust=$(this).closest('.gta-customise'); var btn=cust.length ? cust.find('.gta-fig-apply').first() : $(this).closest('.mp-page').find('.mp-ready .btn-primary:not([disabled])').first(); if(btn.length){ btn.trigger('click'); e.preventDefault(); } } }); $(document).on('keydown', function(e){ if(e.key==='Escape'){ document.querySelectorAll('.popover.show').forEach(function(p){ var t=document.querySelector('[aria-describedby=\"'+p.id+'\"]'); if(t && window.bootstrap){ var i=bootstrap.Popover.getInstance(t); if(i) i.hide(); } }); } });});"))
  ),
  tags$header(class = "mp-topbar",
    div(class = "mp-topbar-row",
      tags$a(class = "mp-brand", href = "#",
        span(class = "mp-brand-name", txt("app_title")), span(class = "mp-badge", txt("app_badge"))),
      uiOutput("mode_switch", inline = TRUE),
      div(class = "mp-topbar-actions",
        actionButton("help", span(class = "mp-btn-label", txt("help")), icon = icon("circle-question"),
          class = "btn btn-outline-secondary btn-sm", title = txt("help")),
        actionButton("start_over", span(class = "mp-btn-label", txt("start_over")), icon = icon("rotate-left"),
          class = "btn btn-outline-secondary btn-sm", title = txt("start_over")),
        # Not rendered for a host (Ondru) that owns the window and the R process.
        if (!identical(mp_internal(".mp_app_profile")(), "ondru"))
          actionButton("close_app", span(class = "mp-btn-label", txt("close_app")), icon = icon("power-off"),
            class = "btn btn-outline-secondary btn-sm btn-close-app", title = txt("close_app"))
      )
    )
  ),
  tags$nav(class = "mp-stagebar", `aria-label` = txt("aria_stages"),
    div(class = "mp-stagebar-row",
      uiOutput("stage_nav")
    )
  ),
  div(class = "mp-statusbar", uiOutput("status_strip")),
  # The workspace: its width sets the D4.0 breakpoints (data-td-w).
  div(class = "mp-main gtw-main", navset_hidden(
    id = "pages",
    nav_panel_hidden("meta_data", meta_data_page),
    nav_panel_hidden("meta_analyse", meta_analyse_page),
    nav_panel_hidden("meta_explore", page_frame("Explore", mp_internal(".mp_explore_ui")("meta_explore"))),
    nav_panel_hidden("meta_assess", page_frame("Assess", mp_internal(".mp_assess_ui")("meta_assess"))),
    nav_panel_hidden("meta_report", page_frame("Report", mp_internal(".mp_report_ui")("meta_report"))),
    nav_panel_hidden("umbrella_data", umbrella_data_page),
    nav_panel_hidden("umbrella_build", umbrella_build_page),
    nav_panel_hidden("umbrella_assess", page_frame("Assess", mp_internal(".mp_umbrella_assess_ui")("umbrella_assess"))),
    nav_panel_hidden("umbrella_report", page_frame("Report", mp_internal(".mp_report_ui")("umbrella_report")))
  ))
)

# ---- Server -----------------------------------------------------------------
server <- function(input, output, session) {
  state <- reactiveValues(
    mode = "meta",
    stage = list(meta = "data", umbrella = "data"),
    fitted = list(meta = FALSE, umbrella = FALSE),
    dataset = list(meta = NULL, umbrella = NULL)  # kept for M2: last fitted dataset name
  )

  current_stage <- reactive(state$stage[[state$mode]])

  # ---- Data stage (M1): one module instance per dataset, per mode ----------
  # Each mode keeps its own imported data and mappings; switching mode never
  # reinterprets one mode's dataset as the other's evidence unit.
  data_server <- mp_internal(".mp_data_server")
  data <- list(
    meta = data_server("meta_data", structures = meta_structures, examples = meta_examples,
      symbol = "my_data", row_noun = "rows", host_data = host_data),
    umbrella_reviews = data_server("umbrella_reviews", structures = umbrella_structures[1],
      examples = umbrella_examples["umbrella_reviews"],
      fixed_structure = "umbrella_reviews", symbol = "umbrella_data", row_noun = "results"),
    umbrella_overlap = data_server("umbrella_overlap", structures = umbrella_structures[2],
      examples = umbrella_examples["umbrella_overlap"],
      fixed_structure = "umbrella_overlap", symbol = "overlap_data", row_noun = "memberships"),
    umbrella_primary = data_server("umbrella_primary", structures = umbrella_structures[3],
      examples = umbrella_examples["umbrella_primary"],
      fixed_structure = "umbrella_primary", symbol = "primary_data", row_noun = "studies")
  )

  # ---- Run records (M0 infrastructure) and the Analyse stage (M2) -----------
  records <- reactiveValues(list = list(), after = list(), style = list())
  session$userData$goto_stage <- function(stage) {
    st <- state$stage; st[[state$mode]] <- stage; state$stage <- st
  }
  analyse <- mp_internal(".mp_analyse_server")("meta_analyse", data = data$meta,
    records = records, symbol = "my_data")
  explore <- mp_internal(".mp_explore_server")("meta_explore", records = records, symbol = "my_data")
  assess <- mp_internal(".mp_assess_server")("meta_assess", records = records, symbol = "my_data")
  # ---- Umbrella review (M5): Build and Assess share the same record list; the
  # two modes never share a record id, so each mode's graph stays its own.
  build <- mp_internal(".mp_umbrella_build_server")("umbrella_build", data = data$umbrella_reviews,
    records = records, symbol = "umbrella_data")
  umbrella_assess <- mp_internal(".mp_umbrella_assess_server")("umbrella_assess",
    data = list(reviews = data$umbrella_reviews, overlap = data$umbrella_overlap, primary = data$umbrella_primary),
    records = records)
  # ---- Report (M6): session script, Quarto document, inventory, versions ----
  import_code_for <- function(servers) function() {
    codes <- lapply(servers, function(srv) { rec <- srv$record(); if (is.null(rec)) NULL else rec$code })
    codes <- Filter(Negate(is.null), codes)
    if (!length(codes)) NULL else paste(unlist(codes), collapse = "\n")
  }
  mp_internal(".mp_report_server")("meta_report", mode = "meta", records = records,
    import_code = import_code_for(list(data$meta)))
  mp_internal(".mp_report_server")("umbrella_report", mode = "umbrella", records = records,
    import_code = import_code_for(list(data$umbrella_reviews, data$umbrella_overlap, data$umbrella_primary)))
  observe({
    fitted <- state$fitted
    fitted$meta <- isTRUE(analyse$fitted())
    fitted$umbrella <- isTRUE(build$built())
    if (!identical(fitted, state$fitted)) state$fitted <- fitted
  })

  # Summary of the current mode's data for the status strip.
  data_summary <- reactive({
    if (identical(state$mode, "meta")) {
      d <- data$meta$dataset(); insp <- data$meta$inspection()
      list(
        text = if (is.null(d)) txt("status_none_loaded") else txt("status_rows", d$name, d$rows),
        mapping = if (is.null(insp)) NULL else if (insp$ready) txt("status_all_mapped") else
          txt("status_unmapped", length(insp$unmapped), if (length(insp$unmapped) == 1L) "" else "s")
      )
    } else {
      d <- data$umbrella_reviews$dataset(); insp <- data$umbrella_reviews$inspection()
      extras <- sum(!is.null(data$umbrella_overlap$dataset()), !is.null(data$umbrella_primary$dataset()))
      list(
        text = if (is.null(d)) txt("status_no_reviews") else txt("status_results", d$name, d$rows,
          if (extras) txt("status_optional_files", extras, if (extras == 1L) "" else "s") else ""),
        mapping = if (is.null(insp)) NULL else if (insp$ready) txt("status_all_mapped") else
          txt("status_unmapped", length(insp$unmapped), if (length(insp$unmapped) == 1L) "" else "s")
      )
    }
  })

  output$mode_switch <- renderUI({
    div(class = "mp-modes", role = "tablist",
      lapply(names(modes), function(key) {
        tags$button(
          class = paste("mp-mode", if (identical(key, state$mode)) "active"),
          type = "button", role = "tab",
          `aria-selected` = if (identical(key, state$mode)) "true" else "false",
          onclick = sprintf("Shiny.setInputValue('mode_click', '%s', {priority: 'event'})", key),
          modes[[key]]$label
        )
      })
    )
  })

  observeEvent(input$mode_click, {
    state$mode <- input$mode_click
  })

  output$stage_nav <- renderUI({
    mode <- modes[[state$mode]]
    stages <- names(mode$stages)
    active_index <- match(current_stage(), stages)
    div(class = "mp-stages", role = "tablist",
      lapply(seq_along(stages), function(i) {
        key <- stages[[i]]
        locked <- key %in% mode$requires_fit && !isTRUE(state$fitted[[state$mode]])
        classes <- c("mp-stage",
          if (identical(key, current_stage())) "active",
          if (i < active_index && !locked) "done",
          if (locked) "disabled")
        button <- tags$button(
          class = paste(classes, collapse = " "), type = "button", role = "tab",
          `aria-selected` = if (identical(key, current_stage())) "true" else "false",
          `aria-disabled` = if (locked) "true" else NULL,
          onclick = if (!locked) sprintf(
            "Shiny.setInputValue('stage_click', '%s', {priority: 'event'})", key),
          span(class = "mp-stage-n", i), mode$stages[[key]]
        )
        if (locked) tooltip(button, if (identical(state$mode, "meta")) txt("locked_meta") else txt("locked_umbrella")) else button
      })
    )
  })

  observeEvent(input$stage_click, {
    stage <- state$stage
    stage[[state$mode]] <- input$stage_click
    state$stage <- stage
  })

  observe({
    nav_select("pages", paste(state$mode, current_stage(), sep = "_"), session = session)
  })

  output$status_strip <- renderUI({
    summary <- data_summary()
    fitted <- isTRUE(state$fitted[[state$mode]])
    div(class = "mp-status-strip",
      span(txt("status_mode"), strong(modes[[state$mode]]$label)),
      span(txt("status_data"), strong(summary$text)),
      if (!is.null(summary$mapping)) span(txt("status_mapping"), strong(summary$mapping)),
      span(span(class = paste("mp-dot", if (fitted) if ((identical(state$mode, "meta") && isTRUE(analyse$changed())) ||
            (identical(state$mode, "umbrella") && isTRUE(build$changed()))) "stale" else "fitted")),
        if (fitted) {
          if (identical(state$mode, "meta")) {
            rec <- analyse$record()
            paste0(txt("status_fitted", mp_internal(".mp_spec_line")(rec$structure, rec$values, rec$value$meta$k)),
              if (isTRUE(analyse$changed())) txt("status_changed_run") else "")
          } else {
            rec <- build$record()
            paste0(txt("status_built", mp_internal(".mp_umbrella_headline")(rec$value)),
              if (isTRUE(build$changed())) txt("status_changed_build") else "")
          }
        } else if (identical(state$mode, "meta")) txt("status_not_fitted") else txt("status_not_built")),
      if (!fitted) span(class = "mp-note mp-status-hint", if (identical(state$mode, "meta"))
        txt("status_hint_meta") else txt("status_hint_umbrella"))
    )
  })

  # Focus mode hides the bars that hold these outputs; keep them rendered so
  # the navigation is there the moment Focus is left (Shiny does not render
  # hidden outputs).
  for (id in c("mode_switch", "stage_nav", "status_strip")) outputOptions(output, id, suspendWhenHidden = FALSE)

  observeEvent(input$start_over, {
    showModal(modalDialog(
      title = txt("start_over_title"),
      txt("start_over_body"),
      footer = tagList(modalButton(txt("cancel")),
        actionButton("confirm_reset", txt("start_over"), class = "btn-primary")),
      easyClose = TRUE
    ))
  })
  observeEvent(input$confirm_reset, {
    removeModal()
    session$reload()
  })
  observeEvent(input$help, showModal(modalDialog(
    title = txt("help"), size = "l", easyClose = TRUE, footer = modalButton(txt("close")),
    mp_internal(".mp_help_content")()
  )))
  # Close stops this app (runApp() returns); it never quits R. Inside a host
  # (Ondru) the button is not shown and the host decides when the app ends.
  observeEvent(input$close_app, {
    if (!identical(mp_internal(".mp_app_profile")(), "ondru")) shiny::stopApp(invisible(NULL))
  })

  # ---- Results for a host application ---------------------------------------
  # Each completed result (a run record that succeeded and is current) is
  # reported once to metapropul_app(on_result = ), at once: the code that
  # produced it with its upstream steps, and its settings without the data.
  # When the host gave output_dir, the figures and tables are then written by
  # a separate R process and reported in a second call (event = "files"), so
  # the app never waits for them.
  on_result <- mp_internal(".mp_host_get")("on_result")
  if (is.function(on_result)) {
    reported <- character()
    notify <- function(info) tryCatch(on_result(info), error = function(e)
      warning("metapropul: the host's on_result callback failed: ", conditionMessage(e), call. = FALSE))
    watch_files <- function(handle, info) {
      files <- mp_internal(".mp_host_files_poll")(handle)
      if (is.null(files)) later::later(function() watch_files(handle, info), 0.5)
      else { info$event <- "files"; info$files <- files; notify(info) }
    }
    observe({
      recs <- records$list
      for (rec in recs) {
        if (!isTRUE(rec$ok) || isTRUE(rec$stale) || identical(rec$stage, "data")) next
        stamp <- paste(rec$id, format(rec$created, "%Y%m%d%H%M%OS6"))
        if (stamp %in% reported) next
        reported <<- c(reported, stamp)
        isolate({
          import_code <- import_code_for(if (identical(state$mode, "meta")) list(data$meta) else
            list(data$umbrella_reviews, data$umbrella_overlap, data$umbrella_primary))()
          info <- tryCatch(mp_internal(".mp_host_result")(rec, records$list, records$after,
            mode = state$mode, import_code = import_code), error = function(e) NULL)
          if (!is.null(info)) {
            notify(info)
            handle <- tryCatch(mp_internal(".mp_host_files_start")(rec, records$list, records$after,
              mode = state$mode, import_code = import_code), error = function(e) NULL)
            if (!is.null(handle)) later::later(function() watch_files(handle, info), 0.5)
          }
        })
      }
    })
  }
}

shinyApp(ui, server)
