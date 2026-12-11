# Shiny module for the D3 Explore stage (M3).
#
# choose exploration -> required input -> optional settings ->
# "Ready \u00b7 based on current primary analysis" -> Run -> result.
# Every result is a frozen run record that references the primary run it was
# derived from; when the primary analysis is re-run the M0 dependency
# mechanism marks Explore records stale and they leave the current view.

mp_fun <- function(name) getExportedValue("metapropul", name)

#' @keywords internal
#' @noRd
.mp_explore_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    bslib::card(
      class = "mp-explore-card mp-setup",
      shiny::uiOutput(ns("parent_line")),
      shiny::uiOutput(ns("method_selector")),
      shiny::uiOutput(ns("panel"))
    ),
    shiny::div(class = "mp-results", shiny::uiOutput(ns("result")))
  )
}

#' @keywords internal
#' @noRd
.mp_explore_server <- function(id, records, symbol = "my_data") {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    methods <- .mp_explore_methods()
    method <- shiny::reactiveVal("subgroups")
    errors <- shiny::reactiveValues(subgroups = NULL, metareg = NULL, influence = NULL)
    record_ids <- c(subgroups = "sub", metareg = "reg", influence = "influence")

    # Re-emitted only when the primary run itself changes, so adding Explore
    # records never re-renders the input panel.
    parent <- shiny::reactiveVal(NULL)
    shiny::observe({
      rec <- records$list[["fit"]]
      rec <- if (is.null(rec) || !isTRUE(rec$ok)) NULL else rec
      old <- shiny::isolate(parent())
      if (!identical(rec$created, old$created)) parent(rec)
    })
    availability <- shiny::reactive(.mp_explore_availability(parent()))
    candidates <- shiny::reactive({ p <- parent(); if (is.null(p)) character() else .mp_explore_candidates(p) })

    current <- function(m) {
      rec <- records$list[[record_ids[[m]]]]
      if (is.null(rec) || !isTRUE(rec$ok)) NULL else rec
    }

    shiny::observeEvent(input$method_click, method(input$method_click))

    # ---- Parent line and method selector --------------------------------------
    output$parent_line <- shiny::renderUI({
      p <- parent()
      if (is.null(p)) return(shiny::div(class = "mp-inherited",
        shiny::p(class = "mp-note", "Explore interrogates the fitted primary analysis. Run it in Analyse first.")))
      shiny::div(class = "mp-inherited",
        shiny::div(class = "mp-inherited-line",
          shiny::span(class = "mp-note", "Based on the primary analysis "),
          shiny::span(class = "mp-inherited-structure",
            .mp_spec_line(p$structure, p$values, p$value$meta$k)),
          shiny::span(class = "mp-note", sprintf(" \u00b7 run %s", format(p$created, "%H:%M:%S")))
        )
      )
    })

    output$method_selector <- shiny::renderUI({
      av <- availability()
      shiny::div(class = "mp-method-selector", role = "tablist",
        lapply(names(methods), function(m) {
          ok <- isTRUE(av[[m]]$available)
          btn <- shiny::tags$button(type = "button", role = "tab",
            class = paste("mp-method", if (identical(m, method())) "active", if (!ok) "mp-method-disabled"),
            `aria-selected` = if (identical(m, method())) "true" else "false",
            onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("method_click"), m),
            methods[[m]]$label,
            if (!is.null(current(m)) && !isTRUE(records$list[[record_ids[[m]]]]$stale)) shiny::span(class = "mp-method-dot"))
          if (!ok && !is.null(av[[m]]$reason)) bslib::tooltip(btn, av[[m]]$reason) else btn
        }))
    })

    # ---- Panels ---------------------------------------------------------------
    ready_line <- function(ready, text, run_id = NULL, error = NULL, previous = FALSE) {
      shiny::tagList(
        shiny::div(class = paste("mp-ready", if (ready) "is-ready"),
          shiny::span(class = "mp-ready-text", shiny::span(class = "mp-dot"),
            if (ready) shiny::icon("check"), text),
          if (!is.null(run_id)) shiny::actionButton(ns(run_id), "Run", icon = shiny::icon("play"), class = "btn-primary",
            disabled = if (ready) NULL else "disabled")),
        if (!is.null(error)) shiny::div(class = "mp-error",
          shiny::strong("Could not be completed: "), error,
          if (previous) shiny::span(class = "mp-note", " The previous result below is unchanged."))
      )
    }
    help_icon <- function(text, title) bslib::popover(
      shiny::span(class = "mp-help-icon", shiny::icon("circle-info")), text, title = title)

    output$panel <- shiny::renderUI({
      p <- parent(); av <- availability(); m <- method()
      if (is.null(p)) return(NULL)
      info <- methods[[m]]
      header <- shiny::div(class = "mp-explore-question", info$question, help_icon(info$help, info$label))
      if (!isTRUE(av[[m]]$available)) {
        return(shiny::tagList(header, shiny::div(class = "mp-warning", av[[m]]$reason)))
      }
      body <- switch(m,
        subgroups = {
          if (isTRUE(av$subgroups$inherited)) {
            shiny::tagList(
              shiny::div(class = "mp-status", sprintf(
                "The primary analysis already includes the subgroup column \u2018%s\u2019 (mapped in Data); its subgroup results are shown below. To explore a different column, change the Subgroup mapping in Data and run the primary analysis again.",
                av$subgroups$column)))
          } else {
            shiny::tagList(
              shiny::div(class = "mp-choice-row",
                shiny::div(class = "mp-choice",
                  shiny::selectInput(ns("subgroup_column"), "Subgroup column",
                    .mp_subgroup_choices(parent()$engine_args$data, candidates()),
                    selected = shiny::isolate(input$subgroup_column) %||% "", width = "100%"))),
              shiny::uiOutput(ns("subgroups_ready"))
            )
          }
        },
        metareg = shiny::tagList(
          shiny::div(class = "mp-choice-row",
            shiny::div(class = "mp-choice mp-choice-wide",
              shiny::selectizeInput(ns("moderators"), "Moderators", choices = candidates(),
                selected = shiny::isolate(input$moderators), multiple = TRUE, width = "100%",
                options = list(placeholder = "Choose one or more columns"))),
            shiny::uiOutput(ns("metareg_interaction")),
            bslib::popover(
              .mp_options_button(ns("metareg_options")),
              shiny::div(class = "mp-choice-group mp-choice-group-options",
                shiny::uiOutput(ns("metareg_reference")),
                shiny::uiOutput(ns("metareg_numeric")),
                shiny::radioButtons(ns("reg_test"), "Inference", c("Wald z" = "z", "Knapp\u2013Hartung" = "knha"),
                  selected = shiny::isolate(input$reg_test) %||% "z", inline = TRUE),
                shiny::numericInput(ns("min_studies"), "Minimum studies per parameter",
                  shiny::isolate(input$min_studies) %||% 10, min = 2, step = 1)),
              title = "Options", placement = "bottom")
          ),
          shiny::uiOutput(ns("metareg_ready"))
        ),
        influence = shiny::tagList(
          shiny::p(class = "mp-note", "Leave-one-out, cumulative and Baujat diagnostics are computed from the primary analysis; no further input is needed."),
          shiny::uiOutput(ns("influence_ready"))
        )
      )
      shiny::tagList(header, body)
    })

    # Subgroups
    output$subgroups_ready <- shiny::renderUI({
      column <- input$subgroup_column %||% ""
      rec <- current("subgroups")
      ready_line(nzchar(column),
        if (nzchar(column)) sprintf("Ready \u00b7 subgroups by %s \u00b7 based on the current primary analysis", column)
        else "Choose a subgroup column.",
        "run_subgroups", errors$subgroups, previous = !is.null(rec))
    })

    # Meta-regression
    selected_moderators <- shiny::reactive({
      m <- input$moderators; m <- m[nzchar(m %||% "")]
      intersect(m, candidates())
    })
    output$metareg_interaction <- shiny::renderUI({
      if (length(selected_moderators()) != 2L) return(NULL)
      shiny::div(class = "mp-choice",
        shiny::checkboxInput(ns("interaction"), "Include their interaction",
          value = isTRUE(shiny::isolate(input$interaction))))
    })
    output$metareg_reference <- shiny::renderUI({
      p <- parent(); mods <- selected_moderators()
      items <- lapply(mods, function(m) {
        lv <- .mp_moderator_levels(p$engine_args$data, m)
        if (is.null(lv)) return(NULL)
        shiny::selectInput(ns(paste0("ref_", make.names(m))), sprintf("Reference level \u00b7 %s", m),
          lv, selected = shiny::isolate(input[[paste0("ref_", make.names(m))]]) %||% lv[[1L]])
      })
      items <- Filter(Negate(is.null), items)
      if (!length(items)) return(NULL)
      shiny::tagList(shiny::div(class = "mp-role-group-title", "Categorical moderators"), items)
    })
    output$metareg_numeric <- shiny::renderUI({
      p <- parent(); mods <- selected_moderators()
      numeric <- mods[vapply(mods, function(m) is.numeric(p$engine_args$data[[m]]), logical(1))]
      if (!length(numeric)) return(NULL)
      shiny::tagList(
        shiny::div(class = "mp-role-group-title", "Continuous moderators"),
        shiny::selectInput(ns("reg_center"), "Centre", numeric, selected = shiny::isolate(input$reg_center), multiple = TRUE),
        shiny::selectInput(ns("reg_scale"), "Standardise", numeric, selected = shiny::isolate(input$reg_scale), multiple = TRUE)
      )
    })
    metareg_settings <- shiny::reactive({
      p <- parent(); mods <- selected_moderators()
      refs <- character()
      for (m in mods) {
        lv <- .mp_moderator_levels(p$engine_args$data, m)
        if (is.null(lv)) next
        value <- input[[paste0("ref_", make.names(m))]]
        if (!is.null(value) && nzchar(value) && !identical(value, lv[[1L]])) refs[m] <- value
      }
      list(
        moderators = mods, interaction = isTRUE(input$interaction) && length(mods) == 2L,
        reference_levels = if (length(refs)) refs else NULL,
        center = intersect(input$reg_center %||% character(), mods),
        scale = intersect(input$reg_scale %||% character(), mods),
        test = input$reg_test %||% "z", min_studies = input$min_studies %||% 10
      )
    })
    output$metareg_ready <- shiny::renderUI({
      s <- metareg_settings(); rec <- current("metareg")
      ok <- length(s$moderators) > 0L
      ready_line(ok,
        if (ok) sprintf("Ready \u00b7 %s \u00b7 %s \u00b7 based on the current primary analysis",
          deparse(.mp_moderator_formula(s$moderators, s$interaction)),
          if (identical(s$test, "knha")) "Knapp\u2013Hartung" else "Wald z")
        else "Choose at least one moderator.",
        "run_metareg", errors$metareg, previous = !is.null(rec))
    })

    output$influence_ready <- shiny::renderUI({
      rec <- current("influence")
      ready_line(TRUE, "Computed from the primary analysis \u00b7 leave-one-out, cumulative and Baujat",
        error = errors$influence, previous = !is.null(rec))
    })

    # ---- Runs -----------------------------------------------------------------
    run_engine <- function(fun, args) {
      warnings <- character()
      value <- withCallingHandlers(
        tryCatch(do.call(mp_fun(fun), args), error = function(e) e),
        warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
      list(value = value, warnings = unique(warnings))
    }
    commit <- function(m, record, scroll = TRUE) {
      p <- parent()
      record$method <- m
      record$parent_created <- p$created
      record$parent_spec <- .mp_spec_line(p$structure, p$values, p$value$meta$k)
      record$parent_fit <- p$value
      records$list <- .mp_records_add(records$list, record)
      errors[[m]] <- NULL
      if (scroll) session$sendCustomMessage("mp-scroll-to", list(id = ns("result")))
    }

    shiny::observeEvent(input$run_subgroups, {
      p <- parent(); column <- input$subgroup_column %||% ""
      if (is.null(p) || !nzchar(column)) return()
      args <- .mp_subgroup_args(p, column)
      run <- run_engine(p$fun, args)
      if (inherits(run$value, "error")) { errors$subgroups <- conditionMessage(run$value); return() }
      code_args <- args
      rec <- .mp_run_record("sub", "explore", p$fun, code_args, value = run$value, depends_on = "fit",
        data_ref = symbol, warnings = run$warnings, code = .mp_explore_code("subgroups", p$fun, code_args))
      rec$settings <- list(subgroup = column); rec$engine_args <- args
      commit("subgroups", rec)
    })

    shiny::observeEvent(input$run_metareg, {
      p <- parent(); s <- metareg_settings()
      if (is.null(p) || !length(s$moderators)) return()
      args <- .mp_metareg_args(p, s$moderators, s$interaction, s$reference_levels, s$center, s$scale, s$test, s$min_studies)
      run <- run_engine("meta_reg", args)
      if (inherits(run$value, "error")) { errors$metareg <- conditionMessage(run$value); return() }
      numeric <- s$moderators[vapply(s$moderators, function(m) is.numeric(p$engine_args$data[[m]]), logical(1))]
      rec <- .mp_run_record("reg", "explore", "meta_reg", args, value = run$value, depends_on = "fit",
        data_ref = symbol, warnings = run$warnings,
        code = .mp_explore_code("metareg", args = args, display = list(moderator = if (length(numeric)) numeric[[1L]])))
      rec$settings <- s; rec$engine_args <- args; rec$numeric_moderators <- numeric
      commit("metareg", rec)
    })

    # Nothing to choose: computed with the fit (and on the legacy Run input).
    run_influence <- function(scroll = FALSE) {
      p <- parent(); if (is.null(p)) return()
      run <- run_engine("table_influence", list(object = p$value, title = NULL))
      if (inherits(run$value, "error")) { errors$influence <- conditionMessage(run$value); return() }
      cum <- run_engine("table_cumulative_meta", list(object = p$value, title = NULL))
      if (inherits(cum$value, "error")) { errors$influence <- conditionMessage(cum$value); return() }
      rec <- .mp_run_record("influence", "explore", "forest_influence", list(object = quote(fit)),
        value = list(loo_table = run$value, cumulative_table = cum$value), depends_on = "fit",
        data_ref = symbol, warnings = unique(c(run$warnings, cum$warnings)), code = .mp_explore_code("influence"))
      rec$settings <- list()
      commit("influence", rec, scroll)
    }
    shiny::observeEvent(parent(), run_influence(), ignoreNULL = TRUE)
    shiny::observeEvent(input$run_influence, run_influence(scroll = TRUE))

    # ---- Results --------------------------------------------------------------
    stale_notice <- function() shiny::div(class = "mp-empty",
      shiny::div(class = "mp-empty-title", "Primary analysis changed \u00b7 Run again"),
      shiny::div("This exploration was computed for an earlier primary analysis and no longer describes the current one."))

    card_tools <- function(code_id, code, export_ui = NULL) shiny::div(class = "mp-card-tools",
      bslib::popover(shiny::actionButton(ns(paste0("code_", code_id)), "Code", class = "btn btn-outline-secondary btn-sm"),
        .mp_code_panel(ns(paste0("code_", code_id, "_text")), code), title = "Reproducible R code", placement = "left"),
      if (!is.null(export_ui)) bslib::popover(shiny::actionButton(ns(paste0("export_", code_id)), "Export",
        class = "btn btn-outline-secondary btn-sm"), export_ui, title = "Export", placement = "left"))
    plot_export <- function(id) shiny::tagList(
      shiny::selectInput(ns(paste0(id, "_format")), "Format", c("PNG" = "png", "SVG" = "svg", "PDF" = "pdf", "TIFF" = "tiff"), selected = "pdf"),
      shiny::downloadButton(ns(paste0("download_", id)), "Download figure", class = "btn-primary btn-sm"))
    table_export <- function(id) shiny::tagList(
      shiny::selectInput(ns(paste0(id, "_format")), "Format", c("Word (.docx)" = "docx", "CSV" = "csv", "PDF" = "pdf")),
      shiny::downloadButton(ns(paste0("download_", id)), "Download table", class = "btn-primary btn-sm"))
    # The stage header already states the primary analysis; cards carry the time stamp only.
    based_on <- function(rec) shiny::span(class = "mp-note mp-based-on",
      sprintf("primary analysis of %s", format(rec$parent_created, "%H:%M")))

    output$result <- shiny::renderUI({
      m <- method(); p <- parent(); av <- availability()
      if (is.null(p)) return(NULL)
      if (identical(m, "subgroups") && isTRUE(av$subgroups$inherited)) return(subgroup_result_ui(NULL))
      rec <- records$list[[record_ids[[m]]]]
      if (is.null(rec) || !isTRUE(rec$ok)) return(shiny::div(class = "mp-result-surface",
        shiny::div(class = "mp-empty", shiny::div(class = "mp-empty-title", "No result yet"),
          shiny::div(methods[[m]]$question))))
      if (isTRUE(rec$stale)) return(shiny::div(class = "mp-result-surface", stale_notice()))
      switch(m, subgroups = subgroup_result_ui(rec), metareg = metareg_result_ui(rec), influence = influence_result_ui(rec))
    })

    # Subgroup results (either the dedicated record or, when inherited, the primary fit).
    subgroup_fit <- shiny::reactive({
      av <- availability()
      if (isTRUE(av$subgroups$inherited)) parent()$value else { rec <- current("subgroups"); shiny::req(rec); rec$value }
    })
    subgroup_result_ui <- function(rec) {
      fit <- if (is.null(rec)) parent()$value else rec$value
      code <- paste(c(if (is.null(rec)) "table_subgroups(fit)" else rec$code,
        .mp_forest_code(.mp_style_for(style(), "forest_meta"), "forest_meta", if (is.null(rec)) "fit" else "sub")), collapse = "\n")
      head <- .mp_headline(fit)
      shiny::div(class = "mp-result-surface",
        bslib::card(
          bslib::card_header(shiny::div(class = "mp-card-header-row",
            shiny::span("Subgroup analysis", help_icon(methods$subgroups$help, "Subgroups")),
            card_tools("sub", code, plot_export("sub_forest")))),
          shiny::div(class = "mp-headline",
            shiny::div(class = "mp-headline-main", if (!is.na(head$subgroup_test)) head$subgroup_test else "Subgroup estimates"),
            shiny::div(class = "mp-headline-sub",
              shiny::span(paste0("Overall: ", head$pooled)),
              if (!is.null(rec)) based_on(rec) else shiny::span(class = "mp-note", "Subgroup column is part of the primary analysis")),
            if (!is.null(rec) && length(rec$warnings)) shiny::div(class = "mp-warning", lapply(rec$warnings, shiny::div))),
          shiny::div(class = "mp-plot-box", shiny::imageOutput(ns("sub_forest"), width = "100%", height = "auto"))),
        bslib::card(
          bslib::card_header(shiny::div(class = "mp-card-header-row", shiny::span("Subgroup estimates and test"),
            card_tools("sub_table", "table_subgroups(sub)", table_export("sub_table")))),
          shiny::htmlOutput(ns("sub_table"))))
    }
    style <- shiny::reactive(records$style %||% list())
    # Forest calls with the session's style, for the cards and the script.
    sub_forest_code <- shiny::reactive(.mp_forest_code(.mp_style_for(style(), "forest_meta"), "forest_meta", "sub"))
    loo_forest_code <- shiny::reactive(.mp_forest_code(.mp_style_for(style(), "forest_influence"), "forest_influence"))
    cum_forest_code <- shiny::reactive(.mp_forest_code(.mp_style_for(style(), "forest_cumulative"), "forest_cumulative"))
    shiny::observe({
      lines <- list(sub = sub_forest_code(), influence = c(loo_forest_code(), cum_forest_code()))
      for (id in names(lines)) {
        if (!is.null(records$list[[id]]) && !identical(records$after[[id]], lines[[id]])) records$after[[id]] <- lines[[id]]
      }
    })
    output$sub_forest <- shiny::renderImage({
      .mp_forest_image(function() do.call(mp_fun("forest_meta"), c(list(subgroup_fit(), title = NULL), .mp_style_for(style(), "forest_meta"))),
        .mp_forest_height(subgroup_fit()), session, "sub_forest", width_in = 11, res = 110)
    }, deleteFile = TRUE)
    output$sub_table <- shiny::renderUI(shiny::HTML(gt::as_raw_html(mp_fun("table_subgroups")(subgroup_fit(), title = NULL))))

    # Meta-regression results
    reg <- shiny::reactive({ rec <- current("metareg"); shiny::req(rec, !isTRUE(rec$stale)); rec$value })
    metareg_result_ui <- function(rec) {
      numeric <- rec$numeric_moderators
      shiny::div(class = "mp-result-surface",
        bslib::card(
          bslib::card_header(shiny::div(class = "mp-card-header-row",
            shiny::span("Coefficients", help_icon(methods$metareg$help, "Meta-regression")),
            card_tools("reg", rec$code, table_export("reg_table")))),
          shiny::div(class = "mp-headline",
            shiny::div(class = "mp-headline-main", paste("Moderators:", deparse(rec$engine_args$moderators))),
            shiny::div(class = "mp-headline-sub",
              shiny::span(sprintf("%d studies \u00b7 %s \u00b7 %d moderator variable%s", rec$value$meta$k,
                if (identical(rec$settings$test, "knha")) "Knapp\u2013Hartung" else "Wald z",
                length(rec$value$moderator_variables), if (length(rec$value$moderator_variables) == 1L) "" else "s")),
              based_on(rec)),
            if (length(rec$warnings)) shiny::div(class = "mp-warning", lapply(rec$warnings, shiny::div))),
          shiny::htmlOutput(ns("reg_table"))),
        bslib::card(
          bslib::card_header(shiny::div(class = "mp-card-header-row", shiny::span("Figures"),
            card_tools("reg_figures", rec$code, plot_export("reg_plot")))),
          bslib::navset_underline(id = ns("reg_figure_tabs"),
            bslib::nav_panel("Bubble plot", value = "bubble",
              if (length(numeric)) shiny::div(class = "mp-choice-row",
                shiny::div(class = "mp-choice", shiny::selectInput(ns("reg_bubble_moderator"), "Continuous moderator (display)",
                  numeric, selected = numeric[[1L]])))
              else shiny::p(class = "mp-note", "A bubble plot needs a continuous moderator."),
              if (length(numeric)) shiny::plotOutput(ns("reg_bubble"), height = 430)),
            bslib::nav_panel("Residuals", value = "residual", shiny::plotOutput(ns("reg_residual"), height = 430)),
            bslib::nav_panel("Observed vs fitted", value = "fitted", shiny::plotOutput(ns("reg_fitted"), height = 430)),
            bslib::nav_panel("Influence", value = "influence", shiny::plotOutput(ns("reg_influence"), height = 430)))),
        bslib::accordion(open = FALSE,
          bslib::accordion_panel("Diagnostics (joint tests, collinearity, condition indices, influential studies)",
            shiny::uiOutput(ns("reg_diagnostics"))),
          bslib::accordion_panel("Predictions at chosen moderator values",
            shiny::p(class = "mp-note", "Upload a CSV or Excel file with one row per moderator combination and the same moderator column names as the model."),
            shiny::div(class = "mp-inline-options",
              shiny::fileInput(ns("reg_predict_upload"), NULL, accept = c(".csv", ".xls", ".xlsx")),
              shiny::downloadButton(ns("download_reg_prediction_template"), "Moderator template", class = "btn btn-outline-secondary btn-sm")),
            shiny::uiOutput(ns("reg_predictions")))))
    }
    output$reg_table <- shiny::renderUI(shiny::HTML(gt::as_raw_html(mp_fun("table_meta_reg")(reg(), title = NULL))))
    reg_plot <- function(type) shiny::renderPlot({
      moderator <- if (identical(type, "bubble")) input$reg_bubble_moderator %||% current("metareg")$numeric_moderators[[1L]] else NULL
      print(mp_fun("plot_meta_reg")(reg(), type = type, moderator = moderator, title = NULL))
    }, res = 105)
    output$reg_bubble <- reg_plot("bubble"); output$reg_residual <- reg_plot("residual")
    output$reg_fitted <- reg_plot("fitted"); output$reg_influence <- reg_plot("influence")
    df_table <- function(df, digits = 3) {
      df <- as.data.frame(df)
      for (col in names(df)) if (is.numeric(df[[col]])) df[[col]] <- signif(df[[col]], digits)
      shiny::tags$table(class = "mp-inspect-table",
        shiny::tags$thead(shiny::tags$tr(lapply(names(df), shiny::tags$th))),
        shiny::tags$tbody(lapply(seq_len(nrow(df)), function(i) shiny::tags$tr(
          lapply(names(df), function(col) shiny::tags$td(format(df[[col]][i])))))))
    }
    output$reg_diagnostics <- shiny::renderUI({
      d <- mp_fun("diagnose_meta_reg")(reg())
      influential <- d$studies[d$studies$influential, , drop = FALSE]
      shiny::tagList(
        shiny::h6("Joint moderator tests"), df_table(d$joint_test),
        shiny::h6("Collinearity"), df_table(d$collinearity),
        shiny::h6("Condition indices"), df_table(d$condition),
        shiny::h6("Potentially influential studies"),
        if (nrow(influential)) df_table(influential) else shiny::p(class = "mp-note", "None flagged at the engine's thresholds."))
    })
    output$reg_predictions <- shiny::renderUI({
      shiny::req(input$reg_predict_upload)
      newdata <- tryCatch(.mp_read_data(input$reg_predict_upload$datapath, input$reg_predict_upload$name), error = function(e) e)
      if (inherits(newdata, "error")) return(shiny::div(class = "mp-error", conditionMessage(newdata)))
      pred <- tryCatch(mp_fun("predict_meta_reg")(reg(), newdata = newdata), error = function(e) e)
      if (inherits(pred, "error")) return(shiny::div(class = "mp-error", conditionMessage(pred)))
      shiny::tagList(df_table(pred, 4), shiny::p(class = "mp-code",
        sprintf('predict_meta_reg(reg, newdata = read.csv("%s"))', input$reg_predict_upload$name)))
    })
    output$download_reg_prediction_template <- shiny::downloadHandler(
      filename = function() "metapropul-meta-regression-predictions.csv",
      content = function(file) {
        object <- reg(); variables <- object$moderator_variables
        template <- lapply(object$model_data[variables], function(x) { v <- unique(x[!is.na(x)]); if (!length(v)) c(NA, NA) else rep(v, length.out = 2L) })
        utils::write.csv(as.data.frame(template, check.names = FALSE), file, row.names = FALSE, na = "")
      })

    # Influence & sensitivity results
    influence_fit <- shiny::reactive({ rec <- current("influence"); shiny::req(rec, !isTRUE(rec$stale)); rec$parent_fit })
    influence_result_ui <- function(rec) {
      tools <- .mp_influence_tools()
      shiny::div(class = "mp-result-surface",
        bslib::card(
          bslib::card_header(shiny::div(class = "mp-card-header-row",
            shiny::span("Influence & sensitivity", help_icon(methods$influence$help, "Influence & sensitivity")),
            shiny::span(based_on(rec)))),
          bslib::navset_underline(id = ns("influence_tabs"),
            bslib::nav_panel(shiny::tagList("Leave-one-out", help_icon(tools$loo$help, "Leave-one-out")), value = "loo",
              shiny::div(class = "mp-card-tools mp-tools-right", card_tools("loo", paste(loo_forest_code(), "table_influence(fit)", sep = "\n"), plot_export("loo_forest")),
                bslib::popover(shiny::actionButton(ns("export_loo_table"), "Export table", class = "btn btn-outline-secondary btn-sm"),
                  table_export("loo_table"), title = "Export", placement = "left")),
              shiny::div(class = "mp-plot-box", shiny::imageOutput(ns("loo_forest"), width = "100%", height = "auto")),
              shiny::htmlOutput(ns("loo_table"))),
            bslib::nav_panel(shiny::tagList("Cumulative", help_icon(tools$cumulative$help, "Cumulative")), value = "cumulative",
              shiny::div(class = "mp-card-tools mp-tools-right", card_tools("cum", paste(cum_forest_code(), "table_cumulative_meta(fit)", sep = "\n"), plot_export("cum_forest")),
                bslib::popover(shiny::actionButton(ns("export_cum_table"), "Export table", class = "btn btn-outline-secondary btn-sm"),
                  table_export("cum_table"), title = "Export", placement = "left")),
              shiny::div(class = "mp-plot-box", shiny::imageOutput(ns("cum_forest"), width = "100%", height = "auto")),
              shiny::htmlOutput(ns("cum_table"))),
            bslib::nav_panel(shiny::tagList("Baujat plot", help_icon(tools$baujat$help, "Baujat plot")), value = "baujat",
              shiny::div(class = "mp-card-tools mp-tools-right", card_tools("baujat", "plot_baujat(fit)", plot_export("baujat"))),
              shiny::plotOutput(ns("baujat"), height = 480)))))
    }
    output$loo_forest <- shiny::renderImage({
      .mp_forest_image(function() do.call(mp_fun("forest_influence"), c(list(influence_fit(), title = NULL), .mp_style_for(style(), "forest_influence"))),
        .mp_forest_height(influence_fit(), "influence"), session, "loo_forest", width_in = 11, res = 105,
        alt = "Leave-one-out forest plot")
    }, deleteFile = TRUE)
    output$loo_table <- shiny::renderUI(shiny::HTML(gt::as_raw_html(current("influence")$value$loo_table)))
    output$cum_forest <- shiny::renderImage({
      .mp_forest_image(function() do.call(mp_fun("forest_cumulative"), c(list(influence_fit(), title = NULL), .mp_style_for(style(), "forest_cumulative"))),
        .mp_forest_height(influence_fit(), "influence"), session, "cum_forest", width_in = 11, res = 105,
        alt = "Cumulative forest plot")
    }, deleteFile = TRUE)
    output$cum_table <- shiny::renderUI(shiny::HTML(gt::as_raw_html(current("influence")$value$cumulative_table)))
    output$baujat <- shiny::renderPlot({ mp_fun("plot_baujat")(influence_fit(), title = NULL) }, res = 105)

    # ---- Exports ----------------------------------------------------------------
    plot_download <- function(id, draw, width = 9, height = 7) {
      output[[paste0("download_", id)]] <- shiny::downloadHandler(
        filename = function() paste0("metapropul-", gsub("_", "-", id), "-", Sys.Date(), ".", input[[paste0(id, "_format")]] %||% "pdf"),
        content = function(file) {
          format <- input[[paste0(id, "_format")]] %||% "pdf"
          h <- if (is.function(height)) height() else height
          .mp_open_plot_device(file, format, width, h)
          on.exit(grDevices::dev.off(), add = TRUE)
          value <- draw()
          if (inherits(value, c("gg", "ggplot"))) print(value)
        })
    }
    table_download <- function(id, value) {
      output[[paste0("download_", id)]] <- shiny::downloadHandler(
        filename = function() paste0("metapropul-", gsub("_", "-", id), "-", Sys.Date(), ".", input[[paste0(id, "_format")]] %||% "docx"),
        content = function(file) {
          format <- input[[paste0(id, "_format")]] %||% "docx"
          object <- value()
          if (format == "csv") {
            data <- if (inherits(object, "gt_tbl")) object[["_data"]] else object
            utils::write.csv(as.data.frame(data), file, row.names = FALSE, na = "")
          } else gt::gtsave(if (inherits(object, "gt_tbl")) object else gt::gt(object), filename = file)
        })
    }
    plot_download("sub_forest", function() do.call(mp_fun("forest_meta"), c(list(subgroup_fit(), title = NULL), .mp_style_for(style(), "forest_meta"))), width = 11,
      height = function() max(7, .mp_forest_height(subgroup_fit()) / 110))
    table_download("sub_table", function() mp_fun("table_subgroups")(subgroup_fit(), title = NULL))
    table_download("reg_table", function() mp_fun("table_meta_reg")(reg(), title = NULL))
    plot_download("reg_plot", function() {
      type <- input$reg_figure_tabs %||% "residual"
      moderator <- if (identical(type, "bubble")) input$reg_bubble_moderator %||% current("metareg")$numeric_moderators[[1L]] else NULL
      mp_fun("plot_meta_reg")(reg(), type = type, moderator = moderator, title = NULL)
    })
    plot_download("loo_forest", function() do.call(mp_fun("forest_influence"), c(list(influence_fit(), title = NULL), .mp_style_for(style(), "forest_influence"))), width = 11,
      height = function() max(7, .mp_forest_height(influence_fit()) / 110))
    table_download("loo_table", function() current("influence")$value$loo_table)
    plot_download("cum_forest", function() do.call(mp_fun("forest_cumulative"), c(list(influence_fit(), title = NULL), .mp_style_for(style(), "forest_cumulative"))), width = 11,
      height = function() max(7, .mp_forest_height(influence_fit()) / 110))
    table_download("cum_table", function() current("influence")$value$cumulative_table)
    plot_download("baujat", function() mp_fun("plot_baujat")(influence_fit(), title = NULL))

    list(
      method = method,
      record = function(m) current(m),
      errors = errors,
      metareg_settings = metareg_settings
    )
  })
}
