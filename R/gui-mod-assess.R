# Shiny module for the D3 Assess stage (M4).
#
# choose assessment -> defining inputs -> optional settings -> Ready ->
# Run / Validate and plot -> result. Each successful assessment is a frozen
# run record whose depends_on follows the evidence semantics declared in
# .mp_assess_dependencies(): small-study effects and the heterogeneity plot
# depend on the primary fit; the risk-of-bias assessment depends only on the
# imported appraisal data; the combined forest + ROB figure depends on both.

#' @keywords internal
#' @noRd
.mp_assess_ui <- function(id) {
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
.mp_assess_server <- function(id, records, symbol = "my_data") {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    methods <- .mp_assess_methods()
    deps <- .mp_assess_dependencies()
    method <- shiny::reactiveVal("small_study")
    errors <- shiny::reactiveValues(small_study = NULL, heterogeneity = NULL, rob = NULL, forest_rob = NULL)
    record_ids <- c(small_study = "bias", heterogeneity = "heterogeneity", rob = "rob")
    mp_fun <- function(name) getExportedValue("metapropul", name)

    # The primary record, re-emitted only when the primary run itself changes
    # (records$list also changes when assessments are added, and that must not
    # re-render the input panels).
    parent <- shiny::reactiveVal(NULL)
    shiny::observe({
      rec <- records$list[["fit"]]
      rec <- if (is.null(rec) || !isTRUE(rec$ok)) NULL else rec
      old <- shiny::isolate(parent())
      if (!identical(rec$created, old$created)) parent(rec)
    })
    current <- function(id) {
      rec <- records$list[[id]]
      if (is.null(rec) || !isTRUE(rec$ok)) NULL else rec
    }
    live <- function(id) { rec <- current(id); if (is.null(rec) || isTRUE(rec$stale)) NULL else rec }
    availability <- shiny::reactive(.mp_assess_availability(parent()))

    shiny::observeEvent(input$method_click, method(input$method_click))

    help_icon <- function(text, title) bslib::popover(
      shiny::span(class = "mp-help-icon", shiny::icon("circle-info")), text, title = title)

    # ---- Header -----------------------------------------------------------------
    output$parent_line <- shiny::renderUI({
      p <- parent()
      shiny::div(class = "mp-inherited",
        shiny::div(class = "mp-inherited-line",
          if (is.null(p)) shiny::span(class = "mp-note", "Small-study effects and the heterogeneity plot need the primary analysis; the risk-of-bias assessment needs only the appraisal data.")
          else shiny::tagList(
            shiny::span(class = "mp-note", "Primary analysis "),
            shiny::span(class = "mp-inherited-structure", .mp_spec_line(p$structure, p$values, p$value$meta$k)),
            shiny::span(class = "mp-note", sprintf(" \u00b7 run %s", format(p$created, "%H:%M:%S"))))))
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
            if (!is.null(live(record_ids[[m]]))) shiny::span(class = "mp-method-dot"))
          if (!ok && !is.null(av[[m]]$reason)) bslib::tooltip(btn, av[[m]]$reason) else btn
        }))
    })

    ready_line <- function(ready, text, run_id = NULL, label = "Run", error = NULL, previous = FALSE) {
      shiny::tagList(
        shiny::div(class = paste("mp-ready", if (ready) "is-ready"),
          shiny::span(class = "mp-ready-text", shiny::span(class = "mp-dot"), if (ready) shiny::icon("check"), text),
          if (!is.null(run_id)) shiny::actionButton(ns(run_id), label, icon = shiny::icon("play"), class = "btn-primary",
            disabled = if (ready) NULL else "disabled")),
        if (!is.null(error)) shiny::div(class = "mp-error", shiny::strong("Could not be completed: "), error,
          if (previous) shiny::span(class = "mp-note", " The previous result below is unchanged.")))
    }

    # ---- Panels -------------------------------------------------------------------
    output$panel <- shiny::renderUI({
      m <- method(); av <- availability(); info <- methods[[m]]
      header <- shiny::div(class = "mp-explore-question", info$question, help_icon(info$help, info$label))
      if (!isTRUE(av[[m]]$available)) return(shiny::tagList(header, shiny::div(class = "mp-warning", av[[m]]$reason)))
      body <- switch(m,
        small_study = shiny::tagList(
          shiny::div(class = "mp-choice-row",
            bslib::popover(
              .mp_options_button(ns("bias_options")),
              shiny::numericInput(ns("min_studies"), "Minimum studies for asymmetry tests and trim-and-fill",
                shiny::isolate(input$min_studies) %||% 10, min = 3, step = 1),
              shiny::p(class = "mp-note", "The engine withholds Egger's and Begg's tests and trim-and-fill below this number and reports why."),
              title = "Options", placement = "bottom")),
          shiny::uiOutput(ns("small_study_ready"))),
        heterogeneity = shiny::tagList(
          shiny::div(class = "mp-choice-row", shiny::div(class = "mp-choice",
            shiny::radioButtons(ns("het_stat"), "Statistic shown", c("I\u00b2" = "I2", "\u03c4\u00b2" = "tau2"),
              selected = shiny::isolate(input$het_stat) %||% "I2", inline = TRUE))),
          shiny::uiOutput(ns("heterogeneity_ready"))),
        rob = shiny::tagList(
          bslib::layout_columns(class = "mp-side-grid", col_widths = c(5, 7),
            shiny::div(
              shiny::fileInput(ns("rob_upload"), "Appraisal judgements (CSV or Excel): one row per study, one column per domain",
                accept = c(".csv", ".txt", ".tsv", ".xls", ".xlsx"), width = "100%"),
              shiny::div(class = "mp-inline-options",
                shiny::selectInput(ns("rob_tool"), "Appraisal tool", .mp_rob_tools(),
                  selected = shiny::isolate(input$rob_tool) %||% "GENERIC", width = "100%"),
                shiny::downloadButton(ns("download_rob_template"), "Template", class = "btn btn-outline-secondary btn-sm")),
              shiny::uiOutput(ns("rob_tool_guidance"))),
            shiny::uiOutput(ns("rob_mapping"))),
          shiny::uiOutput(ns("rob_ready")))
      )
      shiny::tagList(header, body)
    })

    # Small-study effects
    output$small_study_ready <- shiny::renderUI({
      p <- parent(); rec <- live("bias")
      ready_line(!is.null(p), sprintf("Computed from the primary analysis \u00b7 asymmetry tests, trim-and-fill, limit meta-analysis, funnel and DOI plots \u00b7 minimum %s studies for tests",
        input$min_studies %||% 10), error = errors$small_study, previous = !is.null(rec))
    })
    # Heterogeneity
    output$heterogeneity_ready <- shiny::renderUI({
      p <- parent(); rec <- live("heterogeneity")
      ready_line(!is.null(p), sprintf("Computed from the primary analysis \u00b7 leave-one-out %s plot",
        if (identical(input$het_stat, "tau2")) "\u03c4\u00b2" else "I\u00b2"),
        error = errors$heterogeneity, previous = !is.null(rec))
    })

    # Risk of bias: appraisal data
    rob_data <- shiny::reactive({
      shiny::req(input$rob_upload)
      f <- input$rob_upload
      tryCatch(.mp_read_data(f$datapath, f$name), error = function(e) e)
    })
    output$rob_tool_guidance <- shiny::renderUI({
      catalogue <- mp_fun("list_appraisal_tools")()
      row <- catalogue[catalogue$tool == (input$rob_tool %||% "GENERIC"), , drop = FALSE]
      if (!nrow(row)) return(NULL)
      shiny::div(class = "mp-note",
        shiny::strong(.rob_tool_label(row$name) %||% row$name), sprintf(" \u00b7 %s items \u00b7 allowed values: %s. ", row$items, row$judgements),
        if (!is.na(row$scoring)) row$scoring,
        if (!is.na(row$source)) shiny::tags$a("Official instrument", href = row$source, target = "_blank", rel = "noopener noreferrer"))
    })
    output$rob_mapping <- shiny::renderUI({
      d <- rob_data()
      if (inherits(d, "error")) return(shiny::div(class = "mp-error", conditionMessage(d)))
      columns <- names(d)
      # Same recognition as forest_meta(rob = ) / plot_rob(): the study column
      # is the one whose values match the fitted labels, the domains are the
      # other text columns. The user can still change either.
      guess <- tryCatch(.rob_guess(d, fit = parent()$value), error = function(e) NULL)
      study_default <- shiny::isolate(input$rob_study)
      if (is.null(study_default) || !nzchar(study_default) || !study_default %in% columns) {
        study_default <- guess$studylab %||% ""
      }
      domains_default <- shiny::isolate(input$rob_domains)
      if (is.null(domains_default) || !all(domains_default %in% columns)) {
        domains_default <- guess$domains %||% setdiff(columns, study_default)
      }
      shiny::div(class = "mp-role-grid",
        shiny::div(class = "mp-role mp-role-required",
          shiny::tags$label(class = "mp-role-label", "Study label"),
          shiny::selectInput(ns("rob_study"), NULL, c("Choose variable" = "", columns),
            selected = study_default, width = "100%")),
        shiny::div(class = "mp-role mp-role-required",
          shiny::tags$label(class = "mp-role-label", "Judgement domains"),
          shiny::selectInput(ns("rob_domains"), NULL, columns,
            selected = domains_default, multiple = TRUE, width = "100%")))
    })
    rob_settings <- shiny::reactive({
      d <- tryCatch(rob_data(), error = function(e) NULL)
      list(data = if (inherits(d, "error")) NULL else d, name = input$rob_upload$name,
        studylab = input$rob_study %||% "", tool = input$rob_tool %||% "GENERIC",
        domains = setdiff(input$rob_domains %||% character(), input$rob_study %||% ""))
    })
    output$rob_ready <- shiny::renderUI({
      s <- rob_settings(); rec <- live("rob")
      unmapped <- .mp_missing_mappings(list(rob_study = s$studylab), c(rob_study = "Study label"))
      if (!length(s$domains)) unmapped <- c(unmapped, "Judgement domains")
      ready <- !is.null(s$data) && !length(unmapped)
      text <- if (is.null(s$data)) "Upload a risk-of-bias file (or download the template for the chosen tool)."
        else if (length(unmapped)) paste0("Choose a column for: ", paste(unmapped, collapse = ", "), ".")
        else sprintf("Ready \u00b7 %s \u00b7 %d studies \u00b7 %d domains%s", s$tool, nrow(s$data), length(s$domains),
          if (is.null(parent())) "" else " \u00b7 combined forest figure uses the current primary analysis")
      ready_line(ready, text, "run_rob", label = "Validate and plot", error = errors$rob, previous = !is.null(rec))
    })
    output$download_rob_template <- shiny::downloadHandler(
      filename = function() paste0("metapropul-rob-", tolower(gsub("[^A-Za-z0-9]+", "-", input$rob_tool %||% "generic")), ".csv"),
      # With a fitted model the template carries its study labels, as
      # appraisal_template(fit) does; otherwise two example rows.
      content = function(file) utils::write.csv(.mp_rob_template(input$rob_tool %||% "GENERIC", fit = parent()$value),
        file, row.names = FALSE, na = ""))

    # ---- Runs ---------------------------------------------------------------------
    run_engine <- function(fun, args) {
      warnings <- character()
      value <- withCallingHandlers(
        tryCatch(do.call(mp_fun(fun), args), error = function(e) e),
        warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
      list(value = value, warnings = unique(warnings))
    }
    stamp <- function(record, parent_ids) {
      record$parents <- lapply(stats::setNames(parent_ids, parent_ids), function(pid) {
        pr <- records$list[[pid]]; if (is.null(pr)) NULL else pr$created })
      p <- parent()
      if ("fit" %in% parent_ids && !is.null(p)) record$parent_spec <- .mp_spec_line(p$structure, p$values, p$value$meta$k)
      record
    }
    finish <- function(m, scroll = TRUE) {
      errors[[m]] <- NULL
      if (scroll) session$sendCustomMessage("mp-scroll-to", list(id = ns("result")))
    }

    run_bias <- function(scroll = FALSE) {
      p <- parent(); if (is.null(p)) return()
      args <- .mp_bias_args(p, input$min_studies %||% 10)
      grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
      run <- run_engine("publication_bias", args)
      if (inherits(run$value, "error")) { errors$small_study <- conditionMessage(run$value); return() }
      rec <- .mp_run_record("bias", "assess", "publication_bias", args, value = run$value, depends_on = deps$bias,
        data_ref = symbol, warnings = run$warnings, code = .mp_bias_code(args, list(methods = "original")))
      rec$engine_args <- args; rec$settings <- list(min_studies = args$min_studies); rec$parent_fit <- p$value
      records$list <- .mp_records_add(records$list, stamp(rec, deps$bias))
      finish("small_study", scroll)
    }
    # Both views need no decision beyond their options: they run with the fit
    # and again when an option changes (the legacy Run inputs still work).
    shiny::observeEvent(parent(), run_bias(), ignoreNULL = TRUE)
    shiny::observeEvent(input$min_studies, { if (!is.null(parent())) run_bias() }, ignoreInit = TRUE)
    shiny::observeEvent(input$run_bias, run_bias(scroll = TRUE))

    run_heterogeneity <- function(scroll = FALSE) {
      p <- parent(); if (is.null(p)) return()
      args <- .mp_heterogeneity_args(p, input$het_stat %||% "I2")
      grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
      run <- run_engine("plot_heterogeneity", args)
      if (inherits(run$value, "error")) { errors$heterogeneity <- conditionMessage(run$value); return() }
      rec <- .mp_run_record("heterogeneity", "assess", "plot_heterogeneity", args, value = TRUE,
        depends_on = deps$heterogeneity, data_ref = symbol, warnings = run$warnings, code = .mp_heterogeneity_code(args))
      rec$engine_args <- args; rec$settings <- list(stat = args$stat); rec$parent_fit <- p$value
      records$list <- .mp_records_add(records$list, stamp(rec, deps$heterogeneity))
      finish("heterogeneity", scroll)
    }
    shiny::observeEvent(parent(), run_heterogeneity(), ignoreNULL = TRUE)
    shiny::observeEvent(input$het_stat, { if (!is.null(parent())) run_heterogeneity() }, ignoreInit = TRUE)
    shiny::observeEvent(input$run_heterogeneity, run_heterogeneity(scroll = TRUE))

    shiny::observeEvent(input$run_rob, {
      s <- rob_settings()
      if (is.null(s$data) || !nzchar(s$studylab) || !length(s$domains)) return()
      args <- .mp_rob_args(s$data, s$studylab, s$tool, s$domains)
      run <- run_engine("validate_rob", args)
      if (inherits(run$value, "error")) { errors$rob <- conditionMessage(run$value); return() }
      # The appraisal data are their own evidence record.
      data_rec <- .mp_run_record("rob_data", "data", "import", list(), value = s$data, data_ref = "rob_data",
        code = .mp_code_import("upload", file_name = s$name %||% "rob.csv", symbol = "rob_data"))
      records$list <- .mp_records_add(records$list, data_rec)
      p <- parent()
      rec <- .mp_run_record("rob", "assess", "validate_rob", args, value = run$value, depends_on = deps$rob,
        data_ref = "rob_data", warnings = run$warnings, code = .mp_rob_code(args, with_forest = FALSE))
      rec$engine_args <- args; rec$settings <- s[c("name", "studylab", "tool", "domains")]
      records$list <- .mp_records_add(records$list, stamp(rec, deps$rob))
      # Combined forest + ROB: depends on the primary fit as well; failures are
      # reported in that view and never block the appraisal itself.
      errors$forest_rob <- NULL
      if (!is.null(p)) {
        grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
        fr_args <- c(list(x = p$value, rob = args$rob_data), args[setdiff(names(args), "rob_data")], list(title = NULL))
        fr <- run_engine("forest_meta", c(fr_args, .mp_style_for(records$style, "forest_meta")))
        if (inherits(fr$value, "error")) {
          errors$forest_rob <- conditionMessage(fr$value)
          if (!is.null(records$list[["forest_rob"]])) records$list[["forest_rob"]]$stale <- TRUE
        } else {
          frec <- .mp_run_record("forest_rob", "assess", "forest_meta", fr_args, value = TRUE, depends_on = deps$forest_rob,
            data_ref = "rob_data", warnings = fr$warnings,
            code = character())   # the call follows in records$after, with the session's forest style
          frec$engine_args <- fr_args; frec$parent_fit <- p$value
          records$list <- .mp_records_add(records$list, stamp(frec, deps$forest_rob))
        }
      }
      finish("rob")
    })

    # ---- Results ------------------------------------------------------------------
    stale_notice <- function(what) shiny::div(class = "mp-empty",
      shiny::div(class = "mp-empty-title", paste(what, "\u00b7 Run again")),
      shiny::div("This assessment was computed for an earlier version of its inputs and no longer describes the current ones."))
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
    based_on <- function(rec) {
      parts <- vapply(names(rec$parents), function(pid) sprintf("%s of %s",
        c(fit = "primary analysis", rob_data = "appraisal data", rob = "risk-of-bias assessment")[[pid]] %||% pid,
        format(rec$parents[[pid]], "%H:%M")), character(1))
      shiny::span(class = "mp-note mp-based-on", paste(parts, collapse = " \u00b7 "))
    }

    output$result <- shiny::renderUI({
      m <- method(); id <- record_ids[[m]]
      rec <- current(id)
      if (is.null(rec)) return(shiny::div(class = "mp-result-surface", shiny::div(class = "mp-empty",
        shiny::div(class = "mp-empty-title", "No result yet"), shiny::div(methods[[m]]$question))))
      if (isTRUE(rec$stale)) return(shiny::div(class = "mp-result-surface",
        stale_notice(if (identical(m, "rob")) "Appraisal data changed" else "Primary analysis changed")))
      switch(m, small_study = bias_result_ui(rec), heterogeneity = heterogeneity_result_ui(rec), rob = rob_result_ui(rec))
    })

    # Small-study effects
    bias <- shiny::reactive({ rec <- live("bias"); shiny::req(rec); rec })
    funnel_methods <- shiny::reactive(if (identical(input$funnel_display, "all")) c("original", "contour", "trimfill", "limitmeta")
      else input$funnel_method %||% "original")
    bias_result_ui <- function(rec) {
      k <- rec$parent_fit$meta$k
      shiny::div(class = "mp-result-surface",
        bslib::card(
          bslib::card_header(shiny::div(class = "mp-card-header-row",
            shiny::span("Tests for funnel-plot asymmetry and adjusted estimates",
              help_icon("Egger's test regresses standardised effects on precision; Begg's test is a rank correlation between effects and their variances. Both test asymmetry of the funnel plot, not publication bias as such. Trim-and-fill estimates how many studies would be needed to restore symmetry and the pooled effect after adding them; limit meta-analysis extrapolates to a study of infinite precision. 'Available' and 'Reason' record where the engine withheld a procedure.", "Tests and procedures")),
            card_tools("bias", rec$code, table_export("bias_table")))),
          shiny::div(class = "mp-headline",
            shiny::div(class = "mp-headline-sub", shiny::span(sprintf("%d studies \u00b7 minimum %d for tests", k, rec$settings$min_studies)), based_on(rec)),
            shiny::div(class = "mp-interpretation", .mp_bias_interpretation(rec$value)),
            if (length(rec$warnings)) shiny::div(class = "mp-warning", lapply(rec$warnings, shiny::div))),
          shiny::htmlOutput(ns("bias_table"))),
        bslib::card(
          bslib::card_header(shiny::div(class = "mp-card-header-row",
            shiny::span("Funnel plot", help_icon("Each point is a study: its effect estimate on the horizontal axis and its precision (usually the standard error, inverted) on the vertical axis, with the pooled estimate as the vertical line and the expected 95% region as the funnel. The contour-enhanced version shades regions of statistical significance, which helps separate asymmetry caused by missing non-significant studies from other causes. The trim-and-fill version adds the imputed studies as open symbols; the limit version shows the extrapolated estimate.", "Funnel plot")),
            card_tools("funnel", sprintf("publication_bias(fit, funnel = %s)", deparse(funnel_methods())), plot_export("funnel")))),
          shiny::div(class = "mp-choice-row",
            shiny::div(class = "mp-choice", shiny::radioButtons(ns("funnel_display"), "Display", c("One method" = "single", "All four" = "all"),
              selected = shiny::isolate(input$funnel_display) %||% "single", inline = TRUE)),
            shiny::div(class = "mp-choice", shiny::selectInput(ns("funnel_method"), "Method", .mp_funnel_methods(),
              selected = shiny::isolate(input$funnel_method) %||% "original"))),
          shiny::plotOutput(ns("funnel"), height = "auto")),
        bslib::card(
          bslib::card_header(shiny::div(class = "mp-card-header-row",
            shiny::span("DOI plot and LFK index", help_icon("The Doi plot folds the funnel plot: studies are ranked by precision and plotted against their effect so that the shape resembles a hill when symmetric. The LFK index quantifies that asymmetry (between -1 and 1 is conventionally described as no asymmetry, beyond \u00b12 as major); it is a description of shape, and with few studies it is unstable.", "DOI plot")),
            card_tools("doi", "doi_plot(fit)", plot_export("doi")))),
          shiny::plotOutput(ns("doi"), height = 560)))
    }
    output$bias_table <- shiny::renderUI(shiny::HTML(gt::as_raw_html(mp_fun("table_publication_bias")(bias()$value, title = NULL))))
    output$funnel <- shiny::renderPlot({ mp_fun("publication_bias")(bias()$parent_fit, funnel = funnel_methods(), title = NULL) },
      height = function() if (identical(input$funnel_display, "all")) 900 else 620, res = 105)
    output$doi <- shiny::renderPlot({ mp_fun("doi_plot")(bias()$parent_fit, title = NULL) }, res = 105)

    # Heterogeneity
    het <- shiny::reactive({ rec <- live("heterogeneity"); shiny::req(rec); rec })
    heterogeneity_result_ui <- function(rec) shiny::div(class = "mp-result-surface",
      bslib::card(
        bslib::card_header(shiny::div(class = "mp-card-header-row",
          shiny::span(sprintf("Leave-one-out %s", if (identical(rec$settings$stat, "tau2")) "\u03c4\u00b2" else "I\u00b2"),
            help_icon(methods$heterogeneity$help, "Heterogeneity plot")),
          card_tools("het", rec$code, plot_export("het")))),
        shiny::div(class = "mp-headline", shiny::div(class = "mp-headline-sub", based_on(rec))),
        shiny::plotOutput(ns("het"), height = 520)))
    output$het <- shiny::renderPlot({ mp_fun("plot_heterogeneity")(het()$parent_fit, stat = het()$settings$stat, title = NULL) }, res = 105)

    # Risk of bias
    rob <- shiny::reactive({ rec <- live("rob"); shiny::req(rec); rec })
    rob_result_ui <- function(rec) {
      s <- rec$settings
      fr <- current("forest_rob")
      shiny::div(class = "mp-result-surface",
        bslib::card(
          bslib::card_header(shiny::div(class = "mp-card-header-row",
            shiny::span("Risk-of-bias assessment", help_icon(methods$rob$help, "Risk of bias")),
            shiny::span(based_on(rec)))),
          shiny::div(class = "mp-headline",
            shiny::div(class = "mp-headline-sub",
              shiny::span(sprintf("%s \u00b7 %d studies \u00b7 %d domains", rec$value$template$tool, nrow(rec$engine_args$rob_data), length(s$domains))),
              shiny::span(sprintf("Judgements validated for %s", s$name %||% "the uploaded file"))),
            if (length(rec$warnings)) shiny::div(class = "mp-warning", lapply(rec$warnings, shiny::div))),
          bslib::navset_underline(id = ns("rob_tabs"),
            bslib::nav_panel("Traffic light", value = "traffic",
              shiny::div(class = "mp-card-tools mp-tools-right", card_tools("rob_traffic", rec$code, plot_export("rob_traffic"))),
              shiny::plotOutput(ns("rob_traffic"), height = 600)),
            bslib::nav_panel("Summary", value = "summary",
              shiny::div(class = "mp-card-tools mp-tools-right", card_tools("rob_summary", rec$code, plot_export("rob_summary"))),
              shiny::plotOutput(ns("rob_summary"), height = 500)),
            bslib::nav_panel(shiny::tagList("Forest + risk of bias", help_icon("The primary forest plot with each study's judgements alongside. Studies are matched to the appraisal by label; the engine stops if a fitted study has no judgement. This is the one risk-of-bias view that depends on the primary analysis.", "Forest + risk of bias")), value = "forest",
              if (!is.null(errors$forest_rob)) shiny::div(class = "mp-error", shiny::strong("Combined figure could not be drawn: "), errors$forest_rob,
                shiny::span(class = "mp-note", " The traffic-light and summary plots above do not depend on the primary analysis and are unaffected."))
              else if (is.null(fr)) shiny::div(class = "mp-empty", shiny::div(class = "mp-empty-title", "Needs the primary analysis"))
              else if (isTRUE(fr$stale)) stale_notice("Primary analysis changed")
              else shiny::tagList(
                shiny::div(class = "mp-card-tools mp-tools-right", card_tools("forest_rob", forest_rob_code() %||% "", plot_export("forest_rob"))),
                shiny::div(class = "mp-headline-sub", based_on(fr)),
                shiny::div(class = "mp-plot-box", shiny::imageOutput(ns("forest_rob"), width = "100%", height = "auto")))),
            bslib::nav_panel("Validation", value = "validation",
              shiny::div(class = "mp-card-tools mp-tools-right",
                bslib::popover(shiny::actionButton(ns("export_rob_validation"), "Export table", class = "btn btn-outline-secondary btn-sm"),
                  table_export("rob_validation"), title = "Export", placement = "left")),
              shiny::uiOutput(ns("rob_validation"))))))
    }
    rob_call <- function(fun) {
      a <- rob()$engine_args
      mp_fun(fun)(a$rob_data, a$studylab, tool = a$tool, domains = a$domains)
    }
    output$rob_traffic <- shiny::renderPlot({ print(rob_call("plot_rob")) }, res = 110)
    output$rob_summary <- shiny::renderPlot({ print(rob_call("plot_rob_summary")) }, res = 110)
    forest_rob_fit <- shiny::reactive({ fr <- live("forest_rob"); shiny::req(fr); fr })
    style <- shiny::reactive(records$style %||% list())
    forest_rob_code <- shiny::reactive({
      fr <- current("forest_rob"); if (is.null(fr)) return(NULL)
      .mp_forest_rob_code(fr$engine_args[intersect(names(fr$engine_args), c("rob", "studylab", "tool", "domains"))] |>
        (function(a) { names(a)[names(a) == "rob"] <- "rob_data"; a })(), style = .mp_style_for(style(), "forest_meta"))
    })
    shiny::observe({
      code <- forest_rob_code()
      if (!is.null(code) && !identical(records$after[["forest_rob"]], code)) records$after[["forest_rob"]] <- code
    })
    output$forest_rob <- shiny::renderImage({
      fr <- forest_rob_fit(); a <- fr$engine_args
      .mp_forest_image(function() do.call(mp_fun("forest_meta"), c(list(a$x, rob = a$rob, studylab = a$studylab, tool = a$tool, domains = a$domains, title = NULL),
        .mp_style_for(style(), "forest_meta"))),
        .mp_forest_height(forest_rob_fit()$parent_fit), session, "forest_rob", width_in = 14, res = 110,
        alt = "Forest plot with risk-of-bias judgements")
    }, deleteFile = TRUE)
    output$rob_validation <- shiny::renderUI({
      v <- rob()$value
      wide <- .mp_rob_frequency_table(v)
      shiny::tagList(
        shiny::p(class = "mp-note", sprintf("Tool: %s \u00b7 Domains: %s", v$template$tool, paste(v$domains, collapse = ", "))),
        shiny::tags$table(class = "mp-inspect-table",
          shiny::tags$thead(shiny::tags$tr(lapply(names(wide), shiny::tags$th))),
          shiny::tags$tbody(lapply(seq_len(nrow(wide)), function(i) shiny::tags$tr(lapply(names(wide), function(col) shiny::tags$td(format(wide[[col]][i]))))))))
    })

    # ---- Exports ----------------------------------------------------------------------
    plot_download <- function(id, draw, width = 9, height = 7) {
      output[[paste0("download_", id)]] <- shiny::downloadHandler(
        filename = function() paste0("metapropul-", gsub("_", "-", id), "-", Sys.Date(), ".", input[[paste0(id, "_format")]] %||% "pdf"),
        content = function(file) {
          format <- input[[paste0(id, "_format")]] %||% "pdf"
          h <- if (is.function(height)) height() else height
          .mp_open_plot_device(file, format, if (is.function(width)) width() else width, h)
          on.exit(grDevices::dev.off(), add = TRUE)
          value <- draw(); if (inherits(value, c("gg", "ggplot"))) print(value)
        })
    }
    table_download <- function(id, value) {
      output[[paste0("download_", id)]] <- shiny::downloadHandler(
        filename = function() paste0("metapropul-", gsub("_", "-", id), "-", Sys.Date(), ".", input[[paste0(id, "_format")]] %||% "docx"),
        content = function(file) {
          format <- input[[paste0(id, "_format")]] %||% "docx"; object <- value()
          if (format == "csv") { data <- if (inherits(object, "gt_tbl")) object[["_data"]] else object
            utils::write.csv(as.data.frame(data), file, row.names = FALSE, na = "") }
          else gt::gtsave(if (inherits(object, "gt_tbl")) object else gt::gt(object), filename = file)
        })
    }
    table_download("bias_table", function() mp_fun("table_publication_bias")(bias()$value, title = NULL))
    plot_download("funnel", function() mp_fun("publication_bias")(bias()$parent_fit, funnel = funnel_methods(), title = NULL),
      width = 12, height = function() if (length(funnel_methods()) > 1L) 10 else 8)
    plot_download("doi", function() mp_fun("doi_plot")(bias()$parent_fit, title = NULL), width = 8, height = 8)
    plot_download("het", function() mp_fun("plot_heterogeneity")(het()$parent_fit, stat = het()$settings$stat, title = NULL), width = 10, height = 7)
    plot_download("rob_traffic", function() rob_call("plot_rob"), width = 11, height = 8)
    plot_download("rob_summary", function() rob_call("plot_rob_summary"))
    plot_download("forest_rob", function() { fr <- forest_rob_fit(); a <- fr$engine_args
      do.call(mp_fun("forest_meta"), c(list(a$x, rob = a$rob, studylab = a$studylab, tool = a$tool, domains = a$domains, title = NULL),
        .mp_style_for(style(), "forest_meta"))) },
      width = 14, height = function() max(8, .mp_forest_height(forest_rob_fit()$parent_fit) / 110))
    table_download("rob_validation", function() .mp_rob_frequency_table(rob()$value))

    list(method = method, record = function(id) current(id), errors = errors, rob_settings = rob_settings)
  })
}
