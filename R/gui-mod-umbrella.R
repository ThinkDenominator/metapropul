# Shiny modules for the D3 umbrella-review workflow (M5): Build and Assess.
#
# Build: the review-results mapping is inherited from Data (never asked
# again); the only analytical choices are the effect scale and the handling of
# repeated outcome--review records; Run creates the frozen "umbrella" record
# (complete engine_args, value, warnings, code). Controls describe the next
# build; the result on screen is always the last successful one.
#
# Assess: choose assessment -> inputs -> settings -> Ready -> Run -> result.
# Parents follow .mp_umbrella_dependencies(); see R/gui-umbrella.R.

# ---- Build -----------------------------------------------------------------
#' @keywords internal
#' @noRd
.mp_umbrella_build_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    bslib::card(class = "mp-analyse-card mp-setup",
      shiny::uiOutput(ns("inherited")),
      shiny::uiOutput(ns("choices")),
      shiny::uiOutput(ns("ready"))),
    shiny::div(class = "mp-results", shiny::uiOutput(ns("stale")), shiny::uiOutput(ns("result")))
  )
}

#' @keywords internal
#' @noRd
.mp_umbrella_build_server <- function(id, data, records, symbol = "umbrella_data") {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    mp_fun <- function(name) getExportedValue("metapropul", name)
    last_error <- shiny::reactiveVal(NULL)

    values <- shiny::reactive(list(
      effect_scale = input$effect_scale %||% "ratio",
      duplicate_action = input$duplicate_action %||% "warn"))
    next_args <- shiny::reactive({
      rec <- data$record(); if (is.null(rec)) return(NULL)
      v <- values()
      .mp_umbrella_build_args(rec$value, data$args(), v$effect_scale, v$duplicate_action)
    })
    current_record <- shiny::reactive({
      rec <- records$list[["umbrella"]]
      if (is.null(rec) || !isTRUE(rec$ok)) NULL else rec
    })
    changed_since_run <- shiny::reactive({
      rec <- current_record(); if (is.null(rec)) return(FALSE)
      !identical(rec$args_frozen, .mp_frozen_args(next_args()))
    })

    output$inherited <- shiny::renderUI({
      s <- data$structure(); d <- data$dataset(); m <- data$mapping()
      chips <- if (!is.null(d)) lapply(s$roles, function(role) {
        column <- m[[role$id]]
        if (is.null(column) || !nzchar(column)) {
          if (isTRUE(role$required)) shiny::span(class = "mp-chip mp-chip-missing", role$label, ": ", "unmapped") else NULL
        } else shiny::span(class = "mp-chip", role$label, ": ", shiny::code(column))
      })
      shiny::div(class = "mp-inherited",
        shiny::div(class = "mp-inherited-line",
          shiny::span(class = "mp-inherited-structure", s$label),
          if (!is.null(d)) shiny::span(class = "mp-note", sprintf(" \u00b7 %s \u00b7 %d results", d$name, d$rows)),
          shiny::actionLink(ns("goto_data"), "Change in Data", class = "mp-inherited-link", icon = shiny::icon("arrow-left"))),
        if (!is.null(d)) shiny::div(class = "mp-chips", chips),
        if (is.null(d)) shiny::p(class = "mp-note", "Load and map the review results in Data. One row is one reported meta-analysis result; the build keeps every estimate as reported and never pools reviews."))
    })

    output$choices <- shiny::renderUI({
      v <- shiny::isolate(values())
      shiny::div(class = "mp-choice-row mp-choice-row-model",
        shiny::div(class = "mp-choice-group",
          shiny::div(class = "mp-choice",
            shiny::radioButtons(ns("effect_scale"), shiny::tagList("Effect scale",
              bslib::popover(shiny::span(class = "mp-help-icon", shiny::icon("circle-info")),
                "Ratio for OR, RR, HR, IRR (null = 1, log axis); identity for MD, SMD or other differences (null = 0). The engine checks mapped effect measures against this choice.", title = "Effect scale")),
              c("Ratio (OR, RR, HR)" = "ratio", "Identity (MD, SMD)" = "identity"), selected = v$effect_scale, inline = TRUE))),
        bslib::popover(
          .mp_options_button(ns("options")),
          shiny::selectInput(ns("duplicate_action"), "Repeated outcome\u2013review records",
            c("Keep and warn" = "warn", "Stop with an error" = "error", "Keep silently" = "allow"), selected = v$duplicate_action, width = "100%"),
          shiny::p(class = "mp-note", "The same review can report the same outcome more than once (for example two populations). Keeping them preserves both rows."),
          title = "Options", placement = "bottom"))
    })

    output$ready <- shiny::renderUI({
      d <- data$dataset(); insp <- data$inspection(); rec <- current_record(); v <- values()
      state <- if (is.null(d)) list(ready = FALSE, text = "Load review results in Data to begin.")
        else if (!isTRUE(insp$ready)) list(ready = FALSE, text = paste0("Choose a column for: ", paste(insp$unmapped, collapse = ", "), " \u2014 in Data."))
        else list(ready = TRUE, text = sprintf("Ready \u00b7 %d reported results \u00b7 %s scale \u00b7 each estimate kept as reported, no pooling",
          d$rows, v$effect_scale))
      error <- last_error()
      shiny::tagList(
        shiny::div(class = paste("mp-ready", if (state$ready) "is-ready"),
          shiny::span(class = "mp-ready-text", shiny::span(class = "mp-dot"), if (state$ready) shiny::icon("check"), state$text,
            if (!is.null(rec) && changed_since_run()) shiny::span(class = "mp-changed", " \u00b7 settings changed since the last build")),
          shiny::actionButton(ns("run"), "Build umbrella review", icon = shiny::icon("play"), class = "btn-primary",
            disabled = if (state$ready) NULL else "disabled")),
        if (!is.null(error)) shiny::div(class = "mp-error", shiny::strong("Build could not be completed: "), error,
          if (!is.null(rec)) shiny::span(class = "mp-note", " The previous umbrella review below is unchanged.")))
    })

    shiny::observeEvent(input$run, {
      rec_data <- data$record(); insp <- data$inspection()
      if (is.null(rec_data) || !isTRUE(insp$ready)) return()
      args <- next_args(); warnings <- character()
      value <- withCallingHandlers(
        tryCatch(do.call(mp_fun("umbrella_review"), args), error = function(e) e),
        warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
      if (inherits(value, "error")) {
        last_error(conditionMessage(value))
        shiny::showNotification(paste("Build could not be completed:", conditionMessage(value)), type = "error", duration = 8)
        return()
      }
      last_error(NULL)
      record <- .mp_run_record("umbrella", "build", "umbrella_review", args, value = value,
        depends_on = symbol, data_ref = symbol, warnings = unique(warnings), code = .mp_umbrella_build_code(args))
      record$args_frozen <- .mp_frozen_args(args)
      record$engine_args <- args
      record$mapping <- data$mapping(); record$structure <- data$structure()$id
      record$values <- values(); record$data_code <- rec_data$code; record$dataset <- data$dataset()
      records$list <- .mp_records_add(records$list, rec_data)
      records$list <- .mp_records_add(records$list, record)
      shiny::showNotification(sprintf("Umbrella review built: %d reported results.", nrow(value$results)), type = "message", duration = 5)
      session$sendCustomMessage("mp-scroll-to", list(id = ns("result")))
    })
    shiny::observeEvent(input$goto_data, session$userData$goto_stage("data"))

    # ---- Result -----------------------------------------------------------------
    umbrella <- shiny::reactive({ rec <- current_record(); shiny::req(rec); rec$value })
    # D4.0 stale note above the result when the pending settings differ.
    output$stale <- shiny::renderUI({
      rec <- current_record()
      if (is.null(rec) || !isTRUE(changed_since_run())) return(NULL)
      .mp_stale_note(NULL, rec$code)
    })
    output$result <- shiny::renderUI({
      rec <- current_record()
      if (is.null(rec)) return(shiny::div(class = "mp-result-surface", shiny::div(class = "mp-empty",
        shiny::div(class = "mp-empty-title", "No umbrella review built yet"),
        shiny::div("The reported estimates, their table and the umbrella plot appear here once the review results are built."))))
      shiny::div(class = "mp-result-surface",
        bslib::card(
          bslib::card_header(shiny::div(class = "mp-card-header-row",
            shiny::span("Umbrella review", bslib::popover(shiny::span(class = "mp-help-icon", shiny::icon("circle-info")),
              "One row per reported meta-analysis result. Conclusion says whether the reported interval lies entirely below or above the null. No review-level pooled estimate is calculated; credibility, certainty and quality are assessed in Assess.", title = "Umbrella review")),
            shiny::div(class = "mp-card-tools",
              bslib::popover(shiny::actionButton(ns("code_umbrella"), "Code", class = "btn btn-outline-secondary btn-sm"),
                .mp_code_panel(ns("code_umbrella_text"), rec$code), title = "Reproducible R code", placement = "left"),
              bslib::popover(shiny::actionButton(ns("export_umbrella"), "Export", class = "btn btn-outline-secondary btn-sm"),
                shiny::selectInput(ns("table_format"), "Table", c("Word (.docx)" = "docx", "CSV" = "csv", "PDF" = "pdf")),
                shiny::downloadButton(ns("download_table"), "Download table", class = "btn-primary btn-sm"),
                shiny::selectInput(ns("plot_format"), "Figure", c("PNG" = "png", "SVG" = "svg", "PDF" = "pdf", "TIFF" = "tiff"), selected = "pdf"),
                shiny::downloadButton(ns("download_plot"), "Download figure", class = "btn-primary btn-sm"),
                title = "Export", placement = "left")))),
          shiny::div(class = "mp-headline",
            shiny::div(class = "mp-headline-main", .mp_umbrella_headline(rec$value)),
            shiny::div(class = "mp-headline-sub", shiny::span(sprintf("Built %s from %s", format(rec$created, "%H:%M:%S"), rec$dataset$name %||% "the review results"))),
            if (length(rec$warnings)) shiny::div(class = "mp-warning", lapply(rec$warnings, shiny::div))),
          shiny::htmlOutput(ns("table")),
          shiny::div(class = "mp-figure-block", shiny::plotOutput(ns("plot"), height = max(380, 60 + 34 * nrow(rec$value$results))))))
    })
    umbrella_table <- function() { tbl <- NULL; utils::capture.output(tbl <- mp_fun("table_umbrella")(umbrella(), title = NULL)); tbl }
    output$table <- shiny::renderUI(shiny::HTML(gt::as_raw_html(umbrella_table())))
    output$plot <- shiny::renderPlot(print(mp_fun("plot_umbrella")(umbrella(), title = NULL)), res = 105)
    output$download_table <- shiny::downloadHandler(
      filename = function() paste0("metapropul-umbrella-", Sys.Date(), ".", input$table_format %||% "docx"),
      content = function(file) {
        format <- input$table_format %||% "docx"; tbl <- umbrella_table()
        if (format == "csv") utils::write.csv(as.data.frame(tbl[["_data"]]), file, row.names = FALSE, na = "") else gt::gtsave(tbl, filename = file)
      })
    output$download_plot <- shiny::downloadHandler(
      filename = function() paste0("metapropul-umbrella-plot-", Sys.Date(), ".", input$plot_format %||% "pdf"),
      content = function(file) {
        .mp_open_plot_device(file, input$plot_format %||% "pdf", 10, max(6, 1 + 0.4 * nrow(umbrella()$results)))
        on.exit(grDevices::dev.off(), add = TRUE)
        print(mp_fun("plot_umbrella")(umbrella(), title = NULL))
      })

    list(record = current_record, built = shiny::reactive(!is.null(current_record())),
      changed = changed_since_run, values = values, last_error = last_error)
  })
}

# ---- Assess ----------------------------------------------------------------------
#' @keywords internal
#' @noRd
.mp_umbrella_assess_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    bslib::card(class = "mp-explore-card mp-setup",
      shiny::uiOutput(ns("parent_line")),
      shiny::uiOutput(ns("method_selector")),
      shiny::uiOutput(ns("panel"))),
    shiny::div(class = "mp-results", shiny::uiOutput(ns("result")))
  )
}

#' @keywords internal
#' @noRd
.mp_umbrella_assess_server <- function(id, data, records) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    methods <- .mp_umbrella_methods(); deps <- .mp_umbrella_dependencies()
    method <- shiny::reactiveVal("credibility")
    errors <- shiny::reactiveValues(credibility = NULL, grade = NULL, quality = NULL, overlap = NULL, selection = NULL, primary_diag = NULL)
    mp_fun <- function(name) getExportedValue("metapropul", name)

    # Parent records, re-emitted only when the parent run itself changes.
    parent_of <- function(id) {
      rv <- shiny::reactiveVal(NULL)
      shiny::observe({
        rec <- records$list[[id]]
        rec <- if (is.null(rec) || !isTRUE(rec$ok) || isTRUE(rec$stale)) NULL else rec
        old <- shiny::isolate(rv())
        if (!identical(rec$created, old$created)) rv(rec)
      })
      rv
    }
    umbrella_rec <- parent_of("umbrella")
    overlap_rec <- parent_of("overlap")
    primary_rec <- parent_of("primary_diag")
    current <- function(id) { rec <- records$list[[id]]; if (is.null(rec) || !isTRUE(rec$ok)) NULL else rec }
    live <- function(id) { rec <- current(id); if (is.null(rec) || isTRUE(rec$stale)) NULL else rec }
    review_columns <- shiny::reactive({ u <- umbrella_rec(); if (is.null(u)) character() else names(u$value$data) })

    availability <- shiny::reactive({
      has_u <- !is.null(umbrella_rec())
      need_u <- list(available = has_u, reason = if (!has_u) "Build the umbrella review first.")
      list(credibility = need_u, grade = need_u, quality = need_u, selection = need_u,
        overlap = list(available = TRUE), primary_diag = list(available = TRUE))
    })
    shiny::observeEvent(input$method_click, method(input$method_click))
    help_icon <- function(text, title) bslib::popover(shiny::span(class = "mp-help-icon", shiny::icon("circle-info")), text, title = title)

    output$parent_line <- shiny::renderUI({
      u <- umbrella_rec()
      shiny::div(class = "mp-inherited", shiny::div(class = "mp-inherited-line",
        if (is.null(u)) shiny::span(class = "mp-note", "Credibility, certainty, review quality and review selection need the built umbrella review; study overlap and primary-study diagnostics need only their own datasets from Data.")
        else shiny::tagList(shiny::span(class = "mp-note", "Umbrella review "),
          shiny::span(class = "mp-inherited-structure", .mp_umbrella_headline(u$value)),
          shiny::span(class = "mp-note", sprintf(" \u00b7 built %s", format(u$created, "%H:%M:%S"))))))
    })

    output$method_selector <- shiny::renderUI({
      av <- availability()
      shiny::div(class = "mp-method-selector", role = "tablist", lapply(names(methods), function(m) {
        ok <- isTRUE(av[[m]]$available)
        btn <- shiny::tags$button(type = "button", role = "tab",
          class = paste("mp-method", if (identical(m, method())) "active", if (!ok) "mp-method-disabled"),
          `aria-selected` = if (identical(m, method())) "true" else "false",
          onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("method_click"), m),
          methods[[m]]$label, if (!is.null(live(m))) shiny::span(class = "mp-method-dot"))
        if (!ok && !is.null(av[[m]]$reason)) bslib::tooltip(btn, av[[m]]$reason) else btn
      }))
    })

    ready_line <- function(ready, text, run_id, label = "Run", error = NULL, previous = FALSE, changed = FALSE) {
      run_button <- shiny::actionButton(
        ns(run_id), label, icon = shiny::icon("play"), class = "btn-primary"
      )
      if (!ready) {
        run_button <- shiny::tagAppendAttributes(
          run_button, disabled = "disabled", `aria-disabled` = "true"
        )
      }
      shiny::tagList(
        shiny::div(class = paste("mp-ready", if (ready) "is-ready"),
          shiny::span(class = "mp-ready-text", shiny::span(class = "mp-dot"), if (ready) shiny::icon("check"), text,
            if (changed) shiny::span(class = "mp-changed", " \u00b7 settings changed since the last run")),
          run_button),
        if (!is.null(error)) shiny::div(class = "mp-error", shiny::strong("Could not be completed: "), error,
          if (previous) shiny::span(class = "mp-note", " The previous result below is unchanged.")))
    }
    options_popover <- function(id, ...) bslib::popover(
      .mp_options_button(ns(id)),
      ..., title = "Options", placement = "bottom")
    dataset_chips <- function(d) {
      s <- d$structure(); ds <- d$dataset(); m <- d$mapping()
      chips <- if (!is.null(ds)) lapply(s$roles, function(role) {
        column <- m[[role$id]]
        if (is.null(column) || !nzchar(column)) { if (isTRUE(role$required)) shiny::span(class = "mp-chip mp-chip-missing", role$label, ": unmapped") }
        else shiny::span(class = "mp-chip", role$label, ": ", shiny::code(column))
      })
      shiny::div(class = "mp-inherited",
        shiny::div(class = "mp-inherited-line", shiny::span(class = "mp-inherited-structure", s$label),
          if (!is.null(ds)) shiny::span(class = "mp-note", sprintf(" \u00b7 %s \u00b7 %d rows", ds$name, ds$rows)),
          shiny::actionLink(ns(paste0("goto_data_", s$dataset)), "Change in Data", class = "mp-inherited-link", icon = shiny::icon("arrow-left"))),
        if (!is.null(ds)) shiny::div(class = "mp-chips", chips),
        if (is.null(ds)) shiny::p(class = "mp-note", "Load and map this dataset in Data."))
    }
    shiny::observeEvent(input$goto_data_overlap, session$userData$goto_stage("data"))
    shiny::observeEvent(input$goto_data_primary, session$userData$goto_stage("data"))

    # ---- Panels ---------------------------------------------------------------------
    output$panel <- shiny::renderUI({
      m <- method(); av <- availability(); info <- methods[[m]]
      header <- shiny::div(class = "mp-explore-question", info$question, help_icon(info$help, info$label))
      if (!isTRUE(av[[m]]$available)) return(shiny::tagList(header, shiny::div(class = "mp-warning", av[[m]]$reason)))
      body <- switch(m,
        credibility = shiny::tagList(
          shiny::div(class = "mp-choice-row",
            shiny::uiOutput(ns("credibility_diag_choice")),
            options_popover("credibility_options", credibility_options_ui())),
          shiny::uiOutput(ns("credibility_ready"))),
        grade = shiny::tagList(shiny::uiOutput(ns("grade_controls")), shiny::uiOutput(ns("grade_ready"))),
        quality = shiny::tagList(shiny::uiOutput(ns("quality_controls")), shiny::uiOutput(ns("quality_ready"))),
        overlap = shiny::tagList(dataset_chips(data$overlap), shiny::uiOutput(ns("overlap_ready"))),
        selection = shiny::tagList(shiny::uiOutput(ns("selection_controls")), shiny::uiOutput(ns("selection_ready"))),
        primary_diag = shiny::tagList(dataset_chips(data$primary), shiny::uiOutput(ns("primary_controls")), shiny::uiOutput(ns("primary_ready")))
      )
      shiny::tagList(header, body)
    })

    # ---- Credibility ---------------------------------------------------------------
    credibility_options_ui <- function() {
      d <- .mp_credibility_defaults(); cur <- function(id) shiny::isolate(input[[id]]) %||% d[[id]]
      shiny::tagList(
        shiny::numericInput(ns("strong_p"), "Class I: p below", cur("strong_p"), min = 0, max = 1, step = 1e-6),
        shiny::numericInput(ns("highly_suggestive_p"), "Class II: p below", cur("highly_suggestive_p"), min = 0, max = 1, step = 1e-6),
        shiny::numericInput(ns("suggestive_p"), "Class III: p below", cur("suggestive_p"), min = 0, max = 1, step = 1e-4),
        shiny::numericInput(ns("nominal_p"), "Class IV: p below", cur("nominal_p"), min = 0, max = 1, step = 0.01),
        shiny::numericInput(ns("min_participants"), "Minimum participants (Classes I\u2013III)", cur("min_participants"), min = 0, step = 100),
        shiny::numericInput(ns("max_i2"), "Maximum I\u00b2 (%) for Class I", cur("max_i2"), min = 0, max = 100, step = 5),
        shiny::p(class = "mp-note", "Engine defaults follow the Ioannidis criteria. Changed thresholds are recorded in the result and its code."))
    }
    credibility_settings <- shiny::reactive({
      d <- .mp_credibility_defaults()
      stats::setNames(lapply(names(d), function(id) input[[id]] %||% d[[id]]), names(d))
    })
    output$credibility_diag_choice <- shiny::renderUI({
      pd <- primary_rec()
      shiny::div(class = "mp-choice",
        if (is.null(pd)) shiny::tagList(
          shiny::checkboxInput(ns("use_diagnostics"), "Use primary-study diagnostics", value = FALSE),
          shiny::span(class = "mp-note", "Run Primary-study diagnostics to make Classes I and II assessable."))
        else shiny::checkboxInput(ns("use_diagnostics"), sprintf("Use primary-study diagnostics (run %s, %d source reviews)",
          format(pd$created, "%H:%M:%S"), nrow(pd$value$summary)), value = isTRUE(shiny::isolate(input$use_diagnostics))))
    })
    use_diag <- shiny::reactive(isTRUE(input$use_diagnostics) && !is.null(primary_rec()))
    output$credibility_ready <- shiny::renderUI({
      u <- umbrella_rec(); rec <- live("credibility")
      text <- sprintf("Ready \u00b7 Ioannidis classes for %d reported results \u00b7 %s", nrow(u$value$results),
        if (use_diag()) "with primary-study diagnostics" else "without primary-study diagnostics (Classes I\u2013II not assessable)")
      ready_line(!is.null(u), text, "run_credibility", error = errors$credibility, previous = !is.null(rec))
    })

    # ---- GRADE -----------------------------------------------------------------------
    output$grade_controls <- shiny::renderUI({
      columns <- review_columns(); inputs <- .mp_grade_inputs()
      control <- function(name) {
        info <- inputs[[name]]; cid <- ns(paste0("grade_", name))
        label <- shiny::tagList(shiny::tags$label(class = "mp-role-label", info$label,
          if (!is.null(info$note)) help_icon(info$note, info$label)))
        if (identical(info$kind, "text")) {
          choices <- list("Not recorded" = "", "One entry for every result (type below)" = "text")
          if (length(columns)) choices[["From a column of the review results"]] <- stats::setNames(paste0("column:", columns), columns)
          shiny::div(class = "mp-role mp-role-optional", label,
            shiny::selectInput(cid, NULL, choices, selected = shiny::isolate(input[[paste0("grade_", name)]]) %||% "", width = "100%"),
            shiny::textInput(ns(paste0("grade_", name, "_text")), NULL, shiny::isolate(input[[paste0("grade_", name, "_text")]]) %||% "",
              placeholder = paste(info$label, "for every result"), width = "100%"))
        } else shiny::div(class = "mp-role mp-role-required", label,
          shiny::selectInput(cid, NULL, .mp_grade_choices(info$kind, columns),
            selected = shiny::isolate(input[[paste0("grade_", name)]]) %||% "", width = "100%"))
      }
      shiny::tagList(
        shiny::div(class = "mp-role-group",
          shiny::div(class = "mp-role-group-title", "Judgements \u2014 required, nothing is assumed"),
          shiny::div(class = "mp-role-grid", lapply(c("starting_certainty", "risk_of_bias", "inconsistency", "indirectness", "imprecision", "publication_bias", "upgrade"), control))),
        shiny::div(class = "mp-role-group mp-role-group-optional",
          shiny::div(class = "mp-role-group-title", "Provenance \u2014 optional"),
          shiny::div(class = "mp-role-grid", lapply(c("rationale", "assessor"), control))))
    })
    grade_resolved <- shiny::reactive({
      names_ <- names(.mp_grade_inputs())
      selection <- stats::setNames(lapply(names_, function(n) input[[paste0("grade_", n)]] %||% ""), names_)
      text_values <- list(rationale = input$grade_rationale_text, assessor = input$grade_assessor_text)
      .mp_grade_resolve(selection, text_values, review_columns())
    })
    output$grade_ready <- shiny::renderUI({
      u <- umbrella_rec(); rec <- live("grade"); r <- grade_resolved()
      ready <- !is.null(u) && !length(r$unspecified)
      text <- if (length(r$unspecified)) paste0("Specify: ", paste(r$unspecified, collapse = ", "), ". Each judgement is a column of the review results or one value for every result; none is assumed.")
        else paste0("Ready \u00b7 ", .mp_grade_summary(r$args, review_columns()))
      ready_line(ready, text, "run_grade", error = errors$grade, previous = !is.null(rec))
    })

    # ---- Review quality -----------------------------------------------------------
    output$quality_controls <- shiny::renderUI({
      u <- umbrella_rec(); columns <- review_columns()
      mapped <- u$mapping$quality
      default <- shiny::isolate(input$quality_overall) %||% if (!is.null(mapped) && nzchar(mapped)) paste0("column:", mapped) else ""
      tool <- shiny::isolate(input$quality_tool) %||% "AMSTAR2"
      shiny::div(class = "mp-role-grid",
        shiny::div(class = "mp-role mp-role-required", shiny::tags$label(class = "mp-role-label", "Appraisal tool"),
          shiny::selectInput(ns("quality_tool"), NULL, .mp_quality_tools(), selected = tool, width = "100%")),
        shiny::div(class = "mp-role mp-role-required", shiny::tags$label(class = "mp-role-label", "Overall judgement",
          help_icon("The review-quality column mapped in Data is offered first. Judgements are validated against the tool's categories: AMSTAR 2 high / moderate / low / critically low; ROBIS low / high / unclear.", "Overall judgement")),
          shiny::uiOutput(ns("quality_overall_ui"))),
        shiny::div(class = "mp-role mp-role-optional", shiny::tags$label(class = "mp-role-label", "Validation"),
          shiny::checkboxInput(ns("quality_validate"), "Validate against the tool's categories", value = shiny::isolate(input$quality_validate) %||% TRUE)))
    })
    output$quality_overall_ui <- shiny::renderUI({
      u <- umbrella_rec(); columns <- review_columns(); mapped <- u$mapping$quality
      sel <- shiny::isolate(input$quality_overall) %||% if (!is.null(mapped) && nzchar(mapped)) paste0("column:", mapped) else ""
      shiny::selectInput(ns("quality_overall"), NULL, .mp_quality_choices(input$quality_tool %||% "AMSTAR2", columns), selected = sel, width = "100%")
    })
    quality_overall <- shiny::reactive({
      sel <- input$quality_overall %||% ""
      if (!nzchar(sel)) NULL else sub("^(column|value):", "", sel)
    })
    output$quality_ready <- shiny::renderUI({
      u <- umbrella_rec(); rec <- live("quality"); ov <- quality_overall(); sel <- input$quality_overall %||% ""
      ready <- !is.null(u) && !is.null(ov)
      text <- if (is.null(ov)) "Choose the overall judgement: a column of the review results or one value for every result."
        else sprintf("Ready \u00b7 %s \u00b7 overall judgement from %s \u00b7 %s", names(.mp_quality_tools())[.mp_quality_tools() == (input$quality_tool %||% "AMSTAR2")],
          if (startsWith(sel, "column:")) paste("column", ov) else paste0("'", ov, "' for every result"),
          if (isTRUE(input$quality_validate %||% TRUE)) "validated" else "not validated")
      ready_line(ready, text, "run_quality", error = errors$quality, previous = !is.null(rec))
    })

    # ---- Overlap ---------------------------------------------------------------------
    output$overlap_ready <- shiny::renderUI({
      ds <- data$overlap$dataset(); insp <- data$overlap$inspection(); rec <- live("overlap")
      state <- if (is.null(ds)) list(ready = FALSE, text = "Load the review\u2013study membership data in Data.")
        else if (!isTRUE(insp$ready)) list(ready = FALSE, text = paste0("Choose a column for: ", paste(insp$unmapped, collapse = ", "), " \u2014 in Data."))
        else list(ready = TRUE, text = sprintf("Ready \u00b7 corrected covered area and pairwise overlap from %d memberships%s \u00b7 independent of the built umbrella review", ds$rows,
          if (!is.null(data$overlap$args()$included)) " \u00b7 inclusion indicator mapped: pairs absent from the file count as structurally missing" else ""))
      ready_line(state$ready, state$text, "run_overlap", error = errors$overlap, previous = !is.null(rec))
    })

    # ---- Selection ---------------------------------------------------------------------
    output$selection_controls <- shiny::renderUI({
      u <- umbrella_rec(); st <- .mp_selection_strategies(u$value, has_overlap = !is.null(overlap_rec()))
      labels <- vapply(st, `[[`, character(1), "label"); available <- vapply(st, `[[`, logical(1), "available")
      current <- intersect(shiny::isolate(input$strategies) %||% character(), names(st)[available])
      shiny::tagList(
        shiny::div(class = "mp-choice-row",
          shiny::div(class = "mp-choice",
            shiny::checkboxGroupInput(ns("strategies"), "Strategies to compare", stats::setNames(names(st)[available], labels[available]), selected = current),
            if (any(!available)) shiny::div(class = "mp-note", "Not available: ",
              paste(sprintf("%s (%s)", labels[!available], vapply(st[!available], `[[`, character(1), "reason")), collapse = "; "))),
          options_popover("selection_options",
            shiny::selectInput(ns("tie_break"), "Tie-break", c("Most recent" = "most_recent", "Largest" = "largest", "First listed" = "first", "Stop with an error" = "error"), selected = shiny::isolate(input$tie_break) %||% "most_recent"),
            shiny::selectInput(ns("missing_action"), "Outcome with no usable ranking data", c("Exclude the outcome" = "exclude", "Warn and exclude" = "warn", "Stop with an error" = "error"), selected = shiny::isolate(input$missing_action) %||% "exclude"),
            shiny::selectInput(ns("overlap_metric"), "Overlap measure (lowest overlap)", c("Corrected covered area" = "cca", "Jaccard" = "jaccard", "Overlap / smaller review" = "overlap_minimum"), selected = shiny::isolate(input$overlap_metric) %||% "cca"))))
    })
    output$selection_ready <- shiny::renderUI({
      u <- umbrella_rec(); rec <- live("selection"); strategies <- input$strategies %||% character()
      ready <- !is.null(u) && length(strategies) > 0L
      text <- if (!length(strategies)) "Choose at least one selection strategy."
        else sprintf("Ready \u00b7 %d strateg%s \u00b7 one selected review per outcome and strategy \u00b7 no pooling", length(strategies), if (length(strategies) == 1L) "y" else "ies")
      ready_line(ready, text, "run_selection", error = errors$selection, previous = !is.null(rec))
    })

    # ---- Primary-study diagnostics ----------------------------------------------------
    output$primary_controls <- shiny::renderUI({
      u <- umbrella_rec(); d <- .mp_primary_defaults()
      cur <- function(id) shiny::isolate(input[[paste0("primary_", id)]])
      scale_default <- cur("effect_scale") %||% (if (!is.null(u)) u$value$settings$effect_scale else d$effect_scale)
      prec <- data$primary$record(); columns <- if (is.null(prec)) character() else names(prec$value)
      shiny::div(class = "mp-choice-row mp-choice-row-model",
        shiny::div(class = "mp-choice-group", shiny::div(class = "mp-choice",
          shiny::radioButtons(ns("primary_effect_scale"), shiny::tagList("Effect scale",
            if (!is.null(u)) shiny::span(class = "mp-note", sprintf(" (umbrella review: %s)", u$value$settings$effect_scale))),
            c("Ratio" = "ratio", "Identity" = "identity"), selected = scale_default, inline = TRUE))),
        options_popover("primary_options",
          shiny::numericInput(ns("primary_ci_level"), "Confidence level of the supplied intervals", cur("ci_level") %||% d$ci_level, min = 0.5, max = 0.999, step = 0.01),
          shiny::selectInput(ns("primary_method"), "\u03c4\u00b2 estimator", c("REML", "DL", "PM", "ML", "HE", "HS", "SJ", "EB"), selected = cur("method") %||% d$method),
          shiny::numericInput(ns("primary_alpha"), "Significance threshold", cur("alpha") %||% d$alpha, min = 0.001, max = 0.5, step = 0.01),
          shiny::selectInput(ns("primary_expected_effect"), "Expected effect for excess significance", c("Largest study" = "largest", "Reported pooled effect (column)" = "reported"), selected = cur("expected_effect") %||% d$expected_effect),
          shiny::selectInput(ns("primary_reported_effect"), "Reported pooled-effect column", c("Choose column" = "", columns), selected = cur("reported_effect") %||% ""),
          shiny::numericInput(ns("primary_min_egger"), "Minimum studies for Egger's test", cur("min_egger") %||% d$min_egger, min = 3, step = 1),
          shiny::selectInput(ns("primary_duplicate_action"), "Conflicting duplicate study rows", c("Stop with an error" = "error", "Keep the most precise" = "precision", "Keep the first" = "first"), selected = cur("duplicate_action") %||% d$duplicate_action)))
    })
    primary_settings <- shiny::reactive({
      d <- .mp_primary_defaults()
      s <- stats::setNames(lapply(names(d), function(id) input[[paste0("primary_", id)]] %||% d[[id]]), names(d))
      if (!is.null(s$reported_effect) && !nzchar(s$reported_effect)) s$reported_effect <- NULL
      s
    })
    output$primary_ready <- shiny::renderUI({
      ds <- data$primary$dataset(); insp <- data$primary$inspection(); rec <- live("primary_diag"); s <- primary_settings()
      state <- if (is.null(ds)) list(ready = FALSE, text = "Load the primary-study estimates in Data.")
        else if (!isTRUE(insp$ready)) list(ready = FALSE, text = paste0("Choose a column for: ", paste(insp$unmapped, collapse = ", "), " \u2014 in Data."))
        else if (identical(s$expected_effect, "reported") && is.null(s$reported_effect)) list(ready = FALSE, text = "Choose the reported pooled-effect column (Options) or use the largest study as the expected effect.")
        else list(ready = TRUE, text = sprintf("Ready \u00b7 diagnostics within each source review from %d primary-study estimates \u00b7 %s scale \u00b7 %s \u00b7 independent of the built umbrella review",
          ds$rows, s$effect_scale, if (identical(s$expected_effect, "largest")) "expected effect = largest study" else paste("expected effect = column", s$reported_effect)))
      ready_line(state$ready, state$text, "run_primary", error = errors$primary_diag, previous = !is.null(rec))
    })

    # ---- Runs ---------------------------------------------------------------------------
    run_engine <- function(fun, args) {
      warnings <- character()
      value <- withCallingHandlers(tryCatch(do.call(mp_fun(fun), args), error = function(e) e),
        warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
      list(value = value, warnings = unique(warnings))
    }
    stamp <- function(record, parent_ids) {
      record$parents <- lapply(stats::setNames(parent_ids, parent_ids), function(pid) { pr <- records$list[[pid]]; if (is.null(pr)) NULL else pr$created })
      u <- umbrella_rec()
      if ("umbrella" %in% parent_ids && !is.null(u)) record$parent_spec <- .mp_umbrella_headline(u$value)
      record
    }
    finish <- function(m) { errors[[m]] <- NULL; session$sendCustomMessage("mp-scroll-to", list(id = ns("result"))) }
    add_data_record <- function(d) { rec <- d$record(); if (!is.null(rec)) records$list <- .mp_records_add(records$list, rec); rec }

    shiny::observeEvent(input$run_credibility, {
      u <- umbrella_rec(); if (is.null(u)) return()
      pd <- if (use_diag()) primary_rec() else NULL
      args <- .mp_credibility_args(u$value, if (is.null(pd)) NULL else pd$value, credibility_settings())
      run <- run_engine("classify_umbrella", args)
      if (inherits(run$value, "error")) { errors$credibility <- conditionMessage(run$value); return() }
      parents <- c(deps$credibility, if (!is.null(pd)) "primary_diag")
      rec <- .mp_run_record("credibility", "assess", "classify_umbrella", args, value = run$value, depends_on = parents,
        data_ref = "umbrella_data", warnings = run$warnings, code = .mp_credibility_code(args))
      rec$engine_args <- args; rec$settings <- c(credibility_settings(), list(use_diagnostics = !is.null(pd))); rec$parent_umbrella <- u$value
      records$list <- .mp_records_add(records$list, stamp(rec, parents)); finish("credibility")
    })
    shiny::observeEvent(input$run_grade, {
      u <- umbrella_rec(); r <- grade_resolved(); if (is.null(u) || length(r$unspecified)) return()
      args <- .mp_grade_args(u$value, r$args)
      run <- run_engine("grade_umbrella", args)
      if (inherits(run$value, "error")) { errors$grade <- conditionMessage(run$value); return() }
      rec <- .mp_run_record("grade", "assess", "grade_umbrella", args, value = run$value, depends_on = deps$grade,
        data_ref = "umbrella_data", warnings = run$warnings, code = .mp_grade_code(args))
      rec$engine_args <- args; rec$settings <- r$args; rec$parent_umbrella <- u$value
      records$list <- .mp_records_add(records$list, stamp(rec, deps$grade)); finish("grade")
    })
    shiny::observeEvent(input$run_quality, {
      u <- umbrella_rec(); ov <- quality_overall(); if (is.null(u) || is.null(ov)) return()
      args <- .mp_quality_args(u$value, input$quality_tool %||% "AMSTAR2", ov, isTRUE(input$quality_validate %||% TRUE))
      run <- run_engine("assess_review_quality", args)
      if (inherits(run$value, "error")) { errors$quality <- conditionMessage(run$value); return() }
      rec <- .mp_run_record("quality", "assess", "assess_review_quality", args, value = run$value, depends_on = deps$quality,
        data_ref = "umbrella_data", warnings = run$warnings, code = .mp_quality_code(args))
      rec$engine_args <- args; rec$settings <- list(tool = args$tool, overall = input$quality_overall, validate = args$validate)
      records$list <- .mp_records_add(records$list, stamp(rec, deps$quality)); finish("quality")
    })
    shiny::observeEvent(input$run_overlap, {
      insp <- data$overlap$inspection(); rec_data <- data$overlap$record()
      if (is.null(rec_data) || !isTRUE(insp$ready)) return()
      args <- .mp_overlap_args(rec_data$value, data$overlap$args())
      run <- run_engine("study_overlap", args)
      if (inherits(run$value, "error")) { errors$overlap <- conditionMessage(run$value); return() }
      add_data_record(data$overlap)
      rec <- .mp_run_record("overlap", "assess", "study_overlap", args, value = run$value, depends_on = deps$overlap,
        data_ref = "overlap_data", warnings = run$warnings, code = .mp_overlap_code(args, "cca"))
      rec$engine_args <- args; rec$dataset <- data$overlap$dataset(); rec$mapping <- data$overlap$mapping()
      records$list <- .mp_records_add(records$list, stamp(rec, deps$overlap)); finish("overlap")
    })
    shiny::observeEvent(input$run_selection, {
      u <- umbrella_rec(); strategies <- input$strategies %||% character(); if (is.null(u) || !length(strategies)) return()
      ov <- if ("lowest_overlap" %in% strategies) overlap_rec() else NULL
      args <- .mp_selection_args(u$value, strategies, if (is.null(ov)) NULL else ov$value,
        input$tie_break %||% "most_recent", input$missing_action %||% "exclude", input$overlap_metric %||% "cca")
      run <- run_engine("sensitivity_umbrella_overlap", args)
      if (inherits(run$value, "error")) { errors$selection <- conditionMessage(run$value); return() }
      parents <- c(deps$selection, if (!is.null(ov)) "overlap")
      rec <- .mp_run_record("selection", "assess", "sensitivity_umbrella_overlap", args, value = run$value, depends_on = parents,
        data_ref = "umbrella_data", warnings = run$warnings, code = .mp_selection_code(args))
      rec$engine_args <- args; rec$settings <- args[c("strategies", "tie_break", "missing_action", "overlap_metric")]
      records$list <- .mp_records_add(records$list, stamp(rec, parents)); finish("selection")
    })
    shiny::observeEvent(input$run_primary, {
      insp <- data$primary$inspection(); rec_data <- data$primary$record(); s <- primary_settings()
      if (is.null(rec_data) || !isTRUE(insp$ready)) return()
      if (identical(s$expected_effect, "reported") && is.null(s$reported_effect)) return()
      args <- .mp_primary_args(rec_data$value, data$primary$args(), s)
      run <- run_engine("diagnose_umbrella_primary", args)
      if (inherits(run$value, "error")) { errors$primary_diag <- conditionMessage(run$value); return() }
      add_data_record(data$primary)
      rec <- .mp_run_record("primary_diag", "assess", "diagnose_umbrella_primary", args, value = run$value, depends_on = deps$primary_diag,
        data_ref = "primary_data", warnings = run$warnings, code = .mp_primary_code(args))
      rec$engine_args <- args; rec$settings <- s; rec$dataset <- data$primary$dataset(); rec$mapping <- data$primary$mapping()
      records$list <- .mp_records_add(records$list, stamp(rec, deps$primary_diag)); finish("primary_diag")
    })

    # ---- Results ----------------------------------------------------------------------
    stale_notice <- function(what) shiny::div(class = "mp-empty", shiny::div(class = "mp-empty-title", paste(what, "\u00b7 Run again")),
      shiny::div("This assessment was computed for an earlier version of its inputs and no longer describes the current ones."))
    stale_reason <- function(m) switch(m, overlap = "Membership data changed", primary_diag = "Primary-study data changed",
      credibility = "Umbrella review or diagnostics changed", selection = "Umbrella review or overlap changed", "Umbrella review changed")
    card_tools <- function(key, code, export_ui = NULL) shiny::div(class = "mp-card-tools",
      bslib::popover(shiny::actionButton(ns(paste0("code_", key)), "Code", class = "btn btn-outline-secondary btn-sm"),
        .mp_code_panel(ns(paste0("code_", key, "_text")), code), title = "Reproducible R code", placement = "left"),
      if (!is.null(export_ui)) bslib::popover(shiny::actionButton(ns(paste0("export_", key)), "Export", class = "btn btn-outline-secondary btn-sm"),
        export_ui, title = "Export", placement = "left"))
    table_export <- function(id) shiny::tagList(
      shiny::selectInput(ns(paste0(id, "_format")), "Format", c("Word (.docx)" = "docx", "CSV" = "csv", "PDF" = "pdf"), selected = "csv"),
      shiny::downloadButton(ns(paste0("download_", id)), "Download table", class = "btn-primary btn-sm"))
    plot_export <- function(id) shiny::tagList(
      shiny::selectInput(ns(paste0(id, "_format")), "Format", c("PNG" = "png", "SVG" = "svg", "PDF" = "pdf", "TIFF" = "tiff"), selected = "pdf"),
      shiny::downloadButton(ns(paste0("download_", id)), "Download figure", class = "btn-primary btn-sm"))
    based_on <- function(rec) {
      names_ <- c(umbrella = "umbrella review", overlap = "study overlap", primary_diag = "primary-study diagnostics",
        overlap_data = "membership data", primary_data = "primary-study data")
      parts <- vapply(names(rec$parents), function(pid) sprintf("%s run %s", names_[[pid]] %||% pid, format(rec$parents[[pid]], "%H:%M:%S")), character(1))
      shiny::span(class = "mp-note mp-based-on", paste("Based on", paste(parts, collapse = " and ")))
    }
    result_card <- function(title, help, key, rec, headline, body, export_ui = NULL) shiny::div(class = "mp-result-surface",
      bslib::card(
        bslib::card_header(shiny::div(class = "mp-card-header-row", shiny::span(title, help_icon(help, title)), card_tools(key, rec$code, export_ui))),
        shiny::div(class = "mp-headline", shiny::div(class = "mp-headline-sub", shiny::span(headline), based_on(rec)),
          if (length(rec$warnings)) shiny::div(class = "mp-warning", lapply(rec$warnings, shiny::div))),
        body))

    output$result <- shiny::renderUI({
      m <- method(); rec <- current(m)
      if (is.null(rec)) return(shiny::div(class = "mp-result-surface", shiny::div(class = "mp-empty",
        shiny::div(class = "mp-empty-title", "No result yet"), shiny::div(methods[[m]]$question))))
      if (isTRUE(rec$stale)) return(shiny::div(class = "mp-result-surface", stale_notice(stale_reason(m))))
      switch(m,
        credibility = {
          v <- rec$value; counts <- table(v$EvidenceClass)
          unavailable <- sum(!v$DiagnosticsAvailable)
          result_card("Credibility of each reported result", methods$credibility$help, "credibility", rec,
            paste(sprintf("%s: %d", names(counts)[counts > 0], counts[counts > 0]), collapse = " \u00b7 "),
            shiny::tagList(
              if (unavailable > 0L) shiny::div(class = "mp-warning", sprintf("%d of %d results: largest-study, small-study or excess-significance diagnostics unavailable, so Classes I and II could not be assessed for them.", unavailable, nrow(v))),
              .mp_html_table(v[, c("Outcome", "Review", "Estimate", "lower", "upper", "p.value", "Participants", "I2", "AdequateSize",
                "PredictionExcludesNull", "LargestStudySignificant", "NoSmallStudyEvidence", "NoExcessSignificance", "EvidenceClass")]),
              shiny::div(class = "mp-card-tools mp-tools-right", bslib::popover(shiny::actionButton(ns("export_credibility_plot"), "Export figure", class = "btn btn-outline-secondary btn-sm"), plot_export("credibility_plot"), title = "Export", placement = "left")),
              shiny::plotOutput(ns("credibility_plot"), height = max(380, 60 + 34 * nrow(v)))),
            table_export("credibility_table"))
        },
        grade = {
          v <- rec$value; counts <- table(v$GRADE)
          result_card("Certainty (GRADE) of each reported result", methods$grade$help, "grade", rec,
            paste(sprintf("%s: %d", c(very_low = "Very low", low = "Low", moderate = "Moderate", high = "High")[names(counts)[counts > 0]], counts[counts > 0]), collapse = " \u00b7 "),
            shiny::tagList(
              shiny::p(class = "mp-note", paste("Effective judgements \u00b7", .mp_grade_summary(rec$settings, names(rec$parent_umbrella$data)), "\u00b7 assessed", rec$engine_args$assessment_date)),
              .mp_html_table(v[, c("Outcome", "Review", "StartingCertainty", "RiskOfBias", "Inconsistency", "Indirectness", "Imprecision", "PublicationBias", "Upgrade", "GRADE", "Rationale", "Assessor")])),
            table_export("grade_table"))
        },
        quality = {
          v <- rec$value; counts <- table(tolower(v$Overall), useNA = "ifany")
          result_card("Review quality", methods$quality$help, "quality", rec,
            paste(rec$settings$tool, "\u00b7", paste(sprintf("%s: %d", ifelse(is.na(names(counts)), "not recorded", names(counts)), counts), collapse = " \u00b7 ")),
            .mp_html_table(as.data.frame(v)), table_export("quality_table"))
        },
        overlap = {
          v <- rec$value
          result_card("Study overlap", methods$overlap$help, "overlap", rec,
            sprintf("%d outcome group%s \u00b7 overall CCA %s", nrow(v$overall), if (nrow(v$overall) == 1L) "" else "s",
              paste(sprintf("%s %.1f%% (%s)", v$overall$Outcome, v$overall$CCA.percent, tolower(v$overall$Interpretation)), collapse = ", ")),
            shiny::tagList(
              shiny::h3(class = "mp-subtitle", "Overall corrected covered area"), .mp_html_table(v$overall),
              shiny::h3(class = "mp-subtitle", "Pairwise overlap"), .mp_html_table(v$pairwise),
              shiny::div(class = "mp-choice-row",
                shiny::div(class = "mp-choice", shiny::selectInput(ns("overlap_display"), "Display", .mp_overlap_displays(), selected = shiny::isolate(input$overlap_display) %||% "cca")),
                shiny::div(class = "mp-card-tools mp-tools-right", bslib::popover(shiny::actionButton(ns("export_overlap_plot"), "Export figure", class = "btn btn-outline-secondary btn-sm"), plot_export("overlap_plot"), title = "Export", placement = "left"))),
              shiny::plotOutput(ns("overlap_plot"), height = 560)),
            table_export("overlap_table"))
        },
        selection = {
          v <- rec$value
          result_card("Review selection by strategy", methods$selection$help, "selection", rec,
            sprintf("%d selection%s across %d strateg%s", nrow(v), if (nrow(v) == 1L) "" else "s", length(rec$settings$strategies), if (length(rec$settings$strategies) == 1L) "y" else "ies"),
            .mp_html_table(as.data.frame(v)[, intersect(c("Strategy", "Outcome", "Review", "Estimate", "lower", "upper", "Studies", "Participants", "Year", "Quality", "RiskOfBias", "SelectionMetric", "SelectionScore"), names(v))]),
            table_export("selection_table"))
        },
        primary_diag = {
          v <- rec$value$summary
          result_card("Primary-study diagnostics within each source review", methods$primary_diag$help, "primary_diag", rec,
            sprintf("%d source meta-analys%s diagnosed independently \u00b7 %d with excess significance \u00b7 small-study test available for %d",
              nrow(v), if (nrow(v) == 1L) "is" else "es", sum(v$ExcessSignificance), sum(v$SmallStudyAvailable)),
            shiny::tagList(.mp_html_table(v),
              if (nrow(rec$value$duplicate_audit)) shiny::tagList(shiny::h3(class = "mp-subtitle", "Duplicate study rows"), .mp_html_table(rec$value$duplicate_audit))),
            table_export("primary_table"))
        })
    })

    credibility <- shiny::reactive({ rec <- live("credibility"); shiny::req(rec); rec })
    output$credibility_plot <- shiny::renderPlot(print(mp_fun("plot_umbrella")(credibility()$parent_umbrella, classification = credibility()$value, title = NULL)), res = 105)
    overlap <- shiny::reactive({ rec <- live("overlap"); shiny::req(rec); rec })
    output$overlap_plot <- shiny::renderPlot(print(mp_fun("plot_study_overlap")(overlap()$value, type = input$overlap_display %||% "cca", title = NULL)), res = 105)

    # ---- Exports ------------------------------------------------------------------------
    table_download <- function(id, value) {
      output[[paste0("download_", id)]] <- shiny::downloadHandler(
        filename = function() paste0("metapropul-", gsub("_", "-", id), "-", Sys.Date(), ".", input[[paste0(id, "_format")]] %||% "csv"),
        content = function(file) {
          format <- input[[paste0(id, "_format")]] %||% "csv"; df <- as.data.frame(value())
          if (format == "csv") utils::write.csv(df, file, row.names = FALSE, na = "") else gt::gtsave(gt::gt(df), filename = file)
        })
    }
    plot_download <- function(id, draw, width = 10, height = 7) {
      output[[paste0("download_", id)]] <- shiny::downloadHandler(
        filename = function() paste0("metapropul-", gsub("_", "-", id), "-", Sys.Date(), ".", input[[paste0(id, "_format")]] %||% "pdf"),
        content = function(file) {
          .mp_open_plot_device(file, input[[paste0(id, "_format")]] %||% "pdf", width, if (is.function(height)) height() else height)
          on.exit(grDevices::dev.off(), add = TRUE); print(draw())
        })
    }
    table_download("credibility_table", function() credibility()$value)
    plot_download("credibility_plot", function() mp_fun("plot_umbrella")(credibility()$parent_umbrella, classification = credibility()$value, title = NULL),
      height = function() max(6, 1 + 0.4 * nrow(credibility()$value)))
    table_download("grade_table", function() live("grade")$value)
    table_download("quality_table", function() live("quality")$value)
    table_download("overlap_table", function() { v <- overlap()$value; if (nrow(v$pairwise)) v$pairwise else v$overall })
    plot_download("overlap_plot", function() mp_fun("plot_study_overlap")(overlap()$value, type = input$overlap_display %||% "cca", title = NULL), width = 9, height = 8)
    table_download("selection_table", function() live("selection")$value)
    table_download("primary_table", function() live("primary_diag")$value$summary)

    list(method = method, record = function(id) current(id), errors = errors, grade_resolved = grade_resolved)
  })
}
