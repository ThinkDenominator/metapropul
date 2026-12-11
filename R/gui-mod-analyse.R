# Shiny module for the D3 Analyse stage (M2): the primary meta-analysis.
#
# Inherits the data structure and mappings from the Data module, exposes only
# the choices that remain selectable for that structure, shows a progressive
# readiness line, and on Run creates the canonical primary run record (frozen
# data, mapping, arguments, fitted value, warnings, code). Controls describe
# the next analysis; the result on screen is always the last successful run.

#' @keywords internal
#' @noRd
.mp_analyse_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    # D4.0 analysis bar: settings at the top, Options beside Run.
    bslib::card(
      class = "mp-analyse-card mp-setup gta-bar",
      shiny::uiOutput(ns("inherited")),
      shiny::uiOutput(ns("choices")),
      shiny::div(class = "mp-bar-run gta-bar-run",
        shiny::uiOutput(ns("ready")),
        shiny::uiOutput(ns("options_menu")))
    ),
    shiny::div(class = "mp-results", shiny::uiOutput(ns("stale")), shiny::uiOutput(ns("result")))
  )
}

#' @keywords internal
#' @noRd
.mp_analyse_server <- function(id, data, records, symbol = "my_data") {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    choice_ids <- unique(unlist(lapply(.mp_structures("meta"), function(s)
      vapply(.mp_analysis_spec(s)$choices, `[[`, character(1), "id"))))

    spec <- shiny::reactive(.mp_analysis_spec(data$structure()))

    # Values the user has chosen (defaults otherwise); describe the NEXT run.
    values <- shiny::reactive({
      sp <- spec()
      inputs <- stats::setNames(lapply(choice_ids, function(cid) input[[cid]]), choice_ids)
      .mp_choice_values(sp, inputs)
    })

    next_args <- shiny::reactive({
      rec <- data$record()
      if (is.null(rec)) return(NULL)
      .mp_analysis_args(spec(), data$args(), values(), data = rec$value)
    })

    # ---- Inherited specification -------------------------------------------
    output$inherited <- shiny::renderUI({
      s <- data$structure()
      d <- data$dataset()
      m <- data$mapping()
      chips <- NULL
      if (!is.null(d)) {
        chips <- lapply(s$roles, function(role) {
          column <- m[[role$id]]
          if (is.null(column) || !nzchar(column)) {
            if (isTRUE(role$required)) shiny::span(class = "mp-chip mp-chip-missing", role$label, ": ", "unmapped") else NULL
          } else shiny::span(class = "mp-chip", role$label, ": ", shiny::code(column))
        })
      }
      shiny::div(class = "mp-inherited",
        shiny::div(class = "mp-inherited-line",
          shiny::span(class = "mp-inherited-structure", s$label),
          if (!is.null(d)) shiny::span(class = "mp-note",
            sprintf(" \u00b7 %s \u00b7 %d rows", d$name, d$rows)),
          shiny::actionLink(ns("goto_data"), "Change in Data", class = "mp-inherited-link",
            icon = shiny::icon("arrow-left"))
        ),
        if (!is.null(d)) shiny::div(class = "mp-chips", chips),
        if (is.null(d)) shiny::p(class = "mp-note", "Load and map a dataset in Data. The structure chosen there decides which analytical choices appear here.")
      )
    })

    # ---- Choices --------------------------------------------------------------
    control <- function(choice, current) {
      cid <- ns(choice$id)
      label <- if (!is.null(choice$note)) shiny::tagList(choice$label, bslib::popover(
        shiny::span(class = "mp-help-icon", shiny::icon("circle-info")), choice$note, title = choice$label))
      else choice$label
      switch(choice$type,
        radio = shiny::radioButtons(cid, label, choice$choices, selected = current, inline = TRUE),
        select = shiny::selectInput(cid, label, choice$choices, selected = current, width = "100%"),
        checkbox = shiny::checkboxInput(cid, label, value = isTRUE(current)),
        numeric = shiny::numericInput(cid, label, current, min = 0, step = 0.05, width = "100%"),
        text = shiny::textInput(cid, label, current, width = "100%")
      )
    }

    output$choices <- shiny::renderUI({
      sp <- spec()
      current <- shiny::isolate(values())
      groups <- split(sp$choices, vapply(sp$choices, `[[`, character(1), "group"))
      render_group <- function(group, class) {
        if (is.null(group)) return(NULL)
        shiny::div(class = class, lapply(group, function(choice) {
          hidden <- (!is.null(choice$show_if) && !isTRUE(choice$show_if(current))) ||
            (isTRUE(choice$requires_subgroup) && is.null(data$args()$subgroup))
          shiny::div(class = paste("mp-choice", if (hidden) "mp-choice-hidden"),
            `data-choice` = ns(choice$id), control(choice, current[[choice$id]]))
        }))
      }
      shiny::tagList(
        render_group(groups$method, "mp-choice-row mp-choice-row-method"),
        shiny::div(class = "mp-choice-row mp-choice-row-model",
          render_group(groups$model, "mp-choice-group"))
      )
    })

    # Options (D4.0 drop-down beside Run): the same controls as before, in the
    # same popover; rendered on their own so a changed value never redraws them.
    output$options_menu <- shiny::renderUI({
      sp <- spec()
      current <- shiny::isolate(values())
      options <- Filter(function(choice) identical(choice$group, "options"), sp$choices)
      if (!length(options)) return(NULL)
      shiny::div(class = "gta-opt mp-opt",
        bslib::popover(
          .mp_options_button(ns("options")),
          shiny::div(class = "mp-choice-group mp-choice-group-options", lapply(options, function(choice) {
            hidden <- (!is.null(choice$show_if) && !isTRUE(choice$show_if(current))) ||
              (isTRUE(choice$requires_subgroup) && is.null(data$args()$subgroup))
            shiny::div(class = paste("mp-choice", if (hidden) "mp-choice-hidden"),
              `data-choice` = ns(choice$id), control(choice, current[[choice$id]]))
          })),
          title = .mp_text("options"), placement = "bottom"))
    })
    # The Options badge counts the options changed from their defaults.
    shiny::observe({
      sp <- spec(); v <- values()
      defaults <- .mp_choice_defaults(sp)
      ids <- vapply(Filter(function(choice) identical(choice$group, "options"), sp$choices), `[[`, character(1), "id")
      n <- sum(vapply(ids, function(cid) !identical(v[[cid]], defaults[[cid]]), logical(1)))
      session$sendCustomMessage("mp-opt-badge", list(id = ns("options"), n = n))
    })

    # Keep conditional controls in step without re-rendering (so typed values survive).
    shiny::observe({
      sp <- spec(); v <- values()
      for (choice in sp$choices) {
        if (is.null(choice$show_if) && !isTRUE(choice$requires_subgroup)) next
        show <- (is.null(choice$show_if) || isTRUE(choice$show_if(v))) &&
          (!isTRUE(choice$requires_subgroup) || !is.null(data$args()$subgroup))
        session$sendCustomMessage("mp-toggle-choice", list(
          id = ns(choice$id), show = show))
      }
    })

    # ---- Run ------------------------------------------------------------------
    last_error <- shiny::reactiveVal(NULL)
    run_count <- shiny::reactiveVal(0L)

    current_record <- shiny::reactive({
      recs <- records$list
      rec <- recs[["fit"]]
      if (is.null(rec) || !isTRUE(rec$ok)) NULL else rec
    })

    changed_since_run <- shiny::reactive({
      rec <- current_record()
      if (is.null(rec)) return(FALSE)
      !identical(rec$args_frozen, .mp_frozen_args(next_args()))
    })

    output$ready <- shiny::renderUI({
      d <- data$dataset()
      insp <- data$inspection()
      rec <- current_record()
      k <- if (is.null(d)) NULL else d$rows
      state <- if (is.null(d)) {
        list(ready = FALSE, text = "Load data in Data to begin.")
      } else if (!isTRUE(insp$ready)) {
        list(ready = FALSE, text = paste0("Choose a column for: ", paste(insp$unmapped, collapse = ", "), " \u2014 in Data."))
      } else {
        list(ready = TRUE, text = paste0("Ready \u00b7 ", .mp_spec_line(
          data$structure(), values(), k,
          has_subgroup = !is.null(data$args()$subgroup))))
      }
      error <- last_error()
      shiny::tagList(
        shiny::div(class = paste("mp-ready", if (state$ready) "is-ready"),
          shiny::span(class = "mp-ready-text", shiny::span(class = "mp-dot"),
            if (state$ready) shiny::icon("check") else NULL, state$text,
            if (!is.null(rec) && changed_since_run()) shiny::span(class = "mp-changed",
              " \u00b7 settings changed since the last run")),
          shiny::actionButton(ns("run"), "Run analysis", icon = shiny::icon("play"),
            class = "btn-primary", disabled = if (state$ready) NULL else "disabled")
        ),
        if (!is.null(error)) shiny::div(class = "mp-error",
          shiny::strong("Analysis could not be completed: "), error,
          if (!is.null(rec)) shiny::span(class = "mp-note", " The previous result below is unchanged."))
      )
    })

    shiny::observeEvent(input$run, {
      rec_data <- data$record()
      insp <- data$inspection()
      if (is.null(rec_data) || !isTRUE(insp$ready)) return()
      sp <- spec()
      args <- next_args()
      warnings <- character()
      value <- withCallingHandlers(
        tryCatch(do.call(getExportedValue("metapropul", sp$fun), args), error = function(e) e),
        warning = function(w) {
          warnings <<- c(warnings, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      )
      if (inherits(value, "error")) {
        last_error(conditionMessage(value))
        shiny::showNotification(paste("Analysis could not be completed:", conditionMessage(value)),
          type = "error", duration = 8)
        return()
      }
      last_error(NULL)
      code_args <- args; code_args$data <- quote(my_data)
      fit_code <- paste(c(.mp_model_comment(sp, values()),
        .mp_code_call(sp$fun, code_args, assign_to = "fit")), collapse = "\n")
      record <- .mp_run_record("fit", "analyse", sp$fun, code_args, value = value,
        depends_on = symbol, data_ref = symbol, warnings = unique(warnings),
        code = fit_code)
      record$args_frozen <- .mp_frozen_args(args)
      # Complete frozen specification for provenance and for downstream stages
      # (Explore refits from these, never from live controls).
      record$engine_args <- args
      record$mapping <- data$mapping()
      record$structure <- data$structure()$id
      record$values <- values()
      record$data_code <- rec_data$code
      record$dataset <- data$dataset()
      records$list <- .mp_records_add(records$list, rec_data)
      records$list <- .mp_records_add(records$list, record)
      run_count(run_count() + 1L)
      shiny::showNotification(sprintf("Analysis complete: %d studies included.", value$meta$k),
        type = "message", duration = 5)
      # The result is the dominant surface: bring it into view.
      session$sendCustomMessage("mp-scroll-to", list(id = ns("result")))
    })

    shiny::observeEvent(input$goto_data, session$userData$goto_stage("data"))

    # ---- Result ---------------------------------------------------------------
    fit <- shiny::reactive({ rec <- current_record(); shiny::req(rec); rec$value })
    plot_height <- shiny::reactive(.mp_forest_height(fit()))

    output$result <- shiny::renderUI({
      rec <- current_record()
      if (is.null(rec)) {
        return(shiny::div(class = "mp-result-surface",
          shiny::div(class = "mp-empty",
            shiny::div(class = "mp-empty-title", "No analysis has been run"),
            shiny::div("The pooled estimate, forest plot and summary table will appear here after Run."))))
      }
      head <- .mp_headline(rec$value)
      spec_text <- .mp_spec_line(rec$structure, rec$values, rec$value$meta$k,
        has_subgroup = !is.null(rec$mapping$subgroup))
      # D4.0: the result on the left, the Customise panel docked on its right.
      shiny::div(class = "mp-result-surface gta-res-row", shiny::div(class = "mp-result-main gta-results",
        bslib::card(
          bslib::card_header(shiny::div(class = "mp-card-header-row",
            shiny::span("Primary result", bslib::popover(
              shiny::span(class = "mp-help-icon", shiny::icon("circle-info")),
              paste0("The pooled estimate with its 95% confidence interval and, for random-effects models, the prediction interval. The forest plot shows each study's estimate, its weight and the pooled result. Q, I\u00b2 and \u03c4\u00b2 describe heterogeneity; they do not by themselves decide whether pooling is appropriate."),
              title = "How to read this")),
            shiny::div(class = "mp-card-tools",
              .mp_customise_button(ns("forest_customise")),
              bslib::popover(shiny::actionButton(ns("code_fit"), "Code", class = "btn btn-outline-secondary btn-sm"),
                shiny::uiOutput(ns("code_fit_panel")),
                title = "Reproducible R code", placement = "left"),
              bslib::popover(shiny::actionButton(ns("export_fit"), "Export", class = "btn btn-outline-secondary btn-sm"),
                shiny::selectInput(ns("forest_format"), "Forest plot format",
                  c("PNG" = "png", "SVG" = "svg", "PDF" = "pdf", "TIFF" = "tiff"), selected = "pdf"),
                shiny::downloadButton(ns("download_forest"), "Download forest plot", class = "btn-primary btn-sm"),
                title = "Export", placement = "left")
            ))),
          shiny::div(class = "mp-headline",
            shiny::div(class = "mp-headline-main", head$pooled),
            shiny::div(class = "mp-headline-sub",
              shiny::span(spec_text),
              if (!is.na(head$prediction)) shiny::span("Prediction interval ", head$prediction),
              if (!is.na(head$p_value)) shiny::span(head$p_value),
              if (!is.na(head$q)) shiny::span(head$q),
              if (!is.na(head$i2)) shiny::span(head$i2),
              if (!is.na(head$tau2)) shiny::span(head$tau2),
              if (!is.na(head$subgroup_test)) shiny::span(head$subgroup_test)),
            shiny::div(class = "mp-interpretation", .mp_interpretation(rec$value)),
            if (length(rec$warnings)) shiny::div(class = "mp-warning",
              lapply(rec$warnings, function(w) shiny::div(w)))
          ),
          shiny::div(class = "mp-plot-box", shiny::imageOutput(ns("forest"), width = "100%", height = "auto")),
          shiny::uiOutput(ns("forest_export_note"))
        ),
        bslib::card(
          bslib::card_header(shiny::div(class = "mp-card-header-row",
            shiny::span("Summary table"),
            shiny::div(class = "mp-card-tools",
              bslib::popover(shiny::actionButton(ns("code_table"), "Code", class = "btn btn-outline-secondary btn-sm"),
                .mp_code_panel(ns("code_table_text"), "table_meta(fit)"), title = "Reproducible R code", placement = "left"),
              bslib::popover(shiny::actionButton(ns("export_table"), "Export", class = "btn btn-outline-secondary btn-sm"),
                shiny::selectInput(ns("table_format"), "Table format",
                  c("Word (.docx)" = "docx", "CSV" = "csv", "PDF" = "pdf")),
                shiny::downloadButton(ns("download_table"), "Download table", class = "btn-primary btn-sm"),
                title = "Export", placement = "left")
            ))),
          shiny::htmlOutput(ns("table"))
        ),
        bslib::accordion(
          open = FALSE,
          bslib::accordion_panel("Audit",
            shiny::uiOutput(ns("audit"))),
          bslib::accordion_panel("Full summary",
            shiny::verbatimTextOutput(ns("summary")))
        )
      ), .mp_forest_customise_ui(ns, rec$value, applied = shiny::isolate(applied())))
    })

    # D4.0 analysis state: when the pending settings differ from the ones that
    # made the result on screen, a stale note above it says so, with the
    # settings used. Its own output, so the result is never redrawn for it.
    output$stale <- shiny::renderUI({
      rec <- current_record()
      if (is.null(rec) || !isTRUE(changed_since_run())) return(NULL)
      .mp_stale_note(.mp_spec_line(rec$structure, rec$values, rec$value$meta$k,
        has_subgroup = !is.null(rec$mapping$subgroup)), rec$code)
    })

    # ---- Forest customisation: one source for preview, download and code ------
    # D4.0 cumulative applied state (standard section 8.6). `applied` holds
    # every presentation setting in force. Apply adds the label fields that
    # are not blank (blank = keep), returns the rows marked "Use default" to
    # the package default, and takes the show, number, order and colour
    # controls as they stand; the label fields are then emptied with the
    # applied text as placeholder. Reset returns everything to the package
    # defaults. The preview, the download, the code and the session script
    # all draw from this one state; nothing is refitted.
    applied <- shiny::reactiveVal(list())
    label_defaults <- shiny::reactive(getExportedValue("metapropul", "forest_labels")(fit()))
    text_keys <- function(defaults) c("plot_title", paste0("fl_", setdiff(names(defaults), "title")))
    refresh_fields <- function(state, defaults) {
      for (key in text_keys(defaults)) shiny::updateTextInput(session, key, value = "",
        placeholder = .mp_cust_placeholder(key, state, defaults))
      shiny::updateTextInput(session, "forest_use_default", value = "")
    }
    shiny::observeEvent(input$forest_apply, {
      defaults <- label_defaults()
      state <- applied()
      use_default <- strsplit(input$forest_use_default %||% "", ",", fixed = TRUE)[[1]]
      for (key in intersect(trimws(use_default), text_keys(defaults))) state[[key]] <- NULL
      for (key in text_keys(defaults)) {
        value <- input[[key]]
        if (!is.null(value) && nzchar(trimws(value))) state[[key]] <- trimws(value)
      }
      state$show_weights <- input$forest_show_weights %||% TRUE
      state$show_heterogeneity <- input$forest_show_heterogeneity %||% TRUE
      state$show_prediction <- input$forest_show_prediction %||% TRUE
      state$digits_effect <- input$forest_digits_effect
      state$digits_weight <- input$forest_digits_weight
      state$sort <- input$forest_sort %||% "default"
      state$colour <- input$forest_colour %||% "blue"
      applied(state)
      refresh_fields(state, defaults)
      shiny::showNotification("Changes applied.", type = "message", duration = 3)
    })
    shiny::observeEvent(input$forest_reset, {
      applied(list())
      refresh_fields(list(), label_defaults())
      shiny::updateCheckboxInput(session, "forest_show_weights", value = TRUE)
      shiny::updateCheckboxInput(session, "forest_show_heterogeneity", value = TRUE)
      shiny::updateCheckboxInput(session, "forest_show_prediction", value = TRUE)
      shiny::updateNumericInput(session, "forest_digits_effect", value = NA)
      shiny::updateNumericInput(session, "forest_digits_weight", value = NA)
      shiny::updateSelectInput(session, "forest_sort", selected = "default")
      shiny::updateSelectInput(session, "forest_colour", selected = "blue")
    })
    forest_style <- shiny::reactive(.mp_forest_style_from(applied(), label_defaults()))
    forest_title <- shiny::reactive(applied()$plot_title)
    forest_code <- shiny::reactive(.mp_forest_code(
      .mp_forest_call_args(forest_style(), title = forest_title())))
    draw_forest <- function(title = NULL) {
      args <- .mp_forest_call_args(forest_style(), title = title)
      do.call(getExportedValue("metapropul", "forest_meta"), c(list(fit()), args))
    }

    # Drawn at the size of the download and scaled to the card (never cropped).
    output$forest <- shiny::renderImage({
      .mp_forest_image(function() draw_forest(title = forest_title()), plot_height(), session, "forest", width_in = 11, res = 110)
    }, deleteFile = TRUE)
    shiny::outputOptions(output, "forest", suspendWhenHidden = FALSE)

    output$forest_export_note <- shiny::renderUI({
      shiny::p(class = "mp-export-note", .mp_forest_export_note(fit(), plot_height()))
    })

    output$code_fit_panel <- shiny::renderUI({
      rec <- current_record(); shiny::req(rec)
      .mp_code_panel(ns("code_fit_text"),
        paste(c(rec$data_code, rec$code, "summary(fit)", forest_code()), collapse = "\n"))
    })
    shiny::outputOptions(output, "code_fit_panel", suspendWhenHidden = FALSE)
    # The session script (Report) follows the fit with its summary and the
    # forest call for the current customisation; a display-only follow-up.
    # It is kept in records$after, not in the record itself: writing to
    # records$list on every keystroke re-rendered this whole stage (and every
    # other stage reading the records), which emptied the field being typed in.
    shiny::observe({
      rec <- records$list[["fit"]]
      if (is.null(rec) || !isTRUE(rec$ok)) return()
      after <- c("summary(fit)", forest_code())
      if (!identical(records$after[["fit"]], after)) records$after[["fit"]] <- after
      style <- .mp_forest_call_args(forest_style(), title = NULL)
      if (!identical(records$style, style)) records$style <- style
    })

    output$table <- shiny::renderUI({
      shiny::HTML(gt::as_raw_html(getExportedValue("metapropul", "table_meta")(fit(), title = NULL)))
    })

    output$summary <- shiny::renderPrint(summary(fit()))

    output$audit <- shiny::renderUI({
      rec <- current_record(); shiny::req(rec)
      excluded <- rec$value[["excluded_data"]]
      n_excluded <- if (is.data.frame(excluded)) nrow(excluded) else 0L
      rows <- list(
        c("Analysis", rec$fun),
        c("Rows supplied", as.character(rec$dataset$rows)),
        c("Studies fitted", as.character(rec$value$meta$k)),
        c("Rows excluded", as.character(n_excluded)),
        c("Run", format(rec$created, "%Y-%m-%d %H:%M:%S"))
      )
      shiny::tagList(
        shiny::tags$table(class = "mp-inspect-table",
          shiny::tags$tbody(lapply(rows, function(r) shiny::tags$tr(shiny::tags$td(r[1]), shiny::tags$td(r[2]))))),
        if (length(rec$warnings)) shiny::div(class = "mp-warning",
          shiny::strong("Warnings"), lapply(rec$warnings, function(w) shiny::div(w))),
        if (n_excluded > 0L) shiny::div(class = "mp-note",
          "Excluded rows are listed in fit$excluded_data with the reason for exclusion.")
      )
    })

    output$download_forest <- shiny::downloadHandler(
      filename = function() paste0("metapropul-forest-", Sys.Date(), ".", input$forest_format %||% "pdf"),
      content = function(file) {
        format <- input$forest_format %||% "pdf"
        height <- max(7, plot_height() / 110)
        .mp_open_plot_device(file, format, 11, height)
        on.exit(grDevices::dev.off(), add = TRUE)
        draw_forest(title = forest_title())
      }
    )

    output$download_table <- shiny::downloadHandler(
      filename = function() paste0("metapropul-results-", Sys.Date(), ".", input$table_format %||% "docx"),
      content = function(file) {
        object <- fit()
        format <- input$table_format %||% "docx"
        if (format == "csv") {
          utils::write.csv(object$table, file, row.names = FALSE, na = "")
        } else {
          getExportedValue("metapropul", "table_meta")(object, save_as = format, filename = file)
        }
      }
    )

    list(
      record = current_record,
      fitted = shiny::reactive(!is.null(current_record())),
      changed = changed_since_run,
      values = values,
      next_args = next_args,
      run_count = run_count,
      last_error = last_error,
      forest_code = forest_code
    )
  })
}

# The Customise figure panel of the forest plot (D4.0 section 8). Sections in
# the standard order: Title, Labels, Show or hide, Numbers, Order and colour
# (Size is not offered: forest plots are sized from their rows). Label fields
# come from forest_labels(); each is empty, with the applied text (or the
# package default) as placeholder, and has a Use default action. Input ids are
# unchanged; Apply and Reset redraw the stored result (nothing is refitted).
#' @keywords internal
#' @noRd
.mp_forest_customise_ui <- function(ns, fit, applied = list()) {
  defaults <- getExportedValue("metapropul", "forest_labels")(fit)
  row <- function(id, label) {
    current <- .mp_cust_placeholder(id, applied, defaults)
    input <- shiny::tagAppendAttributes(shiny::textInput(ns(id), label, placeholder = current),
      `aria-label` = paste("New text for", current), class = "gta-cust-input", .cssSelector = "input")
    shiny::div(class = "gta-cust-row", input,
      shiny::tags$button(type = "button", class = "gta-cust-default", `data-gta-key` = id,
        title = "Use default", `aria-label` = paste("Use default for", label), shiny::HTML("&#8634;")))
  }
  field <- function(key, label) if (!is.null(defaults[[key]])) row(paste0("fl_", key), label)
  section <- function(heading, ...) {
    fields <- Filter(Negate(is.null), list(...))
    if (!length(fields)) return(NULL)
    shiny::div(class = "gta-cust-section", shiny::div(class = "gta-cust-heading", heading), fields)
  }
  # Options show their applied value; data-gta-default is the package default.
  option <- function(tag, default, selector = "input") shiny::tagAppendAttributes(tag, `data-gta-default` = default, .cssSelector = selector)
  value <- function(key, default) if (is.null(applied[[key]])) default else applied[[key]]
  shiny::tags$aside(
    id = ns("forest_customise"), class = "gta-customise gta-cust-fig mp-forest-customise",
    `aria-label` = "Customise figure", `data-gta-has-applied` = if (length(applied)) "1" else "0",
    shiny::div(class = "gta-cust-head",
      shiny::span(class = "gta-cust-title", "Customise figure"),
      shiny::span(class = "gta-cust-head-end",
        shiny::span(class = "gta-cust-count gta-cust-count-none gta-fig-count", role = "status",
          `aria-live` = "polite", "No changes"),
        shiny::tags$button(type = "button", class = "gta-icon-btn gta-fig-close",
          `aria-label` = "Close Customise", title = "Close Customise",
          shiny::icon("xmark", `aria-hidden` = "true")))),
    shiny::div(class = "gta-cust-body",
      section("Title", row("plot_title", "Title")),
      section("Labels",
        field("study", "Study column"), field("events", "Events"), field("total", "Total"),
        field("mean", "Mean"), field("sd", "SD"), field("person_time", "Person-time"),
        field("experimental", "Experimental group"), field("control", "Control group"),
        field("effect", "Effect column"), field("ci", "Interval column"), field("weight", "Weight column"),
        field("subgroup", "Subgroup heading"), field("pooled", "Pooled row"),
        field("prediction", "Prediction interval row"), field("axis", "Axis label"),
        field("footer", "Footer note")),
      section("Show or hide",
        option(shiny::checkboxInput(ns("forest_show_weights"), "Show weights", value("show_weights", TRUE)), "true"),
        option(shiny::checkboxInput(ns("forest_show_heterogeneity"), "Show heterogeneity statistics", value("show_heterogeneity", TRUE)), "true"),
        option(shiny::checkboxInput(ns("forest_show_prediction"), "Show prediction interval", value("show_prediction", TRUE)), "true")),
      section("Numbers",
        option(shiny::numericInput(ns("forest_digits_effect"), "Decimals: estimate and interval", value = value("digits_effect", NA), min = 0, max = 4, step = 1), ""),
        option(shiny::numericInput(ns("forest_digits_weight"), "Decimals: weights", value = value("digits_weight", NA), min = 0, max = 3, step = 1), "")),
      section("Order and colour",
        option(shiny::selectInput(ns("forest_sort"), "Row order", c(
          "Package default" = "default", "Effect size" = "effect",
          "Study label (A to Z)" = "study", "Weight" = "weight", "Data order" = "data"),
          selected = value("sort", "default")), "default", "select"),
        option(shiny::selectInput(ns("forest_colour"), "Squares and diamond", c(
          "Blue (default)" = "blue", "Black" = "black", "Dark green" = "darkgreen",
          "Dark red" = "darkred", "Grey" = "grey40"), selected = value("colour", "blue")), "blue", "select")),
      shiny::div(class = "gta-cust-note", "The numbers never change: settings apply to the preview, the download and the code. In code they are plain arguments of forest_meta(), shown by Code."),
      # Rows marked "Use default", sent with the next Apply (set by the panel script).
      shiny::div(class = "gta-cust-hidden", `aria-hidden` = "true",
        shiny::textInput(ns("forest_use_default"), NULL, ""))
    ),
    shiny::div(class = "gta-cust-foot mp-apply-row",
      shiny::actionButton(ns("forest_apply"), "Apply changes", class = "btn btn-primary gta-fig-apply"),
      shiny::actionButton(ns("forest_reset"), "Reset", class = "btn btn-outline-secondary gta-fig-reset"),
      shiny::span(class = "gta-cust-hint", "Blank = keep"))
  )
}

# Placeholder of a Customise label field: the applied text, else the package
# default (forest_labels()), else a word saying there is none.
#' @keywords internal
#' @noRd
.mp_cust_placeholder <- function(key, applied, defaults) {
  if (!is.null(applied[[key]]) && nzchar(applied[[key]])) return(applied[[key]])
  if (identical(key, "plot_title")) return("No title")
  default <- defaults[[sub("^fl_", "", key)]]
  if (!is.null(default) && nzchar(default)) default else "Default"
}

# D4.0 stale note: shown above a result whose settings differ from the
# pending ones, with a "Settings used" disclosure (the specification line and
# the code that made the result on screen).
#' @keywords internal
#' @noRd
.mp_stale_note <- function(spec, code) {
  shiny::div(class = "mp-stale", role = "status",
    shiny::div(class = "mp-stale-text", shiny::icon("triangle-exclamation", `aria-hidden` = "true"),
      "The selections have changed since this result was made. Run again to update it."),
    shiny::tags$details(class = "mp-settings-used",
      shiny::tags$summary("Settings used"),
      if (!is.null(spec)) shiny::div(class = "mp-note", spec),
      shiny::tags$pre(class = "mp-code", code)))
}

# D4.0 result header: the Customise button opens the right-hand panel `target`.
# A plain button (not a Shiny input): opening the panel changes nothing in R.
#' @keywords internal
#' @noRd
.mp_customise_button <- function(target) {
  shiny::tags$button(type = "button", class = "gta-tb mp-tb-customise",
    `aria-pressed` = "false", `aria-controls` = target, `data-mp-customise` = target,
    title = .mp_text("customise_title"),
    shiny::icon("sliders", `aria-hidden` = "true"),
    shiny::span(class = "gta-tb-label", .mp_text("customise")))
}

# D4.0 Options button: sliders, label, a badge counting changed options, caret.
# It stays the trigger of the module's existing Options popover.
#' @keywords internal
#' @noRd
.mp_options_button <- function(id) {
  shiny::actionButton(id, shiny::tagList(
      shiny::icon("sliders", `aria-hidden` = "true"),
      shiny::span(class = "gta-tb-label", .mp_text("options")),
      shiny::span(class = "gta-badge", hidden = NA, `aria-hidden` = "true"),
      shiny::icon("caret-down", class = "gta-caret", `aria-hidden` = "true")),
    class = "gta-tb gta-opt-btn mp-options-btn", title = .mp_text("options_title"))
}

# Arguments with the data frame replaced by a fingerprint, for change detection.
#' @keywords internal
#' @noRd
.mp_frozen_args <- function(args) {
  if (is.null(args)) return(NULL)
  if (is.data.frame(args$data)) {
    args$data <- list(dim = dim(args$data), names = names(args$data),
      digest = sum(as.numeric(unlist(lapply(args$data, function(x) if (is.numeric(x)) x else nchar(as.character(x)))), na.rm = TRUE)))
  }
  args
}

#' @keywords internal
#' @noRd
.mp_code_panel <- function(id, code) {
  shiny::div(class = "mp-code-panel",
    shiny::tags$pre(id = id, class = "mp-code", code),
    shiny::tags$button(type = "button", class = "btn btn-outline-secondary btn-sm",
      onclick = sprintf("(function(b){var t=document.getElementById('%s').textContent;var done=function(){b.textContent='Copied';setTimeout(function(){b.textContent='Copy code';},1400);};if(navigator.clipboard&&window.isSecureContext){navigator.clipboard.writeText(t).then(done);}else{var ta=document.createElement('textarea');ta.value=t;document.body.appendChild(ta);ta.select();try{document.execCommand('copy');}catch(e){}document.body.removeChild(ta);done();}})(this)", id),
      "Copy code")
  )
}
