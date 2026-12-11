# Shiny module for the D3 Data stage: Import -> Map -> Inspect.
#
# One module instance handles one dataset. The meta-analysis mode uses one
# instance (the analysis dataset); the umbrella-review mode uses three (review
# results, review-study membership, primary-study estimates). The module is
# internal and is reached from inst/shiny/metapropul via getFromNamespace.
# shiny and bslib are Suggests: every call is namespaced and nothing here runs
# at package load.

.mp_ns_ids <- function(structure) vapply(structure$roles, `[[`, character(1), "id")

#' @keywords internal
#' @noRd
.mp_data_ui <- function(id, examples = NULL, structures, fixed_structure = NULL,
                        row_noun = "rows", host_data = NULL) {
  ns <- shiny::NS(id)
  has_examples <- length(examples) > 0L
  sources <- c("Upload a file" = "upload", "From this R session" = "environment")
  if (has_examples) sources <- c("Try an example dataset" = "example", sources)
  # Data handed over by a host application open first; the other sources stay.
  if (!is.null(host_data)) sources <- c(stats::setNames("host", .mp_text("data_source_host")), sources)
  structure_choices <- NULL
  if (is.null(fixed_structure)) {
    types <- unique(vapply(structures, `[[`, character(1), "type"))
    structure_choices <- lapply(types, function(type) {
      items <- Filter(function(s) identical(s$type, type), structures)
      stats::setNames(vapply(items, `[[`, character(1), "id"),
        vapply(items, `[[`, character(1), "label"))
    })
    names(structure_choices) <- types
  }

  step <- function(n, title, help = NULL) shiny::div(class = "mp-card-header-row",
    shiny::span(shiny::span(class = "mp-step-no", n), title, help))

  shiny::tagList(
    # Step 1: Import. Full width and first, so it is the first thing seen in
    # any window: a short dialog, the Viewer pane or a browser tab.
    bslib::card(
      class = "mp-data-card mp-import-card mp-setup", fill = FALSE,
      bslib::card_header(step("1", "Import your data")),
      shiny::div(class = "mp-source-tiles",
        shiny::radioButtons(ns("source"), NULL, sources, inline = TRUE,
          selected = if (!is.null(host_data)) "host" else if (has_examples) "example" else "upload")),
      shiny::div(class = "mp-source-body",
        if (has_examples) shiny::conditionalPanel(
          sprintf("input['%s'] == 'example'", ns("source")),
          shiny::selectInput(ns("example"), "Example dataset", .mp_example_choices(examples), width = "100%")
        ),
        shiny::conditionalPanel(
          sprintf("input['%s'] == 'upload'", ns("source")),
          shiny::div(class = "mp-inline-options",
            shiny::fileInput(ns("upload"), "Choose a CSV or Excel file",
              accept = c(".csv", ".txt", ".tsv", ".xls", ".xlsx", "text/csv"), width = "24rem",
              buttonLabel = "Browse\u2026", placeholder = "No file chosen"),
            shiny::checkboxInput(ns("header"), "First row contains column names", TRUE),
            shiny::selectInput(ns("separator"), "CSV separator",
              c("Comma" = ",", "Semicolon" = ";", "Tab" = "\t"), width = "11rem")
          ),
          shiny::p(class = "mp-note", "CSV settings are ignored for Excel workbooks; the first worksheet is imported. Your data stay in this R session.")
        ),
        shiny::conditionalPanel(
          sprintf("input['%s'] == 'environment'", ns("source")),
          shiny::div(class = "mp-inline-options",
            shiny::selectInput(ns("environment"), "Data frame", c("Choose a data frame" = ""), width = "24rem"),
            shiny::actionButton(ns("refresh_environment"), "Refresh", icon = shiny::icon("rotate"),
              class = "btn btn-outline-secondary btn-sm")
          )
        ),
        shiny::uiOutput(ns("dataset_line"))
      )
    ),
    # Step 2: Map columns to roles, with the structural checks beside it.
    bslib::layout_columns(
      class = "mp-data-row mp-side-grid mp-setup",
      col_widths = c(7, 5),
      bslib::card(
        class = "mp-data-card", fill = FALSE,
        bslib::card_header(shiny::div(class = "mp-card-header-row",
          shiny::span(shiny::span(class = "mp-step-no", "2"), "Map columns"),
          shiny::div(class = "mp-card-tools",
            bslib::popover(
              shiny::actionButton(ns("guide"), "Column guide", icon = shiny::icon("circle-info"),
                class = "btn btn-outline-secondary btn-sm"),
              shiny::uiOutput(ns("column_guide")), title = "Expected columns", placement = "left"),
            shiny::downloadButton(ns("template"), "Template", class = "btn btn-outline-secondary btn-sm")
          ))),
        if (is.null(fixed_structure)) shiny::selectInput(ns("structure"), "Data structure",
          structure_choices, width = "100%"),
        shiny::uiOutput(ns("mapping_fields"))
      ),
      bslib::card(
        class = "mp-data-card", fill = FALSE,
        bslib::card_header(step("3", "Check", bslib::popover(
          shiny::span(class = "mp-help-icon", shiny::icon("circle-info")),
          "Structural facts about the imported data and the current mapping: counts, detected types, missing values and values a role cannot hold. The analysis engine makes the statistical checks when you run.",
          title = "What Check shows"))),
        shiny::uiOutput(ns("inspect"))
      )
    ),
    # The data themselves, last: a scrolling preview that highlights mapped columns.
    bslib::card(
      class = "mp-data-card mp-preview-card mp-result-card", fill = FALSE,
      bslib::card_header(shiny::div(class = "mp-card-header-row",
        shiny::span("Data"), shiny::uiOutput(ns("preview_caption"), inline = TRUE))),
      shiny::uiOutput(ns("preview"))
    )
  )
}

#' @keywords internal
#' @noRd
.mp_data_server <- function(id, structures, examples = NULL, fixed_structure = NULL,
                            symbol = "my_data", row_noun = "rows", host_data = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    structure_by_id <- stats::setNames(structures, vapply(structures, `[[`, character(1), "id"))

    raw <- shiny::reactiveVal(NULL)       # list(data, name, source, code)
    mapping <- shiny::reactiveVal(list())
    load_error <- shiny::reactiveVal(NULL)

    structure <- shiny::reactive({
      sid <- fixed_structure %||% input$structure %||% names(structure_by_id)[[1L]]
      structure_by_id[[sid]]
    })

    set_raw <- function(value, defaults = list()) {
      raw(value)
      load_error(NULL)
      mapping(.mp_reconcile_mapping(defaults, structure(), names(value$data)))
    }

    # ---- Import -------------------------------------------------------------
    shiny::observeEvent(list(input$source, input$example), {
      if (!identical(input$source, "example") || is.null(input$example)) return()
      loaded <- .mp_load_example(input$example, symbol = symbol)
      if (!identical(loaded$spec$structure, structure()$id) && is.null(fixed_structure)) {
        shiny::updateSelectInput(session, "structure", selected = loaded$spec$structure)
        # The mapping is applied once the structure input has caught up.
        pending_example(loaded)
        return()
      }
      set_raw(list(data = loaded$data, name = loaded$spec$dataset, source = "example",
        code = loaded$code), loaded$spec$mapping)
    }, ignoreInit = FALSE)

    # Data from the host application: the data frame it passed to
    # metapropul_app(data = ). The code names the host's object.
    shiny::observeEvent(input$source, {
      if (!identical(input$source, "host") || is.null(host_data)) return()
      set_raw(list(data = host_data$data, name = host_data$name, source = "host",
        code = sprintf("%s <- %s  # data frame supplied by the host application", symbol, host_data$name)))
    }, ignoreInit = FALSE)

    pending_example <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$structure, {
      loaded <- pending_example()
      if (is.null(loaded) || !identical(input$structure, loaded$spec$structure)) return()
      pending_example(NULL)
      set_raw(list(data = loaded$data, name = loaded$spec$dataset, source = "example",
        code = loaded$code), loaded$spec$mapping)
    })

    shiny::observeEvent(list(input$upload, input$header, input$separator), {
      shiny::req(identical(input$source, "upload"), input$upload)
      file <- input$upload
      result <- tryCatch(
        .mp_read_data(file$datapath, file$name, header = isTRUE(input$header),
          separator = input$separator %||% ","),
        error = function(e) e)
      if (inherits(result, "error")) {
        raw(NULL)
        load_error(paste("Could not read the uploaded file:", conditionMessage(result)))
        return()
      }
      set_raw(list(data = result, name = file$name, source = "upload",
        code = .mp_code_import("upload", file_name = file$name, header = isTRUE(input$header),
          separator = input$separator %||% ",", symbol = symbol)))
    })

    environment_frames <- function() {
      names(Filter(function(name) is.data.frame(get(name, envir = globalenv())),
        ls(envir = globalenv())))
    }
    shiny::observeEvent(list(input$source, input$refresh_environment), {
      if (!identical(input$source, "environment")) return()
      frames <- environment_frames()
      shiny::updateSelectInput(session, "environment",
        choices = c("Choose a data frame" = "", frames))
    })
    shiny::observeEvent(input$environment, {
      shiny::req(identical(input$source, "environment"), nzchar(input$environment))
      dat <- as.data.frame(get(input$environment, envir = globalenv()), stringsAsFactors = FALSE)
      set_raw(list(data = dat, name = input$environment, source = "environment",
        code = .mp_code_import("environment", dataset = input$environment, symbol = symbol)))
    })

    # Switching to upload or environment clears example data so that an old
    # dataset can never be analysed under a new source label.
    shiny::observeEvent(input$source, {
      current <- raw()
      if (!is.null(current) && !identical(current$source, input$source)) {
        raw(NULL); mapping(list()); load_error(NULL)
      }
    }, ignoreInit = TRUE)

    output$dataset_line <- shiny::renderUI({
      error <- load_error()
      if (!is.null(error)) return(shiny::div(class = "mp-error", error))
      current <- raw()
      if (is.null(current)) return(shiny::div(class = "mp-ready", shiny::span(class = "mp-ready-text",
        shiny::span(class = "mp-dot"), "No data loaded")))
      shiny::div(class = "mp-ready is-ready", shiny::span(class = "mp-ready-text",
        shiny::span(class = "mp-dot"),
        sprintf("%s \u00b7 %d %s \u00b7 %d columns", current$name, nrow(current$data), row_noun, ncol(current$data))))
    })

    # ---- Map ----------------------------------------------------------------
    # Changing the structure keeps mappings whose role still exists.
    shiny::observeEvent(input$structure, {
      current <- raw()
      if (is.null(current)) return()
      mapping(.mp_reconcile_mapping(mapping(), structure(), names(current$data)))
    })

    role_select <- function(role, columns, selected) {
      optional <- !isTRUE(role$required)
      values <- if (optional) c("None" = "", columns) else c("Choose variable" = "", columns)
      shiny::div(class = paste("mp-role", if (optional) "mp-role-optional" else "mp-role-required"),
        shiny::tags$label(`for` = ns(role$id), class = "mp-role-label", role$label,
          if (!is.null(role$note)) bslib::popover(
            shiny::span(class = "mp-help-icon", shiny::icon("circle-info")),
            role$note, title = role$label)),
        shiny::selectInput(ns(role$id), NULL, values, selected = selected %||% "", width = "100%")
      )
    }

    output$mapping_fields <- shiny::renderUI({
      current <- raw()
      s <- structure()
      if (is.null(current)) {
        return(shiny::div(class = "mp-empty",
          shiny::div(class = "mp-empty-title", "Load data to map its columns"),
          shiny::div(s$note)))
      }
      columns <- names(current$data)
      m <- shiny::isolate(mapping())
      required <- .mp_roles(s, TRUE)
      optional <- .mp_roles(s, FALSE)
      shiny::tagList(
        shiny::div(class = "mp-role-group",
          shiny::div(class = "mp-role-group-title", "Required"),
          shiny::div(class = "mp-role-grid",
            lapply(required, function(role) role_select(role, columns, m[[role$id]])))),
        if (length(optional)) shiny::div(class = "mp-role-group mp-role-group-optional",
          shiny::div(class = "mp-role-group-title", "Optional"),
          shiny::div(class = "mp-role-grid",
            lapply(optional, function(role) role_select(role, columns, m[[role$id]]))))
      )
    })

    # Any role input change updates the mapping. Mapping configures the next
    # analysis only; it never touches an existing run record.
    # This observer reacts to the role inputs only (raw and structure are
    # isolated), so a freshly loaded dataset's default mapping is never
    # overwritten by stale input values before the new controls have bound.
    all_role_ids <- unique(unlist(lapply(structures, .mp_ns_ids)))
    shiny::observe({
      # Read every role id that any structure can use so that controls created
      # after a structure change are dependencies too.
      values <- stats::setNames(lapply(all_role_ids, function(id) input[[id]]), all_role_ids)
      s <- shiny::isolate(structure())
      current <- shiny::isolate(raw())
      if (is.null(current) || all(vapply(values, is.null, logical(1)))) return()
      new <- .mp_reconcile_mapping(values, s, names(current$data))
      old <- shiny::isolate(mapping())
      if (!identical(new, old)) mapping(new)
    })

    output$column_guide <- shiny::renderUI({
      s <- structure()
      required <- .mp_roles(s, TRUE); optional <- .mp_roles(s, FALSE)
      shiny::tagList(
        shiny::p(shiny::strong("Required: "), paste(vapply(required, `[[`, character(1), "id"), collapse = ", ")),
        if (length(optional)) shiny::p(shiny::strong("Optional: "), paste(vapply(optional, `[[`, character(1), "id"), collapse = ", ")),
        shiny::p(s$note),
        shiny::p(class = "mp-note", "Column names in your file may differ: upload it, then map each role. Keep one study or comparison per row. The template provides the expected layout.")
      )
    })

    output$template <- shiny::downloadHandler(
      filename = function() {
        s <- structure()
        if (identical(s$type, "Umbrella")) switch(s$dataset,
          reviews = "metapropul-umbrella-review-results.csv",
          overlap = "metapropul-review-study-overlap.csv",
          primary = "metapropul-primary-study-diagnostics.csv")
        else paste0("metapropul-", tolower(gsub(" ", "-", s$type)), "-template.csv")
      },
      content = function(file) utils::write.csv(.mp_template(structure()), file, row.names = FALSE, na = "")
    )

    # ---- Prepared data and the data run record --------------------------------
    prepared <- shiny::reactive({
      current <- raw()
      shiny::req(current)
      .mp_prepare_data(current$data, mapping(), symbol = symbol)
    })

    record <- shiny::reactive({
      current <- raw()
      if (is.null(current)) return(NULL)
      p <- prepared()
      .mp_run_record(symbol, "data", "import", list(), value = p$data,
        data_ref = symbol, code = paste(c(current$code, p$code), collapse = "\n"))
    })

    inspection <- shiny::reactive({
      current <- raw()
      if (is.null(current)) return(NULL)
      .mp_inspect(prepared()$data, mapping(), structure())
    })

    # ---- Inspect --------------------------------------------------------------
    output$inspect <- shiny::renderUI({
      insp <- inspection()
      if (is.null(insp)) return(shiny::div(class = "mp-empty",
        shiny::div(class = "mp-empty-title", "Nothing to inspect yet"),
        shiny::div("Row and column counts, mapped column types, missing values and duplicate labels appear here.")))
      tbl <- insp$table
      fmt <- function(x) ifelse(is.na(x), "\u2014", as.character(x))
      rows <- lapply(seq_len(nrow(tbl)), function(i) shiny::tags$tr(
        class = if (tbl$required[i]) "mp-inspect-required" else "mp-inspect-optional",
        shiny::tags$td(tbl$role[i], if (!tbl$required[i]) shiny::span(class = "mp-note", " (optional)")),
        shiny::tags$td(if (is.na(tbl$column[i])) shiny::span(class = "mp-unmapped",
          if (tbl$required[i]) "unmapped" else "\u2014") else shiny::code(tbl$column[i])),
        shiny::tags$td(fmt(tbl$type[i])),
        shiny::tags$td(class = if (isTRUE(tbl$missing[i] > 0)) "mp-flag" else NULL, fmt(tbl$missing[i])),
        shiny::tags$td(class = if (isTRUE(tbl$incompatible[i] > 0)) "mp-flag" else NULL, fmt(tbl$incompatible[i]))
      ))
      status <- if (length(insp$unmapped)) shiny::div(class = "mp-ready",
        shiny::span(class = "mp-ready-text", shiny::span(class = "mp-dot"),
          paste0("Choose a column for: ", paste(insp$unmapped, collapse = ", "), ".")))
      else shiny::div(class = "mp-ready is-ready",
        shiny::span(class = "mp-ready-text", shiny::span(class = "mp-dot"),
          "All required roles are mapped."))
      shiny::tagList(
        status,
        shiny::tags$table(class = "mp-inspect-table",
          shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Role"), shiny::tags$th("Column"),
            shiny::tags$th("Type"), shiny::tags$th("Missing"), shiny::tags$th("Mismatch",
              bslib::popover(shiny::span(class = "mp-help-icon", shiny::icon("circle-info")),
                "Values the role cannot hold by definition: non-numeric text in a numeric role, negative or fractional counts, non-positive standard errors, correlations outside (-1, 1). Counted, not judged.",
                title = "Mismatched values")))),
          shiny::tags$tbody(rows)),
        if (length(insp$checks)) shiny::div(class = "mp-warning",
          lapply(insp$checks, function(x) shiny::div(x))),
        if (insp$duplicates == 0L && nzchar(mapping()[["study"]] %||% mapping()[["primary_study"]] %||% ""))
          shiny::p(class = "mp-note", "Study labels are unique.")
      )
    })

    # ---- Preview --------------------------------------------------------------
    output$preview_caption <- shiny::renderUI({
      current <- raw()
      if (is.null(current)) return(NULL)
      n <- nrow(current$data)
      shiny::span(class = "mp-note", if (n > 500L) sprintf("First 500 of %d %s", n, row_noun)
        else sprintf("%d %s", n, row_noun))
    })

    output$preview <- shiny::renderUI({
      current <- raw()
      if (is.null(current)) return(shiny::div(class = "mp-empty",
        shiny::div(class = "mp-empty-title", "No data loaded"),
        shiny::div("The imported dataset is shown here with mapped roles marked in the column headers.")))
      dat <- prepared()$data
      m <- mapping()
      s <- structure()
      role_of <- character()
      for (role in s$roles) {
        column <- m[[role$id]]
        if (!is.null(column) && nzchar(column)) role_of[column] <- role$label
      }
      shown <- utils::head(dat, 500L)
      header <- shiny::tags$tr(lapply(names(shown), function(column) {
        mapped <- column %in% names(role_of)
        shiny::tags$th(class = if (mapped) "mp-col-mapped" else NULL, title = column,
          shiny::div(class = "mp-col-name", column),
          if (mapped) shiny::div(class = "mp-col-role", role_of[[column]]))
      }))
      body <- lapply(seq_len(nrow(shown)), function(i) shiny::tags$tr(
        lapply(names(shown), function(column) {
          value <- shown[[column]][i]
          text <- if (is.na(value)) "" else format(value)
          shiny::tags$td(class = if (column %in% names(role_of)) "mp-col-mapped" else NULL,
            title = text, text)
        })))
      shiny::div(class = "mp-preview",
        shiny::tags$table(class = "mp-preview-table", shiny::tags$thead(header), shiny::tags$tbody(body)))
    })

    args <- shiny::reactive(.mp_mapping_args(mapping(), structure()))
    ready <- shiny::reactive({ insp <- inspection(); !is.null(insp) && isTRUE(insp$ready) })
    dataset <- shiny::reactive({
      current <- raw()
      if (is.null(current)) NULL else
        list(name = current$name, rows = nrow(current$data), columns = ncol(current$data))
    })

    list(record = record, mapping = mapping, structure = structure,
      inspection = inspection, args = args, ready = ready, dataset = dataset)
  })
}
