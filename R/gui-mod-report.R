# Shiny module for the Report stage (M6).
#
# Report reads the frozen run records of one mode and offers: the session
# script (download .R, copy), a Quarto document that re-runs the session with
# rendered results (download .qmd), an inventory of the records with their
# status, and the software versions. Nothing is computed here; a stale or
# failed record is listed but never scripted.

#' @keywords internal
#' @noRd
.mp_report_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "mp-results",
    shiny::uiOutput(ns("headline")),
    bslib::layout_columns(
      class = "mp-side-grid",
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(shiny::div(class = "mp-card-header-row",
          shiny::span("Session script", bslib::popover(
            shiny::span(class = "mp-help-icon", shiny::icon("circle-info")),
            "Every current result of this mode, as the R code that reproduces it, in the order it must run. Results marked stale (an upstream analysis was re-run) or failed are left out until they are run again.",
            title = "What this is")),
          shiny::div(class = "mp-card-tools",
            shiny::downloadButton(ns("download_script"), "Download .R", class = "btn btn-outline-secondary btn-sm"),
            shiny::downloadButton(ns("download_qmd"), "Download Quarto report", class = "btn btn-outline-secondary btn-sm"),
            bslib::popover(shiny::downloadButton(ns("download_bundle"), "Download all figures and tables", class = "btn btn-primary btn-sm"),
              "One zip file: every current figure as PDF and PNG (300 dpi), every table as Word and CSV, numbered in the order of the script, with the script and the Quarto document. Made by running the script, so it is exactly what the code reproduces.",
              title = "Figure and table bundle", placement = "bottom")))),
        shiny::uiOutput(ns("script_panel"))
      ),
      shiny::tagList(
        bslib::card(
          bslib::card_header("Results in this session"),
          shiny::tableOutput(ns("inventory")),
          shiny::p(class = "mp-note",
            "Exports for each figure and table are on the result cards of the stage that produced them.")
        ),
        bslib::card(
          bslib::card_header("Software"),
          shiny::tableOutput(ns("versions")),
          shiny::p(class = "mp-note",
            "The versions are written into the script and the Quarto document so the analysis can be reproduced later.")
        )
      )
    )
  )
}

#' @keywords internal
#' @noRd
.mp_report_server <- function(id, mode, records, import_code = function() NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    mode_label <- if (identical(mode, "meta")) "meta-analysis" else "umbrella review"

    live <- shiny::reactive(.mp_records_with_after(records$list, records$after))
    script <- shiny::reactive(.mp_report_script(live(), mode = mode, import_code = import_code()))
    qmd <- shiny::reactive(.mp_report_qmd(live(), mode = mode, import_code = import_code()))
    inventory <- shiny::reactive(.mp_report_inventory(live(), mode = mode))

    output$headline <- shiny::renderUI({
      inv <- inventory()
      n_current <- sum(inv$Status == "current")
      n_stale <- sum(startsWith(inv$Status, "stale"))
      shiny::div(class = "mp-ready",
        shiny::span(class = paste("mp-dot", if (n_current) "fitted" else "stale")),
        if (!nrow(inv)) sprintf("Nothing to report yet: run the %s first.", mode_label) else
          sprintf("%d current result%s%s. The script reproduces the current results.",
            n_current, if (n_current == 1L) "" else "s",
            if (n_stale) sprintf(", %d stale (re-run to include)", n_stale) else ""))
    })

    output$script_panel <- shiny::renderUI(.mp_code_panel(ns("script_text"), script()))

    output$inventory <- shiny::renderTable({
      inv <- inventory()
      if (!nrow(inv)) data.frame(Note = "No results yet.") else inv
    }, striped = TRUE, spacing = "xs", width = "100%")

    output$versions <- shiny::renderTable(.mp_report_versions(), striped = TRUE, spacing = "xs", width = "100%")

    output$download_script <- shiny::downloadHandler(
      filename = function() sprintf("metapropul-%s-%s.R", gsub(" ", "-", mode_label), Sys.Date()),
      content = function(file) writeLines(script(), file, useBytes = TRUE)
    )
    output$download_qmd <- shiny::downloadHandler(
      filename = function() sprintf("metapropul-%s-%s.qmd", gsub(" ", "-", mode_label), Sys.Date()),
      content = function(file) writeLines(qmd(), file, useBytes = TRUE)
    )
    output$download_bundle <- shiny::downloadHandler(
      filename = function() sprintf("metapropul-%s-%s.zip", gsub(" ", "-", mode_label), Sys.Date()),
      content = function(file) {
        dir <- file.path(tempdir(), paste0("metapropul-bundle-", format(Sys.time(), "%H%M%S")))
        on.exit(unlink(dir, recursive = TRUE), add = TRUE)
        shiny::withProgress(message = "Writing figures and tables\u2026", value = 0.3, {
          .mp_report_bundle(live(), mode = mode, dir = dir, import_code = import_code())
          shiny::setProgress(0.9)
          .mp_pack_bundle(dir, file)
        })
      }
    )

    list(script = script, qmd = qmd, inventory = inventory)
  })
}
