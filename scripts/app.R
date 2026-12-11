## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", eval = FALSE)
shot <- function(name, alt) {
  path <- file.path("figures", name)
  if (file.exists(path)) knitr::include_graphics(path) else
    knitr::asis_output(sprintf("<p class='text-muted'><em>Screenshot %s to follow.</em></p>", name))
}


## -----------------------------------------------------------------------------
install.packages(c("shiny", "bslib", "readxl"))   # once
metapropul::metapropul_app()


## ----eval = TRUE, echo = FALSE------------------------------------------------
# On the website only: a one-minute silent tour and more screenshots. They are
# not part of the installed package (kept small for CRAN).
if (identical(Sys.getenv("IN_PKGDOWN"), "true")) {
  assets <- file.path("..", "pkgdown", "assets")
  html <- character()
  if (file.exists(file.path(assets, "app-tour.mp4")))
    html <- c(html, '<video class="app-video" src="../app-tour.mp4" controls muted playsinline preload="metadata" poster="../app/02-analyse.png"></video>')
  extra <- c("01-data.png" = "Data: bundled examples, CSV or Excel import, column mapping and checks.",
    "04-customise.png" = "Customise: relabel, show or hide, round, reorder and recolour the forest plot; the numbers never change.",
    "06-explore.png" = "Explore: subgroups, meta-regression and influence analyses from the same fit.",
    "07-assess.png" = "Assess: small-study effects and risk of bias.",
    "09-umbrella.png" = "Umbrella review mode: reported meta-analyses, appraised without pooling.")
  for (f in names(extra)) if (file.exists(file.path(assets, "app", f)))
    html <- c(html, sprintf('<figure class="app-shot"><img src="../app/%s" alt="%s"><figcaption>%s</figcaption></figure>', f, extra[[f]], extra[[f]]))
  if (length(html)) knitr::asis_output(paste(html, collapse = "\n"))
}


## ----eval = TRUE, echo = FALSE, out.width = "100%"----------------------------
shot("app-analyse.png", "The Analyse stage")


## ----eval = TRUE, echo = FALSE, out.width = "100%"----------------------------
shot("app-forest-customise.png", "Customising the forest plot")


## ----eval = TRUE, echo = FALSE, out.width = "100%"----------------------------
shot("app-report.png", "The Report stage")

