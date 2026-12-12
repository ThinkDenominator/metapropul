# Slow on CRAN (plots, gt tables and the reference cross-checks). To keep
# R CMD check on CRAN within its 10-minute limit this file is skipped there;
# it runs locally and on GitHub Actions.
testthat::skip_on_cran()

# meta 9.0-0 prints a "Details of meta-analysis methods" block under every
# forest plot by default; metapropul's forest plots leave it out unless the
# user asks for it with details = TRUE. Under meta 8.x the default was
# already FALSE, so these expectations hold on both versions.

# The text drawn on the page: draw into an uncompressed PDF without kerning,
# where R writes every text string verbatim, and read the file back.
drawn_text <- function(draw) {
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file), add = TRUE)
  grDevices::pdf(file, width = 11, height = 9, compress = FALSE, useKerning = FALSE)
  ok <- FALSE
  on.exit(if (!ok) grDevices::dev.off(), add = TRUE)
  suppressMessages(suppressWarnings(draw()))
  grDevices::dev.off()
  ok <- TRUE
  paste(readLines(file, warn = FALSE, encoding = "latin1"), collapse = "\n")
}
has_details <- function(text) grepl("Details of meta-analysis methods", text, fixed = TRUE, useBytes = TRUE)
meta_supports_details <- function() {
  "details" %in% names(formals(utils::getS3method("forest", "meta", envir = asNamespace("meta"))))
}

test_that("forest plots leave out meta's methods block by default and show it on request", {
  skip_if_not(meta_supports_details(), "this meta version has no 'details' argument")
  withr::local_options(metapropul.quiet = TRUE)
  dat <- dat_bcg
  dat$ncon <- dat$cpos + dat$cneg
  fit <- meta_prop(dat, tpos, npos, studylab = author, duplicate_action = "make_unique")
  ratio <- meta_ratio(dat, tpos, npos, cpos, ncon, studylab = author, duplicate_action = "make_unique")
  sub <- meta_prop(dat, tpos, npos, studylab = author, subgroup = alloc, duplicate_action = "make_unique")
  rob <- appraisal_template(fit)
  rob[-1] <- "Low"

  calls <- list(
    `forest_meta (proportion)` = function(...) forest_meta(fit, ...),
    `forest_meta (ratio)` = function(...) forest_meta(ratio, ...),
    `forest_meta (subgroup)` = function(...) forest_meta(sub, ...),
    `forest_meta (risk of bias)` = function(...) forest_meta(fit, rob = rob[, 1:4], ...),
    `forest_influence` = function(...) forest_influence(fit, ...),
    `forest_cumulative` = function(...) forest_cumulative(fit, ...)
  )
  for (name in names(calls)) {
    # No "ignored argument" warning from meta for the details default.
    msgs <- character()
    drawn_text(function() withCallingHandlers(calls[[name]](), warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning") }))
    expect_false(any(grepl("ignored|details", msgs)), label = paste(name, "warns about details"))
    default <- drawn_text(function() calls[[name]]())
    # The plot itself is there (a study label), so an absent block means absent.
    expect_true(grepl("Aronson", default, fixed = TRUE, useBytes = TRUE), label = paste(name, "draws the plot"))
    expect_false(has_details(default), label = paste(name, "default"))
  }
  # On request the block is drawn (for the methods that print it).
  expect_true(has_details(drawn_text(function() forest_meta(fit, details = TRUE))),
    label = "forest_meta(details = TRUE)")
  expect_true(has_details(drawn_text(function() forest_meta(ratio, details = TRUE))),
    label = "forest_meta(ratio, details = TRUE)")
  expect_true(has_details(drawn_text(function() forest_influence(fit, details = TRUE))),
    label = "forest_influence(details = TRUE)")
})

test_that("the details default is set only where meta's forest method has the argument", {
  fit <- suppressWarnings(meta_prop(dat_bcg, tpos, npos, studylab = author, duplicate_action = "make_unique"))
  expect_identical(.forest_has_details(fit$meta), meta_supports_details())
  expect_false(.forest_has_details(structure(list(), class = "not_a_meta_object")))
})
