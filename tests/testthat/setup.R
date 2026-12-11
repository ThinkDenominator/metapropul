# Test-session settings.
#
# Informational messages ("Forest plot displayed in Viewer", "Table saved
# to ...") are silenced so the test log shows only results; tests that assert
# on a message re-enable them with with_messages(). Plots drawn by tests go to
# a null PDF device, so no Rplots.pdf is left in the tests directory.
options(metapropul.quiet = TRUE)
with_messages <- function(expr) {
  old <- options(metapropul.quiet = FALSE)
  on.exit(options(old), add = TRUE)
  expr
}
grDevices::pdf(NULL)
withr::defer(try(grDevices::dev.off(), silent = TRUE), teardown_env())
