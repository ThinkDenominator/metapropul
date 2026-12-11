#' metapropul: meta-analysis from study data to publication-ready outputs
#'
#' One function fits the model (`meta_ratio()`, `meta_prop()`, `meta_mean()`,
#' `meta_generic()`, `meta_cor()`, `meta_rate()`); the same fitted object gives
#' the forest plot, the table, subgroups, meta-regression, influence and
#' cumulative analyses, publication-bias diagnostics and risk-of-bias
#' figures. `umbrella_review()` organises reported meta-analyses without
#' pooling them, and `metapropul_app()` offers the same functions as a
#' point-and-click interface that writes the R code for you.
#'
#' @section Column names:
#' Every argument that names a column may be given unquoted or as a string:
#' `meta_prop(dat, tpos, npos, studylab = author)` and
#' `meta_prop(dat, "tpos", "npos", studylab = "author")` are the same call.
#'
#' @section Options:
#' \describe{
#'   \item{`metapropul.quiet`}{When `TRUE`, informational messages ("Forest
#'   plot displayed in Viewer", "Table saved to ...") are not printed.
#'   Warnings and errors are unaffected. Default `FALSE`.}
#' }
#'
#' @keywords internal
"_PACKAGE"
