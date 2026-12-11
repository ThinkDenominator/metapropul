# Back-transform proportions depending on method
.harmonic_n <- function(n) {
  n <- n[is.finite(n) & n > 0]
  if (!length(n)) return(NA_real_)
  length(n) / sum(1 / n)
}

.leave_one_out_harmonic_n <- function(n, study_labels, omitted_labels) {
  vapply(omitted_labels, function(label) {
    omitted <- sub("^Omitting ", "", label)
    .harmonic_n(n[study_labels != omitted])
  }, numeric(1))
}

.backtransform_prop <- function(x, sm, n = NULL) {
  if (sm == "PLOGIT") {
    stats::plogis(x)
  } else if (sm == "PFT") {
    if (is.null(n) || any(!is.finite(n)) || any(n <= 0)) {
      stop("A positive finite sample size is required to back-transform PFT values.",
        call. = FALSE)
    }
    return(meta::backtransf(x, sm = "PFT", n = n))
  } else {
    stop("Unsupported summary measure for proportions.", call. = FALSE)
  }
}

# Format I2 safely (auto-detect scale)
.format_i2 <- function(i2) {
  out <- rep(NA_real_, length(i2))
  keep <- !is.na(i2)
  out[keep & i2 <= 1] <- round(i2[keep & i2 <= 1] * 100, 1)
  out[keep & i2 > 1] <- round(i2[keep & i2 > 1], 1)
  out
}


# Display formatting shared by the tables ------------------------------------
#
# Fixed decimals so that every cell in a column reads the same way
# ("1.00", not "1"); tiny non-zero values (incidence rates per person-year)
# fall back to three significant figures so they do not print as 0.00.
#' @keywords internal
#' @noRd
# A rate denominator for headings: 100000 -> "100,000", never 1e+05.
.fmt_scale <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)

.fmt_est <- function(x, digits = 2L) {
  out <- rep(NA_character_, length(x))
  ok <- is.finite(x)
  # A value that would print as 0.0 (or -0.0) but is not zero is shown as
  # "< 0.1" at the table's precision rather than in scientific notation.
  tiny <- ok & x != 0 & abs(x) < 0.5 * 10^-digits
  out[ok & !tiny] <- formatC(x[ok & !tiny], format = "f", digits = digits)
  out[tiny] <- paste0(ifelse(x[tiny] < 0, "> -", "< "), formatC(10^-digits, format = "f", digits = digits))
  out[!ok & !is.na(x) & x == Inf] <- "Inf"
  out[!ok & !is.na(x) & x == -Inf] <- "-Inf"
  out
}

# "est [lower, upper]" with a comma separator, which stays readable when the
# limits are negative (an en dash next to a minus sign does not).
#' @keywords internal
#' @noRd
.fmt_ci <- function(est, lower, upper, digits = 2L, suffix = "") {
  ifelse(is.na(est), NA_character_,
    paste0(.fmt_est(est, digits), suffix, " [", .fmt_est(lower, digits), suffix, ", ",
      .fmt_est(upper, digits), suffix, "]"))
}
