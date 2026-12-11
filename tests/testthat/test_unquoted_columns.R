# Column arguments work unquoted (tpos) and as strings ("tpos"), with the
# same result, in every function that takes column names.

dat <- metapropul::dat_bcg
dat$ncon <- dat$cpos + dat$cneg

test_that("model functions accept unquoted column names and give identical results", {
  q <- meta_ratio(dat, "tpos", "npos", "cpos", "ncon", studylab = "author", subgroup = "alloc",
    duplicate_action = "make_unique")
  u <- meta_ratio(dat, tpos, npos, cpos, ncon, studylab = author, subgroup = alloc,
    duplicate_action = "make_unique")
  expect_identical(u$meta$TE, q$meta$TE); expect_identical(u$table$Study, q$table$Study)
  expect_identical(u$meta.subgroup.summary, q$meta.subgroup.summary)
  expect_identical(meta_prop(dat, tpos, npos, studylab = author, duplicate_action = "make_unique")$meta$TE,
    meta_prop(dat, "tpos", "npos", studylab = "author", duplicate_action = "make_unique")$meta$TE)
  nor <- metapropul::dat_normand1999
  expect_identical(meta_mean(nor, m1i, sd1i, n1i, m2i, sd2i, n2i, studylab = source)$meta$TE,
    meta_mean(nor, "m1i", "sd1i", "n1i", "m2i", "sd2i", "n2i", studylab = "source")$meta$TE)
  pag <- as.data.frame(metapropul::Pagliaro1992); pag$study <- paste(pag$id, pag$treat.exp)
  expect_identical(meta_generic(pag, effect = logOR, se = selogOR, studylab = study)$meta$TE,
    meta_generic(pag, effect = "logOR", se = "selogOR", studylab = "study")$meta$TE)
  cors <- data.frame(study = paste("C", 1:5), r = c(.3, .4, .2, .25, .35), n = c(100, 90, 200, 150, 80))
  expect_identical(meta_cor(cors, cor = r, n = n, studylab = study)$meta$TE,
    meta_cor(cors, cor = "r", n = "n", studylab = "study")$meta$TE)
  lc <- metapropul::lungcancer
  expect_identical(meta_rate(lc, event = d.smokers, time = py.smokers, studylab = study)$meta$TE,
    meta_rate(lc, event = "d.smokers", time = "py.smokers", studylab = "study")$meta$TE)
  fit <- meta_ratio(dat, tpos, npos, cpos, ncon, studylab = author, duplicate_action = "make_unique")
  expect_identical(suppressWarnings(meta_reg(fit, dat, ~ ablat, studylab = author))$table$Estimate,
    suppressWarnings(meta_reg(fit, dat, ~ ablat, studylab = "author"))$table$Estimate)
})

test_that("a variable holding a column name still works, and a bare unknown name is explained", {
  col <- "tpos"
  expect_identical(meta_prop(dat, col, npos, studylab = "author", duplicate_action = "make_unique")$meta$k, 13L)
  expect_error(meta_prop(dat, tpos, nonexistent_column, studylab = author), "neither a column of the data nor an object")
  f <- function(d, column) meta_prop(d, column, "npos", studylab = "author", duplicate_action = "make_unique")
  expect_identical(f(dat, "tpos")$meta$k, 13L)   # a wrapper passing a string through its own argument
})

test_that("risk-of-bias and umbrella functions accept unquoted column names", {
  rob <- data.frame(trial = c("A", "B", "C"), d1 = c("Low", "High", "Low"),
    d2 = c("Low", "Low", "High"), overall = c("Low", "High", "High"))
  expect_identical(validate_rob(rob, studylab = trial, domains = c("d1", "d2", "overall"))$frequencies,
    validate_rob(rob, studylab = "trial", domains = c("d1", "d2", "overall"))$frequencies)
  expect_s3_class(plot_rob(rob, studylab = trial, domains = c("d1", "d2", "overall")), "ggplot")
  umb_q <- umbrella_review(metapropul::umbrella_reviews, "outcome", "review", "effect", "lower", "upper",
    studies = "studies", i2 = "i2", p_value = "p_value")
  umb_u <- umbrella_review(metapropul::umbrella_reviews, outcome, review, effect, lower, upper,
    studies = studies, i2 = i2, p_value = p_value)
  expect_identical(umb_u$results, umb_q$results)
  ov_q <- study_overlap(metapropul::umbrella_overlap, review = "review", study = "primary_study", outcome = "outcome")
  ov_u <- study_overlap(metapropul::umbrella_overlap, review = review, study = primary_study, outcome = outcome)
  expect_identical(ov_u$overall, ov_q$overall)
})
