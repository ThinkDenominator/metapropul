test_that("appraisal catalogue exposes quantitative NOS, JBI, and CASP tools", {
  tools <- list_appraisal_tools()
  expect_true(all(c("NOS_COHORT", "NOS_CASE_CONTROL", "JBI_PREVALENCE",
    "JBI_COHORT", "CASP_RCT", "CASP_SYSTEMATIC_REVIEW") %in% tools$tool))
  expect_false("MMAT" %in% tools$tool)
  expect_equal(list_appraisal_tools("CASP")$family, rep("CASP", 4))
  expect_true(all(nzchar(tools$source[tools$family %in% c("NOS", "JBI", "CASP")])))
})

test_that("appraisal templates have exact columns and validate native values", {
  nos <- appraisal_template("NOS_COHORT", c("A", "B"), studylab = "study")
  expect_equal(ncol(nos), 10L)
  nos[-1] <- lapply(nos[-1], function(x) c("Star", "No star"))
  checked <- validate_appraisal(nos, "study", "NOS_COHORT")
  expect_s3_class(checked, "appraisal_validation")
  expect_equal(checked$scores$Stars, c(9, 0))
  expect_equal(checked$scores$Maximum, c(9, 9))

  jbi <- appraisal_template("JBI_PREVALENCE", 2)
  jbi[-1] <- lapply(jbi[-1], function(x) c("Yes", "Not applicable"))
  expect_silent(validate_appraisal(jbi, "Study", "JBI_PREVALENCE"))

  casp <- appraisal_template("CASP_RCT", 2)
  casp[-1] <- lapply(casp[-1], function(x) c("Yes", "Can't tell"))
  expect_silent(validate_appraisal(casp, "Study", "CASP_RCT"))
})

test_that("appraisal summaries retain missing values and do not invent grades", {
  dat <- appraisal_template("JBI_COHORT", 2)
  dat[-1] <- lapply(dat[-1], function(x) c("Yes", "No"))
  dat$Q1[2] <- NA_character_
  checked <- suppressWarnings(validate_appraisal(dat, "Study", "JBI_COHORT"))
  summary <- summarise_appraisal(checked)
  expect_null(summary$scores)
  expect_true(any(summary$frequencies$Judgement == "Missing" &
    summary$frequencies$Studies == 1L))
  expect_match(summary$scoring, "No package-defined")
  expect_s3_class(suppressWarnings(plot_appraisal(dat, "Study", "JBI_COHORT")), "ggplot")
  expect_s3_class(suppressWarnings(plot_appraisal_summary(dat, "Study", "JBI_COHORT")), "ggplot")
})

test_that("invalid appraisal values and incomplete mappings fail clearly", {
  dat <- appraisal_template("CASP_COHORT", 1)
  dat[-1] <- "Yes"
  dat$Q2 <- "Maybe"
  expect_error(validate_appraisal(dat, "Study", "CASP_COHORT"), "Invalid ROB level")
  expect_error(appraisal_template("AMSTAR2"), "user-supplied domains")
})
