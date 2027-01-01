test_that("outcomeorganizer refuses an administrative duration before time zero", {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  outcomeorganizer <- getExportedValue(package, "outcomeorganizer")
  cohort <- data.frame(status = factor(c("Death", "Alive", "Death", "Alive", "Alive", "Alive")),
    followup = c(5, 8, 7, 9, 25, 6), cutoff = c(20, 20, -2, 20, 20, 20))
  run <- function(data) outcomeorganizer(data = data, outcome = "status", outcomeLevel = "Death",
    recurrenceLevel = NULL, dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    followupTime = "followup", adminCensoring = TRUE, adminDate = "cutoff", diagnostics = TRUE)
  output <- function(item) item$.__enclos_env__$private$.values[[1L]]

  invalid <- run(cohort)
  expect_true(invalid$addAdminTime$isNotFilled())
  expect_equal(output(invalid$addOutcome), c(1, 0, 1, 0, 0, 0))
  expect_match(.native_notice_of(invalid, "STRONG_WARNING"), "cut-off durations before the time origin", fixed = TRUE)

  # A cut-off exactly at enrollment is a valid zero duration. An event exactly
  # at the cut-off is kept, whereas an event after the cut-off becomes censored.
  cohort$cutoff[c(1L, 3L)] <- c(5, 0)
  valid <- run(cohort)
  expect_equal(output(valid$addAdminTime), c(5, 8, 0, 9, 20, 6))
  expect_equal(output(valid$addOutcome), c(1, 0, 0, 0, 0, 0))
})
