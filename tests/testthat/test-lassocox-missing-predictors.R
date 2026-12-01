test_that("lassocox refuses predictors missing in every outcome-eligible row", {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  lassocox <- getExportedValue(package, "lassocox")

  set.seed(61)
  d <- data.frame(time = rexp(60), status = rep(c(0L, 1L), each = 30L),
    x1 = rnorm(60), x2 = rnorm(60))
  run <- function(data) lassocox(data = data, elapsedtime = "time", outcome = "status",
    outcomeLevel = NULL, censorLevel = NULL, explanatory = c("x1", "x2", "marker"),
    showEncoding = TRUE)

  d$marker <- addNA(factor(rep(NA_character_, 60L), levels = "NA"))
  expect_error(run(d), "Predictors contain only missing values: marker", fixed = TRUE)

  # Values in rows with unknown time cannot inform the predictor's coefficient.
  d$time[1:2] <- NA_real_
  d$marker <- addNA(factor(c("A", "B", rep(NA_character_, 58L))))
  expect_error(run(d), "Predictors contain only missing values: marker", fixed = TRUE)

  # The literal string 'NA' remains a real category alongside an actual NA code.
  d$marker <- addNA(factor(rep(c("NA", "B", NA_character_), each = 20L), levels = c("NA", "B")))
  result <- run(d)
  encoding <- result$encoding$asDF
  expect_equal(encoding$reference[encoding$variable == "marker"], "NA")
  expect_equal(encoding$level[encoding$variable == "marker"], "B")
})
