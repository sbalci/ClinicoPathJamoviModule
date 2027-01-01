test_that("oddsratio explains unavailable log-method likelihood-ratio intervals", {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  oddsratio <- getExportedValue(package, "oddsratio")

  # TP/FP/FN/TN = 20/5/0/15. LR+ has a finite log interval even though
  # sensitivity is 100%; the LR- of zero has no log interval.
  data <- data.frame(
    outcome = factor(rep(c("Case", "Control", "Control"), c(20L, 5L, 15L))),
    test = factor(rep(c("Positive", "Negative"), c(25L, 15L)))
  )
  run <- function(positive_test, negative_test) oddsratio(
    data = data, outcome = "outcome", explanatory = "test", outcomeLevel = "Case",
    outcomeNegativeLevel = "Control", diagnosticPredictor = "test", showNomogram = TRUE,
    predictorLevel = positive_test, predictorNegativeLevel = negative_test,
    usePenalized = TRUE
  )$diagnosticTable
  estimable <- function(table, key) {
    row <- as.numeric(unlist(lapply(c("est", "lower", "upper"), function(col)
      table$getCell(rowKey = key, col = col)$value)))
    expect_equal(round(row, 2), c(4, 1.87, 8.55))
  }
  no_interval <- function(table, key) {
    expect_equal(table$getCell(rowKey = key, col = "est")$value, 0)
    for (col in c("lower", "upper")) expect_identical(table$getCell(rowKey = key, col = col)$value, "")
    expect_match(.footnotes(table), "95% CI not estimable", fixed = TRUE)
  }

  result <- run("Positive", "Negative")
  estimable(result, "positive_lr")
  no_interval(result, "negative_lr")

  reversed <- run("Negative", "Positive")
  no_interval(reversed, "positive_lr")
  estimable(reversed, "negative_lr")
})
