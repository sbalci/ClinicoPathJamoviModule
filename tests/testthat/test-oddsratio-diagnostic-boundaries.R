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
  )$diagnosticMetrics$content

  result <- run("Positive", "Negative")
  expect_match(result, "Positive LR: 4.00 (95% CI 1.87-8.55)", fixed = TRUE)
  expect_match(result, "Negative LR: 0.00 (95% CI not estimable)", fixed = TRUE)

  reversed <- run("Negative", "Positive")
  expect_match(reversed, "Positive LR: 0.00 (95% CI not estimable)", fixed = TRUE)
  expect_match(reversed, "Negative LR: 4.00 (95% CI 1.87-8.55)", fixed = TRUE)
})
