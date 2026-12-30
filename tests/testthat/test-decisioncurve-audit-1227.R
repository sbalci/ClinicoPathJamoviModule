test_that("model aliases cannot disguise repeated prediction columns", {
  withr::local_seed(1227)
  d <- data.frame(y = factor(rep(c("P", "N"), 40)), p = runif(80), q = runif(80))
  fit <- function(models, aliases) {
    do.call(decisioncurve, list(data = d, outcome = "y", outcomePositive = "P",
      decisionRuleVar = NULL, decisionRulePositive = NULL, models = models, modelNames = aliases,
      compareModels = TRUE, multiModelComparison = TRUE, bootReps = 100))
  }
  r <- fit(c("p", "q"), "A,B")
  ordinary <- r$comparisonTable$asDF
  enhanced <- r$modelComparisonEnhanced$asDF
  expect_equal(nrow(ordinary), 1L)
  expect_equal(nrow(enhanced), 1L)
  expect_equal(ordinary$p_value_adj, ordinary$p_value)
  expect_true(is.finite(enhanced$p_value))
  vars <- r$analysis$options$option("models")
  aliases <- r$analysis$options$option("modelNames")
  vars$value <- c("p", "p", "q")
  aliases$value <- "A,B,C"
  expect_error(r$analysis$run(), "Select each prediction variable only once")
  # A refused selection leaves the last valid results in place; nothing is computed from it.
  expect_equal(r$comparisonTable$asDF, ordinary)
  expect_equal(r$modelComparisonEnhanced$asDF, enhanced)
  vars$value <- c("p", "q")
  aliases$value <- "A,B"
  r$analysis$run()
  expect_equal(r$comparisonTable$asDF, ordinary)
  expect_equal(r$modelComparisonEnhanced$asDF, enhanced)
  expect_error(fit(c("p", "p", "q"), "A,B,C"), "Select each prediction variable only once")
  expect_error(fit(c("p", "p"), ""), "Select each prediction variable only once")
  expect_error(fit(c("p", "q"), "A,A"), "Duplicate Model Names")
})
