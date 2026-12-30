# Synthetic, shared by the umbrella and standalone module.
predictor_inputs <- function() {
  withr::local_seed(2712)
  n <- 180
  y <- rep(c(0, 1), n / 2)
  d <- data.frame(y = factor(ifelse(y == 1, "P", "N")), x = rnorm(n) + y,
                  z = rnorm(n) + 0.8 * y, site = factor(rep(letters[1:3], each = n / 3)))
  d$twin <- d$x + rnorm(n, sd = 0.005)
  d
}

predictor_notices <- function(r) {
  lines <- unlist(lapply(r$items, function(x) {
    if (inherits(x, "Notice")) utils::capture.output(print(x))
  }))
  gsub("[[:space:]]+", " ", paste(lines, collapse = " "))
}

test_that("psychopdaROC rejects repeated tests before pooled and subgroup comparisons", {
  fit <- function(vars, group = NULL) {
    suppressMessages(do.call(psychopdaROC, list(data = predictor_inputs(), dependentVars = vars,
      classVar = "y", positiveClass = "P", negativeClass = "N", subGroup = group,
      delongTest = TRUE, plotROC = TRUE, run = TRUE)))
  }
  expect_error(fit(c("x", "x", "z")), "Select each test variable only once")
  r <- fit(c("x", "z"), "site")
  pairs <- r$delongComparisonTable$asDF
  expect_equal(nrow(pairs), 3L)
  expect_equal(pairs$p_holm, pairs$p)
  summary <- r$aucSummaryTable$asDF
  expect_true(length(r$plotROC$items) > 0L)
  option <- r$analysis$options$option("dependentVars")
  option$value <- c("x", "z", "x")
  expect_error(suppressMessages(r$analysis$run()), "Select each test variable only once")
  # A refused selection leaves the last valid results in place; nothing is computed from it.
  expect_equal(r$delongComparisonTable$asDF, pairs)
  expect_equal(r$aucSummaryTable$asDF, summary)
  expect_length(r$plotROC$items, 6L)
  option$value <- c("x", "z")
  suppressMessages(r$analysis$run())
  expect_equal(r$delongComparisonTable$asDF, pairs)
  expect_length(r$plotROC$items, 6L)
})

test_that("lassologistic refuses duplicate names and clears predictions on a failed refit", {
  skip_if_not_installed("glmnet")
  fit <- function(vars, penalty) {
    do.call(lassologistic, list(data = predictor_inputs(), outcome = "y", outcomeLevel = "P",
                                explanatory = vars, penalty = penalty))
  }
  msg <- "Select each explanatory variable only once"
  expect_error(fit(c("x", "x"), "lasso"), msg)
  expect_error(fit(c("z", "x", "z"), "elasticnet"), msg)
  r <- fit(c("x", "z"), "ridge")
  predictions <- function() r$predictions$.__enclos_env__$private$.values[[1]]
  scores <- predictions()
  expect_true(all(is.finite(scores)))
  expect_length(scores, 180L)
  coefficients <- r$coefficients$asDF
  curve <- r$cv_plot$state
  option <- r$analysis$options$option("explanatory")
  option$value <- c("x", "x", "z")
  expect_error(r$analysis$run(), msg)
  expect_true(all(is.na(predictions())))
  # The saved column is blanked because the data sheet is never greyed; the results pane is, so it stays.
  expect_equal(r$coefficients$asDF, coefficients)
  expect_identical(r$cv_plot$state, curve)
  option$value <- c("x", "z")
  r$analysis$run()
  expect_equal(predictions(), scores)

  # Distinct but highly correlated variables remain eligible.
  twin <- fit(c("x", "twin"), "ridge")
  expect_match(predictor_notices(twin), "Predictions may also change")
})

test_that("enhancedROC labels both OVR summaries and preserves the OVO warning", {
  d <- predictor_inputs()
  d$site <- factor(rep(letters[1:3], c(20, 50, 110)))
  d$x <- seq_len(nrow(d))
  fit <- function(strategy, method) {
    do.call(enhancedROC, list(data = d, predictors = "x", outcome = "site",
      positiveClass = NULL, validationNegative = NULL, direction = "lower",
      multiClassROC = TRUE, multiClassStrategy = strategy, multiClassAveraging = method))
  }
  # With lower scores positive, all A scores beat the rest. B beats C only.
  auc <- c(1, 110 / 130, 0)
  for (method in c("macro", "weighted")) {
    tab <- fit("ovr", method)$results$multiClassAverage$asDF
    expect_equal(tab$averaging_method, "x: One-vs-rest averages")
    expect_equal(tab$macro_auc, mean(auc))
    expect_equal(tab$weighted_auc, stats::weighted.mean(auc, c(20, 50, 110)))
  }
  ovo <- fit("ovo", "weighted")
  expect_true(is.na(ovo$results$multiClassAverage$asDF$weighted_auc))
  expect_match(predictor_notices(ovo), "unweighted average over class PAIRS")
})
