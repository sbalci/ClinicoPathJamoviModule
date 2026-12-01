test_that("oddsratio ranks the probability of the declared event without reversing it", {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  oddsratio <- getExportedValue(package, "oddsratio")

  # The logistic slope is positive, but only 9 of 20 cases rank higher
  # than the controls. The lower case median must not reverse the score.
  d <- data.frame(
    endpoint = factor(rep(c("Event", "Control"), each = 20L)),
    marker = c(rep(0, 11L), rep(10, 9L), rep(1, 20L))
  )
  fit <- stats::glm(I(endpoint == "Event") ~ marker, data = d, family = stats::binomial())
  expect_gt(unname(stats::coef(fit)["marker"]), 0)
  expect_equal(mean(outer(stats::fitted(fit)[1:20], stats::fitted(fit)[21:40], ">")), 0.45)

  for (event in levels(d$endpoint)) {
    result <- oddsratio(data = d, outcome = "endpoint", explanatory = "marker",
      outcomeLevel = event, outcomeNegativeLevel = setdiff(levels(d$endpoint), event),
      predictorLevel = NULL, predictorNegativeLevel = NULL)
    expect_match(result$text2$content, "C-statistic (in-sample) = 0.45,", fixed = TRUE)
  }
})
