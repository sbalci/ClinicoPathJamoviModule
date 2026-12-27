test_that("Sequential testing rejects invalid costs and arithmetic overflow", {
  cost <- function(first, second) {
    sequentialtests(strategy = "parallel", show_cost_analysis = TRUE,
                    test1_cost = first, test2_cost = second, population_size = 1000L)
  }
  expect_error(cost(Inf, 1), "Invalid unit cost")
  expect_error(cost(1, Inf), "Invalid unit cost")
  expect_error(cost(1e306, 1), "Total cost out of range")
  expect_error(cost(1, 1e306), "Total cost out of range")
  # Both test totals are finite, but their sum overflows.
  expect_error(cost(1e305, 1e305), "Total cost out of range")
  expect_equal(cost(2.5, 3.5)$cost_analysis_table$asDF$total_cost, c(2500, 3500, 6000))
  expect_equal(cost(0, 0)$cost_analysis_table$asDF$total_cost, c(0, 0, 0))
})

test_that("Invalid costs stop an active cost analysis with a native error", {
  ns <- environment(sequentialtests)
  for (bad in c(Inf, 1e306)) {
    opts <- ns$sequentialtestsOptions$new(test2_cost = bad, show_cost_analysis = TRUE)
    analysis <- ns$sequentialtestsClass$new(options = opts, data = data.frame())
    analysis$init()
    suppressWarnings(analysis$run(noThrow = TRUE))
    expect_true(analysis$errored)
    expect_true(.native_notice_has(analysis, "ERROR", "cost"))
    expect_false(.native_notice_has(analysis, pattern = "Analysis Complete"))
  }
  # An inactive cost option does not affect the diagnostic probabilities.
  hidden <- sequentialtests(test2_cost = Inf, show_cost_analysis = FALSE)
  expect_equal(hidden$summary_table$asDF$combined_sens, .95 * .8)
  valid <- sequentialtests(show_cost_analysis = TRUE, test1_cost = 2.5,
                           test2_cost = 3.3, population_size = 101L, prevalence = .137)
  expect_equal(valid$cost_analysis_table$asDF$total_cost[3], 382.170365)
})
