test_that("A neutral parallel rule can combine informative and inverted tests", {
  run <- function(second) {
    cotest(test1_sens = .75, test1_spec = .75, test2_sens = second,
           test2_spec = second, prevalence = .5, indep = TRUE, fagan = TRUE)
  }
  neutral <- run(.25)
  # Both-negative probability is 3/16 in either group. Only the pooled rule
  # loses the distinction between the two discordant results.
  expect_equal(neutral$cotestResultsTable$asDF$postProb, c(.5, .9, .1, .5, .5))
  expect_true(.native_notice_has(neutral, pattern = "Test 2 is below the chance diagonal"))
  expect_true(.native_notice_has(neutral, pattern = "parallel rule"))
  expect_false(.native_notice_has(neutral, pattern = "Each test is sitting"))
  inverted <- run(.125)
  expect_true(.native_notice_has(inverted, pattern = "parallel rule"))
  expect_false(.native_notice_has(inverted, pattern = "tests as specified perform worse"))
  expect_true(run(.75)$plot1$state$drawable)
})
