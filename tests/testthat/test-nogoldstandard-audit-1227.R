ng_audit <- function(method, second = NULL, bootstrap = FALSE) {
  d <- data.frame(x = factor(rep(0:1, 20)), z = factor(rep(1:0, 20)))
  do.call(nogoldstandard, list(data = d, test1 = "x", test1Positive = "1", test2 = second,
                 test2Positive = if (!is.null(second)) "1", test3Positive = NULL,
                 test4Positive = NULL, test5Positive = NULL, method = method,
                 bootstrap = bootstrap, nboot = 100))
}

test_that("One complete test prompts for the method-specific minimum", {
  for (method in c("latent_class", "bayesian", "any_positive")) {
    r <- ng_audit(method)
    target <- if (method == "any_positive") "at least 2 tests" else "at least 3 tests"
    expect_true(.native_notice_has(r, "INFO", target))
    expect_equal(r$test_metrics$rowCount, 0)
  }
  expect_equal(ng_audit("any_positive", "z")$test_metrics$rowCount, 2)
})

test_that("Collapsed bootstrap limits do not imply identical draws", {
  r <- ng_audit("any_positive", "z", TRUE)
  ci <- r$analysis$.__enclos_env__$private$.bootCI
  for (x in list(rep(0, 100), c(rep(0, 99), 1))) {
    expect_true(all(is.na(unlist(ci(x, .05)))))
  }
  expect_equal(unname(unlist(ci(rep(0:1, 50), .05))), c(0, 1))
  expect_true(.native_notice_has(r, "WARNING", "percentile limits"))
  expect_false(.native_notice_has(r, pattern = "every bootstrap resample"))
})
