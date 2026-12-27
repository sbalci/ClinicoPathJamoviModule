lasso_audit <- function(...) {
  skip_if_not_installed("glmnet")
  d <- withr::with_seed(4, data.frame(
    x = rnorm(100), z = rnorm(100), y = rep(0:1, 50), empty = NA_real_,
    single = factor(c("yes", rep(NA_character_, 99))), fixed = 2
  ))
  lassologistic(data = d, outcome = "y", outcomeLevel = NULL,
                explanatory = c("x", "z", "empty", "single", "fixed"), ...)
}

test_that("Missing or singleton predictors are distinct from constant predictors", {
  r <- lasso_audit()
  expect_true(.native_notice_has(r, "WARNING", "empty (0 observed)"))
  expect_true(.native_notice_has(r, "WARNING", "single (1 observed)"))
  expect_true(.native_notice_has(r, "WARNING", "fixed (100 observed)"))
  expect_match(.native_notice_text(r), "2 variables remain")
  expect_match(.native_notice_text(r), "N=100")
})

test_that("Calibration slope failures retain their cause even without usable replicates", {
  r <- lasso_audit(bootstrapValidation = TRUE, bootstrapN = 50)
  priv <- r$analysis$.__enclos_env__$private
  slope <- priv$.calibrationSlope
  y <- c(0, 0, 1, 1)
  expect_identical(attr(slope(y, rep(.5, 4)), "failure"), "constant")
  expect_identical(attr(slope(y, c(.1, .2, .8, .9)), "failure"), "separation")
  expect_identical(attr(slope(y, c(.1, .4, .4, .7)), "failure"), "separation")
  expect_true(is.finite(slope(y, c(.1, .6, .3, .9))))
  boot <- r$validationTable$state
  expect_equal(sum(boot$slope_failures) + boot$n_slope, boot$n_ok)
  expect_identical(boot$apparent_failure, "constant")
  # Exercise the renderer deterministically, with no dependency on random separation.
  boot$apparent_slope <- 1
  boot$apparent_failure <- NULL
  boot$n_slope <- 0L
  boot$slope_failures <- c(separation = boot$n_ok, constant = 0L, fit = 0L)
  notes <- priv$.slopeNotes(boot)
  expect_match(notes$subset, "0 of the 50 completed")
  expect_match(notes$subset, "separation in 50")
  expect_false(grepl("gave every case", notes$na))
  boot$apparent_slope <- NA_real_
  boot$apparent_failure <- "fit"
  expect_match(priv$.slopeNotes(boot)$na, "did not produce a finite slope")
})
