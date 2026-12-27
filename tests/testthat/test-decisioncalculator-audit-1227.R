test_that("The calculator ranks only estimable J values and names ties", {
  rec <- function(...) {
    decisioncalculator(multiplecuts = TRUE, cutoff1 = "First", cutoff2 = "Second",
                       ...)$multipleCutoffTable$asDF$recommendation[3]
  }
  one <- rec(tp1 = 0, fn1 = 0, tp2 = 0, fn2 = 0)
  expect_match(one, "Descriptive comparison unavailable")
  expect_false(grepl("highest", one))
  two <- rec(tp2 = 0, fn2 = 0)
  expect_match(two, "Current, First")
  expect_false(grepl("of the three", two))
  expect_match(rec(tp1 = 0, fn1 = 0), "Current, Second")
  tie <- rec(tp1 = 90, fn1 = 20, tn1 = 80, fp1 = 30, tp2 = 0, fn2 = 0)
  expect_match(tie, "Current, First tie")
  expect_match(rec(tp1 = 80, fn1 = 30, tn1 = 95, fp1 = 15), "First, Second tie")
  expect_match(rec(), "Second has the highest")
})

test_that("Finite frequency scales preserve MCC and overflowing totals are rejected", {
  for (scale in c(1, 1e80, 1e-100)) {
    r <- decisioncalculator(TP = 9 * scale, TN = 9 * scale, FP = scale, FN = scale)
    expect_equal(r$advancedMetricsTable$asDF$mcc, .8)
  }
  expect_error(decisioncalculator(TP = 1e308, TN = 1e308, FP = 1e308, FN = 1e308),
               "total frequency")
  bad <- decisioncalculator(multiplecuts = TRUE, tp1 = 1e308, tn1 = 1e308)
  expect_match(bad$multipleCutoffTable$asDF$recommendation[3], "comparison unavailable")
})

test_that("Asymmetric tables retain direction, diagnostic odds and MCC at extreme scales", {
  n <- c(19L, 6L, 9L, 71L)
  mcc <- cor(rep(c(1, 0, 1, 0), n), rep(c(1, 1, 0, 0), n))
  for (scale in c(1e-200, 1, 1e200)) {
    x <- n * scale
    fit <- decisioncalculator(TP = x[1], FP = x[2], FN = x[3], TN = x[4], fagan = TRUE)
    expect_equal(fit$advancedMetricsTable$asDF$mcc, mcc)
    expect_equal(fit$advancedMetricsTable$asDF$dor, 19 * 71 / (9 * 6))
    expect_true(fit$plot1$state$drawable)
    expect_false(.native_notice_has(fit, pattern = "Uninformative test"))
    inverted <- decisioncalculator(TP = x[3], FP = x[4], FN = x[1], TN = x[2], fagan = TRUE)
    expect_false(inverted$plot1$state$drawable)
    expect_true(.native_notice_has(inverted, pattern = "below 0") ||
                .native_notice_has(inverted, pattern = "worse than chance"))
  }
  plain <- decisioncalculator(TP = 19e200, FP = 6e200, FN = 9e200, TN = 71e200)
  expect_equal(plain$advancedMetricsTable$asDF$mcc, mcc)
})

test_that("Roundoff in neutral conditional rates does not imply inversion", {
  for (x in list(c(.1, .3, .2, .6), .1 * c(3, 7, 6, 14), 1e125 * c(3, 7, 6, 14))) {
    r <- decisioncalculator(TP = x[1], FP = x[2], FN = x[3], TN = x[4], fagan = TRUE)
    expect_true(.native_notice_has(r, pattern = "Uninformative test"))
    expect_false(grepl("below 0|worse than chance", .native_notice_text(r)))
  }
  inverted <- decisioncalculator(TP = .1, FP = .301, FN = .2, TN = .6, fagan = TRUE)
  expect_true(.native_notice_has(inverted, pattern = "below 0"))
  expect_false(.native_notice_has(inverted, pattern = "Uninformative test"))
})

test_that("Huge counts keep point estimates without unreliable interval calculations", {
  for (scale in c(1e19, 1e125, 1e200)) {
    x <- scale * c(3, 7, 6, 14)
    expect_warning(r <- decisioncalculator(TP = x[1], FP = x[2], FN = x[3], TN = x[4],
                                           ci = TRUE, pp = TRUE, multiplecuts = TRUE), NA)
    expect_equal(r$ratioTable$asDF$Sens, 1 / 3)
    expect_equal(r$advancedMetricsTable$asDF$dor, 1)
    expect_true(.native_notice_has(r, "WARNING", "adjacent integer counts"))
    expect_false(.native_notice_has(r, pattern = "Partial confidence intervals"))
    for (tbl in list(r$epirTable_ratio, r$epirTable_number)) {
      expect_true(all(is.na(tbl$asDF$lower) & is.na(tbl$asDF$upper)))
    }
    rec <- r$multipleCutoffTable$asDF$recommendation[3]
    expect_false(grepl("overlap", rec))
  }
  alt <- decisioncalculator(multiplecuts = TRUE, tp1 = 8e120, tn1 = 8e120, ci = TRUE)
  expect_true(.native_notice_has(alt, "WARNING", "adjacent integer counts"))
  expect_false(grepl("overlap", alt$multipleCutoffTable$asDF$recommendation[3]))
  expect_true(any(is.finite(alt$epirTable_ratio$asDF$upper)))
})
