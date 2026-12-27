test_that("Fractional frequencies preserve point estimates and suppress all intervals", {
  for (weight in c(1e-7, .5, 1 + 1e-7)) {
    result <- decisioncalculator(TP = weight, FN = weight, FP = weight, TN = weight,
                                 ci = TRUE, multiplecuts = TRUE)
    expect_equal(result$ratioTable$asDF$Sens, .5)
    expect_equal(result$ratioTable$asDF$Spec, .5)
    expect_true(all(is.na(result$epirTable_ratio$asDF$upper)))
    expect_true(all(is.na(result$epirTable_number$asDF$lower)))
    expect_true(.native_notice_has(result, pattern = "Weighted or fractional counts"))
    expect_true(.native_notice_has(result, pattern = "Cut-off intervals omitted"))
  }
  # The main table has integer counts. Only the first alternative has weights.
  cut <- decisioncalculator(multiplecuts = TRUE, tp1 = 100 - 1e-7, fn1 = 10 + 1e-7, ci = TRUE)
  expect_true(.native_notice_has(cut, pattern = "Cut-off intervals omitted"))
  expect_true(any(is.finite(cut$epirTable_ratio$asDF$upper)))
})

test_that("An inverted result with fractional weights gets no interval-based warning", {
  weighted <- decisioncalculator(TP = 1e-7, FN = 100, FP = 100, TN = 1)
  expect_true(.native_notice_has(weighted, "INFO", "No interval is computed"))
  expect_false(.native_notice_has(weighted, pattern = "worse than chance"))
  integer <- decisioncalculator(TP = 0, FN = 100, FP = 100, TN = 1, ci = TRUE)
  expect_equal(integer$ratioTable$asDF$LRP, 0)
  expect_true(.native_notice_has(integer, "STRONG_WARNING", "worse than chance"))
  expect_true(any(is.finite(integer$epirTable_ratio$asDF$upper)))
})
