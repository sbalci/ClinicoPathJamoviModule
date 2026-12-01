waterfall_visit_progression <- function(data) {
  waterfall <- getExportedValue(testthat::testing_package(), "waterfall")
  waterfall(
    data, patientID = "id", timeVar = "visit", responseVar = "size",
    responseCategoryVar = "category", inputType = "raw", measurementUnit = "mm",
    showResponseDuration = TRUE
  )
}

test_that("supplied visit categories take precedence over numeric progression", {
  data <- data.frame(
    id = rep(c("A", "B", "C"), each = 4),
    visit = c(0, 2, 4, 10, 0, 2, 3, 8, 0, 2, 5, 7),
    size = c(100, 125, 60, 80, 100, 60, 73, 85, 100, 60, 75, 65),
    category = c(NA, "SD", "PR", "PD", NA, "PR", "SD", "PD", NA, "PR", NA, "SD")
  )
  # The visits with explicit SD cannot end follow-up. C has no category at
  # visit 5 and its 15 mm, 25% increase over the nadir counts as progression.
  # TTR = 4, 2, 2 and DoR = 6, 6, 3 with all three durations observed.
  for (rows in list(seq_len(nrow(data)), rev(seq_len(nrow(data))))) {
    result <- waterfall_visit_progression(data[rows, ])
    counts <- result$summaryTable$asDF
    expect_equal(counts$n[counts$category == "PR"], 3)
    duration <- result$responseDurationTable$asDF
    expect_equal(duration$value, c(2, 6, 6))
    expect_match(duration$detail[3], "3 progression events", fixed = TRUE)
    expect_equal(sort(result$waterfallplot$state$data$waterfall$response), rep(-40, 3))
  }
})

test_that("numeric progression cutoffs use distinct patient IDs and exclude later categories", {
  data <- data.frame(
    id = rep(c(1e15 + 1, 1e15 + 2), each = 4),
    visit = rep(c(0, 2, 3, 5), 2),
    size = c(100, 125, 65, 60, 100, 90, 60, 75),
    category = c(NA, NA, "PR", "CR", NA, "SD", "PR", NA)
  )
  # Patient 1 progresses at visit 2 and has no eligible supplied category.
  # Patient 2 responds at visit 3, then progresses at visit 5.
  result <- waterfall_visit_progression(data)
  bars <- result$waterfallplot$state$data$waterfall
  expect_equal(as.character(bars$recist_category[match(unique(data$id), bars$id)]), c("PD", "PR"))
  expect_equal(result$responseDurationTable$asDF$value[1:2], c(3, 2))
})

test_that("a supplied PD takes precedence over another category at the same visit", {
  data <- data.frame(
    id = rep(c("A", "B"), each = 3),
    visit = c(0, 2, 2, 0, 1, 4),
    size = c(100, 55, 70, 100, 60, 68),
    category = c(NA, "PR", "PD", NA, "PR", "PD")
  )
  # A's conflicting visit is progressive in either row order. B is the only
  # responder and has a response at visit 1 that ends at visit 4.
  for (rows in list(seq_len(nrow(data)), rev(seq_len(nrow(data))))) {
    result <- waterfall_visit_progression(data[rows, ])
    bars <- result$waterfallplot$state$data$waterfall
    expect_equal(as.character(bars$recist_category[match(c("A", "B"), bars$id)]), c("PD", "PR"))
    expect_equal(result$responseDurationTable$asDF$value[1:2], c(1, 3))
  }
})

test_that("an unlabeled duplicate row cannot override its visit's supplied category", {
  data <- data.frame(
    id = rep(c("A", "B"), c(5, 3)),
    visit = c(0, 1, 1, 3, 6, 0, 1, 4),
    size = c(100, 60, 65, 58, 70, 100, 60, 68),
    category = c(NA, NA, "SD", "PR", "PD", NA, "PR", "PD")
  )
  # A's measured shrinkage at visit 1 cannot count as a response when that
  # visit is coded SD. TTR is 3 and 1, and both responses last 3 time units.
  expect_equal(waterfall_visit_progression(data)$responseDurationTable$asDF$value,
               c(2, 3, 3))
})
