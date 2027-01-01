test_that("one-day observation periods survive conversion to years in tables and reports", {
  patients <- data.frame(
    id = LETTERS[1:3], start = "2025-01-01", end = "2025-01-02",
    status = c(1, 0, 0), best = c("PR", "SD", "PD"), event = "Scan",
    scan = "2025-01-02"
  )

  for (mode in c("relative", "absolute")) {
    result <- ClinicoPath::swimmerplot(
      data = patients, patientID = "id", startTime = "start", endTime = "end",
      timeType = "datetime", dateFormat = "ymd", timeUnit = "years", timeDisplay = mode,
      responseVar = "best", censorVar = "status", milestone1Date = "scan",
      eventVar = "event", eventTimeVar = "scan", showEventMarkers = TRUE,
      exportTimeline = TRUE, showCopyReady = TRUE, showInterpretation = TRUE
    )
    expected <- 1 / 365
    expect_equal(result$timelineData$asDF$duration, rep(expected, 3))
    expect_equal(result$summary$asDF$value[3:5], c(1, 1, 3) * expected)
    expect_equal(result$personTimeTable$asDF$mean_time, rep(expected, 3))
    expect_equal(result$milestoneTable$asDF$median_time, expected)
    expect_equal(result$eventMarkerTable$asDF$median_time, expected)
    metrics <- result$advancedMetrics$asDF
    expect_equal(metrics$metric_value[c(1, 3)], c(1, 3) * expected)
    expect_equal(as.numeric(metrics$ci_lower[1]), expected)
    expect_true(is.na(metrics$ci_upper[1]))
    expect_match(result$interpretation$content, "0.00274 years", fixed = TRUE)
    expect_match(result$copyReadyReport$content, "0.00274 years", fixed = TRUE)
    expect_match(result$copyReadyReport$content, "0.00822 years", fixed = TRUE)
  }
})

test_that("invalid raw measurements cannot change other patients' override interpretation", {
  x <- data.frame(
    id = rep(LETTERS[1:3], each = 3), visit = rep(0:2, 3),
    size = c(100, 130, 60, 100, 130, 60, 100, -90, 60),
    category = c(NA, NA, "PR", NA, NA, "PR", NA, "SD", "PR")
  )
  run <- function(d) {
    ClinicoPath::waterfall(
      data = d, patientID = "id", timeVar = "visit", responseVar = "size",
      responseCategoryVar = "category", inputType = "raw", measurementUnit = "mm",
      showResponseDuration = TRUE
    )
  }
  # Each valid patient has one adjudicated category. C's invalid measurement
  # excludes C and must not turn A and B's overrides into visit-level categories.
  base <- run(x[1:6, ])
  expect_equal(base$summaryTable$asDF$n, c(0, 2, 0, 0))
  for (d in list(x, x[9:1, ])) {
    result <- run(d)
    expect_equal(result$summaryTable$asDF$n, c(base$summaryTable$asDF$n, 1))
    expect_match(result$clinicalMetrics$asDF$value[4], "^66.7%")
    expect_match(.native_notice_text(result), "Negative tumor measurements", fixed = TRUE)
    expect_false(grepl("Several response categories per patient", .native_notice_text(result)))
  }

  # With fixed SD overrides, numeric progression at visit 1 still stops the bars.
  x$category[c(2, 3, 5, 6)] <- "SD"
  bars <- run(x)$waterfallplot$state$data$waterfall
  expect_equal(bars$response[match(c("A", "B"), bars$id)], c(30, 30))
  expect_equal(as.character(bars$recist_category[bars$id == "C"]), "Unknown")
})

test_that("waterfall reports the direction and limits of its burden rules", {
  data <- data.frame(id = rep(LETTERS[1:3], each = 3), visit = rep(0:2, 3),
                     size = c(50, 0, 2, 50, 35, 40, 50, 40, 48))
  result <- ClinicoPath::waterfall(
    data = data, patientID = "id", responseVar = "size", timeVar = "visit",
    inputType = "raw", measurementUnit = "mm", showResponseDuration = TRUE,
    generateCopyReadyReport = TRUE
  )
  expect_equal(result$summaryTable$asDF$n, c(1, 1, 1, 0))
  expect_match(.native_notice_text(result), "30% decrease", fixed = TRUE)
  expect_match(.native_notice_text(result), "positive nadir", fixed = TRUE)
  expect_false(grepl("understates DoR", .native_notice_text(result), fixed = TRUE))
  note <- result$summaryTable$getCell(rowNo = 1, "category")$footnotes
  expect_match(paste(note, collapse = " "), "nonzero", fixed = TRUE)
  expect_false(grepl("at least -30%", result$copyReadyReport$content, fixed = TRUE))
})
