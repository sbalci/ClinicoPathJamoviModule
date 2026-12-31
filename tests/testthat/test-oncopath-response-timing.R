# Duration and population regressions for the 2026-12-26 release review.
response_timing_fit <- function(d, show = TRUE) {
  waterfall <- getExportedValue(testthat::testing_package(), "waterfall")
  waterfall(
    data = d, patientID = "id", responseVar = "size", timeVar = "visit",
    inputType = "raw", measurementUnit = "mm", timeUnitLabel = "years",
    responseCategoryVar = "category", showResponseDuration = show, showClinicalSummary = TRUE
  )
}

response_timing_metric <- function(result, pattern) {
  table <- result$clinicalMetrics$asDF
  table$value[grepl(pattern, table$metric, fixed = TRUE)]
}

test_that("untimed supplied responses leave the cohort duration rate unavailable", {
  d <- data.frame(
    id = rep(LETTERS[1:3], each = 3), visit = rep(0:2, 3),
    size = rep(c(100, 95, 86), 3), category = rep(c(NA, "PR", "PR"), 3)
  )
  fit <- response_timing_fit(d)
  expect_equal(fit$summaryTable$asDF$n, c(0, 3, 0, 0))
  expect_equal(response_timing_metric(fit, "Time in response"), "Not estimable")
  expect_true(all(is.na(fit$responseDurationTable$asDF$value)))
  expect_null(fit$responseDurationTable$notes[["none"]])
  expect_match(fit$responseDurationTable$notes[["override"]]$note, "3 responder")
  expect_match(.native_notice_text(fit), "3 responder")
  expect_match(.native_notice_text(fit), "Time in response per 100")
  expect_false(grepl("reported here as response time", fit$clinicalSummary$content, fixed = TRUE))

  # Two responders now have observed times. Their medians remain identifiable,
  # but the third patient's unknown duration still prevents the cohort ratio.
  d$size[1:6] <- rep(c(100, 60, 80), 2)
  for (show in c(TRUE, FALSE)) {
    mixed <- response_timing_fit(d, show)
    expect_equal(response_timing_metric(mixed, "Time in response"), "Not estimable")
    expect_match(.native_notice_text(mixed), "1 responder")
    expect_match(response_timing_metric(mixed, "Median Time to First Response"), "n=2")
    if (show) {
      expect_equal(mixed$responseDurationTable$asDF$value, rep(1, 3))
      expect_match(mixed$responseDurationTable$notes[["override"]]$note, "1 responder")
    }
  }

  # A known nonresponder contributes zero. At-risk time remains 2 + 2 + 2.
  d$category[8:9] <- "SD"
  known <- response_timing_fit(d)
  expect_equal(response_timing_metric(known, "Time in response"), "33.33")
  expect_null(known$responseDurationTable$notes[["override"]])
  d$category[] <- "SD"
  none <- response_timing_fit(d)
  expect_equal(response_timing_metric(none, "Time in response"), "0.00")
  expect_match(none$responseDurationTable$notes[["none"]]$note, "No patient reached")
})

test_that("waterfall preserves positive short times and confidence limits", {
  d <- data.frame(
    id = rep(LETTERS[1:3], each = 3), visit = rep(0:2, 3) / 365,
    size = rep(c(100, 60, 80), 3), category = NA_character_
  )
  fit <- response_timing_fit(d)
  expect_equal(fit$responseDurationTable$asDF$value, rep(1 / 365, 3))
  expect_match(response_timing_metric(fit, "Median Time"), "0.00274 years", fixed = TRUE)
  expect_match(response_timing_metric(fit, "Median duration"), "0.00274 years", fixed = TRUE)
  pt <- fit$personTimeTable$asDF
  expect_equal(pt$person_time[pt$category %in% c("PR", "Total")], rep("0.0164", 2))
  expect_equal(pt$median_duration[pt$category == "PR"], "0.00274")
  expect_equal(pt$median_time[pt$category == "PR"], "0.00274")

  # All progressions observed. The median of 1:24 days is 12.5 days.
  d <- data.frame(
    id = rep(LETTERS[1:24], each = 3),
    visit = as.vector(rbind(0, 1, 2:25)) / 365,
    size = rep(c(100, 60, 80), 24), category = NA_character_
  )
  fit <- response_timing_fit(d)
  ci <- "95% CI 0.0247 to 0.0493"
  expect_equal(fit$responseDurationTable$asDF$value[3], 12.5 / 365)
  expect_match(fit$responseDurationTable$asDF$detail[3], ci, fixed = TRUE)
  expect_match(response_timing_metric(fit, "Median duration"), ci, fixed = TRUE)
})

test_that("waterfall explains both all-patient rate denominators", {
  d <- data.frame(
    id = rep(LETTERS[1:3], each = 3), visit = rep(0:2, 3),
    size = c(100, 60, 90, 100, 90, 92, 0, 20, 30), category = NA_character_
  )
  fit <- response_timing_fit(d)
  expect_match(.native_notice_text(fit), "all-patient ORR and DCR", fixed = TRUE)
  expect_equal(sub("%.*", "", fit$clinicalMetrics$asDF$value[2:5]),
               c("50.0", "100.0", "33.3", "66.7"))
  d$size[7:9] <- c(100, NA, NA)
  unknown <- response_timing_fit(d)
  expect_match(unknown$summaryTable$notes[["unknown"]]$note,
               "all-patient ORR and DCR", fixed = TRUE)
})

test_that("swimmer distinguishes the response-evaluable subset and translates both intervals", {
  ns <- asNamespace(testthat::testing_package())
  d <- data.frame(id = LETTERS[1:4], start = 0, end = 1:4, best = c("", "SD", "PR", "CR"))
  opts <- ns$swimmerplotOptions$new(
    patientID = "id", startTime = "start", endTime = "end",
    responseVar = "best", showCopyReady = TRUE
  )
  messages <- list("95%% CI %.1f%% to %.1f%%" = list("%%95 GA %%%.1f - %%%.1f"))
  translator <- getFromNamespace("Translator", "jmvcore")$new(list(
    locale_data = list(messages = messages)
  ))
  opts$.__enclos_env__$private$.translator <- translator
  a <- ns$swimmerplotClass$new(options = opts, data = d)
  a$init()
  a$run()
  expect_equal(a$results$advancedMetrics$asDF$metric_value[5:6], c(50, 75))
  expect_match(.native_notice_text(a), "response-evaluable subset", fixed = TRUE)
  expect_false(grepl("per-protocol", .native_notice_text(a), fixed = TRUE))
  expect_match(a$results$copyReadyReport$content, "%95 GA %6.8 - %93.2", fixed = TRUE)
  expect_match(a$results$copyReadyReport$content, "%95 GA %19.4 - %99.4", fixed = TRUE)
})
