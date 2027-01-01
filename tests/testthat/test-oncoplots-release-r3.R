# Exercise the local module's public functions and the Output column jamovi writes.
plot_r3_get <- function(name) {
  desc <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(desc)) {
    read.dcf(desc, fields = "Package")[1L, 1L]
  } else {
    testthat::testing_package()
  }
  stopifnot(length(package) == 1L, !is.na(package), nzchar(package))
  get(name, envir = asNamespace(package), inherits = FALSE)
}

plot_r3_waterfall <- function(data) {
  options <- plot_r3_get("waterfallOptions")$new(
    patientID = "id", timeVar = "visit", responseVar = "size",
    responseCategoryVar = "category", inputType = "raw", measurementUnit = "mm",
    showResponseDuration = TRUE, generateCopyReadyReport = TRUE, showSpiderPlot = TRUE
  )
  output <- options$option("addResponseCategory")
  output$value <- list(value = TRUE)
  analysis <- plot_r3_get("waterfallClass")$new(options = options, data = data)
  analysis$run()
  analysis$results
}

test_that("per-visit labels outside post-baseline follow-up cannot change response", {
  d <- data.frame(
    id = factor(rep(c("A", "B", "C"), each = 3)),
    visit = c(0, 1, NA, 0, 1, 2, 0, 1, 2),
    size = c(86, 95, 100, 100, 95, 187, 100, 95, 86),
    category = c(NA, NA, NA, NA, "SD", "PD", NA, "PR", "PR")
  )
  # B's SD and PD establish per-visit coding across the column. A's only
  # eligible assessment is a 9/86 increase. C is the sole responder.
  ref <- plot_r3_waterfall(d)
  for (row in c(3L, 1L)) {
    x <- d
    x$category[row] <- "PR"
    if (row == 1L) x <- x[rev(seq_len(nrow(x))), ]
    result <- plot_r3_waterfall(x)
    expect_match(.native_notice_text(result), "Assessments without a time", fixed = TRUE)
    expect_equal(result$summaryTable$asDF$n, c(0, 1, 2, 0))
    expect_equal(result$clinicalMetrics$asDF, ref$clinicalMetrics$asDF)
    expect_equal(result$copyReadyReport$content, ref$copyReadyReport$content)
    expect_match(result$copyReadyReport$content, "33.3%", fixed = TRUE)
    bars <- result$waterfallplot$state$data$waterfall
    expect_equal(bars$response[bars$id == "A"], 100 * 9 / 86)
    expect_equal(as.character(bars$recist_category[bars$id == "A"]), "SD")
    saved <- result$addResponseCategory$.__enclos_env__$private
    expect_equal(saved$.rowNums, as.integer(rownames(x)))
    expected <- ifelse(x$id == "C", "PR", "SD")
    expect_equal(as.character(saved$.values[[1]]), expected)
  }
})

test_that("one patient-level category is retained even when no response can be measured", {
  d <- data.frame(
    id = c("A", "A", "B", "C", "C"), visit = c(0, 1, 0, 0, 1),
    size = c(100, 98, 100, 80, 50), category = c("PR", NA, "PD", NA, NA)
  )
  result <- plot_r3_waterfall(d)
  expect_equal(result$summaryTable$asDF$n, c(0, 2, 0, 1))
  saved <- result$addResponseCategory$.__enclos_env__$private$.values[[1]]
  expect_equal(as.character(saved), c("PR", "PR", "PD", "PR", "PR"))
})

test_that("an explicit missing ID level is excluded while an ID named NA is retained", {
  d <- data.frame(
    id = factor(rep(c(NA, "NA", "C", "D", "E"), each = 3)),
    visit = rep(0:2, 5),
    size = c(100, 70, 84, 100, 60, 48, 20, 24, 24, 25, 30, 23, 25, 0, 5),
    category = NA_character_
  )
  ref <- plot_r3_waterfall(d)
  d$id <- addNA(d$id)
  result <- plot_r3_waterfall(d)
  expect_equal(result$summaryTable$asDF, ref$summaryTable$asDF)
  expect_equal(result$summaryTable$asDF$n, rep(1, 4))
  expect_match(.native_notice_text(result), "3 row(s) with no patient ID", fixed = TRUE)
  saved <- result$addResponseCategory$.__enclos_env__$private$.values[[1]]
  expect_equal(as.character(saved), rep(c(NA, "PR", "SD", "PD", "CR"), each = 3))

  # The percentage cap diagnostic re-reads the original, unfiltered column.
  pct <- plot_r3_get("waterfall")(
    data.frame(id = d$id[c(1, 4, 7, 10)], pct = c(-101, -55, 2, 35)),
    patientID = "id", responseVar = "pct"
  )
  expect_false(grepl("Impossible shrinkage capped", .native_notice_text(pct), fixed = TRUE))
  expect_equal(pct$summaryTable$asDF$n, c(0, 1, 1, 1))
})

test_that("a missing response level follows the ordinary missing-response policy", {
  d <- data.frame(
    id = 1:6, start = 0, end = 1:6,
    response = factor(c("CR", "PR", NA, "SD", "PD", "PD"))
  )
  run <- function(x) plot_r3_get("swimmerplot")(
    x, patientID = "id", startTime = "start", endTime = "end",
    responseVar = "response", showCopyReady = TRUE
  )
  ref <- run(d)
  d$response <- addNA(d$response)
  result <- run(d)
  expect_equal(result$summary$asDF, ref$summary$asDF)
  expect_equal(result$copyReadyReport$content, ref$copyReadyReport$content)
  expect_equal(.native_notice_text(result), .native_notice_text(ref))
  expect_equal(tail(result$advancedMetrics$asDF$metric_value, 2), c(100 / 3, 50))
  d$response <- addNA(factor(c("CR", "PR", NA, "SD", "NA", "Other")))
  other <- run(d)
  expect_match(.native_notice_text(other), "Other", fixed = TRUE)
  expect_true("No recorded response (2/6)" %in% other$summary$asDF$metric)
})

plot_r3_coded <- function(values, labels) {
  result <- factor(values, levels = unique(values), labels = labels)
  attr(result, "values") <- unique(values)
  result
}

test_that("stored raw times govern durations, milestones and events before filtering", {
  d <- data.frame(
    id = 1:6, start = plot_r3_coded(rep(0, 6), "20"),
    end = plot_r3_coded(1:6, as.character(11:16)),
    milestone = plot_r3_coded(1:6 / 2, as.character(31:36)),
    event = plot_r3_coded(1:6 / 4, paste0("V", 1:6)), label = "Review"
  )
  run <- function(x) plot_r3_get("swimmerplot")(
    x, patientID = "id", startTime = "start", endTime = "end",
    milestone1Date = "milestone", eventTimeVar = "event", eventVar = "label",
    showEventMarkers = TRUE
  )
  # The audit example has an ordinary numeric start.
  x <- d
  x$start <- 0
  fit <- run(x)
  expect_equal(fit$summary$asDF$value[c(3, 5)], c(3.5, 21))
  expect_match(.native_notice_text(fit), "stored numeric values", fixed = TRUE)
  check_times <- function(frame, expected) {
    expect_equal(frame$time[match(as.character(d$id), frame$patient_id)], expected)
  }
  check_times(fit$plot$state$milestone_data, 1:6 / 2)
  check_times(fit$plot$state$event_data, 1:6 / 4)
  d$id[2] <- NA
  filtered <- run(d)
  expect_equal(filtered$summary$asDF$value[c(3, 5)], c(4, 19))
  check_times(filtered$plot$state$milestone_data, c(1, NA, 3:6) / 2)
  check_times(filtered$plot$state$event_data, c(1, NA, 3:6) / 4)
})

test_that("ordinary numeric labels and calendar labels retain their meaning", {
  swimmerplot <- plot_r3_get("swimmerplot")
  d <- data.frame(id = 1:6, start = 0, end = factor(11:16))
  raw <- swimmerplot(d, patientID = "id", startTime = "start", endTime = "end")
  expect_equal(raw$summary$asDF$value[c(3, 5)], c(13.5, 81))
  expect_false(grepl("stored numeric values", .native_notice_text(raw), fixed = TRUE))
  d$start <- plot_r3_coded(rep(0, 6), "2026-01-01")
  d$end <- plot_r3_coded(11:16, sprintf("2026-01-%02d", 2:7))
  dates <- swimmerplot(d, patientID = "id", startTime = "start", endTime = "end",
                       timeType = "datetime", timeUnit = "days")
  expect_equal(dates$summary$asDF$value[c(3, 5)], c(3.5, 21))
  expect_error(swimmerplot(d, patientID = "id", startTime = "start", endTime = "end"),
               "calendar dates")
})

test_that("follow-up methods and gaps are explained below the compact metrics table", {
  d <- data.frame(id = letters[1:10], start = 0, end = 1:10, status = rep(0:1, 5))
  swim <- plot_r3_get("swimmerplot")
  run <- function(...) swim(data = d, patientID = "id", startTime = "start", endTime = "end",
                            personTimeAnalysis = TRUE, ...)$advancedMetrics
  estimated <- run(censorVar = "status", censorCoding = "one_event_01")
  observed <- run()
  for (tab in list(estimated, observed)) {
    expect_lt(max(nchar(tab$asDF$clinical_interpretation)), 100)
    expect_match(tab$notes$density$note, "gaps")
  }
  expect_match(estimated$notes$followup$note, "Schemper")
  expect_false(grepl("Schemper", observed$notes$followup$note))
})
