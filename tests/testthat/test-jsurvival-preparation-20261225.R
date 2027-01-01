# Public-wrapper checks of the installed package in either source tree.
prep25_fun <- function(name) {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  if (length(package) != 1L || is.na(package) || !nzchar(package)) {
    stop("Could not determine the package under test.")
  }
  getExportedValue(package, name)
}

prep25_values <- function(item) item$.__enclos_env__$private$.values[[1L]]

test_that("a patient ID is distinct from internal status and missing-ID keys", {
  run <- prep25_fun("outcomeorganizer")
  cohort <- data.frame(
    status = factor(c("DOD", "DOD", "AWOD", "DOOC", "AWD", "AWOD", "AWOD")),
    id = LETTERS[1:7], time = 1:7
  )
  recode <- function(data, id) {
    result <- do.call(run, list(
      data = data, outcome = "status", outcomeLevel = NULL, recurrenceLevel = NULL,
      analysistype = "os", multievent = TRUE, dod = "DOD", dooc = "DOOC",
      awd = "AWD", awod = "AWOD", patientID = id, useHierarchy = TRUE,
      followupTime = "time", outputTable = TRUE, diagnostics = TRUE
    ))
    prep25_values(result$addOutcome)
  }
  wanted <- as.integer(cohort$status %in% c("DOD", "DOOC"))
  cohort$myoutcome <- cohort$id
  expect_equal(recode(cohort, "id"), wanted)
  expect_equal(recode(cohort, "myoutcome"), wanted)

  cohort$id[1:2] <- c(".blank_id_2", NA)
  expect_equal(recode(cohort, "id"), wanted)
  cohort$id[1:2] <- c("same", "same")
  expect_equal(recode(cohort, "id"), c(1L, 0L, wanted[3:7]))
})

test_that("four-digit years survive the century correction, unlike a true HHMM clock", {
  convert <- prep25_fun("datetimeconverter")
  preview <- function(values, fmt) {
    res <- convert(data.frame(date = values), datetime_var = "date", datetime_format = fmt,
                   timezone = "UTC", two_digit_year = "past", extract_year = TRUE)
    as.character(res$conversionRows$asDF[[3L]])
  }
  for (fmt in c("dmy", "auto")) {
    expect_equal(preview(c("15 04 2050", "16 04 2051"), fmt),
                 c("2050-04-15 00:00:00", "2051-04-16 00:00:00"))
  }
  expect_equal(preview(c("15/04/50 2030", "16/04/51 2045"), "dmyhm"),
               c("1950-04-15 20:30:00", "1951-04-16 20:45:00"))
})

test_that("native POSIXct components match the named or system time zone", {
  convert <- prep25_fun("datetimeconverter")
  # The two zones disagree throughout the year, whatever the machine's zone.
  for (source_zone in c("America/New_York", "Asia/Tokyo")) {
    stamp <- as.POSIXct(c("2023-01-01 23:00:00", "2023-05-01 23:30:00"), tz = source_zone)
    for (target in c("system", "UTC")) {
      result <- convert(data.frame(date = stamp), datetime_var = "date",
                        timezone = target, extract_hour = TRUE)
      zone <- if (target == "system") Sys.timezone() else target
      wanted <- base::format(stamp, "%Y-%m-%d %H:%M:%S", tz = zone)
      expect_equal(as.character(result$conversionRows$asDF[[3L]]), wanted)
    }
  }
})

test_that("hyphenated dates trigger the two-digit year caveat", {
  run <- prep25_fun("timeinterval")
  for (sep in c("-", "/")) {
    a <- paste("15", "04", "15", sep = sep)
    b <- paste("15", "04", "16", sep = sep)
    data <- data.frame(a = rep(a, 10), b = rep(b, 10))
    r <- run(data, dx_date = "a", fu_date = "b", time_format = "dmy", output_unit = "days")
    expect_equal(prep25_values(r$calculated_time), rep(366, 10))
    expect_match(.native_notice_text(r), "20 date value(s) were written with a two-digit year",
                 fixed = TRUE)
  }
})

test_that("landmark reports match the strict time rule, including zero", {
  run <- prep25_fun("timeinterval")
  start <- as.Date("2020-01-01")
  observed <- c(0:4, NA)
  data <- data.frame(a = start, b = start + observed)
  for (landmark in 0:1) {
    r <- run(data, dx_date = "a", fu_date = "b", time_format = "ymd",
             output_unit = "days", use_landmark = TRUE, landmark_time = landmark,
             show_summary = TRUE, include_quality_metrics = TRUE, show_glossary = TRUE)
    keep <- which(observed > landmark)
    expect_equal(prep25_values(r$calculated_time), observed[keep] - landmark)
    expect_equal(r$summaryTable$getCell(rowKey = "missing", col = "count")$value, 1)
    amount <- if (landmark == 0) "0 days" else "1 day"
    expect_match(r$summary$content, paste0("excluded by landmark (", amount, ")"), fixed = TRUE)
    expect_match(r$summary$content, paste(landmark + 1, "with follow-up at or below", amount),
                 fixed = TRUE)
    expect_match(r$nlSummary$content, paste("more than", amount, "of follow-up"), fixed = TRUE)
    expect_match(r$calculated_time$.__enclos_env__$private$.titles[1], "landmark")
    expect_false(grepl("at least 6 months", r$glossaryPanel$content, fixed = TRUE))
    expect_false(grepl("\u2265 landmark time", r$caveatsPanel$content, fixed = TRUE))
  }
})

# Two event types on the same patient can change the counts without changing censoring.
prep25_competing <- function(...) {
  data <- data.frame(
    status = factor(rep(c("DOD", "DOOC", "AWD", "AWOD"), 3)),
    id = c(1, 1, 3:12), time = 1:12, cut = 6
  )
  do.call(prep25_fun("outcomeorganizer"), list(
    data = data, outcome = "status", outcomeLevel = NULL, recurrenceLevel = NULL,
    analysistype = "compete", multievent = TRUE, dod = "DOD", dooc = "DOOC",
    awd = "AWD", awod = "AWOD", patientID = "id", outputTable = TRUE,
    diagnostics = TRUE, ...
  ))
}

test_that("hierarchy diagnostics agree with both event counts at constant censoring", {
  for (priority in 1:2) {
    r <- prep25_competing(useHierarchy = TRUE, eventPriority = priority)
    expected <- if (priority == 1L) c(6, 4, 2) else c(6, 2, 4)
    expect_equal(r$outputTable$asDF$count, expected)
    coding <- r$diagnosticsTable$asDF$result[1L]
    expect_match(coding, sprintf(
      "Final counts after all recoding steps: %d event(s), 6 censored, %d competing, 0 missing.",
      expected[2], expected[3]
    ), fixed = TRUE)
  }
  unchanged <- prep25_competing(useHierarchy = TRUE, eventPriority = 3)
  expect_false(any(grepl("Final counts", unchanged$diagnosticsTable$asDF$result)))
})

test_that("administrative messages identify the cut-off time and follow-up time", {
  no_cut <- prep25_competing(adminCensoring = TRUE, followupTime = "time")
  no_fu <- prep25_competing(adminCensoring = TRUE, adminDate = "cut")
  for (r in list(no_cut, no_fu)) {
    expect_match(.native_notice_of(r, "WARNING"), "Administrative Censoring Time", fixed = TRUE)
    expect_true(any(grepl("Administrative Censoring Time", r$diagnosticsTable$asDF$result)))
    expect_false(grepl("cut-off date", .native_notice_of(r, "WARNING"), fixed = TRUE))
    expect_equal(r$outputTable$asDF$count, c(6, 3, 3))
  }
  applied <- prep25_competing(adminCensoring = TRUE, adminDate = "cut", followupTime = "time")
  expect_match(applied$summary$content, "Administrative Censoring Time", fixed = TRUE)
  expect_equal(applied$outputTable$asDF$count, c(8, 2, 2))
})

test_that("whole Excel days survive a midnight gap but explicit invalid clocks stay empty", {
  convert <- prep25_fun("datetimeconverter")
  preview <- function(values, fmt, zone = "America/Sao_Paulo") {
    convert(data.frame(date = values), datetime_var = "date", datetime_format = fmt,
            timezone = zone)
  }
  text <- preview(c("2018-11-03", "2018-11-04", "2018-11-05"), "ymd")
  expected <- c("2018-11-03 00:00:00", "2018-11-04 01:00:00", "2018-11-05 00:00:00")
  expect_equal(as.character(text$conversionRows$asDF[[3L]]), expected)
  for (fmt in c("excel_serial", "excel_serial_1904", "auto")) {
    offset <- if (fmt == "excel_serial_1904") 1462 else 0
    r <- preview(c(43407, 43408, 43409, 43408 + 1/48, NA) - offset, fmt)
    expect_equal(as.character(r$conversionRows$asDF[[3L]]), c(expected, NA, NA))
    expect_match(.native_notice_text(r), "1 value(s) could not be converted", fixed = TRUE)
    expect_match(.native_notice_text(r), "2018-11-04 00:30:00", fixed = TRUE)
  }
  # Samoa skipped the entire day. A different calendar date would mislabel the record.
  skipped <- as.numeric(as.Date("2011-12-30") - as.Date("1899-12-30"))
  r <- preview(c(skipped - 1, skipped, skipped + 1), "excel_serial", "Pacific/Apia")
  expect_equal(as.character(r$conversionRows$asDF[[3L]]),
               c("2011-12-29 00:00:00", NA, "2011-12-31 00:00:00"))
})
