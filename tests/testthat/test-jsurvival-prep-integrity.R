# Run public wrappers against the package under test, including installed checks.
.prep26 <- function(name) {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) read.dcf(description, fields = "Package")[1, 1] else
    testthat::testing_package()
  stopifnot(length(package) == 1L, !is.na(package), nzchar(package))
  getExportedValue(package, name)
}

.prep26_values <- function(x) x$.__enclos_env__$private$.values[[1L]]

test_that("timed competing causes need a verified tie before priority can settle them", {
  run <- .prep26("outcomeorganizer")
  fixture <- data.frame(
    id = c(1, 1, 1, 2:6), time = c(2, 8, 1, 7, 4, 12, 1, 2), cut = 6,
    status = factor(c("DOOC", "DOD", "AWD", "AWOD", "DOD", "DOD", "DOOC", "AWD"))
  )
  cases <- expand.grid(left = c(NA, 2), right = c(NA, 8), priority = 1:2,
                       reverse = c(FALSE, TRUE), admin = c(FALSE, TRUE))
  check <- function(i) {
    case <- cases[i, ]
    d <- fixture
    d$time[1:2] <- c(case$left, case$right)
    if (case$reverse) d <- d[c(2, 1, 3:8), ]
    r <- run(d, outcome = "status", outcomeLevel = NULL, recurrenceLevel = NULL,
             analysistype = "compete", multievent = TRUE, dod = "DOD", dooc = "DOOC",
             awd = "AWD", awod = "AWOD", patientID = "id", followupTime = "time",
             useHierarchy = TRUE, eventPriority = case$priority,
             adminCensoring = case$admin, adminDate = "cut", outputTable = TRUE)
    observed <- as.character(.prep26_values(r$addOutcome))
    expected <- c(rep(NA_character_, 3), "Censored", "Event",
                  if (case$admin) "Censored" else "Event", "Competing", "Censored")
    identical(observed, expected) &&
      (!case$admin || identical(.prep26_values(r$addAdminTime),
                                c(rep(NA_real_, 3), 6, 4, 6, 1, 2))) &&
      grepl("Conflicting causes of death", .native_notice_of(r, "STRONG_WARNING"), fixed = TRUE)
  }
  expect_equal(which(!vapply(seq_len(nrow(cases)), check, logical(1))), integer())
})

test_that("interval checks preserve clocks and require informative bounds", {
  run <- .prep26("outcomeorganizer")
  check <- function(l, r) {
    d <- data.frame(status = factor(c("Dead", "Alive", "Dead", "Alive")), l = l, r = r)
    result <- run(d, outcome = "status", outcomeLevel = "Dead", recurrenceLevel = NULL,
                  dod = NULL, dooc = NULL, awd = NULL, awod = NULL, diagnostics = TRUE,
                  intervalCensoring = TRUE, intervalStart = "l", intervalEnd = "r")
    tail(result$diagnosticsTable$asDF$result, 1)
  }
  start <- "2022-02-10 13:00:00"
  end <- "2022-02-10 12:00:00"
  expect_match(check(start, end), "runs backwards")
  expect_match(check(as.POSIXct(start, tz = "UTC"), as.POSIXct(end, tz = "UTC")),
               "runs backwards")
  expect_match(check(NA_real_, NA_real_), "NOT prepared")
  expect_match(check(c(1, 3, NA, NA), c(1, NA, 5, NA)), "NOT prepared")
  expect_match(check(c(1, 3, NA, 3), c(1, NA, 5, 6)), "Interval endpoints prepared")
  expect_match(check(c(start, "bad", start, start), start), "NOT prepared")
  expect_match(check(end, start), "Interval endpoints prepared")
})

.prep26_time <- function(start, end, ...) {
  run <- .prep26("timeinterval")
  run(data.frame(start, end), dx_date = "start", fu_date = "end",
      output_unit = "days", ...)
}

test_that("invalid clocks cannot roll into apparently valid dates or durations", {
  convert <- .prep26("datetimeconverter")
  end <- c("2020-01-01 24:30:00", "2020-01-01 12:13:61", "2020-01-01 24:00:00",
           rep("2020-01-01 00:00:00", 9))
  start <- rep("2019-12-31 00:00:00", length(end))
  for (format in c("auto", "ymdhms")) {
    dc <- convert(data.frame(end), datetime_var = "end", datetime_format = format,
                  timezone = "UTC")
    expect_equal(is.na(.prep26_values(dc$corrected_datetime_numeric)), seq_along(end) < 3)
    expect_false(any(dc$conversionRows$asDF[[4]][1:2] == "OK"))
    ti <- .prep26_time(start, end, time_format = format, timezone = "utc")
    expect_equal(.prep26_values(ti$calculated_time), c(NA, NA, 2, rep(1, 9)))
  }
})

test_that("infinite dates never enter person-time", {
  start <- as.Date("2020-01-01") + 0:4
  for (basis in c("calendar", "standardized")) {
    end <- start + c(1, 2, 3, Inf, 4)
    expect_error(.prep26_time(start, end, time_basis = basis), "finite")
    expect_error(.prep26_time(as.POSIXct(start), as.POSIXct(end), time_basis = basis),
                 "finite")
  }
})

test_that("a numeric epoch notice identifies only converted columns", {
  start <- as.POSIXct("2021-01-01", tz = "UTC") + (0:4) * 86400
  end <- start + 86400
  a <- .prep26_time(start, as.numeric(end))
  b <- .prep26_time(as.numeric(start), end)
  expect_match(.native_notice_text(a), "end date column was read as Unix epoch seconds")
  expect_match(.native_notice_text(b), "start date column was read as Unix epoch seconds")
  expect_match(.native_notice_text(.prep26_time(as.numeric(start), as.numeric(end))),
               "Both date columns were read as Unix epoch seconds")
  mixed <- .prep26_time(as.character(as.Date(start)), end, time_format = "ymd", timezone = "utc")
  expect_false(grepl("timezone has no effect", .native_notice_text(mixed)))
  expect_equal(.prep26_values(mixed$calculated_time), rep(1, 5))
})

test_that("mixed calendar dates and instants respect skipped local midnights and days", {
  saved <- Sys.getenv("TZ", unset = NA_character_)
  on.exit(if (is.na(saved)) Sys.unsetenv("TZ") else Sys.setenv(TZ = saved))
  Sys.setenv(TZ = "America/Sao_Paulo")
  day <- as.Date("2018-11-03") + 0:2
  noon <- as.POSIXct(paste(day, "12:00:00"), tz = "America/Sao_Paulo")
  local <- .prep26_time(day, noon, timezone = "system")
  expect_equal(.prep26_values(local$calculated_time) * 24, c(12, 11, 12))
  expect_match(.native_notice_text(local), "midnight")
  Sys.setenv(TZ = "Pacific/Apia")
  day <- as.Date("2011-12-29") + 0:2
  end <- as.POSIXct("2012-01-01", tz = "Pacific/Apia")
  local <- .prep26_time(day, end, timezone = "system")
  expect_equal(.prep26_values(local$calculated_time), c(2, NA, 1))
  expect_match(.native_notice_text(local), "2011-12-30")
})

test_that("nonfinite native dates and instants stay missing without a timezone diagnosis", {
  convert <- .prep26("datetimeconverter")
  instant <- as.POSIXct("2021-01-01", tz = "UTC") + c(0, Inf, NaN, -Inf, 60, 86400)
  for (x in list(as.Date(instant), instant)) {
    dc <- convert(data.frame(x), datetime_var = "x", timezone = "UTC")
    values <- .prep26_values(dc$corrected_datetime_numeric)
    expect_equal(which(is.na(values)), 2:4)
    expect_match(.native_notice_text(dc), "must be finite")
    expect_false(grepl("Skipped Calendar Date", .native_notice_text(dc)))
  }
})

test_that("timestamp comparison honors explicit offsets and fractional seconds", {
  run <- .prep26("outcomeorganizer")
  d <- data.frame(status = factor(c("Dead", "Alive", "Dead", "Alive")),
                  l = c("2022-02-10T13:00:00+03:00", "2022-02-10 12:00:00.001",
                        "2022-02-10 12:00", "2022-02-10T13:00:00+01:00"),
                  r = "2022-02-10T12:00:00Z")
  r <- run(d, outcome = "status", outcomeLevel = "Dead", recurrenceLevel = NULL,
           dod = NULL, dooc = NULL, awd = NULL, awod = NULL, diagnostics = TRUE,
           intervalCensoring = TRUE, intervalStart = "l", intervalEnd = "r")
  expect_match(tail(r$diagnosticsTable$asDF$result, 1), "1 row(s) have a start later", fixed = TRUE)
})

test_that("packed clocks, leap seconds and year-end midnight are checked on input", {
  convert <- .prep26("datetimeconverter")
  x <- c("2019-12-31 24:00:00", "2020-01-01 24:00:00.1", "2020-01-01T143000Z",
         "2020-01-01 23:59:60", "20200101243000", "2020-01-01 12:13:59.25")
  dc <- convert(data.frame(x), datetime_var = "x", datetime_format = "ymdhms", timezone = "UTC")
  expected <- as.numeric(as.POSIXct("2020-01-01", tz = "UTC")) +
    c(0, NA, 14.5 * 3600, NA, NA, 12 * 3600 + 13 * 60 + 59.25)
  observed <- .prep26_values(dc$corrected_datetime_numeric)
  expect_equal(is.na(observed), is.na(expected))
  expect_equal(observed - expected, c(0, NA, 0, NA, NA, 0))
})
