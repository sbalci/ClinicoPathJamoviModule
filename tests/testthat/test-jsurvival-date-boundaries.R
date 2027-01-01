.boundary_fn <- function(name) {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  pkg <- if (file.exists(description)) read.dcf(description, fields = "Package")[1, 1] else
    testthat::testing_package()
  stopifnot(length(pkg) == 1L, !is.na(pkg), nzchar(pkg))
  getExportedValue(pkg, name)
}

.boundary_values <- function(x) x$.__enclos_env__$private$.values[[1L]]

test_that("a skipped civil date stays missing across date input types", {
  convert <- .boundary_fn("datetimeconverter")
  dates <- as.Date("2011-12-28") + 0:4
  for (fmt in c("ymd", "auto", "excel_serial", "excel_serial_1904", "ymdhms")) {
    x <- switch(fmt,
      ymd = as.character(dates),
      auto = dates,
      excel_serial = as.numeric(dates - as.Date("1899-12-30")),
      excel_serial_1904 = as.numeric(dates - as.Date("1904-01-01")),
      ymdhms = paste(dates, "11:30:00")
    )
    r <- convert(data.frame(x), datetime_var = "x", datetime_format = fmt,
                 timezone = "Pacific/Apia")
    vals <- as.character(r$conversionRows$asDF[[3L]])
    expected <- as.character(dates)
    expected[3] <- NA_character_
    expect_equal(substr(vals, 1L, 10L), expected, info = fmt)
    expect_match(.native_notice_text(r), "2011-12-30", fixed = TRUE)
    expect_match(.native_notice_text(r), "calendar date", fixed = TRUE)
    expect_false(grepl("hour skipped", .native_notice_text(r), fixed = TRUE))
    expect_true(is.na(.boundary_values(r$corrected_datetime_numeric)[3L]))
  }
})

test_that("both DateTime previews identify the same source rows as exports", {
  convert <- .boundary_fn("datetimeconverter")
  for (ids in list(2L * 1:12, paste0("P", 1:12))) {
    x <- as.character(as.Date("2020-04-01") + 0:11)
    x[2] <- "bad"
    r <- convert(data.frame(x, row.names = ids), datetime_var = "x",
                 datetime_format = "ymd", preview_rows = 10, extract_year = TRUE)
    source <- if (is.integer(ids)) ids else 1:12
    expect_equal(as.integer(r$conversionRows$asDF[[1L]]), source[1:10])
    expect_equal(as.integer(r$componentRows$asDF[[1L]]), source[1:10])
    expect_equal(as.integer(r$year_out$.__enclos_env__$private$.rowNums), source)
    expect_true(is.na(.boundary_values(r$year_out)[2L]))
  }
})

test_that("the past rule uses the selected local date, including later today", {
  convert <- .boundary_fn("datetimeconverter")
  # Keep the local clock far from midnight even when tests run at midnight UTC.
  now <- Sys.time()
  zone <- if (as.integer(base::format(now, "%H", tz = "UTC")) %in% 6:17)
    "UTC" else "Pacific/Tarawa"
  today <- as.Date(now, tz = zone)
  stamp <- paste(base::format(today + (-2:1), "%d/%m/%y"), "23:59:59")
  r <- convert(data.frame(stamp), datetime_var = "stamp", datetime_format = "dmyhms",
               timezone = zone, two_digit_year = "past")
  parsed <- as.character(r$conversionRows$asDF[[3L]])
  expect_equal(parsed[1:3], paste(today + (-2:0), "23:59:59"))
  expect_equal(as.integer(substr(parsed[4], 1, 4)),
               as.integer(base::format(today + 1, "%Y")) - 100L)
})

test_that("mixed native instants and text preserve absolute elapsed time", {
  interval <- .boundary_fn("timeinterval")
  x <- as.POSIXct(rep(c("2020-01-01 23:00:00", "2020-07-01 23:00:00"), 4),
                  tz = "America/New_York")
  y <- as.POSIXct(as.numeric(x) + 86400, origin = "1970-01-01", tz = "UTC")
  run <- function(start, end, fmt = "ymdhms") {
    r <- interval(data.frame(start, end), dx_date = "start", fu_date = "end",
                  time_format = fmt, timezone = "utc", output_unit = "days")
    as.numeric(.boundary_values(r$calculated_time))
  }
  text <- function(x, fmt = "%Y-%m-%d %H:%M:%S") base::format(x, fmt, tz = "UTC")
  expect_equal(run(x, y), rep(1, 8))
  expect_equal(run(text(x), text(y)), rep(1, 8))
  expect_equal(run(x, text(y)), rep(1, 8))
  expect_equal(run(x, text(y), "auto"), rep(1, 8))
  expect_equal(run(x + 0.25, text(y)), rep(1 - 0.25/86400, 8), tolerance = 1e-10)
  end_ny <- as.POSIXct(as.numeric(y), origin = "1970-01-01", tz = "America/New_York")
  expect_equal(run(text(x), end_ny), rep(1, 8))
  expect_equal(run(x, text(y, "%d/%m/%Y %H:%M:%S"), "dmy"), rep(1, 8))
  dates <- as.Date("2020-04-15") + 0:7
  expect_equal(run(dates, base::format(dates + 1, "%d/%m/%Y"), "dmy"), rep(1, 8))
})

test_that("a small landmark warns only when no known interval ends at or before it", {
  interval <- .boundary_fn("timeinterval")
  # Unix seconds give exact day intervals. At a median of 400 days, 20 days is 5%.
  run <- function(days, landmark = 6) {
    start <- rep(1577836800, length(days))
    r <- interval(data.frame(start, end = start + days * 86400),
                  dx_date = "start", fu_date = "end", timezone = "utc",
                  output_unit = "days", use_landmark = TRUE, landmark_time = landmark)
    retained <- which(days > landmark)
    expect_equal(.boundary_values(r$calculated_time), days[retained] - landmark)
    expect_equal(as.integer(r$calculated_time$.__enclos_env__$private$.rowNums), retained)
    r
  }
  known <- rep(400, 8)
  warning <- "excluded no participants with known follow-up"
  for (days in list(known, c(NA, known))) {
    r <- run(days)
    expect_match(.native_notice_text(r), warning, fixed = TRUE)
    expect_match(.native_notice_text(r), "1.5% of the median observed interval", fixed = TRUE)
    expect_match(.native_notice_text(r), "same unit as the results (days)", fixed = TRUE)
    if (anyNA(days)) expect_match(r$summary$content, "1 with missing follow-up", fixed = TRUE)
  }
  for (early in c(5, 6)) {
    r <- run(c(early, NA, known))
    expect_false(grepl("same unit as the results", .native_notice_text(r), fixed = TRUE))
    expect_match(r$summary$content, "1 with follow-up at or below 6 days", fixed = TRUE)
  }
  for (landmark in c(0, 20, 21)) {
    r <- run(c(NA, known), landmark)
    expect_false(grepl("same unit as the results", .native_notice_text(r), fixed = TRUE))
  }
})
