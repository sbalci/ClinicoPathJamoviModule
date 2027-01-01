library(testthat)

.cpd_quality_ns <- function() {
  desc <- file.path("..", "..", "DESCRIPTION")
  pkg <- if (file.exists(desc)) read.dcf(desc, fields = "Package")[1, 1] else testing_package()
  asNamespace(pkg)
}

.cpd_quality_instance <- function(name, d, ...) {
  ns <- .cpd_quality_ns()
  opts <- ns[[paste0(name, "Options")]]$new(...)
  ns[[paste0(name, "Class")]]$new(options = opts, data = d)
}

test_that("one-digit Benford assessment is stable at decimal decade boundaries", {
  for (ends in list(c(.07, 7), c(.14, 14), c(1.1, 110), c(7, 700))) {
    for (delta in c(-1e-10, 0, 1e-10)) {
      limits <- ends * c(1, 1 + delta)
      x <- 10^seq(log10(limits[1]), log10(limits[2]), length.out = 500)
      x[c(1, 500)] <- limits
      r <- .cpd_quality_ns()$benford(data.frame(x), "x", digits = 1)
      expect_identical(r$summary$asDF$value[6] == "Not assessable", delta < 0)
    }
  }
})

test_that("Benford locale, selection reset, fatal rejection and recovery agree", {
  withr::local_options(list(OutDec = ","))
  d <- data.frame(x = 10^seq(0, 4, length.out = 500))
  a <- .cpd_quality_instance("benford", d, var = "x", digits = 1, showReport = TRUE, showDetails = TRUE)
  expect_no_warning(a$run())
  expect_match(a$results$text$content, "Data range: 1 to 10 000", fixed = TRUE)
  expect_no_match(a$results$text$content, "10,000", fixed = TRUE)
  opt <- a$options$option("var")
  opt$value <- NULL
  a$run()
  r <- a$results
  # the options a new analysis object starts from decide what is visible
  fresh <- .cpd_quality_instance("benford", d, var = NULL)
  fresh$init()
  fresh <- fresh$results
  expect_true(fresh$welcome$visible)
  expect_false(fresh$summary$visible)
  expect_match(r$welcome$content, "<h", fixed = TRUE)
  expect_true(all(is.na(r$summary$asDF$value) | r$summary$asDF$value == ""))
  expect_identical(r$text$content, "")
  expect_identical(r$text2$content, "")
  expect_no_match(r$reportSentence$content, "500")
  expect_null(r$plot$state)
  expect_null(r$digitDistribution$notes$precision)
  expect_equal(r$digitDistribution$rowCount + r$binMembership$rowCount, 0L)
  opt$value <- "x"
  a$.__enclos_env__$private$.data <- d
  a$run()
  expect_equal(r$summary$asDF$value[1], "500")
  shown <- function() list(r$summary$asDF, r$digitDistribution$asDF, r$binMembership$asDF, r$plot$state, r$text$content)
  before <- shown()
  a$.__enclos_env__$private$.data <- data.frame(x = c(0, 1:50))
  expect_error(a$run(), "non-positive")
  expect_identical(shown(), before)   # jamovi greys the previous results under the error
  a$.__enclos_env__$private$.data <- d
  a$run()
  expect_equal(r$summary$asDF$value[1], "500")
})

test_that("categorize R recipe uses recorded values for coded factors and numeric data", {
  f <- factor(c(rep(c("none", "low", "high"), each = 20), NA),
              levels = c("none", "low", "high"))
  attr(f, "values") <- c(10, 40, 80)
  numeric_x <- c(rep(c(10, 40, 80), each = 20), NA)
  for (x in list(f, numeric_x)) {
    d <- data.frame(x)
    r <- .cpd_quality_ns()$categorize(d, "x", method = "equal", nbins = 2, showcode = TRUE)
    expect_equal(r$freqTable$asDF$n[1:2], c(40, 20))
    code <- gsub("<[^>]*>", "", r$rcode$content)
    entities <- c("&lt;" = "<", "&gt;" = ">", "&quot;" = '"', "&#39;" = "'", "&amp;" = "&")
    for (key in names(entities)) code <- gsub(key, entities[[key]], code, fixed = TRUE)
    # Replay only the recipe generated from the fixed synthetic inputs above.
    env <- list2env(list(data = d), parent = baseenv())
    eval(parse(text = code), env)
    expect_equal(env$x, numeric_x)
    expect_equal(env$breaks, c(10, 45, 80))
    expect_identical(as.integer(env$data$x_cat), c(rep(1:2, c(40, 20)), NA_integer_))
  }
})

test_that("categorize preserves manual entry guidance and rejects invalid configured data", {
  d <- data.frame(x = 1:60)
  a <- .cpd_quality_instance("categorize", d, var = "x", method = "manual",
                             breaks = "10,20,30", showsummary = TRUE, showplot = TRUE)
  a$run()
  expect_gt(a$results$freqTable$rowCount, 0L)
  cuts <- a$options$option("breaks")
  cuts$value <- ""
  expect_no_error(a$run())
  expect_equal(a$results$freqTable$rowCount, 0L)
  cuts$value <- "10,20,30"
  a$run()
  shown <- function() list(a$results$plot$state, a$results$freqTable$asDF, a$results$breakpointsTable$asDF,
    lapply(c("rcode", "summaryText", "reportSentence"), function(item) a$results[[item]]$content))
  before <- shown()
  a$.__enclos_env__$private$.data <- data.frame(x = rep(NA_real_, 60))
  expect_error(a$run(), "0 non-missing")
  expect_identical(shown(), before)   # jamovi greys the previous results under the error
  a$.__enclos_env__$private$.data <- d
  expect_no_error(a$run())
  expect_gt(a$results$freqTable$rowCount, 0L)
})

test_that("creatinine flags agree in four units at either side of both bounds", {
  units <- c("mg/dL" = 1, "mg/L" = 10, "umol/L" = 88.4, "mmol/L" = .0884)
  for (unit in names(units)) {
    name <- paste("Creatinine", unit)
    for (edge in c(.2999, .3, .31, 10, 10.4)) {
      x <- c(edge, seq(1, 1.5, length.out = 66)) * units[[unit]]
      d <- stats::setNames(data.frame(x), name)
      r <- do.call(.cpd_quality_ns()$checkdata, list(data = d, var = name, showDistribution = TRUE))
      expect_identical(grepl("1 plausibility check failed", r$qualityText$content),
                       edge < .3 || edge > 10, info = paste(unit, edge))
      expect_equal(r$distribution$asDF$value[1], mean(x), tolerance = 1e-3)
    }
  }
})

test_that("missingness near endpoints remains distinct from exact zero and 100 percent", {
  for (n in c(0L, 1L, 2000L, 2001L)) {
    x <- seq_len(2001L)
    x[seq_len(n)] <- NA
    r <- .cpd_quality_ns()$checkdata(data.frame(x), "x", showSummary = TRUE)
    pct <- if (n == 0) "0.0" else if (n == 2001) "100.0" else if (n == 1) "0.050" else "99.950"
    expect_match(r$missingVals$asDF$value[2], paste0("(", pct, "%)"), fixed = TRUE)
    expected <- paste0(htmltools::htmlEscape(pct), "% missing data (", n, "/2001 cases)")
    expect_match(r$naturalSummary$content, expected, fixed = TRUE)
  }
})

test_that("Little's fit uses only rows informative for the eligible variables", {
  set.seed(1711)
  z <- stats::rnorm(90)
  d <- data.frame(x = z, y = .5 * z + sqrt(.75) * stats::rnorm(90))
  d$y[31:60] <- NA
  d$x[61:90] <- NA
  d$x[31:60] <- d$x[31:60] + .604
  padded <- rbind(d, data.frame(x = rep(NA_real_, 9000), y = NA_real_))
  for (df in list(d, padded)) {
    r <- .cpd_quality_ns()$dataquality(df, c("x", "y"), check_missing = TRUE)
    # Independent bivariate conditional-moments EM, tolerance 1e-12, p = .05033984.
    expect_match(r$text$content, "chi-square = 5.98, df = 2, p = 0.0503, missing patterns = 3",
                 fixed = TRUE)
    expect_match(r$text$content, "does not reject")
    expect_match(r$text$content, "Test N = 90", fixed = TRUE)
    expect_equal(r$qualitySummary$asDF$n, rep(nrow(df), 2))
    expect_equal(r$qualitySummary$asDF$missing, rep(nrow(df) - 60, 2))
  }
})

test_that("quality summary row keys exactly match the current selection and order", {
  d <- data.frame(A = 1:60, B = 60:1, C = rep(1:3, 20))
  a <- .cpd_quality_instance("dataquality", d, vars = c("A", "B"))
  selection <- a$options$option("vars")
  for (vars in list(c("A", "B"), "B", c("B", "C"), c("A", "B"), c("B", "A"))) {
    selection$value <- vars
    a$.__enclos_env__$private$.data <- d
    a$run()
    expect_identical(a$results$qualitySummary$asDF$variable, vars)
  }
})

test_that("row duplication uses a single missing key for numeric NA and NaN", {
  for (x in list(c(rep(NA_real_, 4), 1), c(NA_real_, NaN, NA_real_, NaN, 1))) {
    r <- .cpd_quality_ns()$dataquality(data.frame(x, y = "a"), c("x", "y"),
                                       check_duplicates = TRUE, row_level_duplicates = TRUE)
    expect_match(r$text$content, "Duplicate rows: 3 ", fixed = TRUE)
    expect_match(r$text$content, "&lt;NA&gt;||a (n=4)", fixed = TRUE)
    expect_equal(r$qualitySummary$asDF$missing[1], 4)
  }
})

test_that("configured fatal inputs fail through jamovi's noThrow handler", {
  for (name in c("benford", "categorize")) {
    d <- data.frame(x = 10^seq(0, 4, length.out = 100))
    a <- .cpd_quality_instance(name, d, var = "x")
    a$run(noThrow = TRUE)
    expect_identical(a$status, "complete")
    before <- a$results$plot$state
    expect_false(is.null(before))
    a$.__enclos_env__$private$.data <- data.frame(x = rep(NA_real_, 100))
    a$run(noThrow = TRUE)
    expect_true(a$errored)
    expect_identical(a$status, "error")
    expect_identical(a$results$plot$state, before)
  }
})

test_that("serialized cleared Benford results and changed quality rows restore without old data", {
  skip_if_not_installed("RProtoBuf")
  if (is.null(getFromNamespace("RProtoBuf_new", "jmvcore"))) {
    testthat::local_mocked_bindings(
      RProtoBuf_new = RProtoBuf::new,
      RProtoBuf_serialize = RProtoBuf::serialize,
      RProtoBuf_read = RProtoBuf::read,
      .package = "jmvcore"
    )
  }
  getFromNamespace("initProtoBuf", "jmvcore")()
  restore <- function(name, d, ...) {
    a <- .cpd_quality_instance(name, d, ...)
    selection <- if (name == "benford") "var" else "vars"
    opt <- a$options$option(selection)
    current <- opt$value
    opt$value <- if (name == "benford") "x" else c("x", "y")
    a$.__enclos_env__$private$.data <- d
    a$run()
    opt$value <- current
    a$.__enclos_env__$private$.data <- d
    a$run()
    saved <- a$results$asProtoBuf(
      status = RProtoBuf::P("jamovi.coms.AnalysisStatus")$ANALYSIS_COMPLETE,
      includeState = TRUE
    )
    expect_gt(length(RProtoBuf::serialize(saved, NULL)), 0L)
    b <- .cpd_quality_instance(name, d, ...)
    b$init()
    b$results$fromProtoBuf(saved, character(), character())
    b$results
  }
  d <- data.frame(x = 10^seq(0, 4, length.out = 100), y = 1:100)
  r <- restore("benford", d, var = NULL)
  expect_null(r$plot$state)
  expect_true(all(is.na(r$summary$asDF$value) | r$summary$asDF$value == ""))
  expect_no_match(r$reportSentence$content, "100 observations", fixed = TRUE)
  q <- restore("dataquality", d, vars = "y")
  expect_identical(q$qualitySummary$asDF$variable, "y")
  expect_equal(q$qualitySummary$asDF$n, 100)
})
