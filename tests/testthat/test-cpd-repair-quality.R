library(testthat)

# Run against the owning package only, in either the source or installed layout.
.cpd_quality_get <- function(name) {
  desc <- file.path("..", "..", "DESCRIPTION")
  pkg <- if (file.exists(desc)) read.dcf(desc, fields = "Package")[1, 1] else testthat::testing_package()
  if (length(pkg) != 1L || is.na(pkg) || !nzchar(pkg)) stop("No test package specified")
  get(name, envir = asNamespace(pkg), inherits = FALSE)
}

.cpd_quality_run <- function(name, d, ...) {
  do.call(.cpd_quality_get(name), c(list(data = d), list(...)))
}

test_that("Little's test is invariant to late missing columns and refuses mask overflow", {
  set.seed(223)
  d <- data.frame(matrix(stats::rnorm(200 * 33), 200))
  d[1:30, 32] <- NA
  d[31:60, 33] <- NA
  d[1:30, 1] <- d[1:30, 1] + .5
  d[31:60, 1] <- d[31:60, 1] - .5
  run <- function(x) .cpd_quality_run("dataquality", x, vars = names(x), check_missing = TRUE)
  # Independent MVN EM fit grouped on the unencoded observation masks gives
  # chi-square 68.039517 and df = 33 + 32 + 32 - 33 for these three patterns.
  expected <- sprintf("chi-square = 68.04, df = 64, p = %.4f, missing patterns = 3",
                      stats::pchisq(68.039517, 64, lower.tail = FALSE))
  for (x in list(d, d[c(32:33, 1:31)])) {
    expect_no_warning(r <- run(x))
    expect_match(r$text$content, expected, fixed = TRUE)
  }

  # norm adds one to the mask. With 31 incomplete variables the all-set
  # pattern overflows only when there is an observed 32nd variable. With
  # 32 incomplete variables, even one missing value in bit 32 overflows.
  d[1, 1:31] <- NA
  d[1, 32] <- 0
  d[2:30, 32] <- 1:29
  for (p in 32:33) {
    expect_no_warning(r <- run(d[seq_len(p)]))
    expect_match(r$text$content, "cannot encode", fixed = TRUE)
    for (item in c("text", "summary", "recommendations")) {
      expect_no_match(r[[item]]$content, "chi-square =|evidence against the MCAR|does not reject")
    }
  }
  # Without the observed column that row is entirely missing and omitted.
  expect_no_warning(blank <- run(d[1:31]))
  expect_no_match(blank$text$content, "cannot encode")
  d[1, 31] <- 0
  d[2, 31] <- NA
  expect_no_warning(r <- run(d[1:31]))
  expect_match(r$text$content, "chi-square =", fixed = TRUE)
})

test_that("single-variable MCAR guidance directs users to the guarded multivariable test", {
  d <- data.frame(x = c(1:30, rep(NA, 10)))
  r <- .cpd_quality_run("checkdata", d, var = "x", mcarTest = TRUE, showPatterns = TRUE)
  patterns <- r$patterns$asDF
  explanation <- patterns$description[grepl("MCAR", patterns$pattern, ignore.case = TRUE)]
  note <- r$patterns$notes$mcar$note
  expect_length(explanation, 1L)
  expect_match(explanation, "Little's test is multivariate", fixed = TRUE)
  expect_match(note, "Multi-Variable Visual Quality", fixed = TRUE)
  expect_match(note, "Missing value analysis", fixed = TRUE)
  expect_match(gsub("[[:space:]]+", " ", r$qualityText$content), note, fixed = TRUE)
  expect_no_match(r$qualityText$content, "naniar::mcar_test", fixed = TRUE)
})

test_that("blank labels are missing, literal NA labels are observed, matching visits are reviewed", {
  labels <- c("Positive", " ", "", NA, "NA", "Negative")
  for (x in list(labels, factor(labels), addNA(ordered(labels)))) {
    d <- data.frame(x = x, id = rep(1L, 6))
    one <- .cpd_quality_run("checkdata", d, var = "x")
    multi <- .cpd_quality_run("dataquality", d, vars = names(d), check_missing = TRUE,
                              check_duplicates = TRUE, row_level_duplicates = TRUE)
    expect_identical(one$missingVals$asDF$value[2], "3 (50.0%)")
    expect_equal(multi$qualitySummary$asDF$missing[1], 3)
    expect_equal(multi$qualitySummary$asDF$unique[1], 3)
    expect_match(multi$text$content, "Complete cases: 3/6", fixed = TRUE)
    expect_match(multi$text$content, "Duplicate rows: 2 ", fixed = TRUE)
    expect_match(multi$recommendations$content, "study key", fixed = TRUE)
    expect_match(multi$recommendations$content, "unit of observation", fixed = TRUE)
    expect_no_match(multi$recommendations$content, "Merge records")
  }
})

test_that("explicit units override heuristics while the measurement scale is preserved", {
  check <- function(name, x) {
    d <- stats::setNames(data.frame(x), name)
    .cpd_quality_run("checkdata", d, var = name, showPatterns = TRUE, showDistribution = TRUE)
  }
  for (nm in c("Age (hours)", "Age_hr", "Age (minutes)", "Height (mm)", "Creatinine (mg/mL)")) {
    r <- check(nm, 125:160)
    expect_match(r$qualityText$content, "Not assessed.*unit")
    expect_no_match(r$qualityText$content, "1 plausibility check failed")
  }
  for (nm in c("Height (m)", "Height (meters)", "Height in metres")) {
    expect_match(check(nm, 125:160)$qualityText$content, "1 plausibility check failed")
  }
  expect_match(check("Height in centimetres", 1:2)$qualityText$content, "1 plausibility check failed")
  for (x in list(11:15, 125:160, c(3, 100, 15:30))) {
    a <- check("Creatinine (mg/L)", x)
    b <- check("Creatinine (mg/dL)", x / 10)
    expect_equal(a$distribution$asDF$value[1], mean(x), tolerance = 1e-4)
    for (r in list(a, b)) {
      expect_identical(grepl("1 plausibility check failed", r$qualityText$content),
                       any(x < 3 | x > 100))
    }
  }
})

test_that("a clinical failure cannot coexist with an all-clear or a size-only explanation", {
  for (age in list(121:150, 121:129)) {
    r <- .cpd_quality_run("checkdata", data.frame(Age = age), var = "Age", showSummary = TRUE)
    expect_match(r$naturalSummary$content, "Clinical plausibility checks that failed: 1")
    expect_no_match(r$naturalSummary$content, "No issue was found|not by problems found")
    expect_no_match(r$qualityText$content, "No issue was found")
  }
})

test_that("a fully missing field does not trigger generic imputation advice or leave stale notes", {
  d <- data.frame(Age = 21:80)
  opts <- .cpd_quality_get("checkdataOptions")$new(var = "Age", showDistribution = TRUE,
                                                   showSummary = TRUE)
  a <- .cpd_quality_get("checkdataClass")$new(options = opts, data = d)
  a$init()
  a$run()
  a$.__enclos_env__$private$.data <- data.frame(Age = rep(NA_real_, 60))
  a$run()
  expect_match(a$results$distribution$notes$notComputable$note, "this variable has 0")
  expect_no_match(a$results$qualityText$content, "imputation")
  expect_match(a$results$qualityText$content, "source records")
  a$.__enclos_env__$private$.data <- d
  a$run()
  expect_equal(a$results$distribution$asDF$value[1], 50.5)
  expect_null(a$results$distribution$notes$notComputable)
  multi <- .cpd_quality_run("dataquality", data.frame(x = rep(NA_real_, 60)), vars = "x",
                            check_missing = TRUE)
  expect_no_match(multi$recommendations$content, "mice::mice|multiple imputation")
})

test_that("interval flags and drivers do not depend on a column named Row", {
  run <- function(d, method) {
    .cpd_quality_run("outlierdetection", d, vars = names(d), method_category = "univariate",
                     univariate_methods = method, confidence_level = .95, show_visualization = TRUE)
  }
  for (method in c("eti", "hdi")) {
    for (k in 1:2) {
      d <- data.frame(marker = 1:100, y = c(50:100, 1:49))[seq_len(k)]
      ref <- run(d, method)
      names(d)[1] <- "Row"
      candidate <- run(d, method)
      expect_equal(candidate$plot$state$score, ref$plot$state$score)
      tab <- candidate$outlier_table$asDF
      expect_equal(sort(tab$Row), sort(ref$outlier_table$asDF$Row))
      expect_true(any(grepl("Row (", tab$Driven.by, fixed = TRUE)))
      if (method == "eti") expect_equal(nrow(tab), 6L * k)
    }
  }
})

test_that("sample scores describe only sampled rows and the full count can be smaller", {
  set.seed(123)
  ix <- sample(1050, 100)
  x <- seq(-5, 5, length.out = 1050)
  x[ix] <- c(3.4, seq(-1, 1, length.out = 99))
  run <- function(k) .cpd_quality_run(
    "outlierdetection", data.frame(x), vars = "x", method_category = "univariate",
    univariate_methods = "zscore", sampleThreshold = 1000, sampleSize = k,
    seed = 123, show_visualization = TRUE
  )
  sample_result <- run(100)
  expect_equal(sum(sample_result$plot$state$score), 1)
  expect_equal(sum(run(1050)$plot$state$score), 0)
  expect_no_match(sample_result$outlier_summary$content, "lower bound")
  expect_match(sample_result$outlier_summary$content, "more or fewer")
})

test_that("the Benford span threshold includes exactly 100-fold at every scale", {
  for (k in c(1, 6, 100)) {
    for (ratio in c(99.99999999, 100, 100.00000001)) {
      x <- k * 10^seq(0, log10(ratio), length.out = 500)
      x[500] <- k * ratio
      r <- .cpd_quality_run("benford", data.frame(x), var = "x", digits = 1)
      expect_identical(r$summary$asDF$value[6] == "Not assessable", ratio < 100)
    }
  }
})
