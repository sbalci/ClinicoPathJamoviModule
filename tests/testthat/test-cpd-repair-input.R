# Resolve the installed package from the tree under test, never from the search path.
.cpd_input_get <- local({
  path <- testthat::test_path("..", "..", "DESCRIPTION")
  pkg <- if (file.exists(path)) read.dcf(path, "Package")[1L] else testthat::testing_package()
  stopifnot(is.character(pkg), length(pkg) == 1L, !is.na(pkg), nzchar(pkg))
  function(name) get(name, envir = asNamespace(pkg), inherits = FALSE)
})

test_that("one explicit frequency source must match the active dataset weights", {
  same <- .cpd_input_get(".descriptivesSameWeights")
  d <- data.frame(w = c(1L, 3L, NA_integer_), other = c(1L, 3L, NA_integer_))
  expect_true(same(d, "w"))
  attr(d, "jmv-weights") <- c(1, 3, NA)
  expect_true(same(d, NULL))
  expect_true(same(d, "w"))
  expect_false(same(d, "absent"))
  attr(d, "jmv-weights-name") <- "w"
  expect_false(same(d, "other"))
  expect_true(same(d, "w"))
  attr(d, "jmv-weights") <- c(1, 3, 0)
  expect_false(same(d, "w"))
  attr(d, "jmv-weights") <- c(1, 3, NaN)
  expect_false(same(d, "w"))
  attr(d, "jmv-weights") <- 1
  expect_false(same(d, "w"))
})

test_that("clearing and restoring variables preserves selected input and computed results", {
  d <- data.frame(x = c(1:59, 400), y = rep(c(1, 4, 9), 20))
  for (nm in c("dataquality", "outlierdetection", "summarydata", "alluvial", "vartree")) {
    dat <- if (nm %in% c("alluvial", "vartree")) {
      data.frame(x = factor(rep(c("a", "b"), 30)), y = factor(d$y))
    } else d
    opts <- .cpd_input_get(paste0(nm, "Options"))$new(vars = names(dat))
    a <- .cpd_input_get(paste0(nm, "Class"))$new(options = opts, data = dat)
    a$run()
    original <- a$data
    expect_equal(nrow(original), 60L, info = nm)
    selection <- opts$option("vars")
    selection$value <- NULL
    a$run()
    expect_equal(a$data, original, info = nm)
    selection$value <- names(dat)
    a$run()
    expect_equal(a$data, original, info = nm)
    expect_false(a$errored, info = nm)
    if (nm == "outlierdetection") {
      expect_true(a$results$outlier_summary$visible)
      expect_match(a$results$outlier_summary$content, "60")
    } else if (nm == "dataquality") {
      expect_equal(a$results$qualitySummary$asDF$n, c(60, 60))
    }
  }
})

test_that("the Benford and MCAR tables keep long explanations in wrapping notes", {
  b <- .cpd_input_get("benford")(data = data.frame(x = 10^seq(0, 5, length.out = 500)),
                                 var = "x", digits = 1)$summary
  expect_lte(max(nchar(b$asDF$interpretation)), 150)
  expect_match(b$notes$assessment$note, "sampling noise")
  expect_match(b$notes$mantissa$note, "mantissa")
  check <- .cpd_input_get("checkdata")
  d <- data.frame(x = rep(c(NA_real_, 1:8), 5))
  on <- check(data = d, var = "x", showPatterns = TRUE, mcarTest = TRUE)$patterns
  off <- check(data = d, var = "x", showPatterns = TRUE, mcarTest = FALSE)$patterns
  expect_match(on$notes$mcar$note, "Multi-Variable Visual Quality")
  expect_null(off$notes$mcar)
  expect_lt(nchar(on$asDF$description[grepl("MCAR", on$asDF$pattern)]), 120)
})
