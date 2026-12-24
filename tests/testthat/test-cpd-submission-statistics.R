.submission_stat <- local({
  path <- testthat::test_path("..", "..", "DESCRIPTION")
  pkg <- if (file.exists(path)) read.dcf(path, "Package")[1L] else testthat::testing_package()
  stopifnot(is.character(pkg), length(pkg) == 1L, !is.na(pkg), nzchar(pkg))
  function(name) get(name, envir = asNamespace(pkg), inherits = FALSE)
})

test_that("narrative p-values preserve the decision at nonstandard significance levels", {
  opts <- .submission_stat("chisqposttestOptions")$new(rows = "r", cols = "c")
  obj <- .submission_stat("chisqposttestClass")$new(
    options = opts, data = expand.grid(r = LETTERS[1:2], c = letters[1:2]))
  fmt <- obj$.__enclos_env__$private$.fmtPval
  for (a in c(.001, .0051, .04998, .05, .09971)) {
    for (p in c(a - 1e-8, a, a + 1e-8, a + 1e-5)) {
      txt <- fmt(p, a)
      printed <- as.numeric(sub("^[=<>] ", "", txt))
      expect_identical(startsWith(txt, "<") || printed < a, p < a, info = txt)
    }
  }
  d <- expand.grid(r = LETTERS[1:2], c = letters[1:2])
  d$f <- c(5, 22, 21, 19)
  fit <- .submission_stat("chisqposttest")(d, "r", "c", "f", sig = .0051,
      showClinicalSummary = TRUE, copyReadySentences = TRUE, exportResults = TRUE)
  p <- stats::chisq.test(matrix(d$f, 2L), correct = FALSE)$p.value
  expect_equal(fit$chisqTable$asDF$p, p)
  expect_gt(p, .0051)
  for (s in c(fit$clinicalSummary$content, fit$reportSentences$content)) {
    m <- regmatches(s, regexec("p = ([0-9.]+)", s))[[1]]
    expect_true(length(m) == 2L && as.numeric(m[2]) >= .0051)
  }
  expect_length(gregexpr("The effect size was", fit$clinicalSummary$content)[[1]], 1L)
  expect_match(fit$clinicalSummary$content, "The effect size was")
})

test_that("standard Z flags, scores and drivers survive changes in origin and units", {
  detect <- .submission_stat("outlierdetection")
  x <- c(rep(c(0, 2, 4, 6, 8, 10), 5), 20)
  for (v in list(x, x + 1e16, c(1:30, 80) * 1e-200, c(1:30, 80) * 1e200)) {
    y <- (v - min(v)) / max(v - min(v))
    z <- abs(y - mean(y)) / sqrt(sum((y - mean(y))^2) / (length(y) - 1))
    fit <- detect(data.frame(marker = v), "marker", method_category = "univariate",
                  univariate_methods = "zscore", show_visualization = TRUE)
    expect_equal(fit$plot$state$score, as.numeric(z > 3.29))
    tab <- fit$outlier_table$asDF
    expect_equal(as.integer(tab$Row), which(z > 3.29))
    expect_true(any(grepl("marker", unlist(tab))))
    expect_equal(tab$Distance_Zscore, z[31])
  }
})

test_that("outlier screening rejects a configured analysis with zero rows", {
  analyse <- .submission_stat("outlierdetection")
  expect_error(analyse(data.frame(x = numeric()), "x"), "no rows")
  expect_error(analyse(data.frame(x = rep(1, 50)), "x"), "constant")
})
