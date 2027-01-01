# Release 1.2.0 review, group "detect": benford, outlierdetection, categorize.
# One test per defect. Every oracle is computed here in base R.

# Source tree: the local DESCRIPTION. R CMD check runs the installed tests, which have none.
.rel_pkg <- local({
    d <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(d)) as.character(read.dcf(d, "Package")[1L]) else testthat::testing_package()
})
stopifnot(is.character(.rel_pkg), length(.rel_pkg) == 1L, nzchar(.rel_pkg))
.rel_get <- function(name) get(name, envir = asNamespace(.rel_pkg), inherits = FALSE)

# Visible native notices of a results object: text and severity (1 = strong warning).
.rel_notices <- function(res) {
  items <- res$items
  nms <- grep("^\\.notice", names(items), value = TRUE)
  out <- list(text = character(0), type = integer(0))
  for (nm in nms) {
    it <- items[[nm]]
    if (!isTRUE(it$visible)) next
    priv <- it$.__enclos_env__$private
    out$text <- c(out$text, paste(as.character(priv$.content), collapse = " "))
    out$type <- c(out$type, as.integer(priv$.type))
  }
  out
}
.rel_strip <- function(html) gsub("\\s+", " ", gsub("<[^>]+>", " ", html))
.rel_bf_row <- function(res, pattern) {
  s <- res$summary$asDF
  s[grepl(pattern, s$statistic, fixed = TRUE), , drop = FALSE]
}

# ---- benford ---------------------------------------------------------------------------------

test_that("benford: values recorded with one significant digit are not read as a 2-digit departure", {
  benford <- .rel_get("benford")
  set.seed(31)
  truth <- rlnorm(800, log(4), 1.6)
  psa <- round(truth, 1)
  psa <- psa[psa > 0]

  # Oracle: a value with one significant digit has no second digit. Under Benford's Law at
  # most P(second digit = 0) of the values can look like that.
  n <- length(psa)
  n_short <- sum(signif(psa, 1) == psa)
  allowed <- sum(log10(1 + 1 / (10 * (1:9))))
  expect_equal(allowed, 0.1197, tolerance = 1e-3)
  expect_gt(n_short, stats::qbinom(0.999, n, allowed))

  r2 <- benford(data = data.frame(PSA = psa), var = "PSA", digits = 2, showReport = TRUE)
  expect_identical(.rel_bf_row(r2, "Assessment")$value, "Not assessable at this digit count")
  nt <- .rel_notices(r2)
  hit <- grepl("Recorded precision too low", nt$text, fixed = TRUE)
  expect_true(any(hit))
  expect_identical(nt$type[hit][1], 1L)
  expect_match(nt$text[hit][1], sprintf("%d of %d values (%.1f percent)", n_short, n, 100 * n_short / n),
               fixed = TRUE)
  expect_match(nt$text[hit][1], "Use 1-digit analysis", fixed = TRUE)
  expect_match(.rel_strip(r2$reportSentence$content), "Not assessable at this digit count", fixed = TRUE)
  # the tables stay, with the caveat
  expect_gt(nrow(r2$digitDistribution$asDF), 0L)
  notes <- vapply(r2$digitDistribution$.__enclos_env__$private$.notes, function(z) as.character(z$note), "")
  expect_true(any(grepl("counted here as zeros", notes, fixed = TRUE)))

  # the same values at 1 digit, and the unrounded values at 2 digits, are assessed
  r1 <- benford(data = data.frame(PSA = psa), var = "PSA", digits = 1)
  expect_identical(.rel_bf_row(r1, "Assessment")$value, "No departure detected")
  rt <- benford(data = data.frame(PSA = truth), var = "PSA", digits = 2)
  expect_identical(.rel_bf_row(rt, "Assessment")$value, "No departure detected")
  expect_false(any(grepl("Recorded precision", .rel_notices(rt)$text, fixed = TRUE)))

  # whole-number counts: a third of them are below 10
  set.seed(5)
  cnt <- floor(10^runif(600, 0, 3.5))
  expect_gt(mean(cnt < 10), 0.25)
  rc2 <- benford(data = data.frame(cnt = cnt), var = "cnt", digits = 2)
  expect_identical(.rel_bf_row(rc2, "Assessment")$value, "Not assessable at this digit count")
  rc1 <- benford(data = data.frame(cnt = cnt), var = "cnt", digits = 1)
  expect_identical(.rel_bf_row(rc1, "Assessment")$value, "No departure detected")
})

test_that("benford: the marginal MAD band gives one verdict in the Assessment row and its sentence", {
  benford <- .rel_get("benford")
  counts <- c(327L, 194L, 136L, 85L, 68L, 58L, 50L, 43L, 39L)
  set.seed(7)
  vals <- unlist(lapply(1:9, function(dg)
    (dg + runif(counts[dg], 0.05, 0.95)) * 10^sample(0:3, counts[dg], TRUE)))

  # Oracle: first-digit MAD in Nigrini's marginal band (0.012, 0.015], chi-square p above 0.05
  first <- floor(vals / 10^floor(log10(vals)))
  p_exp <- log10(1 + 1 / (1:9))
  obs <- tabulate(first, 9)
  mad <- mean(abs(obs / length(vals) - p_exp))
  expect_gt(mad, 0.012)
  expect_lte(mad, 0.015)
  p_chi <- stats::pchisq(sum((obs - length(vals) * p_exp)^2 / (length(vals) * p_exp)), 8, lower.tail = FALSE)
  expect_gt(p_chi, 0.05)

  r <- benford(data = data.frame(v = vals), var = "v", digits = 1)
  row <- .rel_bf_row(r, "Assessment")
  expect_identical(row$value, "Departure detected")
  expect_false(grepl("marginally acceptable conformity to Benford", row$interpretation, fixed = TRUE))
  expect_match(row$interpretation, "reports as a departure", fixed = TRUE)
  expect_match(row$interpretation, sprintf("p = %.4f", p_chi), fixed = TRUE)
})

test_that("benford: 1-digit analysis is not advised to switch to 1-digit analysis", {
  benford <- .rel_get("benford")
  set.seed(2)
  x <- 10^runif(500, 0, 4)
  # the report sentence, and the note below the summary table that every reader sees
  said <- function(digits) {
    r <- benford(data = data.frame(x = x), var = "x", digits = digits, showReport = TRUE)
    note <- r$summary$notes$reading$note
    expect_match(.rel_strip(r$reportSentence$content), note, fixed = TRUE)
    note
  }
  s1 <- said(1)
  expect_match(s1, "observations are needed for 1-digit analysis", fixed = TRUE)
  expect_false(grepl("switch to 1-digit", s1, fixed = TRUE))
  s2 <- said(2)
  expect_match(s2, "switch to 1-digit", fixed = TRUE)
})

test_that("benford: an expected count below one is not printed as 1.00", {
  benford <- .rel_get("benford")
  set.seed(3)
  x <- 10^runif(229, 0, 4)
  min_expected <- 229 * log10(1 + 1 / 99)
  expect_lt(min_expected, 1)
  expect_identical(sprintf("%.2f", min_expected), "1.00")   # what plain rounding prints
  r <- benford(data = data.frame(x = x), var = "x", digits = 2)
  txt <- .rel_bf_row(r, "Assessment")$interpretation
  expect_match(txt, "expected counts below one", fixed = TRUE)
  expect_match(txt, "smallest expected count is 0.99", fixed = TRUE)
  expect_false(any(grepl("expected count is 1.00", .rel_notices(r)$text, fixed = TRUE)))
})

test_that("benford: the bin-membership count is not labelled as flagged observations", {
  benford <- .rel_get("benford")
  set.seed(11)
  x <- 10^runif(500, 0, 4)
  r <- benford(data = data.frame(x = x), var = "x", digits = 1)
  stat <- as.character(r$summary$asDF$statistic)
  expect_false(any(grepl("Flagged", stat, fixed = TRUE)))
  row <- .rel_bf_row(r, "Observations in Most-Deviating Bins")
  expect_identical(nrow(row), 1L)
  # Oracle: observations in the two first-digit bins with the largest |observed - expected|
  first <- floor(x / 10^floor(log10(x)))
  obs <- tabulate(first, 9)
  top2 <- utils::head(order(abs(obs - 500 * log10(1 + 1 / (1:9))), decreasing = TRUE), 2)
  expect_identical(as.integer(sub(" .*", "", row$value)), as.integer(sum(obs[top2])))
})

# ---- outlierdetection ------------------------------------------------------------------------

test_that("outlierdetection: the default composite names a row that only Mahalanobis distance flags", {
  outlierdetection <- .rel_get("outlierdetection")
  set.seed(21)
  n <- 300
  z1 <- rnorm(n)
  z2 <- 0.95 * z1 + sqrt(1 - 0.95^2) * rnorm(n)
  d <- data.frame(Height = 170 + 9 * z1, Weight = 72 + 12 * z2)
  d$Height[42] <- 170 + 9 * 2.2     # tall and very light: each value is ordinary on its own
  d$Weight[42] <- 72 - 12 * 2.2

  # Oracle: row 42 is far outside jointly and inside every per-variable rule
  d2 <- stats::mahalanobis(d, colMeans(d), stats::cov(d))
  expect_gt(d2[42], stats::qchisq(0.999, 2))
  rz <- vapply(d, function(v) abs(v[42] - stats::median(v)) / stats::mad(v), numeric(1))
  expect_true(all(rz < 3.29))
  inside <- vapply(d, function(v) {
    q <- stats::quantile(v, c(0.25, 0.75)); k <- 1.7 * (q[2] - q[1])
    v[42] >= q[1] - k && v[42] <= q[2] + k
  }, logical(1))
  expect_true(all(inside))

  r <- outlierdetection(data = d, vars = c("Height", "Weight"))
  expect_false(42 %in% as.integer(r$outlier_table$asDF$Row))        # the vote itself is unchanged
  nt <- .rel_notices(r)$text
  hit <- grepl("Unusual only in combination", nt, fixed = TRUE)
  expect_true(any(hit))
  expect_match(nt[hit][1], "1 observation is flagged by Mahalanobis distance", fixed = TRUE)
  expect_match(nt[hit][1], "Multivariate method category or lower the composite threshold to 0.33", fixed = TRUE)
  expect_match(.rel_strip(r$outlier_summary$content), "at least 2 of the 3 methods flag it", fixed = TRUE)

  # at the threshold the notice names, the row is listed and the notice is gone
  r33 <- outlierdetection(data = d, vars = c("Height", "Weight"), composite_threshold = 0.33)
  expect_true(42 %in% as.integer(r33$outlier_table$asDF$Row))
  expect_false(any(grepl("Unusual only in combination", .rel_notices(r33)$text, fixed = TRUE)))

  # no such row, no notice
  set.seed(4)
  clean <- data.frame(a = rnorm(200), b = rnorm(200))
  d2c <- stats::mahalanobis(clean, colMeans(clean), stats::cov(clean))
  expect_false(any(d2c > stats::qchisq(0.999, 2)))
  rc <- outlierdetection(data = clean, vars = c("a", "b"))
  expect_false(any(grepl("Unusual only in combination", .rel_notices(rc)$text, fixed = TRUE)))
})

test_that("outlierdetection: the equal-tailed interval says when its flags are the extremes by construction", {
  outlierdetection <- .rel_get("outlierdetection")
  set.seed(1)
  e <- data.frame(a = rnorm(300), b = rexp(300), c = runif(300))
  # Oracle: at 0.999 with n = 300 the type-7 quantiles fall inside the outermost gaps
  for (v in e) {
    q <- stats::quantile(v, c(0.0005, 0.9995), type = 7)
    s <- sort(v)
    expect_true(q[1] > s[1] && q[1] < s[2] && q[2] < s[300] && q[2] > s[299])
  }
  extremes <- sort(unique(unlist(lapply(e, function(v) c(which.min(v), which.max(v))))))
  needed <- 2L
  while (ceiling(round(0.0005 * (needed - 1), 9)) < 2) needed <- needed + 1L
  expect_identical(needed, 2002L)

  r <- outlierdetection(data = e, vars = c("a", "b", "c"),
                        method_category = "univariate", univariate_methods = "eti")
  expect_identical(sort(as.integer(r$outlier_table$asDF$Row)), extremes)
  nt <- .rel_notices(r)
  hit <- grepl("minimum and maximum by construction", nt$text, fixed = TRUE)
  expect_true(any(hit))
  expect_identical(nt$type[hit][1], 1L)
  expect_match(nt$text[hit][1], "only from 2002 observations", fixed = TRUE)

  # above that sample size the general wording applies
  set.seed(9)
  big <- outlierdetection(data = data.frame(a = rnorm(2500)), vars = "a",
                          method_category = "univariate", univariate_methods = "eti")
  expect_false(any(grepl("by construction", .rel_notices(big)$text, fixed = TRUE)))

  # and the HDI error no longer sends the user to the equal-tailed interval at that sample size
  err <- tryCatch(outlierdetection(data = data.frame(a = e$a), vars = "a",
                                   method_category = "univariate", univariate_methods = "hdi"),
                  error = function(cnd) conditionMessage(cnd))
  expect_type(err, "character")
  expect_match(err, "Robust Z-score or IQR method", fixed = TRUE)
  expect_false(grepl("Equal-tailed interval or", err, fixed = TRUE))
})

test_that("outlierdetection: linearly dependent variables are rejected with the cause named", {
  outlierdetection <- .rel_get("outlierdetection")
  set.seed(8)
  a <- rnorm(100)
  d <- data.frame(a = a, b = 2 * a + 1, c = rnorm(100))
  expect_lt(qr(stats::cor(d))$rank, 3L)
  err <- tryCatch(outlierdetection(data = d, vars = c("a", "b", "c")),
                  error = function(cnd) conditionMessage(cnd))
  expect_type(err, "character")
  expect_match(err, "b can be computed exactly from the other selected variables", fixed = TRUE)
  expect_false(grepl("singular|Lapack|dgesv", err))
  # strongly but not exactly related variables still run
  d$b <- a + rnorm(100, 0, 0.05)
  expect_gt(abs(stats::cor(d$a, d$b)), 0.99)
  expect_s3_class(outlierdetection(data = d, vars = c("a", "b", "c")), "Group")
})

test_that("outlierdetection: a two-method composite says that either method is enough", {
  outlierdetection <- .rel_get("outlierdetection")
  set.seed(12)
  d <- data.frame(x = c(rnorm(150), 9))
  r <- outlierdetection(data = d, vars = "x")
  expect_match(.rel_strip(r$outlier_summary$content), "any 1 of the 2 methods flags it", fixed = TRUE)
})

test_that("outlierdetection: the IQR rule on a variable that is mostly one value carries a warning", {
  outlierdetection <- .rel_get("outlierdetection")
  # More than half and at most two thirds tied: the rule runs with a warning. Above two
  # thirds it is refused (follow-up test file).
  set.seed(6)
  zi <- data.frame(x = c(rep(0, 120), rexp(80)))
  expect_identical(stats::mad(zi$x), 0)
  expect_gt(stats::IQR(zi$x), 0)
  q <- stats::quantile(zi$x, c(0.25, 0.75), names = FALSE)
  oracle <- which(zi$x < q[1] - 1.7 * diff(q) | zi$x > q[2] + 1.7 * diff(q))
  r <- outlierdetection(data = zi, vars = "x", method_category = "univariate", univariate_methods = "iqr")
  expect_identical(sort(as.integer(r$outlier_table$asDF$Row)), oracle)
  nt <- .rel_notices(r)$text
  expect_true(any(grepl("Heavily tied values: more than half of the observations of x share one value",
                        nt, fixed = TRUE)))
  # an ordinary variable carries no such warning
  set.seed(6)
  ok <- outlierdetection(data = data.frame(x = rnorm(200)), vars = "x",
                         method_category = "univariate", univariate_methods = "iqr")
  expect_false(any(grepl("Heavily tied", .rel_notices(ok)$text, fixed = TRUE)))
})

# ---- categorize ------------------------------------------------------------------------------

test_that("categorize: large non-round break points are labelled without spurious decimals", {
  categorize <- .rel_get("categorize")
  set.seed(7)
  plt <- round(rnorm(120, 250000, 60000) / 1000) * 1000
  m <- mean(plt); s <- stats::sd(plt)
  br <- c(min(plt), m - s, m, m + s, max(plt))
  expect_true(all(diff(br) > 0))
  oracle <- c(sprintf("[%.1f, %.1f]", br[1], br[2]),
              sprintf("(%.1f, %.1f]", br[2:4], br[3:5]))
  oracle_n <- as.integer(table(cut(plt, br, include.lowest = TRUE)))

  r <- categorize(data = data.frame(Platelets = plt), var = "Platelets", method = "meansd",
                  showsummary = TRUE, showplot = FALSE)
  ft <- r$freqTable$asDF
  expect_identical(as.character(ft$range), oracle)
  expect_identical(as.character(ft$category), oracle)
  expect_identical(as.integer(ft$n), oracle_n)
  expect_false(grepl("[0-9]\\.[0-9]{3,}", .rel_strip(r$reportSentence$content)))

  # short decimal cut-offs are still shown exactly
  r2 <- categorize(data = data.frame(x = c(1.1, 1.25, 2, 2.5, 3.75, 4, 5, 6)), var = "x",
                   method = "manual", breaks = "1.25, 3.75", showplot = FALSE)
  expect_identical(as.character(r2$freqTable$asDF$range), c("[1.10, 1.25]", "(1.25, 3.75]", "(3.75, 6.00]"))
})

test_that("categorize: the report sentence names the all-rows denominator when rows are out of range", {
  categorize <- .rel_get("categorize")
  v <- c(0, 1, 2, 3, 5, 8, 9, 10, 12, 15)
  inside <- sum(v >= 2 & v <= 10)
  expect_identical(inside, 6L)
  r <- categorize(data = data.frame(v = v), var = "v", method = "manual", breaks = "2, 10",
                  excludeoutofrange = TRUE, excl = FALSE, showsummary = TRUE, showplot = FALSE)
  txt <- .rel_strip(r$reportSentence$content)
  expect_match(txt, sprintf("(n = %d, %.1f%%)", inside, 100 * inside / length(v)), fixed = TRUE)
  expect_match(txt, "observations categorized: 6 of 10 total rows", fixed = TRUE)
  expect_match(txt, "percentages of all 10 rows", fixed = TRUE)
})

test_that("categorize: the Missing row of the frequency table has an empty Range cell", {
  categorize <- .rel_get("categorize")
  r <- categorize(data = data.frame(v = c(1:20, NA, NA)), var = "v", nbins = 2, showplot = FALSE)
  ft <- r$freqTable$asDF
  expect_identical(as.character(ft$category[3]), "Missing")
  expect_identical(as.integer(ft$n[3]), 2L)
  expect_identical(r$freqTable$getCell(rowNo = 3, "range")$value, "")
})

test_that("categorize: one user-defined interval does not raise the bin-imbalance warning", {
  categorize <- .rel_get("categorize")
  v <- c(0, 1, 2, 3, 5, 8, 9, 10, 12, 15)
  r <- categorize(data = data.frame(v = v), var = "v", method = "manual", breaks = "2, 10",
                  excludeoutofrange = TRUE, showplot = FALSE)
  expect_identical(nrow(r$freqTable$asDF[!is.na(r$freqTable$asDF$percent), ]), 1L)
  expect_false(any(grepl("Severe bin imbalance", .rel_notices(r)$text, fixed = TRUE)))
  # two bins at 71 / 29 percent still raise it
  r2 <- categorize(data = data.frame(x = c(rep(1, 71), rep(10, 29))), var = "x", method = "manual",
                   breaks = "5", showplot = FALSE)
  expect_true(any(grepl("Severe bin imbalance", .rel_notices(r2)$text, fixed = TRUE)))
})
