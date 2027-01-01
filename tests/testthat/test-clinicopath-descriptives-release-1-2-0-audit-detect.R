# Release 1.2.0, module audit 2026-12-21, group "detect": benford, outlierdetection, categorize.
# One test per defect. Every oracle is computed here in base R.

# Source tree: the local DESCRIPTION. R CMD check runs the installed tests, which have none.
.rel_pkg <- local({
    d <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(d)) as.character(read.dcf(d, "Package")[1L]) else testthat::testing_package()
})
stopifnot(is.character(.rel_pkg), length(.rel_pkg) == 1L, nzchar(.rel_pkg))
.rel_get <- function(name) get(name, envir = asNamespace(.rel_pkg), inherits = FALSE)

# Visible native notices of a results object: text and severity (1 = strong warning).
.aud_notices <- function(res) {
  items <- res$items
  out <- list(text = character(0), type = integer(0))
  for (nm in grep("^\\.notice", names(items), value = TRUE)) {
    it <- items[[nm]]
    if (!isTRUE(it$visible)) next
    priv <- it$.__enclos_env__$private
    out$text <- c(out$text, paste(as.character(priv$.content), collapse = " "))
    out$type <- c(out$type, as.integer(priv$.type))
  }
  out
}
.aud_txt <- function(res) paste(.aud_notices(res)$text, collapse = "\n")
.aud_strip <- function(html) gsub("\\s+", " ", gsub("<[^>]+>", " ", html))
.aud_bf_row <- function(res, pattern) {
  s <- res$summary$asDF
  s[grepl(pattern, s$statistic, fixed = TRUE), , drop = FALSE]
}
# Leading-digit shares, computed independently of the analysis.
.aud_lead <- function(x, digits) {
  s <- gsub(".", "", sprintf("%.14e", x), fixed = TRUE)
  as.integer(substr(s, 1L, digits))
}

# ---- benford ---------------------------------------------------------------------------------

test_that("benford: the 3-digit cut-off is not printed in scientific notation and the MAD resolves the cut-offs", {
  benford <- .rel_get("benford")
  set.seed(301)
  x <- 10^runif(4000, 0, 4)
  r <- benford(data = data.frame(v = x), var = "v", digits = 3)

  # Oracle: MAD over the 900 three-digit bins.
  d3 <- .aud_lead(x, 3L)
  obs <- tabulate(d3 - 99L, 900L) / length(x)
  expd <- log10(1 + 1 / (100:999))
  mad <- mean(abs(obs - expd))
  expect_identical(.aud_bf_row(r, "MAD (Mean Absolute Deviation)")$value, sprintf("%.6f", mad))

  txt <- .aud_txt(r)
  expect_match(txt, "Nigrini's MAD cut-off for 3-digit analysis is 0.0005,", fixed = TRUE)
  expect_false(grepl("e-0", txt, fixed = TRUE))
})

test_that("benford: a small chi-square departure at large n is not attributed to a localized cause", {
  benford <- .rel_get("benford")
  set.seed(302)
  x <- 10^runif(20000, 0, 5)
  x[1:600] <- (5 + runif(600)) * 10^sample(0:3, 600, replace = TRUE)  # 3% extra leading 5s

  # Oracle: MAD in the close/acceptable band (<= 0.012) and chi-square p < 0.05, n >= 981.
  d1 <- .aud_lead(x, 1L)
  obs <- tabulate(d1, 9L) / length(x)
  expd <- log10(1 + 1 / (1:9))
  mad <- mean(abs(obs - expd))
  chi <- sum((tabulate(d1, 9L) - length(x) * expd)^2 / (length(x) * expd))
  expect_lte(mad, 0.012)
  expect_lt(stats::pchisq(chi, 8, lower.tail = FALSE), 0.05)

  r <- benford(data = data.frame(v = x), var = "v", digits = 1, showReport = TRUE)
  expect_identical(.aud_bf_row(r, "Assessment")$value, "Departure detected")
  rep_txt <- .aud_strip(r$reportSentence$content)
  expect_match(rep_txt, "only approximately follows Benford's Law", fixed = TRUE)
  expect_match(r$summary$notes$reading$note, "only approximately follows Benford's Law", fixed = TRUE)
  expect_false(grepl("localized cause", rep_txt, fixed = TRUE))
})

test_that("benford: values with two significant digits are sent to 2-digit, not 1-digit, analysis", {
  benford <- .rel_get("benford")
  set.seed(303)
  x <- signif(10^runif(3000, 0, 4), 2)

  # Oracle: at 2 digits the short values (second digit 0) stay under the binomial bound.
  later2 <- substr(sprintf("%.14e", x), 3L, 16L)
  n_short2 <- sum(!grepl("[1-9]", later2))
  expect_lte(n_short2, stats::qbinom(0.999, length(x), sum(log10(1 + 1 / (10 * (1:9))))))

  r3 <- benford(data = data.frame(v = x), var = "v", digits = 3, showReport = TRUE)
  expect_identical(.aud_bf_row(r3, "Assessment")$value, "Not assessable at this digit count")
  txt <- .aud_txt(r3)
  expect_match(txt, "Use 2-digit analysis for this variable.", fixed = TRUE)
  expect_false(grepl("Use 1-digit analysis", txt, fixed = TRUE))
  expect_match(.aud_strip(r3$reportSentence$content), "Use 2-digit analysis", fixed = TRUE)
})

test_that("benford: an unexpected error is reported as R gave it, not guessed from English words", {
  ana <- .rel_get("benfordClass")$new(options = .rel_get("benfordOptions")$new(var = "x", digits = 2L),
                                      data = data.frame(x = 10^seq(0, 3, length.out = 50)))
  ana$init()
  failure <- expect_error(ana$.__enclos_env__$private$.handleRunError(
    simpleError("NA/NaN argument in a helper")), "Benford analysis could not be completed")
  txt <- conditionMessage(failure)
  expect_match(txt, "The error reported was: NA/NaN argument in a helper", fixed = TRUE)
  expect_false(grepl("missing or non-numeric values", txt, fixed = TRUE))
  expect_false(grepl("Error: ", txt, fixed = TRUE))
})

test_that("benford: the About panel does not call MAD the primary measure, and the zero-row notice names a possible cause", {
  benford <- .rel_get("benford")
  set.seed(304)
  r <- benford(data = data.frame(v = 10^runif(200, 0, 3)), var = "v", digits = 1, showAbout = TRUE)
  expl <- .aud_strip(r$explanation$content)
  expect_false(grepl("Primary measure of conformity", expl, fixed = TRUE))
  expect_match(expl, "enters the Assessment only at the sample sizes given below", fixed = TRUE)

  failure <- expect_error(benford(data = data.frame(v = numeric(0)), var = "v", digits = 1),
                          "no rows to analyze")
  txt0 <- conditionMessage(failure)
  expect_match(txt0, "contains zero rows", fixed = TRUE)
  expect_false(grepl("missing for all rows", txt0, fixed = TRUE))
})

# ---- categorize ------------------------------------------------------------------------------

test_that("categorize: a whole-number column typed Nominal is categorized on its recorded values", {
  categorize <- .rel_get("categorize")
  vals <- c(0, 0, 1, 1, 2, 2, 3, 3, 4, 5, 6, 8)
  f <- factor(vals)
  attr(f, "values") <- as.integer(levels(f))
  r <- categorize(data = data.frame(nodes = f), var = "nodes", method = "median", showplot = FALSE)

  # Oracle: median split of the recorded values (never the level codes).
  med <- stats::median(vals)
  ft <- r$freqTable$asDF
  expect_identical(as.integer(ft$n[1:2]), c(sum(vals <= med), sum(vals > med)))
  expect_false(grepl("is not numeric", .aud_txt(r), fixed = TRUE))

  # A plain factor (no recorded values) is still refused.
  expect_error(categorize(data = data.frame(g = factor(c("1", "2", "3", "1", "2", "3"))), var = "g",
                          method = "median", showplot = FALSE),
               "requires a numeric variable", fixed = TRUE)
})

test_that("categorize: the random-seed footnote prints a round seed in full", {
  categorize <- .rel_get("categorize")
  set.seed(305)
  r <- categorize(data = data.frame(x = rnorm(21000)), var = "x", method = "jenks", nbins = 3,
                  seed = 100000, showplot = FALSE)
  notes <- vapply(r$breakpointsTable$notes, function(n) as.character(n$note), "")
  expect_true(any(notes == "Random seed: 100000"))
  expect_false(any(grepl("e+05", notes, fixed = TRUE)))
})

test_that("categorize: advice for small or unbalanced median groups does not recommend quantile binning", {
  categorize <- .rel_get("categorize")
  r8 <- categorize(data = data.frame(x = 1:8), var = "x", method = "median", showplot = FALSE)
  t8 <- .aud_txt(r8)
  expect_match(t8, "Small bins detected", fixed = TRUE)
  expect_match(t8, "A median split already gives the most even two groups", fixed = TRUE)
  expect_false(grepl("quantile binning", t8, fixed = TRUE))

  x <- c(rep(5, 80), 1:4, 6:21)
  # Oracle: share tied at the median value.
  expect_identical(stats::median(x), 5)
  tie_pct <- round(100 * sum(x == 5) / length(x), 1)
  ri <- categorize(data = data.frame(x = x), var = "x", method = "median", showplot = FALSE)
  ti <- .aud_txt(ri)
  expect_match(ti, sprintf("A median split cannot separate tied values: %s%% of the observations equal 5.",
                           base::format(tie_pct)), fixed = TRUE)
  expect_false(grepl("quantile-based binning", ti, fixed = TRUE))
})

test_that("categorize: a value dropped at a manual outer break is not said to be at the data minimum", {
  categorize <- .rel_get("categorize")
  r <- categorize(data = data.frame(x = 1:100), var = "x", method = "manual", breaks = "20, 80",
                  excludeoutofrange = TRUE, includelowest = FALSE, showplot = FALSE)
  txt <- .aud_txt(r)
  expect_match(txt, "1 observation (1% of non-missing) is exactly equal to the lowest break point, 20,",
               fixed = TRUE)
  expect_false(grepl("at the minimum", txt, fixed = TRUE))
})

test_that("categorize: report and completion sentences carry counts without spliced noun phrases", {
  categorize <- .rel_get("categorize")
  r <- categorize(data = data.frame(x = 1:30), var = "x", method = "equal", nbins = 3,
                  showsummary = TRUE, showplot = FALSE)
  rep_txt <- .aud_strip(r$reportSentence$content)
  expect_match(rep_txt, "(groups: 3; observations categorized: 30;", fixed = TRUE)
  expect_match(.aud_txt(r), "(observations categorized: 30; groups: 3)", fixed = TRUE)
})

test_that("categorize: a run that stops early keeps the user's name on the saved column", {
  o <- .rel_get("categorizeOptions")$new(var = "x", method = "equal", nbins = 2, newvarname = "mycat")
  oo <- o$option("addtodata")
  oo$value <- list(value = TRUE)
  an <- .rel_get("categorizeClass")$new(options = o, data = data.frame(x = 1:10))
  an$run()
  title_of <- function() an$results$addtodata$.__enclos_env__$private$.titles
  expect_identical(title_of(), "mycat")
  an$.__enclos_env__$private$.data <- data.frame(x = rep(5, 10))
  an$.__enclos_env__$private$.init()
  expect_error(an$.__enclos_env__$private$.run(), "zero variability")
  expect_true(an$results$addtodata$isNotFilled())
  expect_identical(title_of(), "mycat")
})

# ---- outlierdetection ------------------------------------------------------------------------

test_that("outlierdetection: the skewness notice no longer recommends the Robust Z-score", {
  outlierdetection <- .rel_get("outlierdetection")
  set.seed(306)
  x <- exp(rnorm(2000))
  # Oracle: population skewness well above 2, and the robust rule flags more than the standard one.
  xc <- x - mean(x)
  expect_gt(mean(xc^3) / mean(xc^2)^1.5, 2)
  z_std <- abs(xc) / stats::sd(x)
  z_rob <- abs(x - stats::median(x)) / stats::mad(x)
  expect_gt(sum(z_rob > 3.29), sum(z_std > 3.29))

  for (m in c("zscore", "zscore_robust")) {
    r <- do.call(outlierdetection, list(data = data.frame(x = x), vars = "x",
                                         method_category = "univariate", univariate_methods = m))
    txt <- .aud_txt(r)
    expect_match(txt, "High Skewness:", fixed = TRUE)
    expect_match(txt, "Consider a log-transformed variable", fixed = TRUE)
    expect_false(grepl("Consider Robust Z-score", txt, fixed = TRUE))
  }
})

test_that("outlierdetection: Mahalanobis distance says when the sample is too small for it to flag anything", {
  outlierdetection <- .rel_get("outlierdetection")
  d <- data.frame(a = c(10, 12, 11, 13, 9, 10, 12, 11, 14, 10, 11, 12, 9, 13, 500),
                  b = c(5, 7, 6, 5, 8, 6, 7, 5, 6, 8, 7, 6, 5, 7, -300))
  n <- nrow(d); p <- ncol(d)
  # Oracle: largest possible squared distance (n - 1)^2 / n against qchisq(0.999, p).
  dmax <- (n - 1)^2 / n
  cut <- stats::qchisq(0.999, p)
  expect_lt(dmax, cut)
  d2 <- stats::mahalanobis(d, colMeans(d), stats::cov(d))
  expect_lte(max(d2), dmax + 1e-9)
  needed <- min(which(((1:100) - 1)^2 / (1:100) > cut))

  r <- outlierdetection(data = d, vars = c("a", "b"), method_category = "multivariate",
                        multivariate_methods = "mahalanobis")
  nt <- .aud_notices(r)
  hit <- grepl("Mahalanobis distance cannot flag at this sample size", nt$text, fixed = TRUE)
  expect_true(any(hit))
  expect_identical(nt$type[hit][1], 1L)
  expect_match(nt$text[hit][1], sprintf("no squared Mahalanobis distance can exceed %.2f, which is below the cut-off of %.2f for 2 variables",
                                        dmax, cut), fixed = TRUE)
  expect_match(nt$text[hit][1], sprintf("at least %d complete cases", needed), fixed = TRUE)
})

test_that("outlierdetection: one variable under Multivariate methods gives quiet guidance, not an error", {
  outlierdetection <- .rel_get("outlierdetection")
  r <- outlierdetection(data = data.frame(a = c(1:20, 60), b = 1:21), vars = "a",
                        method_category = "multivariate")
  expect_true(isTRUE(r$todo$visible))
  expect_match(.aud_strip(r$todo$content), "they need at least two variables", fixed = TRUE)
})

test_that("outlierdetection: flag columns are integers and the score scale is explained", {
  outlierdetection <- .rel_get("outlierdetection")
  set.seed(307)
  d <- data.frame(a = c(rnorm(40), 9), b = rnorm(41))
  r <- outlierdetection(data = d, vars = c("a", "b"), method_category = "composite")
  ot <- r$outlier_table
  flag_cols <- grep("^Outlier_", names(ot$columns), value = TRUE)
  expect_gt(length(flag_cols), 0L)
  for (cn in flag_cols) expect_identical(ot$getColumn(cn)$type, "integer")
  notes <- vapply(ot$notes, function(n) as.character(n$note), "")
  expect_true(any(grepl("Score columns are on each method's own scale", notes, fixed = TRUE)))
})

test_that("outlierdetection: the report sentence states the cut-offs and the rows lost to missing values", {
  outlierdetection <- .rel_get("outlierdetection")
  set.seed(308)
  d <- data.frame(a = c(rnorm(40), 9, NA), b = c(rnorm(41), 1))
  r <- outlierdetection(data = d, vars = c("a", "b"), method_category = "composite")
  txt <- .aud_strip(r$outlier_summary$content)
  expect_match(txt, sprintf("Cut-offs in force: Z = 3.29; IQR multiplier 1.7; squared distance above %.2f (chi-square 0.999 quantile, 2 df); flagged by at least 50%% of the methods used.",
                            stats::qchisq(0.999, 2)), fixed = TRUE)
  expect_match(txt, "1 row with a missing or infinite value in a selected variable was excluded before the analysis.",
               fixed = TRUE)
})

test_that("outlierdetection: the instructions panel lists only the methods the Multivariate list offers", {
  ana <- .rel_get("outlierdetectionClass")$new(options = .rel_get("outlierdetectionOptions")$new(),
                                               data = data.frame(a = 1:5))
  ana$run()
  todo <- .aud_strip(ana$results$todo$content)
  expect_match(todo, "ICS is included under All methods", fixed = TRUE)
  expect_false(grepl("MCD, ICS, OPTICS", todo, fixed = TRUE))
  expect_false(grepl("State-of-the-art", todo, fixed = TRUE))
})

test_that("outlierdetection: one outlier is reported in the singular, and missing data carry no verdict", {
  outlierdetection <- .rel_get("outlierdetection")
  set.seed(309)
  x <- c(rnorm(39), 40, NA)
  r <- outlierdetection(data = data.frame(x = x), vars = "x", method_category = "univariate",
                        univariate_methods = "zscore_robust")
  txt <- .aud_txt(r)
  expect_match(txt, "observations analyzed, 1 outlier detected (", fixed = TRUE)
  # Oracle: 1 of 41 values missing.
  expect_match(txt, sprintf("has %s%% missing data.", base::format(round(100 / 41, 1))), fixed = TRUE)
  expect_false(grepl("within acceptable range", txt, fixed = TRUE))
})

test_that("outlierdetection: one outlier among more than 20000 rows is not printed as 0 percent", {
  outlierdetection <- .rel_get("outlierdetection")
  set.seed(310)
  x <- c(stats::ppoints(20500), 100)
  r <- outlierdetection(data = data.frame(x = x), vars = "x", method_category = "univariate",
                        univariate_methods = "zscore_robust", sampleThreshold = 50000)
  notes <- vapply(r$outlier_table$notes, function(n) as.character(n$note), "")
  expect_true(any(grepl("Outliers Detected: 1 (&lt;0.01% of observations)", notes, fixed = TRUE)))
  expect_false(any(grepl("(0% of observations)", notes, fixed = TRUE)))
})
