# Release 1.2.0 follow-up, group "detect": outlierdetection, categorize.
# One test per defect. Every oracle is computed here in base R.

# Source tree: the local DESCRIPTION. R CMD check runs the installed tests, which have none.
.rel_pkg <- local({
    d <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(d)) as.character(read.dcf(d, "Package")[1L]) else testthat::testing_package()
})
stopifnot(is.character(.rel_pkg), length(.rel_pkg) == 1L, nzchar(.rel_pkg))
.rel_get <- function(name) get(name, envir = asNamespace(.rel_pkg), inherits = FALSE)

# Visible native notices of a results object.
.fu_notices <- function(res) {
  items <- res$items
  out <- character(0)
  for (nm in grep("^\\.notice", names(items), value = TRUE)) {
    it <- items[[nm]]
    if (isTRUE(it$visible)) {
      out <- c(out, paste(as.character(it$.__enclos_env__$private$.content), collapse = " "))
    }
  }
  out
}
.fu_strip <- function(html) gsub("\\s+", " ", gsub("<[^>]+>", " ", html))
# Rows outside the Tukey fences at the default multiplier of the analysis (1.7).
.fu_tukey <- function(x, k = 1.7) {
  q <- stats::quantile(x, c(0.25, 0.75), names = FALSE)
  which(x < q[1] - k * (q[2] - q[1]) | x > q[2] + k * (q[2] - q[1]))
}

# ---- outlierdetection ------------------------------------------------------------------------

test_that("outlierdetection: the IQR rule is refused when more than two thirds of a variable is one value", {
  outlierdetection <- .rel_get("outlierdetection")
  set.seed(6)
  zi <- data.frame(x = c(rep(0, 150), rexp(50)))

  # Oracle: three quarters of the rows are 0, the IQR is positive only through
  # interpolation, and the fences flag every row that is not 0.
  expect_gt(max(table(zi$x)) / nrow(zi), 2 / 3)
  expect_gt(stats::IQR(zi$x), 0)
  expect_identical(.fu_tukey(zi$x), which(zi$x != 0))

  expect_error(
    outlierdetection(data = zi, vars = "x", method_category = "univariate", univariate_methods = "iqr"),
    "more than two thirds of the observations of x share one value", fixed = TRUE)

  # Up to two thirds tied the rule still runs and returns the Tukey rows.
  set.seed(6)
  z60 <- data.frame(x = c(rep(0, 120), rexp(80)))
  expect_lte(max(table(z60$x)) / nrow(z60), 2 / 3)
  r <- outlierdetection(data = z60, vars = "x", method_category = "univariate", univariate_methods = "iqr")
  expect_identical(sort(as.integer(r$outlier_table$asDF$Row)), .fu_tukey(z60$x))
})

test_that("outlierdetection: the composite vote leaves the IQR rule out for a heavily tied variable", {
  outlierdetection <- .rel_get("outlierdetection")
  set.seed(6)
  d <- data.frame(pdl1 = c(rep(0, 150), rexp(50)), age = rnorm(200, 60, 10))
  nonzero <- which(d$pdl1 != 0)
  expect_identical(.fu_tukey(d$pdl1), nonzero)     # what the IQR rule alone would flag

  r <- outlierdetection(data = d, vars = c("pdl1", "age"))
  nt <- .fu_notices(r)
  expect_true(any(grepl("IQR rule not applied (heavily tied values): more than two thirds of the observations of pdl1 share one value",
                        nt, fixed = TRUE)))
  # no notice calls the non-zero values data entry errors
  expect_false(any(grepl("data entry errors", nt, fixed = TRUE)))
  # the flagged rows are no longer "every row that is not 0"
  flagged <- sort(as.integer(r$outlier_table$asDF$Row))
  expect_lt(length(flagged), length(nonzero))
  # the summary names the method that ran and does not describe a vote
  txt <- .fu_strip(r$outlier_summary$content)
  expect_match(txt, "using Mahalanobis distance (sole active method after excluding 2 methods that could not be computed on these data)", fixed = TRUE)
  expect_false(grepl("How the vote works", txt, fixed = TRUE))
})

# ---- categorize ------------------------------------------------------------------------------

test_that("categorize: the report sentence prints the median and range at the precision of the labels", {
  categorize <- .rel_get("categorize")
  sentence <- function(x) {
    .fu_strip(categorize(data = data.frame(v = x), var = "v", showsummary = TRUE,
                         showplot = FALSE)$reportSentence$content)
  }
  parts <- function(txt) {
    list(range = regmatches(txt, regexec("range (\\S+) to (\\S+)\\)", txt))[[1]][2:3],
         median = regmatches(txt, regexec("median (\\S+),", txt))[[1]][2],
         breaks = strsplit(regmatches(txt, regexec("break points: ([^)]*)\\)", txt))[[1]][2], ", ")[[1]])
  }

  # whole numbers: labels carry one decimal, and so do the range and the median
  set.seed(5)
  x <- round(rnorm(120, 50, 10))
  p <- parts(sentence(x))
  expect_identical(p$range, sprintf("%.1f", range(x)))
  expect_identical(p$median, sprintf("%.1f", stats::median(x)))
  expect_identical(p$range, p$breaks[c(1L, length(p$breaks))])   # quantile ends are the minimum and maximum

  # continuous values
  set.seed(5)
  y <- rnorm(120, 50, 10)
  p <- parts(sentence(y))
  decimals <- nchar(sub("^[^.]*\\.", "", p$breaks[1]))
  expect_identical(p$range, sprintf(paste0("%.", decimals, "f"), range(y)))
  expect_identical(p$range, p$breaks[c(1L, length(p$breaks))])
})

# ---- benford ---------------------------------------------------------------------------------

test_that("benford: the Detailed Analysis Results block prints plain decimals", {
  # base::format on purpose: under R CMD check the test environment sees jmvcore::format first.
  benford <- .rel_get("benford")
  set.seed(8)
  x <- 10^runif(500, -6, 6)

  # Oracle: Mantissa Arc Test (Alexander 2009), L2 = squared length of the mean mantissa vector.
  m <- log10(x) %% 1
  l2 <- mean(cos(2 * pi * m))^2 + mean(sin(2 * pi * m))^2
  expect_lt(l2, 0.00095)                     # a value R prints as "3e-04" once rounded to 4 decimals
  expect_gt(max(x) / min(x), 1e11)           # a range ratio R prints as "9.03e+11"
  expect_lt(min(x), 1e-5)

  txt <- as.character(benford(data = data.frame(x = x), var = "x", digits = 1, showDetails = TRUE)$text$content)
  expect_true(nzchar(txt))
  expect_false(grepl("[0-9]e[-+][0-9]", txt))
  expect_match(txt, paste0("Mantissa Arc Test: L\u00b2 = ", base::format(signif(l2, 4), scientific = FALSE), " (p = ",
                           sprintf("%.4f", exp(-l2 * length(x))), ")"), fixed = TRUE)
  expect_match(txt, paste0("Range ratio: ", base::format(round(max(x) / min(x), 2), big.mark = ",", scientific = FALSE), "\n"),
               fixed = TRUE)
})

test_that("benford: the share of observations in the two bins has one precision in the summary row and the listing", {
  benford <- .rel_get("benford")
  set.seed(32)
  x <- 10^runif(460, 0, 4)

  # Oracle: the two first-digit bins with the largest |observed - expected| share.
  d1 <- as.integer(substr(formatC(x, format = "e", digits = 14), 1, 1))
  obs <- tabulate(d1, 9) / length(x)
  top <- order(abs(obs - log10(1 + 1 / (1:9))), decreasing = TRUE)[1:2]
  n_in <- sum(d1 %in% top)
  pct <- sprintf("%.1f", round(100 * n_in / length(x), 1))
  expect_false(identical(sprintf("%.2f", 100 * n_in / length(x)), paste0(pct, "0")))   # two decimals would differ

  r <- benford(data = data.frame(x = x), var = "x", digits = 1, showDetails = TRUE)
  s <- r$summary$asDF
  expect_identical(as.character(s$value[s$statistic == "Observations in Most-Deviating Bins"]),
                   sprintf("%d (%s%%)", n_in, pct))
  expect_match(as.character(r$text2$content),
               sprintf("Observations in those bins: %d / %d (%s%%)", n_in, length(x), pct), fixed = TRUE)
})

# ---- singular and plural sentences -----------------------------------------------------------

test_that("no user-facing sentence of the three analyses carries a plural shortcut", {
  literals <- function(class_name) {
    gen <- .rel_get(class_name)
    code <- unlist(lapply(c(gen$private_methods, gen$public_methods),
                          function(f) deparse(body(f), width.cutoff = 500L)))
    unlist(regmatches(code, gregexpr('"(?:[^"\\\\]|\\\\.)*"', code, perl = TRUE)))
  }
  for (cl in c("benfordClass", "categorizeClass", "outlierdetectionClass")) {
    lit <- literals(cl)
    expect_gt(length(lit), 100L)
    expect_identical(unname(grep("[A-Za-z]\\((s|es|ies)\\)", lit, value = TRUE)), character(0), info = cl)
  }
})

test_that("benford: the non-finite notice agrees in number with its count", {
  benford <- .rel_get("benford")
  set.seed(11)
  x <- 10^runif(200, 0, 4)
  one <- paste(.fu_notices(benford(data = data.frame(v = c(x, Inf)), var = "v", digits = 1)), collapse = " ")
  two <- paste(.fu_notices(benford(data = data.frame(v = c(x, Inf, NaN)), var = "v", digits = 1)), collapse = " ")
  expect_match(one, "1 value in the selected variable is infinite or not a number", fixed = TRUE)
  expect_match(two, "2 values in the selected variable are infinite or not a number", fixed = TRUE)
})

test_that("categorize: counts of one read as singular sentences", {
  categorize <- .rel_get("categorize")
  sentence <- function(x) {
    .fu_strip(categorize(data = data.frame(v = x), var = "v", method = "equal", nbins = 2,
                         showsummary = TRUE, showplot = FALSE)$reportSentence$content)
  }
  expect_match(sentence(c(1:8, NA)), "Missing values excluded from categorization: 1 observation.", fixed = TRUE)
  expect_match(sentence(c(1:8, NA, NA)), "Missing values excluded from categorization: 2 observations.", fixed = TRUE)

  tie <- function(x) {
    paste(.fu_notices(categorize(data = data.frame(ki67 = x), var = "ki67", method = "manual",
                                 breaks = "14, 20", showplot = FALSE)), collapse = " ")
  }
  expect_match(tie(c(5, 14, 21, 35)), "Boundary ties: 1 observation equals an interior manual break point and was placed",
               fixed = TRUE)
  expect_match(tie(c(5, 14, 20, 35)), "Boundary ties: 2 observations equal an interior manual break point and were placed",
               fixed = TRUE)
})

test_that("outlierdetection: the summary agrees in number with its counts", {
  outlierdetection <- .rel_get("outlierdetection")
  set.seed(12)
  d <- data.frame(a = c(pmax(pmin(rnorm(199), 2.5), -2.5), 40), b = rnorm(200))
  z <- abs(d$a - mean(d$a)) / stats::sd(d$a)
  expect_identical(sum(z > 4), 1L)                           # one value beyond the Z-score threshold

  one <- .fu_strip(outlierdetection(data = d, vars = "a", method_category = "univariate",
                                    univariate_methods = "zscore", zscore_threshold = 4)$outlier_summary$content)
  expect_match(one, "across 1 variable, we identified 1 potential outlier (", fixed = TRUE)
  expect_match(one, "A total of 1 outlier was identified", fixed = TRUE)
  expect_match(one, "Review the 1 flagged observation below", fixed = TRUE)

  d$b[1:2] <- c(30, -30)
  zb <- abs(d$b - mean(d$b)) / stats::sd(d$b)
  n_out <- length(union(which(z > 4), which(zb > 4)))
  expect_identical(n_out, 3L)
  many <- .fu_strip(outlierdetection(data = d, vars = c("a", "b"), method_category = "univariate",
                                     univariate_methods = "zscore", zscore_threshold = 4)$outlier_summary$content)
  expect_match(many, "across 2 variables, we identified 3 potential outliers (", fixed = TRUE)
  expect_match(many, "A total of 3 outliers were identified", fixed = TRUE)
})

test_that("benford: the diagnostic plot keeps its text at 8 px or more on a 72 ppi device", {
  # jamovi draws at 72 ppi on a standard-resolution display, and its image device on
  # macOS draws no plain text below 8 px. par(mfrow) with three columns scales text
  # to 0.66, i.e. 7.92 px: tick labels, axis titles, legend entries and the "x" marks
  # of two panels were missing. Oracle: 12 pt * par("cex") while the last panel is drawn.
  skip_if_not_installed("benford.analysis")
  set.seed(1)
  r <- .rel_get("benford")(data = data.frame(x = round(10^runif(500, 2, 6))), var = "x", digits = 2)
  seen <- new.env()
  ns <- asNamespace("benford.analysis")
  suppressMessages(trace("plotting.legend", where = ns, print = FALSE,
                         tracer = bquote(assign("cex", graphics::par("cex"), envir = .(seen)))))
  on.exit(suppressMessages(untrace("plotting.legend", where = ns)), add = TRUE)
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = 700, height = 500, res = 72)
  on.exit({ grDevices::dev.off(); unlink(f) }, add = TRUE)
  expect_true(isTRUE(r$plot$.render()))
  expect_false(is.null(seen$cex))
  expect_gte(12 * seen$cex, 8)
})
