# Release 1.2.0 review, group "quality": checkdata, dataquality, summarydata, reportcat.
# One block per defect found by executing the analyses against independent oracles.
# Every oracle is computed here in base R.

# Source tree: the local DESCRIPTION. R CMD check runs the installed tests, which have none.
.rel_pkg <- local({
    d <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(d)) as.character(read.dcf(d, "Package")[1L]) else testthat::testing_package()
})
stopifnot(is.character(.rel_pkg), length(.rel_pkg) == 1L, nzchar(.rel_pkg))
.rel_get <- function(name) get(name, envir = asNamespace(.rel_pkg), inherits = FALSE)

.q_run <- function(analysis, data, ...) {
  a <- .rel_get(paste0(analysis, "Class"))$new(
    options = .rel_get(paste0(analysis, "Options"))$new(...), data = data)
  a$run()
  a$results
}
.q_cd <- function(data, var, ...) .q_run("checkdata", data, var = var, ...)
.q_txt <- function(x) gsub("[ \t\r\n]+", " ", gsub("<[^>]+>", " ", as.character(x)))
.q_notices <- function(r) {
  items <- r$.__enclos_env__$private$.items
  out <- vapply(items, function(it) if (inherits(it, "Notice")) paste(it$content, collapse = " ") else NA_character_,
                character(1))
  unname(out[!is.na(out)])
}
# Share of values flagged by at least two of: |z| > 3, Tukey 1.5 x IQR, modified z > 3.5.
.q_consensus <- function(x) {
  z <- abs((x - mean(x)) / stats::sd(x)) > 3
  q <- stats::quantile(x, c(.25, .75), names = FALSE)
  i <- x < q[1] - 1.5 * (q[2] - q[1]) | x > q[2] + 1.5 * (q[2] - q[1])
  m <- stats::mad(x)
  mm <- if (m > 0) abs((x - stats::median(x)) / m) > 3.5 else rep(FALSE, length(x))
  mean((z + i + mm) >= 2)
}

# ---- checkdata ---------------------------------------------------------------------------

test_that("checkdata fills the CV-suppression threshold instead of printing {min_mean}", {
  set.seed(101)
  r <- .q_cd(data.frame(VAF = stats::runif(80, 0, 0.012)), "VAF", showDistribution = TRUE)
  qt <- r$qualityText$content
  expect_false(grepl("{", qt, fixed = TRUE))
  expect_match(qt, "(CV suppressed: |mean| < 0.010)", fixed = TRUE)
  expect_match(qt, "Suppressed when |mean| < 0.010 to avoid instability", fixed = TRUE)
})

test_that("checkdata does not judge weight loss by the body-weight rule, and assesses 'Height in cm'", {
  set.seed(102)
  wl <- data.frame(x = round(stats::runif(80, 0, 12), 1))
  names(wl) <- "Weight loss (kg)"
  r <- .q_cd(wl, "Weight loss (kg)")
  expect_false(grepl("weight rule", r$qualityText$content, fixed = TRUE))
  expect_match(r$qualityText$content, "- 0 / 20 pts  (Not assessed - no plausibility rule matches", fixed = TRUE)
  expect_false(any(grepl("plausibility", .q_notices(r), ignore.case = TRUE)))

  ht <- data.frame(x = stats::rnorm(80, 168, 9))
  names(ht) <- "Height in cm"
  r <- .q_cd(ht, "Height in cm")
  expect_match(r$qualityText$content, "0 plausibility checks failed: height rule", fixed = TRUE)

  # "in" as a unit still keeps an inch column away from the centimetre range
  inch <- data.frame(x = stats::rnorm(80, 44, 3))
  names(inch) <- "Height (in)"
  r <- .q_cd(inch, "Height (in)")
  expect_false(grepl("height rule", r$qualityText$content, fixed = TRUE))
  expect_false(any(grepl("50-250", .q_notices(r), fixed = TRUE)))
})

test_that("checkdata gives one balance verdict, from the entropy index shown in the Distribution table", {
  z <- factor(c(rep("a", 20), rep("b", 20), rep("c", 5)))
  p <- as.numeric(table(z)) / length(z)
  idx <- -sum(p * log2(p)) / log2(3)
  expect_gt(idx, 0.8)                                   # "well balanced" band
  r <- .q_cd(data.frame(g = z), "g", showDistribution = TRUE, showPatterns = TRUE, showSummary = TRUE)
  d <- r$distribution$asDF
  expect_equal(as.numeric(d$value[d$metric == "Category Balance Index (Entropy)"]), round(idx, 3))
  expect_match(d$interpretation[d$metric == "Category Balance Index (Entropy)"], "well balanced", fixed = TRUE)
  expect_false(any(grepl("imbalance", r$patterns$asDF$description, ignore.case = TRUE)))
  expect_false(grepl("imbalance", r$qualityText$content, ignore.case = TRUE))
  expect_false(any(grepl("Review before analysis", .q_notices(r), fixed = TRUE)))

  # index between 0.6 and 0.8: "moderately balanced" beside "Moderate", never "Severe"
  h <- factor(rep(c("Adeno", "Squamous", "Small cell", "Other"), c(113, 56, 14, 3)))
  p <- as.numeric(table(h)) / length(h)
  idx <- -sum(p * log2(p)) / log2(4)
  expect_true(idx > 0.6 && idx <= 0.8)
  r <- .q_cd(data.frame(H = h), "H", showDistribution = TRUE, showPatterns = TRUE)
  expect_true(any(grepl("Moderate category imbalance", r$patterns$asDF$description, fixed = TRUE)))
  expect_false(any(grepl("Severe", r$patterns$asDF$description, fixed = TRUE)))
})

test_that("checkdata checks right-skewed data containing zeros on the square-root scale and says so", {
  set.seed(8)
  x <- pmin(100, round(stats::rexp(200, 1 / 18)))       # Ki-67 style percentage
  raw_rate <- .q_consensus(x)
  sqrt_rate <- .q_consensus(sqrt(x))
  expect_true(any(x == 0))
  expect_gt(raw_rate, 0.05)
  expect_lte(sqrt_rate, 0.02)

  d <- data.frame(x = x)
  names(d) <- "Ki67 (%)"
  r <- .q_cd(d, "Ki67 (%)", showPatterns = TRUE, showSummary = TRUE)
  qt <- r$qualityText$content
  expect_match(qt, "Outliers:          - 0 / 30 pts", fixed = TRUE)
  expect_match(qt, sprintf("Raw rate %.1f%% confounded by right skew (%.1f%% after square-root transform",
                           100 * raw_rate, 100 * sqrt_rate), fixed = TRUE)
  # The log cannot be applied to this variable, so no sentence may recommend it.
  everything <- paste(qt, paste(unlist(r$patterns$asDF), collapse = " "),
                      .q_txt(r$naturalSummary$content), paste(.q_notices(r), collapse = " "))
  expect_false(grepl("use Log transform|switch to Log transform|Enable Log transform|with Log transform|after log transform",
                     everything))
  expect_match(.q_txt(r$naturalSummary$content), "switch to Square root transform", fixed = TRUE)
  expect_true(any(grepl("after square-root transform", .q_notices(r), fixed = TRUE)))

  # The recommended option reproduces the quoted rate.
  r2 <- .q_cd(d, "Ki67 (%)", outlierTransform = "sqrt")
  expect_match(r2$qualityText$content, sprintf("(Outlier rate %.1f%%)", 100 * sqrt_rate), fixed = TRUE)

  # Strictly positive data keep the log check and its wording.
  set.seed(4)
  p <- stats::rlnorm(200, 1, 1)
  expect_gt(.q_consensus(p), 0.05)
  r3 <- .q_cd(data.frame(PSA = p), "PSA")
  expect_match(r3$qualityText$content,
               sprintf("(%.1f%% after log transform; penalty suppressed - use Log transform)", 100 * .q_consensus(log(p))),
               fixed = TRUE)
})

test_that("checkdata describes the share of distinct values without calling it variability", {
  set.seed(1)
  for (n in c(100, 3000)) {
    age <- round(stats::rnorm(n, 60, 13))
    expect_gt(stats::sd(age), 11)                       # the spread does not depend on n
    r <- .q_cd(data.frame(Age = age), "Age", showPatterns = TRUE)
    mv <- r$missingVals$asDF
    expect_false(grepl("variability", mv$interpretation[mv$metric == "Unique Values"], ignore.case = TRUE))
    pt <- r$patterns$asDF
    expect_false(any(grepl("uniqueness|low variability", unlist(pt), ignore.case = TRUE)))
    expect_false(any(pt$pattern == "Value Concentration"))   # whole numbers repeat by construction
  }

  # A graded variable is reported by its number of distinct values.
  g <- rep(1:3, c(60, 120, 69))
  r <- .q_cd(data.frame(Grade = g), "Grade", showPatterns = TRUE)
  pt <- r$patterns$asDF
  expect_true(any(pt$description == sprintf("Few distinct values: %d distinct values among %d complete observations",
                                            length(unique(g)), length(g))))
  expect_match(pt$recommendation[pt$pattern == "Distinct Values"], "ordinal or nominal", fixed = TRUE)

  # Repeated decimal values still raise the rounding/grouping hint.
  set.seed(3)
  size <- round(stats::rlnorm(200, 1, 0.4), 1)
  expect_lt(length(unique(size)), 100)
  r <- .q_cd(data.frame(Size = size), "Size", showPatterns = TRUE)
  expect_true(any(r$patterns$asDF$pattern == "Value Concentration"))
})

test_that("checkdata Grade A summary does not call the data issue-free when consensus outliers are listed", {
  set.seed(2)
  x <- c(stats::rnorm(97, 50, 5), 500, 550, 600)
  expect_equal(.q_consensus(x), 0.03)
  r <- .q_cd(data.frame(v = x), "v", showSummary = TRUE)
  expect_match(r$qualityText$content, "Heuristic grade:     A", fixed = TRUE)
  expect_equal(nrow(r$outliers$asDF), 3L)
  s <- .q_txt(r$naturalSummary$content)
  expect_false(grepl("No issue was found by the checks that ran", s, fixed = TRUE))
  expect_match(s, "Verify the flagged values before analysis", fixed = TRUE)
  expect_match(r$qualityText$content, "verify them before analysis", fixed = TRUE)

  # No flagged value: the plain Grade A sentence stays.
  set.seed(5)
  y <- stats::qnorm(stats::ppoints(100), 50, 5)
  r0 <- .q_cd(data.frame(v = y), "v", showSummary = TRUE)
  # (2026-12 audit: the sentence now names what the checks covered.)
  expect_match(.q_txt(r0$naturalSummary$content), "No issue was found by the checks that ran", fixed = TRUE)
})

test_that("checkdata reports rare categories by count and shortens identifier-length level lists", {
  h <- factor(rep(c("Adeno", "Squamous", "Small cell", "Other"), c(113, 56, 14, 3)))
  r <- .q_cd(data.frame(H = h), "H", showDistribution = TRUE)
  d <- r$distribution$asDF
  rare <- d$interpretation[d$metric == "Rare Categories"]
  expect_false(grepl("violate", rare, fixed = TRUE))
  expect_match(rare, sprintf("1 category is below 5.0%% of complete cases (count %d)", min(table(h))), fixed = TRUE)

  ids <- sprintf("P%03d", 1:80)
  r <- .q_cd(data.frame(ID = ids, stringsAsFactors = FALSE), "ID", showDistribution = TRUE, showPatterns = TRUE)
  shown <- paste(c(unlist(r$distribution$asDF), unlist(r$patterns$asDF), .q_notices(r)), collapse = " ")
  expect_match(shown, "80 categories; first 5 shown", fixed = TRUE)
  expect_match(shown, "80 categories tie as most frequent", fixed = TRUE)
  expect_match(shown, "P005", fixed = TRUE)
  expect_false(grepl("P006", shown, fixed = TRUE))
})

# ---- dataquality -------------------------------------------------------------------------

test_that("dataquality explains why the Data Types plot stripes an F/M column", {
  set.seed(201)
  d <- data.frame(Sex = sample(c("F", "M"), 50, TRUE), Hb = round(stats::rnorm(50, 13, 1.5), 1),
                  stringsAsFactors = FALSE)
  r <- .q_run("dataquality", d, vars = names(d), plot_data_types = TRUE)
  tx <- .q_txt(r$text$content)
  expect_match(tx, "F and T cells are shown as logical", fixed = TRUE)
  expect_match(tx, "do not indicate corrupted data", fixed = TRUE)
  # nothing is missing here, so there is no missing-value issue to address
  expect_false(anyNA(d))
  expect_false(grepl("Address missing value issues", tx, fixed = TRUE))

  d$Hb[1:5] <- NA
  r <- .q_run("dataquality", d, vars = names(d), plot_data_types = TRUE)
  expect_match(.q_txt(r$text$content), "Address missing value issues", fixed = TRUE)
})

test_that("dataquality does not offer imputation for a variable with no observed value", {
  set.seed(202)
  d <- data.frame(empty = NA_real_, half = c(stats::rnorm(10), rep(NA, 30)), full = stats::rnorm(40))
  r <- .q_run("dataquality", d, vars = names(d), check_missing = TRUE)
  rc <- .q_txt(r$recommendations$content)
  expect_match(rc, "No observed values at all (cannot be imputed; exclude from the analysis): empty", fixed = TRUE)
  expect_false(grepl("exclude from the analysis): empty, half", rc, fixed = TRUE))
})

test_that("dataquality says the value-level duplicate count is summed over the selected variables", {
  d <- data.frame(sex = rep(c("F", "M"), 20), grade = rep(1:4, 10), stringsAsFactors = FALSE)
  total <- sum(vapply(d, function(x) length(x) - length(unique(x)), numeric(1)))
  expect_equal(total, 38 + 36)
  r <- .q_run("dataquality", d, vars = names(d), check_duplicates = TRUE)
  expect_match(.q_txt(r$summary$content),
               sprintf("%d duplicate values detected across the 2 selected variables combined", total), fixed = TRUE)
  # one variable: the count is that variable's own
  r1 <- .q_run("dataquality", d, vars = "sex", check_duplicates = TRUE)
  s1 <- .q_txt(r1$summary$content)
  expect_match(s1, "38 duplicate values detected", fixed = TRUE)
  expect_false(grepl("combined", s1, fixed = TRUE))
})

# ---- summarydata -------------------------------------------------------------------------

test_that("summarydata text panels keep significant digits for small-magnitude variables", {
  set.seed(301)
  vaf <- stats::runif(40, 0.001, 0.004)
  r <- .rel_get("summarydata")(data = data.frame(VAF = vaf), vars = "VAF", outliers = TRUE, report_sentences = TRUE,
                                     summary_text = TRUE)
  # text1 (the gt visual table) keeps its fixed-decimal columns and is not covered here.
  all_text <- paste(.q_txt(r$text$content), .q_txt(r$outlierReport$content), .q_txt(r$reportSentences$content))
  sig <- function(v) trimws(formatC(v, format = "g", digits = 2))
  expect_false(grepl("SD 0\\.00([^0-9]|$)", all_text))
  expect_match(all_text, sprintf("SD %.7f", stats::sd(vaf)), fixed = TRUE)
  expect_match(all_text, sig(mean(vaf)), fixed = TRUE)
  expect_match(all_text, sig(stats::median(vaf)), fixed = TRUE)

  # Floating-point noise is not promoted to a "significant" value: the mean of this
  # variable is 0 up to rounding error and must still print as 0.00.
  z <- rep(c(0.1, 0.2, -0.3), 10)
  expect_lt(abs(mean(z)), 1e-15)
  r0 <- .rel_get("summarydata")(data = data.frame(z = z), vars = "z", summary_text = TRUE)
  expect_false(grepl("e-1[0-9]", .q_txt(r0$text$content)))

  # Ordinary magnitudes are unchanged.
  set.seed(302)
  age <- stats::rnorm(50, 60, 10)
  r1 <- .rel_get("summarydata")(data = data.frame(Age = age), vars = "Age", summary_text = TRUE)
  expect_match(.q_txt(r1$text$content), sprintf("%.2f", mean(age)), fixed = TRUE)
})

test_that("summarydata high-missingness notice is grammatical with one available observation", {
  r <- .rel_get("summarydata")(data = data.frame(a = c(5, NA, NA, NA), b = 1:4), vars = c("a", "b"))
  nt <- paste(.q_notices(r), collapse = " ")
  expect_match(nt, "estimates use the single available observation", fixed = TRUE)
  expect_false(grepl("1 available observations", nt, fixed = TRUE))
})

# ---- reportcat ---------------------------------------------------------------------------

.q_rc <- function(data, vars, w = NULL) {
  if (!is.null(w)) {
    attr(data, "jmv-weights") <- w
    attr(data, "jmv-weights-name") <- "wt"
  }
  .q_run("reportcat", data, vars = vars, showSummaries = TRUE, showInterpretation = TRUE,
         showReportSentences = TRUE, showAssumptions = TRUE)
}

test_that("reportcat prints fractional weighted counts to four significant digits", {
  # base::format on purpose: under R CMD check the test environment sees jmvcore::format first.
  set.seed(401)
  d <- data.frame(sex = factor(sample(c("F", "M"), 60, TRUE)))
  w <- stats::runif(60, 0.2, 2)
  sums <- tapply(w, d$sex, sum)
  r <- .q_rc(d, "sex", w)
  s <- .q_txt(r$reportSentences$content)
  top <- names(sums)[which.max(sums)]
  expect_match(s, sprintf("'%s' accounted for the largest share of valid weight (%s of %s,", top,
                          base::format(max(sums), digits = 4), base::format(sum(w), digits = 4)), fixed = TRUE)
  shown <- paste(s, .q_txt(r$text$content), .q_txt(r$clinicalSummary$content), paste(.q_notices(r), collapse = " "))
  expect_false(grepl("[0-9]\\.[0-9]{5,}", shown))
})

test_that("reportcat discloses rows whose weight is missing", {
  d <- data.frame(g = factor(c("A", "B", "A", "B", "A")))
  r <- .q_rc(d, "g", c(NA, 2, 3, NA, 1))
  expect_true(any(grepl("Rows with a missing weight: 2.", .q_notices(r), fixed = TRUE)))
  r0 <- .q_rc(d, "g", c(1, 2, 3, 1, 1))
  expect_false(any(grepl("missing weight", .q_notices(r0), fixed = TRUE)))
})

test_that("reportcat clinical summary does not round a rate the notice calls above 20% down to 20.0%", {
  g <- factor(c(rep(NA, 2001), rep(c("a", "b"), length.out = 7999)))
  expect_gt(mean(is.na(g)), 0.20)
  r <- .q_rc(data.frame(g = g), "g")
  cs <- .q_txt(r$clinicalSummary$content)
  expect_false(grepl("Missing values: 20.0% of cases", cs, fixed = TRUE))
  expect_match(cs, sprintf("Missing values: %.2f%% of cases", 100 * mean(is.na(g))), fixed = TRUE)
})

test_that("reportcat does not list every level of an all-unique variable as the most frequent", {
  ids <- factor(sprintf("S%02d", 1:40))
  r <- .q_rc(data.frame(id = ids), "id")
  s <- .q_txt(r$reportSentences$content)
  expect_match(s, "40 categories were equally the most frequent", fixed = TRUE)
  expect_match(s, "'S05'", fixed = TRUE)
  expect_false(grepl("'S06'", s, fixed = TRUE))
  # a genuine small tie is still spelled out
  r2 <- .q_rc(data.frame(g = factor(rep(c("Low", "High", "Mid"), c(10, 10, 4)))), "g")
  expect_match(.q_txt(r2$reportSentences$content), "were equally the most frequent categories", fixed = TRUE)
})
