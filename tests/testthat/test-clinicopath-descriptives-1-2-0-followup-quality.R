# Release 1.2.0 follow-up, group "quality": checkdata, dataquality, summarydata, reportcat.
# One block per deferred finding. Every oracle is computed here in base R.

# Source tree: the local DESCRIPTION. R CMD check runs the installed tests, which have none.
.rel_pkg <- local({
    d <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(d)) as.character(read.dcf(d, "Package")[1L]) else testthat::testing_package()
})
stopifnot(is.character(.rel_pkg), length(.rel_pkg) == 1L, nzchar(.rel_pkg))
.rel_get <- function(name) get(name, envir = asNamespace(.rel_pkg), inherits = FALSE)

.fq_run <- function(analysis, data, ...) {
  a <- .rel_get(paste0(analysis, "Class"))$new(
    options = .rel_get(paste0(analysis, "Options"))$new(...), data = data)
  a$run()
  a$results
}
.fq_cd <- function(data, var, ...) .fq_run("checkdata", data, var = var, ...)
.fq_txt <- function(x) gsub("[ \t\r\n]+", " ", gsub("<[^>]+>", " ", as.character(x)))
# All Html / Preformatted text of a results tree, tags removed.
.fq_alltext <- function(r) {
  out <- vapply(names(r), function(nm) {
    it <- r[[nm]]
    if (inherits(it, c("Html", "Preformatted"))) .fq_txt(it$content) else ""
  }, character(1))
  paste(out, collapse = " ")
}
.fq_notices <- function(r) {
  items <- r$.__enclos_env__$private$.items
  out <- vapply(items, function(it) if (inherits(it, "Notice")) paste(it$content, collapse = " ") else NA_character_,
                character(1))
  unname(out[!is.na(out)])
}
.fq_notes <- function(tbl) {
  vapply(tbl$.__enclos_env__$private$.notes, function(n) as.character(n$note), character(1))
}

# ---- checkdata ---------------------------------------------------------------------------

test_that("checkdata uses the singular for a single observation and a single category", {
  # "0/1 observations" is a fraction and is left alone
  plural_one <- "(^|[^0-9./])1 (observations|rows|complete observations|unique categories)"

  one <- data.frame(x = 5)
  expect_identical(nrow(one), 1L)
  r <- .fq_cd(one, "x", showSummary = TRUE)
  said <- paste(c(r$qualityText$content, .fq_txt(r$naturalSummary$content), .fq_notices(r)), collapse = " ")
  expect_false(grepl(plural_one, said))
  expect_match(r$qualityText$content, "Constant: 1 distinct value across 1 complete observation)", fixed = TRUE)
  expect_match(.fq_txt(r$naturalSummary$content), "This numeric variable contains 1 observation with 0.0% missing data", fixed = TRUE)
  expect_true(any(grepl("(n=1 complete of 1 row)", .fq_notices(r), fixed = TRUE)))
  expect_true(any(grepl("the variable has 1 complete observation.", .fq_notices(r), fixed = TRUE)))
  expect_true(any(grepl("Quality assessment completed: 1 observation (1 complete)", .fq_notices(r), fixed = TRUE)))

  one_cat <- data.frame(g = factor("A"))
  r <- .fq_cd(one_cat, "g", showSummary = TRUE)
  said <- paste(c(r$qualityText$content, .fq_txt(r$naturalSummary$content), .fq_notices(r)), collapse = " ")
  expect_false(grepl(plural_one, said))
  expect_match(.fq_txt(r$naturalSummary$content), "contains 1 observation in 1 category with", fixed = TRUE)
  expect_true(any(grepl("completed for 1 complete observation out of 1.", .fq_notices(r), fixed = TRUE)))

  # several rows, one category: the count of rows stays plural, the category does not
  same <- data.frame(g = factor(c("A", "A", "A", NA)))
  expect_identical(length(unique(stats::na.omit(same$g))), 1L)
  r <- .fq_cd(same, "g", showSummary = TRUE)
  expect_match(.fq_txt(r$naturalSummary$content), "contains 4 observations in 1 category with 25.0% missing data (1/4 cases)", fixed = TRUE)
  expect_true(any(grepl("all 3 complete observations hold the same value", .fq_notices(r), fixed = TRUE)))

  one_lgl <- data.frame(x = TRUE)
  r <- .fq_cd(one_lgl, "x", showSummary = TRUE)
  expect_match(.fq_txt(r$naturalSummary$content), "contains 1 observation (1 distinct value) with", fixed = TRUE)
})

test_that("checkdata does not penalize infants in an age column recorded in decimal years", {
  set.seed(201)
  paed <- c(0.2, 0.5, round(stats::runif(78, 1, 17), 1))
  expect_true(any(paed > 0 & paed < 1))
  expect_true(any(paed[paed >= 1] != round(paed[paed >= 1])))   # recorded in decimal years
  d <- data.frame(a = paed)
  names(d) <- "Age at diagnosis (years)"
  r <- .fq_cd(d, "Age at diagnosis (years)", showPatterns = TRUE)
  expect_match(r$qualityText$content, "- 0 / 20 pts  (0 plausibility checks failed: age rule)", fixed = TRUE)
  expect_false(any(grepl("Fractional age", r$patterns$asDF$description, fixed = TRUE)))
  expect_false(any(grepl("plausibility", .fq_notices(r), ignore.case = TRUE)))

  # whole-year ages with two values below 1: the years-against-months question stands
  adult <- c(0.2, 0.5, round(stats::runif(78, 30, 80)))
  expect_false(any(adult[adult >= 1] != round(adult[adult >= 1])))
  d <- data.frame(Age = adult)
  r <- .fq_cd(d, "Age", showPatterns = TRUE)
  expect_match(r$qualityText$content, "- 5 / 20 pts  (1 plausibility check failed: age rule)", fixed = TRUE)
  expect_true(any(grepl("Fractional age <1 detected", r$patterns$asDF$description, fixed = TRUE)))
})

test_that("checkdata counts a blank label as missing, not as a category", {
  set.seed(202)
  x <- sample(c("", "  ", "Negative", "Positive", "Positive"), 120, TRUE)
  n_blank <- sum(!nzchar(trimws(x)))
  n_levels <- length(unique(x[nzchar(trimws(x))]))
  expect_gt(n_blank, 10)
  expect_identical(n_levels, 2L)

  for (d in list(data.frame(er = x, stringsAsFactors = FALSE), data.frame(er = factor(x)))) {
    r <- .fq_cd(d, "er", showDistribution = TRUE)
    mv <- r$missingVals$asDF
    expect_identical(as.character(mv$value[2]), sprintf("%d (%.1f%%)", n_blank, round(100 * n_blank / 120, 1)))
    expect_identical(as.character(mv$value[3]), sprintf("%d (%.1f%%)", 120L - n_blank, 100 - round(100 * n_blank / 120, 1)))
    expect_match(as.character(mv$value[4]), sprintf("^%d \\(", n_levels))
    expect_equal(as.numeric(r$distribution$asDF$value[1]), n_levels)
    expect_true(any(.fq_notes(r$missingVals) ==
      sprintf("%d blank values (empty or whitespace-only text) are counted as missing.", n_blank)))
  }

  r <- .fq_cd(data.frame(er = factor(c("", rep(c("a", "b"), 20)))), "er")
  expect_true(any(.fq_notes(r$missingVals) == "1 blank value (empty or whitespace-only text) is counted as missing."))

  # nothing blank: no note, counts as before
  r <- .fq_cd(data.frame(er = factor(rep(c("a", "b"), 20))), "er")
  expect_false(any(grepl("blank", .fq_notes(r$missingVals), fixed = TRUE)))
  expect_identical(as.character(r$missingVals$asDF$value[2]), "0 (0.0%)")
})

test_that("checkdata does not call the CV of a coded variable appropriate while advising an ordinal analysis", {
  set.seed(203)
  grade <- sample(1:3, 250, TRUE, c(.3, .5, .2))
  expect_identical(length(unique(grade)), 3L)
  r <- .fq_cd(data.frame(Grade = grade), "Grade", showDistribution = TRUE, showPatterns = TRUE)
  cv <- r$distribution$asDF[5, ]
  expect_equal(as.numeric(cv$value), round(100 * stats::sd(grade) / mean(grade), 2))
  expect_true("Distinct Values" %in% r$patterns$asDF$pattern)
  expect_false(grepl("appropriate for ratio scale data", cv$interpretation, fixed = TRUE))
  expect_match(as.character(cv$interpretation), "few distinct values and may be a code or a grade", fixed = TRUE)

  # a measurement keeps the unqualified reading
  r <- .fq_cd(data.frame(x = stats::rnorm(250, 50, 8)), "x", showDistribution = TRUE, showPatterns = TRUE)
  expect_false("Distinct Values" %in% r$patterns$asDF$pattern)
  expect_match(as.character(r$distribution$asDF$interpretation[5]), "appropriate for ratio scale data", fixed = TRUE)
})

# ---- summarydata -------------------------------------------------------------------------

test_that("summarydata prints a sub-precision statistic the same way in the summary table and in the text", {
  set.seed(204)
  d <- data.frame(vaf = stats::runif(60, 0, 0.004),
                  neg = rep(c(-0.0001, -0.00009), 30),
                  age = stats::rnorm(60, 60, 10))
  r <- .fq_run("summarydata", d, vars = names(d), summary_text = TRUE, styledTable = TRUE)
  txt <- .fq_txt(r$text$content)
  tab <- .fq_txt(r$text1$content)
  expect_true(nzchar(tab))

  # Decimals of mean, median and SD: vaf spreads over 0.001, so 5 for its values and one more for mean and SD.
  # neg is recorded with 5; its median lies between two recorded values and its SD needs two significant digits.
  places <- list(vaf = c(6, 5, 6), neg = c(6, 6, 7))
  for (v in names(places)) {
    stats3 <- c(mean(d[[v]]), stats::median(d[[v]]), stats::sd(d[[v]]))
    for (i in 1:3) {
      expect_lt(abs(stats3[i]), 0.005)                             # below 2 decimals
      shown <- sprintf("%.*f", places[[v]][i], stats3[i])
      expect_match(txt, shown, fixed = TRUE)
      expect_match(tab, sub("^-", "\u2212", shown), fixed = TRUE)
    }
  }
  # no sub-precision statistic is left as a bare zero in the table
  expect_false(grepl("(^| )0\\.00( |$)", tab))
  # an ordinary variable has the same decimals in both places
  expect_match(txt, sprintf("Mean %.3f (SD %.3f)", mean(d$age), stats::sd(d$age)), fixed = TRUE)
  expect_match(tab, sprintf("%.3f %.2f %.3f", mean(d$age), stats::median(d$age), stats::sd(d$age)), fixed = TRUE)

  # the fallback table (a variable with one valid value) follows the same rule
  d1 <- data.frame(vaf = c(0.0004, NA, NA), x = c(1, 2, 3))
  r <- .fq_run("summarydata", d1, vars = names(d1), summary_text = TRUE, styledTable = TRUE)
  tab <- .fq_txt(r$text1$content)
  expect_match(.fq_txt(r$text$content), "Mean 0.0004", fixed = TRUE)
  expect_match(tab, "Dataset Summary", fixed = TRUE)
  expect_match(tab, "vaf numeric 1 2 0.0004", fixed = TRUE)
  expect_match(tab, "x numeric 3 0 2.0 1.0 1 1.5 2.0 2.5 3", fixed = TRUE)
})

# ---- reportcat ---------------------------------------------------------------------------

test_that("reportcat does not print a range when every variable has the same missing rate", {
  a <- factor(rep(c("x", "y"), 56)); a[1] <- NA
  b <- factor(rep(c("p", "q"), 56)); b[2] <- NA
  expect_identical(mean(is.na(a)), mean(is.na(b)))
  rate <- sprintf("%.1f%%", round(100 * mean(is.na(a)), 1))
  said <- .fq_alltext(.fq_run("reportcat", data.frame(a = a, b = b), vars = c("a", "b"), showInterpretation = TRUE))
  expect_false(grepl("range from", said, fixed = TRUE))
  expect_match(said, sprintf("Missing values: %s in each of the analyzed variables.", rate), fixed = TRUE)

  # different rates still give the range
  b[3:9] <- NA
  said <- .fq_alltext(.fq_run("reportcat", data.frame(a = a, b = b), vars = c("a", "b"), showInterpretation = TRUE))
  expect_match(said, sprintf("Missing values range from %s to %.1f%%", rate, round(100 * mean(is.na(b)), 1)), fixed = TRUE)
})

test_that("reportcat sentences round an exact tie the way the results table prints it", {
  # The Summary Table cell holds the proportion and the jamovi client prints it with
  # (100 * p).toFixed(1), which takes an exact tie upward: 6.25 -> "6.3".
  client <- function(p) sprintf("%.1f%%", floor(p * 1000 + 0.5) / 10)
  d <- data.frame(a = factor(c(rep("x", 7), rep("y", 105))))
  p <- 7 / 112
  expect_identical(p * 100, 6.25)                                   # exactly representable tie
  expect_identical(client(p), "6.3%")
  r <- .fq_run("reportcat", d, vars = "a", showSummaries = TRUE)
  tab <- r$frequencies$asDF
  expect_equal(tab$validPercent[tab$level == "x"], p)
  said <- .fq_alltext(r)
  expect_match(said, paste0("x: n = 7, ", client(p), " of valid cases"), fixed = TRUE)
  expect_false(grepl("6.2%", said, fixed = TRUE))
  # the complementary share is not a round-to-even case and is unchanged
  expect_match(said, paste0("y: n = 105, ", client(105 / 112), " of valid cases"), fixed = TRUE)
})

# ---- dataquality -------------------------------------------------------------------------

test_that("dataquality text rounds an exact tie the way the Variable Quality Summary table prints it", {
  client <- function(p) sprintf("%.1f%%", floor(p * 1000 + 0.5) / 10)
  d <- data.frame(v = c(NA, NA, 1:30), w = c(rep(1, 3), 4:32))
  expect_identical(100 * mean(is.na(d$v)), 6.25)
  dup <- (32 - length(unique(d$w))) / 32
  expect_identical(100 * dup, 6.25)
  r <- .fq_run("dataquality", d, vars = c("v", "w"), check_missing = TRUE, check_duplicates = TRUE)
  qs <- r$qualitySummary$asDF
  expect_equal(qs$missing_pct[1], 2 / 32)
  expect_equal(qs$dup_pct[2], dup)
  said <- .fq_txt(r$text$content)
  expect_match(said, paste0("Missing: 2/32 (", client(2 / 32), ")"), fixed = TRUE)
  expect_match(said, paste0("Duplicates: 2 (", client(dup), " of non-missing)"), fixed = TRUE)
  expect_false(grepl("6.2%", said, fixed = TRUE))
})

# ---- second batch: findings from the rendered example outputs ---------------------------

test_that("summarydata prints the sparkline minimum and maximum as plain numbers", {
  d <- data.frame(small = c(0.2, 0.7, 0.45, 0.33, 0.61, 0.5, 0.29, 0.66),
                  signed = c(-0.743, 2.57, 0.1, 1.2, -0.2, 0.9, 1.7, 0.3))
  r <- .fq_run("summarydata", d, vars = names(d), styledTable = TRUE)
  html <- as.character(r$text1$content)
  labels <- regmatches(html, gregexpr("<text[^>]*>[^<]*</text>", html))[[1]]
  labels <- sub("</text>$", "", sub("^<text[^>]*>", "", labels))
  expect_length(labels, 4L)                                # minimum and maximum of two variables
  expect_identical(labels, c("0.2", "0.7", "-0.743", "2.57"))
  expect_equal(as.numeric(labels), c(range(d$small), range(d$signed)))
  expect_false(any(grepl("[0-9] ?[a-zA-Z\u00b5]", labels)))  # no SI suffix such as "700 m"
})

test_that("the four analyses write whole singular and plural sentences, never '(s)'", {
  shortcut <- "\\((s|es)\\)"
  tukey_n <- function(x) {
    q <- stats::quantile(x, c(.25, .75), names = FALSE)
    sum(x < q[1] - 1.5 * diff(q) | x > q[2] + 1.5 * diff(q))
  }

  # summarydata: one flagged observation, then two
  one <- c(2, 3, 3, 4, 4, 4, 5, 5, 6, 40)
  two <- c(one, -30)
  expect_identical(tukey_n(one), 1L)
  expect_identical(tukey_n(two), 2L)
  r <- .fq_run("summarydata", data.frame(x = one, dead = NA_real_), vars = c("x", "dead"), outliers = TRUE,
               summary_text = TRUE, styledTable = TRUE, report_sentences = TRUE)
  said <- paste(.fq_alltext(r), paste(.fq_notices(r), collapse = " "))
  expect_false(grepl(shortcut, said))
  expect_match(.fq_txt(r$outlierReport$content), "1 observation flagged (value: 40).", fixed = TRUE)
  r <- .fq_run("summarydata", data.frame(x = two), vars = "x", outliers = TRUE)
  expect_match(.fq_txt(r$outlierReport$content), "2 observations flagged (values: -30, 40).", fixed = TRUE)
  r <- .fq_run("summarydata", data.frame(x = c(7, NA, NA)), vars = "x")
  expect_true(any(grepl("x has only 1 non-missing observation;", .fq_notices(r), fixed = TRUE)))

  # dataquality: one variable above 50% missing, duplicate rows that contain NA
  set.seed(211)
  d <- data.frame(a = c(stats::rnorm(8), rep(NA, 12)), b = stats::rnorm(20), g = rep(c("u", "v"), 10))
  d <- rbind(d, d[c(9, 9), ])
  expect_identical(sum(colMeans(is.na(d[c("a", "b")])) > 0.5), 1L)
  r <- .fq_run("dataquality", d, vars = names(d), check_duplicates = TRUE, row_level_duplicates = TRUE,
               check_missing = TRUE, showSummary = TRUE, showRecommendations = TRUE, showExplanations = TRUE)
  said <- paste(.fq_alltext(r), paste(.fq_notices(r), collapse = " "), paste(.fq_notes(r$qualitySummary), collapse = " "))
  expect_false(grepl(shortcut, said))
  expect_match(said, "1 variable exceeds 50% missingness: a.", fixed = TRUE)

  # reportcat: one selected variable is entirely missing
  r <- .fq_run("reportcat", data.frame(k = factor(rep(c("p", "q"), 10)), gone = factor(rep(NA_character_, 20))),
               vars = c("k", "gone"), showSummaries = TRUE, showInterpretation = TRUE, showReportSentences = TRUE, showAssumptions = TRUE)
  said <- paste(.fq_alltext(r), paste(.fq_notices(r), collapse = " "))
  expect_false(grepl(shortcut, said))

  # checkdata: a failed plausibility check on an age column
  r <- .fq_cd(data.frame(age = c(seq(20, 78, by = 2), 150, 160)), "age", showSummary = TRUE, showOutliers = TRUE)
  said <- paste(.fq_alltext(r), paste(.fq_notices(r), collapse = " "))
  expect_false(grepl(shortcut, said))
  expect_match(.fq_txt(r$naturalSummary$content), "Clinical plausibility checks that failed: 1 (counted per check, not per value).", fixed = TRUE)
})

test_that("checkdata does not report or grade a coefficient of variation for a variable with negative values", {
  resp <- c(-100, -50, -30, -10, 0, 5, 10, 20, 40, 60, 80, 120, -70, 15, 33)
  expect_true(any(resp < 0))
  expect_gt(abs(100 * stats::sd(resp) / mean(resp)), 500)     # the number that used to be graded "very high"
  r <- .fq_cd(data.frame(ResponseValue = resp), "ResponseValue", showDistribution = TRUE, showSummary = TRUE)
  expect_identical(r$distribution$getCell(rowKey = "coeff_var", "value")$value, "")
  note <- as.character(r$distribution$getCell(rowKey = "coeff_var", "interpretation")$value)
  expect_match(note, "Not reported: the variable has negative values", fixed = TRUE)
  expect_false(grepl("relative variability", note, fixed = TRUE))
  expect_false(grepl("CV = ", r$qualityText$content, fixed = TRUE))
  expect_match(r$qualityText$content, "(CV not reported: negative values, so not a ratio scale)", fixed = TRUE)
  expect_match(r$qualityText$content, sprintf("SD = %.3f", stats::sd(resp)), fixed = TRUE)

  # the same magnitudes without a sign keep their CV
  r <- .fq_cd(data.frame(v = abs(resp) + 1), "v", showDistribution = TRUE, showSummary = TRUE)
  expect_equal(as.numeric(r$distribution$getCell(rowKey = "coeff_var", "value")$value),
               round(100 * stats::sd(abs(resp) + 1) / mean(abs(resp) + 1), 2))
})

test_that("checkdata grade A text agrees with a deducted outlier penalty and with the listed concerns", {
  x <- c(50 + 5 * stats::qnorm(stats::ppoints(94)), 150, 160, 170, 180, 190, 200)
  # oracle: the six planted values are outside the Tukey fences and beyond a modified z of 3.5
  q <- stats::quantile(x, c(.25, .75), names = FALSE)
  out_iqr <- x < q[1] - 1.5 * diff(q) | x > q[2] + 1.5 * diff(q)
  out_mad <- abs(x - stats::median(x)) / stats::mad(x) > 3.5
  expect_identical(which(out_iqr & out_mad), 95:100)
  expect_identical(sum(out_iqr | out_mad), 6L)               # 6 of 100: the 5-10% band, 10 points

  r <- .fq_cd(data.frame(x = x), "x", showSummary = TRUE, showOutliers = TRUE)
  qt <- r$qualityText$content
  ns <- .fq_txt(r$naturalSummary$content)
  lines <- strsplit(qt, "\n", fixed = TRUE)[[1]]
  grade_line <- grep("heuristic grade", lines, ignore.case = TRUE, value = TRUE)
  expect_length(grade_line, 1L)
  expect_match(grade_line, "A - Excellent (90-100)", fixed = TRUE)
  expect_false(grepl("\\([^()]*\\(", grade_line))            # no nested parentheses
  expect_match(qt, "-10 / 30 pts", fixed = TRUE)
  expect_match(qt, "Elevated outlier rate (5-10%)", fixed = TRUE)

  expect_false(grepl("does not penalize at this rate", paste(qt, ns), fixed = TRUE))
  expect_false(grepl("Few quality concerns", qt, fixed = TRUE))
  expect_false(grepl("suitable for planned analyses", qt, fixed = TRUE))
  expect_match(qt, "The concerns listed above cost too few points to lower the grade", fixed = TRUE)
  expect_match(ns, "although the outlier screen flagged values and deducted 10 points", fixed = TRUE)
})

test_that("checkdata passes the modal frequency as a whole number", {
  g <- factor(rep(c("a", "b", "c"), c(78, 15, 7)))
  r <- .fq_cd(data.frame(g = g), "g", showDistribution = TRUE)
  modal <- r$distribution$getCell(rowKey = "modal_category", "value")$value
  expect_true(is.integer(modal))
  expect_identical(modal, max(table(g))[[1]])
  expect_true(is.integer(r$distribution$getCell(rowKey = "num_categories", "value")$value))
})

test_that("the IQR outlier rule is not applied when Q1 = Q3, and the output says so", {
  zi <- c(rep(0, 40), 1, 2, 300)
  expect_identical(unname(stats::IQR(zi)), 0)
  expect_identical(stats::mad(zi), 0)
  ordinary <- c(2, 3, 3, 4, 4, 4, 5, 5, 6, 40, 3, 4, 5, 4, 3, 5, 4, 6, 2, 4, 5, 3, 4, 4, 5, 3, 6, 4, 5, 2, 3, 4, 5,
                4, 3, 5, 4, 6, 2, 4, 5, 3, 4)
  q <- stats::quantile(ordinary, c(.25, .75), names = FALSE)
  n_ord <- sum(ordinary < q[1] - 1.5 * diff(q) | ordinary > q[2] + 1.5 * diff(q))
  expect_gt(n_ord, 0L)

  # dataquality: blank outlier cells for the zero-IQR variable only
  d <- data.frame(zi = zi, const = 4, ordinary = ordinary)
  r <- .fq_run("dataquality", d, vars = names(d))
  qs <- r$qualitySummary
  expect_identical(qs$getCell(rowKey = "zi", "outliers")$value, "")
  expect_identical(qs$getCell(rowKey = "zi", "outlier_pct")$value, "")
  expect_equal(qs$getCell(rowKey = "const", "outliers")$value, 0)
  expect_equal(qs$getCell(rowKey = "ordinary", "outliers")$value, n_ord)
  expect_true(any(grepl("The rule is not applied to these variables and their outlier cells are blank.",
                        .fq_notes(qs), fixed = TRUE)))

  # summarydata: nothing is flagged, the panel and a notice say why
  r <- .fq_run("summarydata", data.frame(zi = zi), vars = "zi", outliers = TRUE)
  rep_txt <- .fq_txt(r$outlierReport$content)
  expect_match(rep_txt, "rule was not applied", fixed = TRUE)
  expect_false(grepl("flagged \\(value", rep_txt))
  expect_true(any(grepl("outlier rule was not applied to it", .fq_notices(r), fixed = TRUE)))

  # checkdata, n >= 11: the IQR count is blank; a value is listed only when |z| > 3 as well
  r <- .fq_cd(data.frame(zi = zi), "zi", showOutliers = TRUE)
  ms <- r$outlierMethodSummary
  expect_identical(ms$getCell(rowKey = "iqr", "outliers_detected")$value, "")
  expect_match(as.character(ms$getCell(rowKey = "iqr", "note")$value), "Count not reported: Q1 = Q3 (IQR = 0)", fixed = TRUE)
  z_big <- which(abs((zi - mean(zi)) / stats::sd(zi)) > 3)
  expect_identical(z_big, 43L)
  expect_identical(as.integer(r$outliers$asDF$rowNumber), z_big)

  # checkdata, n <= 10: |z| > 3 is unreachable and MAD = 0, so no rule can flag anything
  small <- c(1, 1, 1, 1, 1, 1, 1, 3)
  expect_identical(unname(stats::IQR(small)), 0)
  expect_lt((length(small) - 1) / sqrt(length(small)), 3)     # largest attainable |z|
  r <- .fq_cd(data.frame(s = small), "s", showOutliers = TRUE, showSummary = TRUE)
  expect_identical(nrow(r$outliers$asDF), 0L)
  expect_identical(r$outlierMethodSummary$getCell(rowKey = "iqr", "outliers_detected")$value, "")
  expect_match(.fq_txt(r$outliers$notes$empty$note), "No outlier screening was performed", fixed = TRUE)
  expect_match(as.character(r$outliers$notes$empty$note), "Q1 = Q3 (IQR = 0) leaves the IQR and MAD rules without a usable scale", fixed = TRUE)
  # the grade text agrees: not assessed, no "informative flags" that do not exist
  expect_match(r$qualityText$content, "Not assessed - with 10 or fewer values and heavy ties no outlier rule can be applied", fixed = TRUE)
  expect_false(grepl("single-method informative flags", r$qualityText$content, fixed = TRUE))
  expect_false(grepl("informative only", r$noOutliers$title, ignore.case = TRUE))
})

test_that("summarydata and checkdata do not apply the IQR rule when more than two thirds of the values are tied", {
  tied <- c(rep(0, 70), 1:30)
  q <- stats::quantile(tied, c(.25, .75), names = FALSE)
  expect_gt(diff(q), 0)                                       # not the IQR = 0 case
  expect_gt(max(table(tied)) / length(tied), 2 / 3)
  beyond <- tied > q[2] + 1.5 * diff(q)
  expect_gt(sum(beyond) / sum(tied != 0), 0.5)                # the fences would flag most non-zero values
  expect_identical(stats::mad(tied), 0)

  r <- .fq_run("summarydata", data.frame(tied = tied), vars = "tied", outliers = TRUE)
  rep_txt <- .fq_txt(r$outlierReport$content)
  expect_match(rep_txt, "70 of 100 observed values are identical", fixed = TRUE)
  expect_false(grepl("flagged \\(value", rep_txt))
  expect_true(any(grepl("70 of 100 observed values are identical", .fq_notices(r), fixed = TRUE)))

  r <- .fq_cd(data.frame(tied = tied), "tied", showOutliers = TRUE)
  ms <- r$outlierMethodSummary
  expect_identical(ms$getCell(rowKey = "iqr", "outliers_detected")$value, "")
  expect_match(as.character(ms$getCell(rowKey = "iqr", "note")$value), "more than two thirds of the values are tied", fixed = TRUE)
  z_big <- which(abs((tied - mean(tied)) / stats::sd(tied)) > 3 & beyond)
  listed <- if (r$outliers$rowCount > 0) as.integer(r$outliers$asDF$rowNumber) else integer(0)
  expect_identical(listed, z_big)
  expect_false(grepl("inspect the IQR-flagged values manually", .fq_txt(r$noOutliers$content), fixed = TRUE))

  small <- c(1, 1, 1, 1, 1, 1, 2, 3)                          # 6 of 8 tied, IQR = 0.25
  expect_gt(unname(stats::IQR(small)), 0)
  r <- .fq_cd(data.frame(s = small), "s", showOutliers = TRUE)
  expect_equal(r$outliers$rowCount, 0)
  # raw content: the sentence contains "n<=10", which a tag stripper would cut at
  expect_match(as.character(r$noOutliers$content), "more than two thirds of the values are tied", fixed = TRUE)
})

test_that("dataquality: the missing-patterns plot reserves room for the rotated labels of its last columns", {
  # The legend of this plot sits below it, so nothing reserved space to the right of
  # the panel and the 45-degree labels of the last columns ran off the image. The
  # margin must grow with a long label at the right edge and stay at the default
  # 5 pt when every label fits above its own column.
  skip_if_not_installed("visdat")
  overhang <- .rel_get("dataqualityClass")$private_methods$.labelOverhang
  long <- data.frame(a = 1:5, b = c(1, NA, 3, 4, 5), a_very_long_variable_name_at_the_right_edge_of_the_plot = 1:5)
  short <- data.frame(a = 1:5, b = c(1, NA, 3, 4, 5), c = 1:5)
  p_long <- visdat::vis_miss(long, sort_miss = FALSE)
  p_short <- visdat::vis_miss(short, sort_miss = FALSE)
  m_long <- overhang(p_long, 900)
  expect_gt(m_long, 40)
  expect_lte(m_long, 0.3 * 900)
  expect_equal(overhang(p_short, 900), 5)
  expect_equal(overhang(p_long, NA_real_), 5)
  # the same long label on the left needs no extra room: its text runs over the panel
  p_left <- visdat::vis_miss(long[, 3:1], sort_miss = FALSE)
  expect_lt(overhang(p_left, 900), m_long)
})
