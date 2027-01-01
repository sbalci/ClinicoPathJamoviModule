# Regression cover for the defects found during the reportcat release review.
# Each block fails against the pre-review backend.

library(testthat)

rc_txt <- function(x) gsub("[[:space:]]+", " ", gsub("<br>", " | ", as.character(x)))

test_that("missing values are not rendered as a category", {
  # summary.factor() names its missing-count row "NAs" - no apostrophe - but the
  # backend filtered on "NA's", so the filter never matched and the missing count
  # was listed as though it were a level, with a percentage of missing/valid:
  #
  #   g has 6 rows and 2 levels.
  #   NAs: n = 3, 100% of valid cases.   <- missing, not a category
  #   B:   n = 2, 67% of valid cases.
  #   A:   n = 1, 33% of valid cases.
  #
  # The percentage exceeds 100% whenever missing outnumber observed cases.
  d <- data.frame(g = factor(c("A", "B", "B", NA, NA, NA)))
  out <- rc_txt(reportcat(data = d, vars = "g", showSummaries = TRUE)$text$content)

  expect_false(grepl("NAs:", out, fixed = TRUE))
  expect_false(grepl("NA's:", out, fixed = TRUE))
  expect_match(out, "Missing values: 3")
  expect_match(out, "A: n = 1")
  expect_match(out, "B: n = 2")

  # percentages are of valid cases and must not exceed 100 in total
  pcts <- as.numeric(gsub("%", "", regmatches(out, gregexpr("[0-9.]+%", out))[[1]]))
  expect_lte(sum(pcts), 101)   # allow 1 point of rounding slack
})

test_that("percentages of valid cases sum to 100 when missingness is heavy", {
  # 1 valid case out of 10; the missing row previously claimed 100%.
  d <- data.frame(g = factor(c("A", rep(NA, 9))))
  out <- rc_txt(reportcat(data = d, vars = "g", showSummaries = TRUE)$text$content)

  expect_match(out, "A: n = 1, 100\\.0% of valid cases")
  expect_match(out, "Missing values: 9")
  expect_false(grepl("n = 9", out, fixed = TRUE))
})

test_that("the level count matches the levels actually listed", {
  # A factor with a declared but unobserved level reported "has 4 rows and 2
  # levels" and then listed three.
  f <- factor(c("Present", "Absent", "Present", "Absent"),
              levels = c("Present", "Absent", "Equivocal"))
  out <- rc_txt(reportcat(data = data.frame(status = f), vars = "status", showSummaries = TRUE)$text$content)

  expect_match(out, "3 levels")
  expect_match(out, "1 of these levels has no observations")
  expect_match(out, "Equivocal: n = 0")

  # no such clause when every level is observed
  out2 <- rc_txt(reportcat(data = data.frame(status = droplevels(f)),
                           vars = "status", showSummaries = TRUE)$text$content)
  expect_match(out2, "2 levels")
  expect_false(grepl("no observations", out2))
})

test_that("the sparse-category warning counts observed categories only", {
  # table() keeps declared-but-unused levels at 0, and 0 < 5, so five declared
  # levels of which only two occur (30 cases each - nothing rare) produced
  # "3 categories with <5 cases. Consider combining rare categories."
  # Empty categories cannot be combined.
  f <- factor(rep(c("A", "B"), each = 30), levels = c("A", "B", "C", "D", "E"))
  guidance <- .native_notice_text(reportcat(data = data.frame(g = f), vars = "g"))
  expect_false(grepl("Fewer than 5 contributing rows", guidance, fixed = TRUE))

  # but genuinely rare observed categories are still flagged
  f2 <- factor(c(rep("A", 30), rep("B", 30), "C", "D"))
  guidance2 <- .native_notice_text(reportcat(data = data.frame(g = f2), vars = "g"))
  expect_match(guidance2, "Fewer than 5 contributing rows in at least one category of g", fixed = TRUE)
})

test_that("counts and percentages match a hand-computed frequency table", {
  set.seed(42)
  g <- factor(sample(c("G1", "G2", "G3"), 97, replace = TRUE,
                     prob = c(0.5, 0.3, 0.2)))
  g[1:7] <- NA
  d <- data.frame(grade = g)
  out <- rc_txt(reportcat(data = d, vars = "grade", showSummaries = TRUE)$text$content)

  tab <- table(g, useNA = "no")
  n_valid <- sum(!is.na(g))
  expect_equal(sum(tab), n_valid)

  # The backend pins scales::percent(accuracy = 0.1) so that the level list and
  # the copy-ready sentences never print two different percentages for the same
  # count; the expected strings have to use that same accuracy.
  pct <- scales::percent(as.numeric(tab) / n_valid, accuracy = 0.1)
  names(pct) <- names(tab)

  for (lv in names(tab)) {
    expect_match(out, sprintf("%s: n = %d", lv, tab[[lv]]), fixed = TRUE)
    expect_match(out, sprintf("%s: n = %d, %s of valid cases", lv, tab[[lv]], pct[[lv]]),
                 fixed = TRUE)
  }
  expect_match(out, sprintf("has %d rows", length(g)))
  expect_match(out, sprintf("Missing values: %d", sum(is.na(g))))
})

test_that("variable names containing a space survive the formula round-trip", {
  # constructFormula()/decomposeFormula() can mangle names with spaces, which
  # would break the downstream mydata[[var]] lookups.
  d <- data.frame(check.names = FALSE,
                  `Tumor Grade` = factor(c("G1", "G2", "G3", "G2")))
  out <- rc_txt(reportcat(data = d, vars = "Tumor Grade", showSummaries = TRUE)$text$content)

  expect_match(out, "Tumor Grade")
  expect_match(out, "G2: n = 2")
  expect_false(grepl("NA", out, fixed = TRUE))
})

test_that("panel visibility follows the options", {
  d <- data.frame(g = factor(c("A", "B", "B")),
                  allna = factor(rep(NA_character_, 3), levels = c("X", "Y")))

  # only the native table by default
  plain <- reportcat(data = d, vars = "g")
  expect_true(plain$frequencies$visible)
  for (item in c("todo", "text", "text1", "clinicalSummary", "reportSentences", "assumptions", "aboutAnalysis"))
    expect_false(plain[[item]]$visible, label = item)

  res <- reportcat(data = d, vars = "g", showSummaries = TRUE, showInterpretation = TRUE,
                   showReportSentences = TRUE, showAssumptions = TRUE, styledTable = TRUE)
  expect_false(res$todo$visible)
  for (item in c("text", "text1", "clinicalSummary", "reportSentences", "assumptions"))
    expect_true(res[[item]]$visible)
  expect_false(.native_notice_has(res, NULL, "excluded"))
  expect_false("error" %in% names(res))

  # terminal path (every selected variable empty) is fatal: jmvcore::reject()
  # names the variables; jamovi leaves the previous results in place under it
  expect_error(reportcat(data = d, vars = "allna"), "allna")

  # partial path: the empty variable is excluded and named, the rest runs
  res3 <- reportcat(data = d, vars = c("g", "allna"), showSummaries = TRUE)
  expect_true(.native_notice_has(res3, "STRONG_WARNING", "allna"))
  expect_true(res3$text$visible)
})

test_that("a high-cardinality variable is not lumped into '(Other)'", {
  # summary.factor() defaults to maxsum = 100 and collapses the tail; the
  # replacement uses table(), which has no such limit.
  d <- data.frame(id = factor(sprintf("L%03d", 1:150)))
  out <- rc_txt(reportcat(data = d, vars = "id", showSummaries = TRUE)$text$content)

  expect_false(grepl("(Other)", out, fixed = TRUE))
  expect_match(out, "150 levels")
  # Since the 2026-12 audit the first 100 levels are listed and the rest counted.
  expect_match(out, "L100: n = 1")
  expect_match(out, "50 further categories are not listed.", fixed = TRUE)
})
