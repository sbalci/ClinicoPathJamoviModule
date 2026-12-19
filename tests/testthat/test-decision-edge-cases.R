# ═══════════════════════════════════════════════════════════
# Edge Cases Tests: decision
# ═══════════════════════════════════════════════════════════
library(testthat)
data(decision_small, package = "ClinicoPath")
data(decision_large, package = "ClinicoPath")
data(decision_perfect, package = "ClinicoPath")
data(decision_poor, package = "ClinicoPath")
data(decision_rare, package = "ClinicoPath")
data(decision_common, package = "ClinicoPath")
data(decision_missing, package = "ClinicoPath")
data(decision_multilevel, package = "ClinicoPath")

test_that("decision handles small datasets", {
  result <- decision(
    data = decision_small,
    gold = "GoldStandard",
    goldPositive = "Positive",
    newtest = "NewTest",
    testPositive = "Positive",
    goldNegative = NULL,
    testNegative = NULL
  )
  expect_s3_class(result, "decisionResults")
  expect_true(nrow(decision_small) == 30)
})

test_that("decision handles large datasets efficiently", {
  result <- decision(
    data = decision_large,
    gold = "GoldStandard",
    goldPositive = "Positive",
    newtest = "NewTest",
    testPositive = "Positive",
    goldNegative = NULL,
    testNegative = NULL
  )
  expect_s3_class(result, "decisionResults")
  expect_true(nrow(decision_large) == 500)
})

test_that("decision handles perfect test performance", {
  result <- decision(
    data = decision_perfect,
    gold = "GoldStandard",
    goldPositive = "Positive",
    newtest = "PerfectTest",
    testPositive = "Positive",
    goldNegative = NULL,
    testNegative = NULL
  )
  expect_s3_class(result, "decisionResults")
})

test_that("decision handles poor test performance", {
  result <- decision(
    data = decision_poor,
    gold = "GoldStandard",
    goldPositive = "Positive",
    newtest = "PoorTest",
    testPositive = "Positive",
    goldNegative = NULL,
    testNegative = NULL
  )
  expect_s3_class(result, "decisionResults")
})

test_that("decision handles rare disease prevalence", {
  result <- decision(
    data = decision_rare,
    gold = "GoldStandard",
    goldPositive = "Positive",
    newtest = "NewTest",
    testPositive = "Positive",
    goldNegative = NULL,
    testNegative = NULL
  )
  expect_s3_class(result, "decisionResults")
  # Check prevalence is low
  prevalence <- mean(decision_rare$GoldStandard == "Positive")
  expect_lt(prevalence, 0.05)
})

test_that("decision handles common disease prevalence", {
  result <- decision(
    data = decision_common,
    gold = "GoldStandard",
    goldPositive = "Positive",
    newtest = "NewTest",
    testPositive = "Positive",
    goldNegative = NULL,
    testNegative = NULL
  )
  expect_s3_class(result, "decisionResults")
  # Check prevalence is high
  prevalence <- mean(decision_common$GoldStandard == "Positive")
  expect_gt(prevalence, 0.60)
})

test_that("decision handles missing data", {
  result <- decision(
    data = decision_missing,
    gold = "GoldStandard",
    goldPositive = "Positive",
    newtest = "NewTest",
    testPositive = "Positive",
    goldNegative = NULL,
    testNegative = NULL
  )
  expect_s3_class(result, "decisionResults")
  expect_true(any(is.na(decision_missing$GoldStandard)) ||
              any(is.na(decision_missing$NewTest)))
})

notices_text <- function(res)
  gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", paste(.native_notice_text(res), collapse = " ")))

test_that("an ambiguous third level is refused, not silently pooled into negative", {
  # NewTest is Negative/Positive/Indeterminate. Pooling Indeterminate into the
  # negative arm used to be the default, and it inflates the specificity
  # denominator with cases the test was never right about. The level must now be
  # named; an indeterminate result is not a negative result. Since the negative-level boxes allow
  # None (2026-10-21), an empty box is a selection in progress: an INFO and nothing computed, not
  # an error state - the protection is that no estimate is produced until the level is chosen.
  result <- suppressWarnings(ClinicoPath::decision(
    data = decision_multilevel,
    gold = "GoldStandard", goldPositive = "Positive", goldNegative = NULL,
    newtest = "NewTest",   testPositive = "Positive", testNegative = NULL
  ))
  expect_s3_class(result, "decisionResults")
  expect_true(all(is.na(result$ratioTable$asDF[, c("Sens", "Spec", "LRP", "LRN")])))
  expect_match(notices_text(result), "cannot be inferred")
  expect_match(notices_text(result), "Indeterminate")
})

test_that("naming the negative level excludes the third level rather than pooling it", {
  result <- decision(
    data = decision_multilevel,
    gold = "GoldStandard", goldPositive = "Positive", goldNegative = "Negative",
    newtest = "NewTest",   testPositive = "Positive", testNegative = "Negative"
  )
  expect_s3_class(result, "decisionResults")
  expect_match(notices_text(result), "excluded from analysis")

  # The excluded cases must not appear in any denominator.
  n <- as.data.frame(result$nTable)
  kept <- sum(decision_multilevel$NewTest %in% c("Positive", "Negative") &
              decision_multilevel$GoldStandard %in% c("Positive", "Negative"))
  expect_equal(n$TotalPop[1], kept)
})

test_that("a two-level variable still infers its negative level with no ceremony", {
  # The naming requirement must bite only where the name is genuinely ambiguous,
  # otherwise every ordinary binary analysis breaks for no statistical gain.
  result <- decision(
    data = decision_small,
    gold = "GoldStandard", goldPositive = "Positive", goldNegative = NULL,
    newtest = "NewTest",   testPositive = "Positive", testNegative = NULL
  )
  expect_s3_class(result, "decisionResults")
  expect_false(grepl("cannot be inferred", notices_text(result)))
  expect_equal(as.data.frame(result$nTable)$TotalPop[1], nrow(decision_small))
})

test_that("omitting a required variable shows the welcome panel, not an error", {
  # A jamovi analysis must not throw when the user has not finished choosing
  # variables - the GUI re-runs it on every edit. These blocks demanded an
  # exception, i.e. the opposite of the intended contract. Verified behaviour:
  # the analysis returns cleanly and the "Getting Started" panel stays visible.
  r1 <- decision(
    data = decision_small, gold = "GoldStandard", goldPositive = "Positive",
    newtest = NULL, testPositive = NULL, goldNegative = NULL, testNegative = NULL)
  expect_s3_class(r1, "decisionResults")
  expect_true(r1$welcome$visible)

  r2 <- decision(
    data = decision_small, newtest = "NewTest", testPositive = "Positive",
    gold = NULL, goldPositive = NULL, goldNegative = NULL, testNegative = NULL)
  expect_s3_class(r2, "decisionResults")
  expect_true(r2$welcome$visible)

  # and with everything supplied the panel steps out of the way
  r3 <- decision(
    data = decision_small, gold = "GoldStandard", goldPositive = "Positive",
    newtest = "NewTest", testPositive = "Positive",
    goldNegative = NULL, testNegative = NULL)
  expect_false(r3$welcome$visible)
})

test_that("decision validates prevalence bounds", {
  # pprob accepts a proportion strictly between 0 and 1: min 1e-9, max 0.999999999 in
  # decision.a.yaml since 9d2516f0a (2026-10-04). The old floor was 0.001, which shut out
  # rare-disease screening prevalences such as 0.0005.
  run_pprob <- function(p) decision(
    data = decision_small, gold = "GoldStandard", goldPositive = "Positive",
    newtest = "NewTest", testPositive = "Positive", pp = TRUE, pprob = p,
    goldNegative = NULL, testNegative = NULL)
  bound_msg <- "pprob must be between 1e-09 and 0.999999999"

  # 0 and 1 are not prevalences a predictive value can be computed from
  expect_error(run_pprob(0), bound_msg, fixed = TRUE)
  expect_error(run_pprob(1.0), bound_msg, fixed = TRUE)

  # below the old 0.001 floor: now accepted, and the supplied prior is the one used
  r <- run_pprob(0.0005)
  expect_equal(r$ratioTable$asDF$PrevalenceD, 0.0005, tolerance = 1e-12)
})

test_that("decision handles extreme prevalence values", {
  # Very low prevalence (near minimum)
  result_low <- decision(
    data = decision_small,
    gold = "GoldStandard",
    goldPositive = "Positive",
    newtest = "NewTest",
    testPositive = "Positive",
    pp = TRUE,
    pprob = 0.001,
    goldNegative = NULL,
    testNegative = NULL
  )
  expect_no_error(result_low)

  # Very high prevalence (near maximum)
  result_high <- decision(
    data = decision_small,
    gold = "GoldStandard",
    goldPositive = "Positive",
    newtest = "NewTest",
    testPositive = "Positive",
    pp = TRUE,
    pprob = 0.999,
    goldNegative = NULL,
    testNegative = NULL
  )
  expect_no_error(result_high)
})

test_that("decision handles maxCasesShow bounds", {
  # Minimum value
  result_min <- decision(
    data = decision_small,
    gold = "GoldStandard",
    goldPositive = "Positive",
    newtest = "NewTest",
    testPositive = "Positive",
    showMisclassified = TRUE,
    maxCasesShow = 10,
    goldNegative = NULL,
    testNegative = NULL
  )
  expect_no_error(result_min)

  # Maximum value
  result_max <- decision(
    data = decision_large,
    gold = "GoldStandard",
    goldPositive = "Positive",
    newtest = "NewTest",
    testPositive = "Positive",
    showMisclassified = TRUE,
    maxCasesShow = 500,
    goldNegative = NULL,
    testNegative = NULL
  )
  expect_no_error(result_max)
})

test_that("decision handles all output options with small sample", {
  result <- decision(
    data = decision_small,
    gold = "GoldStandard",
    goldPositive = "Positive",
    newtest = "NewTest",
    testPositive = "Positive",
    ci = TRUE,
    od = TRUE,
    fnote = TRUE,
    fagan = TRUE,
    showNaturalLanguage = TRUE,
    showClinicalInterpretation = TRUE,
    showMisclassified = TRUE,
    goldNegative = NULL,
    testNegative = NULL
  )
  expect_s3_class(result, "decisionResults")
})

test_that("decision: names with spaces, punctuation and Unicode; an empty dataset", {
  # Column and level names reach data[[ ]], dplyr's .data[[ ]], table() and the notes
  # verbatim. TP 45, FP 10, FN 6, TN 59, counted by hand.
  pos <- "Malignant/High-grade"; neg <- "Benign <20%"
  tpos <- "IHC ≥ 2+"; tneg <- "IHC 0-1+"
  d <- data.frame(g = factor(rep(c(pos, pos, neg, neg), c(45, 6, 10, 59))),
                  t = factor(rep(c(tpos, tneg, tpos, tneg), c(45, 6, 10, 59))))
  names(d) <- c("Final diagnosis (biopsy)", "IHC score ç/≥ A+B")
  run <- function(data) decision(data = data, gold = names(d)[1], goldPositive = pos,
                                 goldNegative = neg, newtest = names(d)[2],
                                 testPositive = tpos, testNegative = tneg,
                                 od = TRUE, showMisclassified = TRUE)
  r <- run(d)
  rt <- as.data.frame(r$ratioTable)
  expect_equal(rt$Sens, 45 / 51)
  expect_equal(rt$Spec, 59 / 69)
  raw <- as.data.frame(r$rawContingency)
  expect_equal(raw$test_level, c(tpos, tneg, "Total"))
  expect_equal(raw$gold_pos, c(45, 6, 51))
  expect_equal(nrow(as.data.frame(r$falsePositiveTable)), 10)
  expect_equal(nrow(as.data.frame(r$falseNegativeTable)), 6)

  r0 <- diagnostic_error_results("decision", data = d[0, ], gold = names(d)[1],
    goldPositive = pos, goldNegative = neg, newtest = names(d)[2],
    testPositive = tpos, testNegative = tneg, od = TRUE, showMisclassified = TRUE)
  expect_match(.native_notice_text(r0), "No data available for analysis", fixed = TRUE)
})

test_that("decision: a backslash in a column name; a level that reads as an HTML tag", {
  # Security audit 2026-09-27. (1) Column names went through constructFormula() ->
  # decomposeFormula(), which reads "\" as an escape: "IHC\score" became "IHCscore",
  # data[[ ]] was NULL and the run stopped with a false "level not found" error.
  # (2) Text cells and column titles are parsed as HTML by the jamovi client, so a level
  # "<LOD" was read as an unclosed tag and showed as an empty cell. A "<" before a
  # letter is now followed by a space. TP 45, FP 10, FN 6, TN 59.
  d <- data.frame(g = factor(rep(c("Pos", "Pos", "Neg", "Neg"), c(45, 6, 10, 59))),
                  t = factor(rep(c("Detected", "<LOD", "Detected", "<LOD"), c(45, 6, 10, 59))))
  names(d) <- c("Gold\\final", "IHC\\score")
  r <- decision(data = d, gold = names(d)[1], goldPositive = "Pos", goldNegative = "Neg",
                newtest = names(d)[2], testPositive = "Detected", testNegative = "<LOD",
                od = TRUE, showMisclassified = TRUE)
  expect_false(grepl("not found", .native_notice_text(r), fixed = TRUE))
  rt <- as.data.frame(r$ratioTable)
  expect_equal(rt$Sens, 45 / 51)
  expect_equal(rt$Spec, 59 / 69)
  expect_equal(r$rawContingency$getColumn("test_level")$title, "IHC\\score")
  expect_equal(r$rawContingency$getColumn("gold_pos")$superTitle, "Gold\\final")
  expect_equal(as.data.frame(r$rawContingency)$test_level, c("Detected", "< LOD", "Total"))
  expect_true("< LOD" %in% as.data.frame(r$rawCounts)$test_level)
  expect_equal(unique(as.data.frame(r$falseNegativeTable)$test_value), "< LOD")
})
