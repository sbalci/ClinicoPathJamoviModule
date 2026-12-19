# Independent counts; ND is a result status, not a negative binary call.
dc_explicit_data <- function() {
  data.frame(
    gold = factor(rep(c("P", "P", "N", "N", "P", "N"), c(108, 63, 13, 67, 9, 25))),
    a = factor(rep(c("P", "N", "P", "N", "ND", "ND"), c(108, 63, 13, 67, 9, 25))),
    b = factor(rep(c("P", "N", "P", "N", "ND", "ND"), c(108, 63, 13, 67, 9, 25))))
}

dc_explicit_analysis <- function(data = dc_explicit_data(), ...) {
  args <- utils::modifyList(list(gold = "gold", goldPositive = "P", goldNegative = "N",
    test1 = "a", test1Positive = "P", test1Negative = "N",
    test2 = "b", test2Positive = "P", test2Negative = "N"), list(...), keep.null = TRUE)
  options <- do.call(ClinicoPath:::decisioncompareOptions$new, args)
  ClinicoPath:::decisioncompareClass$new(options = options, data = data)
}

test_that("all reference modes require both levels even on binary data", {
  # IR2-decisioncompare-04: an empty level box is the unconfigured state, so the run now stops
  # quietly with an INFO naming the box instead of a "Validation failed" error; no result is
  # filled and no level is inferred, which is what this test protects.
  data <- dc_explicit_data()[1:251, ]
  for (mode in c("legacy", "disease", "consensus", "method")) {
    for (exclude in c(FALSE, TRUE)) {
      for (option in c("goldPositive", "goldNegative", "test1Positive", "test1Negative",
                       "test2Positive", "test2Negative")) {
        args <- c(list(data = data, referenceType = mode, excludeIndeterminate = exclude),
          stats::setNames(list(NULL), option))
        a <- do.call(dc_explicit_analysis, args)
        expect_no_error(a$run())
        expect_match(.native_notice_text(a$results), "Levels Not Yet Selected", fixed = TRUE,
          info = paste(mode, exclude, option))
        # library-audit 2026-10-23 meddecide [MEDIUM] DONE: rows come from .init(); nothing is computed
        expect_true(all(is.na(a$results$comparisonTable$asDF$Sens)))
        expect_equal(a$results$comparatorMetrics$rowCount, 0)
        expect_equal(a$results$levelMapping$rowCount, 0)
      }
    }
  }
})

test_that("extra observed levels stop every mode until exclusion is explicitly selected", {
  for (mode in c("legacy", "disease", "consensus", "method")) {
    blocked <- dc_explicit_analysis(referenceType = mode)
    expect_error(blocked$run(), "ND \\(n=34\\)")
    # library-audit 2026-10-23 meddecide [MEDIUM] DONE: rows come from .init(); nothing is computed
    expect_true(all(is.na(blocked$results$comparisonTable$asDF$Sens)))
    expect_equal(blocked$results$comparatorMetrics$rowCount, 0)
    a <- dc_explicit_analysis(referenceType = mode, excludeIndeterminate = TRUE)
    expect_no_error(a$run())
    if (mode %in% c("consensus", "method")) {
      metrics <- a$results$comparatorMetrics$asDF
      expect_equal(metrics$numerator[1:3], c(108, 67, 175))
      expect_equal(metrics$denominator[1:3], c(171, 80, 251))
      expect_equal(a$results$comparatorPopulation$asDF$excluded, c(34, 34))
    } else {
      metrics <- a$results$comparisonTable$asDF
      metrics <- metrics[metrics$test %in% c("a", "b"), ]
      expect_equal(metrics$Sens, rep(108/171, 2))
      expect_equal(metrics$Spec, rep(67/80, 2))
      expect_equal(metrics$n, c(251, 251))
      expect_equal(metrics$excluded, c(34, 34))
    }
    mapping <- a$results$levelMapping$asDF
    expect_equal(mapping$otherN, c(0, 34, 34))
    expect_equal(mapping$negativeN, c(105, 130, 130))
    expect_match(.native_notice_text(a$results), "Estimates Conditional on Selected Levels")
    expect_match(a$results$referenceDefinition$asDF$value[4], "negative = N")
  }
})

test_that("missing or stale negative selections cannot produce asymmetric policies", {
  for (mode in c("legacy", "disease", "consensus", "method")) {
    # IR2-decisioncompare-04: an empty negative box is an INFO and a quiet stop, not an error.
    a <- dc_explicit_analysis(referenceType = mode, excludeIndeterminate = TRUE,
      test2Negative = NULL)
    expect_no_error(a$run())
    expect_match(.native_notice_text(a$results), "Test 2 negative level", fixed = TRUE)
    expect_equal(a$results$levelMapping$rowCount, 0)
    for (bad in c("P", "absent")) {
      a <- dc_explicit_analysis(referenceType = mode, test2Negative = bad,
        excludeIndeterminate = TRUE)
      expect_error(a$run(), "b:.*(different|not available)")
    }
  }
  data <- dc_explicit_data()[1:251, ]
  data$c <- data$b
  a <- dc_explicit_analysis(data, test1 = NULL, test1Positive = NULL, test1Negative = NULL,
    test3 = "c", test3Positive = "P", test3Negative = NULL)
  expect_no_error(a$run())   # IR2-decisioncompare-04: unconfigured, not an error
  expect_match(.native_notice_text(a$results), "Test 3 negative level", fixed = TRUE)
  # library-audit 2026-10-23 meddecide [MEDIUM] DONE: rows come from .init(); nothing is computed
  expect_true(all(is.na(a$results$comparisonTable$asDF$Sens)))
  a <- dc_explicit_analysis(data, test1 = NULL, test1Positive = NULL, test1Negative = NULL,
    test3 = "c", test3Positive = "P", test3Negative = "N")
  expect_no_error(a$run())
  expect_equal(a$results$comparisonTable$asDF$test[c(1, 3)], c("b", "c"))
})

test_that("unavailable reference states are never included as reference negatives", {
  data <- data.frame(gold = factor(rep(c("P", "P", "N", "N", "Unavailable"),
    c(10, 5, 5, 10, 10))), a = factor(rep(c("P", "N", "P", "N", "N"),
    c(10, 5, 5, 10, 10))))
  data$b <- data$a
  for (mode in c("legacy", "disease", "consensus", "method")) {
    a <- dc_explicit_analysis(data, referenceType = mode)
    expect_error(a$run(), "gold:.*Unavailable")
    a <- dc_explicit_analysis(data, referenceType = mode, excludeIndeterminate = TRUE)
    expect_no_error(a$run())
    if (mode %in% c("consensus", "method")) {
      expect_equal(a$results$comparatorMetrics$asDF$estimate[2], 10/15)
      expect_equal(a$results$comparatorPopulation$asDF$analyzed, c(30, 30))
    } else {
      tab <- a$results$comparisonTable$asDF
      tab <- tab[tab$test %in% c("a", "b"), ]
      expect_equal(tab$Spec, rep(10/15, 2))
      expect_equal(tab$n, c(30, 30))
    }
  }
})

test_that("missing, unused and ordinal levels have explicit semantics", {
  f <- ClinicoPath:::.diagComparatorBinary
  x <- factor(c("P", "N", "ND", "Missing", NA), exclude = NULL)
  expect_error(f(x, "P", "N"), "Missing.*ND")
  expect_identical(f(x, "P", "N", TRUE), c(TRUE, FALSE, NA, NA, NA))
  expect_error(f(factor(c("P", "ND")), "P"), "explicit negative")
  expect_error(f(x, "P", NA_character_), "explicit negative")
  expect_error(f(x, "P", c("N", "ND")), "explicit negative")
  unused <- factor(c("P", "N", NA), levels = c("P", "N", "ND"), exclude = NULL)
  expect_identical(f(unused, "P", "N"), c(TRUE, FALSE, NA))
  ordinal <- factor(c("II", "III", "IV", "V", "VI"), ordered = TRUE)
  expect_error(f(ordinal, "III", "II"), "outside the selected")
  expect_identical(f(ordinal, "III", "II", TRUE), c(FALSE, TRUE, NA, NA, NA))
})

test_that("paired comparison cannot reward abstention by turning it into a negative match", {
  data <- data.frame(gold = rep(c("N", "N", "P"), each = 10),
    a = rep(c("P", "N", "P"), each = 10), b = rep(c("ND", "N", "P"), each = 10))
  for (mode in c("consensus", "method")) {
    a <- dc_explicit_analysis(data, referenceType = mode, statComp = TRUE)
    expect_error(a$run(), "b:.*ND")
    expect_equal(a$results$comparatorDifferences$rowCount, 0)
    a <- dc_explicit_analysis(data, referenceType = mode, statComp = TRUE,
      excludeIndeterminate = TRUE)
    expect_no_error(a$run())
    dif <- a$results$comparatorDifferences$asDF
    expect_equal(dif$n, c(10, 10, 20))
    expect_equal(dif$diff, c(0, 0, 0))
    expect_equal(dif$p, c(1, 1, 1))
  }
})

test_that("invalid mapping reruns clear previous tables, plots and reports in every mode", {
  for (mode in c("legacy", "disease", "consensus", "method")) {
    a <- dc_explicit_analysis(referenceType = mode, excludeIndeterminate = TRUE,
      plot = TRUE, heatmap = TRUE, radarplot = TRUE, statComp = TRUE)
    a$run()
    expect_equal(a$results$levelMapping$rowCount, 3)
    options <- a$options
    # An identical negative level, not an empty box: an empty box is now a quiet INFO
    # (IR2-decisioncompare-04), and this test needs a rerun that fails validation.
    option <- options$option("test2Negative")
    option$value <- "P"
    options$.__enclos_env__$private$.env$test2Negative <- "P"
    a$optionsChangedHandler("test2Negative")
    expect_error(a$run(), "b: Choose different")
    for (name in c("levelMapping", "comparatorMetrics", "comparatorDifferences"))
      expect_equal(a$results[[name]]$rowCount, 0)
    # library-audit 2026-10-23 meddecide [MEDIUM] DONE: the option-fixed tables keep their .init() rows, all empty
    for (cell in list(c("comparisonTable", "Sens"), c("mcnemarTable", "p"), c("diffTable", "diff")))
      expect_true(all(is.na(a$results[[cell[1]]]$asDF[[cell[2]]])), info = cell[1])
    for (name in c("plot1", "plotRadar", "plotHeatmap", "comparatorPlot",
                   "comparatorRadar", "comparatorHeatmap"))
      expect_null(a$results[[name]]$state)
    expect_identical(a$results$comparatorReport$content, "")
    expect_match(.native_notice_text(a$results), "b: Choose different")
  }
})

test_that("an NA positive selection names the empty level box without an error state", {
  # IR2-decisioncompare-04: was an ERROR "Missing Positive Levels" + "Validation failed".
  for (mode in c("legacy", "disease", "consensus", "method")) {
    a <- dc_explicit_analysis(referenceType = mode, test1Positive = NA_character_)
    expect_no_error(a$run())
    expect_match(.native_notice_text(a$results), "Levels Not Yet Selected", fixed = TRUE)
    expect_match(.native_notice_text(a$results), "Test 1 positive level", fixed = TRUE)
    expect_equal(a$results$levelMapping$rowCount, 0)
  }
})
