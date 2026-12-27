# A reference and an index test can have the same names as internal fields.
# Rows 3 and 7 are missing and indeterminate. The ten determinate pairs give
# TP = 3, FP = 2, FN = 1 and TN = 4. Row names simulate a filtered sheet.
decision_named_inputs <- function(ref, test, mode = "disease") {
  d <- data.frame(
    ref = factor(c(rep("Positive", 5), rep("Negative", 7))),
    test = factor(c("Y", "Y", NA, "Y", "N", "Y", "?", "Y", rep("N", 4))),
    row.names = seq(2, 24, 2)
  )
  names(d) <- c(ref, test)
  do.call(decision, list(
    data = d, gold = ref, goldPositive = "Positive", goldNegative = "Negative",
    newtest = test, testPositive = "Y", testNegative = "N",
    referenceType = mode, showMisclassified = TRUE, od = TRUE
  ))
}

test_that("decision keeps the reference distinct from the recoded test", {
  fit <- decision_named_inputs("testVariable2", "goldVariable2")
  expect_equal(fit$ratioTable$asDF$Sens, 3 / 4)
  expect_equal(fit$ratioTable$asDF$Spec, 4 / 6)
  expect_equal(fit$ratioTable$asDF$PPV, 3 / 5)
  expect_equal(fit$rawContingency$asDF$gold_pos, c(3, 1, 4))
  expect_equal(fit$rawContingency$asDF$gold_neg, c(2, 4, 6))
  expect_identical(fit$rawContingency$getColumn("test_level")$title, "goldVariable2")
  expect_identical(fit$rawContingency$getColumn("gold_pos")$superTitle, "testVariable2")
  expect_equal(fit$confusionMatrixSummary$asDF$count, c(3, 2, 1, 4))
})

test_that("decision comparator estimates preserve the chosen reference and row IDs", {
  fit <- decision_named_inputs("testVariable2", "test", mode = "method")
  expect_equal(fit$comparatorMetrics$asDF$estimate[1:3], c(3 / 4, 4 / 6, 7 / 10))
  expect_equal(fit$comparatorCases$asDF$row, c(10, 12, 16))
  expect_equal(fit$comparatorCases$asDF$test, c("N", "Y", "Y"))
})

test_that("decision case labels and row numbers cannot shadow the inputs", {
  for (pair in list(c("classification_group", "row_id"),
                    c("row_id", "classification_group"),
                    c("original_row_index", "original_row_position"),
                    c("raw_test", "raw_reference"))) {
    fit <- decision_named_inputs(pair[1], pair[2])
    expect_equal(fit$confusionMatrixSummary$asDF$count, c(3, 2, 1, 4))
    fp <- fit$falsePositiveTable$asDF
    fn <- fit$falseNegativeTable$asDF
    expect_equal(fp$case_id, c(12, 16))
    expect_equal(fp$gold_value, rep("Negative", 2))
    expect_equal(fp$test_value, rep("Y", 2))
    expect_equal(fn$case_id, 10)
    expect_equal(fn$gold_value, "Positive")
    expect_equal(fn$test_value, "N")
  }
})

test_that("decision raw frequencies are independent of count and level column names", {
  fit <- decision_named_inputs("test_level", "n")
  raw <- fit$rawCounts$asDF
  expect_equal(raw$count[raw$test_level == "Y" & raw$gold_level == "Negative"], 2)
  expect_equal(raw$count[raw$test_level == "N" & raw$gold_level == "Positive"], 1)
  expect_equal(sum(raw$count), 10)
})
