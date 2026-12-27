# Exercise both the validation estimator and the visible workload cells.
frozen_audit <- function(d, ...) {
  enhancedROC(data = d, outcome = "y", positiveClass = "P", validationNegative = "N",
    direction = "higher", predictors = "s", validationPanel = TRUE, modelVersion = "v1",
    impactCutoffs = "0.5", clinicalImpact = TRUE, prevalenceScenarios = "0.1", ...)
}

test_that("a single retained class cannot supply predictive values or missing rates", {
  for (only_positive in c(TRUE, FALSE)) {
    d <- data.frame(y = factor(c("P", "P", "N", "N")), s = c(.8, .9, .1, .2))
    d$s[(d$y == "P") != only_positive] <- NA_real_
    r <- frozen_audit(d)
    table <- r$results$screeningWorkload
    w <- table$asDF
    expect_true(all(is.na(w$ppv) & is.na(w$npv)))
    expect_equal(w$flags[1], if (only_positive) 2 else 0)
    expect_equal(w$tp[1] + w$tn[1], 2)
    expect_true(is.na(w$flags[2]))
    expect_equal(if (only_positive) w$tp[2] else w$tn[2], if (only_positive) 100 else 900)
    absent <- if (only_positive) "specificity" else "sensitivity"
    for (metric in c("ppv", "npv")) {
      expect_match(table$getCell(metric, rowNo = 2)$footnotes, absent)
    }
    text <- .native_notice_text(r)
    expect_match(text, "one reference class")
    expect_false(grepl("sensitivity [01], specificity [01]", text))
  }
})

test_that("partition audit reports pooling of retained labels without subsetting", {
  d <- data.frame(y = factor(c("P", "P", "N", "N")), s = c(.9, .3, .1, .2),
    id = letters[1:4], fold = c("train", "test", "train", "test"))
  mixed <- frozen_audit(d, patientID = "id", partitionID = "fold")
  expect_match(.native_notice_text(mixed), "2 partitions")
  expect_equal(mixed$results$screeningWorkload$asDF$ppv[1], 1)
  expect_equal(mixed$results$screeningWorkload$asDF$npv[1], 2 / 3)
  expect_equal(mixed$results$frozenMetrics$asDF$n[1], 4)
  d$s[d$fold == "train"] <- NA_real_
  one <- frozen_audit(d, patientID = "id", partitionID = "fold")
  expect_false(grepl("2 partitions|one reference class", .native_notice_text(one)))
  d$id[1] <- d$id[2]
  expect_error(frozen_audit(d, patientID = "id", partitionID = "fold"), "overlap")
})

test_that("a known zero in the workload denominator retains its own explanation", {
  d <- data.frame(y = factor(c("P", "P", "N")), s = c(.1, .2, NA_real_))
  w <- frozen_audit(d)$results$screeningWorkload
  for (col in c("flags_per_detected", "tests_per_detected")) {
    expect_match(w$getCell(col, rowNo = 1)$footnotes, "no true positive")
    expect_match(w$getCell(col, rowNo = 2)$footnotes, "no true positive")
  }
})

test_that("large validation cohorts retain the rank AUC with ties in either direction", {
  metrics <- get(".dvScoreMetrics", envir = environment(enhancedROC), inherits = FALSE)
  for (n in c(46340L, 50000L)) {
    y <- rep(0:1, each = n)
    # Half of the cases tie all controls and the remaining cases outrank them.
    s <- c(rep(0, n + n / 2), rep(1, n / 2))
    expect_equal(unname(metrics(y, s, .5)["auc"]), .75)
    expect_equal(unname(metrics(y, s, .5, higher = FALSE)["auc"]), .25)
    expect_equal(unname(metrics(y, y, .5)["auc"]), 1)
  }
})
