.releaseROC_data <- function() data.frame(
  outcome = factor(rep(c("negative", "positive"), each = 10)),
  marker = c(-2, -1, 0, 1, 2, 3, 4, 5, 6, 7, -1, 1, 2, 3, 4, 5, 6, 7, 8, 9))

.releaseROC_run <- function(data = .releaseROC_data()) {
  suppressMessages(ClinicoPath::psychopdaROC(run = TRUE, data = data, dependentVars = "marker",
    classVar = "outcome", positiveClass = "positive", negativeClass = "negative",
    refVar = NULL, clinicalUtilityAnalysis = TRUE, treatmentThresholdMin = 0.1, treatmentThresholdMax = 0.9, treatmentThresholdStep = 0.2))
}

test_that("decision curves are invariant to affine changes of marker units", {
  d <- .releaseROC_data()
  y <- as.integer(d$outcome == "positive")
  # Independent reference: fit the original well-scaled marker, then count each decision.
  risk <- stats::fitted(stats::glm(y ~ marker, data = d, family = stats::binomial()))
  threshold <- seq(0.1, 0.9, by = 0.2)
  reference <- vapply(threshold, function(t) {
    treated <- risk >= t
    mean(treated & y == 1) - mean(treated & y == 0) * t / (1 - t)
  }, numeric(1))
  expect_equal(reference[3], 0.1)

  original <- .releaseROC_run(d)
  for (marker in list(d$marker + 1e12, d$marker * 1e-12, d$marker * 1e12)) {
    transformed <- d
    transformed$marker <- marker
    result <- .releaseROC_run(transformed)
    expect_equal(result$aucSummaryTable$asDF, original$aucSummaryTable$asDF)
    expect_equal(result$decisionCurveTable$asDF$net_benefit, reference, tolerance = 1e-12)
    expect_equal(result$clinicalUtilityTable$asDF, original$clinicalUtilityTable$asDF)
    state <- result$decisionCurvePlot$get(key = "marker")$state
    # the state carries the drawn curve, never the patient-level risks (state-payload rule)
    expect_null(state$risk)
    expect_equal(state$curve$net_benefit, reference, tolerance = 1e-12)
    expect_equal(state$threshold_range, threshold)
  }
})

test_that("decision-curve fitting warnings reach native notices and clear on recovery", {
  d <- .releaseROC_data()
  options <- ClinicoPath:::psychopdaROCOptions$new(run = TRUE, dependentVars = "marker",
    classVar = "outcome", positiveClass = "positive", negativeClass = "negative",
    refVar = NULL, clinicalUtilityAnalysis = TRUE)
  analysis <- ClinicoPath:::psychopdaROCClass$new(options = options, data = d)
  analysis$init()
  private <- analysis$.__enclos_env__$private
  original_glm <- stats::glm
  local({
    testthat::local_mocked_bindings(glm = function(...) {
      warning("fitted probabilities numerically 0 or 1 occurred", call. = FALSE)
      original_glm(...)
    }, .package = "stats")
    expect_no_warning(suppressMessages(private$.run()))
  })
  expect_gt(analysis$results$decisionCurveTable$rowCount, 0)
  expect_match(.native_notice_text(analysis), "net benefit may be unreliable", fixed = TRUE)
  notices <- Filter(function(x) inherits(x, "Notice") && isTRUE(x$visible),
    analysis$results$items)
  expect_true(any(vapply(notices, function(x)
    grepl("net benefit may be unreliable", x$content, fixed = TRUE), logical(1))))
  for (table in list(analysis$results$clinicalUtilityTable, analysis$results$decisionCurveTable))
    expect_true("fit_marker" %in% names(table$.__enclos_env__$private$.notes))

  suppressMessages(private$.run())
  expect_false(grepl("net benefit may be unreliable", .native_notice_text(analysis),
    fixed = TRUE))
  for (table in list(analysis$results$clinicalUtilityTable, analysis$results$decisionCurveTable))
    expect_false("fit_marker" %in% names(table$.__enclos_env__$private$.notes))
})

test_that("a failed clinical-risk fit is disclosed instead of silently dropping its curve", {
  options <- ClinicoPath:::psychopdaROCOptions$new(run = TRUE, dependentVars = "marker",
    classVar = "outcome", positiveClass = "positive", negativeClass = "negative",
    refVar = NULL, clinicalUtilityAnalysis = TRUE)
  analysis <- ClinicoPath:::psychopdaROCClass$new(options = options, data = .releaseROC_data())
  analysis$init()
  private <- analysis$.__enclos_env__$private
  suppressMessages(private$.run())
  expect_length(analysis$results$decisionCurvePlot$itemKeys, 1)
  local({
    testthat::local_mocked_bindings(glm = function(...) stop("fit unavailable"), .package = "stats")
    expect_no_error(suppressMessages(private$.run()))
  })
  result <- analysis$results
  expect_gt(result$aucSummaryTable$rowCount, 0)
  # the rows stay, blank, and the reason is a footnote (library audit 2026-12-29)
  expect_true(all(is.na(result$clinicalUtilityTable$asDF$net_benefit)))
  expect_true(all(is.na(result$decisionCurveTable$asDF$net_benefit)))
  expect_length(result$decisionCurvePlot$itemKeys, 0)
  for (tab in list(result$clinicalUtilityTable, result$decisionCurveTable))
    expect_match(.footnotes(tab), "fit unavailable", fixed = TRUE)
  suppressMessages(private$.run())
  expect_false(anyNA(result$decisionCurveTable$asDF$net_benefit))
  expect_length(result$decisionCurvePlot$itemKeys, 1)
  expect_false(grepl("fit unavailable", .footnotes(result$decisionCurveTable), fixed = TRUE))
})

test_that("multiple DeLong comparisons retain raw inference and add Holm adjustment", {
  d <- .releaseROC_data()
  d$other <- d$marker + rep(c(-2, 1, 2, -1), 5)
  d$third <- rev(d$marker)
  vars <- c("marker", "other", "third")
  result <- suppressMessages(ClinicoPath::psychopdaROC(run = TRUE, data = d,
    dependentVars = c("marker", "other", "third"),
    classVar = "outcome", positiveClass = "positive", negativeClass = "negative",
    refVar = NULL, delongTest = TRUE))
  rocs <- lapply(vars, function(v) pROC::roc(d$outcome, d[[v]],
    levels = c("negative", "positive"), direction = "<", quiet = TRUE))
  expected <- apply(utils::combn(3, 2), 2, function(pair)
    pROC::roc.test(rocs[[pair[1]]], rocs[[pair[2]]], method = "delong")$p.value)
  expect_equal(result$delongComparisonTable$asDF$p, expected, tolerance = 1e-12)
  note <- result$delongComparisonTable$.__enclos_env__$private$.notes$multiplicity$note
  expect_match(note, "Holm-adjusted pairwise p-values", fixed = TRUE)
})

test_that("a minimise-type metric is minimised whatever the method's direction (2026-10-21)", {
  skip_if_not_installed("cutpointr")
  # "Misclassification cost" under the default "Maximize metric" returned the WORST cut-point
  # (sensitivity 1, specificity 0); abs_d_sens_spec and roc01 returned an empty table.
  set.seed(7); n <- 160
  y <- rbinom(n, 1, 0.35)
  m1 <- round(rnorm(n, 10 + 1.2 * y, 2), 0)
  m <- round(rnorm(n, 5 + 0.6 * y, 1.5) + 0.3 * m1, 1)
  d <- data.frame(status = factor(ifelse(y == 1, "Disease", "Healthy"), levels = c("Disease", "Healthy")), m = m)
  run <- function(...) suppressWarnings(suppressMessages(ClinicoPath::psychopdaROC(run = TRUE, data = d,
    dependentVars = "m", classVar = "status", positiveClass = "Disease", negativeClass = "Healthy",
    refVar = NULL, ...)))$resultsTable$items[[1]]$asDF
  oracle <- cutpointr::cutpointr(x = m, class = y, method = cutpointr::minimize_metric,
    metric = cutpointr::misclassification_cost, cost_fp = 3, cost_fn = 1, direction = ">=",
    pos_class = 1, break_ties = mean, silent = TRUE)
  cost <- run(metric = "misclassification_cost", costratioFP = 3)
  expect_equal(cost$cutpoint[1], unlist(oracle$optimal_cutpoint), tolerance = 1e-8)
  for (metric in c("abs_d_sens_spec", "roc01", "abs_d_ppv_npv")) {
    expect_identical(run(metric = metric)$cutpoint, run(metric = metric, method = "minimize_metric")$cutpoint,
                     info = metric)
    expect_gt(nrow(run(metric = metric)), 0)
  }
  # and a maximise-type metric is maximised under a minimize method
  expect_identical(run(method = "minimize_metric")$cutpoint, run()$cutpoint)
})
