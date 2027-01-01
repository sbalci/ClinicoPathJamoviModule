# Pre-release 1.1.7 regression cover for enhancedROC and psychopdaROC (S1-NEW, F-01..F-22).
# Portable between ClinicoPath and meddecide (no package-specific namespace references).

library(testthat)

r117_er_run <- function(...) {
  suppressWarnings(do.call(
    enhancedROC,
    utils::modifyList(list(validationNegative = NULL), list(...), keep.null = TRUE)
  ))
}

r117_ps_run <- function(...) {
  suppressMessages(suppressWarnings(do.call(
    psychopdaROC,
    utils::modifyList(list(refVar = NULL, plotROC = FALSE, run = TRUE), list(...), keep.null = TRUE)
  )))
}

r117_strip <- function(x) {
  trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", if (is.null(x)) "" else x)))
}

r117_notes <- function(table) {
  paste(vapply(table$notes, function(n) as.character(n$note), character(1)), collapse = " | ")
}

r117_src <- function(...) {
  path <- test_path("..", "..", ...)
  skip_if_not(file.exists(path), "package source tree not available")
  path
}

r117_roc_data <- function(seed = 117, n = 120) {
  set.seed(seed)
  g <- rep(c(0L, 1L), each = n / 2L)
  data.frame(
    y = factor(ifelse(g == 1L, "Positive", "Negative"), levels = c("Negative", "Positive")),
    m1 = round(g * 1.4 + stats::rnorm(n), 4),
    m2 = round(g * 0.8 + stats::rnorm(n), 4),
    grp = factor(rep(c("SiteA", "SiteB"), length.out = n))
  )
}

# ---- S1-NEW: psychopdaROC custom cutpoint methods without tol_metric crash ----

test_that("S1-NEW: oc_cost_ratio, oc_equal_sens_spec, and oc_closest_01 run cleanly ungrouped and with subGroup", {
  d <- r117_roc_data()
  for (meth in c("oc_cost_ratio", "oc_equal_sens_spec", "oc_closest_01")) {
    r <- expect_no_warning(suppressMessages(psychopdaROC(
      data = d, dependentVars = "m1", classVar = "y",
      positiveClass = "Positive", negativeClass = "Negative",
      method = meth, costratioFP = 2.5, refVar = NULL, plotROC = FALSE, run = TRUE
    )))
    expect_false(grepl("cutpointr could not analyze", .native_notice_text(r), fixed = TRUE), info = meth)
    expect_equal(nrow(r$resultsTable$get("m1")$asDF), 1L, info = meth)
    expect_true(is.finite(r$resultsTable$get("m1")$asDF$cutpoint[1]), info = meth)

    rs <- expect_no_warning(suppressMessages(psychopdaROC(
      data = d, dependentVars = "m1", classVar = "y", subGroup = "grp",
      positiveClass = "Positive", negativeClass = "Negative",
      method = meth, costratioFP = 2.5, refVar = NULL, plotROC = FALSE, run = TRUE
    )))
    expect_false(grepl("cutpointr could not analyze", .native_notice_text(rs), fixed = TRUE), info = paste(meth, "subGroup"))
    expect_true(all(c("m1 ::: SiteA", "m1 ::: SiteB") %in% rs$resultsTable$itemKeys), info = meth)
    for (k in c("m1 ::: SiteA", "m1 ::: SiteB")) {
      expect_true(is.finite(rs$resultsTable$get(k)$asDF$cutpoint[1]), info = paste(meth, k))
    }
  }

  # Cost ratio shifts the chosen threshold monotonically between low and high FP cost.
  r_low <- r117_ps_run(data = d, dependentVars = "m1", classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    method = "oc_cost_ratio", costratioFP = 0.2)
  r_high <- r117_ps_run(data = d, dependentVars = "m1", classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    method = "oc_cost_ratio", costratioFP = 5.0)
  expect_lt(r_low$resultsTable$get("m1")$asDF$cutpoint[1],
            r_high$resultsTable$get("m1")$asDF$cutpoint[1])

  # Genuine cutpointr failure discloses built-in Youden fallback in the table footnote.
  ns <- environment(psychopdaROC)
  opts <- ns$psychopdaROCOptions$new(
    dependentVars = "m1", classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    method = "oc_cost_ratio", costratioFP = 2.5, refVar = NULL, plotROC = FALSE, run = TRUE
  )
  a <- ns$psychopdaROCClass$new(options = opts, data = d)
  a$init()
  local({
    testthat::local_mocked_bindings(cutpointr = function(...) stop("forced failure"), .package = "cutpointr")
    suppressMessages(suppressWarnings(a$run()))
  })
  note <- r117_notes(a$results$resultsTable$get("m1"))
  expect_match(note, "built-in Youden's index search", fixed = TRUE)
  expect_false(grepl("expected misclassification cost", note, fixed = TRUE))
})

# ---- F-01: psychopdaROC fixed sensitivity/specificity plateau tie-breaking ----

test_that("F-01: fixedSensSpec linear and nearest break plateau ties by maximizing the complementary rate", {
  # Construct a marker with an exact specificity plateau at 0.80 (8/10 controls below cutoff)
  # across multiple thresholds where sensitivity varies from 0.20 to 0.70.
  d <- data.frame(
    y = factor(c(rep("Negative", 10), rep("Positive", 10)), levels = c("Negative", "Positive")),
    x = c(1, 2, 3, 4, 5, 6, 7, 8, 20, 21,
          2, 3, 9, 10, 11, 12, 13, 14, 15, 22)
  )
  st <- r117_ps_run(data = d, dependentVars = "x", classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    fixedSensSpecAnalysis = TRUE, fixedAnalysisType = "specificity",
    fixedSpecificityValue = 0.80, fixedInterpolation = "stepwise")$fixedSensSpecTable$asDF
  nr <- r117_ps_run(data = d, dependentVars = "x", classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    fixedSensSpecAnalysis = TRUE, fixedAnalysisType = "specificity",
    fixedSpecificityValue = 0.80, fixedInterpolation = "nearest")$fixedSensSpecTable$asDF
  ln <- r117_ps_run(data = d, dependentVars = "x", classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    fixedSensSpecAnalysis = TRUE, fixedAnalysisType = "specificity",
    fixedSpecificityValue = 0.80, fixedInterpolation = "linear")$fixedSensSpecTable$asDF
  expect_equal(st$achieved_specificity, 0.80, tolerance = 1e-12)
  expect_equal(nr$achieved_specificity, 0.80, tolerance = 1e-12)
  expect_equal(ln$achieved_specificity, 0.80, tolerance = 1e-12)
  expect_equal(nr$achieved_sensitivity, st$achieved_sensitivity, tolerance = 1e-12)
  expect_equal(ln$achieved_sensitivity, st$achieved_sensitivity, tolerance = 1e-12)
  expect_equal(nr$achieved_sensitivity, 0.80, tolerance = 1e-12)
})

# ---- F-02: psychopdaROC Power Analysis null SE vs alt SE ----

test_that("F-02: Hanley-McNeil / Obuchowski-McClish power uses null SE0 and alt SE1", {
  d <- r117_roc_data(n = 100)
  expected_n <- c("0.2" = 63L, "0.3" = 27L, "0.4" = 14L)
  for (diff_str in names(expected_n)) {
    diff_val <- as.numeric(diff_str)
    r <- r117_ps_run(data = d, dependentVars = "m1", classVar = "y",
      positiveClass = "Positive", negativeClass = "Negative",
      powerAnalysis = TRUE, powerAnalysisType = "sample_size",
      expectedAUCDifference = diff_val, targetPower = 0.80, significanceLevel = 0.05)
    tab <- r$powerAnalysisTable$asDF
    expect_equal(tab$required_n[1], unname(expected_n[[diff_str]]), info = paste("AUC =", 0.5 + diff_val))
    # Prospective branch uses the exact same power function
    rp <- r117_ps_run(data = d, dependentVars = "m1", classVar = "y",
      positiveClass = "Positive", negativeClass = "Negative",
      powerAnalysis = TRUE, powerAnalysisType = "prospective",
      expectedAUCDifference = diff_val, targetPower = 0.80, significanceLevel = 0.05)
    expect_equal(rp$powerAnalysisTable$asDF$observed_power, tab$observed_power, tolerance = 1e-12)
    expect_equal(rp$powerAnalysisTable$asDF$required_n, tab$required_n)
  }
})

# ---- F-03: psychopdaROC Brier score withheld under direction = '<=' ----

test_that("F-03: Brier score in compareClassifiers is withheld under direction '<='", {
  d <- r117_roc_data()
  d$p <- stats::plogis(d$m1)
  r_ge <- r117_ps_run(data = d, dependentVars = "p", classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    direction = ">=", compareClassifiers = TRUE)
  y01 <- as.numeric(d$y == "Positive")
  expect_equal(r_ge$rocComparisonTable$asDF$brier[1], mean((d$p - y01)^2), tolerance = 1e-12)
  expect_false("brier_direction" %in% names(r_ge$rocComparisonTable$notes))

  r_le <- r117_ps_run(data = d, dependentVars = "p", classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    direction = "<=", compareClassifiers = TRUE)
  # 1.1.8: when no marker qualifies the Brier column is hidden (asDF then drops it); the
  # cell itself is blank, never a number.
  expect_false(r_le$rocComparisonTable$getColumn("brier")$visible)
  brier_le <- r_le$rocComparisonTable$getCell(rowNo = 1, "brier")$value
  expect_true(identical(brier_le, "") || is.na(brier_le))
  expect_true("brier_direction" %in% names(r_le$rocComparisonTable$notes))
})

# ---- F-04: enhancedROC discrete marker calibration grouping ----

test_that("F-04: discrete markers use one calibration stratum per distinct probability", {
  set.seed(117)
  n <- 240
  # Binary (2 levels), 3-level score, and 4-level IHC score (0/1/2/3)
  s2 <- rep(c(0, 1), each = n / 2)
  s3 <- rep(c(0, 1, 2), each = n / 3)
  s4 <- rep(c(0, 1, 2, 3), each = n / 4)
  y_bin <- factor(ifelse(stats::runif(n) < stats::plogis(-1 + 1.5 * s2), "Pos", "Neg"), levels = c("Neg", "Pos"))
  y_3 <- factor(ifelse(stats::runif(n) < stats::plogis(-1.5 + 1.2 * s3), "Pos", "Neg"), levels = c("Neg", "Pos"))
  y_4 <- factor(ifelse(stats::runif(n) < stats::plogis(-2.0 + 1.1 * s4), "Pos", "Neg"), levels = c("Neg", "Pos"))

  r2 <- r117_er_run(data = data.frame(y = y_bin, s = s2), outcome = "y", predictors = "s",
    positiveClass = "Pos", calibrationAnalysis = TRUE, hosmerLemeshow = TRUE, calibrationPlot = TRUE)
  expect_equal(nrow(r2$results$calibrationPlotImage$state$calibration$bins), 2L)
  # The marker keeps its row, with no statistic in it.
  expect_true(all(is.na(r2$results$hosmerLemeshowTable$asDF$p_value)))

  r2p <- r117_er_run(data = data.frame(y = y_bin, p = ifelse(s2 == 1, 0.7, 0.3)), outcome = "y",
    predictors = "p", positiveClass = "Pos", predictionScale = "probability",
    calibrationAnalysis = TRUE, hosmerLemeshow = TRUE, calibrationPlot = TRUE)
  expect_equal(r2p$results$hosmerLemeshowTable$asDF$n_groups[1], 2L)
  expect_equal(r2p$results$hosmerLemeshowTable$asDF$df[1], 2L)

  r3 <- r117_er_run(data = data.frame(y = y_3, s = s3), outcome = "y", predictors = "s",
    positiveClass = "Pos", calibrationAnalysis = TRUE, hosmerLemeshow = TRUE, calibrationPlot = TRUE)
  expect_equal(nrow(r3$results$calibrationPlotImage$state$calibration$bins), 3L)
  expect_equal(r3$results$hosmerLemeshowTable$asDF$n_groups[1], 3L)
  expect_equal(r3$results$hosmerLemeshowTable$asDF$df[1], 1L)

  r4 <- r117_er_run(data = data.frame(y = y_4, s = s4), outcome = "y", predictors = "s",
    positiveClass = "Pos", calibrationAnalysis = TRUE, hosmerLemeshow = TRUE, calibrationPlot = TRUE)
  expect_equal(nrow(r4$results$calibrationPlotImage$state$calibration$bins), 4L)
  expect_equal(r4$results$hosmerLemeshowTable$asDF$n_groups[1], 4L)
  expect_equal(r4$results$hosmerLemeshowTable$asDF$df[1], 2L)
})

# ---- F-05: enhancedROC large additive offset numerical stability ----

test_that("F-05: large additive offset 1e14 + x preserves Scaled Brier and Internal Validation AUC", {
  d <- r117_roc_data(seed = 2026, n = 120)
  # Integer-valued scores so 1e14 + m1 is representable without IEEE-754 ULP truncation
  d$m1 <- round(d$m1 * 100)
  d_big <- d
  d_big$m1 <- 1e14 + d$m1
  r_base <- r117_er_run(data = d, outcome = "y", predictors = "m1", positiveClass = "Positive",
    calibrationAnalysis = TRUE, brierScore = TRUE,
    internalValidation = TRUE, validationMethod = "both", bootstrapSamples = 100, seed = 42)
  r_big <- r117_er_run(data = d_big, outcome = "y", predictors = "m1", positiveClass = "Positive",
    calibrationAnalysis = TRUE, brierScore = TRUE,
    internalValidation = TRUE, validationMethod = "both", bootstrapSamples = 100, seed = 42)
  sb_base <- r_base$results$calibrationSummary$asDF$scaled_brier[1]
  sb_big <- r_big$results$calibrationSummary$asDF$scaled_brier[1]
  expect_gt(sb_base, 0.1)
  expect_equal(sb_big, sb_base, tolerance = 1e-6)
  expect_identical(r_big$results$analysisSummary$content, r_base$results$analysisSummary$content)
  expect_false(grepl("Apparent AUC = 0.500", r_big$results$analysisSummary$content, fixed = TRUE))
})

# ---- F-07: psychopdaROC usePriorPrev 0/0 NaN guard and DCA note ----

test_that("F-07: usePriorPrev guards 0/0 Bayes PPV/NPV as NA (not NaN) and notes DCA prevalence", {
  d <- r117_roc_data()
  r <- r117_ps_run(data = d, dependentVars = "m1", classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    usePriorPrev = TRUE, priorPrev = 0.2,
    showThresholdTable = TRUE, maxThresholds = 100,
    clinicalUtilityAnalysis = TRUE)
  tt <- r$thresholdTable$asDF
  expect_false(any(is.nan(tt$ppv)))
  expect_false(any(is.nan(tt$npv)))
  # 1.1.8: the +/-Inf "nobody positive" end (where PPV is 0/0) is no longer listed as a cut-off.
  expect_false(any(is.infinite(tt$threshold)))
  expect_true("prior_prev_unused" %in% names(r$clinicalUtilityTable$notes))
  expect_true("prior_prev_unused" %in% names(r$decisionCurveTable$notes))
  expect_match(r117_notes(r$decisionCurveTable), "observed sample prevalence", fixed = TRUE)
})

# ---- F-08: enhancedROC probability clamping and calibration_in_large ----

test_that("F-08: calibration clamping is monotone on probability scale and discloses/blanks CITL", {
  # Monotone clamping: exact 0 maps to qlogis(1e-6), same boundary as 1e-6 (not -10 > -13.8)
  d_ov <- data.frame(
    y = factor(c(rep("Neg", 28), rep("Pos", 2), rep("Neg", 2), rep("Pos", 28)), levels = c("Neg", "Pos")),
    p = c(rep(0, 30), rep(1, 30))
  )
  r_ov <- r117_er_run(data = d_ov, outcome = "y", predictors = "p", positiveClass = "Pos",
    predictionScale = "probability", calibrationAnalysis = TRUE, calibrationMetrics = TRUE,
    showTableNotes = TRUE)
  cal_ov <- r_ov$results$calibrationSummary
  expect_equal(unname(cal_ov$getCell("calibration_slope", rowKey = "p")$value),
               stats::qlogis(28 / 30) / stats::qlogis(1 - 1e-6), tolerance = 1e-5)
  expect_match(r117_strip(.native_notice_text(r_ov$results)), "Extreme Predicted Risks Clamped", fixed = TRUE)
  # Non-separated clamped case carries a clamping footnote on calibration_in_large
  expect_true(length(cal_ov$getCell("calibration_in_large", rowKey = "p")$footnotes) > 0L)

  # Complete separation blanks slope and intercept (infinite MLEs), but retains the
  # offset-only calibration-in-the-large MLE (finite whenever 0 < sum(y) < n; here 0).
  d_sep <- data.frame(
    y = factor(rep(c("Neg", "Pos"), each = 25), levels = c("Neg", "Pos")),
    p = rep(c(0.1, 0.9), each = 25)
  )
  r_sep <- r117_er_run(data = d_sep, outcome = "y", predictors = "p", positiveClass = "Pos",
    predictionScale = "probability", calibrationAnalysis = TRUE, calibrationMetrics = TRUE)
  cal_sep <- r_sep$results$calibrationSummary
  expect_identical(cal_sep$getCell("calibration_slope", rowKey = "p")$value, "")
  expect_identical(cal_sep$getCell("calibration_intercept", rowKey = "p")$value, "")
  expect_equal(cal_sep$getCell("calibration_in_large", rowKey = "p")$value, 0, tolerance = 1e-6)
})

# ---- F-09: enhancedROC frozen-model validation 4 defects ----

test_that("F-09: frozen validation accepts coded integer factors, tolerates bad prevalences, avoids duplicating metrics", {
  set.seed(117)
  n <- 60
  g <- rep(c("Neg", "Pos"), each = n / 2L)
  ord <- factor(rep(c("Low", "Mid", "High"), length.out = n), levels = c("Low", "Mid", "High"))
  attr(ord, "values") <- c(1L, 2L, 3L)
  d <- data.frame(
    y = factor(g, levels = c("Neg", "Pos")),
    coded = ord,
    cont = c(stats::rnorm(n / 2L, 0), stats::rnorm(n / 2L, 1.2)),
    pid = paste0("P", seq_len(n))
  )

  r <- r117_er_run(data = d, outcome = "y", predictors = c("coded", "cont"),
    positiveClass = "Pos", validationPanel = TRUE, validationNegative = "Neg",
    direction = "higher", modelVersion = "v1",
    impactCutoffs = "0.5, 1.5, 2.5",
    clinicalImpact = TRUE, prevalenceScenarios = "0.05, not_a_num, 0.2",
    validationBootstrap = TRUE, validationDraws = 100, seed = 7, patientID = "pid")

  # 1. Coded integer factor ran cleanly; plain text factor still rejected
  fm <- r$results$frozenMetrics$asDF
  expect_true("coded" %in% fm$model)
  d_bad <- d
  d_bad$txt <- factor(rep(c("A", "B"), length.out = n))
  expect_error(r117_er_run(data = d_bad, outcome = "y", predictors = "txt",
    positiveClass = "Pos", validationPanel = TRUE, validationNegative = "Neg",
    direction = "higher", modelVersion = "v1", impactCutoffs = "1"), "numeric")

  # 2. Invalid prevalenceScenarios warned instead of throwing and retained valid scenarios
  expect_match(r117_strip(.native_notice_text(r$results)), "Additional Prevalences Not Read", fixed = TRUE)
  wl <- r$results$screeningWorkload$asDF
  expect_true(all(c(0.05, 0.2) %in% wl$prevalence))

  # 3. 7 cutoff-independent metrics appear ONCE per model (not 3x); 6 cutoff-dependent x 3 cutoffs = 18
  for (mod in c("coded", "cont", "cont minus coded")) {
    sub <- fm[fm$model == mod & fm$site == "All", , drop = FALSE]
    expect_equal(nrow(sub), 7L + 6L * 3L, info = mod)
    expect_equal(sum(sub$metric == "AUC"), 1L, info = mod)
    expect_equal(sum(sub$metric == "Sensitivity"), 3L, info = mod)
  }

  # 4. analysisSummary and clinicalReport visible rules hide under validationPanel
  r_yaml <- yaml::read_yaml(r117_src("jamovi", "enhancedROC.r.yaml"))
  items <- r_yaml$items[[1L]]$items
  by_name <- stats::setNames(items, vapply(items, `[[`, character(1), "name"))
  ns <- environment(enhancedROC)
  opts_vp <- ns$enhancedROCOptions$new(outcome = "y", predictors = "cont", positiveClass = "Pos",
    validationPanel = TRUE, showAnalysisSummary = TRUE, showClinicalReport = TRUE, internalValidation = TRUE)
  expect_false(isTRUE(opts_vp$eval(by_name[["analysisSummary"]]$visible)))
  expect_false(isTRUE(opts_vp$eval(by_name[["clinicalReport"]]$visible)))
})

# ---- F-10: psychopdaROC metricValue NA on non-metric methods ----

test_that("F-10: metricValue is NA with explanatory note on non-metric cutpoint methods", {
  d <- r117_roc_data()
  for (meth in c("oc_cost_ratio", "oc_equal_sens_spec", "oc_closest_01",
                 "oc_youden_kernel", "oc_youden_normal", "oc_manual")) {
    args <- list(data = d, dependentVars = "m1", classVar = "y",
      positiveClass = "Positive", negativeClass = "Negative",
      method = meth, metric = "accuracy")
    if (meth == "oc_manual") args$specifyCutScore <- "0.5"
    r <- do.call(r117_ps_run, args)
    tab <- r$resultsTable$get("m1")
    expect_true(all(is.na(tab$asDF$metricValue)), info = meth)
    expect_true("metric_score_scope" %in% names(tab$notes), info = meth)
  }
  rm <- r117_ps_run(data = d, dependentVars = "m1", classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    method = "maximize_metric", metric = "accuracy")
  expect_true(is.finite(rm$resultsTable$get("m1")$asDF$metricValue[1]))
  expect_false("metric_score_scope" %in% names(rm$resultsTable$get("m1")$notes))
})

# ---- F-11 & F-22: YAML enable and clearWith completeness ----

test_that("F-11 & F-22: psychopdaROC and enhancedROC YAML enable and clearWith entries are complete and valid", {
  ps_a <- yaml::read_yaml(r117_src("jamovi", "psychopdaROC.a.yaml"))
  ps_u <- yaml::read_yaml(r117_src("jamovi", "psychopdaROC.u.yaml"))
  ps_r <- yaml::read_yaml(r117_src("jamovi", "psychopdaROC.r.yaml"))
  ps_opts <- vapply(ps_a$options, `[[`, character(1), "name")

  find_node <- function(node, name) {
    if (is.list(node)) {
      if (identical(node$name, name)) return(node)
      for (ch in node) {
        hit <- find_node(ch, name)
        if (!is.null(hit)) return(hit)
      }
    }
    NULL
  }
  expect_identical(find_node(ps_u, "bootstrapReps")$enable, "(bootstrapCI || bayesianAnalysis)")

  ps_items <- stats::setNames(ps_r$items, vapply(ps_r$items, `[[`, character(1), "name"))
  expect_true("interactiveROC" %in% ps_items$interactivePlot$clearWith)
  expect_true("bootstrapReps" %in% ps_items$bayesianROCTable$clearWith)
  expect_true("bootstrapReps" %in% ps_items$bayesianTracePlot$template$clearWith)
  expect_true(all(c("maxThresholds", "method", "metric", "specifyCutScore", "costratioFP",
                    "break_ties", "tol_metric", "boot_runs", "seed", "showThresholdTable") %in%
                    ps_items$thresholdTable$clearWith))
  expect_true(all(c("costratioFP", "seed") %in% ps_items$resultsTable$clearWith))
  expect_true(all(c("metric", "tol_metric", "break_ties", "costratioFP", "boot_runs", "seed") %in%
                    ps_items$sensSpecTable$clearWith))
  # Every clearWith token in psychopdaROC.r.yaml must exist in psychopdaROC.a.yaml
  for (it in ps_r$items) {
    cw <- c(unlist(it$clearWith), unlist(it$template$clearWith))
    if (length(cw)) expect_true(all(cw %in% ps_opts), info = paste(it$name, setdiff(cw, ps_opts)))
  }

  er_r <- yaml::read_yaml(r117_src("jamovi", "enhancedROC.r.yaml"))
  er_items <- er_r$items[[1L]]$items
  er_by_name <- stats::setNames(er_items, vapply(er_items, `[[`, character(1), "name"))
  expect_true("hosmerLemeshow" %in% er_by_name$calibrationSummary$clearWith)
})

# ---- F-12: psychopdaROC sensSpecTable lifecycle and Inf cutpoint ----

test_that("F-12: sensSpecTable restores visibility after removing subGroup and blanks the matrix of an Inf cutpoint", {
  d <- r117_roc_data()
  ns <- environment(psychopdaROC)
  # Non-finite cutpoint (marker reversed so no threshold beats chance): the two rows stay, blank, with the reason
  d_rev <- d
  d_rev$m1 <- -d_rev$m1
  r_inf <- r117_ps_run(data = d_rev, dependentVars = "m1", classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    direction = ">=", sensSpecTable = TRUE)
  inf_table <- r_inf$sensSpecTable$get("m1")
  expect_equal(inf_table$rowCount, 2L)
  for (row in 1:2) {
    for (col in c("cutpoint", "pos", "neg")) expect_identical(inf_table$getCell(rowNo = row, col)$value, "")
    expect_match(inf_table$getCell(rowNo = row, "cutpoint")$footnotes, "No usable cutoff", fixed = TRUE)
  }

  # SubGroup on -> per-variable table hidden; SubGroup removed -> visibility restored on re-init
  opts_sg <- ns$psychopdaROCOptions$new(
    dependentVars = "m1", classVar = "y", subGroup = "grp",
    positiveClass = "Positive", negativeClass = "Negative",
    sensSpecTable = TRUE, refVar = NULL, plotROC = FALSE, run = TRUE
  )
  a <- ns$psychopdaROCClass$new(options = opts_sg, data = d)
  a$init()
  expect_false(a$results$sensSpecTable$get("m1")$visible)
  sub_opt <- opts_sg$option("subGroup")
  sub_opt$value <- NULL
  # Simulate jamovi re-initializing preserved results after removing subGroup
  a$.__enclos_env__$private$.status <- "none"
  a$init()
  expect_true(a$results$sensSpecTable$get("m1")$visible)
  # Inject a stale row to confirm .generateTables() clears stale rows before repopulating
  a$results$sensSpecTable$get("m1")$addRow(rowKey = "stale_row", values = list(decision = "Stale"))
  expect_gt(a$results$sensSpecTable$get("m1")$rowCount, 2L)
  suppressMessages(suppressWarnings(a$run()))
  expect_equal(a$results$sensSpecTable$get("m1")$rowCount, 2L)
})

# ---- F-13: bootstrapNRI duplicate thresholds and component CIs ----

test_that("F-13: bootstrapNRI deduplicates thresholds and returns event/non-event CIs", {
  d <- r117_roc_data()
  y01 <- as.integer(d$y == "Positive")
  set.seed(117)
  res <- expect_no_error(suppressWarnings(bootstrapNRI(
    new_values = d$m1, ref_values = d$m2, actual = y01,
    thresholds = c(0.2, 0.2, 0.5, 0.5), n_boot = 50
  )))
  expect_true(is.finite(res$nri))
  expect_length(res$event_nri_ci, 2L)
  expect_length(res$non_event_nri_ci, 2L)
  expect_true(all(is.finite(res$event_nri_ci)))
  expect_true(all(is.finite(res$non_event_nri_ci)))
  expect_lte(res$event_nri_ci[1], res$event_nri_ci[2])
  expect_lte(res$non_event_nri_ci[1], res$non_event_nri_ci[2])
})

# ---- F-14: direction reversal centering and decisionCurveTable note ----

test_that("F-14: direction reversal survives large offset in IDI/NRI and annotates decisionCurveTable", {
  d <- r117_roc_data()
  d$rev_big <- 1e12 - d$m1
  r <- r117_ps_run(data = d, dependentVars = c("m2", "rev_big"), classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    direction = ">=", calculateIDI = TRUE, calculateNRI = TRUE, refVar = "m2",
    idiNriBootRuns = 100, clinicalUtilityAnalysis = TRUE)
  expect_true("dir_rev_big" %in% names(r$idiTable$notes))
  expect_true("dir_rev_big" %in% names(r$nriTable$notes))
  expect_true("dir_rev_big" %in% names(r$clinicalUtilityTable$notes))
  expect_true("dir_rev_big" %in% names(r$decisionCurveTable$notes))
})

# ---- F-15: LOESS ribbon clamping and fixedSensSpecROC edge label placement ----

test_that("F-15: LOESS ribbon stays in [0,1] and fixedSensSpecROC adapts label placement near edges", {
  d <- r117_roc_data()
  r <- r117_ps_run(data = d, dependentVars = "m1", classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    plotROC = TRUE, smoothing = TRUE, displaySE = TRUE,
    fixedSensSpecAnalysis = TRUE, fixedAnalysisType = "sensitivity",
    fixedSensitivityValue = 0.95, showFixedROC = TRUE)
  loess_df <- r$plotROC$get("m1")$state$loess
  expect_true(!is.null(loess_df) && nrow(loess_df) > 0L)
  expect_true(all(loess_df$ymin >= 0 & loess_df$ymin <= 1, na.rm = TRUE))
  expect_true(all(loess_df$ymax >= 0 & loess_df$ymax <= 1, na.rm = TRUE))

  dest <- tempfile(fileext = ".png")
  on.exit(unlink(dest), add = TRUE)
  expect_true(r$plotROC$get("m1")$saveAs(dest))
  expect_true(r$fixedSensSpecROC$get("m1")$saveAs(dest))
  p_fix <- ggplot2::last_plot()
  txt_layers <- Filter(function(l) inherits(l$geom, "GeomText"), p_fix$layers)
  expect_gte(length(txt_layers), 1L)
  lbl_df <- txt_layers[[1L]]$data
  expect_true(all(lbl_df$x >= 0 & lbl_df$x <= 1))
  expect_true(all(lbl_df$y >= 0 & lbl_df$y <= 1))
})

# ---- F-16: HTML-unsafe variable names '<LOD>' escaped across tables ----

test_that("F-16: variable names like '<LOD>' are escaped via .rocLabel in psychopdaROC and enhancedROC tables", {
  d <- r117_roc_data(n = 40)
  names(d)[names(d) == "m1"] <- "<LOD>"
  rp <- r117_ps_run(data = d, dependentVars = c("<LOD>", "m2"), classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    showExplanations = TRUE, fixedSensSpecAnalysis = TRUE, showThresholdTable = TRUE,
    partialAUC = TRUE, bootstrapCI = TRUE, bootstrapReps = 100,
    compareClassifiers = TRUE, delongTest = TRUE,
    calculateIDI = TRUE, calculateNRI = TRUE, refVar = "m2", idiNriBootRuns = 100,
    effectSizeAnalysis = TRUE, powerAnalysis = TRUE,
    bayesianAnalysis = TRUE, clinicalUtilityAnalysis = TRUE)
  for (tbl_name in c("aucSummaryTable", "clinicalInterpretationTable", "fixedSensSpecTable",
                     "thresholdTable", "partialAUCTable", "bootstrapCITable",
                     "rocComparisonTable", "idiTable", "nriTable",
                     "powerAnalysisTable", "bayesianROCTable",
                     "clinicalUtilityTable", "decisionCurveTable")) {
    vals <- rp[[tbl_name]]$asDF$variable
    expect_true("< LOD>" %in% vals, info = tbl_name)
    expect_false("<LOD>" %in% vals, info = tbl_name)
  }
  expect_true(any(grepl("< LOD>", rp$delongComparisonTable$asDF$comparison, fixed = TRUE)))
  expect_false(any(grepl("<LOD>", rp$delongComparisonTable$asDF$comparison, fixed = TRUE)))
  expect_true(any(grepl("< LOD>", rp$effectSizeTable$asDF$comparison, fixed = TRUE)))
  expect_false(any(grepl("<LOD>", rp$effectSizeTable$asDF$comparison, fixed = TRUE)))

  # enhancedROC 4 remaining sites
  re <- r117_er_run(data = d, outcome = "y", predictors = c("<LOD>", "m2"),
    positiveClass = "Positive", analysisType = "comparative",
    showMetricsDiff = TRUE, comprehensive_output = TRUE)
  expect_true(any(grepl("< LOD>", re$results$detailedComparison$asDF$metric, fixed = TRUE)))
  expect_false(any(grepl("<LOD>", re$results$detailedComparison$asDF$metric, fixed = TRUE)))
  comp_vals <- re$results$comprehensiveAnalysisSummary$asDF$value
  expect_true(any(grepl("< LOD>", comp_vals, fixed = TRUE)))
  expect_false(any(grepl("<LOD>", comp_vals, fixed = TRUE)))

  d3 <- d
  d3$y3 <- factor(rep(c("Low", "Mid", "High"), length.out = nrow(d3)), levels = c("Low", "Mid", "High"))
  for (strat in c("ovr", "ovo")) {
    rmc <- r117_er_run(data = d3, outcome = "y3", predictors = "<LOD>",
      positiveClass = NULL, multiClassROC = TRUE, multiClassStrategy = strat)
    avg_m <- rmc$results$multiClassAverage$asDF$averaging_method
    expect_true(any(grepl("< LOD>", avg_m, fixed = TRUE)), info = strat)
    expect_false(any(grepl("<LOD>", avg_m, fixed = TRUE)), info = strat)
  }
})

# ---- F-17: enhancedROC multi-class-only declarative visibility ----

test_that("F-17: enhancedROC binary panels hide in multi-class-only mode but stay visible for 0/1 numeric outcomes", {
  er_r <- yaml::read_yaml(r117_src("jamovi", "enhancedROC.r.yaml"))
  er_items <- er_r$items[[1L]]$items
  er_by_name <- stats::setNames(er_items, vapply(er_items, `[[`, character(1), "name"))
  ns <- environment(enhancedROC)

  # Multi-class-only: multiClassROC = TRUE, positiveClass = NULL -> binary panels hidden
  opts_mco <- ns$enhancedROCOptions$new(outcome = "y3", predictors = "m1",
    positiveClass = NULL, multiClassROC = TRUE, aucTable = TRUE, rocCurve = TRUE,
    optimalCutoffs = TRUE, diagnosticMetrics = TRUE)
  for (nm in c("aucSummary", "rocCurvePlot", "optimalCutoffSummary", "diagnosticPerformance")) {
    expect_false(isTRUE(opts_mco$eval(er_by_name[[nm]]$visible)), info = paste("mco", nm))
  }
  expect_true(isTRUE(opts_mco$eval(er_by_name[["multiClassAUC"]]$visible)))

  # Numeric 0/1 outcome: multiClassROC = FALSE, positiveClass = NULL -> binary panels visible
  opts_01 <- ns$enhancedROCOptions$new(outcome = "y01", predictors = "m1",
    positiveClass = NULL, multiClassROC = FALSE, aucTable = TRUE, rocCurve = TRUE)
  expect_true(isTRUE(opts_01$eval(er_by_name[["aucSummary"]]$visible)))
  expect_true(isTRUE(opts_01$eval(er_by_name[["rocCurvePlot"]]$visible)))

  # Multi-class + explicit positiveClass -> both visible
  opts_both <- ns$enhancedROCOptions$new(outcome = "y3", predictors = "m1",
    positiveClass = "High", multiClassROC = TRUE, aucTable = TRUE, rocCurve = TRUE)
  expect_true(isTRUE(opts_both$eval(er_by_name[["aucSummary"]]$visible)))
  expect_true(isTRUE(opts_both$eval(er_by_name[["multiClassAUC"]]$visible)))
})

# ---- F-18: psychopdaROC IDI/NRI raw note keys and NA_real_ when n < 10 ----

test_that("F-18: IDI/NRI with n < 10 use NA_real_ (not NaN) and collision-free raw note keys", {
  d <- r117_roc_data(n = 40)
  d[["A B"]] <- c(d$m1[1:8], rep(NA_real_, nrow(d) - 8L))
  d[["A.B"]] <- c(d$m2[1:8], rep(NA_real_, nrow(d) - 8L))
  # Ensure enough non-missing values in each marker overall? Wait: .prepareVarData requires >=2 pos & >=2 neg
  # Construct 8 complete cases with 4 pos and 4 neg so .prepareVarData succeeds while sum(cc) < 10 for IDI/NRI
  idx8 <- c(1:4, 21:24)
  d[["A B"]] <- NA_real_; d[["A B"]][idx8] <- d$m1[idx8]
  d[["A.B"]] <- NA_real_; d[["A.B"]][idx8] <- d$m2[idx8]
  r <- r117_ps_run(data = d, dependentVars = c("m1", "A B", "A.B"), classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    calculateIDI = TRUE, calculateNRI = TRUE, refVar = "m1", idiNriBootRuns = 100)
  for (tbl in list(r$idiTable, r$nriTable)) {
    df <- tbl$asDF
    num_cols <- intersect(c("idi", "nri", "event_nri", "non_event_nri", "ci_lower", "ci_upper"), names(df))
    for (col in num_cols) {
      expect_true(all(is.na(df[[col]])), info = col)
      expect_false(any(is.nan(df[[col]])), info = col)
    }
    expect_true("insufficient_A B" %in% names(tbl$notes))
    expect_true("insufficient_A.B" %in% names(tbl$notes))
  }
})

# ---- F-19: enhancedROC analysisSummary aligns with showAnalysisSummary description ----

test_that("F-19: enhancedROC analysisSummary reports AUC CI and selected cutoff sensitivity/specificity", {
  d <- r117_roc_data()
  r <- r117_er_run(data = d, outcome = "y", predictors = "m1", positiveClass = "Positive",
    showAnalysisSummary = TRUE)
  txt <- r117_strip(r$results$analysisSummary$content)
  expect_match(txt, "95% CI:", fixed = TRUE)
  expect_match(txt, "selected cutoff", fixed = TRUE)
  expect_match(txt, "sensitivity", fixed = TRUE)
  expect_match(txt, "specificity", fixed = TRUE)
})

# ---- F-20: psychopdaROC decisionCurvePlot stores precomputed grid, not raw patient data ----

test_that("F-20: decisionCurvePlot image state holds precomputed curve grid without patient-level vectors", {
  d <- r117_roc_data()
  r <- r117_ps_run(data = d, dependentVars = "m1", classVar = "y",
    positiveClass = "Positive", negativeClass = "Negative",
    clinicalUtilityAnalysis = TRUE,
    treatmentThresholdMin = 0.1, treatmentThresholdMax = 0.5, treatmentThresholdStep = 0.1)
  st <- r$decisionCurvePlot$get("m1")$state
  expect_null(st$risk)
  expect_null(st$outcome)
  expect_true(is.data.frame(st$curve))
  expect_equal(st$curve$net_benefit, r$decisionCurveTable$asDF$net_benefit, tolerance = 1e-12)
  dest <- tempfile(fileext = ".png")
  on.exit(unlink(dest), add = TRUE)
  expect_true(r$decisionCurvePlot$get("m1")$saveAs(dest))
})

# ---- F-21: conflicting patient outcomes rejected consistently in rows and patientMean modes ----

test_that("F-21: conflicting patient outcomes (including excluded levels) are rejected under rows and patientMean", {
  d <- r117_roc_data(n = 20)
  d$pid <- paste0("P", seq_len(nrow(d)))
  # Add an extra row for P1 with an unselected third outcome level
  extra <- d[1L, , drop = FALSE]
  d$y <- as.character(d$y)
  extra$y <- "Indeterminate"
  d2 <- rbind(d, extra)
  d2$y <- factor(d2$y)
  for (unit in c("rows", "patientMean")) {
    expect_error(
      r117_ps_run(data = d2, dependentVars = "m1", classVar = "y",
        positiveClass = "Positive", negativeClass = "Negative",
        patientID = "pid", analysisUnit = unit),
      "conflicting outcome",
      info = unit
    )
  }
})
