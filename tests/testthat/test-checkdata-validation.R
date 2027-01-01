# Exhaustive validation regression tests for checkdata (2026-12-04)
# Companion to development-scripts/validate_checkdata.R and
# development-ideas/checkdata-validation-2026-12-04.md
#
# Live tests lock in verified PASS behaviour against independent oracles
# and enforce regression coverage for all 21 remediated findings
# (VAL-checkdata-01..21).

library(testthat)

.cd_pkg <- function() {
  desc <- file.path("..", "..", "DESCRIPTION")
  if (file.exists(desc)) {
    pkg <- as.character(read.dcf(desc, fields = "Package")[1, 1])
    if (nzchar(pkg)) return(pkg)
  }
  pkg <- testthat::testing_package()
  if (nzchar(pkg)) return(pkg)
  stop("Cannot determine target package namespace for checkdata validation tests")
}

.cd_call <- function(data, var = NULL,
                     showOutliers = TRUE, showDistribution = FALSE,
                     showDuplicates = FALSE, showPatterns = FALSE,
                     rareCategoryThreshold = 5, clinicalValidation = TRUE,
                     outlierTransform = "none", mcarTest = FALSE,
                     cvMinMean = 0.01, showSummary = FALSE,
                     showAbout = FALSE, showCaveats = FALSE) {
  fn <- get("checkdata", envir = asNamespace(.cd_pkg()), inherits = FALSE)
  do.call(fn, list(
    data = data, var = var,
    showOutliers = showOutliers,
    showDistribution = showDistribution,
    showDuplicates = showDuplicates,
    showPatterns = showPatterns,
    rareCategoryThreshold = rareCategoryThreshold,
    clinicalValidation = clinicalValidation,
    outlierTransform = outlierTransform,
    mcarTest = mcarTest,
    cvMinMean = cvMinMean,
    showSummary = showSummary,
    showAbout = showAbout,
    showCaveats = showCaveats
  ))
}

.cd_row <- function(df, key) {
  rn <- gsub('^"|"$', "", rownames(df))
  idx <- which(rn == key)
  expect_equal(length(idx), 1L, info = paste("row key:", key))
  df[idx, , drop = FALSE]
}

.cd_note <- function(tbl, key) {
  e <- tbl$.__enclos_env__$private$.notes[[key]]
  if (is.null(e)) return(NA_character_)
  as.character(get("note", e))
}

# ===========================================================================
# LIVE TESTS — VERIFIED CORRECT BEHAVIOUR (PASS)
# ===========================================================================

test_that("C01/C03/C05/C06/C14/C15/C16 known-answer numeric fixture A1 matches independent oracle", {
  # Oracle: exact hand arithmetic cross-checked with Python numpy/scipy and moments/e1071/DescTools
  d <- data.frame(lab = c(10, 12, 12, 14, 15, 16, 17, 18, 20, 100, NA, NA))
  r <- .cd_call(d, var = "lab", showOutliers = TRUE, showDistribution = TRUE,
                showDuplicates = TRUE, showPatterns = TRUE, showSummary = TRUE)

  mv <- r$missingVals$asDF
  expect_identical(.cd_row(mv, "total_obs")$value, "12")
  expect_identical(.cd_row(mv, "missing_vals")$value, "2 (16.7%)")
  expect_identical(.cd_row(mv, "complete_cases")$value, "10 (83.3%)")
  expect_identical(.cd_row(mv, "unique_vals")$value, "9 (90.0%)")

  ds <- r$distribution$asDF
  expect_equal(.cd_row(ds, "mean")$value, 23.4, tolerance = 1e-8)
  expect_equal(.cd_row(ds, "median")$value, 15.5, tolerance = 1e-8)
  expect_equal(.cd_row(ds, "std_dev")$value, round(27.0850512276, 4), tolerance = 1e-8)
  expect_equal(.cd_row(ds, "mad")$value, 4.4478, tolerance = 1e-8)
  expect_equal(.cd_row(ds, "coeff_var")$value, round(115.748082169, 2), tolerance = 1e-8)
  expect_equal(.cd_row(ds, "skewness")$value, round(2.60418281822, 3), tolerance = 1e-8)
  expect_equal(.cd_row(ds, "range")$value, 90, tolerance = 1e-8)
  expect_equal(.cd_row(ds, "iqr")$value, 5.25, tolerance = 1e-8)

  dup <- r$duplicates$asDF
  expect_identical(dup$value, "12")
  expect_identical(dup$count, 2L)
  expect_equal(dup$percentage, 0.2, tolerance = 1e-8)
})

test_that("C07/C08/C09/C10/C11/C12 outlier methods, consensus, severity and transforms match oracle on A1", {
  # Oracle: exact hand arithmetic + Iglewicz & Hoaglin (1993) modified Z-score (NIST 1.3.5.17)
  d <- data.frame(lab = c(10, 12, 12, 14, 15, 16, 17, 18, 20, 100, NA, NA))
  r_raw  <- .cd_call(d, var = "lab", showOutliers = TRUE, outlierTransform = "none")
  r_log  <- .cd_call(d, var = "lab", showOutliers = TRUE, outlierTransform = "log")
  r_sqrt <- .cd_call(d, var = "lab", showOutliers = TRUE, outlierTransform = "sqrt")

  ms <- r_raw$outlierMethodSummary$asDF
  expect_identical(.cd_row(ms, "zscore")$outliers_detected, 0L)
  expect_identical(.cd_row(ms, "iqr")$outliers_detected, 1L)
  expect_identical(.cd_row(ms, "mad")$outliers_detected, 1L)

  ot_raw <- r_raw$outliers$asDF
  expect_identical(ot_raw$rowNumber, 10L)
  expect_equal(ot_raw$value, 100, tolerance = 1e-8)
  expect_equal(ot_raw$zscore, round(2.8281283043, 3), tolerance = 1e-8)
  expect_identical(c(ot_raw$zscoreFlag, ot_raw$iqrFlag, ot_raw$madFlag), c("-", "Yes", "Yes"))
  expect_identical(ot_raw$severity, "Extreme (flagged by 2 of 2 capable methods; magnitude by modified Z)")

  expect_equal(r_log$outliers$asDF$zscore, round(2.69058322864, 3), tolerance = 1e-8)
  expect_match(r_log$outliers$asDF$severity, "on the log scale", fixed = TRUE)
  expect_equal(r_sqrt$outliers$asDF$zscore, round(2.78869430285, 3), tolerance = 1e-8)
  expect_match(r_sqrt$outliers$asDF$severity, "on the sqrt scale", fixed = TRUE)
})

test_that("C14/C16/C10/C11/C12 canonical datasets::airquality$Ozone matches independent packages", {
  # Oracle: moments::skewness, e1071::skewness(type=1), DescTools::MAD, blinded Python/R oracle
  skip_if_not_installed("moments")
  skip_if_not_installed("e1071")
  skip_if_not_installed("DescTools")

  aq <- datasets::airquality
  oz <- aq$Ozone[!is.na(aq$Ozone)]
  r_raw  <- .cd_call(aq, var = "Ozone", showOutliers = TRUE, showDistribution = TRUE)
  r_log  <- .cd_call(aq, var = "Ozone", showOutliers = TRUE, outlierTransform = "log")
  r_sqrt <- .cd_call(aq, var = "Ozone", showOutliers = TRUE, outlierTransform = "sqrt")

  ds <- r_raw$distribution$asDF
  expect_equal(.cd_row(ds, "mad")$value, round(DescTools::MAD(oz, constant = 1.4826), 4), tolerance = 1e-8)
  expect_equal(.cd_row(ds, "skewness")$value, round(e1071::skewness(oz, type = 1), 3), tolerance = 1e-8)
  expect_equal(.cd_row(ds, "skewness")$value, round(moments::skewness(oz), 3), tolerance = 1e-8)

  expect_identical(r_raw$outliers$asDF$rowNumber, c(62L, 117L))
  expect_identical(r_log$outliers$asDF$rowNumber, 21L)
  expect_equal(r_log$outliers$asDF$zscore, round(-3.94987368547, 3), tolerance = 1e-8)
  expect_identical(r_log$outliers$asDF$severity,
                   "High (flagged by 2 of 3 methods; magnitude by modified Z on the log scale)")
  expect_identical(nrow(r_sqrt$outliers$asDF), 0L)
})

test_that("C17/C24 categorical distribution and entropy match independent oracle on A2 and histopathology", {
  # Oracle: DescTools::Entropy(base = 2) and exact Shannon normalized entropy H / log2(K)
  skip_if_not_installed("DescTools")

  d <- data.frame(
    grade = factor(
      c("Grade 1", "Grade 1", "Grade 2", "Grade 2", "Grade 2", "Grade 2", "Grade 2",
        "Grade 3", "Grade 3", "Grade 3", NA, NA),
      levels = c("Grade 1", "Grade 2", "Grade 3", "Grade 4")
    )
  )
  r <- .cd_call(d, var = "grade", showDistribution = TRUE, showPatterns = TRUE, rareCategoryThreshold = 5)
  ds <- r$distribution$asDF
  expect_equal(.cd_row(ds, "num_categories")$value, 3, tolerance = 1e-8)
  expect_equal(.cd_row(ds, "modal_category")$value, 5, tolerance = 1e-8)
  expect_equal(.cd_row(ds, "balance_index")$value, round(0.937230563216, 3), tolerance = 1e-8)

  hp <- get("histopathology", envir = asNamespace(.cd_pkg()))
  r_sex <- .cd_call(hp, var = "Sex", showDistribution = TRUE, showDuplicates = TRUE)
  tab <- table(hp$Sex[!is.na(hp$Sex)])
  tab <- tab[tab > 0]
  expect_equal(.cd_row(r_sex$distribution$asDF, "balance_index")$value,
               round(DescTools::Entropy(tab, base = 2) / log2(length(tab)), 3),
               tolerance = 1e-8)
  expect_identical(sum(r_sex$duplicates$asDF$count), sum(!is.na(hp$Sex)))
})

test_that("C21 dropout Wilson 95% CI (last-quarter missing rate) and one-sided hypergeometric p match oracle on A3", {
  # Oracle: Wilson (1927) on last-quarter rate k/q = 5/5 (stats::prop.test(5, 5, correct = FALSE))
  # and one-sided exact hypergeometric phyper(4, 5, 15, 6, lower.tail = FALSE) = 3.87e-4
  d <- data.frame(v = c(1:14, rep(NA, 6)))
  r <- .cd_call(d, var = "v", showPatterns = TRUE)
  ci <- suppressWarnings(stats::prop.test(5, 5, correct = FALSE)$conf.int)
  desc <- r$patterns$asDF$description[grepl("dropout pattern", r$patterns$asDF$description)]
  expect_match(desc, sprintf("Likely dropout pattern \\(83\\.3%%.*last-quarter missing rate 100\\.0%%, 95%% CI: %.1f%%-%.1f%%.*25\\.0%% share expected.*one-sided exact hypergeometric p<0\\.001",
                             ci[1] * 100, ci[2] * 100))
})

test_that("C12/C14/C15/C16/C33 metamorphic invariances hold (permutation, shift, scale, sign, log-scale, non-ASCII)", {
  # Oracle: exact algebraic invariance properties (EXEC-PROP)
  set.seed(20261204)
  x <- c(12.3, 14.1, 15.0, 15.8, 16.2, 17.5, 18.1, 19.0, 20.4, 21.1,
         22.0, 23.5, 24.1, 25.0, 88.0, NA, NA)
  d <- data.frame(val = x)
  r0 <- .cd_call(d, var = "val", showOutliers = TRUE, showDistribution = TRUE)

  # Permutation
  r_perm <- .cd_call(d[sample(nrow(d)), , drop = FALSE], var = "val", showOutliers = TRUE, showDistribution = TRUE)
  expect_equal(r_perm$distribution$asDF$value, r0$distribution$asDF$value, tolerance = 1e-8)
  expect_identical(r_perm$outlierMethodSummary$asDF$outliers_detected, r0$outlierMethodSummary$asDF$outliers_detected)

  # Affine shift & positive scale & sign flip
  r_shift <- .cd_call(data.frame(val = x + 1000), var = "val", showOutliers = TRUE, showDistribution = TRUE)
  expect_equal(.cd_row(r_shift$distribution$asDF, "skewness")$value,
               .cd_row(r0$distribution$asDF, "skewness")$value, tolerance = 1e-8)
  expect_equal(r_shift$outliers$asDF$zscore, r0$outliers$asDF$zscore, tolerance = 1e-8)

  r_scale <- .cd_call(data.frame(val = x * 10), var = "val", showOutliers = TRUE, showDistribution = TRUE)
  expect_equal(.cd_row(r_scale$distribution$asDF, "coeff_var")$value,
               .cd_row(r0$distribution$asDF, "coeff_var")$value, tolerance = 1e-8)

  r_neg <- .cd_call(data.frame(val = -x), var = "val", showOutliers = TRUE, showDistribution = TRUE)
  expect_equal(.cd_row(r_neg$distribution$asDF, "skewness")$value,
               -.cd_row(r0$distribution$asDF, "skewness")$value, tolerance = 1e-8)
  expect_equal(r_neg$outliers$asDF$zscore, -r0$outliers$asDF$zscore, tolerance = 1e-8)

  # Log transform multiplicative scale invariance
  r_log1 <- .cd_call(data.frame(val = x), var = "val", showOutliers = TRUE, outlierTransform = "log")
  r_log2 <- .cd_call(data.frame(val = x * 7.5), var = "val", showOutliers = TRUE, outlierTransform = "log")
  expect_equal(r_log2$outliers$asDF$zscore, r_log1$outliers$asDF$zscore, tolerance = 1e-8)

  # Non-ASCII & special characters in column name
  nm <- "Gr\u00e9ade sc\u00f8re {1} (mg/dL) %"
  dw <- data.frame(val = x, check.names = FALSE)
  names(dw) <- nm
  r_w <- .cd_call(dw, var = nm, showOutliers = TRUE, showDistribution = TRUE, showSummary = TRUE)
  expect_equal(r_w$distribution$asDF$value, r0$distribution$asDF$value, tolerance = 1e-8)
})

test_that("C12/C23/C25/C27/C28/C33 option semantics, guards, empty-data rejection, and disqualifiers hold", {
  # Oracle: exact threshold & contract definitions in checkdata.a.yaml
  # Empty dataset rejects cleanly
  expect_error(.cd_call(data.frame(x = numeric(0)), var = "x"), "no observations")

  # Log skip on zero vs negative; sqrt succeeds on zero
  d_zero <- data.frame(x = c(0, 1:18, 500))
  r_log0 <- .cd_call(d_zero, var = "x", showOutliers = TRUE, outlierTransform = "log")
  r_sq0  <- .cd_call(d_zero, var = "x", showOutliers = TRUE, outlierTransform = "sqrt")
  expect_match(.cd_note(r_log0$outlierMethodSummary, "transform"), "Log transform requested but not applied")
  expect_match(.cd_note(r_sq0$outlierMethodSummary, "transform"), "after a sqrt transformation")

  # Clinical disqualifiers prevent false flags on derived columns
  for (nm in c("HbA1c", "CreatinineClearance", "NecrosisPercent", "TStage", "CR")) {
    df <- stats::setNames(data.frame(c(0, 15, 45, 95, rep(30, 20))), nm)
    p <- .cd_call(df, var = nm, clinicalValidation = TRUE, showPatterns = TRUE)$patterns$asDF
    expect_false(any(grepl("^Clinical Validation:", p$pattern)), info = nm)
  }

  # mcarTest emits explanation even when showPatterns = FALSE
  d_m <- data.frame(x = c(1:30, rep(NA, 10)))
  r_mc <- .cd_call(d_m, var = "x", mcarTest = TRUE, showPatterns = FALSE)
  expect_match(r_mc$qualityText$content, "MCAR: Little's MCAR test is multivariate")

  # Sample size guard boundaries: 9 vs 10, 29 vs 30, 49 vs 50
  pen_for <- function(n) {
    qt <- .cd_call(data.frame(x = seq_len(n)), var = "x", showOutliers = FALSE)$qualityText$content
    as.integer(sub(".*Sample Size:\\s+-\\s*([0-9]+) / 30.*", "\\1", qt))
  }
  expect_identical(vapply(c(9, 10, 29, 30, 49, 50), pen_for, integer(1)),
                   c(30L, 15L, 15L, 5L, 5L, 0L))
})

# ===========================================================================
# REGRESSION TESTS FOR REMEDIATED VALIDATION FINDINGS (VAL-checkdata-01..21)
# ===========================================================================

test_that("VAL-checkdata-01 (C24) categorical encoding, case, and whitespace checks fire on factors (jamovi type)", {
  # Oracle: direct category string inspection on jamovi factor delivery type
  r_sex  <- .cd_call(data.frame(s = factor(c(rep("Male", 10), rep("Female", 10), "M", "F"))), var = "s", showPatterns = TRUE)
  r_case <- .cd_call(data.frame(c = factor(c(rep("Positive", 10), rep("positive", 5), rep("Negative", 10)))), var = "c", showPatterns = TRUE)
  r_ws   <- .cd_call(data.frame(w = factor(c(rep("Grade 1", 10), rep(" Grade 1 ", 5), rep("Grade 2", 10)))), var = "w", showPatterns = TRUE)

  expect_match(r_sex$qualityText$content, "Inconsistent category encoding")
  expect_true(any(grepl("Case inconsistencies", r_case$patterns$asDF$description)))
  expect_true(any(grepl("Leading/trailing spaces", r_ws$patterns$asDF$description)))
})

test_that("VAL-checkdata-02 (C07/C08) outlier detection does not silently report green 'No outliers detected' at zero-power n=3 or n=10 MAD=0", {
  # Oracle: algebraic bounds (Type 7 IQR fence >= x_(3) at n=3; Shiffler 1988 max|z| = (n-1)/sqrt(n) = 2.846 < 3 at n=10)
  r_n3 <- .cd_call(data.frame(x = c(0, 0, 1e100)), var = "x", showOutliers = TRUE)
  expect_true(nrow(r_n3$outliers$asDF) > 0L || grepl("At least 4 complete observations", r_n3$outliers$notes$empty$note))

  r_n10 <- .cd_call(data.frame(x = c(1, 1, 1, 1, 1, 1, 2, 2, 2, 1e12)), var = "x", showOutliers = TRUE)
  expect_true(nrow(r_n10$outliers$asDF) > 0L ||
              grepl("impossible|cannot|n\\s*<=\\s*10|n\\s*<\\s*11", r_n10$outliers$notes$empty$note, ignore.case = TRUE))
})

test_that("VAL-checkdata-03 (C17/C27) constant categorical variable is neither 'well balanced' nor Grade A (100/100)", {
  # Oracle: 0/0 normalized entropy is undefined for K=1; constant variable has zero information
  cdt <- get("checkdata_test", envir = asNamespace(.cd_pkg()))
  r <- .cd_call(cdt, var = "constant_var", showDistribution = TRUE, showPatterns = TRUE, showSummary = TRUE)
  expect_true(is.na(.cd_row(r$distribution$asDF, "balance_index")$value))
  expect_false(grepl("well balanced", .cd_row(r$distribution$asDF, "balance_index")$interpretation))
  expect_false(grepl("Grade A", r$qualityText$content))
})

test_that("VAL-checkdata-04 (C25) clinical unit inference resists single typo and advertised glucose/systolic claims match implementation", {
  # Oracle: median-based unit inference & clinical footnote contract
  cr <- .cd_call(data.frame(creatinine = c(seq(0.8, 1.2, length.out = 50), 25)), var = "creatinine", showPatterns = TRUE)$patterns$asDF$description
  expect_true(any(grepl("mg/dL", cr)) && !any(grepl("SI units", cr)))

  hb <- .cd_call(data.frame(hemoglobin = c(seq(12, 16, length.out = 50), 140)), var = "hemoglobin", showPatterns = TRUE)$patterns$asDF$description
  expect_true(any(grepl("g/dL", hb)) && !any(grepl("SI units", hb)))

  ht <- .cd_call(data.frame(height = c(seq(1.60, 1.85, length.out = 50), 175)), var = "height", showPatterns = TRUE)$patterns$asDF$description
  expect_true(any(grepl("0\\.5-2\\.5 m", ht)) && !any(grepl("assumed cm", ht)))

  r_cav <- .cd_call(data.frame(glucose = c(-50, 9999, rep(95, 20))), var = "glucose", showPatterns = TRUE, showCaveats = TRUE)
  expect_true(any(grepl("^Clinical Validation:", r_cav$patterns$asDF$pattern)) ||
              !grepl("glucose", r_cav$caveatsAssumptions$content, ignore.case = TRUE))
})

test_that("VAL-checkdata-05 (C16/C26) large finite values (1e110, +-1e308) do not crash via cubic skewness overflow", {
  # Oracle: scale-invariance of g1 (moments::skewness(c(0, 1, 2, 10)))
  skip_if_not_installed("moments")
  r1 <- .cd_call(data.frame(x = c(0, 1e110, 2e110, 1e111)), var = "x", showDistribution = TRUE)
  expect_equal(.cd_row(r1$distribution$asDF, "skewness")$value,
               round(moments::skewness(c(0, 1, 2, 10)), 3), tolerance = 1e-6)
  expect_no_error(.cd_call(data.frame(x = c(-1e308, 1e308, 1e308)), var = "x", showDistribution = TRUE))
})

test_that("VAL-checkdata-06 (C04/C22/C26/C27) thresholds use unrounded rates consistently without rounding-induced contradictions", {
  # Oracle: exact rational proportions vs stated threshold rules
  r_tiny <- .cd_call(data.frame(x = c(NA, seq_len(2999))), var = "x", showOutliers = FALSE)
  expect_false(.cd_row(r_tiny$missingVals$asDF, "missing_vals")$interpretation == "Excellent - Complete data")

  # 40/266 = 15.0376% (>15%, rounds to 15.0%)
  r_1504 <- .cd_call(data.frame(x = c(rep(NA, 40), seq_len(226))), var = "x", showOutliers = FALSE)
  expect_match(r_1504$qualityText$content, "Missing Data:\\s+-15 / 40 pts")

  # 53/264 = 20.076%? Use 51/254 = 20.079%; 41/204 = 20.098%; exact <20.05: 501/2500 = 20.04%
  r_2004 <- .cd_call(data.frame(x = c(rep(NA, 501), seq_len(1999))), var = "x", showOutliers = FALSE, showPatterns = TRUE)
  p20 <- r_2004$patterns$asDF
  sub_row <- p20[grepl("Substantial missing data", p20$description), , drop = FALSE]
  expect_identical(sub_row$recommendation, "Investigate missing data mechanisms")

  # 26/259 = 10.0386% outliers (>10%, rounds to 10.0%)
  r_out <- .cd_call(data.frame(x = c(rep(10, 120), rep(11, 113), rep(1000, 26))), var = "x", showOutliers = TRUE, showPatterns = TRUE)
  pat_out <- r_out$patterns$asDF$description[r_out$patterns$asDF$pattern == "Outlier Pattern"]
  expect_match(pat_out, "^High outlier rate")

  # Exact 15.0% in bundled checkdata_test$cholesterol_moderate_missing
  cdt <- get("checkdata_test", envir = asNamespace(.cd_pkg()))
  r_chol <- .cd_call(cdt, var = "cholesterol_moderate_missing", showPatterns = TRUE)
  expect_identical(grepl("Substantial", .cd_row(r_chol$missingVals$asDF, "missing_vals")$interpretation),
                   grepl("Substantial missing data", .native_notice_text(r_chol)))
})

test_that("VAL-checkdata-07 (C02/C27/C28) sample-size adequacy, penalties, and notices reflect complete cases, not total rows", {
  # Oracle: effective sample size is n_complete
  r_hi <- .cd_call(data.frame(x = c(10:17, rep(NA, 92))), var = "x", showOutliers = TRUE)
  expect_match(r_hi$qualityText$content, "Sample Size:\\s+-30 / 30 pts")
  expect_match(.native_notice_text(r_hi), "small sample", ignore.case = TRUE)
  expect_false(.cd_row(r_hi$missingVals$asDF, "total_obs")$interpretation == "Adequate sample size")
})

test_that("VAL-checkdata-08 (C30) educational HTML panels accurately state variable type, outlier-off status, scoring rules, and components", {
  # Oracle: backend behaviour in R/checkdata.b.R
  r_dt <- .cd_call(data.frame(dt = seq.Date(as.Date("2025-01-01"), by = "day", length.out = 20)), var = "dt", showSummary = TRUE)
  expect_false(grepl("This categorical variable", r_dt$naturalSummary$content))

  r_off <- .cd_call(data.frame(x = c(seq(10, 18, length.out = 80), rep(500, 20))), var = "x", showOutliers = FALSE, showSummary = TRUE)
  expect_match(r_off$naturalSummary$content, "not assessed|did not run|excluded|switched off", ignore.case = TRUE)

  r_n15 <- .cd_call(data.frame(x = c(rep(10, 4), rep(11, 4), rep(12, 4), 100, 110, 120)), var = "x", showOutliers = TRUE, showCaveats = TRUE, showAbout = TRUE)
  expect_false(grepl("With n<30, outlier flags are informative only", r_n15$caveatsAssumptions$content))
  expect_match(sub(".*Quality Scoring:</strong>(.*?)</li>.*", "\\1", r_n15$aboutAnalysis$content), "clinical", ignore.case = TRUE)
})

test_that("VAL-checkdata-09 (C26) .validateData runs on Inf-cleaned values so all-Inf, partial-Inf, and constant+Inf warnings are accurate", {
  # Oracle: treating Inf/-Inf as missing consistently across validation and summaries
  r_all <- .cd_call(data.frame(x = rep(Inf, 20)), var = "x", showPatterns = TRUE)
  expect_match(r_all$qualityText$content, "only missing values")
  expect_false(grepl("only one unique value", r_all$qualityText$content))

  r_part <- .cd_call(data.frame(x = c(1:5, rep(Inf, 15))), var = "x", showPatterns = TRUE)
  expect_match(r_part$qualityText$content, "Small sample size \\(n = 5\\)")

  r_ci <- .cd_call(data.frame(x = c(rep(5, 5), Inf)), var = "x", showPatterns = TRUE)
  expect_match(r_ci$qualityText$content, "only one unique value")
})

test_that("VAL-checkdata-10 (C26) zero-mean symmetric data does not false-alarm 'Extremely wide data range'", {
  # Oracle: clean standard symmetric variable c(-2,-1,0,1,2) has finite range 4 and no data-entry error
  r <- .cd_call(data.frame(z_change = c(-2, -1, 0, 1, 2, -2, -1, 0, 1, 2)), var = "z_change", showPatterns = TRUE)
  expect_false(grepl("Extremely wide data range", r$qualityText$content))
})

test_that("VAL-checkdata-11 (C20) Wald-Wolfowitz runs test uses exact discrete p-value (Swed & Eisenhart 1943) at small n", {
  # Oracle: exact Swed & Eisenhart (1943) two-sided p-value for (n1=5, n2=5, R=3) is 20/252 = 0.0794 > 0.05
  # Check exact p for Fixture A3 (n1=6, n2=14, R=2): exact = 5.16e-5 vs asymp = 4.29e-5; for (5,5,R=3): asymp=0.0442 vs exact=0.0397
  # At (5,5,R=3) and (5,5,R=9), exact two-sided P(|R-6|>=3) = 20/252 = 0.0794 > 0.05, so R=3 must NOT be significant at alpha=0.05!
  d <- data.frame(x = c(NA, NA, 1, 2, 3, 4, 5, NA, NA, NA)) # n1=5, n2=5, R=3
  r <- .cd_call(d, var = "x", showOutliers = FALSE, showPatterns = TRUE)
  runs_desc <- r$patterns$asDF$description[grepl("runs test", r$patterns$asDF$description)]
  expect_match(runs_desc, "consistent with randomness")
})

test_that("VAL-checkdata-12 (C21) dropout detector identifies 100% monotone tail dropout at 75% overall missingness", {
  # Oracle: exact hypergeometric test Hypergeom(N=100, Q=25, n_miss=75) at k=25 has P(K>=25) = 2.66e-6
  d <- data.frame(x = c(rep(1, 25), rep(NA, 75)))
  r <- .cd_call(d, var = "x", showOutliers = FALSE, showPatterns = TRUE)
  expect_true(any(grepl("dropout pattern", r$patterns$asDF$description)))
})

test_that("VAL-checkdata-13 (C25) pathology specimen weight columns in grams are not falsely flagged as body weight >200 kg", {
  # Oracle: normal human placenta weight is 450-650 g, not >200 kg body weight
  r <- .cd_call(data.frame(placenta_weight = c(450, 520, 610, rep(500, 20))), var = "placenta_weight", showPatterns = TRUE)
  expect_false(any(grepl("^Clinical Validation:", r$patterns$asDF$pattern)))
})

test_that("VAL-checkdata-14 (C31) default outlier screening guards against mass false penalties on clean right-skewed biomarkers", {
  # Oracle: Monte Carlo simulation (R=100) on clean uncontaminated Lognormal(0,1)
  set.seed(20261204)
  penalized <- vapply(seq_len(100L), function(i) {
    qt <- .cd_call(data.frame(x = stats::rlnorm(100, 0, 1)), var = "x", showOutliers = TRUE)$qualityText$content
    pen <- as.integer(sub(".*Outliers:\\s+-\\s*([0-9]+) / 30.*", "\\1", qt))
    pen >= 10L
  }, logical(1))
  expect_lt(mean(penalized), 0.25)
})

test_that("VAL-checkdata-15 (C33) public wrapper handles default var=NULL cleanly and hides unselected educational panels", {
  # Oracle: checkdata.a.yaml var default: NULL contract & visibility contract
  r <- .cd_call(data.frame(x = 1:10), var = NULL, showSummary = TRUE, showAbout = TRUE, showCaveats = TRUE)
  expect_true(r$todo$visible)
  expect_false(r$naturalSummary$visible)
  expect_false(r$aboutAnalysis$visible)
  expect_false(r$caveatsAssumptions$visible)
})

test_that("VAL-checkdata-16 (C14/C15/C16) distribution preserves small-scale precision, marks constant skewness NA, warns negative CV, avoids '|mean|<0.000'", {
  # Oracle: exact arithmetic and statistical domain definitions
  x_tiny <- (1:10) * 1e-12
  r_tiny <- .cd_call(data.frame(x = x_tiny), var = "x", showDistribution = TRUE, cvMinMean = 0)
  expect_equal(.cd_row(r_tiny$distribution$asDF, "mean")$value, mean(x_tiny), tolerance = 1e-6)

  r_const <- .cd_call(data.frame(x = rep(5, 30)), var = "x", showDistribution = TRUE)
  expect_true(is.na(.cd_row(r_const$distribution$asDF, "skewness")$value))

  r_neg <- .cd_call(data.frame(x = c(-100, -10, -8, -7, -6, -5, -4, -3, -2, -1)), var = "x", showDistribution = TRUE)
  expect_false(grepl("appropriate for ratio scale data", .cd_row(r_neg$distribution$asDF, "coeff_var")$interpretation))

  r_cv0 <- .cd_call(data.frame(x = c(-1, 1, -1, 1, -1, 1)), var = "x", showDistribution = TRUE, cvMinMean = 0)
  expect_false(grepl("\\|mean\\| < 0\\.000", .cd_row(r_cv0$distribution$asDF, "coeff_var")$interpretation))
})

test_that("VAL-checkdata-17 (C20) runs test formats p < 0.001 as 'p<0.001' rather than 'p=0.000'", {
  # Oracle: SAMPL reporting rule; true p = 9.52e-7 on airquality$Ozone
  r <- .cd_call(datasets::airquality, var = "Ozone", showPatterns = TRUE)
  runs_desc <- r$patterns$asDF$description[grepl("runs test", r$patterns$asDF$description)]
  expect_false(grepl("p=0\\.000", runs_desc))
  expect_match(runs_desc, "p<0\\.001|p < 0\\.001")
})

test_that("VAL-checkdata-18 (C19) duplicates lists unused factor levels with a count of 0 and explains 0-duplicate numeric runs", {
  # Oracle: consistency with distribution num_categories and empty-table disclosure rule
  d_f <- data.frame(g = factor(c("A", "A", "B"), levels = c("A", "B", "Unused")))
  r_f <- .cd_call(d_f, var = "g", showDuplicates = TRUE)
  expect_equal(as.numeric(r_f$duplicates$asDF$count[match(c("A", "B", "Unused"), r_f$duplicates$asDF$value)]), c(2, 1, 0))

  set.seed(123)
  r_u <- .cd_call(data.frame(x = stats::rnorm(50)), var = "x", showDuplicates = TRUE)
  expect_true(!r_u$duplicates$visible || length(r_u$duplicates$.__enclos_env__$private$.notes) > 0L)
})

test_that("VAL-checkdata-19 (C06/C17) n=1 unique_vals does not claim 'Very high variability' and 50/50 modal ties report both categories", {
  # Oracle: internal logical consistency & tie symmetry
  r_n1 <- .cd_call(data.frame(x = 42), var = "x")
  expect_false(.cd_row(r_n1$missingVals$asDF, "unique_vals")$interpretation == "Very high variability")

  d_tie <- data.frame(arm = factor(c(rep("Drug A", 20), rep("Drug B", 20))))
  r_tie <- .cd_call(d_tie, var = "arm", showDistribution = TRUE)
  interp <- .cd_row(r_tie$distribution$asDF, "modal_category")$interpretation
  expect_true(grepl("Drug A", interp) && grepl("Drug B", interp))
})

test_that("VAL-checkdata-20 (C13/C29) outlier table title at n<10, qualityText informative-only line, and skipped transform are disclosed", {
  # Oracle: cross-output disclosure consistency
  r_n6 <- .cd_call(data.frame(x = 10:15), var = "x", showOutliers = TRUE)
  expect_false(grepl(">=2 methods", r_n6$outliers$title))

  # at most two thirds tied: with 6 of 8 tied the IQR rule is not applied and nothing is flagged
  r_n8 <- .cd_call(data.frame(x = c(1, 1, 1, 1, 2, 2, 3, 10)), var = "x", showOutliers = TRUE)
  out_line <- regmatches(r_n8$qualityText$content, regexpr("Outliers Detected:[^\n]*", r_n8$qualityText$content))
  expect_match(out_line, "informative", ignore.case = TRUE)

  r_skip <- .cd_call(data.frame(x = c(0, 1:18, 500)), var = "x", showOutliers = TRUE, outlierTransform = "log")
  expect_match(r_skip$qualityText$content, "not applied|skipped|raw", ignore.case = TRUE)
})

test_that("VAL-checkdata-21 (C32) bibliographic references accurately cite Tierney & Cook (2023), Iglewicz & Hoaglin (1993), and Little (1988)", {
  # Oracle: citation('naniar'), Iglewicz & Hoaglin (1993), Little (1988) JASA 83(404):1198-1202
  refs_path <- file.path("..", "..", "jamovi", "00refs.yaml")
  ryml_path <- file.path("..", "..", "jamovi", "checkdata.r.yaml")
  skip_if_not(file.exists(refs_path) && file.exists(ryml_path))
  refs_txt <- paste(readLines(refs_path, warn = FALSE), collapse = "\n")
  m <- regexpr("(?m)^    naniar:[\\s\\S]*?(?=^    \\S|\\z)", refs_txt, perl = TRUE)
  naniar_entry <- substr(refs_txt, m[1], m[1] + attr(m, "match.length") - 1L)
  expect_false(grepl("McBain|Fay", naniar_entry))

  ryml_txt <- paste(readLines(ryml_path, warn = FALSE), collapse = "\n")
  expect_match(ryml_txt, "iglewicz", ignore.case = TRUE)
  expect_match(ryml_txt, "little", ignore.case = TRUE)
})

# ===========================================================================
# REGRESSION TESTS FOR INDEPENDENT REVIEW FINDINGS (IR-checkdata-01..17)
# ===========================================================================

test_that("IR-checkdata-01/03/04 per-rule clinical disqualifiers preserve standard unit columns and report Not assessed accurately", {
  # Standard unit-annotated clinical columns MUST run plausibility checks
  std_cases <- list(
    "Hemoglobin (g/dL)"  = c(-50, 999, rep(13.5, 30)),
    "Hemoglobin (g/L)"   = c(-50, 999, rep(135, 30)),
    "Creatinine (mg/dL)" = c(-10, 500, rep(1.0, 30)),
    "Age_at_biopsy"      = c(-5, 250, rep(55, 30))
  )
  for (nm in names(std_cases)) {
    df_c <- stats::setNames(data.frame(std_cases[[nm]], check.names = FALSE), nm)
    r_c <- .cd_call(df_c, var = nm, clinicalValidation = TRUE, showPatterns = TRUE)
    expect_true(any(grepl("^Clinical Validation:", r_c$patterns$asDF$pattern)), info = nm)
  }

  # Non-target / non-SI columns MUST NOT trigger false clinical flags
  non_target <- list(
    "HbF"              = c(0.5, 0.8, 1.1, rep(0.9, 20)),
    "weight_pounds"    = c(150, 180, 215, rep(175, 20)),
    "height_ft"        = c(5.2, 5.8, 6.1, rep(5.6, 20)),
    "sample_weight"    = c(0.8, 1.0, 1.2, rep(1.0, 20)),
    "urine_creatinine" = c(25, 120, 240, rep(110, 20)),
    "pancreas_weight"  = c(70, 85, 220, rep(90, 20))
  )
  for (nm in names(non_target)) {
    df_f <- stats::setNames(data.frame(non_target[[nm]], check.names = FALSE), nm)
    r_f <- .cd_call(df_f, var = nm, clinicalValidation = TRUE, showPatterns = TRUE)
    expect_false(any(grepl("^Clinical Validation:", r_f$patterns$asDF$pattern)), info = nm)
  }

  # Unchecked variables or clinicalValidation=FALSE report "Not assessed"
  r_off <- .cd_call(data.frame(Age = c(-50, 300, rep(50, 30))), var = "Age", clinicalValidation = FALSE)
  expect_match(r_off$qualityText$content, "Clinical Checks:.*Not assessed")
  expect_false(grepl("0 plausibility checks failed", r_off$qualityText$content, fixed = TRUE))

  r_glu <- .cd_call(data.frame(Glucose = c(-50, 9999, rep(95, 30))), var = "Glucose", clinicalValidation = TRUE)
  expect_match(r_glu$qualityText$content, "Clinical Checks:.*Not assessed")
  expect_false(grepl("0 plausibility checks failed", r_glu$qualityText$content, fixed = TRUE))
})

test_that("IR-checkdata-02 dropout rule requires one-sided hypergeometric p < 0.05 and reports valid last-quarter Wilson CI", {
  # Single missing value in N=5 (exact p = 0.200) must NOT trigger Likely dropout
  r5 <- .cd_call(data.frame(x = c(1, 2, 3, 4, NA)), var = "x", showOutliers = FALSE, showPatterns = TRUE)
  expect_false(any(grepl("Likely dropout pattern", r5$patterns$asDF$description)))

  # N=100, m=75, q=25, k=25: last-quarter rate 100.0% [86.7%-100.0%], one-sided p<0.001
  r75 <- .cd_call(data.frame(x = c(rep(1, 25), rep(NA, 75))), var = "x", showOutliers = FALSE, showPatterns = TRUE)
  d75 <- r75$patterns$asDF$description[grepl("dropout pattern", r75$patterns$asDF$description)]
  expect_match(d75, "last-quarter missing rate 100\\.0%, 95% CI: 86\\.7%-100\\.0%.*one-sided exact hypergeometric p<0\\.001")
})

test_that("IR-checkdata-05/06/07/13/15/16 narrative, cross-output, and floating-point consistency hold", {
  # Constant variable Grade C must not advise 'No immediate actions required'
  r_const <- .cd_call(data.frame(x = rep(5, 50)), var = "x", showSummary = TRUE)
  expect_false(grepl("No immediate actions required", r_const$naturalSummary$content, fixed = TRUE))
  expect_match(r_const$naturalSummary$content, "constant value")

  # todo does not advertise Regulatory compliance; aboutAnalysis does not claim validation studies
  r0 <- .cd_call(data.frame(x = 1:10), var = NULL)
  r_ab <- .cd_call(data.frame(x = 1:10), var = "x", showAbout = TRUE)
  expect_false(grepl("Regulatory compliance", r0$todo$content, ignore.case = TRUE))
  expect_false(grepl("validation studies", r_ab$aboutAnalysis$content, ignore.case = TRUE))

  # n=10 MAD=0 Limitations does not claim Consensus detection
  r10 <- .cd_call(data.frame(x = c(1, 1, 1, 1, 1, 1, 2, 2, 2, 100)), var = "x", showOutliers = TRUE)
  expect_false(grepl("outliers: consensus detection", r10$qualityText$content, ignore.case = TRUE))

  # Missingness tiers and thresholds align across missingVals, notices, and patterns
  r25 <- .cd_call(data.frame(x = c(rep(NA, 25), seq_len(75))), var = "x", showOutliers = FALSE)
  expect_identical(.cd_row(r25$missingVals$asDF, "complete_cases")$interpretation, "Concerning completeness")
  r18 <- .cd_call(data.frame(x = c(rep(NA, 18), seq_len(82))), var = "x", showOutliers = FALSE, showPatterns = TRUE)
  expect_true(any(grepl("Substantial missing data", r18$patterns$asDF$description)))
  r40 <- .cd_call(data.frame(x = c(rep(NA, 40), seq_len(60))), var = "x", showOutliers = FALSE, showPatterns = TRUE)
  expect_true(any(grepl("Extensive missing data", r40$patterns$asDF$description)))
  expect_match(.native_notice_text(r40), "Extensive missing data")

  # Skew-confounded biomarker propagates to patterns and naturalSummary
  set.seed(42)
  r_sk <- .cd_call(data.frame(b = stats::rlnorm(120, 0, 1.2)), var = "b",
                   showOutliers = TRUE, showPatterns = TRUE, showSummary = TRUE)
  expect_true(any(grepl("Skewness-Confounded", r_sk$patterns$asDF$pattern)))
  expect_match(r_sk$naturalSummary$content, "confounded by right skewness")

  # unique() and duplicates agree on 0.1+0.2 vs 0.3
  r_fp <- .cd_call(data.frame(x = c(0.1 + 0.2, 0.3, 1, 2, 3)), var = "x", showDuplicates = TRUE, showOutliers = FALSE)
  expect_identical(nrow(r_fp$duplicates$asDF), 0L)
})

test_that("IR-checkdata-08/09/11/12 scale-safe SD/Z-scores, IEEE 754 rare threshold, MAD=0 masking note, and clearWith hold", {
  # Scale-safe Z-score and SD at 1e200 and 1e-200
  r_hi <- .cd_call(data.frame(x = c(rep(1e200, 12), 1e205)), var = "x", showOutliers = TRUE, showDistribution = TRUE)
  r_lo <- .cd_call(data.frame(x = c(rep(1e-200, 12), 1e-195)), var = "x", showOutliers = TRUE, showDistribution = TRUE)
  expect_identical(.cd_row(r_hi$outlierMethodSummary$asDF, "zscore")$outliers_detected, 1L)
  expect_identical(.cd_row(r_lo$outlierMethodSummary$asDF, "zscore")$outliers_detected, 1L)
  expect_true(is.finite(.cd_row(r_hi$distribution$asDF, "std_dev")$value))
  expect_gt(.cd_row(r_lo$distribution$asDF, "std_dev")$value, 0)

  # Exact 7% and 14% categories are NOT flagged as strictly < threshold%
  r_r7 <- .cd_call(data.frame(c = factor(c(rep("A", 93), rep("B", 7)))), var = "c",
                   showDistribution = TRUE, showPatterns = TRUE, rareCategoryThreshold = 7)
  expect_false("rare_categories" %in% gsub('^"|"$', "", rownames(r_r7$distribution$asDF)))
  expect_false(any(grepl("Rare categories", r_r7$patterns$asDF$description)))

  # Zero-inflated MAD=0 with IQR-only masked outliers discloses masking risk
  r_zi <- .cd_call(data.frame(mitoses = c(rep(0, 11), 1:7, 100, 100)), var = "mitoses", showOutliers = TRUE)
  expect_match(r_zi$noOutliers$content, "masking risk", ignore.case = TRUE)

  # patterns clearWith contains showOutliers and outlierTransform
  r_cw <- .cd_call(data.frame(x = 1:15), var = "x", showPatterns = TRUE)
  pat_cw <- r_cw$patterns$.__enclos_env__$private$.clearWith
  expect_true(all(c("showOutliers", "outlierTransform") %in% pat_cw))
})

# ===========================================================================
# 2026-12-06 POST-REMEDIATION VALIDATION EXTENSIONS (LIVE + OPEN DEFECT)
# ===========================================================================

test_that("C25/C29/C33/C34 explicit ASCII unit-token override, visibility contracts, method footnotes, and weightsSupport", {
  # Oracle: explicit unit tokens override median-based unit inference (R/checkdata.b.R)
  unit_mismatch <- list(
    "Hemoglobin (g/dL)"   = c(120, 130, 140, rep(135, 15)),
    "Hemoglobin (g/L)"    = c(12, 13, 14, rep(13.5, 15)),
    "Creatinine (mg/dL)"  = c(80, 90, 100, rep(88, 15)),
    "Creatinine (umol/L)" = c(0.8, 1.0, 1.2, rep(1.0, 15))
  )
  for (nm in names(unit_mismatch)) {
    df_u <- stats::setNames(data.frame(unit_mismatch[[nm]], check.names = FALSE), nm)
    r_u <- .cd_call(df_u, var = nm, clinicalValidation = TRUE, showPatterns = TRUE)
    expect_true(any(grepl("^Clinical Validation:", r_u$patterns$asDF$pattern)), info = nm)
  }

  # All 4 visibility contracts (var=NULL, numeric w/ outlier, numeric w/o outlier, categorical)
  r_null <- .cd_call(data.frame(x = 1:10), var = NULL)
  expect_true(r_null$todo$visible)
  expect_false(r_null$qualityText$visible)
  expect_false(r_null$missingVals$visible)

  r_out <- .cd_call(data.frame(x = c(10, 12, 12, 14, 15, 16, 17, 18, 20, 100)), var = "x", showOutliers = TRUE)
  expect_true(r_out$outliers$visible)
  expect_true(r_out$outlierMethodSummary$visible)
  expect_null(r_out$outliers$notes$empty)

  r_no <- .cd_call(data.frame(x = 1:20), var = "x", showOutliers = TRUE)
  # tables without rows stay in place and say why
  expect_true(r_no$outliers$visible)
  expect_equal(r_no$outliers$rowCount, 0)
  expect_match(r_no$outliers$notes$empty$note, "does not establish that the variable is free of erroneous values")
  expect_true(r_no$outlierMethodSummary$visible)

  r_cat <- .cd_call(data.frame(g = factor(c("A", "B", "A", "B"))), var = "g", showOutliers = TRUE)
  expect_false(r_cat$outliers$visible)
  expect_false(r_cat$outlierMethodSummary$visible)
  shown <- unlist(lapply(r_cat$items, function(x) if (inherits(x, "Notice") && x$visible) x$content))
  expect_true(any(grepl("numeric variables only", shown)))

  # Distribution methodsNote discloses g1 skewness and Type 7 quartiles; runsMethodNote cites Swed-Eisenhart
  r_fn <- .cd_call(data.frame(x = c(1:14, rep(NA, 6))), var = "x", showDistribution = TRUE, showPatterns = TRUE)
  expect_match(.cd_note(r_fn$distribution, "methodsNote"), "g1.*Type 7", ignore.case = FALSE)
  expect_match(.cd_note(r_fn$patterns, "runsMethodNote"), "Swed-Eisenhart", fixed = TRUE)

  # Schema weightsSupport: none
  ayml_path <- file.path("..", "..", "jamovi", "checkdata.a.yaml")
  if (file.exists(ayml_path)) {
    expect_true(any(grepl("^weightsSupport:\\s*none\\s*$", readLines(ayml_path, warn = FALSE))))
  }
})

test_that("VAL-checkdata-22 (C25) Unicode Creatinine (U+00B5/U+03BC mol/L) enforces SI unit range on mistyped mg/dL values", {
  # Oracle: explicit SI unit label (U+00B5 micro sign or U+03BC Greek mu) requires 26.52-884 umol/L range
  # even when mistyped mg/dL values have median <= 20
  for (nm in c("Creatinine (\u00b5mol/L)", "Creatinine (\u03bcmol/L)")) {
    d <- stats::setNames(data.frame(c(0.8, 1.0, 1.2, rep(1.0, 15)), check.names = FALSE), nm)
    r <- .cd_call(d, var = nm, clinicalValidation = TRUE, showPatterns = TRUE)
    expect_true(any(grepl("^Clinical Validation:", r$patterns$asDF$pattern)), info = nm)
    expect_match(r$qualityText$content, "1 plausibility check failed: creatinine rule")
  }
})

test_that("VAL-checkdata-23/24 (C11/C16/C25/C27/C30) unit-token prose, dropout qualifiers, and singular count grammar hold", {
  # Explicit unit-token precedence and dropout qualifiers disclosed in panels
  r_cav <- .cd_call(data.frame(creatinine = c(-5, 500, rep(1.0, 20))),
                    var = "creatinine", showPatterns = TRUE, showAbout = TRUE, showCaveats = TRUE)
  expect_match(r_cav$aboutAnalysis$content, "explicit unit labels", ignore.case = TRUE)
  expect_match(r_cav$caveatsAssumptions$content, "explicit unit label", ignore.case = TRUE)
  expect_match(r_cav$caveatsAssumptions$content, "last-quarter missing rate Wilson 95% CI \\+ one-sided exact hypergeometric test")
  expect_match(r_cav$qualityText$content, "explicit column-name unit tags", ignore.case = TRUE)

  # Singular grammar when count == 1 (1 capable method; 1 plausibility check failed)
  r_1m <- .cd_call(data.frame(x = c(1, 1, 1, 1, 1, 1, 2, 2, 2, 100)), var = "x", showOutliers = TRUE)
  expect_match(r_1m$outliers$asDF$severity, "flagged by 1 of 1 capable method;", fixed = TRUE)

  r_1m_no <- .cd_call(data.frame(x = rep(1, 10)), var = "x", showOutliers = TRUE)
  expect_match(r_1m_no$noOutliers$content, "flagged by the 1 capable method \\(", fixed = FALSE)
  expect_match(r_1m_no$qualityText$content, "no value flagged by the 1 capable method \\(", fixed = FALSE)

  r_1c <- .cd_call(data.frame(Age = c(-5, rep(50, 20))), var = "Age", clinicalValidation = TRUE)
  expect_match(r_1c$qualityText$content, "1 plausibility check failed: age rule")
})

test_that("Full-audit notice fixes: strict STRONG_WARNING -> WARNING -> INFO order, singular clinical notice, and todo clearWith", {
  # 20% missing (WARNING) + n_complete=8 (STRONG_WARNING) + completion (INFO)
  r_ord <- .cd_call(data.frame(x = c(1:8, NA, NA)), var = "x")
  ntypes <- .native_notice_types(r_ord)
  pos_strong <- match("STRONG_WARNING", ntypes)
  pos_warn   <- match("WARNING", ntypes)
  pos_info   <- match("INFO", ntypes)
  expect_false(is.na(pos_strong))
  expect_gt(pos_warn, pos_strong)
  expect_gt(pos_info, pos_warn)

  # Singular vs plural clinical notice wording
  r_c1 <- .cd_call(data.frame(Age = c(-5, rep(50, 30))), var = "Age", clinicalValidation = TRUE)
  expect_match(.native_notice_text(r_c1), "1 validation check failed\\.", fixed = FALSE)
  r_c2 <- .cd_call(data.frame(Age = c(-5, 250, rep(50, 30))), var = "Age", clinicalValidation = TRUE)
  expect_match(.native_notice_text(r_c2), "2 validation checks failed\\.", fixed = FALSE)

  # analysisComplete reflects outlier-off disclosure cleanly
  r_off <- .cd_call(data.frame(x = 1:60), var = "x", showOutliers = FALSE)
  expect_match(.native_notice_text(r_off), "Overall quality: Excellent \\(Grade A\\)")
  expect_match(.native_notice_text(r_off), "Outlier screening did not run for this variable")

  # todo carries clearWith: var
  expect_true("var" %in% r_ord$todo$.__enclos_env__$private$.clearWith)
})
