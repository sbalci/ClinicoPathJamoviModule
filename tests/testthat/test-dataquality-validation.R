# Validation regression suite for ClinicoPath::dataquality
# Generated from exhaustive validation (2026-12-09).
# - Verified behaviors are live tests locking in correct results against independent oracles.
# - Confirmed open defects carry the CORRECT expectation guarded by skip("VAL-dataquality-NN open defect: ...").

library(testthat)

dq_run <- function(data, vars, ...) {
  do.call(ClinicoPath::dataquality, c(list(data = data, vars = vars), list(...)))
}

dq_strip <- function(x) {
  s <- gsub("<[^>]*>", " ", as.character(x))
  s <- gsub("&gt;", ">", s, fixed = TRUE)
  s <- gsub("&lt;", "<", s, fixed = TRUE)
  s <- gsub("&amp;", "&", s, fixed = TRUE)
  s <- gsub("&quot;", "\"", s, fixed = TRUE)
  gsub("[[:space:]]+", " ", trimws(s))
}

dq_row <- function(res, var_name) {
  df <- res$qualitySummary$asDF
  hits <- df[df$variable == var_name, , drop = FALSE]
  stopifnot(nrow(hits) == 1L)
  hits
}

dq_parse_mcar <- function(html_txt) {
  txt <- dq_strip(html_txt)
  m <- regexec(
    "chi-square = ([0-9.]+), df = (-?[0-9]+), p ([=<]) ([0-9.]+), missing patterns = ([0-9]+)\\. ([^.]+\\.)",
    txt
  )
  g <- regmatches(txt, m)[[1]]
  if (length(g) < 7L) return(NULL)
  list(
    chi2 = as.numeric(g[2]),
    df = as.integer(g[3]),
    p_op = g[4],
    p = if (g[4] == "<") 0 else as.numeric(g[5]),
    patterns = as.integer(g[6]),
    verdict = g[7]
  )
}

# ==============================================================================
# LIVE TESTS: VERIFIED CORRECT BEHAVIORS
# ==============================================================================

test_that("C01-C08: qualitySummary matches hand-computed exact arithmetic on tiny n=12 fixture", {
  # Oracle: exact rational hand calculation (blinded independent oracle)
  d1 <- data.frame(
    num_ok   = c(10, 12, 12, 14, 15, 16, 18, 20, 22, 24, 100, NA),
    cat_f    = factor(c("Low", "Low", "Med", "Med", "High", "Low", NA, "High", "Med", "Low", "Low", NA),
                      levels = c("Low", "Med", "High", "Unused")),
    const_v  = c(7, 7, 7, 7, 7, 7, 7, 7, 7, 7, NA, NA),
    all_na   = rep(NA_real_, 12),
    num_tiny = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 1000, NA, NA)
  )
  res <- dq_run(d1, vars = names(d1), check_missing = TRUE, check_duplicates = TRUE)

  r_num <- dq_row(res, "num_ok")
  expect_identical(r_num$type, "numeric")
  expect_identical(r_num$n, 12L)
  expect_identical(r_num$missing, 1L)
  expect_equal(r_num$missing_pct, 1 / 12, tolerance = 1e-10)
  expect_identical(r_num$unique, 10L)
  expect_equal(r_num$dup_pct, 1 / 11, tolerance = 1e-10)
  expect_identical(r_num$constant, "No")
  expect_identical(r_num$high_card, "No")
  expect_identical(r_num$outliers, 1L)
  expect_equal(r_num$outlier_pct, 1 / 11, tolerance = 1e-10)

  r_cat <- dq_row(res, "cat_f")
  expect_identical(r_cat$unique, 3L)
  expect_equal(r_cat$missing_pct, 1 / 6, tolerance = 1e-10)
  expect_equal(r_cat$dup_pct, 7 / 10, tolerance = 1e-10)
  expect_true(is.na(r_cat$outliers))

  r_cst <- dq_row(res, "const_v")
  expect_identical(r_cst$constant, "Yes")
  expect_identical(r_cst$unique, 1L)
  expect_true(is.na(r_cst$outliers))

  r_na <- dq_row(res, "all_na")
  expect_identical(r_na$missing, 12L)
  expect_identical(r_na$unique, 0L)
  expect_true(is.na(r_na$dup_pct))
  expect_identical(r_na$constant, "No")

  r_tiny <- dq_row(res, "num_tiny")
  expect_true(is.na(r_tiny$outliers))
})

test_that("C11, C15, C16: complete cases, case-level missing, and visualOverview match hand calculation", {
  # Oracle: exact hand arithmetic on 3-column subset (9/12 complete, median=0, mean=5/12, max=3)
  skip_if_not_installed("visdat")
  d1 <- data.frame(
    num_ok  = c(10, 12, 12, 14, 15, 16, 18, 20, 22, 24, 100, NA),
    cat_f   = factor(c("Low", "Low", "Med", "Med", "High", "Low", NA, "High", "Med", "Low", "Low", NA)),
    const_v = c(7, 7, 7, 7, 7, 7, 7, 7, 7, 7, NA, NA)
  )
  res <- dq_run(d1, vars = names(d1), check_missing = TRUE, plot_data_overview = TRUE)
  txt <- dq_strip(res$text$content)
  expect_match(txt, "Complete cases: 9/12 (75%)", fixed = TRUE)
  expect_match(txt, "Case-level missing: median 0.0, mean 0.4, max 3 (of 3 vars)", fixed = TRUE)

  vo <- res$visualOverview$asDF
  rn <- gsub('^"|"$', "", rownames(vo))
  expect_identical(vo$count[rn == "variables"], 3L)
  expect_identical(vo$count[rn == "observations"], 12L)
  expect_identical(vo$count[rn == "missing_vars"], 3L)
  expect_identical(vo$count[rn == "complete_vars"], 0L)
})

test_that("C12: Little's MCAR test matches closed-form monotone formula (Little 1988 MLE sigma)", {
  # Oracle: exact rational closed form d2 = 1210/141 = 8.58156028, df = 1, p = 0.00339584 (Anderson 1957 / Little 1988)
  skip_if_not_installed("naniar")
  d3 <- data.frame(
    x = c(1, 2, 3, 4, 5, 10, 12, 14, 16, 18),
    y = c(2, 5, 4, 9, 10, NA, NA, NA, NA, NA)
  )
  res <- dq_run(d3, vars = c("x", "y"), check_missing = TRUE)
  mc <- dq_parse_mcar(res$text$content)
  expect_false(is.null(mc))
  expect_equal(mc$chi2, round(1210 / 141, 2), tolerance = 1e-8)
  expect_identical(mc$df, 1L)
  expect_equal(mc$p, round(stats::pchisq(1210 / 141, 1, lower.tail = FALSE), 4), tolerance = 1e-8)
  expect_identical(mc$patterns, 2L)
  expect_match(mc$verdict, "evidence against the MCAR assumption", fixed = TRUE)
})

test_that("C12: Little's MCAR matches independent base-R EM oracle on datasets::airquality", {
  # Oracle: independent base-R EM Little (1988) on datasets::airquality[, 1:4] -> d2 = 14.94, df = 8, p = 0.0603
  skip_if_not_installed("naniar")
  aq <- datasets::airquality[, 1:4]
  res <- dq_run(aq, vars = names(aq), check_missing = TRUE)
  mc <- dq_parse_mcar(res$text$content)
  expect_equal(mc$chi2, 14.94, tolerance = 1e-2)
  expect_identical(mc$df, 8L)
  expect_equal(mc$p, 0.0603, tolerance = 1e-3)
  expect_identical(mc$patterns, 4L)
})

test_that("C13-C14: row-level and value-level duplicate counts match exact hand counts on n=8 fixture", {
  # Oracle: exact hand counts (row dup = 3/8 = 37.5%; value dups a=3 (50%), b=2 (33.3%), sum=5)
  d2 <- data.frame(
    a = c(1, 1, 1, 2, 2, 3, NA, NA),
    b = c("x", "x", "y", "z", "z", "w", NA, NA),
    stringsAsFactors = FALSE
  )
  r_row <- dq_run(d2, vars = c("a", "b"), check_duplicates = TRUE, row_level_duplicates = TRUE)
  r_val <- dq_run(d2, vars = c("a", "b"), check_duplicates = TRUE, row_level_duplicates = FALSE)
  expect_match(dq_strip(r_row$text$content), "Duplicate rows: 3 (37.5%)", fixed = TRUE)
  expect_match(dq_strip(r_row$summary$content), "3 duplicate rows detected", fixed = TRUE)
  expect_match(dq_strip(r_val$text$content), "a: Unique: 3, Duplicates: 3 (50% of non-missing)", fixed = TRUE)
  expect_match(dq_strip(r_val$text$content), "b: Unique: 4, Duplicates: 2 (33.3% of non-missing)", fixed = TRUE)
  expect_match(dq_strip(r_val$summary$content), "5 duplicate values detected", fixed = TRUE)
})

test_that("C02-C12: metamorphic invariants hold under row permutation, affine scaling, 2n duplication, and vars reordering", {
  # Oracle: mathematical invariance properties (permutation, affine invariance, 2x MLE chi2 scaling under 2n)
  skip_if_not_installed("naniar")
  set.seed(20260101)
  d <- data.frame(
    x = c(rnorm(30, 50, 10), rep(NA, 6)),
    y = c(rnorm(32, 20, 4), rep(NA, 4)),
    g = factor(rep(c("High", "Low", "Mid"), 12), levels = c("High", "Low", "Mid"))
  )
  r0 <- dq_run(d, vars = c("x", "y", "g"), check_missing = TRUE, check_duplicates = TRUE, row_level_duplicates = TRUE)
  r_perm <- dq_run(d[sample(nrow(d)), ], vars = c("x", "y", "g"), check_missing = TRUE, check_duplicates = TRUE, row_level_duplicates = TRUE)
  expect_identical(r0$qualitySummary$asDF, r_perm$qualitySummary$asDF)
  expect_equal(dq_parse_mcar(r_perm$text$content)$chi2, dq_parse_mcar(r0$text$content)$chi2)

  d_sc <- d; d_sc$x <- 1000 * d_sc$x + 50; d_sc$y <- 0.01 * d_sc$y - 7
  r_sc <- dq_run(d_sc, vars = c("x", "y", "g"), check_missing = TRUE)
  expect_identical(r0$qualitySummary$asDF, r_sc$qualitySummary$asDF)
  expect_equal(dq_parse_mcar(r_sc$text$content)$chi2, dq_parse_mcar(r0$text$content)$chi2, tolerance = 1e-2)

  r_2n <- dq_run(rbind(d, d), vars = c("x", "y", "g"), check_missing = TRUE)
  expect_identical(r_2n$qualitySummary$asDF$n, 2L * r0$qualitySummary$asDF$n)
  expect_equal(r_2n$qualitySummary$asDF$missing_pct, r0$qualitySummary$asDF$missing_pct, tolerance = 1e-12)
  expect_identical(dq_parse_mcar(r_2n$text$content)$df, dq_parse_mcar(r0$text$content)$df)
  raw_d2 <- naniar::mcar_test(d[, c("x", "y")])$statistic
  expect_equal(dq_parse_mcar(r_2n$text$content)$chi2, round(2 * raw_d2, 2), tolerance = 1e-2)
})

test_that("C03, C08: jamovi integer-as-nominal factors, NaN, Inf refusal, and n_nonmiss=10/11 boundary work cleanly", {
  # Oracle: jamovi factor-with-values contract, base R is.na(NaN), jmvcore OptionVariables Inf guard
  f_nom <- factor(c(10L, 20L, 20L, 30L, NA, 10L))
  attr(f_nom, "values") <- as.integer(levels(f_nom))
  r_nom <- dq_run(data.frame(site = f_nom, nan_v = c(1, 2, 3, 4, 5, NaN)), vars = c("site", "nan_v"))
  expect_identical(dq_row(r_nom, "site")$missing, 1L)
  expect_identical(dq_row(r_nom, "site")$unique, 3L)
  expect_true(is.na(dq_row(r_nom, "site")$outliers))
  expect_identical(dq_row(r_nom, "nan_v")$missing, 1L)

  expect_error(dq_run(data.frame(x = c(1:11, Inf)), vars = "x"), "infinite")

  r10 <- dq_run(data.frame(x = c(1:9, 1000, rep(NA, 5))), vars = "x")
  r11 <- dq_run(data.frame(x = c(1:10, 1000, rep(NA, 4))), vars = "x")
  expect_true(is.na(dq_row(r10, "x")$outliers))
  expect_identical(dq_row(r11, "x")$outliers, 1L)
  expect_equal(dq_row(r11, "x")$outlier_pct, 1 / 11, tolerance = 1e-10)
})

test_that("C03-C15: bundled histopathology matches independent base-R counts", {
  # Oracle: independent base-R computation on ClinicoPath::histopathology
  hp <- as.data.frame(ClinicoPath::histopathology)
  res <- dq_run(hp, vars = c("Age", "Sex", "Grade", "OverallTime", "LVI"), check_missing = TRUE)
  expect_identical(dq_row(res, "Age")$missing, sum(is.na(hp$Age)))
  expect_identical(dq_row(res, "Age")$unique, length(unique(stats::na.omit(hp$Age))))
  expect_match(dq_strip(res$text$content),
               sprintf("Complete cases: %d/%d", sum(stats::complete.cases(hp[, c("Age", "Sex", "Grade", "OverallTime", "LVI")])), nrow(hp)),
               fixed = TRUE)
})

test_that("C21-C23: all three visdat plots render valid PNGs and plotDataTypes enforces 200,000-cell guard", {
  # Oracle: visdat layer counts and >200,000 cell skip guard in R/dataquality.b.R:659
  skip_if_not_installed("visdat")
  d_pl <- datasets::airquality[1:30, 1:4]
  res <- dq_run(d_pl, vars = names(d_pl),
                plot_data_overview = TRUE, plot_missing_patterns = TRUE, plot_data_types = TRUE,
                missing_threshold_visual = 17.5)
  for (nm in c("plotDataOverview", "plotMissingPatterns", "plotDataTypes")) {
    tf <- tempfile(fileext = ".png")
    res[[nm]]$saveAs(tf)
    expect_gt(file.info(tf)$size, 1000)
    unlink(tf)
  }

  r_200k  <- dq_run(data.frame(a = seq_len(100000L), b = seq_len(100000L)), vars = c("a", "b"),
                    plot_data_types = TRUE, showSummary = FALSE, showRecommendations = FALSE)
  r_200k1 <- dq_run(data.frame(a = seq_len(100001L), b = seq_len(100001L)), vars = c("a", "b"),
                    plot_data_types = TRUE, showSummary = FALSE, showRecommendations = FALSE)
  expect_null(r_200k$plotDataTypes$state$skip_message)
  expect_match(r_200k1$plotDataTypes$state$skip_message, "200,000 cells", fixed = TRUE)
})

# ==============================================================================
# LIVE REGRESSION TESTS FOR REPAIRED DEFECTS (VAL-dataquality-01 .. 17)
# ==============================================================================

test_that("C12: Little's MCAR refuses df=0 co-missing or zero-complete-case data rather than reporting p=0.0000", {
  # Oracle: Little (1988) chi-square test is undefined when df = sum(kj) - p <= 0 (VAL-dataquality-01)
  skip_if_not_installed("naniar")
  set.seed(12)
  d_comiss <- data.frame(x = c(rnorm(30), rep(NA, 10)), y = c(rnorm(30), rep(NA, 10)))
  res1 <- dq_run(d_comiss, vars = c("x", "y"), check_missing = TRUE)
  expect_null(dq_parse_mcar(res1$text$content))
  expect_match(dq_strip(res1$text$content), "zero degrees of freedom", fixed = TRUE)

  d_nocc <- data.frame(x = c(rnorm(25), rep(NA, 25)), y = c(rep(NA, 25), rnorm(25)))
  res2 <- dq_run(d_nocc, vars = c("x", "y"), check_missing = TRUE)
  expect_null(dq_parse_mcar(res2$text$content))
  expect_match(dq_strip(res2$text$content), "zero degrees of freedom", fixed = TRUE)
})

test_that("C12: Little's MCAR ignores all-NA and constant-with-NA numeric columns rather than corrupting df and p", {
  # Oracle: Little (1988) on observed non-constant numeric variables (x, y) gives df = 2 (VAL-dataquality-02)
  skip_if_not_installed("naniar")
  set.seed(42)
  x <- rnorm(100); y <- rnorm(100); x[1:15] <- NA; y[16:30] <- NA
  base_mc <- dq_parse_mcar(dq_run(data.frame(x = x, y = y), vars = c("x", "y"), check_missing = TRUE)$text$content)

  mc_1na <- dq_parse_mcar(dq_run(data.frame(x = x, y = y, z = rep(NA_real_, 100)), vars = c("x", "y", "z"), check_missing = TRUE)$text$content)
  expect_identical(mc_1na$df, base_mc$df)
  expect_equal(mc_1na$p, base_mc$p, tolerance = 1e-3)

  mc_2na <- dq_parse_mcar(dq_run(data.frame(x = x, y = y, z = rep(NA_real_, 100), w = rep(NA_real_, 100)), vars = c("x", "y", "z", "w"), check_missing = TRUE)$text$content)
  expect_identical(mc_2na$df, base_mc$df)
  expect_equal(mc_2na$p, base_mc$p, tolerance = 1e-3)

  mc_cna <- dq_parse_mcar(dq_run(data.frame(x = x, y = y, c = c(rep(37, 85), rep(NA, 15))), vars = c("x", "y", "c"), check_missing = TRUE)$text$content)
  expect_identical(mc_cna$df, base_mc$df)
  expect_equal(mc_cna$p, base_mc$p, tolerance = 1e-3)
})

test_that("C03: factor with explicit NA level (addNA) counts genuine missing values as missing", {
  # Oracle: exact hand count on c('A','B',NA,'A','B',NA) -> missing = 2, unique = 2 (VAL-dataquality-03)
  d <- data.frame(f = addNA(factor(c("A", "B", NA, "A", "B", NA))))
  res <- dq_run(d, vars = "f", check_missing = TRUE)
  expect_identical(dq_row(res, "f")$missing, 2L)
  expect_identical(dq_row(res, "f")$unique, 2L)
})

test_that("C18: Plain-Language Summary selects highest-missingness variable using unrounded proportions", {
  # Oracle: exact counts 1251/2500 (50.04%) > 1249/2500 (49.96%) (VAL-dataquality-04)
  d <- data.frame(
    B_below50 = c(rep(NA_real_, 1249L), seq_len(1251L)),
    A_above50 = c(rep(NA_real_, 1251L), seq_len(1249L))
  )
  res <- dq_run(d, vars = c("B_below50", "A_above50"), check_missing = TRUE)
  expect_match(dq_strip(res$summary$content), "highest: A_above50", fixed = TRUE)
})

test_that("C13: row_level_duplicates handles columns named 'sep' and 'collapse' without crashing", {
  # Oracle: base R unique.data.frame -> 1 duplicate row of 4 (VAL-dataquality-05)
  d_sep <- data.frame(sep = c("a", "a", "b", "c"), val = c(1, 1, 2, 3), stringsAsFactors = FALSE)
  r_sep <- dq_run(d_sep, vars = c("sep", "val"), check_duplicates = TRUE, row_level_duplicates = TRUE)
  expect_match(dq_strip(r_sep$text$content), "Duplicate rows: 1", fixed = TRUE)

  d_col <- data.frame(collapse = c("x", "x", "y", "z"), val = c(1, 1, 2, 3), stringsAsFactors = FALSE)
  r_col <- dq_run(d_col, vars = c("collapse", "val"), check_duplicates = TRUE, row_level_duplicates = TRUE)
  expect_match(dq_strip(r_col$text$content), "Duplicate rows: 1", fixed = TRUE)
})

test_that("C07: high-cardinality flag respects stated categorical/text-only rule and does not flag Date variables", {
  # Oracle: stated rule in R/dataquality.b.R:624 and :1430 on ClinicoPath::dataquality_test$diagnosis_date (VAL-dataquality-06)
  dqt <- as.data.frame(ClinicoPath::dataquality_test)
  res <- dq_run(dqt, vars = c("patient_id", "diagnosis_date"))
  expect_identical(dq_row(res, "patient_id")$high_card, "Yes")
  expect_identical(dq_row(res, "diagnosis_date")$high_card, "No")
})

test_that("C18-C19: Summary and Recommendations do not emit all-clear verdicts when severe outliers and high cardinality are flagged", {
  # Oracle: cross-output consistency with qualitySummary flags and Explanations >5% outlier threshold (VAL-dataquality-07)
  d <- data.frame(
    marker_999 = c(rep(10, 40), rep(11, 40), rep(999, 20)),
    free_id    = sprintf("PAT-%04d", seq_len(100)),
    stringsAsFactors = FALSE
  )
  res <- dq_run(d, vars = c("marker_999", "free_id"))
  expect_false(grepl("No quality flags raised", dq_strip(res$summary$content), fixed = TRUE))
  expect_false(grepl("No Critical Issues Detected", dq_strip(res$recommendations$content), fixed = TRUE))
})

test_that("C18: Summary Key Findings explains missingness flag when check_missing=FALSE triggers 'Minor quality flags raised'", {
  # Oracle: cross-panel narrative consistency within Plain-Language Summary (VAL-dataquality-08)
  d <- data.frame(x = c(seq_len(30), rep(NA, 10)), y = rep(c("A", "B"), 20))
  res <- dq_run(d, vars = c("x", "y"), check_missing = FALSE)
  sm <- dq_strip(res$summary$content)
  expect_false(grepl("Minor quality flags raised", sm, fixed = TRUE) && !grepl("Missing Data:", sm, fixed = TRUE))
})

test_that("C14: single-variable row_level_duplicates with NAs matches row-duplicate semantics", {
  # Oracle: base R unique.data.frame on single column c(1,1,1,2,2,3,NA,NA) -> 4 duplicate rows (VAL-dataquality-09)
  d <- data.frame(a = c(1, 1, 1, 2, 2, 3, NA, NA))
  res <- dq_run(d, vars = "a", check_duplicates = TRUE, row_level_duplicates = TRUE)
  txt <- dq_strip(res$text$content)
  obs <- as.integer(sub(".*Duplicate rows: ([0-9]+).*", "\\1", txt))
  expect_identical(obs, nrow(d) - nrow(unique(d)))
})

test_that("C08, C11: exact floating-point Tukey fence and missing-threshold boundaries do not falsely trigger", {
  # Oracle: exact rational arithmetic 0.7 + 1.5*(0.7 - 0.1) = 1.6 (on fence) and 323/1000 = 32.3% (VAL-dataquality-10)
  d_f <- data.frame(x = c(0.05, 0.08, 0.1, 0.1, 0.2, 0.2, 0.3, 0.7, 0.7, 0.8, 1.6))
  expect_identical(dq_row(dq_run(d_f, vars = "x"), "x")$outliers, 0L)

  d_t <- data.frame(x = c(rep(NA_real_, 323L), seq_len(677L)))
  r_t <- dq_run(d_t, vars = "x", check_missing = TRUE, missing_threshold_visual = 32.3)
  expect_false(grepl("Variables exceeding 32.3% missing:", dq_strip(r_t$text$content), fixed = TRUE))
})

test_that("C17: plot_data_types Type Detection Results accounts for Date and logical columns", {
  # Oracle: exact column count = 27 on ClinicoPath::dataquality_test (VAL-dataquality-11)
  skip_if_not_installed("visdat")
  dqt <- as.data.frame(ClinicoPath::dataquality_test)
  res <- dq_run(dqt, vars = names(dqt), plot_data_types = TRUE)
  txt <- dq_strip(res$text$content)
  m <- regexec(
    "Character variables: ([0-9]+).*Numeric variables: ([0-9]+).*Factor variables: ([0-9]+).*Date/Time variables: ([0-9]+).*Logical variables: ([0-9]+)",
    txt
  )
  g <- regmatches(txt, m)[[1]]
  expect_identical(sum(as.integer(g[2:6])), ncol(dqt))
})

test_that("C19: small-sample recommendations do not prescribe predictor counts from total N/10 (conflating N with EPV)", {
  # Oracle: Riley et al. (2020) BMJ 368:m441 and module's own EPV rule (VAL-dataquality-12)
  res <- dq_run(data.frame(x = seq_len(25L), y = seq_len(25L)), vars = c("x", "y"))
  expect_false(grepl("Restrict to \u22642 predictor variables", dq_strip(res$recommendations$content), fixed = TRUE))
  expect_match(dq_strip(res$recommendations$content), "Riley et al. 2020", fixed = TRUE)
})

test_that("C12: Little's MCAR handles a numeric column named 'miss_pattern'", {
  # Oracle: column renaming before calling naniar::mcar_test preserves valid MCAR statistic (VAL-dataquality-13)
  skip_if_not_installed("naniar")
  set.seed(11)
  d <- data.frame(miss_pattern = c(rnorm(25), rep(NA, 5)), y = c(rnorm(27), rep(NA, 3)))
  res <- dq_run(d, vars = c("miss_pattern", "y"), check_missing = TRUE)
  expect_false(is.null(dq_parse_mcar(res$text$content)))
})

test_that("C20, C27: Explanations match table labels, MCAR inequality, high-card denominator, and visdat JOSS 2017 citation", {
  # Oracle: code in R/dataquality.b.R and Tierney (2017) JOSS 2(16):355 doi:10.21105/joss.00355 (VAL-dataquality-14)
  d <- data.frame(x = seq_len(35L), y = letters[seq_len(35L) %% 5 + 1])
  res <- dq_run(d, vars = c("x", "y"), plot_data_overview = TRUE, showExplanations = TRUE)
  ex <- dq_strip(res$explanations$content)
  expect_false(grepl("High card column reads FALSE", ex, fixed = TRUE))
  expect_false(grepl("p \u2264 0.05", ex, fixed = TRUE))
  expect_false(grepl(">50% of observations", ex, fixed = TRUE))
  expect_false(grepl("R Journal (2019)", ex, fixed = TRUE))
  expect_match(ex, "10.21105/joss.00355", fixed = TRUE)
})

test_that("C12, C14: MCAR formats tiny p as '< 0.0001' and all-NA duplicate % is not printed as '0% of non-missing'", {
  # Oracle: statistical p-value formatting convention and undefined 0/0 ratio (VAL-dataquality-15)
  skip_if_not_installed("naniar")
  set.seed(99)
  x <- rnorm(200); y <- rnorm(200); y[x > 0.5] <- NA
  r_mar <- dq_run(data.frame(x = x, y = y), vars = c("x", "y"), check_missing = TRUE)
  expect_false(grepl("p = 0.0000", dq_strip(r_mar$text$content), fixed = TRUE))
  expect_match(dq_strip(r_mar$text$content), "p < 0.0001", fixed = TRUE)

  r_na <- dq_run(data.frame(x = rep(NA_real_, 30L)), vars = "x", check_duplicates = TRUE)
  expect_false(grepl("0% of non-missing", dq_strip(r_na$text$content), fixed = TRUE))
  expect_match(dq_strip(r_na$text$content), "N/A", fixed = TRUE)
})

test_that("C25: single-variable default call does not display an empty visible Data Quality Summary block", {
  # Oracle: jamovi visibility contract (.r.yaml visible: matches populated branches) (VAL-dataquality-16)
  res <- dq_run(data.frame(x = seq_len(50L)), vars = "x")
  expect_true(nzchar(as.character(res$text$content)) || isFALSE(res$text$visible))
})

test_that("C27: refs metadata cites primary statistical references Little (1988) and Tukey (1977)", {
  # Oracle: Little (1988) JASA 83(404):1198-1202 and Tukey (1977) Exploratory Data Analysis (VAL-dataquality-17)
  res <- dq_run(data.frame(x = seq_len(35L)), vars = "x")
  refs <- tolower(unlist(res$.__enclos_env__$private$.refs))
  expect_true(any(grepl("little", refs)))
  expect_true(any(grepl("tukey", refs)))
  expect_true(any(grepl("riley2020", refs)))
  expect_true(any(grepl("white2011", refs)))
})
