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
  expect_true(any(grepl("peduzzi1996", refs)))
  expect_true(any(grepl("hyndmanfan1996", refs)))
  expect_true(any(grepl("hoaglin1986", refs)))
})

# ==============================================================================
# LIVE REGRESSION TESTS FOR INDEPENDENT REVIEW DEFECTS (IND-DQ-01, 03 .. 13)
# ==============================================================================

test_that("IND-DQ-01: visdat plot renderers preserve fill scales, 0% vs 100% colors, and gray NA cells under jamovi ggtheme", {
  skip_if_not_installed("visdat")
  ns <- asNamespace("ClinicoPath")
  capture_plot <- function(df, plot_name, render_fn) {
    opts <- get("dataqualityOptions", ns)$new(
      vars = names(df), plot_data_overview = TRUE,
      plot_missing_patterns = TRUE, plot_data_types = TRUE,
      missing_threshold_visual = 15
    )
    a <- get("dataqualityClass", ns)$new(options = opts, data = df)
    a$run()
    gg_t <- jmvcore:::getGlobalTheme(opts$theme, opts$palette)$ggtheme
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    ok <- a$.__enclos_env__$private[[render_fn]](a$results[[plot_name]], ggtheme = gg_t, theme = list())
    expect_true(isTRUE(ok))
    ggplot2::last_plot()
  }

  d_pl <- data.frame(
    x = c(1:90, rep(NA_integer_, 10L)),
    y = c(rep(c("A", "B", "C"), 25L), rep(NA_character_, 25L)),
    z = as.Date("2020-01-01") + 0:99,
    stringsAsFactors = FALSE
  )

  # plotMissingPatterns keeps Present/Missing % labels and bottom legend
  p_mi <- capture_plot(d_pl, "plotMissingPatterns", ".plotMissingPatterns")
  fs_mi <- p_mi$scales$get_scales("fill")
  expect_true(is.character(fs_mi$labels))
  expect_true(any(grepl("Present", fs_mi$labels, fixed = TRUE)))
  expect_true(any(grepl("Missing", fs_mi$labels, fixed = TRUE)))

  # 0% missing vs 100% missing render in distinct colors (grey80 vs grey20)
  p_0m <- capture_plot(data.frame(a = 1:10, b = 1:10), "plotMissingPatterns", ".plotMissingPatterns")
  p_100m <- capture_plot(data.frame(a = rep(NA_real_, 10), b = rep(NA_real_, 10)), "plotMissingPatterns", ".plotMissingPatterns")
  col_0m <- unique(ggplot2::ggplot_build(p_0m)$data[[1]]$fill)
  col_100m <- unique(ggplot2::ggplot_build(p_100m)$data[[1]]$fill)
  expect_false(identical(col_0m, col_100m))
  expect_identical(col_0m, "grey80")
  expect_identical(col_100m, "grey20")

  # plotDataOverview & plotDataTypes render NA as visible gray (not na.value = NA)
  p_ov <- capture_plot(d_pl, "plotDataOverview", ".plotDataOverview")
  b_ov <- ggplot2::ggplot_build(p_ov)
  expect_identical(b_ov$plot$scales$get_scales("fill")$na.value, "grey50")
  expect_false(any(is.na(b_ov$data[[1]]$fill)))

  p_gu <- capture_plot(d_pl, "plotDataTypes", ".plotDataTypes")
  b_gu <- ggplot2::ggplot_build(p_gu)
  expect_identical(b_gu$plot$scales$get_scales("fill")$na.value, "grey50")
  expect_false(any(is.na(b_gu$data[[1]]$fill)))
})

test_that("IND-DQ-03: NA-bearing duplicate row note substitutes actual integer count (no literal {na_dups})", {
  d <- data.frame(
    a = c(1, 1, 1, 2, 2, 3, NA, NA),
    b = c("x", "x", "y", "z", "z", "w", NA, NA),
    stringsAsFactors = FALSE
  )
  res <- dq_run(d, vars = c("a", "b"), check_duplicates = TRUE, row_level_duplicates = TRUE)
  txt <- dq_strip(res$text$content)
  expect_false(grepl("{na_dups}", txt, fixed = TRUE))
  expect_match(txt, "Duplicate rows that contain missing values (NA): 1 of 3.", fixed = TRUE)
})

test_that("IND-DQ-04: Little's MCAR refuses non-identifiable n<=p, 1 complete case, and collinear variables", {
  skip_if_not_installed("naniar")
  set.seed(123L)

  # n = 5, p = 6 (singular covariance)
  d_np <- as.data.frame(matrix(rnorm(30), nrow = 5, ncol = 6))
  d_np[1, 1] <- NA; d_np[2, 2] <- NA
  r_np <- dq_run(d_np, vars = names(d_np), check_missing = TRUE)
  expect_null(dq_parse_mcar(r_np$text$content))
  expect_match(dq_strip(r_np$text$content), "too few non-empty observations", fixed = TRUE)

  # Only 1 complete case (unidentified pairwise covariance)
  d_1cc <- data.frame(x = c(1.5, rnorm(15), rep(NA, 15)), y = c(2.5, rep(NA, 15), rnorm(15)))
  r_1cc <- dq_run(d_1cc, vars = c("x", "y"), check_missing = TRUE)
  expect_null(dq_parse_mcar(r_1cc$text$content))
  expect_match(dq_strip(r_1cc$text$content), "fewer than two co-observed rows", fixed = TRUE)

  # 2-var exact collinearity with staggered NAs (y = 2*x + 3)
  x_cl <- rnorm(40); y_cl <- 2 * x_cl + 3
  x_cl[1:10] <- NA; y_cl[11:20] <- NA
  r_cl2 <- dq_run(data.frame(x = x_cl, y = y_cl), vars = c("x", "y"), check_missing = TRUE)
  expect_null(dq_parse_mcar(r_cl2$text$content))
  expect_match(dq_strip(r_cl2$text$content), "linearly dependent", fixed = TRUE)

  # 3-var exact collinearity (w = x + z)
  z_cl <- rnorm(40); w_cl <- x_cl + z_cl; w_cl[21:25] <- NA
  r_cl3 <- dq_run(data.frame(x = x_cl, z = z_cl, w = w_cl), vars = c("x", "z", "w"), check_missing = TRUE)
  expect_null(dq_parse_mcar(r_cl3$text$content))
  expect_match(dq_strip(r_cl3$text$content), "linearly dependent", fixed = TRUE)
})

test_that("IND-DQ-05 & IND-DQ-06: Tukey finite-sample prose, >=2 small-n outlier guard, and IQR=0 clinical indicators", {
  # Binary 0/1 indicator and zero-inflated node count (IQR = 0) do not trigger >5% outlier flag
  d_bin <- data.frame(lvi = c(rep(0, 80), rep(1, 20)), nodes = c(rep(0, 76), rep(1:4, 6)))
  r_bin <- dq_run(d_bin, vars = c("lvi", "nodes"), showExplanations = TRUE)
  # IQR = 0: the rule is not applied, the cell is blank (read back as NA)
  expect_true(is.na(dq_row(r_bin, "lvi")$outliers))
  expect_false(grepl("Outliers (>5%)", dq_strip(r_bin$summary$content), fixed = TRUE))
  expect_false(grepl("Elevated Outlier Proportion", dq_strip(r_bin$recommendations$content), fixed = TRUE))
  expect_match(dq_strip(r_bin$summary$content), "Zero-IQR Numeric Variables:", fixed = TRUE)

  # Single tail observation in n=11 (9.1%) does not trigger >5% warning; >=2 outliers (16.7%) does
  r_1out <- dq_run(data.frame(x = c(1:10, 1000)), vars = "x")
  expect_identical(dq_row(r_1out, "x")$outliers, 1L)
  expect_false(grepl("Outliers (>5%)", dq_strip(r_1out$summary$content), fixed = TRUE))

  r_2out <- dq_run(data.frame(x = c(1:10, 1000, 2000)), vars = "x")
  expect_identical(dq_row(r_2out, "x")$outliers, 2L)
  expect_match(dq_strip(r_2out$summary$content), "1 numeric variable exceeds 5%", fixed = TRUE)

  # Explanations accurately state asymptotic 0.698% and cite Hoaglin, Iglewicz & Tukey (1986)
  ex <- dq_strip(r_bin$explanations$content)
  expect_false(grepl("at any sample size", ex, fixed = TRUE))
  expect_match(ex, "asymptotic", ignore.case = TRUE)
  expect_match(ex, "Hoaglin, Iglewicz & Tukey, 1986", fixed = TRUE)
})

test_that("IND-DQ-07: duplicate variable names in vars are deduplicated cleanly without asDF crash", {
  d <- data.frame(Age = 1:20, Sex = rep(c("M", "F"), 10))
  res <- dq_run(d, vars = c("Age", "Age"))
  qs <- res$qualitySummary$asDF
  expect_true(is.data.frame(qs))
  expect_identical(nrow(qs), 1L)
  expect_identical(qs$variable[1], "Age")
})

test_that("IND-DQ-08: default run discloses unchecked duplicate/missing analyses rather than unqualified all-clear", {
  base <- data.frame(age = 41:65, grade = rep(c("G1", "G2", "G3", "G1", "G2"), 5))
  res <- dq_run(rbind(base, base), vars = c("age", "grade"))
  rc <- dq_strip(res$recommendations$content)
  sm <- dq_strip(res$summary$content)
  expect_false(grepl("Your data quality appears acceptable for analysis", rc, fixed = TRUE))
  expect_match(rc, "Checks not enabled:", fixed = TRUE)
  expect_match(sm, "Checks Not Enabled:", fixed = TRUE)
})

test_that("IND-DQ-09: threshold > 50 avoids contradiction and boundary-crossing percentages never round down to threshold", {
  d_t60 <- data.frame(x = c(rep(NA_real_, 55L), seq_len(45L)), y = seq_len(100L))
  r_t60 <- dq_run(d_t60, vars = c("x", "y"), check_missing = TRUE, missing_threshold_visual = 60)
  sm_t60 <- dq_strip(r_t60$summary$content)
  expect_false(grepl("0 variables exceed 60% missing threshold", sm_t60, fixed = TRUE))
  expect_match(sm_t60, "fixed >50% critical missingness threshold", fixed = TRUE)

  d_50004 <- data.frame(x = c(rep(NA_real_, 12501L), seq_len(12499L)))
  r_50004 <- dq_run(d_50004, vars = "x", check_missing = TRUE)
  expect_match(dq_strip(r_50004$summary$content), "50.004% missing", fixed = TRUE)
  expect_match(dq_strip(r_50004$text$content), "12501/25000 (50.004%)", fixed = TRUE)

  d_1004 <- data.frame(x = c(rep(NA_real_, 251L), seq_len(2249L)))
  r_1004 <- dq_run(d_1004, vars = "x", check_missing = TRUE, missing_threshold_visual = 10)
  expect_match(dq_strip(r_1004$text$content), "251/2500 (10.04%)", fixed = TRUE)
})

test_that("IND-DQ-10: reject zero rows and give context for repeated values", {
  d_emp <- data.frame(x = numeric(0), y = character(0))
  expect_error(dq_run(d_emp, vars = c("x", "y"), plot_data_overview = TRUE), "no rows")

  d_cat <- data.frame(sex = rep(c("M", "F"), 25), stage = rep(c("I", "II", "III", "IV", "I"), 10))
  r_cat <- dq_run(d_cat, vars = c("sex", "stage"), check_duplicates = TRUE, row_level_duplicates = FALSE)
  rc <- dq_strip(r_cat$recommendations$content)
  expect_false(grepl("duplicate values Detected", rc, fixed = TRUE))
  expect_match(rc, "Value-Level Repetition Context", fixed = TRUE)
})

test_that("IND-DQ-11: copy-ready summary uses effective sample size, dynamic mice m, and accurate explanations", {
  d_95m <- data.frame(x = c(1:5, rep(NA_real_, 95L)), y = c(1:5, rep(NA_real_, 95L)))
  r_95m <- dq_run(d_95m, vars = c("x", "y"), showExplanations = TRUE,
                  plot_missing_patterns = TRUE, plot_data_types = TRUE)
  sm <- dq_strip(r_95m$summary$content)
  rc <- dq_strip(r_95m$recommendations$content)
  ex <- dq_strip(r_95m$explanations$content)

  expect_false(grepl("good for most statistical analyses", sm, fixed = TRUE))
  expect_match(sm, "complete cases: 5", fixed = TRUE)
  expect_match(sm, "very small effective sample", fixed = TRUE)
  expect_false(grepl("mice::mice(data, m=50)", rc, fixed = TRUE))
  expect_match(rc, "mice::mice(data, m=95)", fixed = TRUE)
  expect_match(ex, "readr::guess_parser()", fixed = TRUE)
  expect_match(ex, "does not prove MCAR", fixed = TRUE)
  expect_match(ex, "undefined/NA when only 1 value is observed", fixed = TRUE)

  r_n15 <- dq_run(data.frame(x = seq_len(15L), y = seq_len(15L)), vars = c("x", "y"))
  rc15 <- dq_strip(r_n15$recommendations$content)
  expect_false(grepl("target n\u226530 minimum", rc15, fixed = TRUE))
  expect_match(rc15, "Riley et al. 2020", fixed = TRUE)
})

test_that("IND-DQ-12 & IND-DQ-13: distinct <NA> vs literal 'NA' patterns and singular/plural grammar", {
  d_nalit <- data.frame(a = c(NA_character_, NA_character_, "NA", "NA", "z"), b = c(1, 1, 1, 1, 2), stringsAsFactors = FALSE)
  r_nalit <- dq_run(d_nalit, vars = c("a", "b"), check_duplicates = TRUE, row_level_duplicates = TRUE)
  txt <- dq_strip(r_nalit$text$content)
  expect_match(txt, "<NA>||1 (n=2)", fixed = TRUE)
  expect_match(txt, "\"NA\"||1 (n=2)", fixed = TRUE)

  # Singular/plural grammar for constant vars, outliers, and duplicates
  d_gr <- data.frame(
    c1 = rep(1, 35),
    c2 = rep("A", 35),
    o1 = c(seq_len(30), rep(999, 5)),
    o2 = c(seq_len(30), rep(999, 5)),
    stringsAsFactors = FALSE
  )
  sm1 <- dq_strip(dq_run(d_gr, vars = c("c1", "o1"))$summary$content)
  expect_match(sm1, "1 variable has no variation at all", fixed = TRUE)
  expect_match(sm1, "1 numeric variable exceeds 5%", fixed = TRUE)

  sm2 <- dq_strip(dq_run(d_gr, vars = c("c1", "c2", "o1", "o2"))$summary$content)
  expect_match(sm2, "2 variables have no variation at all", fixed = TRUE)
  expect_match(sm2, "2 numeric variables exceed 5%", fixed = TRUE)
  expect_false(grepl(" ha no variation", sm2, fixed = TRUE))

  d_1dup <- data.frame(a = c(1, 1, 2, 3), b = c("x", "x", "y", "z"), stringsAsFactors = FALSE)
  sm_1d <- dq_strip(dq_run(d_1dup, vars = c("a", "b"), check_duplicates = TRUE, row_level_duplicates = TRUE)$summary$content)
  expect_match(sm_1d, "1 duplicate row detected", fixed = TRUE)
})

test_that("Notices panel hides when empty on clean data and surfaces errors and critical warnings", {
  # Clean dataset: no native notices emitted
  d_ok <- data.frame(x = seq_len(35L), g = factor(rep(c("A", "B"), length.out = 35L)))
  r_ok <- dq_run(d_ok, vars = c("x", "g"))
  expect_length(.native_notices(r_ok), 0L)
  expect_identical(as.character(.native_notice_text(r_ok)), "")

  # Configured errors use a single rejection rather than a second results panel.
  expect_error(dq_run(d_ok[0, ], vars = c("x", "g")), "Dataset contains no rows")

  # Critical flags (>50% missing, constant var, n < 20): native STRONG_WARNING/WARNING notices emitted
  d_crit <- data.frame(
    hi_miss = c(rep(NA_real_, 10L), seq_len(5L)),
    cst_var = rep(42, 15L)
  )
  r_crit <- dq_run(d_crit, vars = c("hi_miss", "cst_var"))
  expect_gt(length(.native_notices(r_crit)), 0L)
  expect_true(.native_notice_has(r_crit, c("STRONG_WARNING", "WARNING"), "High missingness (>50%)"))
  expect_true(.native_notice_has(r_crit, c("STRONG_WARNING", "WARNING"), "Constant (zero-variance) variables"))
  expect_true(.native_notice_has(r_crit, c("STRONG_WARNING", "WARNING"), "Very small sample size"))
})

test_that("Effective sample size aligns across notices, summary, and recommendations under scattered missingness", {
  # n_total = 35, 6 vars each with 3 disjoint NAs (8.6% < 10% threshold) -> n_complete = 17 < 20
  set.seed(101)
  d_eff17 <- data.frame(
    v1 = c(rep(NA_real_, 3L), rnorm(32L)),
    v2 = c(rnorm(3L), rep(NA_real_, 3L), rnorm(29L)),
    v3 = c(rnorm(6L), rep(NA_real_, 3L), rnorm(26L)),
    v4 = c(rnorm(9L), rep(NA_real_, 3L), rnorm(23L)),
    v5 = c(rnorm(12L), rep(NA_real_, 3L), rnorm(20L)),
    v6 = c(rnorm(15L), rep(NA_real_, 3L), rnorm(17L))
  )
  r17 <- dq_run(d_eff17, vars = names(d_eff17), check_missing = TRUE)
  expect_gt(length(.native_notices(r17)), 0L)
  expect_match(as.character(.native_notice_text(r17)), "Very small effective sample size", fixed = TRUE)
  expect_false(grepl("Very small effective sample size", dq_strip(r17$text$content), fixed = TRUE))
  expect_false(grepl("No quality flags raised", dq_strip(r17$summary$content), fixed = TRUE))
  expect_match(dq_strip(r17$summary$content), "Quality flags raised", fixed = TRUE)
  expect_false(grepl("No Critical Issues Detected", dq_strip(r17$recommendations$content), fixed = TRUE))
  expect_match(dq_strip(r17$recommendations$content), "Very Small Effective Sample Size", fixed = TRUE)

  # n_total = 35, 4 vars each with 2-3 disjoint NAs -> n_complete = 25 (20 <= eff_n < 30)
  d_eff25 <- data.frame(
    v1 = c(rep(NA_real_, 3L), rnorm(32L)),
    v2 = c(rnorm(3L), rep(NA_real_, 3L), rnorm(29L)),
    v3 = c(rnorm(6L), rep(NA_real_, 2L), rnorm(27L)),
    v4 = c(rnorm(8L), rep(NA_real_, 2L), rnorm(25L))
  )
  r25 <- dq_run(d_eff25, vars = names(d_eff25), check_missing = TRUE)
  expect_length(.native_notices(r25), 0L)
  expect_false(grepl("No quality flags raised", dq_strip(r25$summary$content), fixed = TRUE))
  expect_match(dq_strip(r25$summary$content), "Minor quality flags raised", fixed = TRUE)
  expect_false(grepl("No Critical Issues Detected", dq_strip(r25$recommendations$content), fixed = TRUE))
  expect_match(dq_strip(r25$recommendations$content), "Small Effective Sample Size", fixed = TRUE)
})

test_that("Engine-path requiresData reloads dataset once per image render without .run() and keeps state compact", {
  skip_if_not_installed("visdat")
  ns <- asNamespace("ClinicoPath")
  set.seed(12)
  d50 <- as.data.frame(setNames(lapply(seq_len(50L), function(i) {
    x <- rnorm(100L)
    x[sample(100L, 5L)] <- NA
    x
  }), paste0("bio_", sprintf("%02d", seq_len(50L)))))

  res50 <- dq_run(d50, vars = names(d50),
                  plot_data_overview = TRUE, plot_missing_patterns = TRUE, plot_data_types = TRUE)
  for (pnm in c("plotDataOverview", "plotMissingPatterns", "plotDataTypes")) {
    expect_lt(length(serialize(res50[[pnm]]$state, NULL)), 5000L)
  }

  d_sub <- d50[, 1:4]
  res_ref <- dq_run(d_sub, vars = names(d_sub),
                    plot_data_overview = TRUE, plot_missing_patterns = TRUE, plot_data_types = TRUE)
  saved <- lapply(c("plotDataOverview", "plotMissingPatterns", "plotDataTypes"), function(pnm) {
    unserialize(serialize(res_ref[[pnm]]$state, NULL))
  })
  names(saved) <- c("plotDataOverview", "plotMissingPatterns", "plotDataTypes")

  reads <- 0L
  opts <- get("dataqualityOptions", ns)$new(
    vars = names(d_sub),
    plot_data_overview = TRUE, plot_missing_patterns = TRUE, plot_data_types = TRUE,
    missing_threshold_visual = 10
  )
  fresh <- get("dataqualityClass", ns)$new(options = opts, data = NULL)
  fresh$.setReadDatasetHeaderSource(function(vars) d_sub[0, intersect(unlist(vars), names(d_sub)), drop = FALSE])
  fresh$.setReadDatasetSource(function(vars) {
    reads <<- reads + 1L
    d_sub[, intersect(unlist(vars), names(d_sub)), drop = FALSE]
  })
  fresh$init()
  fresh$.__enclos_env__$private$.data <- NULL
  for (pnm in names(saved)) fresh$results[[pnm]]$setState(saved[[pnm]])

  for (pnm in names(saved)) {
    img <- fresh$results[[pnm]]
    rf <- img$.__enclos_env__$private$.renderFun
    before <- reads
    tmp_png <- tempfile(fileext = ".png")
    grDevices::png(tmp_png, width = 900, height = 600)
    tryCatch(fresh$.createImage(rf, img), finally = grDevices::dev.off())
    expect_identical(reads - before, 1L)
    expect_null(fresh$.__enclos_env__$private$.data)
    expect_gt(file.info(tmp_png)$size, 5000)
    unlink(tmp_png)
  }
})

test_that("ProtoBuf A -> B state restoration matches fresh B across variable and option changes", {
  skip_if_not_installed("RProtoBuf")
  local_jamovi_protobuf()
  ns <- asNamespace("ClinicoPath")
  set.seed(15)
  d_ab <- data.frame(a = c(rnorm(40L), rep(NA_real_, 10L)), b = rep(1, 50L), c = rnorm(50L))

  run_proto <- function(opts_new, prev = NULL) {
    a <- get("dataqualityClass", ns)$new(options = opts_new, data = NULL)
    a$.setReadDatasetHeaderSource(function(vars) d_ab[0, intersect(unlist(vars), names(d_ab)), drop = FALSE])
    a$.setReadDatasetSource(function(vars) d_ab[, intersect(unlist(vars), names(d_ab)), drop = FALSE])
    a$init()
    # Release the header-only frame so the run reads the selected observations.
    a$.__enclos_env__$private$.data <- NULL
    if (!is.null(prev)) {
      saved <- prev$results$asProtoBuf(
        status = RProtoBuf::P("jamovi.coms.AnalysisStatus")$ANALYSIS_COMPLETE,
        includeState = TRUE
      )
      expect_gt(length(RProtoBuf::serialize(saved, NULL)), 0L)
      changed <- c("vars", "check_missing", "check_duplicates", "row_level_duplicates",
                   "missing_threshold_visual", "plot_data_overview", "plot_missing_patterns",
                   "plot_data_types", "showRecommendations", "showExplanations")
      a$results$fromProtoBuf(saved, changed, character())
    }
    a$run()
    expect_equal(a$results$qualitySummary$asDF$n, rep(50, length(opts_new$vars)))
    a
  }

  optsA <- get("dataqualityOptions", ns)$new(
    vars = c("a", "b"), check_missing = TRUE, check_duplicates = TRUE,
    row_level_duplicates = TRUE, missing_threshold_visual = 5,
    plot_data_overview = TRUE, plot_missing_patterns = TRUE, plot_data_types = TRUE,
    showSummary = TRUE, showRecommendations = TRUE, showExplanations = TRUE
  )
  aA <- run_proto(optsA)

  optsB <- get("dataqualityOptions", ns)$new(
    vars = c("c"), check_missing = FALSE, check_duplicates = FALSE,
    row_level_duplicates = FALSE, missing_threshold_visual = 25,
    plot_data_overview = FALSE, plot_missing_patterns = FALSE, plot_data_types = FALSE,
    showSummary = TRUE, showRecommendations = FALSE, showExplanations = FALSE
  )
  aB <- run_proto(optsB, aA)
  freshB <- run_proto(optsB)

  for (nm in names(freshB$results)) {
    x1 <- aB$results[[nm]]; x2 <- freshB$results[[nm]]
    expect_identical(x1$visible, x2$visible, info = paste("visible", nm))
    if (inherits(x1, "Table")) {
      expect_identical(x1$asDF, x2$asDF, info = paste("table", nm))
    } else if (inherits(x1, "Image")) {
      expect_identical(x1$state, x2$state, info = paste("image", nm))
    } else {
      expect_identical(as.character(x1$content), as.character(x2$content), info = paste("content", nm))
    }
  }
})

test_that("Security: .sourcifyOption escapes vars, forced strings, undeclared options, and list values", {
  ns <- asNamespace("ClinicoPath")
  dq_opts <- get("dataqualityOptions", ns)
  dq_cls <- get("dataqualityClass", ns)

  # 1. Adversarial CSV column names in vars (comma, quote, backslash, newline) - parse only
  for (payload in c(
    "Age, check_missing = {stop('X'); TRUE}",
    'Age", check_missing = {stop("X"); TRUE}, showExplanations = "Sex',
    "Age\\",
    "Age\nSex"
  )) {
    an <- dq_cls$new(options = dq_opts$new(vars = payload), data = NULL)
    ex <- parse(text = an$asSource())[[1]]
    expect_identical(names(as.list(ex))[-1], c("data", "vars"))
    expect_identical(ex$vars, payload)
  }

  # Multi-variable vars renders c(...) with escaped elements and no extra arguments
  multi <- c("Age", 'Sex", check_missing = {stop("X"); TRUE}, showExplanations = "Grade')
  an_m <- dq_cls$new(options = dq_opts$new(vars = multi), data = NULL)
  ex_m <- parse(text = an_m$asSource())[[1]]
  expect_identical(names(as.list(ex_m))[-1], c("data", "vars"))
  expect_identical(as.character(as.list(ex_m$vars)[-1]), multi)

  # 2. Forced quote-breaking, backslash, and newline strings on every Bool/Number option
  for (opt_nm in c("check_duplicates", "check_missing", "row_level_duplicates",
                   "plot_data_overview", "plot_missing_patterns", "plot_data_types",
                   "missing_threshold_visual", "showSummary", "showRecommendations",
                   "showExplanations")) {
    for (inj in c(
      'TRUE", check_missing = {stop("X"); TRUE}, showExplanations = "FALSE',
      "10\\",
      "10\n20"
    )) {
      os <- dq_opts$new(vars = "Age")
      o <- os$option(opt_nm)
      o$value <- inj
      an <- dq_cls$new(options = os, data = NULL)
      ex <- parse(text = an$asSource())[[1]]
      arg_names <- names(as.list(ex))[-1]
      expect_identical(sort(arg_names), sort(c("data", "vars", opt_nm)))
      expect_identical(as.list(ex)[[opt_nm]], inj)
      expect_false(is.call(as.list(ex)[[opt_nm]]))
    }
  }

  # 3. Undeclared option name added via saved file is dropped completely
  o_unk <- dq_opts$new(vars = "Age")
  o_unk$.addOption(jmvcore:::Option$new(
    'check_missing = TRUE, check_duplicates = {stop("X"); TRUE}, showExplanations', TRUE
  ))
  ex_u <- parse(text = dq_cls$new(options = o_unk, data = NULL)$asSource())[[1]]
  expect_identical(names(as.list(ex_u))[-1], c("data", "vars"))

  # 4. List value injected on a scalar option is dropped completely
  o_lst <- dq_opts$new(vars = "Age")
  o_l <- o_lst$option("missing_threshold_visual")
  o_l$value <- setNames(list(1), 'a = 1, check_missing = {stop("X"); TRUE}, b')
  ex_l <- parse(text = dq_cls$new(options = o_lst, data = NULL)$asSource())[[1]]
  expect_identical(names(as.list(ex_l))[-1], c("data", "vars"))

  # 5. Non-scalar character vector forced on a scalar option is dropped completely
  o_vec <- dq_opts$new(vars = "Age")
  o_v <- o_vec$option("missing_threshold_visual")
  o_v$value <- c("10", '20", check_missing = {stop("X"); TRUE}, showExplanations = "30')
  ex_v <- parse(text = dq_cls$new(options = o_vec, data = NULL)$asSource())[[1]]
  expect_identical(names(as.list(ex_v))[-1], c("data", "vars"))
})

test_that("Security: backend .validatedThreshold rejects non-finite, non-numeric, and out-of-range thresholds", {
  ns <- asNamespace("ClinicoPath")
  dq_opts <- get("dataqualityOptions", ns)
  dq_cls <- get("dataqualityClass", ns)
  d_ok <- data.frame(Age = seq_len(35L))

  for (bad in list(-1, 101, NA_real_, Inf, "10", "<img src=x>")) {
    os <- dq_opts$new(vars = "Age", check_missing = TRUE)
    o <- os$option("missing_threshold_visual")
    o$value <- bad
    an <- dq_cls$new(options = os, data = d_ok)
    expect_error(an$.__enclos_env__$private$.validatedThreshold(), "between 0 and 100")
    expect_error(an$.__enclos_env__$private$.run(), "between 0 and 100")
  }
})

test_that("Welcome state (vars = NULL) shows only todo and hides all empty output headings", {
  ns <- asNamespace("ClinicoPath")
  opts0 <- get("dataqualityOptions", ns)$new(
    vars = NULL,
    showSummary = TRUE,
    showRecommendations = TRUE,
    showExplanations = TRUE,
    plot_data_overview = TRUE,
    plot_missing_patterns = TRUE,
    plot_data_types = TRUE
  )
  a0 <- get("dataqualityClass", ns)$new(options = opts0, data = NULL)
  a0$.setReadDatasetHeaderSource(function(...) data.frame())
  a0$.setReadDatasetSource(function(...) data.frame())
  a0$init()
  a0$.__enclos_env__$private$.run()

  expect_true(isTRUE(a0$results$todo$visible))
  expect_true(isTRUE(a0$results$todo$isFilled()))
  for (nm in setdiff(names(a0$results), "todo")) {
    expect_false(isTRUE(a0$results[[nm]]$visible), info = paste("expected hidden when vars=NULL:", nm))
  }
})
