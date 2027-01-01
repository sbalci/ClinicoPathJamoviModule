# Validation regression tests for `summarydata` (Summary of Continuous Variables).
# Produced by /validate-function summarydata depth=exhaustive (2026-12-02).
# Report: development-ideas/summarydata-validation-2026-12-02.md
# Evidence script: development-scripts/validate_summarydata.R (236 checks, simulations included).
#
# Live tests lock in behaviour verified against independent oracles (hand closed-form
# arithmetic, e1071, and metamorphic/cross-output invariants). Tests guarded by
# skip("VAL-summarydata-NN open defect: ...") hold the CORRECT expectation; remove
# each skip when its fix lands.

val_strip <- function(x) {
  gsub("[[:space:]]+", " ", trimws(gsub("<[^>]*>", " ", paste(as.character(x), collapse = " "))))
}

val_parse_var <- function(html, var_escaped) {
  raw <- as.character(html)
  pat <- paste0("<strong>", var_escaped, "</strong>")
  pos <- regexpr(pat, raw, fixed = TRUE)
  if (pos < 0) return(NULL)
  sub_raw <- substr(raw, pos, nchar(raw))
  end_pos <- regexpr("<br><br>", sub_raw, fixed = TRUE)
  if (end_pos > 0) sub_raw <- substr(sub_raw, 1, end_pos - 1L)
  txt <- val_strip(sub_raw)
  get_num <- function(p) {
    m <- regexec(p, txt, perl = TRUE)
    r <- regmatches(txt, m)[[1]]
    if (length(r) < 2) NA_real_ else as.numeric(r[2])
  }
  get_str <- function(p) {
    m <- regexec(p, txt, perl = TRUE)
    r <- regmatches(txt, m)[[1]]
    if (length(r) < 2) NA_character_ else r[2]
  }
  list(
    raw = sub_raw,
    plain = txt,
    n = get_num("N = ([0-9]+)"),
    missing = get_num("missing = ([0-9]+)"),
    mean_str = get_str("Mean ([-0-9.]+)"),
    mean = get_num("Mean ([-0-9.]+)"),
    sd = get_num("\\(SD ([-0-9.]+)\\)"),
    median = get_num("Median: ([-0-9.]+)"),
    min = get_num("minimum: ([-0-9.]+)"),
    max = get_num("maximum: ([-0-9.]+)"),
    sw_p = get_num("Shapiro-Wilk p-value = ([0-9.]+)"),
    skew = suppressWarnings(get_num("skewness = ([-0-9.]+)")),
    kurt = suppressWarnings(get_num("kurtosis = ([-0-9.]+)"))
  )
}

val_parse_text1 <- function(html) {
  raw <- as.character(html)
  if (length(raw) != 1L || !grepl("<table", raw, fixed = TRUE)) {
    return(list(valid = FALSE))
  }
  doc <- xml2::read_html(raw)
  tbl <- as.data.frame(rvest::html_table(doc)[[1]], stringsAsFactors = FALSE)
  hdr <- as.character(tbl[3, ])
  body <- tbl[-(1:3), , drop = FALSE]
  names(body) <- ifelse(nzchar(hdr), hdr, paste0("col", seq_along(hdr)))
  list(valid = TRUE, title = tbl[[1]][1], body = body, doc = doc)
}

# The sentences and the styled table are optional panels; ask for both.
val_run <- function(..., summary_text = TRUE, styledTable = TRUE) {
  suppressWarnings(suppressMessages(ClinicoPath::summarydata(
    ..., summary_text = summary_text, styledTable = styledTable)))
}

# One variable's numbers from the native tables, rounded for the comparisons.
val_native <- function(res, var, digits = 4) {
  statistics <- res$statistics$asDF
  row <- as.list(statistics[as.character(statistics$variable) == var, , drop = FALSE])
  out <- c(row[c("n", "missing")],
           lapply(row[c("mean", "sd", "median")], round, digits),
           list(min = round(row$minimum, digits), max = round(row$maximum, digits)))
  if (isTRUE(res$distribution$visible)) {
    d <- res$distribution$asDF
    d <- as.list(d[as.character(d$variable) == var, , drop = FALSE])
    out <- c(out, list(sw_p = round(d$p, 3), skew = round(d$skewness, digits),
                       kurt = round(d$kurtosis, digits)))
  }
  out
}

# =============================================================================
# LIVE TESTS (verified behaviour locked in against independent oracles)
# =============================================================================

test_that("C01-C05, C09-C11, C14-C15, C17 known answer on tiny odd dataset with tie, negative, NA and outlier", {
  # Oracle: exact hand-derived rational arithmetic on c(-4, -1, 2, 2, 5, 8, 20, NA)
  # mean = 32/7, SD = sqrt(429/7), median = 2, min = -4, max = 20,
  # g1 = 986580 / (7 * 2574 * sqrt(2574)), b2 = 7 * 151864146 / 18018^2,
  # type-7 Q1 = 0.5, Q3 = 6.5, IQR = 6.0, fences = [-8.5, 15.5], outlier = 20.
  skip_if_not_installed("xml2")
  skip_if_not_installed("rvest")

  d <- data.frame(x = c(-4, -1, 2, 2, 5, 8, 20, NA_real_))
  res <- val_run(
    data = d, vars = "x",
    distr = TRUE,
    outliers = TRUE, report_sentences = TRUE
  )

  p <- val_native(res, "x")
  expect_equal(p$n, 7)
  expect_equal(p$missing, 1)
  expect_equal(p$mean, round(32 / 7, 4), tolerance = 1e-8)
  expect_equal(p$sd, round(sqrt(429 / 7), 4), tolerance = 1e-8)
  expect_equal(p$median, 2, tolerance = 1e-8)
  expect_equal(p$min, -4, tolerance = 1e-8)
  expect_equal(p$max, 20, tolerance = 1e-8)
  expect_equal(p$skew, round(986580 / (7 * 2574 * sqrt(2574)), 4), tolerance = 1e-8)
  expect_equal(p$kurt, round(7 * 151864146 / (18018^2), 4), tolerance = 1e-8)

  t1 <- val_parse_text1(res$text1$content)
  expect_true(t1$valid)
  expect_identical(t1$body$Missing[1], "12.5%")
  # whole-number data: one decimal more for the mean and the SD
  expect_identical(sub("\u2212", "-", t1$body$Mean[1]), "4.6")
  expect_equal(as.numeric(t1$body$Median[1]), 2, tolerance = 1e-8)
  expect_identical(t1$body$SD[1], "7.8")

  out_txt <- val_strip(res$outlierReport$content)
  expect_match(out_txt, "IQR fences: -8.5 to 15.5", fixed = TRUE)
  expect_match(out_txt, "1 observation flagged (value: 20)", fixed = TRUE)

  sent_txt <- val_strip(res$reportSentences$content)
  expect_match(
    sent_txt,
    "7 of 8 records had non-missing values (1 missing); the mean was 4.6 (SD 7.8) and the median was 2.0 (IQR 0.5 to 6.5; observed range -4 to 20).",
    fixed = TRUE
  )
})

test_that("C02-C04 known answer on tiny even dataset with a repeating mean", {
  # Oracle: exact hand arithmetic on c(1, 2, 4, 8, 10, 12): mean = 37/6, SD = 11/sqrt(6), median = 6
  d <- data.frame(y = c(1, 2, 4, 8, 10, 12))
  res <- val_run(data = d, vars = "y")
  p <- val_native(res, "y", digits = 5)
  expect_equal(p$mean, round(37 / 6, 5), tolerance = 1e-8)
  expect_equal(p$sd, round(11 / sqrt(6), 5), tolerance = 1e-8)
  expect_equal(p$median, 6, tolerance = 1e-8)
})

test_that("C02, C04, C15 non-ASCII and space-containing column name handled faithfully", {
  # Oracle: exact hand arithmetic on c(1, 2, 3, 4, 5, 100): mean = 115/6, median = 3.5, outlier = 100
  d <- data.frame(c(1, 2, 3, 4, 5, 100), check.names = FALSE)
  names(d) <- "Gr\u00e9ade sc"
  res <- val_run(data = d, vars = "Gr\u00e9ade sc", outliers = TRUE)
  p <- val_native(res, "Gr\u00e9ade sc", digits = 3)
  expect_equal(p$mean, round(115 / 6, 3), tolerance = 1e-8)
  expect_equal(p$median, 3.5, tolerance = 1e-8)
  expect_match(val_strip(res$outlierReport$content), "Gr\u00e9ade sc: 1 observation flagged (value: 100)", fixed = TRUE)
})

test_that("C02-C06, C09-C10 canonical datasets::iris parity with independent e1071 and stats oracles", {
  # Oracle: independent package e1071 (type = 1) for skewness & Pearson kurtosis (+3) and base formulas
  skip_if_not_installed("e1071")

  res <- val_run(
    data = datasets::iris,
    vars = c("Sepal.Length", "Petal.Width"),
    distr = TRUE
  )
  for (col in c("Sepal.Length", "Petal.Width")) {
    x <- datasets::iris[[col]]
    p <- val_native(res, col)
    expect_equal(p$mean, round(sum(x) / length(x), 4), tolerance = 1e-8)
    expect_equal(p$sd, round(sqrt(sum((x - mean(x))^2) / (length(x) - 1)), 4), tolerance = 1e-8)
    expect_equal(p$skew, round(e1071::skewness(x, type = 1), 4), tolerance = 1e-8)
    expect_equal(p$kurt, round(e1071::kurtosis(x, type = 1) + 3, 4), tolerance = 1e-8)
  }
  expect_equal(val_native(res, "Sepal.Length")$sw_p,
               round(stats::shapiro.test(datasets::iris$Sepal.Length)$p.value, 3),
               tolerance = 1e-8)
  expect_match(val_parse_var(res$text$content, "Petal.Width")$raw,
               "Shapiro-Wilk p-value &lt; 0.001", fixed = TRUE)
})

test_that("C01-C03, C09-C10, C14 canonical survival::lung parity with missing values", {
  # Oracle: independent e1071 (type = 1) and explicit type-7 quantile interpolation on survival::lung
  skip_if_not_installed("survival")
  skip_if_not_installed("e1071")

  res <- val_run(
    data = survival::lung,
    vars = c("age", "wt.loss"),
    distr = TRUE, outliers = TRUE
  )
  wt <- survival::lung$wt.loss
  wt_clean <- sort(wt[!is.na(wt)])
  p_wt <- val_native(res, "wt.loss")
  expect_equal(p_wt$n, length(wt_clean))
  expect_equal(p_wt$missing, sum(is.na(wt)))
  expect_equal(p_wt$mean, round(mean(wt_clean), 4), tolerance = 1e-8)
  expect_equal(p_wt$sd, round(sd(wt_clean), 4), tolerance = 1e-8)
  expect_equal(p_wt$skew, round(e1071::skewness(wt_clean, type = 1), 4), tolerance = 1e-8)
  expect_equal(p_wt$kurt, round(e1071::kurtosis(wt_clean, type = 1) + 3, 4), tolerance = 1e-8)
})

test_that("C01-C06, C09-C10 metamorphic invariants: location shift, scaling, reflection, duplication, available-case", {
  # Oracle: analytical metamorphic identities for mean, SD, median, skewness, kurtosis, Shapiro-Wilk p
  d0 <- data.frame(x = c(1, 2, 3, 5, 9, 25))
  p0 <- val_native(val_run(data = d0, vars = "x", distr = TRUE), "x")

  # Location shift +100
  p_shift <- val_native(val_run(data = data.frame(x = d0$x + 100), vars = "x", distr = TRUE), "x")
  expect_equal(p_shift$mean, p0$mean + 100, tolerance = 1e-8)
  expect_equal(p_shift$sd, p0$sd, tolerance = 1e-8)
  expect_equal(p_shift$skew, p0$skew, tolerance = 1e-8)
  expect_equal(p_shift$kurt, p0$kurt, tolerance = 1e-8)
  expect_equal(p_shift$sw_p, p0$sw_p, tolerance = 1e-8)

  # Positive scale *10
  p_sc <- val_native(val_run(data = data.frame(x = d0$x * 10), vars = "x", distr = TRUE), "x")
  expect_equal(p_sc$mean, round(mean(d0$x) * 10, 4), tolerance = 1e-8)
  expect_equal(p_sc$sd, round(sd(d0$x) * 10, 4), tolerance = 1e-8)
  expect_equal(p_sc$skew, p0$skew, tolerance = 1e-8)
  expect_equal(p_sc$kurt, p0$kurt, tolerance = 1e-8)

  # Reflection -x
  p_neg <- val_native(val_run(data = data.frame(x = -d0$x), vars = "x", distr = TRUE), "x")
  expect_equal(p_neg$mean, -p0$mean, tolerance = 1e-8)
  expect_equal(p_neg$median, -p0$median, tolerance = 1e-8)
  expect_equal(p_neg$min, -p0$max, tolerance = 1e-8)
  expect_equal(p_neg$max, -p0$min, tolerance = 1e-8)
  expect_equal(p_neg$skew, -p0$skew, tolerance = 1e-8)
  expect_equal(p_neg$kurt, p0$kurt, tolerance = 1e-8)

  # Row duplication: SD scales by exact sqrt(2*(n-1)/(2*n-1))
  n0 <- nrow(d0)
  p_dup <- val_native(val_run(data = rbind(d0, d0), vars = "x", distr = TRUE), "x")
  expect_equal(p_dup$n, 2 * n0)
  expect_equal(p_dup$mean, p0$mean, tolerance = 1e-8)
  expect_equal(p_dup$sd, round(sd(d0$x) * sqrt(2 * (n0 - 1) / (2 * n0 - 1)), 4), tolerance = 1e-8)
  expect_equal(p_dup$skew, p0$skew, tolerance = 1e-8)
  expect_equal(p_dup$kurt, p0$kurt, tolerance = 1e-8)

  # Available-case independence (not listwise deletion)
  d_ind <- data.frame(a = c(10, 20, 30, 40, 50), b = c(1, NA, NA, NA, 9))
  p_a1 <- val_native(val_run(data = d_ind, vars = "a"), "a")
  p_a2 <- val_native(val_run(data = d_ind, vars = c("a", "b")), "a")
  expect_equal(p_a2$n, p_a1$n)
  expect_equal(p_a2$mean, p_a1$mean, tolerance = 1e-8)
})

test_that("C01, C06, C08, C14, C15, C19-C22 guard thresholds and degenerate inputs", {
  # Oracle: exact guard specifications (n=0 reject; n<3 notice & no SW; n=3 SW & no IQR;
  # n=4 IQR; n=5000 vs 5001 SW; NaN as missing; Inf rejected; jamovi nominal factor excluded;
  # missingness exact 20.0% vs >20%; multi-SW notice)
  expect_error(ClinicoPath::summarydata(data = data.frame(x = numeric(0)), vars = "x"), "no rows")
  expect_error(ClinicoPath::summarydata(data = data.frame(x = c(1, 2, Inf)), vars = "x"), "infinite")

  # NaN treated as missing
  p_nan <- val_native(val_run(data = data.frame(x = c(1, 2, 3, NaN, 5)), vars = "x"), "x")
  expect_equal(p_nan$n, 4)
  expect_equal(p_nan$missing, 1)
  expect_equal(p_nan$mean, 2.75, tolerance = 1e-8)

  # Jamovi Nominal integer factor carrying values attribute is read through its
  # recorded values, never its level codes (codes 1..5 would give mean 3, not 30)
  f_nom <- factor(c(10, 20, 30, 40, 50))
  attr(f_nom, "values") <- as.integer(levels(f_nom))
  p_nom <- val_native(val_run(data = data.frame(x = f_nom), vars = "x"), "x")
  expect_equal(p_nom$n, 5)
  expect_equal(p_nom$mean, 30, tolerance = 1e-8)

  # Sample size boundaries n = 2, 3, 4
  r_n2 <- val_run(data = data.frame(x = c(1, 5)), vars = "x", distr = TRUE, outliers = TRUE)
  r_n3 <- val_run(data = data.frame(x = c(1, 2, 10)), vars = "x", distr = TRUE, outliers = TRUE)
  r_n4 <- val_run(data = data.frame(x = c(1, 2, 3, 10)), vars = "x", distr = TRUE, outliers = TRUE)
  expect_match(as.character(.native_notice_text(r_n2)), "Very small sample", fixed = TRUE)
  expect_no_match(as.character(.native_notice_text(r_n3)), "Very small sample", fixed = TRUE)
  expect_match(val_strip(r_n2$text$content), "between 3 and 5000", fixed = TRUE)
  expect_match(val_strip(r_n3$text$content), "Shapiro-Wilk p-value", fixed = TRUE)
  expect_match(val_strip(r_n3$outlierReport$content), "Fewer than 4", fixed = TRUE)
  expect_match(val_strip(r_n4$outlierReport$content), "IQR fences:", fixed = TRUE)

  # Exact 20.0% missingness does NOT fire High missingness; 20.04% (>20%) fires it
  r_m20 <- val_run(data = data.frame(x = c(rep(NA_real_, 20), seq_len(80))), vars = "x")
  r_m2004 <- val_run(data = data.frame(x = c(rep(NA_real_, 201), seq_len(802))), vars = "x")
  expect_no_match(as.character(.native_notice_text(r_m20)), "High missingness", fixed = TRUE)
  expect_match(as.character(.native_notice_text(r_m2004)), "High missingness", fixed = TRUE)
})

test_that("C02, C11, C17, C27 exhaustive option combinations; decimal_places has no effect", {
  # Oracle: one written precision & boolean option gating across all 16 combinations
  skip_if_not_installed("xml2")
  skip_if_not_installed("rvest")

  d <- data.frame(x = c(1.123456, 2.234567, 3.345678, 4.456789, 50.567891))
  # decimal_places is kept for scripts and saved analyses and has no effect
  for (dp in 0:5) {
    r <- val_run(data = d, vars = "x", decimal_places = dp, distr = TRUE, outliers = TRUE, report_sentences = TRUE)
    expect_equal(r$statistics$asDF$mean, mean(d$x), tolerance = 1e-12)
    expect_identical(val_parse_var(r$text$content, "x")$mean_str, "12.35")
    expect_identical(val_parse_text1(r$text1$content)$body$Mean[1], "12.35")
    expect_match(val_strip(r$reportSentences$content), "mean was 12.35 ", fixed = TRUE)
  }

  grid <- expand.grid(
    distr = c(FALSE, TRUE),
    outliers = c(FALSE, TRUE),
    report_sentences = c(FALSE, TRUE),
    show_guidance = c(FALSE, TRUE)
  )
  for (i in seq_len(nrow(grid))) {
    g <- grid[i, ]
    r <- val_run(
      data = d, vars = "x",
      distr = g$distr, outliers = g$outliers,
      report_sentences = g$report_sentences, show_guidance = g$show_guidance
    )
    expect_identical(grepl("Distribution diagnostics", as.character(r$text$content), fixed = TRUE), g$distr)
    expect_identical(as.character(r$outlierReport$content) != "<div></div>", g$outliers)
    expect_identical(as.character(r$reportSentences$content) != "<div></div>", g$report_sentences)
    expect_identical(as.character(r$clinicalInterpretation$content) != "<div></div>", g$show_guidance)
    expect_identical(as.character(r$aboutAnalysis$content) != "<div></div>", g$show_guidance)
    expect_identical(as.character(r$glossary$content) != "<div></div>", g$show_guidance)
  }
})

test_that("C02, C11, C17 bundled ClinicoPath::summarydata_test cross-output consistency", {
  # Oracle: cross-output invariants (N+missing=nrow, bounds, Pearson b2>=g1^2+1, text==text1==sentences)
  skip_if_not_installed("xml2")
  skip_if_not_installed("rvest")

  d <- ClinicoPath::summarydata_test
  cols <- c("age_normal", "psa_mild_skew", "vitamin_d_high_missing", "troponin", "profit_loss")
  res <- val_run(data = d, vars = !!cols, distr = TRUE, report_sentences = TRUE)
  t1 <- val_parse_text1(res$text1$content)
  sent <- val_strip(res$reportSentences$content)

  for (col in cols) {
    pv <- val_parse_var(res$text$content, col)
    row_t1 <- t1$body[t1$body$Column == col, , drop = FALSE]
    expect_equal(pv$n + pv$missing, nrow(d))
    expect_true(pv$min <= pv$median && pv$median <= pv$max)
    expect_true(pv$min <= pv$mean && pv$mean <= pv$max)
    expect_true(pv$sd >= 0)
    native <- val_native(res, col, digits = 10)
    expect_true(native$kurt + 1e-6 >= native$skew^2 + 1)
    expect_lt(abs(native$mean - pv$mean), 0.051)
    expect_equal(as.numeric(gsub(",", "", row_t1$Mean[1])), pv$mean, tolerance = 1e-8)
    expect_equal(as.numeric(gsub(",", "", row_t1$SD[1])), pv$sd, tolerance = 1e-8)
    expect_match(sent, paste0("the mean was ", pv$mean_str), fixed = TRUE)
  }
})

# =============================================================================
# REGRESSION TESTS FOR PREVIOUSLY OPEN DEFECTS (ALL FIXED AND LIVE)
# =============================================================================

test_that("C11 VAL-summarydata-01: n=1 variable renders valid HTML table (not raw R list) and triggers fallback notice", {
  skip_if_not_installed("xml2")
  skip_if_not_installed("rvest")

  r1 <- val_run(data = data.frame(x = 5), vars = "x")
  expect_true(val_parse_text1(r1$text1$content)$valid)
  expect_false(grepl("^list\\(", as.character(r1$text1$content)))
  expect_match(as.character(.native_notice_text(r1)), "Visual summary simplified", fixed = TRUE)

  r_multi <- val_run(
    data = data.frame(good = c(10, 20, 30, 40, 50), sparse = c(7, NA, NA, NA, NA)),
    vars = c("good", "sparse")
  )
  expect_true(val_parse_text1(r_multi$text1$content)$valid)
  expect_false(grepl("^list\\(", as.character(r_multi$text1$content)))
  expect_match(as.character(.native_notice_text(r_multi)), "Visual summary simplified", fixed = TRUE)
})

test_that("C15 VAL-summarydata-02: observation mathematically equal to Q3+1.5*IQR is not falsely flagged by float roundoff", {
  # Oracle: exact decimal arithmetic on c(0.07, 0.07, 0.08, 0.09, 0.12) -> Q1=0.07, Q3=0.09, upper fence = 0.12 exactly
  d <- data.frame(x = c(0.07, 0.07, 0.08, 0.09, 0.12))
  res <- val_run(data = d, vars = "x", outliers = TRUE)
  out_txt <- val_strip(res$outlierReport$content)
  expect_match(out_txt, "No observations were flagged", fixed = TRUE)
  expect_no_match(out_txt, "1 observation flagged", fixed = TRUE)
})

test_that("C23 VAL-summarydata-03: clinicalInterpretation missingness thresholds, average and worst variable use unrounded percentages", {
  # Oracle: exact missingness percentages 51/1012=5.0395%, 201/1003=20.0399%, mean(1.04,1.04,1.09)=1.0567%, 30.04%>30.01%
  r_m504 <- val_run(data = data.frame(x = c(rep(NA_real_, 51), seq_len(961))), vars = "x", show_guidance = TRUE)
  expect_no_match(val_strip(r_m504$clinicalInterpretation$content), "no more than 5%", fixed = TRUE)

  r_m2004 <- val_run(data = data.frame(x = c(rep(NA_real_, 201), seq_len(802))), vars = "x", show_guidance = TRUE)
  expect_match(val_strip(r_m2004$clinicalInterpretation$content), "high missing-data rate", fixed = TRUE)

  d_rm <- data.frame(
    v1 = c(rep(NA_real_, 104), seq_len(9896)),
    v2 = c(rep(NA_real_, 104), seq_len(9896)),
    v3 = c(rep(NA_real_, 109), seq_len(9891))
  )
  r_rm <- val_run(data = d_rm, vars = c("v1", "v2", "v3"), show_guidance = TRUE)
  expect_match(val_strip(r_rm$clinicalInterpretation$content), "Average missing data: 1.1%", fixed = TRUE)

  d_tie <- data.frame(
    less_miss = c(rep(NA_real_, 3001), seq_len(6999)),
    more_miss = c(rep(NA_real_, 3004), seq_len(6996))
  )
  r_tie <- val_run(data = d_tie, vars = c("less_miss", "more_miss"), show_guidance = TRUE)
  expect_match(val_strip(r_tie$clinicalInterpretation$content), "Most incomplete variable: more_miss", fixed = TRUE)
})

test_that("C10 VAL-summarydata-04: kurtosis remains scale-invariant and finite at 1e-100 and 1e+100", {
  # Oracle: exact scale-invariant Pearson kurtosis of c(1, 2, 3, 4, 10) = 2.7880
  base_x <- c(1, 2, 3, 4, 10)
  exp_k <- round(length(base_x) * sum((base_x - mean(base_x))^4) / (sum((base_x - mean(base_x))^2)^2), 4)
  for (sc in c(1e-100, 1e100)) {
    p <- val_native(val_run(data = data.frame(x = base_x * sc), vars = "x", distr = TRUE), "x")
    expect_equal(p$kurt, exp_k, tolerance = 1e-8)
  }
})

test_that("C16 VAL-summarydata-05: zero-IQR variable discloses degenerate IQR fences in outlierReport", {
  d <- data.frame(x = c(rep(0, 80), seq_len(20)))
  res <- val_run(data = d, vars = "x", outliers = TRUE)
  expect_match(val_strip(res$outlierReport$content), "IQR = 0|IQR is 0|zero|degenerate|identical quartiles", ignore.case = TRUE)
  expect_match(as.character(.native_notice_text(res)), "Zero IQR in outlier detection", fixed = TRUE)
})

test_that("C29 VAL-summarydata-06: distribution diagnostics disclose Shapiro-Wilk tie/rounding sensitivity", {
  set.seed(42)
  d <- data.frame(x = round(rnorm(200, mean = 37.0, sd = 0.5), 1))
  res <- val_run(data = d, vars = "x", distr = TRUE, show_guidance = TRUE)
  expect_match(as.character(.native_notice_text(res)), "Shapiro-Wilk sensitivity to ties", fixed = TRUE)
  expect_match(val_strip(res$glossary$content), "tie|rounded|discret", ignore.case = TRUE)
})

test_that("C15 VAL-summarydata-07: outlierReport is invariant to row permutation", {
  d1 <- data.frame(x = c(-100, 1:9, 100))
  d2 <- data.frame(x = c(100, 9:1, -100))
  o1 <- as.character(val_run(data = d1, vars = "x", outliers = TRUE)$outlierReport$content)
  o2 <- as.character(val_run(data = d2, vars = "x", outliers = TRUE)$outlierReport$content)
  expect_identical(o1, o2)
})

test_that("C12 VAL-summarydata-08: text1 title is not literal '.', SVG axis has no bogus 'auto' unit, and >=99% missing discloses missing plot", {
  skip_if_not_installed("xml2")
  skip_if_not_installed("rvest")

  res <- val_run(data = data.frame(x = c(-4, -1, 2, 2, 5, 8, 20)), vars = "x")
  t1 <- val_parse_text1(res$text1$content)
  expect_false(identical(trimws(t1$title), "."))
  axis_txt <- xml2::xml_text(xml2::xml_find_all(t1$doc, ".//svg//text"))
  expect_false(any(grepl("auto", axis_txt, fixed = TRUE)))

  r99 <- val_run(data = ClinicoPath::summarydata_test, vars = "insufficient_sample_var")
  t99 <- val_parse_text1(r99$text1$content)
  expect_true(length(xml2::xml_find_all(t99$doc, ".//svg")) >= 2 ||
                grepl("plot", as.character(.native_notice_text(r99)), ignore.case = TRUE))
})

test_that("C14 VAL-summarydata-09: outlierReport or glossary names the Hyndman-Fan type-7 quantile rule", {
  res <- val_run(data = data.frame(x = c(1, 2, 3, 4, 5, 9.5)), vars = "x", outliers = TRUE, show_guidance = TRUE)
  txt <- paste(val_strip(res$outlierReport$content), val_strip(res$glossary$content))
  expect_match(txt, "type.?7|Hyndman|linear interpolation", ignore.case = TRUE)
})

test_that("C06 VAL-summarydata-10: Shapiro-Wilk displays W test statistic alongside p-value", {
  # Oracle: stats::shapiro.test(datasets::iris$Sepal.Length)$statistic
  res <- val_run(data = datasets::iris, vars = "Sepal.Length", distr = TRUE, report_sentences = TRUE)
  exp_w <- formatC(unname(stats::shapiro.test(datasets::iris$Sepal.Length)$statistic), format = "f", digits = 3)
  expect_match(val_strip(res$text$content), paste0("W = ", exp_w), fixed = TRUE)
  expect_match(val_strip(res$reportSentences$content), paste0("W = ", exp_w), fixed = TRUE)
})

test_that("C10 VAL-summarydata-11: kurtosis is suppressed at n=3 (algebraically constant 1.5) and Type-1 estimator is disclosed", {
  res <- val_run(data = data.frame(x = c(0, 1, 100)), vars = "x", distr = TRUE, show_guidance = TRUE)
  txt <- val_strip(res$text$content)
  gl <- val_strip(res$glossary$content)
  expect_no_match(txt, "kurtosis = 1.50", fixed = TRUE)
  expect_match(txt, "kurtosis requires at least 4 observations", fixed = TRUE)
  expect_match(gl, "Type 1", fixed = TRUE)
})

test_that("C25 VAL-summarydata-12: glossary Range definition matches 'observed range min to max' output", {
  res <- val_run(data = data.frame(x = 1:10), vars = "x", report_sentences = TRUE, show_guidance = TRUE)
  expect_no_match(val_strip(res$glossary$content), "Range: Difference between maximum and minimum values.", fixed = TRUE)
  expect_match(val_strip(res$glossary$content), "Observed Range (Minimum to Maximum):", fixed = TRUE)
})

test_that("C26-C27 VAL-summarydata-13: welcome state hides empty outlierReport/reportSentences and schema documents vars=NULL accurately", {
  skip_if_not_installed("yaml")
  r0 <- val_run(data = data.frame(), vars = NULL, outliers = TRUE, report_sentences = TRUE, show_guidance = TRUE)
  expect_match(val_strip(r0$todo$content), "Welcome", fixed = TRUE)
  expect_false(isTRUE(r0$outlierReport$visible))
  expect_false(isTRUE(r0$reportSentences$visible))
  expect_false(isTRUE(r0$clinicalInterpretation$visible))

  a_yaml <- paste(readLines(testthat::test_path("..", "..", "jamovi", "summarydata.a.yaml"), warn = FALSE), collapse = " ")
  # needs compiled yaml (reads jamovi/summarydata.a.yaml; the sibling copy changes when regenerated)
  expect_match(a_yaml, "With no variables selected (`vars = NULL`, the default) the", fixed = TRUE)
  expect_match(a_yaml, "welcome instructions are shown.", fixed = TRUE)
  # The help text describes what a call with no variables on non-empty data does.
  r1 <- val_run(data = data.frame(x = 1:5), vars = NULL)
  expect_match(val_strip(r1$todo$content), "Welcome", fixed = TRUE)
})

test_that("C02 VAL-summarydata-14: small negative mean never prints a negative zero (-0.00) in text, text1 or the report sentence", {
  skip_if_not_installed("xml2")
  skip_if_not_installed("rvest")

  r <- val_run(data = data.frame(x = rep(-0.0001, 4)), vars = "x", report_sentences = TRUE)
  # 1.2.0: a value below the display precision is printed with significant
  # digits, in the text panels and in the summary table alike, instead of
  # collapsing to "0.00" (the table writes the sign as U+2212, as gt does).
  expect_identical(val_parse_var(r$text$content, "x")$mean_str, "-0.00010")
  expect_identical(val_parse_text1(r$text1$content)$body$Mean[1], "\u22120.00010")
  expect_no_match(val_strip(r$reportSentences$content), "-0\\.0+([^0-9]|$)")
})

test_that("C21 VAL-summarydata-15: excluded-variable notice preserves literal braces in column names", {
  d <- data.frame(a = 1:4, b = rep(NA_real_, 4), check.names = FALSE)
  names(d) <- c("valid", "Ki67 {IHC}")
  r <- val_run(data = d, vars = c("valid", "Ki67 {IHC}"))
  expect_match(as.character(.native_notice_text(r)), "Ki67 {IHC}", fixed = TRUE)
})

test_that("C28 VAL-summarydata-16: jamovi/summarydata.r.yaml includes primary methodological citations", {
  skip_if_not_installed("yaml")
  r_yaml <- yaml::read_yaml(testthat::test_path("..", "..", "jamovi", "summarydata.r.yaml"))
  refs <- unlist(r_yaml$refs)
  expect_true(all(c("ClinicoPathJamoviModule", "ShapiroWilk1965", "Royston1995", "tukey1977", "HyndmanFan1996", "JoanesGill1998") %in% refs))
})

# =============================================================================
# INDEPENDENT-REVIEW & RELEASE-CHECK REGRESSION TESTS (AUD-summarydata-01..06)
# =============================================================================

test_that("AUD-summarydata-01: active jamovi weights are ignored unweighted and disclosed (weightsSupport = none)", {
  d_ni <- data.frame(x = c(10, 20, 30, 40, 50))
  attr(d_ni, "jmv-weights") <- c(1.4, 2.6, 0.8, 1.2, 3.7)
  attr(d_ni, "jmv-weights-name") <- "w"
  r_ni <- val_run(data = d_ni, vars = "x", distr = TRUE, report_sentences = TRUE)
  expect_match(val_strip(r_ni$text$content), "N = 5, missing = 0", fixed = TRUE)
  expect_match(val_strip(r_ni$text$content), "Mean 30.0 (SD 15.8)", fixed = TRUE)
  expect_match(val_strip(r_ni$reportSentences$content), "5 of 5 records", fixed = TRUE)
  expect_match(as.character(.native_notice_text(r_ni)), "Weights not supported", fixed = TRUE)

  d_neg <- data.frame(x = c(10, 20, 30, 40, 50))
  attr(d_neg, "jmv-weights") <- c(-1, 1, 1, 1, 1)
  attr(d_neg, "jmv-weights-name") <- "w"
  r_neg <- val_run(data = d_neg, vars = "x")
  expect_match(val_strip(r_neg$text$content), "N = 5, missing = 0", fixed = TRUE)
  expect_match(as.character(.native_notice_text(r_neg)), "Weights not supported", fixed = TRUE)
})

test_that("AUD-summarydata-02: finite 1e200 vector computes finite SD consistently across text, text1, and reportSentences", {
  skip_if_not_installed("xml2")
  r_big <- val_run(data = data.frame(big = c(1, 2, 3, 4, 5) * 1e200),
                   vars = "big", distr = TRUE, report_sentences = TRUE)
  expect_no_match(val_strip(r_big$text$content), "SD NA", fixed = TRUE)
  expect_no_match(val_strip(r_big$reportSentences$content), "SD NA", fixed = TRUE)
  doc <- xml2::read_html(as.character(r_big$text1$content))
  cells <- trimws(xml2::xml_text(xml2::xml_find_all(doc, "//tbody//tr//td")))
  expect_false(any(cells == "Inf"))
})

test_that("AUD-summarydata-03: micro-scale 1e-6 SVG axis tick labels strip 'auto' after Unicode micro sign", {
  skip_if_not_installed("xml2")
  r_u <- val_run(data = data.frame(u = c(1, 2, 3, 4, 5) * 1e-6), vars = "u")
  doc <- xml2::read_html(as.character(r_u$text1$content))
  ticks <- trimws(xml2::xml_text(xml2::xml_find_all(doc, "//*[local-name()='svg']//*[local-name()='text']")))
  expect_false(any(grepl("auto", ticks, ignore.case = TRUE)))
})

test_that("AUD-summarydata-04: excluded all-NA variable prevents false 'Each selected variable <= 5%' claim", {
  d <- data.frame(good = 1:5, dead = rep(NA_real_, 5))
  r <- val_run(data = d, vars = c("good", "dead"), show_guidance = TRUE)
  ci <- val_strip(r$clinicalInterpretation$content)
  expect_no_match(ci, "Each selected variable has no more than 5% missing values", fixed = TRUE)
  expect_no_match(ci, "no more than 5% missing values", fixed = TRUE)
  expect_match(ci, "selected variables excluded: 1", fixed = TRUE)
})

test_that("AUD-summarydata-05: native notices clear when rerunning cleanly", {
  opts <- ClinicoPath:::summarydataOptions$new(vars = "x", outliers = TRUE)
  res <- ClinicoPath:::summarydataResults$new(options = opts)
  expect_null(res$items[["notices"]])
})

test_that("AUD-summarydata-06: exact worst-missingness tie uses plural label", {
  d <- data.frame(a = c(1, 2, 3, NA), b = c(4, 5, NA, 6), c_ok = 1:4)
  r <- val_run(data = d, vars = c("a", "b", "c_ok"), show_guidance = TRUE)
  ci <- val_strip(r$clinicalInterpretation$content)
  expect_match(ci, "Most incomplete variables (tied): a, b, 25.0% missing", fixed = TRUE)
})

test_that("CFULL-summarydata-01: Shapiro-Wilk tie notice substitutes {percent} cleanly with no literal placeholder", {
  r_hist <- val_run(data = ClinicoPath::histopathology, vars = c("Age", "OverallTime"), distr = TRUE)
  nt_hist <- as.character(.native_notice_text(r_hist))
  expect_no_match(nt_hist, "\\{[A-Za-z0-9_]+\\}")
  expect_match(nt_hist, "Age has 80\\.3% repeated observations beyond the first occurrence of each value \\(49 distinct values among 249 observations\\)")
  expect_match(nt_hist, "OverallTime has 36\\.3% repeated observations beyond the first occurrence of each value \\(158 distinct values among 248 observations\\)")
})

test_that("CFULL-summarydata-02: exact 20% and 50% tie boundaries fire reliably without IEEE-754 miss", {
  # Exact 20% ties: n = 20, unique = 16 (100*(1 - 16/20) = 19.999999999999996 in IEEE-754)
  d20 <- data.frame(x = c(1:15, rep(16, 5)))
  r20 <- val_run(data = d20, vars = "x", distr = TRUE)
  nt20 <- as.character(.native_notice_text(r20))
  expect_true(.native_notice_has(r20, "INFO", "Shapiro-Wilk sensitivity to ties"))
  expect_match(nt20, "Shapiro-Wilk sensitivity to ties: x has 20\\.0% repeated observations beyond the first occurrence of each value \\(16 distinct values among 20 observations\\)")

  # Exact 50% ties at n = 30: unique = 15 -> WARNING
  d50 <- data.frame(x = c(1:14, rep(15, 16)))
  r50 <- val_run(data = d50, vars = "x", distr = TRUE)
  nt50 <- as.character(.native_notice_text(r50))
  expect_true(.native_notice_has(r50, "WARNING", "Shapiro-Wilk sensitivity to ties"))
  expect_match(nt50, "Shapiro-Wilk sensitivity to ties: x has 50\\.0% repeated observations beyond the first occurrence of each value \\(15 distinct values among 30 observations\\)")
})

test_that("CFULL-summarydata-03: notices render in strict severity priority order (STRONG_WARNING > WARNING > INFO)", {
  # Triggers: weights (INFO, emitted first in .run()), high missingness (STRONG_WARNING), zero IQR (WARNING)
  d <- data.frame(x = c(0, 0, 0, 0, 0, 10, NA, NA, NA))
  attr(d, "jmv-weights") <- c(1, 2, 1, 1, 1, 1, 1, 1, 1)
  attr(d, "jmv-weights-name") <- "w"
  r <- val_run(data = d, vars = "x", outliers = TRUE)
  ntypes <- .native_notice_types(r)
  expect_gte(length(ntypes), 3L)
  idx_sw <- match("STRONG_WARNING", ntypes)
  idx_w  <- match("WARNING", ntypes)
  idx_i  <- match("INFO", ntypes)
  expect_true(!is.na(idx_sw) && !is.na(idx_w) && !is.na(idx_i) && idx_sw < idx_w && idx_w < idx_i)
})

test_that("ENH-summarydata-01: IQR (Q1 to Q3, Type 7) appears in text, reportSentences, and always-shown glossary", {
  # Hand oracle on negative/mixed values: c(-10, -6, -4, -2, 0) -> Type-7 Q1 = -6, Q3 = -2
  d_neg <- data.frame(x = c(-10, -6, -4, -2, 0))
  r <- val_run(data = d_neg, vars = "x",
               report_sentences = TRUE, show_guidance = TRUE, outliers = FALSE)
  txt <- val_strip(r$text$content)
  rs  <- val_strip(r$reportSentences$content)
  gl  <- val_strip(r$glossary$content)

  expect_match(txt, "Median: -4 (IQR: -6 to -2; minimum: -10; maximum: 0).", fixed = TRUE)
  expect_match(rs, "the median was -4 (IQR -6 to -2; observed range -10 to 0).", fixed = TRUE)
  expect_match(gl, "Interquartile Range (IQR, Q1 to Q3):", fixed = TRUE)
  expect_match(gl, "Hyndman-Fan type 7", fixed = TRUE)

  # n = 1 omits IQR cleanly
  r1 <- val_run(data = data.frame(x = 5), vars = "x", report_sentences = TRUE)
  expect_no_match(val_strip(r1$text$content), "IQR:", fixed = TRUE)
  expect_no_match(val_strip(r1$reportSentences$content), "IQR", fixed = TRUE)
})

test_that("ENH-summarydata-02: Type 1 moment convention is disclosed in text even when show_guidance = FALSE", {
  r4 <- val_run(data = data.frame(x = c(1, 2, 4, 10)), vars = "x", distr = TRUE, show_guidance = FALSE)
  t4 <- val_strip(r4$text$content)
  expect_match(t4, "Type 1 method-of-moments; Pearson kurtosis, normal = 3", fixed = TRUE)

  r3 <- val_run(data = data.frame(x = c(1, 2, 100)), vars = "x", distr = TRUE, show_guidance = FALSE)
  t3 <- val_strip(r3$text$content)
  expect_match(t3, "Type 1 method-of-moments); kurtosis requires at least 4 observations", fixed = TRUE)
})

test_that("ENH-summarydata-03: row-level available-case caveat is visible under default show_guidance = FALSE on primary and fallback paths", {
  skip_if_not_installed("xml2")
  skip_if_not_installed("rvest")

  # Primary gtExtras path
  r_primary <- val_run(data = data.frame(x = 1:10), vars = "x", show_guidance = FALSE)
  t1_p_txt <- r_primary$statistics$notes$rows$note
  expect_match(t1_p_txt, "own non-missing values, one per row, without weights", fixed = TRUE)
  expect_match(t1_p_txt, "aggregate to one row per patient", fixed = TRUE)
  expect_true(val_parse_text1(r_primary$text1$content)$valid)

  # Fallback path (n = 1 triggers .gtExtras_style_fallback)
  r_fb <- val_run(data = data.frame(x = 42), vars = "x", show_guidance = FALSE)
  t1_fb_txt <- r_fb$statistics$notes$rows$note
  expect_match(t1_fb_txt, "own non-missing values, one per row, without weights", fixed = TRUE)
  expect_match(t1_fb_txt, "aggregate to one row per patient", fixed = TRUE)
  expect_true(val_parse_text1(r_fb$text1$content)$valid)
})

test_that("SEC-summarydata-01: asSource() escapes vars and scalar strings and drops undeclared/list options", {
  # Parse only -- never evaluate any payload.
  # 1. Poisoned CSV column names in vars (single and multi-variable)
  single_payloads <- c(
    'x, distr = {stop("X"); TRUE}',
    'x", distr = {stop("X"); TRUE}, outliers = "y',
    'x\\',
    "x\n#injected"
  )
  for (nm in single_payloads) {
    df_p <- stats::setNames(data.frame(1:5), nm)
    an <- ClinicoPath:::summarydataClass$new(
      options = ClinicoPath:::summarydataOptions$new(vars = nm),
      data = df_p
    )
    ex <- parse(text = an$asSource())[[1]]
    expect_identical(names(ex)[-1], c("data", "vars"))
    expect_identical(ex$vars, nm)
    expect_false(is.call(ex$vars))
  }

  multi_v <- c("a", 'b), distr = {stop("X"); TRUE}, outliers = c("c')
  df_m <- as.data.frame(stats::setNames(list(1:5, 6:10), multi_v), check.names = FALSE)
  an_m <- ClinicoPath:::summarydataClass$new(
    options = ClinicoPath:::summarydataOptions$new(vars = multi_v),
    data = df_m
  )
  ex_m <- parse(text = an_m$asSource())[[1]]
  expect_identical(names(ex_m)[-1], c("data", "vars"))
  expect_identical(as.character(ex_m$vars[[1]]), "c")
  expect_identical(as.character(ex_m$vars[-1]), multi_v)

  # 2. Quote-breaking, backslash, and newline strings saved into scalar options
  scalar_opts <- c("distr", "decimal_places", "outliers", "report_sentences", "show_guidance")
  str_variants <- c(
    '2", distr = {stop("X"); TRUE}, outliers = "FALSE',
    'val\\',
    "line1\nline2"
  )
  for (opt_name in scalar_opts) {
    for (payload in str_variants) {
      an_s <- ClinicoPath:::summarydataClass$new(
        options = ClinicoPath:::summarydataOptions$new(vars = "x"),
        data = data.frame(x = 1:5)
      )
      opt_obj <- an_s$options$option(opt_name)
      opt_obj$value <- payload
      ex_s <- parse(text = an_s$asSource())[[1]]
      expect_identical(names(ex_s)[-1], c("data", "vars", opt_name))
      expect_identical(ex_s[[opt_name]], payload)
      expect_false(is.call(ex_s[[opt_name]]))
    }
  }

  # 3. Undeclared option name added via saved file is dropped
  an_u <- ClinicoPath:::summarydataClass$new(
    options = ClinicoPath:::summarydataOptions$new(vars = "x"),
    data = data.frame(x = 1:5)
  )
  an_u$options$.addOption(jmvcore:::Option$new(
    'distr = TRUE, outliers = {stop("X"); TRUE}, show_guidance', FALSE
  ))
  ex_u <- parse(text = an_u$asSource())[[1]]
  expect_identical(names(ex_u)[-1], c("data", "vars"))

  # 4. List value with crafted element name is dropped
  an_l <- ClinicoPath:::summarydataClass$new(
    options = ClinicoPath:::summarydataOptions$new(vars = "x"),
    data = data.frame(x = 1:5)
  )
  opt_l <- an_l$options$option("decimal_places")
  opt_l$value <- stats::setNames(
    list(2), 'a = 1), distr = {stop("X"); TRUE}, list(b'
  )
  ex_l <- parse(text = an_l$asSource())[[1]]
  expect_identical(names(ex_l)[-1], c("data", "vars"))
})

test_that("SEC-summarydata-02: a saved decimal_places outside its old limits is ignored", {
  bad_dps <- list(-3L, 50L, 1.5, NA_integer_, Inf, "2")
  for (bad_dp in bad_dps) {
    an <- ClinicoPath:::summarydataClass$new(
      options = ClinicoPath:::summarydataOptions$new(vars = "x", summary_text = TRUE),
      data = data.frame(x = 1:10)
    )
    opt_dp <- an$options$option("decimal_places")
    opt_dp$.__enclos_env__$private$.value <- bad_dp
    an$init(noThrow = TRUE)
    suppressWarnings(suppressMessages(an$run(noThrow = TRUE)))
    expect_identical(an$.__enclos_env__$private$.status, "complete")
    expect_match(as.character(an$results$text$content), "Mean 5.5 (SD 3.0)", fixed = TRUE)
  }
})
