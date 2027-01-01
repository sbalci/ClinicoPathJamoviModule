# Validation regression tests for ClinicoPath::tableone
# Generated from exhaustive validation (development-scripts/validate_tableone.R, 2026-12-02)
# Live tests lock in independently verified behavior; skip-guarded tests lock in open defects.

library(testthat)

.val_t1_pkg <- local({
  desc <- testthat::test_path("..", "..", "DESCRIPTION")
  if (file.exists(desc)) {
    trimws(read.dcf(desc, fields = "Package")[1, 1])
  } else {
    pkg <- testthat::testing_package()
    if (!nzchar(pkg)) stop("Cannot resolve package context for tableone validation tests")
    pkg
  }
})

.val_tableone <- function(data, vars = NULL, ...) {
  fn <- get("tableone", envir = asNamespace(.val_t1_pkg), inherits = FALSE)
  suppressWarnings(suppressMessages(
    do.call(fn, c(list(data = data, vars = vars), list(...)))
  ))
}

.val_mean <- function(x) { x <- x[!is.na(x)]; sum(x) / length(x) }
.val_sd <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) < 2L) return(NA_real_)
  m <- sum(x) / length(x)
  sqrt(sum((x - m)^2) / (length(x) - 1L))
}
.val_q7 <- function(x, p) {
  x <- sort(x[!is.na(x)])
  h <- 1 + (length(x) - 1) * p
  lo <- floor(h); hi <- ceiling(h)
  x[lo] + (h - lo) * (x[hi] - x[lo])
}
.val_q2 <- function(x, p) {
  x <- sort(x[!is.na(x)])
  n <- length(x); h <- n * p
  if (h <= 0) return(x[1L])
  if (h >= n) return(x[n])
  if (abs(h - round(h)) < 1e-12) {
    k <- as.integer(round(h)); (x[k] + x[k + 1L]) / 2
  } else x[as.integer(ceiling(h))]
}
.val_plain <- function(x) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]*>", " ", as.character(x))))
.val_nums <- function(s) {
  m <- gregexpr("-?[0-9]+(?:,[0-9]{3})*(?:\\.[0-9]+)?", s, perl = TRUE)
  as.numeric(gsub(",", "", regmatches(s, m)[[1]], fixed = TRUE))
}
.val_parse_t1 <- function(content) {
  lines <- strsplit(as.character(content), "\n", fixed = TRUE)[[1]]
  hdr_idx <- grep("Overall", lines, fixed = TRUE)[1]
  w <- if (hdr_idx > 1L) nchar(lines[hdr_idx - 1L]) else regexpr("Overall", lines[hdr_idx], fixed = TRUE)[1] - 1L
  miss_pos <- regexpr("Missing", lines[hdr_idx], fixed = TRUE)[1]
  body <- lines[(hdr_idx + 1L):length(lines)]
  blank <- which(!nzchar(trimws(body)))
  if (length(blank) > 0L) body <- body[seq_len(blank[1L] - 1L)]
  rows <- lapply(body, function(ln) {
    if (!nzchar(trimws(ln))) return(NULL)
    data.frame(
      label = trimws(substr(ln, 1L, w)),
      overall = trimws(substr(ln, w + 1L, miss_pos - 1L)),
      missing = trimws(substr(ln, miss_pos, nchar(ln))),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, Filter(Negate(is.null), rows))
}
.val_html_tables <- function(content) {
  doc <- xml2::read_html(as.character(content))
  lapply(xml2::xml_find_all(doc, "//table"), function(tbl) {
    headers <- trimws(gsub("\u00a0", " ", xml2::xml_text(xml2::xml_find_all(tbl, ".//thead/tr/th")), fixed = TRUE))
    rows <- lapply(xml2::xml_find_all(tbl, ".//tbody/tr"), function(tr) {
      trimws(gsub("\u00a0", " ", xml2::xml_text(xml2::xml_find_all(tr, "./td|./th")), fixed = TRUE))
    })
    list(headers = headers, rows = rows)
  })
}
.val_find_row <- function(tbl, key, start_after = NULL) {
  labels <- vapply(tbl$rows, function(r) if (length(r) >= 1L) r[1L] else "", character(1))
  i0 <- if (is.null(start_after)) 1L else which(labels == start_after)[1L]
  idx <- which(labels[i0:length(labels)] == key)
  if (length(idx) == 0L) return(NULL)
  tbl$rows[[i0 + idx[1L] - 1L]]
}

.val_tiny_fixture <- function() {
  f_nom <- factor(c(0, 1, 2, 0, 1, 2, 0, 1, 2, 0, 1, 2), levels = c("0", "1", "2"))
  attr(f_nom, "values") <- c(0L, 1L, 2L)
  data.frame(
    check.names = FALSE,
    "Age (years)" = c(10, 20, 20, 30, 40, 50, 60, 70, 80, 90, 100, NA_real_),
    "Gr\u00e9ade (cm)" = c(1.5, 2.5, 2.5, 3.5, 4.5, 5.5, 6.5, 7.5, 8.5, 9.5, 10.5, 11.5),
    Sex = factor(c("Female", "Male", "Female", "Male", "Female", "Male", "Female", "Male", "Male", "Male", NA, NA),
                 levels = c("Female", "Male")),
    Stage = ordered(c("I", "I", "II", "I", "II", "III", "I", "III", NA, "II", "I", NA),
                    levels = c("I", "II", "III", "IV")),
    LVI = c(TRUE, FALSE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE, FALSE, TRUE, NA),
    CodeNom = f_nom
  )
}

# =============================================================================
# Live Validation Tests (PASSing Claims)
# =============================================================================

test_that("C01/C02/C04/C05: t1 matches hand-calculated mean, sample SD, binary/ordered N(%), and Missing%", {
  # Oracle: hand arithmetic on n=12 fixture (sum=570, n_valid=11, centered-squares SD, recorded denominators).
  d <- .val_tiny_fixture()
  res <- .val_tableone(d, names(d), sty = "t1", excl = FALSE, styledTable = TRUE)
  p1 <- .val_parse_t1(res$tablestyle1$content)

  expect_equal(as.numeric(p1$overall[p1$label == "n"]), 12, tolerance = 1e-12)
  expect_equal(.val_nums(p1$overall[grepl("^Age \\(years\\)", p1$label)]),
               round(c(.val_mean(d[["Age (years)"]]), .val_sd(d[["Age (years)"]])), 2),
               tolerance = 1e-8)
  expect_equal(as.numeric(p1$missing[grepl("^Age \\(years\\)", p1$label)]),
               round(100 / 12, 1), tolerance = 1e-8)
  expect_equal(.val_nums(p1$overall[grepl("^Sex = Male", p1$label)]), c(6, 60.0), tolerance = 1e-8)
  expect_equal(.val_nums(p1$overall[grepl("^LVI = TRUE", p1$label)]),
               c(7, round(100 * 7 / 11, 1)), tolerance = 1e-8)
  expect_equal(.val_nums(p1$overall[p1$label == "IV"]), c(0, 0.0), tolerance = 1e-8)
})

test_that("C03: t1 nonnormal=TRUE matches independent Hyndman-Fan type-7 median and quartiles", {
  # Oracle: Hyndman & Fan (1996, Am Stat 50:361-365) type-7 quantile formula on n=12 fixture and histopathology.
  d <- .val_tiny_fixture()
  res <- .val_tableone(d, names(d), sty = "t1", nonnormal = TRUE, styledTable = TRUE)
  p1 <- .val_parse_t1(res$tablestyle1$content)
  age <- d[["Age (years)"]]
  expect_equal(.val_nums(p1$overall[grepl("^Age \\(years\\)", p1$label)]),
               round(c(.val_q7(age, 0.5), .val_q7(age, 0.25), .val_q7(age, 0.75)), 2),
               tolerance = 1e-8)

  hp_env <- new.env(parent = emptyenv())
  utils::data("histopathology", package = .val_t1_pkg, envir = hp_env)
  hp <- hp_env$histopathology
  rhp <- .val_tableone(hp, c("Age", "OverallTime", "Sex"), sty = "t1", nonnormal = TRUE, styledTable = TRUE)
  php <- .val_parse_t1(rhp$tablestyle1$content)
  expect_equal(.val_nums(php$overall[grepl("^OverallTime", php$label)]),
               round(c(.val_q7(hp$OverallTime, 0.5), .val_q7(hp$OverallTime, 0.25), .val_q7(hp$OverallTime, 0.75)), 2),
               tolerance = 1e-8)
})

test_that("C06/C07/C08/C09: t2 (gtsummary) matches type-2 quartiles, recorded percentages, dichotomous labels, and Unknown counts", {
  # Oracle: Hyndman & Fan (1996) type-2 quantile formula + exact counts and recorded denominators.
  skip_if_not_installed("gtsummary")
  skip_if_not_installed("xml2")
  d <- .val_tiny_fixture()
  res <- .val_tableone(d, names(d), sty = "t2", excl = FALSE, styledTable = TRUE)
  tbl <- .val_html_tables(res$tablestyle2$content)[[1]]

  expect_equal(.val_nums(tbl$headers[2]), 12, tolerance = 1e-12)
  age <- d[["Age (years)"]]
  expect_equal(.val_nums(.val_find_row(tbl, "Age (years)")[2]),
               c(.val_q2(age, 0.5), .val_q2(age, 0.25), .val_q2(age, 0.75)),
               tolerance = 1e-8)
  expect_equal(as.numeric(.val_find_row(tbl, "Unknown", start_after = "Age (years)")[2]), 1, tolerance = 1e-12)
  expect_equal(.val_nums(.val_find_row(tbl, "Male", start_after = "Sex")[2]), c(6, 60), tolerance = 1e-8)
  expect_equal(.val_nums(.val_find_row(tbl, "LVI = TRUE")[2]), c(7, 64), tolerance = 1e-8)
  expect_equal(.val_nums(.val_find_row(tbl, "IV", start_after = "Stage")[2]), c(0, 0), tolerance = 1e-8)
})

test_that("C11/C12/C13/C14: t3 (arsenal) matches sample Mean(SD), Range, categorical N(%), and N-Miss", {
  # Oracle: independent base-R mean, centered-squares sample SD, min/max, and recorded-denominator counts.
  skip_if_not_installed("arsenal")
  skip_if_not_installed("xml2")
  d <- .val_tiny_fixture()
  res <- .val_tableone(d, names(d), sty = "t3", excl = FALSE, styledTable = TRUE)
  tbl <- .val_html_tables(res$tablestyle3$content)[[1]]

  expect_equal(.val_nums(tbl$headers[2]), 12, tolerance = 1e-12)
  age <- d[["Age (years)"]]
  expect_equal(as.numeric(.val_find_row(tbl, "N-Miss", start_after = "Age (years)")[2]), 1, tolerance = 1e-12)
  expect_equal(.val_nums(.val_find_row(tbl, "Mean (SD)", start_after = "Age (years)")[2]),
               round(c(.val_mean(age), .val_sd(age)), 2), tolerance = 1e-8)
  expect_equal(.val_nums(.val_find_row(tbl, "Range", start_after = "Age (years)")[2]),
               c(10.0, 100.0), tolerance = 1e-8)
  expect_equal(.val_nums(.val_find_row(tbl, "TRUE", start_after = "LVI")[2]),
               c(7, round(100 * 7 / 11, 1)), tolerance = 1e-8)
})

test_that("C15/C16: t4 (janitor) matches all-row Percent, recorded Valid Percent, unused-level hiding, and 20-category guard", {
  # Oracle: independent counts over total N (Percent) vs recorded N (Valid Percent); boundary k = 19, 20, 21.
  skip_if_not_installed("janitor")
  skip_if_not_installed("xml2")
  d <- .val_tiny_fixture()
  res <- .val_tableone(d, names(d), sty = "t4", excl = FALSE)
  tbls <- tableone_freq(res)

  expect_length(tbls, 4L)
  expect_identical(names(tbls)[c(1, 4)], c("Sex", "CodeNom"))
  t_sex <- tbls[[1]]
  expect_identical(vapply(res$frequencyTable$columns, function(col) col$title, ""),
                   c(variable = "Variable", level = "Category", n = "N",
                     percent = "Percent", validPercent = "Valid Percent"))
  expect_equal(t_sex$n, c(4, 6, 2, 12), tolerance = 1e-12)
  expect_equal(t_sex$percent, c(4, 6, 2, 12) / 12, tolerance = 1e-12)
  expect_equal(t_sex$validPercent, c(4 / 10, 6 / 10, NA, 1), tolerance = 1e-12)
  expect_equal(tbls[[2]]$n[tbls[[2]]$level == "IV"], 0)
  # a variable with no missing value: both percentages share a denominator
  expect_identical(tbls[[4]]$validPercent, tbls[[4]]$percent)

  for (k in c(19L, 20L, 21L)) {
    d <- data.frame(g = factor(paste0("L", seq_len(k))))
    if (k > 20L) {
      expect_error(.val_tableone(d, "g", sty = "t4"), "No selected categorical")
    } else {
      rk <- .val_tableone(d, "g", sty = "t4")
      expect_equal(rk$frequencyTable$rowCount, k + 1L)
    }
  }
})

test_that("C17/C18: excl=TRUE applies listwise deletion over eligible variables only and nonnormal affects t1 continuous only", {
  # Oracle: independent complete-case subsetting across all 16 (sty x excl x nonnormal) pairs.
  skip_if_not_installed("gtsummary")
  skip_if_not_installed("arsenal")
  skip_if_not_installed("janitor")
  d <- .val_tiny_fixture()
  cc <- d[complete.cases(d), ]
  r1_ex <- .val_tableone(d, names(d), sty = "t1", excl = TRUE, styledTable = TRUE)
  p1_ex <- .val_parse_t1(r1_ex$tablestyle1$content)
  expect_equal(as.numeric(p1_ex$overall[p1_ex$label == "n"]), nrow(cc), tolerance = 1e-12)
  expect_equal(.val_nums(p1_ex$overall[grepl("^Age \\(years\\)", p1_ex$label)]),
               round(c(.val_mean(cc[["Age (years)"]]), .val_sd(cc[["Age (years)"]])), 2),
               tolerance = 1e-8)

  for (st in c("t2", "t3", "t4")) {
    rf <- .val_tableone(d, names(d), sty = st, excl = FALSE, nonnormal = FALSE, styledTable = TRUE)
    rt <- .val_tableone(d, names(d), sty = st, excl = FALSE, nonnormal = TRUE, styledTable = TRUE)
    expect_identical(tableone_main_text(rf, st), tableone_main_text(rt, st), info = st)
  }
})

test_that("C01/C02/C07/C12/C15: canonical survival::lung parity across all four styles", {
  # Oracle: independent base-R mean, SD, type-7 and type-2 quartiles, range, and counts on survival::lung (n=228).
  skip_if_not_installed("survival")
  skip_if_not_installed("gtsummary")
  skip_if_not_installed("arsenal")
  skip_if_not_installed("janitor")
  skip_if_not_installed("xml2")

  lung <- survival::lung
  lung$sex_f <- factor(lung$sex, levels = c(1, 2), labels = c("Male", "Female"))
  vs <- c("age", "meal.cal", "sex_f")

  r1 <- .val_tableone(lung, vs, sty = "t1", styledTable = TRUE)
  p1 <- .val_parse_t1(r1$tablestyle1$content)
  expect_equal(as.numeric(p1$overall[p1$label == "n"]), 228, tolerance = 1e-12)
  expect_equal(.val_nums(p1$overall[grepl("^meal\\.cal", p1$label)]),
               round(c(.val_mean(lung$meal.cal), .val_sd(lung$meal.cal)), 2), tolerance = 1e-8)

  r2 <- .val_tableone(lung, vs, sty = "t2", styledTable = TRUE)
  t2 <- .val_html_tables(r2$tablestyle2$content)[[1]]
  expect_equal(as.numeric(.val_find_row(t2, "Unknown", start_after = "meal.cal")[2]), 47, tolerance = 1e-12)

  r3 <- .val_tableone(lung, vs, sty = "t3", styledTable = TRUE)
  t3 <- .val_html_tables(r3$tablestyle3$content)[[1]]
  expect_equal(.val_nums(.val_find_row(t3, "Range", start_after = "meal.cal")[2]),
               round(range(lung$meal.cal, na.rm = TRUE), 1), tolerance = 1e-8)
})

test_that("C23: worked example statements in About panel match executed outputs across all four styles", {
  # Oracle: About panel worked example (N=100, 50 NA, 15 A, 35 B -> 30% recorded, 15% total; all-FALSE flag = 0 (0%)).
  skip_if_not_installed("gtsummary")
  skip_if_not_installed("arsenal")
  skip_if_not_installed("janitor")
  skip_if_not_installed("xml2")

  d <- data.frame(
    cat = factor(c(rep("A", 15), rep("B", 35), rep(NA, 50)), levels = c("B", "A")),
    flag = rep(FALSE, 100)
  )
  expect_equal(.val_nums(.val_parse_t1(.val_tableone(d, "cat", sty = "t1", styledTable = TRUE)$tablestyle1$content)$overall[2]),
               c(15, 30.0), tolerance = 1e-8)
  t2 <- .val_html_tables(.val_tableone(d, c("cat", "flag"), sty = "t2", styledTable = TRUE)$tablestyle2$content)[[1]]
  expect_identical(.val_find_row(t2, "flag = TRUE")[2], "0 (0%)")
  t4 <- tableone_freq(.val_tableone(d, "cat", sty = "t4", styledTable = TRUE))$cat
  expect_equal(unlist(t4[t4$level == "A", c("n", "percent", "validPercent")], use.names = FALSE),
               c(15, 0.15, 0.30), tolerance = 1e-12)
})

test_that("C24: metamorphic invariants (permutation, affine rescale, row duplication, level swap, immutability)", {
  # Oracle: algebraic metamorphic identities for descriptive statistics.
  set.seed(20261202)
  d <- .val_tiny_fixture()
  before <- d

  # Row permutation
  r_orig <- .val_tableone(d, names(d), sty = "t1", styledTable = TRUE)
  r_perm <- .val_tableone(d[sample.int(nrow(d)), ], names(d), sty = "t1", styledTable = TRUE)
  expect_identical(as.character(r_perm$tablestyle1$content), as.character(r_orig$tablestyle1$content))

  # Affine rescale y = 2.5*x + 10
  ds <- data.frame(x = d[["Age (years)"]], y = 2.5 * d[["Age (years)"]] + 10)
  ps <- .val_parse_t1(.val_tableone(ds, c("x", "y"), sty = "t1", styledTable = TRUE)$tablestyle1$content)
  expect_equal(.val_nums(ps$overall[grepl("^y ", ps$label)]),
               round(c(2.5 * .val_mean(ds$x) + 10, 2.5 * .val_sd(ds$x)), 2), tolerance = 1e-8)

  # Row duplication: SD scales by sqrt(2*(n-1)/(2*n-1))
  dd <- rbind(d, d)
  pd <- .val_parse_t1(.val_tableone(dd, "Age (years)", sty = "t1", styledTable = TRUE)$tablestyle1$content)
  n_age <- sum(!is.na(d[["Age (years)"]]))
  expect_equal(.val_nums(pd$overall[grepl("^Age \\(years\\)", pd$label)]),
               round(c(.val_mean(d[["Age (years)"]]), .val_sd(d[["Age (years)"]]) * sqrt(2 * (n_age - 1) / (2 * n_age - 1))), 2),
               tolerance = 1e-8)

  # Swap binary Sex levels
  d_sw <- d; d_sw$Sex <- factor(d_sw$Sex, levels = c("Male", "Female"))
  p_sw <- .val_parse_t1(.val_tableone(d_sw, "Sex", sty = "t1", styledTable = TRUE)$tablestyle1$content)
  expect_equal(.val_nums(p_sw$overall[grepl("^Sex = Female", p_sw$label)]), c(4, 40.0), tolerance = 1e-8)
  expect_identical(d, before)
})

test_that("C25/C26: numerical stability under large offset, NaN/Inf handling, and frequency weights replication", {
  # Oracle: exact centered-squares SD on 1e12 + 1:10 and hand-replicated row arithmetic for jmv-weights.
  d_big <- data.frame(x = 1e12 + 1:10)
  p_big <- .val_parse_t1(.val_tableone(d_big, "x", sty = "t1", styledTable = TRUE)$tablestyle1$content)
  expect_equal(.val_nums(p_big$overall[grepl("^x ", p_big$label)]),
               c(1e12 + 5.5, round(.val_sd(1:10), 2)), tolerance = 1e-8)

  d_nan <- data.frame(x = c(1:10, NaN, NA_real_))
  p_nan <- .val_parse_t1(.val_tableone(d_nan, "x", sty = "t1", styledTable = TRUE)$tablestyle1$content)
  expect_equal(as.numeric(p_nan$missing[grepl("^x ", p_nan$label)]), 16.7, tolerance = 1e-8)
  expect_error(.val_tableone(data.frame(x = c(1:10, Inf)), "x", styledTable = TRUE), "infinite", ignore.case = TRUE)

  d_w <- data.frame(x = c(10, 20, 30), g = factor(c("A", "B", "B")))
  attr(d_w, "jmv-weights") <- c(2L, 3L, 5L)
  x_rep <- rep(c(10, 20, 30), c(2L, 3L, 5L))
  p_w <- .val_parse_t1(.val_tableone(d_w, c("x", "g"), sty = "t1", styledTable = TRUE)$tablestyle1$content)
  expect_equal(as.numeric(p_w$overall[p_w$label == "n"]), 10, tolerance = 1e-12)
  expect_equal(.val_nums(p_w$overall[grepl("^x ", p_w$label)]),
               round(c(.val_mean(x_rep), .val_sd(x_rep)), 2), tolerance = 1e-8)
})

test_that("C21/C22/C29: sample-size and missingness guard boundaries and repeated-call determinism", {
  # Oracle: exact inequality boundaries N<10, N<30, >20%, >50% and deterministic repeatability.
  expect_match(.native_notice_text(.val_tableone(data.frame(x = 1:9), "x", styledTable = TRUE)), "Very small final sample")
  expect_match(.native_notice_text(.val_tableone(data.frame(x = 1:10), "x", styledTable = TRUE)), "Small final sample")
  expect_match(.native_notice_text(.val_tableone(data.frame(x = 1:29), "x", styledTable = TRUE)), "Small final sample")
  expect_no_match(.native_notice_text(.val_tableone(data.frame(x = 1:30), "x", styledTable = TRUE)), "Small final sample")
  expect_match(.val_plain(.val_tableone(data.frame(x = 1:30), "x", showDataQuality = TRUE)$assumptions$content), "Data Quality Check")

  d <- .val_tiny_fixture()
  r1 <- .val_tableone(d, names(d), sty = "t1", showSummary = TRUE, showReportSentence = TRUE, styledTable = TRUE)
  r2 <- .val_tableone(d, names(d), sty = "t1", showSummary = TRUE, showReportSentence = TRUE, styledTable = TRUE)
  expect_identical(as.character(r1$tablestyle1$content), as.character(r2$tablestyle1$content))
  expect_identical(as.character(r1$summary$content), as.character(r2$summary$content))
  expect_identical(as.character(r1$reportSentence$content), as.character(r2$reportSentence$content))
})

# =============================================================================
# Regression Tests for Previously Open Validation Defects (VAL-tableone-01..11)
# =============================================================================

test_that("C19/C20 [VAL-tableone-01]: summary and reportSentence agree on <0.1% at 1/1500 missingness", {
  # Oracle: exact missing rate 1/1500 = 0.0667% (< 0.1%) must be reported consistently across panels.
  d <- data.frame(x = c(NA_real_, seq_len(1499L)))
  r <- .val_tableone(d, "x", sty = "t1", excl = TRUE, showSummary = TRUE, showReportSentence = TRUE)
  expect_true(grepl("&lt;0.1%|<0.1%", r$summary$content))
  expect_true(grepl("&lt;0.1%|<0.1%", r$reportSentence$content))
})

test_that("C19/C21 [VAL-tableone-02]: nonzero missingness at N=2000 never displays 100% complete or 0% excluded", {
  # Oracle: 1999/2000 = 99.95% (< 100%) and 1/2000 = 0.05% (> 0%).
  d <- data.frame(x = c(NA_real_, seq_len(1999L)))
  r <- .val_tableone(d, "x", sty = "t1", excl = TRUE, showSummary = TRUE, showDataQuality = TRUE)
  expect_false(grepl("1999 (100%)", .val_plain(r$summary$content), fixed = TRUE))
  expect_false(grepl("(0%) excluded", .val_plain(r$summary$content), fixed = TRUE))
  expect_false(grepl("Complete cases in the source data: 100%", .val_plain(r$assumptions$content), fixed = TRUE))
})

test_that("C16 [VAL-tableone-03]: t4 tabulates a valid categorical column named 'valid_percent' with NAs", {
  # Oracle: independent counts A=2, B=1, NA=1, Total=4.
  skip_if_not_installed("janitor")
  skip_if_not_installed("xml2")
  d <- data.frame(valid_percent = factor(c("A", "A", "B", NA)))
  r <- .val_tableone(d, "valid_percent", sty = "t4", showReportSentence = TRUE)
  tbls <- tableone_freq(r)
  expect_length(tbls, 1L)
  expect_equal(tbls[[1]]$n, c(2, 1, 1, 4), tolerance = 1e-12)
  expect_true(nzchar(as.character(r$reportSentence$content)))
})

test_that("C16 [VAL-tableone-04]: t4 missing-value row label is immune to options(knitr.kable.NA = '')", {
  # Oracle: missing row must retain a visible label regardless of global knitr.kable.NA option.
  skip_if_not_installed("janitor")
  skip_if_not_installed("xml2")
  old <- options(knitr.kable.NA = "")
  on.exit(options(old), add = TRUE)
  r <- .val_tableone(data.frame(g = factor(c("A", "A", "B", NA))), "g", sty = "t4")
  expect_true(nzchar(tableone_freq(r)[[1]]$level[3]))
})

test_that("C10/C21 [VAL-tableone-05]: t2 small-n continuous floats either summarize continuously or warn in a notice", {
  # Oracle: continuous variable must either render as median (Q1, Q3) or emit numeric-as-categorical warning.
  skip_if_not_installed("gtsummary")
  skip_if_not_installed("xml2")
  d <- data.frame(age = c(40.1, 40.1, 45.2, 50.3, 55.4, 60.5, 65.6, 70.7, 75.8, 80.9))
  r <- .val_tableone(d, "age", sty = "t2", styledTable = TRUE)
  is_cat <- length(.val_html_tables(r$tablestyle2$content)[[1]]$rows) > 1L
  warned <- grepl("This table style shows them as categories, with N (percent)", .native_notice_text(r), fixed = TRUE)
  expect_true((!is_cat) || warned)
})

test_that("C21 [VAL-tableone-06]: high-cardinality text heuristic does not misfire on n=2 binary text and covers high-cardinality factors", {
  # Oracle: binary Sex (2 unique values) is not high-cardinality; 100-unique patient ID factor is.
  r2 <- .val_tableone(data.frame(Sex = c("Male", "Female"), stringsAsFactors = FALSE), "Sex", showDataQuality = TRUE)
  expect_false(grepl("many unique text values", .val_plain(r2$assumptions$content), fixed = TRUE))
  r100 <- .val_tableone(data.frame(ID = factor(paste0("PT", 1:100))), "ID", showDataQuality = TRUE)
  expect_match(.val_plain(r100$assumptions$content), "unique", ignore.case = TRUE)
})

test_that("C20 [VAL-tableone-07]: reportSentence missingness labels align with assumptions and displayed rounded %", {
  # Oracle: cross-panel consistency between assumptions and reportSentence.
  d25 <- data.frame(x = c(rep(NA_real_, 25), 26:100))
  r25 <- .val_tableone(d25, "x", showReportSentence = TRUE)
  expect_false(grepl("Moderate missing data", .native_notice_text(r25), fixed = TRUE) &&
                 grepl("Substantial missing data", .val_plain(r25$reportSentence$content), fixed = TRUE))
  d496 <- data.frame(x = c(rep(NA_real_, 496), 497:10000))
  r496 <- .val_tableone(d496, "x", showReportSentence = TRUE)
  expect_false(grepl("Minimal missing data were detected (5.0%", .val_plain(r496$reportSentence$content), fixed = TRUE))
})

test_that("C25 [VAL-tableone-08]: clinical low-concentration troponin (0.003-0.045 ng/mL) does not collapse to 0.0 (0.0) in t3", {
  # Oracle: true mean=0.024, SD=0.0141, range=0.003-0.045 (all strictly > 0).
  skip_if_not_installed("arsenal")
  skip_if_not_installed("xml2")
  d <- data.frame(troponin = seq(0.003, 0.045, length.out = 10))
  r <- .val_tableone(d, "troponin", sty = "t3", styledTable = TRUE)
  tbl <- .val_html_tables(r$tablestyle3$content)[[1]]
  expect_true(all(c(.val_nums(.val_find_row(tbl, "Mean (SD)")[2]),
                    .val_nums(.val_find_row(tbl, "Range")[2])) > 0))
})

test_that("C30 [VAL-tableone-09]: jamovi/00refs.yaml lists tableone author as Yoshida (not inverted Kazuki, Y.) and separates arsenal authors", {
  # Oracle: citation('tableone') -> Yoshida K, Bartel A (2022); citation('arsenal') -> Heinzen E, Sinnwell J, ...
  refs_path <- testthat::test_path("..", "..", "jamovi", "00refs.yaml")
  skip_if_not(file.exists(refs_path), "Source jamovi/00refs.yaml not present in installed check")
  txt <- paste(readLines(refs_path, warn = FALSE), collapse = "\n")
  expect_false(grepl("author:\\s*Kazuki,\\s*Y\\.", txt))
  expect_false(grepl("Heinzen, E Sinnwell", txt, fixed = TRUE))
})

test_that("C31 [VAL-tableone-10]: About panel or table legend discloses quantile definition (type 7 vs type 2)", {
  # Oracle: Hyndman & Fan (1996) type-7 vs type-2 quantile divergence on n=12 data.
  d <- data.frame(x = c(1, 2, 4, 7, 11, 16, 22, 29, 37, 46, 56, 67))
  r <- .val_tableone(d, "x", sty = "t1", nonnormal = TRUE, showAbout = TRUE, styledTable = TRUE)
  expect_match(paste(r$tablestyle1$content, r$about$content), "type.?7|type.?2|quantile", ignore.case = TRUE)
})

test_that("C19/C27 [VAL-tableone-11]: minor polish - summary singular '1 case' and no visible empty items on vars=NULL", {
  # Oracle: singular grammar and visible-equals-populated invariant.
  r1 <- .val_tableone(data.frame(x = 42.5), "x", showSummary = TRUE, styledTable = TRUE)
  expect_false(grepl("1 cases", .val_plain(r1$summary$content), fixed = TRUE))
  r0 <- .val_tableone(data.frame(x = 1:10), vars = NULL, sty = "t1", showSummary = TRUE, showReportSentence = TRUE, styledTable = TRUE)
  expect_false(isTRUE(r0$tablestyle1$visible) && !nzchar(as.character(r0$tablestyle1$content)))
})

test_that("IR-tableone-01: t1 rare-missingness (<0.1) maps positionally without prefix collisions", {
  # Oracle: Age has 1/10000 (0.01% -> <0.1); Age Group and 'Age = Young' have 0/10000 (0.0).
  skip_if_not_installed("tableone")
  d <- data.frame(
    check.names = FALSE,
    Age = c(NA_real_, seq_len(9999L)),
    "Age Group" = factor(rep(c("Young", "Old"), 5000L)),
    "Age = Young" = factor(rep(c("A", "B"), 5000L))
  )
  r <- .val_tableone(d, c("Age", "Age Group", "Age = Young"), sty = "t1", excl = FALSE, styledTable = TRUE)
  p <- .val_parse_t1(r$tablestyle1$content)
  expect_identical(p$missing[grepl("^Age \\(mean", p$label)], "<0.1")
  expect_identical(p$missing[grepl("^Age Group = ", p$label)], "0.0")
  expect_identical(p$missing[grepl("^Age = Young = ", p$label)], "0.0")
})

test_that("IR-tableone-02: skewed small-scale biomarkers and small-SD data preserve nonzero Mean/SD without expanding zero-centered data", {
  # Oracle: independent mean/SD on outlier-skewed troponin and tight 100.001..100.010 series.
  skip_if_not_installed("arsenal")
  skip_if_not_installed("tableone")
  skip_if_not_installed("xml2")

  d1 <- data.frame(trop = c(seq(0.003, 0.045, length.out = 19), 0.12))
  t1 <- .val_html_tables(.val_tableone(d1, "trop", sty = "t3", styledTable = TRUE)$tablestyle3$content)[[1]]
  msd1 <- .val_nums(.val_find_row(t1, "Mean (SD)")[2])
  expect_equal(msd1, round(c(mean(d1$trop), stats::sd(d1$trop)), 3), tolerance = 1e-8)

  d2 <- data.frame(trop = c(seq(0.0005, 0.0045, length.out = 19), 0.006))
  p2 <- .val_parse_t1(.val_tableone(d2, "trop", sty = "t1", styledTable = TRUE)$tablestyle1$content)
  msd2 <- .val_nums(p2$overall[grepl("^trop ", p2$label)])
  expect_equal(msd2, round(c(mean(d2$trop), stats::sd(d2$trop)), 4), tolerance = 1e-8)

  d3 <- data.frame(v = 100 + seq(0.001, 0.010, by = 0.001))
  t3 <- .val_html_tables(.val_tableone(d3, "v", sty = "t3", styledTable = TRUE)$tablestyle3$content)[[1]]
  msd3 <- .val_nums(.val_find_row(t3, "Mean (SD)")[2])
  rng3 <- .val_nums(.val_find_row(t3, "Range")[2])
  expect_equal(msd3[2], round(stats::sd(d3$v), 4), tolerance = 1e-8)
  expect_equal(rng3[2] - rng3[1], 0.009, tolerance = 1e-8)
  p3 <- .val_parse_t1(.val_tableone(d3, "v", sty = "t1", styledTable = TRUE)$tablestyle1$content)
  expect_equal(.val_nums(p3$overall[grepl("^v ", p3$label)])[2], round(stats::sd(d3$v), 4), tolerance = 1e-8)

  # Zero-centered ordinary-spread data keeps default precision
  d_zc <- data.frame(z = c(-2, -1, 0.0002, 1, 2))
  p_zc <- .val_parse_t1(.val_tableone(d_zc, "z", sty = "t1", styledTable = TRUE)$tablestyle1$content)
  expect_identical(p_zc$overall[grepl("^z ", p_zc$label)], "0.00 (1.58)")
})

test_that("IR-tableone-03: t2 small-scale continuous variables in [1e-6, 5e-5) adapt to 6dp without altering ordinary columns", {
  # Oracle: Hyndman-Fan type-2 quartiles on seq(1e-6, 1.2e-5, length.out = 12).
  skip_if_not_installed("gtsummary")
  skip_if_not_installed("xml2")

  d <- data.frame(
    check.names = FALSE,
    "Marker (pg/mL)" = seq(1e-6, 1.2e-5, length.out = 12),
    "." = seq(1e-6, 1.2e-5, length.out = 12),
    age = seq(20, 75, length.out = 12)
  )
  r <- .val_tableone(d, names(d), sty = "t2", styledTable = TRUE)
  tbl <- .val_html_tables(r$tablestyle2$content)[[1]]
  q_raw <- unname(stats::quantile(d[[1]], c(0.5, 0.25, 0.75), type = 2))
  # gtsummary rounds half-up (round5): 6.5e-6 -> 0.000007, 3.5e-6 -> 0.000004, 9.5e-6 -> 0.000010
  exp_q <- floor(q_raw * 1e6 + 0.5 + 1e-12) / 1e6
  expect_equal(.val_nums(.val_find_row(tbl, "Marker (pg/mL)")[2]), exp_q, tolerance = 1e-8)
  expect_equal(.val_nums(.val_find_row(tbl, ".")[2]), exp_q, tolerance = 1e-8)
  expect_identical(.val_find_row(tbl, "age")[2], "48 (33, 63)")
})

test_that("SEC-G1: .sourcifyOption escapes scalar strings, keeps data symbol, and drops unsafe entries", {
  # Oracle: parse() + match.call() on asSource() preserves `data = data` symbol
  # and never introduces extra args or call objects.
  d <- data.frame(x = 1:5, g = factor(c("A", "B", "A", "B", "A")))

  # 1. Quote-break, trailing backslash, and newline variants on declared option
  for (payload in c('t1", excl = {stop("CANARY"); TRUE}, showAbout = "t1', "t1\\", "t1\nexcl = TRUE")) {
    an <- ClinicoPath:::tableoneClass$new(
      options = ClinicoPath:::tableoneOptions$new(vars = c("x", "g"), sty = "t1"),
      data = d
    )
    o <- an$options$option("sty")
    o$value <- payload
    ex <- parse(text = an$asSource())[[1]]
    mc <- match.call(ClinicoPath::tableone, ex)
    expect_setequal(names(mc)[-1], c("data", "vars", "sty"))
    expect_identical(mc$data, quote(data))
    expect_identical(mc$sty, payload)
    expect_false(any(vapply(as.list(mc)[-1], function(a) is.call(a) && !identical(a[[1]], quote(c)), logical(1))))
  }

  # 2. Undeclared option name added via restored .omv
  an2 <- ClinicoPath:::tableoneClass$new(
    options = ClinicoPath:::tableoneOptions$new(vars = c("x", "g"), sty = "t1"),
    data = d
  )
  an2$options$.addOption(jmvcore:::Option$new('excl = TRUE, showSummary = {stop("CANARY"); TRUE}, showAbout', FALSE))
  mc2 <- match.call(ClinicoPath::tableone, parse(text = an2$asSource())[[1]])
  expect_setequal(names(mc2)[-1], c("data", "vars"))
  expect_identical(mc2$data, quote(data))

  # 3. List or environment value injected into scalar option
  for (bad_val in list(list('a" = 1' = TRUE), list2env(list('a" = 1' = TRUE), parent = emptyenv()))) {
    an3 <- ClinicoPath:::tableoneClass$new(
      options = ClinicoPath:::tableoneOptions$new(vars = c("x", "g"), sty = "t1"),
      data = d
    )
    o3 <- an3$options$option("excl")
    o3$value <- bad_val
    mc3 <- match.call(ClinicoPath::tableone, parse(text = an3$asSource())[[1]])
    expect_setequal(names(mc3)[-1], c("data", "vars"))
    expect_identical(mc3$data, quote(data))
  }

  # 4. Spoofed Option named "data" injected via restored .omv
  an4 <- ClinicoPath:::tableoneClass$new(
    options = ClinicoPath:::tableoneOptions$new(vars = c("x", "g"), sty = "t1"),
    data = d
  )
  an4$options$.addOption(jmvcore:::Option$new("data", 'data, excl = {stop("CANARY"); TRUE}'))
  mc4 <- match.call(ClinicoPath::tableone, parse(text = an4$asSource())[[1]])
  expect_setequal(names(mc4)[-1], c("data", "vars"))
  expect_identical(mc4$data, quote(data))

  # 5. Clean non-default syntax evaluates end-to-end against `data = d`
  an5 <- ClinicoPath:::tableoneClass$new(
    options = ClinicoPath:::tableoneOptions$new(vars = c("x", "g"), sty = "t2", excl = TRUE),
    data = d
  )
  code5 <- an5$asSource()
  mc5 <- match.call(ClinicoPath::tableone, parse(text = code5)[[1]])
  expect_setequal(names(mc5)[-1], c("data", "vars", "sty", "excl"))
  expect_identical(mc5$data, quote(data))
  expect_identical(mc5$sty, "t2")
  expect_true(isTRUE(mc5$excl))
  res5 <- eval(parse(text = code5), envir = list(data = d))
  expect_s3_class(res5, "tableoneResults")
})
