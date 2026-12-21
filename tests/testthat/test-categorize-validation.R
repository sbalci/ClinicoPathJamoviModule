# Validation regression tests for categorize()
# Generated from /validate-function categorize depth=exhaustive (2026-12-16).
# All 14 findings (VAL-categorize-01..14) and MC-1..MC-5 have been repaired and
# all regression tests are now live.

library(testthat)

.val_pkg <- function() {
  desc_candidates <- c(
    file.path("..", "..", "DESCRIPTION"),
    "DESCRIPTION"
  )
  for (p in desc_candidates) {
    if (file.exists(p)) {
      return(unname(read.dcf(p, fields = "Package")[1L, 1L]))
    }
  }
  pkg <- testthat::testing_package()
  if (nzchar(pkg)) return(pkg)
  stop("Unable to resolve package namespace for validation tests.")
}

.val_fn <- function(name) {
  get(name, envir = asNamespace(.val_pkg()), inherits = FALSE)
}

.val_strip <- function(h) {
  if (is.null(h) || length(h) == 0L) return("")
  gsub("[[:space:]]+", " ", trimws(gsub("<[^>]*>", " ", as.character(h))))
}

.val_unescape <- function(h) {
  h <- gsub("<[^>]*>", "", as.character(h))
  ents <- c("&lt;" = "<", "&gt;" = ">", "&quot;" = "\"",
            "&#39;" = "'", "&amp;" = "&")
  for (e in names(ents)) h <- gsub(e, ents[[e]], h, fixed = TRUE)
  h
}

.val_run_internal <- function(data, addtodata = FALSE, ...) {
  opts <- .val_fn("categorizeOptions")$new(...)
  if (isTRUE(addtodata)) {
    oo <- opts$option("addtodata")
    oo$value <- list(value = TRUE)
  }
  an <- .val_fn("categorizeClass")$new(options = opts, data = data)
  an$run()
  an
}

.val_quiet <- function(expr) suppressWarnings(suppressMessages(force(expr)))

# ============================================================================
# LIVE PASS TESTS (one test_that per verified claim)
# ============================================================================

test_that("C01: equal-width breaks match closed-form min + j/k*(max-min)", {
  # Oracle: exact arithmetic on D_tiny (10..60), datasets::faithful$eruptions, survival::lung$wt.loss
  categorize_fn <- .val_fn("categorize")
  d_tiny <- data.frame("Ki-67 (%)" = c(10, 10, 15, 20, 20, 25, 30, 40, 50, 60, NA, Inf), check.names = FALSE)
  r1 <- .val_quiet(categorize_fn(data = d_tiny, var = "Ki-67 (%)", method = "equal", nbins = 4, showplot = FALSE))
  expect_equal(r1$breakpointsTable$asDF$value, c(10, 22.5, 35, 47.5, 60), tolerance = 1e-12)

  r2 <- .val_quiet(categorize_fn(data = data.frame(eruptions = datasets::faithful$eruptions),
                                 var = "eruptions", method = "equal", nbins = 4, showplot = FALSE))
  expect_equal(r2$breakpointsTable$asDF$value, c(1.6, 2.475, 3.35, 4.225, 5.1), tolerance = 1e-12)
  expect_equal(r2$freqTable$asDF$n, c(91L, 10L, 65L, 106L))

  skip_if_not_installed("survival")
  r3 <- .val_quiet(categorize_fn(data = data.frame(wt_loss = survival::lung$wt.loss),
                                 var = "wt_loss", method = "equal", nbins = 4, showplot = FALSE))
  expect_equal(r3$breakpointsTable$asDF$value, c(-24, -1, 22, 45, 68), tolerance = 1e-12)
  expect_equal(r3$freqTable$asDF$n, c(27L, 152L, 31L, 4L, 14L))
})

test_that("C02: quantile breaks match independent Hyndman-Fan Type 7 formula", {
  # Oracle: blinded Python numpy.quantile(method='linear') / closed-form h=(n-1)*p+1 on D_tiny, faithful, lung, histopathology
  categorize_fn <- .val_fn("categorize")
  d_tiny <- data.frame(x = c(10, 10, 15, 20, 20, 25, 30, 40, 50, 60, NA, Inf))
  r1 <- .val_quiet(categorize_fn(data = d_tiny, var = "x", method = "quantile", nbins = 4, showplot = FALSE))
  expect_equal(r1$breakpointsTable$asDF$value, c(10, 16.25, 22.5, 37.5, 60), tolerance = 1e-12)
  expect_equal(r1$freqTable$asDF$n[1:4], c(3L, 2L, 2L, 3L))

  r2 <- .val_quiet(categorize_fn(data = data.frame(e = datasets::faithful$eruptions),
                                 var = "e", method = "quantile", nbins = 4, showplot = FALSE))
  expect_equal(r2$breakpointsTable$asDF$value, c(1.6, 2.16275, 4.0, 4.45425, 5.1), tolerance = 1e-12)
  expect_equal(r2$freqTable$asDF$n, c(68L, 72L, 64L, 68L))

  r3 <- .val_quiet(categorize_fn(data = ClinicoPath::histopathology, var = "Age",
                                 method = "quantile", nbins = 4, showplot = FALSE))
  expect_equal(r3$breakpointsTable$asDF$value, c(25, 38, 49, 62, 73), tolerance = 1e-12)
  expect_equal(r3$freqTable$asDF$n, c(67L, 58L, 68L, 56L, 1L))
})

test_that("C03: manual breaks with extension preserve user thresholds and span data", {
  # Oracle: exact sorted union with min/max extension on D_tiny and bundled categorize_test$ki67_index & psa_level
  categorize_fn <- .val_fn("categorize")
  d_tiny <- data.frame(x = c(10, 10, 15, 20, 20, 25, 30, 40, 50, 60, NA, Inf))
  r1 <- .val_quiet(categorize_fn(data = d_tiny, var = "x", method = "manual",
                                 breaks = "40, 20, 20", excludeoutofrange = FALSE, showplot = FALSE))
  expect_equal(r1$breakpointsTable$asDF$value, c(10, 20, 40, 60), tolerance = 1e-12)
  expect_equal(r1$freqTable$asDF$n[1:3], c(5L, 3L, 2L))

  r2 <- .val_quiet(categorize_fn(data = ClinicoPath::categorize_test, var = "psa_level",
                                 method = "manual", breaks = "4, 10, 20", showplot = FALSE))
  expect_equal(r2$breakpointsTable$asDF$value, c(0.26, 4, 10, 20, 57.66), tolerance = 1e-12)
  expect_equal(r2$freqTable$asDF$n, c(95L, 58L, 20L, 11L, 16L))
})

test_that("C04: manual breaks with excludeoutofrange=TRUE keep exact breaks and exclude tails", {
  # Oracle: direct inequality counts on D_tiny, faithful, survival::lung$wt.loss
  categorize_fn <- .val_fn("categorize")
  d_tiny <- data.frame(x = c(10, 10, 15, 20, 20, 25, 30, 40, 50, 60, NA, Inf))
  r1 <- .val_quiet(categorize_fn(data = d_tiny, var = "x", method = "manual",
                                 breaks = "20, 40", excludeoutofrange = TRUE, showplot = FALSE))
  expect_equal(r1$breakpointsTable$asDF$value, c(20, 40), tolerance = 1e-12)
  ft1 <- r1$freqTable$asDF
  expect_equal(ft1$n[1L], 5L)
  expect_equal(ft1$n[ft1$category == "Missing"], 2L)
  expect_equal(ft1$n[ft1$category == "Out of range"], 5L)

  skip_if_not_installed("survival")
  r2 <- .val_quiet(categorize_fn(data = data.frame(wt_loss = survival::lung$wt.loss),
                                 var = "wt_loss", method = "manual", breaks = "0, 10, 20",
                                 excludeoutofrange = TRUE, excl = FALSE, showplot = FALSE))
  expect_equal(r2$breakpointsTable$asDF$value, c(0, 10, 20), tolerance = 1e-12)
  expect_equal(r2$freqTable$asDF$n, c(107L, 44L, 14L, 63L))
})

test_that("C05: meansd breaks match exact sample mean +/- k*sd and drop out-of-range bounds", {
  # Oracle: exact closed-form sqrt(290) on D_tiny and blinded Python Decimal on faithful & categorize_test$crp
  categorize_fn <- .val_fn("categorize")
  d_tiny <- data.frame(x = c(10, 10, 15, 20, 20, 25, 30, 40, 50, 60, NA, Inf))
  r1 <- .val_quiet(categorize_fn(data = d_tiny, var = "x", method = "meansd", sdmult = 1, showplot = FALSE))
  expect_equal(r1$breakpointsTable$asDF$value,
               c(10, 28 - sqrt(290), 28, 28 + sqrt(290), 60), tolerance = 1e-10)
  expect_equal(r1$freqTable$asDF$n[1:4], c(2L, 4L, 2L, 2L))

  r2 <- .val_quiet(categorize_fn(data = d_tiny, var = "x", method = "meansd", sdmult = 2, showplot = FALSE))
  expect_equal(r2$breakpointsTable$asDF$value, c(10, 28, 60), tolerance = 1e-12)
  expect_equal(r2$freqTable$asDF$n[1:2], c(6L, 4L))

  r3 <- .val_quiet(categorize_fn(data = ClinicoPath::categorize_test, var = "crp",
                                 method = "meansd", sdmult = 1, showplot = FALSE))
  expect_equal(r3$breakpointsTable$asDF$value,
               c(0.1, 13.702, 42.024498399291851, 200), tolerance = 1e-10)
  expect_equal(r3$freqTable$asDF$n, c(160L, 22L, 18L))
})

test_that("C06: median split matches exact min/median/max and refuses tied extremes", {
  # Oracle: exact medians on D_tiny (22.5), faithful (4.0), and tied-extreme refusal
  categorize_fn <- .val_fn("categorize")
  d_tiny <- data.frame(x = c(10, 10, 15, 20, 20, 25, 30, 40, 50, 60, NA, Inf))
  r1 <- .val_quiet(categorize_fn(data = d_tiny, var = "x", method = "median", showplot = FALSE))
  expect_equal(r1$breakpointsTable$asDF$value, c(10, 22.5, 60), tolerance = 1e-12)
  expect_equal(r1$freqTable$asDF$n[1:2], c(5L, 5L))

  r_min <- .val_quiet(categorize_fn(data = data.frame(x = c(rep(0, 7), 1, 2, 3)),
                                    var = "x", method = "median", showplot = FALSE))
  expect_equal(r_min$freqTable$rowCount, 0L)
  expect_match(.val_strip(.native_notice_text(r_min)), "equals the minimum")

  r_max <- .val_quiet(categorize_fn(data = data.frame(x = c(1, 2, 3, rep(10, 7))),
                                    var = "x", method = "median", showplot = FALSE))
  expect_equal(r_max$freqTable$rowCount, 0L)
  expect_match(.val_strip(.native_notice_text(r_max)), "equals the maximum")
})

test_that("C07: jenks exact breaks match independent Fisher-Jenks DP when nbins < n_unique", {
  # Oracle: blinded exact Python DP & rational brute-force on D_jenks_tiny, faithful, lung, histopathology, crp, ki67
  skip_if_not_installed("classInt")
  categorize_fn <- .val_fn("categorize")
  d_j <- data.frame(x = c(1, 2, 2, 3, 20, 21, 22, 100, 102, 105))
  r3 <- .val_quiet(categorize_fn(data = d_j, var = "x", method = "jenks", nbins = 3, showplot = FALSE))
  expect_equal(r3$breakpointsTable$asDF$value, c(1, 11.5, 61, 105), tolerance = 1e-12)
  expect_equal(r3$freqTable$asDF$n, c(4L, 3L, 3L))

  r_f <- .val_quiet(categorize_fn(data = data.frame(e = datasets::faithful$eruptions),
                                  var = "e", method = "jenks", nbins = 4, showplot = FALSE))
  expect_equal(r_f$breakpointsTable$asDF$value, c(1.6, 2.7165, 3.792, 4.3915, 5.1), tolerance = 1e-10)
  expect_equal(r_f$freqTable$asDF$n, c(94L, 24L, 76L, 78L))

  r_c <- .val_quiet(categorize_fn(data = ClinicoPath::categorize_test, var = "crp",
                                  method = "jenks", nbins = 4, showplot = FALSE))
  expect_equal(r_c$breakpointsTable$asDF$value, c(0.1, 8.9, 35.7, 116.4, 200), tolerance = 1e-10)
  expect_equal(r_c$freqTable$asDF$n, c(132L, 48L, 16L, 4L))
})

test_that("C08: jenks large-N (>20000) continuous data is seed-reproducible and restores .Random.seed", {
  # Oracle: determinism + RNG restoration + seed footnote on n=25000 unique continuous values
  skip_if_not_installed("classInt")
  categorize_fn <- .val_fn("categorize")
  set.seed(777)
  d25k <- data.frame(x = rnorm(25000, 50, 10))
  set.seed(9999)
  rng_before <- get(".Random.seed", envir = globalenv())
  r1 <- .val_quiet(categorize_fn(data = d25k, var = "x", method = "jenks", nbins = 4, seed = 20240101, showplot = FALSE))
  rng_after <- get(".Random.seed", envir = globalenv())
  r2 <- .val_quiet(categorize_fn(data = d25k, var = "x", method = "jenks", nbins = 4, seed = 20240101, showplot = FALSE))
  r3 <- .val_quiet(categorize_fn(data = d25k, var = "x", method = "jenks", nbins = 4, seed = 12345, showplot = FALSE))
  expect_identical(rng_before, rng_after)
  expect_identical(r1$breakpointsTable$asDF$value, r2$breakpointsTable$asDF$value)
  expect_false(isTRUE(all.equal(r1$breakpointsTable$asDF$value, r3$breakpointsTable$asDF$value)))
  expect_match(r3$breakpointsTable$notes[["seed"]]$note, "12345")
})

test_that("C09: interval closure options (rightclosed x includelowest) classify exact boundary values", {
  # Oracle: direct inequality membership on exact hits at 10, 20, 40, 60 and clinical Ki-67 14/20
  categorize_fn <- .val_fn("categorize")
  d_ki <- data.frame(ki67 = c(5, 13.9, 14, 14, 19.9, 20, 20, 20.1, 50))
  r_rc <- .val_quiet(categorize_fn(data = d_ki, var = "ki67", method = "manual", breaks = "14, 20",
                                   rightclosed = TRUE, includelowest = TRUE, showplot = FALSE))
  r_lc <- .val_quiet(categorize_fn(data = d_ki, var = "ki67", method = "manual", breaks = "14, 20",
                                   rightclosed = FALSE, includelowest = TRUE, showplot = FALSE))
  expect_equal(r_rc$freqTable$asDF$n, c(4L, 3L, 2L))
  expect_equal(r_lc$freqTable$asDF$n, c(2L, 3L, 4L))

  d_tiny <- data.frame(x = c(10, 10, 15, 20, 20, 25, 30, 40, 50, 60, NA, Inf))
  r_tf <- .val_quiet(categorize_fn(data = d_tiny, var = "x", method = "manual", breaks = "20, 40",
                                   rightclosed = TRUE, includelowest = FALSE, showplot = FALSE))
  r_ff <- .val_quiet(categorize_fn(data = d_tiny, var = "x", method = "manual", breaks = "20, 40",
                                   rightclosed = FALSE, includelowest = FALSE, showplot = FALSE))
  expect_equal(r_tf$freqTable$asDF$n[1:3], c(3L, 3L, 2L))
  expect_equal(r_ff$freqTable$asDF$n[1:3], c(3L, 4L, 2L))
})

test_that("C10-C13: excl=TRUE vs excl=FALSE denominators, cumPercent, and Missing/OOR separation", {
  # Oracle: exact rational ratios on D_tiny (n_total=12, n_miss=2, manual 20..40 oor=5) and 0-valid case
  categorize_fn <- .val_fn("categorize")
  d_tiny <- data.frame(x = c(10, 10, 15, 20, 20, 25, 30, 40, 50, 60, NA, Inf))
  r_ex <- .val_quiet(categorize_fn(data = d_tiny, var = "x", method = "manual", breaks = "20, 40",
                                   excludeoutofrange = TRUE, excl = TRUE, showplot = FALSE))
  ft_ex <- r_ex$freqTable$asDF
  expect_equal(ft_ex$percent[1L], 1.0, tolerance = 1e-12)
  expect_equal(ft_ex$cumPercent[1L], 1.0, tolerance = 1e-12)
  expect_true(all(is.na(ft_ex$percent[2:3]) & !is.nan(ft_ex$percent[2:3])))

  r_in <- .val_quiet(categorize_fn(data = d_tiny, var = "x", method = "manual", breaks = "20, 40",
                                   excludeoutofrange = TRUE, excl = FALSE, showplot = FALSE))
  ft_in <- r_in$freqTable$asDF
  expect_equal(ft_in$percent, c(5, 2, 5) / 12, tolerance = 1e-12)
  expect_equal(ft_in$cumPercent[1L], 5 / 12, tolerance = 1e-12)
  expect_true(all(is.na(ft_in$cumPercent[2:3]) & !is.nan(ft_in$cumPercent[2:3])))

  # Zero valid observations must not produce NaN
  r_z <- .val_quiet(categorize_fn(data = data.frame(x = 1:10), var = "x", method = "manual",
                                  breaks = "100, 200", excludeoutofrange = TRUE, excl = TRUE, showplot = FALSE))
  expect_false(any(is.nan(r_z$freqTable$asDF$percent)))
  expect_false(any(is.nan(r_z$freqTable$asDF$cumPercent)))
})

test_that("C16: summaryText reports exact counts and 4-sig-fig descriptives on finite values", {
  # Oracle: exact hand arithmetic on D_tiny (N=12, valid=10, missing=2, range=10-60, mean=28, med=22.5, sd=sqrt(290))
  categorize_fn <- .val_fn("categorize")
  d_tiny <- data.frame("Ki-67 (%)" = c(10, 10, 15, 20, 20, 25, 30, 40, 50, 60, NA, Inf), check.names = FALSE)
  r <- .val_quiet(categorize_fn(data = d_tiny, var = "Ki-67 (%)", method = "equal", nbins = 4, showplot = FALSE))
  st <- .val_strip(r$summaryText$content)
  expect_match(st, "N \\(total\\): 12")
  expect_match(st, "N \\(valid\\): 10")
  expect_match(st, "N \\(missing\\): 2")
  expect_match(st, "Range: 10 - 60")
  expect_match(st, "Mean: 28")
  expect_match(st, "Median: 22.5")
  expect_match(st, paste0("SD: ", signif(sqrt(290), 4)))
})

test_that("C17: addtodata preserves filtered .rowNums, ordered measureType, title, and level order", {
  # Oracle: jamovi filter alignment invariant (filtered rows 21..50 must carry .rowNums == 21:50)
  d_full <- data.frame(Age = seq(20, 80, length.out = 50))
  d_filt <- d_full[-(1:20), , drop = FALSE]
  an <- .val_run_internal(data = d_filt, addtodata = TRUE, var = "Age", method = "quantile",
                          nbins = 4, labels = "semantic", ordered = TRUE,
                          newvarname = "Age_Quartile", showplot = FALSE)
  p <- an$results$addtodata$.__enclos_env__$private
  expect_equal(p$.rowNums, 21:50)
  expect_true(is.ordered(p$.values[[1]]))
  expect_identical(p$.measureTypes[1], "ordinal")
  expect_identical(p$.titles[1], "Age_Quartile")
  expect_identical(levels(p$.values[[1]]), c("Low", "Medium-Low", "Medium-High", "High"))
})

test_that("C18: exported R code executes in clean Rscript --vanilla and matches table counts", {
  # Oracle: fresh-process parity for equal (Unicode column), manual excludeOOR, and meansd lower-drop
  categorize_fn <- .val_fn("categorize")
  d_u <- data.frame("ya\u015f / score" = c(10, 10, 15, 20, 20, 25, 30, 40, 50, 60, NA, Inf), check.names = FALSE)
  r <- .val_quiet(categorize_fn(data = d_u, var = "ya\u015f / score", method = "equal",
                                nbins = 4, showcode = TRUE, showplot = FALSE))
  code <- .val_unescape(r$rcode$content)
  rds_in <- tempfile(fileext = ".rds")
  rds_out <- tempfile(fileext = ".rds")
  rf <- tempfile(fileext = ".R")
  on.exit(unlink(c(rds_in, rds_out, rf)), add = TRUE)
  saveRDS(d_u, rds_in)
  writeLines(paste0(
    "data <- readRDS(", deparse(rds_in), ")\n",
    code, "\n",
    "v <- data[['ya\u015f / score_cat']]\n",
    "saveRDS(list(breaks = breaks, counts = as.integer(table(v, useNA = 'no')), ",
    "levels = levels(v), ordered = is.ordered(v)), ", deparse(rds_out), ")\n"
  ), rf, useBytes = TRUE)
  expect_identical(system2("Rscript", c("--vanilla", rf), stdout = FALSE, stderr = FALSE), 0L)
  got <- readRDS(rds_out)
  ft <- r$freqTable$asDF
  vr <- ft$category != "Missing"
  expect_equal(got$breaks, r$breakpointsTable$asDF$value, tolerance = 1e-12)
  expect_equal(got$counts, ft$n[vr])
  expect_identical(got$levels, ft$category[vr])
  expect_true(got$ordered)
})

test_that("C19: distribution plot state matches breakpoints and jamovi redraw handles NULL vs restored data", {
  # Oracle: cross-output plot state parity and jamovi requiresData redraw contract
  d_tiny <- data.frame(x = c(10, 10, 15, 20, 20, 25, 30, 40, 50, 60, NA, Inf))
  an <- .val_run_internal(data = d_tiny, var = "x", method = "equal", nbins = 4, showplot = TRUE)
  expect_equal(an$results$plot$state$breaks, an$results$breakpointsTable$asDF$value, tolerance = 1e-12)

  png_f <- tempfile(fileext = ".png")
  on.exit(unlink(png_f), add = TRUE)
  an$results$plot$saveAs(png_f)
  expect_true(file.exists(png_f) && file.info(png_f)$size > 1000)

  saved_state <- an$results$plot$state
  an$.__enclos_env__$private$.data <- NULL
  an$results$plot$setState(saved_state)
  expect_false(isTRUE(an$.__enclos_env__$private$.plot(an$results$plot, ggplot2::theme_bw(), list())))
})

test_that("C20-C29, C31, C36: metamorphic invariants, degenerate refusals, and guard boundaries", {
  # Oracle: metamorphic permutation/affine/reflection invariants and exact boundary threshold -1/0/+1 checks
  categorize_fn <- .val_fn("categorize")
  set.seed(2026)
  d0 <- data.frame(v = c(3.2, 1.5, 8.9, 4.4, 2.1, 12.6, 5.5, 7.8, 9.0, 15.3, NA, 6.2))
  r0 <- .val_quiet(categorize_fn(data = d0, var = "v", method = "equal", nbins = 3, showplot = FALSE))
  rp <- .val_quiet(categorize_fn(data = d0[sample(nrow(d0)), , drop = FALSE], var = "v", method = "equal", nbins = 3, showplot = FALSE))
  expect_equal(rp$breakpointsTable$asDF$value, r0$breakpointsTable$asDF$value, tolerance = 1e-12)
  expect_equal(rp$freqTable$asDF$n, r0$freqTable$asDF$n)

  # Jamovi integer-valued nominal factor with 'values' attribute is categorized on its recorded
  # values, never silently coerced to level codes: the break points span 10..40, not 1..4
  f_nom <- factor(c("10", "20", "30", "40"))
  attr(f_nom, "values") <- c(10L, 20L, 30L, 40L)
  r_nom <- .val_quiet(categorize_fn(data = data.frame(x = f_nom), var = "x", showplot = FALSE))
  expect_equal(range(r_nom$breakpointsTable$asDF$value), c(10, 40))
  expect_equal(sum(r_nom$freqTable$asDF$n), 4)
  expect_false(grepl("not numeric", .val_strip(.native_notice_text(r_nom))))

  # Missingness > 20% strict boundary: 20/100 off, 21/100 on
  r_m20 <- .val_quiet(categorize_fn(data = data.frame(x = c(1:80, rep(NA_real_, 20))), var = "x", method = "equal", nbins = 2, showplot = FALSE))
  r_m21 <- .val_quiet(categorize_fn(data = data.frame(x = c(1:79, rep(NA_real_, 21))), var = "x", method = "equal", nbins = 2, showplot = FALSE))
  expect_false(grepl("Missing values:", .val_strip(.native_notice_text(r_m20))))
  expect_true(grepl("Missing values:", .val_strip(.native_notice_text(r_m21))))

  # Bin imbalance > 70% strict boundary: 70/100 off, 71/100 on
  r_i70 <- .val_quiet(categorize_fn(data = data.frame(x = c(rep(1, 70), rep(10, 30))), var = "x", method = "manual", breaks = "5", showplot = FALSE))
  r_i71 <- .val_quiet(categorize_fn(data = data.frame(x = c(rep(1, 71), rep(10, 29))), var = "x", method = "manual", breaks = "5", showplot = FALSE))
  expect_false(grepl("Severe bin imbalance:", .val_strip(.native_notice_text(r_i70))))
  expect_true(grepl("Severe bin imbalance:", .val_strip(.native_notice_text(r_i71))))

  # Tukey 3*IQR extreme outlier strict > boundary (Q1=10, Q3=20, IQR=10, fence=50)
  r_o50 <- .val_quiet(categorize_fn(data = data.frame(x = c(rep(10, 50), rep(20, 49), 50.0)), var = "x", method = "meansd", showplot = FALSE))
  r_o51 <- .val_quiet(categorize_fn(data = data.frame(x = c(rep(10, 50), rep(20, 49), 50.1)), var = "x", method = "meansd", showplot = FALSE))
  expect_false(grepl("Outlier sensitivity:", .val_strip(.native_notice_text(r_o50))))
  expect_true(grepl("Outlier sensitivity:", .val_strip(.native_notice_text(r_o51))))
})

# ============================================================================
# REGRESSION TESTS FOR REPAIRED FINDINGS (VAL-categorize-01..14) & MC-1..MC-5
# ============================================================================

test_that("C14 (VAL-categorize-01): displayed range preserves exact manual cut-off 1.25 without half-even rounding to 1.2", {
  # Oracle: exact manual cut-off 1.25 must not display upper bound < 1.24 in bin 1
  categorize_fn <- .val_fn("categorize")
  d <- data.frame(x = c(0, 0.5, 1.24, 1.26, 5, 10, 15, 20))
  r <- .val_quiet(categorize_fn(data = d, var = "x", method = "manual", breaks = "1.25, 10", showplot = FALSE))
  ft <- r$freqTable$asDF
  rng1_hi <- as.numeric(trimws(strsplit(substring(ft$range[1], 2, nchar(ft$range[1]) - 1), ",")[[1]][2]))
  expect_equal(rng1_hi, 1.25, tolerance = 1e-8)
})

test_that("C08 (VAL-categorize-02): jenks >20000 notice and seed note reflect classInt unique-value sampling", {
  # Oracle: classInt::classIntervals uses nobs = length(unique(var)) and nsamp = min(ceiling(0.1*nobs), 3000L)
  skip_if_not_installed("classInt")
  categorize_fn <- .val_fn("categorize")
  set.seed(777)
  r_tied <- .val_quiet(categorize_fn(data = data.frame(x = sample(1:100, 25000, replace = TRUE)),
                                     var = "x", method = "jenks", nbins = 4, showplot = FALSE))
  expect_false(grepl("random subsample", .val_strip(.native_notice_text(r_tied))))
  expect_null(r_tied$breakpointsTable$notes[["seed"]])

  r_5k <- .val_quiet(categorize_fn(data = data.frame(x = sample(rep(1:5000, each = 5L))),
                                   var = "x", method = "jenks", nbins = 4, showplot = FALSE))
  expect_match(.val_strip(.native_notice_text(r_5k)), "random subsample of 500 values")
})

test_that("C07 (VAL-categorize-03): jenks with nbins >= length(unique(x)) does not emit out-of-range/negative outer breaks", {
  # Oracle: computed outer breaks must stay within [min(x), max(x)] and emit explicit warning
  skip_if_not_installed("classInt")
  categorize_fn <- .val_fn("categorize")
  r_ecog <- .val_quiet(categorize_fn(data = data.frame(ecog = ClinicoPath::categorize_test$ecog_score),
                                     var = "ecog", method = "jenks", nbins = 5, showplot = FALSE))
  br <- r_ecog$breakpointsTable$asDF$value
  expect_gte(min(br), 0)
  expect_lte(max(br), 4)
  expect_equal(br, c(0, 0.5, 1.5, 2.5, 3.5, 4), tolerance = 1e-12)
  expect_match(.val_strip(.native_notice_text(r_ecog)), "did not cluster the data")
})

test_that("C15 (VAL-categorize-04): custom labels reject blank elements like 'Low, , High'", {
  # Oracle: every category label must be non-NA and non-empty
  categorize_fn <- .val_fn("categorize")
  r <- .val_quiet(categorize_fn(data = data.frame(x = 1:30), var = "x", method = "equal",
                                nbins = 3, labels = "custom", customlabels = "Low, , High", showplot = FALSE))
  cats <- r$freqTable$asDF$category
  expect_true(all(!is.na(cats) & nzchar(trimws(cats))))
  expect_match(.val_strip(.native_notice_text(r)), "empty entries")
})

test_that("C15 (VAL-categorize-05): semantic labels handle k=1 without 'Very Low' and k=6 symmetrically", {
  # Oracle: semantic label scale symmetry and single-bin neutrality
  categorize_fn <- .val_fn("categorize")
  d <- data.frame(x = seq(0, 100, length.out = 60))
  sem1 <- .val_quiet(categorize_fn(data = d, var = "x", method = "manual", breaks = "0, 100",
                                   labels = "semantic", showplot = FALSE))$freqTable$asDF$category
  expect_false(identical(sem1, "Very Low"))
  sem6 <- .val_quiet(categorize_fn(data = d, var = "x", method = "equal", nbins = 6,
                                   labels = "semantic", showplot = FALSE))$freqTable$asDF$category
  expect_true(identical(sem6[1], "Very Low") && identical(sem6[6], "Very High"))
  expect_identical(sem6, c("Very Low", "Low", "Medium-Low", "Medium-High", "High", "Very High"))
})

test_that("C17 (VAL-categorize-06): reused analysis clears stale addtodata Output on invalid rerun", {
  # Oracle: invalid rerun must clear all prior results including Output column
  an <- .val_run_internal(data = data.frame(x = 1:10), addtodata = TRUE, var = "x", method = "equal", nbins = 2)
  expect_true(an$results$addtodata$isFilled())
  an$.__enclos_env__$private$.data <- data.frame(x = rep(5, 10))
  an$.__enclos_env__$private$.init()
  an$.__enclos_env__$private$.run()
  expect_true(an$results$addtodata$isNotFilled())
  # And recovers cleanly when valid data return
  an$.__enclos_env__$private$.data <- data.frame(x = 1:10)
  an$.__enclos_env__$private$.init()
  an$.__enclos_env__$private$.run()
  expect_true(an$results$addtodata$isFilled())
})

test_that("C23 (VAL-categorize-07): outOfRange notice % agrees with freqTable % or states denominator under excl=FALSE", {
  # Oracle: cross-output percentage consistency on N=100 (20 NA, 60 in-range, 20 OOR)
  categorize_fn <- .val_fn("categorize")
  d <- data.frame(x = c(rep(NA_real_, 20), 1:10, seq(21, 80, length.out = 60), 81:90))
  r <- .val_quiet(categorize_fn(data = d, var = "x", method = "manual", breaks = "20, 80",
                                excludeoutofrange = TRUE, excl = FALSE, showplot = FALSE))
  txt <- .val_strip(.native_notice_text(r))
  expect_true(grepl("\\(20%\\)|non-missing|valid", txt, ignore.case = TRUE))
})

test_that("C25 (VAL-categorize-08): smallBins guard matches its stated strict 'under 2%' inequality", {
  # Oracle: exact threshold check at 10/500 = 2.0%
  categorize_fn <- .val_fn("categorize")
  d <- data.frame(x = c(rep(1, 10), rep(10, 490)))
  r <- .val_quiet(categorize_fn(data = d, var = "x", method = "manual", breaks = "5", showplot = FALSE))
  expect_false(grepl("Small bins detected:", .val_strip(.native_notice_text(r))))
})

test_that("C30 (VAL-categorize-09): custom label fallback notice matches actual Category 1..k labels", {
  # Oracle: notice description must match actual fallback labels emitted by .generateLabels()
  categorize_fn <- .val_fn("categorize")
  r <- .val_quiet(categorize_fn(data = data.frame(x = 1:30), var = "x", method = "equal",
                                nbins = 3, labels = "custom", customlabels = "Low, High", showplot = FALSE))
  txt <- .val_strip(.native_notice_text(r))
  cats <- r$freqTable$asDF$category
  expect_true(if (grepl("Using numbered labels", txt)) identical(cats, c("1", "2", "3")) else grepl("Category 1", txt))
})

test_that("C32 (VAL-categorize-10): plot and rcode are hidden when var is unset", {
  # Oracle: result items with no output under var=NULL must have visible == FALSE
  categorize_fn <- .val_fn("categorize")
  r <- .val_quiet(categorize_fn(var = NULL))
  expect_false(r$plot$visible)
  expect_false(r$rcode$visible)
})

test_that("C17 (VAL-categorize-11): addtodata handles non-integer character rownames without NA .rowNums", {
  # Oracle: non-integer programmatic rownames should fall back to 1:nrow(data) rather than NA_integer_
  d <- data.frame(Age = seq(20, 80, length.out = 10), row.names = paste0("P", 1:10))
  an <- .val_run_internal(data = d, addtodata = TRUE, var = "Age", method = "equal", nbins = 2, showplot = FALSE)
  rn <- an$results$addtodata$.__enclos_env__$private$.rowNums
  expect_equal(rn, seq_len(nrow(d)))
})

test_that("C05/C20 (VAL-categorize-12): extreme scales 1e-200 and 1e200 do not underflow/overflow sd()", {
  # Oracle: scale-invariant variability and SD bounds on seq(1, 5) * 1e-200 and 1e200
  categorize_fn <- .val_fn("categorize")
  r_lo <- .val_quiet(categorize_fn(data = data.frame(x = (1:5) * 1e-200), var = "x", method = "equal", nbins = 4, showplot = FALSE))
  expect_equal(r_lo$freqTable$rowCount, 4L)
  r_hi <- .val_quiet(categorize_fn(data = data.frame(x = (1:5) * 1e200), var = "x", method = "meansd", sdmult = 1, showplot = FALSE))
  expect_equal(nrow(r_hi$breakpointsTable$asDF), 5L)
})

test_that("C30 (VAL-categorize-13): mixed decimal-comma manual breaks '2,5, 7.5' trigger parsed-breaks note", {
  # Oracle: comma followed immediately by digit without space should still echo parsed breaks
  categorize_fn <- .val_fn("categorize")
  r <- .val_quiet(categorize_fn(data = data.frame(x = seq(0, 10, by = 0.5)), var = "x",
                                method = "manual", breaks = "2,5, 7.5", showplot = FALSE))
  expect_match(.val_strip(.native_notice_text(r)), "were read as")
})

test_that("C34 (VAL-categorize-14): categorize refs match installed classInt year and omit unused questionr", {
  # Oracle: installed citation('classInt') year and actual backend package usage
  skip_if_not_installed("classInt")
  jamovi_dir <- testthat::test_path("..", "..", "jamovi")
  skip_if_not(dir.exists(jamovi_dir), "package source tree not available")
  refs <- yaml::read_yaml(file.path(jamovi_dir, "00refs.yaml"))$refs
  ry <- yaml::read_yaml(file.path(jamovi_dir, "categorize.r.yaml"))$refs
  expect_identical(as.character(refs$classInt$year), as.character(unclass(citation("classInt"))[[1]]$year))
  expect_false("questionr" %in% ry)
})

test_that("MC-1/MC-2/MC-5: quantile type-7 note, manual boundary-tie notice, and OOR plot shading", {
  # Oracle: method-choice disclosures and plot state$exclude_oor utilization
  categorize_fn <- .val_fn("categorize")
  r_q <- .val_quiet(categorize_fn(data = data.frame(x = 1:20), var = "x", method = "quantile", nbins = 4, showplot = FALSE))
  expect_match(r_q$breakpointsTable$notes[["method"]]$note, "Hyndman-Fan type 7")

  r_m <- .val_quiet(categorize_fn(data = data.frame(ki67 = c(5, 14, 20, 35)), var = "ki67",
                                  method = "manual", breaks = "14, 20", rightclosed = TRUE, showplot = FALSE))
  expect_match(.val_strip(.native_notice_text(r_m)), "Boundary ties: 2 observations equal.*lower interval")

  r_oor <- .val_quiet(categorize_fn(data = data.frame(x = 1:20), var = "x", method = "manual",
                                    breaks = "5, 15", excludeoutofrange = TRUE, showplot = TRUE))
  png_f <- tempfile(fileext = ".png")
  on.exit(unlink(png_f), add = TRUE)
  r_oor$plot$saveAs(png_f)
  expect_true(file.exists(png_f) && file.info(png_f)$size > 1000)
})

# =============================================================================
# Independent Review Remediation Regressions (F01 - F10, 2026-12-16)
# =============================================================================

test_that("F01: Fisher-Jenks is affine-invariant at high offsets, extreme scales, and 1e308 midpoints", {
  # Oracle: Fisher (1958) within-class SSE optimum is strictly invariant under positive affine maps
  skip_if_not_installed("classInt")
  categorize_fn <- .val_fn("categorize")
  x_jk <- c(1.0, 1.2, 1.5, 4.8, 5.0, 5.3, 5.5, 12.0, 12.4, 13.0, 13.1, 13.5)

  for (off in c(1e8, 1e9, 1e10)) {
    r <- .val_quiet(categorize_fn(data = data.frame(x = off + x_jk), var = "x",
                                  method = "jenks", nbins = 3, showplot = FALSE))
    expect_equal(r$freqTable$asDF$n, c(3L, 4L, 5L), info = paste("offset", off))
    expect_equal(r$breakpointsTable$asDF$value - off, c(1.0, 3.15, 8.75, 13.5),
                 tolerance = 1e-6, info = paste("offset", off))
  }

  for (sc in c(1e-200, 1e160)) {
    r <- .val_quiet(categorize_fn(data = data.frame(x = x_jk * sc), var = "x",
                                  method = "jenks", nbins = 3, showplot = FALSE))
    expect_equal(r$freqTable$asDF$n, c(3L, 4L, 5L), info = paste("scale", sc))
  }

  # Unique-value fallback midpoint must not overflow on c(1e308, 1.5e308)
  r_ovf <- .val_quiet(categorize_fn(data = data.frame(x = c(1e308, 1.5e308)), var = "x",
                                    method = "jenks", nbins = 2, showplot = FALSE))
  expect_equal(r_ovf$breakpointsTable$asDF$value, c(1e308, 1.25e308, 1.5e308), tolerance = 1e-8)
})

test_that("F02: freqTable blank numeric cells store '' (not NA_real_) to prevent ProtoBuf NaN", {
  # Oracle: jmvcore Cell$asProtoBuf writes double NaN for NA_real_; '' renders blank & reads as NA in $asDF
  categorize_fn <- .val_fn("categorize")
  data("histopathology", package = "ClinicoPath", envir = environment())
  r <- .val_quiet(categorize_fn(data = histopathology, var = "Age", method = "quantile",
                                nbins = 4, excl = TRUE, showplot = FALSE))
  cols <- r$freqTable$.__enclos_env__$private$.columns
  miss_idx <- which(r$freqTable$asDF$category == "Missing")
  expect_identical(cols$percent$.__enclos_env__$private$.cells[[miss_idx]]$value, "")
  expect_identical(cols$cumPercent$.__enclos_env__$private$.cells[[miss_idx]]$value, "")
  expect_true(is.na(r$freqTable$asDF$percent[miss_idx]) && !is.nan(r$freqTable$asDF$percent[miss_idx]))

  r0 <- .val_quiet(categorize_fn(data = data.frame(x = 1:10), var = "x", method = "manual",
                                 breaks = "100, 200", excludeoutofrange = TRUE, excl = TRUE, showplot = FALSE))
  expect_identical(r0$freqTable$.__enclos_env__$private$.columns$percent$.__enclos_env__$private$.cells[[1]]$value, "")
})

test_that("F03: exported meansd R code executes cleanly in Rscript --vanilla at 1e200 and 1e-200", {
  # Oracle: R code snippet must reproduce backend categories without sd() overflow/underflow
  categorize_fn <- .val_fn("categorize")
  unescape <- function(h) {
    t <- gsub("<[^>]+>", "", h)
    t <- gsub("&lt;", "<", t, fixed = TRUE)
    t <- gsub("&gt;", ">", t, fixed = TRUE)
    t <- gsub("&amp;", "&", t, fixed = TRUE)
    t <- gsub("&quot;", "\"", t, fixed = TRUE)
    gsub("&#39;", "'", t, fixed = TRUE)
  }
  for (sc in c(1e200, 1e-200)) {
    d <- data.frame(x = (1:6) * sc)
    r <- .val_quiet(categorize_fn(data = d, var = "x", method = "meansd", showcode = TRUE, showplot = FALSE))
    code <- unescape(r$rcode$content)
    env <- new.env(parent = baseenv())
    env$data <- d
    env$sd <- stats::sd
    expect_error(eval(parse(text = code), envir = env), NA, info = paste("scale", sc))
    expect_equal(as.integer(table(env$data$x_cat)), r$freqTable$asDF$n, info = paste("scale", sc))
  }
})

test_that("F04: validateBreaks and safeMean handle 1e308 ranges without crash or wrong-sign Inf", {
  # Oracle: scaled arithmetic on extreme doubles near DBL_MAX
  categorize_fn <- .val_fn("categorize")

  r_q <- .val_quiet(categorize_fn(data = data.frame(x = c(1.4e308, -1.4e308, -1.4e308)),
                                  var = "x", method = "quantile", nbins = 2, showplot = FALSE))
  expect_equal(nrow(r_q$freqTable$asDF), 1L)

  r_eq <- .val_quiet(categorize_fn(data = data.frame(x = c(-1e308, 1e308)),
                                   var = "x", method = "equal", nbins = 4, showplot = FALSE))
  expect_equal(r_eq$breakpointsTable$asDF$value, c(-1e308, -5e307, 0, 5e307, 1e308), tolerance = 1e-8)

  r_man <- .val_quiet(categorize_fn(data = data.frame(x = c(1.4e308, -1.4e308, -1.4e308)),
                                    var = "x", method = "manual", breaks = "0", showplot = FALSE))
  expect_false(grepl("Mean:</strong>\\s*-?Inf", r_man$summaryText$content))

  r_ms <- .val_quiet(categorize_fn(data = data.frame(x = c(1.7e308, -1.0e308, -1.0e308)),
                                   var = "x", method = "meansd", showplot = FALSE))
  expect_gte(nrow(r_ms$breakpointsTable$asDF), 3L)
})

test_that("F05: formatBreaks preserves manual precision, tiny nonzero breaks, observation truth, and compact large scales", {
  # Oracle: displayed endpoints must agree with exact observation membership and remain readable
  categorize_fn <- .val_fn("categorize")

  r1 <- .val_quiet(categorize_fn(data = data.frame(x = 1e10 + c(0, 0.124, 0.125, 0.126, 0.5)),
                                 var = "x", method = "manual", breaks = "10000000000.125", showplot = FALSE))
  expect_match(r1$freqTable$asDF$range[1], "10000000000\\.125")

  r2 <- .val_quiet(categorize_fn(data = data.frame(x = c(1e-13, 5e-13, 1e-12, 1e-8)),
                                 var = "x", method = "manual", breaks = "1e-13, 1e-12, 1e-8", showplot = FALSE))
  expect_false(grepl("^\\[0\\.0+,", r2$freqTable$asDF$range[1]))

  r3 <- .val_quiet(categorize_fn(data = data.frame(x = c(0, 0.123456788, 0.123456789, 0.123456790, 1)),
                                 var = "x", method = "manual", breaks = "0.123456789", showplot = FALSE))
  expect_match(r3$freqTable$asDF$range[1], "0\\.123456789")

  r4 <- .val_quiet(categorize_fn(data = data.frame(x = c(0, 3.32, 3.33, 3.34, 6.66, 6.67, 6.68, 10)),
                                 var = "x", method = "equal", nbins = 3, showplot = FALSE))
  expect_match(r4$freqTable$asDF$range[1], "3\\.333")
  expect_match(r4$freqTable$asDF$range[3], "6\\.667")

  r5 <- .val_quiet(categorize_fn(data = data.frame(x = (1:6) * 1e100),
                                 var = "x", method = "equal", nbins = 2, showplot = FALSE))
  expect_lte(max(nchar(r5$freqTable$asDF$range)), 40L)
})

test_that("F06/F07/F08: boundaryDropped, summaryText spread precision, and narrative notices are accurate", {
  # Oracle: exact wording and numeric precision on boundary cases
  categorize_fn <- .val_fn("categorize")

  # F06: dropped maximum when rightclosed=FALSE
  r_bd <- .val_quiet(categorize_fn(data = data.frame(x = 1:10), var = "x", method = "equal",
                                   nbins = 2, rightclosed = FALSE, includelowest = FALSE, showplot = FALSE))
  bd_txt <- .val_strip(.native_notice_text(r_bd))
  expect_match(bd_txt, "highest break point, 10,", fixed = TRUE)
  expect_false(grepl("Lowest value in first bin", bd_txt))

  # F07: high-offset narrow summaryText range
  r_sum <- .val_quiet(categorize_fn(data = data.frame(x = 1000001:1000005), var = "x",
                                    method = "equal", nbins = 2, showplot = FALSE))
  expect_match(.val_strip(r_sum$summaryText$content), "Range: 1000001 - 1000005")

  # F08: jenksUnique at n_unique=2, analysisComplete at 0/1, meansdCollapse symmetric, silent label fallbacks,
  # manualParsed on valid 30,60,90, binImbalance on dropped zeros
  r_ju <- .val_quiet(categorize_fn(data = data.frame(x = c(0, 0, 1, 1)), var = "x",
                                   method = "jenks", nbins = 2, showplot = FALSE))
  expect_false(grepl("below 2", .native_notice_text(r_ju)))

  r_c0 <- .val_quiet(categorize_fn(data = data.frame(x = 1:10), var = "x", method = "manual",
                                   breaks = "100, 200", excludeoutofrange = TRUE, showplot = FALSE))
  expect_false(grepl("Categorization completed: 0 observations", .native_notice_text(r_c0)))

  r_c1 <- .val_quiet(categorize_fn(data = data.frame(x = c(1, 150, 300)), var = "x", method = "manual",
                                   breaks = "100, 200", excludeoutofrange = TRUE, showplot = FALSE))
  expect_match(.val_strip(.native_notice_text(r_c1)), "observations categorized: 1;", fixed = TRUE)

  r_ms_u <- .val_quiet(categorize_fn(data = data.frame(x = 1:10), var = "x", method = "meansd",
                                     sdmult = 2, showplot = FALSE))
  expect_false(grepl("happens on skewed distributions", .native_notice_text(r_ms_u)))

  r_sem8 <- .val_quiet(categorize_fn(data = data.frame(x = 1:100), var = "x", method = "equal",
                                     nbins = 8, labels = "semantic", showplot = FALSE))
  expect_match(.val_strip(.native_notice_text(r_sem8)), "Level 1")

  r_mp_ok <- .val_quiet(categorize_fn(data = data.frame(x = 1:100), var = "x", method = "manual",
                                      breaks = "30,60,90", showplot = FALSE))
  expect_false(grepl("decimal separator", .native_notice_text(r_mp_ok)))

  r_bi <- .val_quiet(categorize_fn(data = data.frame(x = c(rep(0, 60), rep(1, 10), 2, 3, 4)),
                                   var = "x", method = "quantile", nbins = 4,
                                   includelowest = FALSE, rightclosed = TRUE, showplot = FALSE))
  expect_match(.val_strip(.native_notice_text(r_bi)), "equal 1\\.")
  expect_false(grepl("equal 0\\.", .native_notice_text(r_bi)))
})

test_that("F09/F10: trailing commas, negative rownames, HTML cells, subnormal plot, near-boundary & refs", {
  # Oracle: strict input hygiene, cell sanitization, Tukey IQR==0 guard, and primary citations
  categorize_fn <- .val_fn("categorize")

  # Trailing commas rejected symmetrically
  r_tc <- .val_quiet(categorize_fn(data = data.frame(x = 1:30), var = "x", method = "manual",
                                   breaks = "10, 20,", showplot = FALSE))
  expect_match(.val_strip(.native_notice_text(r_tc)), "Invalid manual break points")
  r_tl <- .val_quiet(categorize_fn(data = data.frame(x = 1:10), var = "x", method = "equal",
                                   nbins = 2, labels = "custom", customlabels = "Low, High,", showplot = FALSE))
  expect_match(.val_strip(.native_notice_text(r_tl)), "mismatch")

  # Negative/zero rownames fall back to 1:n in addtodata
  d_neg <- data.frame(x = 1:5)
  rownames(d_neg) <- c("-2", "-1", "0", "1", "2")
  opts_n <- ClinicoPath:::categorizeOptions$new(var = "x", method = "equal", nbins = 2, showplot = FALSE)
  oo <- opts_n$option("addtodata"); oo$value <- list(value = TRUE)
  a_n <- ClinicoPath:::categorizeClass$new(options = opts_n, data = d_neg)
  a_n$run()
  expect_identical(a_n$results$addtodata$.__enclos_env__$private$.rowNums, 1L:5L)

  # HTML tag openings broken in freqTable category cells
  r_html <- .val_quiet(categorize_fn(data = data.frame(x = 1:10), var = "x", method = "equal",
                                     nbins = 2, labels = "custom",
                                     customlabels = "<b>Low</b>, <i>High</i>", showplot = FALSE))
  expect_false(any(grepl("<[A-Za-z/]", r_html$freqTable$asDF$category)))

  # Floating-point near-boundary notice on derived 0.1 + 0.2 vs "0.3"
  r_fp <- .val_quiet(categorize_fn(data = data.frame(x = c(0.1, 0.1 + 0.2, 0.5)), var = "x",
                                   method = "manual", breaks = "0.3", showplot = FALSE))
  expect_match(.val_strip(.native_notice_text(r_fp)), "Floating-point near-boundary")

  # Outlier sensitivity silent when IQR == 0
  r_iqr0 <- .val_quiet(categorize_fn(data = data.frame(x = c(rep(0, 75), rep(1, 25))), var = "x",
                                     method = "meansd", showplot = FALSE))
  expect_false(grepl("Outlier sensitivity", .native_notice_text(r_iqr0)))

  # Primary literature references present in categorize.r.yaml and 00refs.yaml
  jamovi_dir <- testthat::test_path("..", "..", "jamovi")
  if (dir.exists(jamovi_dir)) {
    ry <- yaml::read_yaml(file.path(jamovi_dir, "categorize.r.yaml"))$refs
    refs <- yaml::read_yaml(file.path(jamovi_dir, "00refs.yaml"))$refs
    expect_true(all(c("HyndmanFan1996", "Fisher1958", "Jenks1967", "tukey1977") %in% ry))
    expect_true(all(c("HyndmanFan1996", "Fisher1958", "Jenks1967", "tukey1977") %in% names(refs)))
  }
})

test_that("Full-audit polish: clearWith, STRONG_WARNING label, equal leakage, and freqTable denom note", {
  # Oracle: schema clearWith alignment, accessible STRONG_WARNING label,
  # equal-width leakage disclosure, and self-contained freqTable denominator notes.
  categorize_fn <- .val_fn("categorize")

  # 1. plot clearWith includes rightclosed; addtodata clearWith excludes excl
  jamovi_dir <- testthat::test_path("..", "..", "jamovi")
  if (dir.exists(jamovi_dir)) {
    items <- yaml::read_yaml(file.path(jamovi_dir, "categorize.r.yaml"))$items
    by_name <- setNames(items, vapply(items, `[[`, character(1), "name"))
    expect_true("rightclosed" %in% by_name$plot$clearWith)
    expect_false("excl" %in% by_name$addtodata$clearWith)
  }

  # 2. STRONG_WARNING uses native NoticeType$STRONG_WARNING
  r_sw <- .val_quiet(categorize_fn(
    data = data.frame(x = 1:10), var = "x", method = "equal", nbins = 2,
    includelowest = FALSE, showplot = FALSE
  ))
  expect_true(.native_notice_has(r_sw, "STRONG_WARNING", "Boundary values not categorized"))

  # 3. dataDrivenLeakage fires for equal + addtodata = TRUE (and stays silent for manual)
  an_eq <- .val_run_internal(
    data = data.frame(x = 1:20), addtodata = TRUE,
    var = "x", method = "equal", nbins = 4, showplot = FALSE
  )
  expect_match(.val_strip(.native_notice_text(an_eq$results)), "data leakage")
  an_man <- .val_run_internal(
    data = data.frame(x = 1:20), addtodata = TRUE,
    var = "x", method = "manual", breaks = "5, 10, 15", showplot = FALSE
  )
  expect_false(grepl("data leakage", .native_notice_text(an_man$results)))

  # 4. freqTable sets denom footnote when missing/OOR rows exist, and clears it on complete data
  d_miss <- data.frame(x = c(1:10, NA, NA))
  r_ex1 <- .val_quiet(categorize_fn(data = d_miss, var = "x", method = "equal", nbins = 2,
                                    excl = TRUE, showplot = FALSE))
  r_ex0 <- .val_quiet(categorize_fn(data = d_miss, var = "x", method = "equal", nbins = 2,
                                    excl = FALSE, showplot = FALSE))
  r_cmp <- .val_quiet(categorize_fn(data = data.frame(x = 1:10), var = "x", method = "equal", nbins = 2,
                                    excl = TRUE, showplot = FALSE))
  expect_match(as.character(r_ex1$freqTable$notes$denom$note), "valid categorized observations")
  expect_match(as.character(r_ex0$freqTable$notes$denom$note), "all rows")
  expect_null(r_cmp$freqTable$notes$denom)
})

test_that("Report summary toggle: default-off hidden, opt-in accurate, escaped, and zero-valid safe", {
  categorize_fn <- .val_fn("categorize")

  # Default showsummary = FALSE keeps reportSentence hidden and empty
  d <- data.frame("Age <yrs>" = c(10, 20, 30, 40, 50, 60, NA), check.names = FALSE)
  r_off <- .val_quiet(categorize_fn(data = d, var = "Age <yrs>", method = "equal", nbins = 2, showplot = FALSE))
  expect_false(r_off$reportSentence$visible)
  expect_identical(as.character(r_off$reportSentence$content), "<div></div>")

  # Opt-in showsummary = TRUE renders visible copy-ready summary with escaped varname, counts, and missing note
  r_on <- .val_quiet(categorize_fn(data = d, var = "Age <yrs>", method = "equal", nbins = 2,
                                   labels = "semantic", showsummary = TRUE, showplot = FALSE))
  expect_true(r_on$reportSentence$visible)
  expect_match(r_on$reportSentence$content, "Age &lt;yrs&gt;", fixed = TRUE)
  txt <- .val_strip(r_on$reportSentence$content)
  expect_match(txt, "categorized using the Equal intervals method (groups: 2; observations categorized: 6;", fixed = TRUE)
  expect_match(txt, "Low \\(n = 3, 50\\.0%\\); High \\(n = 3, 50\\.0%\\)")
  expect_match(txt, "Missing values excluded from categorization: 1 observation\\.")

  # Zero valid categorized observations (all excluded OOR) renders zero-valid prose without NaN
  r_z <- .val_quiet(categorize_fn(data = data.frame(x = 1:10), var = "x", method = "manual",
                                  breaks = "100, 200", excludeoutofrange = TRUE,
                                  showsummary = TRUE, showplot = FALSE))
  expect_match(.val_strip(r_z$reportSentence$content), "yielded no categorized observations")
  expect_false(grepl("NaN", r_z$reportSentence$content, fixed = TRUE))
})

test_that("R caller with var = NULL on non-empty data.frame renders welcome panel cleanly", {
  categorize_fn <- .val_fn("categorize")
  r_wel <- .val_quiet(categorize_fn(data = data.frame(x = 1:10), var = NULL, showplot = FALSE))
  expect_match(.val_strip(r_wel$todo$content), "Categorize Continuous Variables")
  expect_equal(r_wel$freqTable$rowCount, 0)
  expect_false(r_wel$reportSentence$visible)
})

test_that("Security G1: .sourcifyOption() blocks syntax-pane injection across strings, vars, typed opts, lists, and undeclared names", {
  # Parse-only verification (never evaluates payloads).
  df <- data.frame(x = 1:20)
  opts_cls <- .val_fn("categorizeOptions")
  an_cls   <- .val_fn("categorizeClass")
  cat_fn   <- .val_fn("categorize")

  payload <- '10", nbins = {stop("X"); 4}, seed = "1'
  for (opt_nm in c("breaks", "customlabels", "newvarname", "method", "nbins", "sdmult", "ordered")) {
    opt <- opts_cls$new(var = "x")
    o <- opt$option(opt_nm); o$.__enclos_env__$private$.value <- payload
    an <- an_cls$new(options = opt, data = df)
    ex <- parse(text = an$asSource())[[1]]
    mc <- match.call(cat_fn, ex)
    arg_nms <- setdiff(names(as.list(ex))[-1], c("data", "var"))
    expect_identical(arg_nms, opt_nm, info = opt_nm)
    expect_identical(ex[[opt_nm]], payload, info = opt_nm)
    expect_false(is.call(ex[[opt_nm]]), info = opt_nm)
    expect_true(is.call(mc), info = opt_nm)
  }

  # Trailing backslash & newline stay parseable and round-trip identically
  for (val in c("foo\\", "foo\nbar")) {
    opt <- opts_cls$new(var = "x")
    o <- opt$option("newvarname"); o$.__enclos_env__$private$.value <- val
    an <- an_cls$new(options = opt, data = df)
    ex <- parse(text = an$asSource())[[1]]
    expect_identical(ex$newvarname, val)
  }

  # Adversarial column names (comma+call, quote, backslash, backtick) stay a single string var
  for (bad_v in c('a"b', 'a\\b', 'a`b', 'x, nbins = {stop("X"); 4}')) {
    df_v <- stats::setNames(data.frame(1:20), bad_v)
    opt_v <- opts_cls$new(var = bad_v)
    an_v <- an_cls$new(options = opt_v, data = df_v)
    ex_v <- parse(text = an_v$asSource())[[1]]
    expect_identical(names(as.list(ex_v))[-1], c("data", "var"), info = bad_v)
    expect_identical(ex_v$var, bad_v, info = bad_v)
  }

  # Undeclared option names, list values, and multi-element vectors are dropped
  opt_u <- opts_cls$new(var = "x")
  opt_u$.addOption(jmvcore:::Option$new('method = "equal", nbins = {stop("X"); 4}, seed', 1L))
  an_u <- an_cls$new(options = opt_u, data = df)
  ex_u <- parse(text = an_u$asSource())[[1]]
  expect_identical(names(as.list(ex_u))[-1], c("data", "var"))

  opt_l <- opts_cls$new(var = "x")
  ol <- opt_l$option("breaks"); ol$.__enclos_env__$private$.value <- list('a" = {stop("X"); 1}, b' = 1)
  an_l <- an_cls$new(options = opt_l, data = df)
  ex_l <- parse(text = an_l$asSource())[[1]]
  expect_identical(names(as.list(ex_l))[-1], c("data", "var"))
})

test_that("Security Cat-I: backend option backstops reject out-of-range/invalid values under run(noThrow=TRUE)", {
  df <- data.frame(x = 1:20)
  opts_cls <- .val_fn("categorizeOptions")
  an_cls   <- .val_fn("categorizeClass")

  check_rejects <- function(opt_nm, bad_val, extra = list()) {
    opt <- do.call(opts_cls$new, c(list(var = "x", showplot = FALSE), extra))
    o <- opt$option(opt_nm); o$.__enclos_env__$private$.value <- bad_val
    an <- an_cls$new(options = opt, data = df)
    an$init(noThrow = TRUE)
    an$run(noThrow = TRUE)
    expect_equal(an$results$freqTable$rowCount, 0, info = paste(opt_nm, bad_val))
    expect_true(.native_notice_has(an$results, "ERROR"), info = paste(opt_nm, bad_val))
  }

  check_rejects("nbins", 1L)
  check_rejects("nbins", 50L)
  check_rejects("nbins", 3.5)
  check_rejects("sdmult", -1, list(method = "meansd"))
  check_rejects("sdmult", 0, list(method = "meansd"))
  check_rejects("sdmult", Inf, list(method = "meansd"))
  check_rejects("method", "bogus")
  check_rejects("labels", "bogus")
  check_rejects("breaks", 123, list(method = "manual"))
  check_rejects("seed", "1); stop(1)", list(method = "jenks"))
  check_rejects("seed", NA_integer_, list(method = "jenks"))

  # Non-character / NULL customlabels and newvarname degrade cleanly instead of silently failing
  for (bad_cl in list(NULL, 123)) {
    opt <- opts_cls$new(var = "x", labels = "custom", showplot = FALSE)
    o <- opt$option("customlabels"); o$.__enclos_env__$private$.value <- bad_cl
    an <- an_cls$new(options = opt, data = df)
    an$init(noThrow = TRUE); an$run(noThrow = TRUE)
    expect_equal(an$results$freqTable$rowCount, 4)
    expect_match(.native_notice_text(an$results), "Custom labels were selected")
  }
  for (bad_nv in list(NULL, 123)) {
    opt <- opts_cls$new(var = "x", showplot = FALSE)
    o <- opt$option("newvarname"); o$.__enclos_env__$private$.value <- bad_nv
    an <- an_cls$new(options = opt, data = df)
    an$init(noThrow = TRUE); an$run(noThrow = TRUE)
    expect_equal(an$results$freqTable$rowCount, 4)
    expect_match(an$results$rcode$content, "data\\$x_cat")
  }
})
