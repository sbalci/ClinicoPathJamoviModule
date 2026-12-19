# Validation regression tests for `benford` (Benford Analysis).
# Produced by /validate-function benford depth=exhaustive, 2026-12-03.
# Every expectation below was verified against independent oracles (hand arithmetic,
# Python 3 decimal.Decimal + scipy.stats, exact De Moivre binomial expectation,
# Nigrini 2012 Table 7.1, metamorphic identities, and R = 2000 Monte Carlo
# simulations) in development-scripts/validate_benford.R.
# Report: development-ideas/benford-validation-2026-12-03.md

# Portable package resolution (works in both umbrella ClinicoPath and submodule
# ClinicoPathDescriptives without sourcing R/ files).
bf_resolve_pkg <- function() {
  desc_candidates <- c("../../DESCRIPTION", "DESCRIPTION")
  for (p in desc_candidates) {
    if (file.exists(p)) {
      pkg <- unname(read.dcf(p, fields = "Package")[1, 1])
      if (!is.na(pkg) && nzchar(pkg)) return(pkg)
    }
  }
  pkg <- testthat::testing_package()
  if (is.character(pkg) && length(pkg) == 1L && nzchar(pkg)) return(pkg)
  stop("Cannot resolve package under test")
}

bf_pkg <- bf_resolve_pkg()
bf_ns  <- asNamespace(bf_pkg)
bf_run <- get("benford", envir = bf_ns, inherits = FALSE)

bf_row <- function(res, stat_name) {
  df <- res$summary$asDF
  idx <- which(as.character(df$statistic) == stat_name)
  expect_length(idx, 1L)
  df[idx, , drop = FALSE]
}

bf_strip_html <- function(x) {
  gsub("[[:space:]]+", " ", trimws(gsub("<[^>]*>", " ", as.character(x))))
}

bf_private <- function(d, var = "v", digits = 2L) {
  opt <- get("benfordOptions", envir = bf_ns, inherits = FALSE)$new(var = var, digits = digits)
  obj <- get("benfordClass", envir = bf_ns, inherits = FALSE)$new(options = opt, data = d)
  obj$.__enclos_env__$private
}

# Independent base-R exact-string leading-digit extractor (no binary-float scaling)
bf_exact_digits <- function(x_str, d) {
  x_num <- as.numeric(x_str)
  # Use normalized scientific notation from exact decimal string
  vapply(x_str, function(s) {
    s <- trimws(s)
    if (grepl("[eE]", s)) {
      mant <- sub("[eE].*", "", s)
    } else {
      mant <- s
    }
    mant <- sub("^\\+", "", mant)
    mant <- sub("^0*\\.?0*", "", mant)
    mant <- gsub(".", "", mant, fixed = TRUE)
    mant <- paste0(mant, strrep("0", d))
    as.integer(substr(mant, 1L, d))
  }, integer(1), USE.NAMES = FALSE)
}

bf_hand_oracle <- function(x_num, d, x_str = sprintf("%.15g", x_num)) {
  keep <- !is.na(x_num) & is.finite(x_num) & x_num > 0
  xv <- x_num[keep]
  xs <- x_str[keep]
  n <- length(xv)
  lo <- 10^(d - 1L); hi <- 10^d - 1L
  bins <- lo:hi
  p <- log10(1 + 1 / bins)
  digs <- bf_exact_digits(xs, d)
  obs_c <- as.numeric(tabulate(digs - lo + 1L, nbins = length(bins)))
  exp_c <- n * p
  mad <- mean(abs(obs_c / n - p))
  chi2 <- sum((obs_c - exp_c)^2 / exp_c)
  chi2_p <- stats::pchisq(chi2, df = length(bins) - 1L, lower.tail = FALSE)
  m <- log10(xv) - floor(log10(xv))
  L2 <- mean(cos(2 * pi * m))^2 + mean(sin(2 * pi * m))^2
  mat_p <- exp(-n * L2)
  list(n = n, df = length(bins) - 1L, mad = mad, chi2 = chi2, chi2_p = chi2_p,
       L2 = L2, two_n_L2 = 2 * n * L2, mat_p = mat_p, obs_c = obs_c, p = p)
}

# Exact De Moivre binomial expectation E[MAD] under Benford null
bf_exact_emad <- function(n, d) {
  lo <- 10^(d - 1L); hi <- 10^d - 1L
  p <- log10(1 + 1 / (lo:hi))
  nu <- floor(n * p) + 1
  mean((2 / n) * nu * (1 - p) * stats::dbinom(nu, size = n, prob = p))
}

# ==============================================================================
# LIVE TESTS (verified PASS against independent oracles)
# ==============================================================================

test_that("VAL-benford-C01 Sample Size excludes NA, Inf, -Inf, and NaN accurately", {
  # Oracle: exact hand count on 31-row tiny30 (30 positive + 1 NA) and 124-row non-finite fixture
  skip_if_not_installed("benford.analysis")
  tiny30 <- c(
    1.0, 12.0, 15.0, 120.0, 120.0, 145.0, 180.0, 1050.0, 1900.0,
    2.5, 23.0, 27.0, 240.0, 2800.0, 3.2, NA_real_, 34.0, 360.0, 3900.0,
    4.1, 45.0, 470.0, 5.5, 560.0, 6.8, 670.0, 7.4, 780.0, 8.9, 890.0, 9.5
  )
  r1 <- bf_run(data = data.frame(v = tiny30), var = "v", digits = 1)
  expect_identical(as.integer(bf_row(r1, "Sample Size")$value), 30L)
  expect_equal(sum(r1$plot$state$bfd$data.dist.freq), 30, tolerance = 1e-12)

  set.seed(5)
  x_nf <- c(Inf, -Inf, NaN, NA_real_, 10^runif(120, 0, 4))
  r2 <- bf_run(data = data.frame(v = x_nf), var = "v", digits = 1)
  expect_identical(as.integer(bf_row(r2, "Sample Size")$value), 120L)
})

test_that("VAL-benford-C02 MAD matches hand arithmetic and independent oracle on clean integer and Benford data", {
  # Oracle: hand arithmetic on tiny30 (d=1,2), tiny100 (d=1,2), and canonical census.2009 (d=1,2,3)
  skip_if_not_installed("benford.analysis")
  tiny30 <- c(
    1.0, 12.0, 15.0, 120.0, 120.0, 145.0, 180.0, 1050.0, 1900.0,
    2.5, 23.0, 27.0, 240.0, 2800.0, 3.2, NA_real_, 34.0, 360.0, 3900.0,
    4.1, 45.0, 470.0, 5.5, 560.0, 6.8, 670.0, 7.4, 780.0, 8.9, 890.0, 9.5
  )
  for (dg in 1:2) {
    o <- bf_hand_oracle(tiny30, dg)
    r <- bf_run(data = data.frame(v = tiny30), var = "v", digits = dg)
    expect_equal(r$plot$state$MAD, o$mad, tolerance = 1e-8)
    expect_identical(bf_row(r, "MAD (Mean Absolute Deviation)")$value, sprintf("%.4f", o$mad))
  }

  data("census.2009", package = "benford.analysis", envir = environment())
  d_c <- data.frame(pop = census.2009$pop.2009)
  for (dg in 1:3) {
    o <- bf_hand_oracle(d_c$pop, dg)
    r <- bf_run(data = d_c, var = "pop", digits = dg)
    expect_equal(r$plot$state$MAD, o$mad, tolerance = 1e-8)
  }
})

test_that("VAL-benford-C03 expectedMadUnderNull agrees with exact De Moivre binomial for d=1,2 and large n", {
  # Oracle: exact De Moivre binomial MAD expectation E|X/n - p| averaged over Benford bins
  skip_if_not_installed("benford.analysis")
  priv <- bf_private(data.frame(v = 10^seq(0, 3, length.out = 50)), var = "v", digits = 2L)
  for (cfg in list(c(1, 30), c(1, 100), c(1, 981), c(2, 30), c(2, 100), c(2, 5204), c(3, 300), c(3, 10200))) {
    obs <- priv$.expectedMadUnderNull(cfg[2], cfg[1])
    ex  <- bf_exact_emad(cfg[2], cfg[1])
    expect_lt(abs(obs - ex) / ex, 0.05)
  }
})

test_that("VAL-benford-C04 Pearson chi-square statistic and df match independent oracle", {
  # Oracle: hand/base-R exact Pearson sum((O-E)^2/E), df = 9*10^(d-1) - 1, on tiny30 & census.2009
  skip_if_not_installed("benford.analysis")
  data("census.2009", package = "benford.analysis", envir = environment())
  d_c <- data.frame(pop = census.2009$pop.2009)
  for (dg in 1:3) {
    o <- bf_hand_oracle(d_c$pop, dg)
    r <- bf_run(data = d_c, var = "pop", digits = dg)
    expect_equal(unname(r$plot$state$stats$chisq$statistic), o$chi2, tolerance = 1e-8)
    expect_identical(as.integer(r$plot$state$stats$chisq$parameter), as.integer(o$df))
    expect_match(bf_row(r, "Chi-square Test")$value, sprintf("df = %d$", o$df))
  }
})

test_that("VAL-benford-C05 Chi-square p-value matches upper-tail chi-square distribution", {
  # Oracle: stats::pchisq(chi2, df, lower.tail = FALSE) verified against scipy.stats.chisquare
  skip_if_not_installed("benford.analysis")
  data("census.2009", package = "benford.analysis", envir = environment())
  d_c <- data.frame(pop = census.2009$pop.2009)
  for (dg in 1:3) {
    o <- bf_hand_oracle(d_c$pop, dg)
    r <- bf_run(data = d_c, var = "pop", digits = dg)
    expect_equal(unname(r$plot$state$stats$chisq$p.value), o$chi2_p, tolerance = 1e-8)
  }
})

test_that("VAL-benford-C06 Mantissa Arc Test L2 and 2nL2 match Rayleigh closed form and are scale/digit invariant", {
  # Oracle: Alexander (2009) / Nigrini (2012) ch. 7 Rayleigh circular mean resultant L2 = Cbar^2 + Sbar^2
  skip_if_not_installed("benford.analysis")
  set.seed(20260201)
  x <- 10^runif(400, 0, 4)
  o <- bf_hand_oracle(x, 2L)
  r2 <- bf_run(data = data.frame(v = x), var = "v", digits = 2)
  r1 <- bf_run(data = data.frame(v = x), var = "v", digits = 1)
  r3 <- bf_run(data = data.frame(v = x), var = "v", digits = 3)
  rc <- bf_run(data = data.frame(v = x * 18.016), var = "v", digits = 2)

  expect_equal(unname(r2$plot$state$stats$mantissa.arc.test$statistic), o$L2, tolerance = 1e-8)
  expect_match(bf_row(r2, "Mantissa Arc Test")$value,
               sprintf("^2nL\u{00B2} = %.2f, df = 2$", o$two_n_L2))
  expect_equal(unname(r1$plot$state$stats$mantissa.arc.test$statistic), o$L2, tolerance = 1e-12)
  expect_equal(unname(r3$plot$state$stats$mantissa.arc.test$statistic), o$L2, tolerance = 1e-12)
  expect_equal(unname(rc$plot$state$stats$mantissa.arc.test$statistic), o$L2, tolerance = 1e-10)
})

test_that("VAL-benford-C07 Mantissa Arc Test p-value equals exp(-n*L2) = pchisq(2nL2, 2, lower=FALSE)", {
  # Oracle: exp(-n * L2) identity with chi-square(df=2) tail and row-duplication squaring law
  skip_if_not_installed("benford.analysis")
  set.seed(20260201)
  x <- 10^runif(400, 0, 4)
  r <- bf_run(data = data.frame(v = x), var = "v", digits = 2)
  r_dup <- bf_run(data = data.frame(v = c(x, x)), var = "v", digits = 2)
  L2 <- unname(r$plot$state$stats$mantissa.arc.test$statistic)
  p_mat <- unname(r$plot$state$stats$mantissa.arc.test$p.value)
  expect_equal(p_mat, exp(-400 * L2), tolerance = 1e-12)
  expect_equal(p_mat, stats::pchisq(2 * 400 * L2, df = 2, lower.tail = FALSE), tolerance = 1e-12)
  expect_equal(unname(r_dup$plot$state$stats$mantissa.arc.test$p.value), p_mat^2, tolerance = 1e-10)
})

test_that("VAL-benford-C08 Flagged Observations count matches top-2 deviating bins in summary and text2", {
  # Oracle: exact membership count in the 2 bins maximizing |O_i - E_i| on census.2009
  skip_if_not_installed("benford.analysis")
  data("census.2009", package = "benford.analysis", envir = environment())
  d_c <- data.frame(pop = census.2009$pop.2009)
  for (dg in 1:3) {
    o <- bf_hand_oracle(d_c$pop, dg)
    top2 <- utils::head(order(abs(o$obs_c - o$n * o$p), decreasing = TRUE), 2L)
    exp_flagged <- as.integer(sum(o$obs_c[top2]))
    r <- bf_run(data = d_c, var = "pop", digits = dg)
    obs_str <- bf_row(r, "Flagged Observations")$value
    obs_n <- as.integer(sub("^([0-9]+).*", "\\1", obs_str))
    expect_identical(obs_n, exp_flagged)
  }
})

test_that("VAL-benford-C09 Assessment decision tree and metamorphic row-duplication/permutation laws hold", {
  # Oracle: decision-tree branch specification and metamorphic invariance laws
  skip_if_not_installed("benford.analysis")
  set.seed(20260201)
  x <- 10^runif(400, 0, 4)
  r_base <- bf_run(data = data.frame(v = x), var = "v", digits = 2)
  r_perm <- bf_run(data = data.frame(v = sample(x)), var = "v", digits = 2)
  r_dup  <- bf_run(data = data.frame(v = c(x, x)), var = "v", digits = 2)

  expect_equal(r_perm$plot$state$MAD, r_base$plot$state$MAD, tolerance = 1e-12)
  expect_equal(r_dup$plot$state$MAD, r_base$plot$state$MAD, tolerance = 1e-12)
  expect_equal(unname(r_dup$plot$state$stats$chisq$statistic),
               2 * unname(r_base$plot$state$stats$chisq$statistic), tolerance = 1e-10)

  # Guards at exact thresholds: n=99 vs 100, span=1.99 vs 2.00
  set.seed(102); x101 <- 10^runif(101, 0, 4)
  expect_identical(bf_row(bf_run(data.frame(v = x101[1:99]), "v", 1), "Assessment")$value, "Limited evidence")
  expect_false(identical(bf_row(bf_run(data.frame(v = x101[1:100]), "v", 1), "Assessment")$value, "Limited evidence"))

  set.seed(103); xm <- 10^runif(150, 0.1, 1.9)
  expect_identical(bf_row(bf_run(data.frame(v = c(1, 10^1.99, xm)), "v", 1), "Assessment")$value, "Not assessable")
  expect_false(identical(bf_row(bf_run(data.frame(v = c(1, 100, xm)), "v", 1), "Assessment")$value, "Not assessable"))

  # Close conformity + chisq p < 0.05 vs >= 0.05 on canonical census.2009
  data("census.2009", package = "benford.analysis", envir = environment())
  d_c <- data.frame(pop = census.2009$pop.2009)
  expect_identical(bf_row(bf_run(d_c, "pop", 1), "Assessment")$value, "Departure detected")
  expect_identical(bf_row(bf_run(d_c, "pop", 2), "Assessment")$value, "No departure detected")
})

test_that("VAL-benford-C11 Detailed Analysis Results 1-digit table matches hand counts and sums to 100%", {
  # Oracle: hand counts (9,5,4,3,2,2,2,2,1)/30 on tiny30 d=1
  skip_if_not_installed("benford.analysis")
  tiny30 <- c(
    1.0, 12.0, 15.0, 120.0, 120.0, 145.0, 180.0, 1050.0, 1900.0,
    2.5, 23.0, 27.0, 240.0, 2800.0, 3.2, NA_real_, 34.0, 360.0, 3900.0,
    4.1, 45.0, 470.0, 5.5, 560.0, 6.8, 670.0, 7.4, 780.0, 8.9, 890.0, 9.5
  )
  r <- bf_run(data = data.frame(v = tiny30), var = "v", digits = 1)
  lines <- strsplit(r$text$content, "\n")[[1]]
  rows <- grep("^[1-9]\\s+\\|", lines, value = TRUE)
  expect_length(rows, 9L)
  obs_pct <- as.numeric(sub("^.*\\|.*\\|\\s*([0-9.]+)%\\s*\\|.*$", "\\1", rows))
  expect_equal(obs_pct, round(100 * c(9, 5, 4, 3, 2, 2, 2, 2, 1) / 30, 1), tolerance = 1e-8)
})

test_that("VAL-benford-C12 Leading-Digit Bin Membership aligns rows, protects PHI, preserves non-ASCII names", {
  # Oracle: exact row-position alignment under prepended NA/Inf/NaN, filtered rows, and non-ASCII column names
  skip_if_not_installed("benford.analysis")
  set.seed(5)
  x_nf <- c(Inf, -Inf, NaN, NA_real_, 10^runif(120, 0, 4))
  d <- data.frame(patient_phi = paste0("PAT-", seq_along(x_nf)), v = x_nf, stringsAsFactors = FALSE)
  r <- bf_run(data = d, var = "v", digits = 1)
  expect_false(grepl("PAT-", r$text2$content, fixed = TRUE))
  pairs <- regmatches(r$text2$content, gregexpr("(?m)^\\s*([0-9]+)\\s+([0-9.eE+-]+)\\s*$", r$text2$content, perl = TRUE))[[1]]
  expect_gt(length(pairs), 5L)
  rows <- as.integer(sub("^\\s*([0-9]+).*", "\\1", pairs))
  vals <- as.numeric(sub("^\\s*[0-9]+\\s+", "", pairs))
  expect_true(all(rows >= 5L))
  expect_true(all(abs(x_nf[rows] - vals) <= pmax(1e-3, 1e-4 * abs(vals))))

  # Non-ASCII + space column name
  nm <- "Gr\u{00E9}ade sc (ng/mL)"
  d2 <- data.frame(10^runif(150, 0, 4)); names(d2) <- nm
  r2 <- do.call(bf_run, list(data = d2, var = nm, digits = 2))
  expect_true(grepl(nm, r2$text2$content, fixed = TRUE))
})

test_that("VAL-benford-C13 Validation guards halt at n<30, zeros, negatives and fire sparse-count notice at min_expected<1", {
  # Oracle: guard specifications (n=29/30, min_expected<1 at d=2 n=229/230, d=3 n=2301/2302)
  skip_if_not_installed("benford.analysis")
  set.seed(101); x31 <- 10^runif(31, 0, 4)
  expect_true(grepl("Insufficient Data", bf_run(data.frame(v = x31[1:29]), "v", 1)$dataWarning$content, fixed = TRUE))
  expect_identical(bf_row(bf_run(data.frame(v = x31[1:30]), "v", 1), "Assessment")$value, "Limited evidence")

  set.seed(104); x230 <- 10^runif(230, 0, 4)
  expect_true(grepl("Chi-square p-value is approximate", .native_notice_text(bf_run(data.frame(v = x230[1:229]), "v", 2)), fixed = TRUE))
  expect_false(grepl("Chi-square p-value is approximate", .native_notice_text(bf_run(data.frame(v = x230[1:230]), "v", 2)), fixed = TRUE))

  # Jamovi integer-coded nominal factor matches plain numeric; character/plain factor rejected
  set.seed(7); x_int <- round(10^runif(150, 0, 4))
  f_jmv <- factor(x_int); attr(f_jmv, "values") <- as.integer(levels(f_jmv))
  expect_equal(bf_run(data.frame(v = f_jmv), "v", 2)$plot$state$MAD,
               bf_run(data.frame(v = x_int), "v", 2)$plot$state$MAD, tolerance = 1e-12)
  expect_error(bf_run(data.frame(v = as.character(x_int), stringsAsFactors = FALSE), "v", 2), "numeric")
  expect_error(bf_run(data.frame(v = factor(x_int)), "v", 2), "numeric")
})

test_that("VAL-benford-C14 Plot state matches exact counts and survives jamovi redraw with private$.data=NULL", {
  # Oracle: exact bin counts on census.2009 d=1 and jamovi redraw protocol (review guide §15)
  skip_if_not_installed("benford.analysis")
  data("census.2009", package = "benford.analysis", envir = environment())
  d_c <- data.frame(pop = census.2009$pop.2009)
  o <- bf_hand_oracle(d_c$pop, 1L)
  r <- bf_run(data = d_c, var = "pop", digits = 1)
  expect_equal(as.numeric(r$plot$state$bfd$data.dist.freq), o$obs_c, tolerance = 1e-12)

  opt <- get("benfordOptions", envir = bf_ns, inherits = FALSE)$new(var = "pop", digits = 1)
  cls <- get("benfordClass", envir = bf_ns, inherits = FALSE)
  a2 <- cls$new(options = opt, data = d_c)
  a2$init()
  a2$.__enclos_env__$private$.data <- NULL
  a2$results$plot$setState(r$plot$state)
  tf <- tempfile(fileext = ".png")
  on.exit(unlink(tf), add = TRUE)
  grDevices::png(tf, width = 700, height = 500)
  ok <- a2$.__enclos_env__$private$.plot(a2$results$plot,
                                         ggtheme = ggplot2::theme_minimal(),
                                         theme = list(color = c("#000000")))
  grDevices::dev.off()
  expect_true(isTRUE(ok))
  expect_gt(file.info(tf)$size, 1000)
})

test_that("VAL-benford-C15 Welcome visibility works when called with no arguments", {
  # Oracle: visibility contract for var = NULL welcome state
  skip_if_not_installed("benford.analysis")
  r0 <- bf_run()
  expect_true(isTRUE(r0$welcome$visible))
  expect_false(isTRUE(r0$summary$visible))
})

test_that("VAL-benford-C16 Bundled troponin example matches .a.yaml docstring and invalid digits are rejected", {
  # Oracle: jamovi/benford.a.yaml usage example + option schema bounds (min=1, max=3)
  skip_if_not_installed("benford.analysis")
  skip_if_not(exists("timeroc_cardiovascular_risk", envir = bf_ns, inherits = TRUE))
  d_trop <- get("timeroc_cardiovascular_risk", envir = bf_ns, inherits = TRUE)
  r <- bf_run(data = d_trop, var = "troponin_level")
  expect_identical(as.integer(bf_row(r, "Sample Size")$value), 400L)
  expect_identical(sprintf("%.2f", r$plot$state$stats$chisq$p.value), "0.70")
  expect_identical(bf_row(r, "Assessment")$value, "No departure detected")

  expect_error(bf_run(data = d_trop, var = "troponin_level", digits = 0))
  expect_error(bf_run(data = d_trop, var = "troponin_level", digits = 4))
  expect_error(bf_run(data = d_trop, var = "troponin_level", digits = 1.5))
})

# ==============================================================================
# LIVE REGRESSION TESTS FOR REPAIRED DEFECTS (VAL-benford-01..15)
# ==============================================================================

test_that("VAL-benford-01 (C02/C04/C05/C09/C11) exp(log(1000)) and 1e11 do not cause out-of-bin recycling corruption", {
  skip_if_not_installed("benford.analysis")

  set.seed(42)
  x_base400 <- 10^runif(400, 0, 4)
  x_exp <- c(x_base400, exp(log(1000)))
  o_exp <- bf_hand_oracle(c(x_base400, 1000), 2L)
  r_exp <- bf_run(data = data.frame(v = x_exp), var = "v", digits = 2)
  expect_identical(as.integer(r_exp$plot$state$stats$chisq$parameter), 89L)
  expect_equal(r_exp$plot$state$MAD, o_exp$mad, tolerance = 1e-8)
  expect_identical(bf_row(r_exp, "Assessment")$value, "No departure detected")

  set.seed(1)
  x_1e11 <- c(10^runif(200, 0, 4), 1e11)
  o_1e11 <- bf_hand_oracle(x_1e11, 1L)
  r_1e11 <- bf_run(data = data.frame(v = x_1e11), var = "v", digits = 1)
  expect_identical(as.integer(r_1e11$plot$state$stats$chisq$parameter), 8L)
  expect_equal(r_1e11$plot$state$MAD, o_1e11$mad, tolerance = 1e-8)
  expect_false(grepl("(?m)^NA\\s+\\|", r_1e11$text$content, perl = TRUE))
  expect_identical(bf_row(r_1e11, "Assessment")$value, "No departure detected")
})

test_that("VAL-benford-02 (C02/C04) ordinary decimals 0.29/0.57/0.58 and 4.1 preserve exact base-10 scale invariance", {
  skip_if_not_installed("benford.analysis")

  x_int <- c(seq(10, 99, by = 1), seq(100, 999, by = 10), rep(c(29, 57, 58), 10))
  r_int <- bf_run(data = data.frame(v = x_int), var = "v", digits = 2)
  r_dec <- bf_run(data = data.frame(v = x_int * 0.01), var = "v", digits = 2)
  expect_equal(r_dec$plot$state$MAD, r_int$plot$state$MAD, tolerance = 1e-12)
  expect_equal(unname(r_dec$plot$state$stats$chisq$statistic),
               unname(r_int$plot$state$stats$chisq$statistic), tolerance = 1e-12)
})

test_that("VAL-benford-03 (C05) Summary Row 3 does not claim Assessment is based on chi-square when MAD/range/n<100 governs", {
  skip_if_not_installed("benford.analysis")

  # MAD-marginal (0.0122) + chisq p=0.1234 >= 0.05 -> Assessment is Departure detected via MAD
  counts <- c(327L, 194L, 136L, 85L, 68L, 58L, 50L, 43L, 39L)
  set.seed(7)
  vals <- unlist(lapply(1:9, function(dg) (dg + runif(counts[dg], 0.05, 0.95)) * 10^sample(0:3, counts[dg], TRUE)))
  r_m <- bf_run(data = data.frame(v = vals), var = "v", digits = 1)
  expect_false(grepl("This is the test the Assessment row is based on",
                     bf_row(r_m, "Chi-square Test")$interpretation, fixed = TRUE))

  r_n <- bf_run(data = data.frame(v = runif(400, 100, 999)), var = "v", digits = 2)
  expect_false(grepl("This is the test the Assessment row is based on",
                     bf_row(r_n, "Chi-square Test")$interpretation, fixed = TRUE))
})

test_that("VAL-benford-04 (C10) Clinical Report qualifies unreliable MAD conformity label below reliability N", {
  skip_if_not_installed("benford.analysis")
  skip_if_not(exists("timeroc_cardiovascular_risk", envir = bf_ns, inherits = TRUE))
  d_trop <- get("timeroc_cardiovascular_risk", envir = bf_ns, inherits = TRUE)
  r <- bf_run(data = d_trop, var = "troponin_level", digits = 2)
  txt <- bf_strip_html(r$reportSentence$content)
  expect_false(grepl("(Nonconformity)", txt, fixed = TRUE) &&
               !grepl("not reliable|unreliable|noise", txt, ignore.case = TRUE))
})

test_that("VAL-benford-05 (C03) expectedMadUnderNull matches exact De Moivre binomial expectation at d=3 small n", {
  skip_if_not_installed("benford.analysis")
  priv <- bf_private(data.frame(v = 10^seq(0, 3, length.out = 50)), var = "v", digits = 3L)
  for (nn in c(30L, 100L)) {
    obs <- priv$.expectedMadUnderNull(nn, 3L)
    ex  <- bf_exact_emad(nn, 3L)
    expect_equal(obs, ex, tolerance = 1e-12)
  }
})

test_that("VAL-benford-06 (C14) small-scale continuous measurements preserve non-empty Second Order Test panel", {
  skip_if_not_installed("benford.analysis")
  set.seed(1)
  r <- bf_run(data = data.frame(v = 10^runif(200, -12, -8)), var = "v", digits = 2)
  expect_gt(r$plot$state$info$n.second.order, 0L)
})

test_that("VAL-benford-07 (C10) reportSentence agrees with Assessment 'Not assessable' when n<100 and range<2 decades", {
  skip_if_not_installed("benford.analysis")
  r <- bf_run(data = data.frame(v = seq(100, 200, length.out = 50)), var = "v", digits = 2)
  expect_identical(bf_row(r, "Assessment")$value, "Not assessable")
  expect_match(bf_strip_html(r$reportSentence$content), "Not assessable", fixed = TRUE)
})

test_that("VAL-benford-08 (C09) log10 range computation does not overflow on 1e-200..1e200", {
  skip_if_not_installed("benford.analysis")
  set.seed(10)
  x <- c(1e-200, 1e200, 10^runif(198, 0, 4))
  r <- suppressWarnings(bf_run(data = data.frame(v = x), var = "v", digits = 2))
  expect_false(identical(bf_row(r, "Assessment")$value, "Not assessable"))
})

test_that("VAL-benford-09 (C13) narrow-range warning does not round small positive values to '0 to 0'", {
  skip_if_not_installed("benford.analysis")
  r <- bf_run(data = data.frame(v = seq(0.0001, 0.004, length.out = 100)), var = "v", digits = 2)
  expect_false(grepl("0 to 0", .native_notice_text(r), fixed = TRUE))
  expect_false(grepl("0 to 0", bf_strip_html(r$dataWarning$content), fixed = TRUE))
})

test_that("VAL-benford-10 (C15) hard validation stops preserve layout (Rule 5), blank cells, and surface dataWarning + ERROR notice", {
  skip_if_not_installed("benford.analysis")
  check_hard_stop <- function(r) {
    # jamovi Library Review Rule 5: setVisible(FALSE) is option-driven only,
    # never an error mechanism; keep layout intact with blanked cells and NULL state.
    expect_true(isTRUE(r$summary$visible))
    vals <- r$summary$asDF$value
    expect_true(all(is.na(vals) | !nzchar(trimws(as.character(vals)))))
    expect_null(r$plot$state)
    expect_true(isTRUE(r$dataWarning$visible))
    expect_true(.native_notice_has(r, "ERROR"))
  }
  check_hard_stop(bf_run(data = data.frame(v = numeric(0)), var = "v", digits = 2))
  check_hard_stop(bf_run(data = data.frame(v = rep(NA_real_, 50)), var = "v", digits = 2))
  check_hard_stop(bf_run(data = data.frame(v = c(0, 10^runif(50, 0, 4))), var = "v", digits = 2))
})

test_that("VAL-benford-11 (C16) benford(data = d, var = NULL) returns welcome panel instead of crashing", {
  skip_if_not_installed("benford.analysis")
  r <- bf_run(data = data.frame(v = 10^seq(0, 3, length.out = 50)), var = NULL)
  expect_true(isTRUE(r$welcome$visible))
  expect_false(isTRUE(r$summary$visible))
})

test_that("VAL-benford-12 (C03) MAD reliability inequality text matches exact gate at N = 981, 5204, 10203", {
  skip_if_not_installed("benford.analysis")
  set.seed(1)
  r <- bf_run(data = data.frame(v = 10^runif(400, 0, 4)), var = "v", digits = 2)
  expect_match(bf_row(r, "MAD (Mean Absolute Deviation)")$interpretation, "needs N >= 5204", fixed = TRUE)
  expect_false(grepl("needs N > 5204", bf_row(r, "MAD (Mean Absolute Deviation)")$interpretation, fixed = TRUE))
})

test_that("VAL-benford-13 (C03) exact Nigrini Table 7.1 MAD cutoffs follow closed upper-bound convention", {
  skip_if_not_installed("benford.analysis")
  priv <- bf_private(data.frame(v = 10^seq(0, 3, length.out = 50)), var = "v", digits = 2L)
  expect_identical(priv$.classifyMadConformity(0.015, 1L), "Marginally acceptable conformity")
  expect_identical(priv$.classifyMadConformity(0.0150001, 1L), "Nonconformity")
  expect_identical(priv$.classifyMadConformity(0.0022, 2L), "Marginally acceptable conformity")
  expect_identical(priv$.classifyMadConformity(0.0022001, 2L), "Nonconformity")
  expect_identical(priv$.classifyMadConformity(0.00050, 3L), "Marginally acceptable conformity")
  expect_identical(priv$.classifyMadConformity(0.0005001, 3L), "Nonconformity")
})

test_that("VAL-benford-14 (C16) references include Nigrini (2012) and accurate CRAN metadata/URLs", {
  skip_if_not(file.exists("../../jamovi/benford.r.yaml"))
  ryaml <- paste(readLines("../../jamovi/benford.r.yaml", warn = FALSE), collapse = "\n")
  expect_match(ryaml, "Nigrini2012", fixed = TRUE)
  expect_match(ryaml, "Alexander2009", fixed = TRUE)
})

test_that("VAL-benford-15 (C05/C10/C14) plot legend uses selected variable name and p < 0.0001 avoids '= <'", {
  skip_if_not_installed("benford.analysis")
  set.seed(1)
  r <- bf_run(data = data.frame(my_biomarker = runif(500, 1, 10) * 10^sample(0:3, 500, TRUE)),
              var = "my_biomarker", digits = 1)
  expect_identical(r$plot$state$info$data.name, "my_biomarker")
  expect_false(grepl("= <", bf_row(r, "Chi-square Test")$interpretation, fixed = TRUE))
  expect_false(grepl("= &lt;", r$reportSentence$content, fixed = TRUE))
})

# ==============================================================================
# LIVE REGRESSION TESTS FOR INDEPENDENT-REVIEW FINDINGS (IR-benford-02..10)
# ==============================================================================

test_that("IR-benford-02 narrow-range large-N qualifies Row 2 and text MAD label alongside Not assessable", {
  skip_if_not_installed("benford.analysis")
  set.seed(10)
  r <- bf_run(data = data.frame(v = runif(6000, 10, 50)), var = "v", digits = 2)
  expect_identical(bf_row(r, "Assessment")$value, "Not assessable")
  expect_match(bf_row(r, "MAD (Mean Absolute Deviation)")$interpretation,
               "not applicable", ignore.case = TRUE)
  expect_false(grepl("MAD: [0-9.]+ \\(Nonconformity\\)", r$text$content))
})

test_that("IR-benford-03/08 guidance avoids 'patient ages' and accurately describes local decimal engine", {
  skip_if_not(file.exists("../../R/benford.b.R"))
  src <- paste(readLines("../../R/benford.b.R", warn = FALSE), collapse = "\n")
  expect_false(grepl("patient ages", src, fixed = TRUE))
  expect_match(src, "@importFrom stats dbinom pchisq", fixed = TRUE)
  expect_false(grepl("github\\.com/carloscinelli/benford\\.analysis", src))
})

test_that("IR-benford-04 elevated MAD with non-significant chisq does not claim MAD is within noise range", {
  skip_if_not_installed("benford.analysis")
  n980 <- 980L
  p1 <- log10(1 + 1 / (1:9))
  E1 <- n980 * p1
  s1 <- c(1, 1, rep(-1, 7))
  w1 <- E1 * (s1 - sum(p1 * s1))
  sc1 <- sqrt((stats::qchisq(0.95, 8) - 0.5) / sum(w1^2 / E1))
  O1 <- round(E1 + sc1 * w1)
  O1[1] <- O1[1] + (n980 - sum(O1))
  vals <- unlist(mapply(function(dig, cnt) (dig + 0.123) * 10^rep(0:3, length.out = cnt),
                        1:9, O1, SIMPLIFY = FALSE))
  r <- bf_run(data = data.frame(v = vals), var = "v", digits = 1)
  expect_identical(bf_row(r, "Assessment")$value, "No departure detected")
  expect_false(grepl("within the range expected from sampling noise alone",
                     bf_row(r, "Assessment")$interpretation, fixed = TRUE))
})

test_that("IR-benford-05 1e308 bin-summation overflow excludes overflowing summation panels instead of failing .plot()", {
  skip_if_not_installed("benford.analysis")
  set.seed(1)
  df_huge <- data.frame(v = c(10^runif(100, 300, 308), 1e308, 1e308))
  opt_cls <- get("benfordOptions", envir = bf_ns, inherits = TRUE)
  ana_cls <- get("benfordClass", envir = bf_ns, inherits = TRUE)
  ana <- ana_cls$new(options = opt_cls$new(var = "v", digits = 1L), data = df_huge)
  ana$run()
  tf <- tempfile(fileext = ".png")
  on.exit(unlink(tf), add = TRUE)
  grDevices::png(tf, width = 700, height = 500)
  ok <- ana$.__enclos_env__$private$.plot(ana$results$plot, ggtheme = NULL,
                                          theme = list(color = c("#000000")))
  grDevices::dev.off()
  expect_true(isTRUE(ok))
  expect_gt(file.info(tf)$size, 1000)
})

test_that("IR-benford-06 narrow-range small sample does not emit contradictory 1-digit sparse-bin advice", {
  skip_if_not_installed("benford.analysis")
  set.seed(10)
  r <- bf_run(data = data.frame(v = runif(50, 10, 50)), var = "v", digits = 2)
  expect_identical(bf_row(r, "Assessment")$value, "Not assessable")
  expect_false(grepl("A 1-digit analysis uses 9 bins", .native_notice_text(r), fixed = TRUE))
})

test_that("IR-benford-09 small sample <30 discloses non-positive values and nonexistent column raises clear error", {
  skip_if_not_installed("benford.analysis")
  r_sm <- bf_run(data = data.frame(v = c(-5, -2, 0, seq(1, 1000, length.out = 20))), var = "v")
  expect_match(r_sm$dataWarning$content, "zero or negative", ignore.case = TRUE)
  expect_match(.native_notice_text(r_sm), "zero or negative", ignore.case = TRUE)

  expect_error(
    bf_run(data = data.frame(v = 10^seq(0, 3, length.out = 50)), var = "no_such_col"),
    "not found in data"
  )
})

test_that("IR-benford-10 empty top-2 deviating bins still report bin identity and expected share in text2", {
  skip_if_not_installed("benford.analysis")
  set.seed(11)
  x_no12 <- sample(c(3.5, 4.5, 5.5, 6.5, 7.5, 8.5, 9.5), 200, replace = TRUE) *
    10^sample(0:3, 200, replace = TRUE)
  r <- bf_run(data = data.frame(v = x_no12), var = "v", digits = 1)
  expect_match(r$text2$content, "1, 2", fixed = TRUE)
  expect_match(r$text2$content, "47.7%", fixed = TRUE)
})

test_that("release-review: plot .createImage() performs zero dataset reads (requiresData = FALSE)", {
  skip_if_not_installed("benford.analysis")
  data("benford_test", package = "ClinicoPath")
  ns <- asNamespace("ClinicoPath")
  opt_cls <- get("benfordOptions", envir = ns)
  ana_cls <- get("benfordClass", envir = ns)

  ran <- ana_cls$new(
    options = opt_cls$new(var = "population_size", digits = 2L),
    data = benford_test
  )
  ran$run()

  reads <- 0L
  fresh <- ana_cls$new(options = ran$options, data = NULL)
  fresh$.setReadDatasetHeaderSource(function(vars) {
    benford_test[0, intersect(unlist(vars), names(benford_test)), drop = FALSE]
  })
  fresh$.setReadDatasetSource(function(vars) {
    reads <<- reads + 1L
    benford_test[intersect(unlist(vars), names(benford_test))]
  })
  fresh$init()
  fresh$.__enclos_env__$private$.data <- NULL
  img <- fresh$results$plot
  img$setState(unserialize(serialize(ran$results$plot$state, NULL)))
  ok <- fresh$.createImage(img$.__enclos_env__$private$.renderFun, img)

  expect_identical(img$requiresData, FALSE)
  expect_true(isTRUE(ok))
  expect_identical(reads, 0L)
})

test_that("release-review: reused instance clears stale outputs on invalid edit and recovers identically", {
  skip_if_not_installed("benford.analysis")
  data("benford_test", package = "ClinicoPath")
  ns <- asNamespace("ClinicoPath")
  opt_cls <- get("benfordOptions", envir = ns)
  ana_cls <- get("benfordClass", envir = ns)

  df_cur <- benford_test
  ana <- ana_cls$new(
    options = opt_cls$new(var = "population_size", digits = 2L),
    data = NULL
  )
  ana$.setReadDatasetHeaderSource(function(vars) {
    df_cur[0, intersect(unlist(vars), names(df_cur)), drop = FALSE]
  })
  ana$.setReadDatasetSource(function(vars) {
    df_cur[intersect(unlist(vars), names(df_cur))]
  })
  ana$init()
  ana$.__enclos_env__$private$.data <- NULL
  ana$run()
  expect_identical(ana$results$summary$asDF$value[1], "500")
  expect_false(is.null(ana$results$plot$state))

  # Valid -> invalid data edit must clear stale outputs while keeping layout visible (Rule 5)
  df_cur$population_size[1] <- -5
  ana$.__enclos_env__$private$.data <- NULL
  ana$run()
  sdf_inv <- ana$results$summary$asDF
  expect_null(ana$results$plot$state)
  # the stale text is replaced by the reason it is empty, not by a blank under a title
  for (item in c("text", "text2", "reportSentence"))
    expect_match(ana$results[[item]]$content, "^(<p><em>)?Not computed because the analysis stopped", info = item)
  expect_true(all(is.na(sdf_inv$value) | sdf_inv$value == ""))
  expect_true(all(is.na(sdf_inv$interpretation) | sdf_inv$interpretation == ""))
  expect_true(isTRUE(ana$results$summary$visible))
  expect_true(isTRUE(ana$results$dataWarning$visible))
  expect_true(.native_notice_has(ana$results, "ERROR"))

  # Invalid -> valid recovery must match a fresh run with zero duplicate notices
  df_cur$population_size[1] <- benford_test$population_size[1]
  ana$.__enclos_env__$private$.data <- NULL
  ana$run()
  fresh_ok <- bf_run(data = benford_test, var = "population_size", digits = 2L)
  expect_identical(ana$results$summary$asDF, fresh_ok$summary$asDF)
  expect_identical(ana$results$text$content, fresh_ok$text$content)
  expect_identical(ana$results$text2$content, fresh_ok$text2$content)
  expect_identical(.native_notice_text(ana$results), .native_notice_text(fresh_ok))
  expect_identical(ana$results$dataWarning$visible, fresh_ok$dataWarning$visible)
  expect_false(is.null(ana$results$plot$state))

  # Valid -> narrow range -> valid must clear warning and hide dataWarning again
  df_cur$population_size <- seq(10, 50, length.out = nrow(df_cur))
  ana$.__enclos_env__$private$.data <- NULL
  ana$run()
  expect_identical(ana$results$summary$asDF$value[6], "Not assessable")
  expect_true(isTRUE(ana$results$dataWarning$visible))

  df_cur$population_size <- benford_test$population_size
  ana$.__enclos_env__$private$.data <- NULL
  ana$run()
  expect_identical(ana$results$summary$asDF, fresh_ok$summary$asDF)
  expect_false(isTRUE(ana$results$dataWarning$visible))
})

test_that("security-audit #1: .handleRunError escapes HTML tags and quotes via htmltools::htmlEscape", {
  ns <- asNamespace("ClinicoPath")
  opt_cls <- get("benfordOptions", envir = ns)
  ana_cls <- get("benfordClass", envir = ns)
  ana <- ana_cls$new(options = opt_cls$new(var = "x", digits = 2L),
                     data = data.frame(x = 10^seq(0, 3, length.out = 50)))
  ana$init()
  payload <- "<img src=\"x\" onerror='alert(1)'> & check"
  ana$.__enclos_env__$private$.handleRunError(simpleError(payload))
  html_out <- ana$results$dataWarning$content
  expect_false(grepl("<img", html_out, fixed = TRUE))
  expect_match(html_out, "&lt;img src=&quot;x&quot; onerror=&#39;alert\\(1\\)&#39;&gt; &amp; check")
})

test_that("security-audit #2: .sourcifyOption omits length-0 and NA option values cleanly", {
  ns <- asNamespace("ClinicoPath")
  opt_cls <- get("benfordOptions", envir = ns)
  ana_cls <- get("benfordClass", envir = ns)
  wrapper <- get("benford", envir = ns)

  for (case in list(
    list(opt = "var", val = character(0)),
    list(opt = "var", val = NA_character_),
    list(opt = "var", val = c("a", "b")),
    list(opt = "var", val = list(`a"b` = 1)),
    list(opt = "digits", val = integer(0)),
    list(opt = "digits", val = NA_integer_),
    list(opt = "digits", val = list(`a"b` = 1))
  )) {
    an <- ana_cls$new(options = opt_cls$new(var = "x", digits = 2L),
                      data = data.frame(x = 10^seq(0, 3, length.out = 50)))
    o <- an$options$option(case$opt)
    o$value <- case$val
    src <- an$asSource()
    expect_false(grepl("var = \\)|numeric\\(\\)", src))
    ex <- parse(text = src)[[1]]
    mc <- match.call(wrapper, ex)
    for (nm in names(mc)[-1]) {
      expect_false(is.call(mc[[nm]]))
    }
  }
})

test_that("security-audit #3: .run() digits backstop rejects invalid digits under run(noThrow = TRUE)", {
  skip_if_not_installed("benford.analysis")
  data("benford_test", package = "ClinicoPath")
  ns <- asNamespace("ClinicoPath")
  opt_cls <- get("benfordOptions", envir = ns)
  ana_cls <- get("benfordClass", envir = ns)

  for (bad_d in list(0L, -1L, 4L, 10L, 1.5, NA_integer_, "abc", c(1L, 2L), integer(0))) {
    an <- ana_cls$new(options = opt_cls$new(var = "population_size", digits = 2L),
                      data = benford_test)
    o <- an$options$option("digits")
    o$value <- bad_d
    expect_no_warning({
      an$init(noThrow = TRUE)
      an$run(noThrow = TRUE)
    })
    expect_null(an$results$plot$state)
    expect_match(.native_notice_text(an$results), "invalid number of digits", ignore.case = TRUE)
  }
})
