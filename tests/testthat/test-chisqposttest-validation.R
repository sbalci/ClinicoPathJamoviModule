# Validation of chisqposttest against established base-R references.
# ---------------------------------------------------------------------------
# chisqposttest ships flagged in its own 0000.yaml: "No automated validation
# against established packages exists. Use with caution for clinical decision-
# making." This test removes that gap for its two headline outputs by pinning
#   (1) the omnibus chi-square  -> stats::chisq.test(correct = FALSE)
#   (2) the pairwise p-values   -> stats::chisq.test on each subtable
#   (3) the multiple-testing correction -> stats::p.adjust
# and checks that degenerate (zero-margin) tables are rejected with an actionable
# message rather than emitting NaN statistics.

# Deterministic 3x3 table (as weighted/count data). All cell counts are large
# enough that every 2x3 / 3x2 pairwise subtable has expected counts >= 5, so the
# module uses the chi-square test throughout (no Fisher fallback to reason about).
.chisq_validation_data <- function() {
  d <- expand.grid(rowvar = c("R1", "R2", "R3"),
                   colvar = c("C1", "C2", "C3"),
                   stringsAsFactors = TRUE)
  # expand.grid varies rowvar fastest, so this is column-major over the 3x3 table:
  #        C1  C2  C3
  #  R1    30  20  10
  #  R2    15  25  20
  #  R3    10  20  30
  d$n <- c(30, 15, 10,   20, 25, 20,   10, 20, 30)
  d
}

test_that("omnibus chi-square matches stats::chisq.test", {
  d <- .chisq_validation_data()
  tab <- xtabs(n ~ rowvar + colvar, data = d)
  ref <- chisq.test(tab, correct = FALSE)

  res <- chisqposttest(data = d, rows = "rowvar", cols = "colvar",
                       counts = "n", posthoc = "bonferroni")
  cs <- res$chisqTable$asDF

  expect_equal(as.numeric(cs$value[1]), as.numeric(ref$statistic), tolerance = 1e-6)
  expect_equal(as.integer(cs$df[1]),    as.integer(ref$parameter))
  expect_equal(as.numeric(cs$p[1]),     as.numeric(ref$p.value),   tolerance = 1e-6)
})

test_that("pairwise raw p-values and Bonferroni adjustment match base R", {
  d <- .chisq_validation_data()
  tab <- xtabs(n ~ rowvar + colvar, data = d)

  res <- chisqposttest(data = d, rows = "rowvar", cols = "colvar",
                       counts = "n", posthoc = "bonferroni")
  ph <- res$posthocTable$asDF
  expect_gt(nrow(ph), 0)

  # design guarantees expected >= 5 everywhere -> all comparisons use chi-square
  expect_true(all(grepl("chi", ph$test_method, ignore.case = TRUE)))

  # (3) adjusted p == stats::p.adjust of the reported raw p (Bonferroni)
  expect_equal(as.numeric(ph$padj),
               p.adjust(as.numeric(ph$p), method = "bonferroni"),
               tolerance = 1e-6)

  # (2) each reported raw p == chisq.test on the reconstructed subtable
  rn <- rownames(tab); cn <- colnames(tab)
  for (i in seq_len(nrow(ph))) {
    parts <- trimws(strsplit(ph$comparison[i], "vs", fixed = TRUE)[[1]])
    expect_length(parts, 2)
    a <- parts[1]; b <- parts[2]
    sub <- if (all(c(a, b) %in% rn)) tab[c(a, b), , drop = FALSE]
           else                      tab[, c(a, b), drop = FALSE]
    ref_p <- chisq.test(sub, correct = FALSE)$p.value
    expect_equal(as.numeric(ph$p[i]), as.numeric(ref_p), tolerance = 1e-6,
                 info = paste("comparison:", ph$comparison[i]))
  }
})

test_that("a zero-margin table is rejected, never returns NaN statistics", {
  # 2x3 table where column C3 has no observations in either row. dim() is 2x3 so
  # the existing < 2 dimension check passes, but the column margin is zero, which
  # makes chi-square undefined -- the guard must reject rather than emit NaN.
  d <- data.frame(
    rowvar = factor(c("R1", "R1", "R1", "R2", "R2", "R2")),
    colvar = factor(c("C1", "C2", "C3", "C1", "C2", "C3"),
                    levels = c("C1", "C2", "C3")),
    n = c(20, 15, 0, 18, 12, 0)
  )
  res <- tryCatch(
    chisqposttest(data = d, rows = "rowvar", cols = "colvar", counts = "n"),
    error = function(e) e)

  if (inherits(res, "error")) {
    # Preferred: rejected with an actionable message.
    expect_match(conditionMessage(res), "no observations|undefined|empty|at least 2",
                 ignore.case = TRUE)
  } else {
    # If the analysis still completes, it must NOT report NaN statistics.
    cs <- res$chisqTable$asDF
    expect_false(any(is.nan(as.numeric(cs$value))))
    expect_false(any(is.nan(as.numeric(cs$p))))
  }
})


# =============================================================================
# Exhaustive Validation Regression Suite (2026-12-14)
# Derived from development-scripts/validate_chisqposttest.R against independent
# mathematical, published (Agresti 2013; Cohen 1988; Holm 1979; BH 1995), and
# external-package oracles. Open defects are skip-guarded with VAL-chisqposttest-NN.
# =============================================================================

.val_expand_table <- function(mat, rname = "rows", cname = "cols") {
  rn <- rownames(mat); cn <- colnames(mat)
  r_vec <- character(0); c_vec <- character(0)
  for (i in seq_len(nrow(mat))) {
    for (j in seq_len(ncol(mat))) {
      k <- as.integer(mat[i, j])
      if (k > 0L) {
        r_vec <- c(r_vec, rep(rn[i], k))
        c_vec <- c(c_vec, rep(cn[j], k))
      }
    }
  }
  df <- data.frame(r = factor(r_vec, levels = rn), c = factor(c_vec, levels = cn))
  names(df) <- c(rname, cname)
  df
}

.val_agg_table <- function(mat, rname = "rows", cname = "cols", wname = "n") {
  rn <- rownames(mat); cn <- colnames(mat)
  g <- expand.grid(r = factor(rn, levels = rn), c = factor(cn, levels = cn))
  g$w <- as.vector(mat)
  names(g) <- c(rname, cname, wname)
  g
}

.val_hand_padjust <- function(p, method) {
  m <- length(p)
  if (method == "bonferroni") return(pmin(1, p * m))
  ord <- order(p); ps <- p[ord]
  adj_s <- if (method == "holm") {
    cummax(pmin(1, ps * (m:1)))
  } else {
    rev(cummin(rev(pmin(1, ps * m / seq_len(m)))))
  }
  out <- numeric(m); out[ord] <- adj_s; out
}

test_that("C01: omnibus uncorrected Pearson chi-square matches closed-form & Agresti (2013) Table 3.1", {
  # Oracle: exact hand arithmetic (X2 = 16/3, 8, 48) and vcd::assocstats on Agresti (2013) Table 3.1 (p. 79)
  skip_if_not_installed("vcd")
  mat1 <- matrix(c(5, 1, 1, 5), 2, byrow = TRUE, dimnames = list(c("High", "Low"), c("Pos", "Neg")))
  d1 <- rbind(.val_expand_table(mat1), data.frame(rows = factor(NA, levels = c("High", "Low")),
                                                  cols = factor("Pos", levels = c("Pos", "Neg"))))
  r1 <- chisqposttest(data = d1, rows = "rows", cols = "cols", testSelection = "chisquare")
  expect_equal(r1$chisqTable$asDF$value[1], 16 / 3, tolerance = 1e-10)
  expect_equal(r1$chisqTable$asDF$df[1], 1L)
  expect_equal(r1$chisqTable$asDF$p[1], 2 * stats::pnorm(-sqrt(16 / 3)), tolerance = 1e-10)

  mat_ag <- matrix(c(762, 327, 468, 484, 239, 477), 2, byrow = TRUE,
                   dimnames = list(c("Female", "Male"), c("Democrat", "Independent", "Republican")))
  r_ag <- chisqposttest(data = .val_agg_table(mat_ag, "Gender", "Party", "Count"),
                        rows = "Gender", cols = "Party", counts = "Count")
  vcd_ag <- vcd::assocstats(mat_ag)
  expect_equal(r_ag$chisqTable$asDF$value[1], unname(vcd_ag$chisq_tests["Pearson", "X^2"]), tolerance = 1e-8)
  expect_equal(r_ag$chisqTable$asDF$p[1], unname(vcd_ag$chisq_tests["Pearson", "P(> X^2)"]), tolerance = 1e-8)
})

test_that("C02: omnibus Fisher exact test matches exact hypergeometric enumeration (37/462 and 3/77)", {
  # Oracle: exact hand hypergeometric enumeration over fixed margins (Agresti 2013, Sec 3.5)
  mat1 <- matrix(c(5, 1, 1, 5), 2, byrow = TRUE, dimnames = list(c("High", "Low"), c("Pos", "Neg")))
  r1 <- chisqposttest(data = .val_agg_table(mat1), rows = "rows", cols = "cols", counts = "n", testSelection = "fisher")
  expect_equal(r1$chisqTable$asDF$p[1], 37 / 462, tolerance = 1e-10)
  expect_true(is.na(r1$chisqTable$asDF$value[1]))
  expect_true(is.na(r1$chisqTable$asDF$df[1]))

  mat2 <- matrix(c(4, 0, 2, 2, 0, 4), 3, byrow = TRUE, dimnames = list(c("G1", "G2", "G3"), c("Pos", "Neg")))
  r2 <- chisqposttest(data = .val_agg_table(mat2), rows = "rows", cols = "cols", counts = "n", testSelection = "fisher")
  expect_equal(r2$chisqTable$asDF$p[1], 3 / 77, tolerance = 1e-10)
})

test_that("C03: HairEyeColor Fisher Monte Carlo fallback is deterministic and notes seed", {
  # Oracle: withr::with_seed(42, stats::fisher.test(HairEyeColor, simulate.p.value = TRUE, B = 2000))
  mat_hec <- apply(datasets::HairEyeColor, c(1, 2), sum)
  d_hec <- .val_agg_table(mat_hec, "Hair", "Eye", "Count")
  r_a <- chisqposttest(data = d_hec, rows = "Hair", cols = "Eye", counts = "Count", testSelection = "fisher", seed = 42)
  r_b <- chisqposttest(data = d_hec, rows = "Hair", cols = "Eye", counts = "Count", testSelection = "fisher", seed = 42)
  expect_identical(r_a$chisqTable$asDF$p[1], r_b$chisqTable$asDF$p[1])
  expect_match(r_a$chisqTable$asDF$stat[1], "Monte Carlo", fixed = TRUE)
  expect_false(is.null(r_a$chisqTable$notes[["seed"]]$note))
})

test_that("C03 / VAL-chisqposttest-02: Fisher MC pairwise fallback resolves strong effects at alpha=0.01 when m=25", {
  # Oracle: asymptotic chi-square X2=155.5 (df=5, p=1.4e-31, V=0.686) vs B=2000 floor 1/2001*25=0.0125 >= 0.01
  mat_mc <- matrix(c(
    80, 10, 10, 10, 10, 10,
    10, 80, 10, 10, 10, 10,
    10, 10, 80, 10, 10, 10,
    10, 10, 10, 80, 10, 10,
    10, 10, 10, 10, 80, 80
  ), nrow = 5, byrow = TRUE, dimnames = list(paste0("R", 1:5), paste0("C", 1:6)))
  res <- chisqposttest(data = .val_agg_table(mat_mc), rows = "rows", cols = "cols", counts = "n",
                       testSelection = "fisher", posthoc = "bonferroni", sig = 0.01, seed = 42)
  ph <- res$posthocTable$asDF
  r5_rows <- ph[grepl("vs R5", ph$comparison, fixed = TRUE), ]
  expect_true(all(r5_rows$sig == "Yes"))
})

test_that("C04 & C05: metamorphic invariance, raw vs aggregated parity, and invalid count refusals", {
  # Oracle: mathematical invariances of Pearson chi-square and ClinicoPath bundled datasets
  raw <- as.data.frame(ClinicoPath::chisqposttest_test)
  agg <- as.data.frame(ClinicoPath::chisqposttest_aggregated)
  r_raw <- chisqposttest(data = raw, rows = "treatment", cols = "response", posthoc = "fdr")
  r_agg <- chisqposttest(data = agg, rows = "treatment", cols = "response", counts = "count", posthoc = "fdr")
  expect_equal(r_raw$chisqTable$asDF$value[1], r_agg$chisqTable$asDF$value[1], tolerance = 1e-10)
  expect_equal(r_raw$posthocTable$asDF$padj, r_agg$posthocTable$asDF$padj, tolerance = 1e-10)

  mat3 <- matrix(c(30, 10, 10, 10, 30, 10, 10, 10, 30), 3, byrow = TRUE,
                 dimnames = list(c("R1", "R2", "R3"), c("C1", "C2", "C3")))
  d3 <- .val_expand_table(mat3)
  r_base <- chisqposttest(data = d3, rows = "rows", cols = "cols")
  r_dup  <- chisqposttest(data = rbind(d3, d3), rows = "rows", cols = "cols")
  expect_equal(r_dup$chisqTable$asDF$value[1], 2 * r_base$chisqTable$asDF$value[1], tolerance = 1e-10)
  expect_equal(r_dup$posthocTable$asDF$effect_size, r_base$posthocTable$asDF$effect_size, tolerance = 1e-12)

  # Negative, fractional, and Inf counts are refused cleanly
  for (bad in list(c(10, -1, 10, 10), c(10.5, 10, 10, 10), c(Inf, 10, 10, 10))) {
    db <- data.frame(rows = factor(c("A", "A", "B", "B")), cols = factor(c("X", "Y", "X", "Y")), n = bad)
    expect_error(chisqposttest(data = db, rows = "rows", cols = "cols", counts = "n"),
                 "whole numbers")
  }
})

test_that("C05 / VAL-chisqposttest-05: rows == cols with counts does not crash with unhandled array error", {
  # Oracle: degenerate input contract (actionable refusal instead of 1D xtabs crash)
  d_dupvar <- data.frame(rows = factor(c("A", "B", "C")), n = c(10, 20, 30))
  expect_error(chisqposttest(data = d_dupvar, rows = "rows", cols = "rows", counts = "n"),
               "two different variables")
})

test_that("C06 & C09: pairwise Bonferroni, Holm, BH/FDR and chunked (m=28 > 25) match from-scratch formulas", {
  # Oracle: closed-form Holm (1979) and Benjamini-Hochberg (1995) definitions, independent of stats::p.adjust
  mat_t2 <- matrix(c(4, 0, 2, 2, 0, 4), 3, byrow = TRUE, dimnames = list(c("G1", "G2", "G3"), c("Pos", "Neg")))
  d_t2 <- .val_agg_table(mat_t2)
  raw_fis <- c(3 / 7, 1 / 35, 3 / 7)
  for (m in c("bonferroni", "holm", "fdr")) {
    r <- chisqposttest(data = d_t2, rows = "rows", cols = "cols", counts = "n", testSelection = "fisher", posthoc = m)
    expect_equal(r$posthocTable$asDF$p, raw_fis, tolerance = 1e-10)
    expect_equal(r$posthocTable$asDF$padj, .val_hand_padjust(raw_fis, m), tolerance = 1e-10)
  }

  # Chunked path (8x2 => 28 pairs > 25)
  mat_ch <- matrix(c(40, 10, 38, 12, 35, 15, 30, 20, 20, 30, 15, 35, 12, 38, 10, 40), 8, byrow = TRUE,
                   dimnames = list(paste0("G", 1:8), c("Pos", "Neg")))
  r_ch <- chisqposttest(data = .val_agg_table(mat_ch), rows = "rows", cols = "cols", counts = "n",
                        posthoc = "holm", testSelection = "chisquare")
  expect_equal(nrow(r_ch$posthocTable$asDF), 28L)
  expect_equal(r_ch$posthocTable$asDF$padj, .val_hand_padjust(r_ch$posthocTable$asDF$p, "holm"), tolerance = 1e-10)
})

test_that("C07 & C09 / VAL-chisqposttest-01: homogeneous pair is not silently dropped from m=3 Bonferroni family", {
  # Oracle: 3x2 table SubtypeA=(15,0), SubtypeB=(15,0), SubtypeC=(25,10) has 3 pairs; SubtypeA vs SubtypeC raw p=0.020638 -> Bonf m=3 gives 0.061913 (No), not 0.041275 (Yes)
  mat_h <- matrix(c(15, 0, 15, 0, 25, 10), 3, byrow = TRUE,
                  dimnames = list(c("SubtypeA", "SubtypeB", "SubtypeC"), c("Neg", "Pos")))
  res <- chisqposttest(data = .val_agg_table(mat_h), rows = "rows", cols = "cols", counts = "n",
                       testSelection = "chisquare", posthoc = "bonferroni")
  ph <- res$posthocTable$asDF
  expect_equal(nrow(ph), 3L)
  ac <- ph[ph$comparison == "SubtypeA vs SubtypeC", ]
  expect_equal(ac$padj, 3 * (2 * stats::pnorm(-sqrt(5.357142857142857))), tolerance = 1e-8)
  expect_identical(as.character(ac$sig), "No")
})

test_that("C07 / VAL-chisqposttest-03: identical row and column level names produce distinct comparison labels", {
  # Oracle: BiopsyGrade (Low/Medium/High) x ResectionGrade (Low/Medium/High) must distinguish row vs column pairs
  mat_same <- matrix(c(40, 8, 2, 5, 30, 15, 1, 4, 25), 3, byrow = TRUE,
                     dimnames = list(c("Low", "Medium", "High"), c("Low", "Medium", "High")))
  res <- chisqposttest(data = .val_agg_table(mat_same, "BiopsyGrade", "ResectionGrade", "n"),
                       rows = "BiopsyGrade", cols = "ResectionGrade", counts = "n",
                       testSelection = "chisquare", posthoc = "bonferroni")
  ph <- res$posthocTable$asDF
  expect_equal(length(unique(as.character(ph$comparison))), 6L)
  expect_identical(as.character(ph$variable), c(rep("BiopsyGrade", 3), rep("ResectionGrade", 3)))
})

test_that("C08 / VAL-chisqposttest-09: posthocTable reports df and blanks chi on Fisher rows", {
  # Oracle: non-square 3x4 table has heterogeneous pairwise df (3 for row pairs, 2 for col pairs); Fisher has no chi-square statistic
  mat_t4 <- matrix(c(40, 20, 10, 10, 15, 35, 20, 10, 10, 12, 30, 28), 3, byrow = TRUE,
                   dimnames = list(c("T1", "T2", "T3"), c("M1", "M2", "M3", "M4")))
  r4 <- chisqposttest(data = .val_agg_table(mat_t4), rows = "rows", cols = "cols", counts = "n")
  expect_true("df" %in% names(r4$posthocTable$asDF))
  expect_identical(as.integer(r4$posthocTable$asDF$df), c(3L, 3L, 3L, 2L, 2L, 2L, 2L, 2L, 2L))
  mat_t2 <- matrix(c(4, 0, 2, 2, 0, 4), 3, byrow = TRUE, dimnames = list(c("G1", "G2", "G3"), c("Pos", "Neg")))
  r2 <- chisqposttest(data = .val_agg_table(mat_t2), rows = "rows", cols = "cols", counts = "n", testSelection = "fisher")
  expect_true(all(is.na(r2$posthocTable$asDF$chi)))
  expect_true(all(is.na(r2$posthocTable$asDF$df)))
})

test_that("C11: phiCI matches boot::boot.ci BCa on standard 3x3 and preserves .Random.seed", {
  # Oracle: direct boot::boot(R=999) + boot::boot.ci(type="bca") with seed=42
  skip_if_not_installed("boot")
  mat3 <- matrix(c(30, 10, 10, 10, 30, 10, 10, 10, 30), 3, byrow = TRUE,
                 dimnames = list(c("R1", "R2", "R3"), c("C1", "C2", "C3")))
  set.seed(12345); pre <- stats::runif(3)
  res <- chisqposttest(data = .val_agg_table(mat3), rows = "rows", cols = "cols", counts = "n", phiCI = TRUE, seed = 42)
  post <- stats::runif(3)
  set.seed(12345); ref <- stats::runif(6)
  expect_equal(c(pre, post), ref, tolerance = 1e-15)
  expect_identical(res$posthocTable$asDF$phi_ci[1], "[0.258, 0.609]")
})

test_that("C11 / VAL-chisqposttest-07: phiCI computes large-N pairs via multinomial BCa and discloses percentile fallback", {
  # Oracle: Agresti (2013) Dem vs Rep has N=2191 (min cell 468); sparse 3x2 drops 54/999 resamples forcing percentile fallback
  skip_if_not_installed("boot")
  mat_ag <- matrix(c(762, 327, 468, 484, 239, 477), 2, byrow = TRUE,
                   dimnames = list(c("Female", "Male"), c("Democrat", "Independent", "Republican")))
  r_ag <- chisqposttest(data = .val_agg_table(mat_ag, "Gender", "Party", "Count"),
                        rows = "Gender", cols = "Party", counts = "Count", phiCI = TRUE, seed = 42)
  ph_ag <- r_ag$posthocTable$asDF
  dr_row <- ph_ag[ph_ag$comparison == "Democrat vs Republican", ]
  expect_true(!is.na(dr_row$phi_ci) && grepl("^\\[0\\.[0-9]{3}, 0\\.[0-9]{3}\\]$", dr_row$phi_ci))
  bounds <- as.numeric(strsplit(gsub("\\[|\\]| ", "", dr_row$phi_ci), ",")[[1]])
  expect_true(bounds[1] < dr_row$effect_size && dr_row$effect_size < bounds[2])

  mat_sp <- matrix(c(2, 18, 1, 19, 18, 2), nrow = 3, byrow = TRUE,
                   dimnames = list(c("A", "B", "C"), c("Pos", "Neg")))
  r_sp <- chisqposttest(data = .val_agg_table(mat_sp), rows = "rows", cols = "cols", counts = "n",
                        phiCI = TRUE, seed = 42)
  expect_match(paste(.native_notice_text(r_sp), r_sp$posthocTable$notes[["phici"]]$note), "percentile", ignore.case = TRUE)
})

test_that("C12 & C13: adjusted standardized residuals match Agresti (2013) Table 3.2 and plot redraws with NULL data", {
  # Oracle: Haberman (1973) / Agresti (2013) Table 3.2 (p. 81) and jamovi requiresData=FALSE redraw protocol
  skip_if_not_installed("chisq.posthoc.test")
  mat_ag <- matrix(c(762, 327, 468, 484, 239, 477), 2, byrow = TRUE,
                   dimnames = list(c("Female", "Male"), c("Democrat", "Independent", "Republican")))
  d_ag <- .val_agg_table(mat_ag, "Gender", "Party", "Count")
  r_ag <- chisqposttest(data = d_ag, rows = "Gender", cols = "Party", counts = "Count",
                        showResiduals = TRUE, plot = TRUE)
  expect_equal(unname(r_ag$plot$state$stdres[1, ]), c(4.502053521, 0.699451703, -5.315945543), tolerance = 1e-6)
  expect_equal(r_ag$plot$state$critical, stats::qnorm(1 - 0.05 / 12), tolerance = 1e-10)

  # Exact boundary |z| == 2.0 is not flagged under strict '>' (inspect the native cell classifications)
  mat_z2 <- matrix(c(30, 20, 20, 30), 2, byrow = TRUE, dimnames = list(c("A", "B"), c("X", "Y")))
  r_z2 <- chisqposttest(data = .val_agg_table(mat_z2), rows = "rows", cols = "cols", counts = "n",
                        showResiduals = TRUE, residualsCriterion = "fixed", residualsCutoff = 2.0)
  expect_equal(abs(as.vector(chisq_wide(r_z2$residualCells, "residual"))), rep(2, 4))
  expect_false(any(chisq_marked(r_z2$residualCells)))
  expect_match(r_z2$residualCells$notes$flagged$note, "None of the 4 cells", fixed = TRUE)

  # Jamovi redraw with private$.data <- NULL
  opts <- ClinicoPath:::chisqposttestOptions$new(rows = "Gender", cols = "Party", counts = "Count", plot = TRUE)
  a1 <- ClinicoPath:::chisqposttestClass$new(options = opts, data = d_ag); a1$run()
  st <- a1$results$plot$state
  a2 <- ClinicoPath:::chisqposttestClass$new(options = opts, data = d_ag); a2$init()
  a2$.__enclos_env__$private$.data <- NULL
  a2$results$plot$setState(st)
  out_img <- a2$.createImage(a2$results$plot$.__enclos_env__$private$.renderFun, a2$results$plot)
  expect_false(is.null(out_img))
})

test_that("C14 & C15: Cochran expected-count, small-n, and non-central chi-square power boundaries are exact", {
  # Oracle: Cochran (1954) 20% <5 / none <1 rules and base-R non-central pchisq(qchisq(1-alpha, df), df, ncp=N*0.09)
  # n = 19 vs n = 20
  m19 <- matrix(c(4, 5, 5, 5), 2, byrow = TRUE, dimnames = list(c("A", "B"), c("X", "Y")))
  m20 <- matrix(c(5, 5, 5, 5), 2, byrow = TRUE, dimnames = list(c("A", "B"), c("X", "Y")))
  r19 <- chisqposttest(data = .val_agg_table(m19), rows = "rows", cols = "cols", counts = "n", showAssumptionsCheck = TRUE)
  r20 <- chisqposttest(data = .val_agg_table(m20), rows = "rows", cols = "cols", counts = "n", showAssumptionsCheck = TRUE)
  expect_match(.native_notice_text(r19), "Sample too small", fixed = TRUE)
  expect_false(grepl("Sample too small", .native_notice_text(r20), fixed = TRUE))

  # E_min = 0.95 (<1, 20% <5) vs E_min = 1.00 (==1, 20% <5)
  m_e095 <- matrix(c(1, 47, 47, 48, 47, 4, 202, 202, 201, 201), 2, byrow = TRUE, dimnames = list(c("A", "B"), paste0("C", 1:5)))
  m_e100 <- matrix(c(1, 50, 50, 50, 49, 4, 199, 199, 199, 199), 2, byrow = TRUE, dimnames = list(c("A", "B"), paste0("C", 1:5)))
  expect_match(.native_notice_text(chisqposttest(data = .val_agg_table(m_e095), rows = "rows", cols = "cols", counts = "n")),
               "At least one expected count is below 1", fixed = TRUE)
  expect_false(grepl("At least one expected count is below 1",
                     .native_notice_text(chisqposttest(data = .val_agg_table(m_e100), rows = "rows", cols = "cols", counts = "n")), fixed = TRUE))

  # Power boundary for df=1, alpha=0.05 (n_req = 88): N=87 underpowered (79.9%), N=88 adequate
  m87 <- matrix(c(22, 22, 22, 21), 2, byrow = TRUE, dimnames = list(c("A", "B"), c("X", "Y")))
  m88 <- matrix(c(22, 22, 22, 22), 2, byrow = TRUE, dimnames = list(c("A", "B"), c("X", "Y")))
  a87 <- as.character(chisqposttest(data = .val_agg_table(m87), rows = "rows", cols = "cols", counts = "n", showAssumptionsCheck = TRUE)$assumptionsCheck$content)
  a88 <- as.character(chisqposttest(data = .val_agg_table(m88), rows = "rows", cols = "cols", counts = "n", showAssumptionsCheck = TRUE)$assumptionsCheck$content)
  expect_match(a87, "Power = 79.9%", fixed = TRUE)
  expect_match(a87, "n=88", fixed = TRUE)
  expect_false(grepl("underpowered", a88, fixed = TRUE))
})

test_that("C14 / VAL-chisqposttest-08: assumptionsCheck does not recommend Fisher when Fisher is already selected", {
  # Oracle: internal consistency between chisqTable, notices, and assumptionsCheck under testSelection = "fisher"
  mat1 <- matrix(c(5, 1, 1, 5), 2, byrow = TRUE, dimnames = list(c("High", "Low"), c("Pos", "Neg")))
  res <- chisqposttest(data = .val_agg_table(mat1), rows = "rows", cols = "cols", counts = "n",
                       testSelection = "fisher", showAssumptionsCheck = TRUE)
  txt <- as.character(res$assumptionsCheck$content)
  expect_false(grepl("Consider using Fisher|Chi-square test is not valid|Critical", txt, ignore.case = TRUE))
  expect_match(txt, "already from an exact test", fixed = TRUE)
})

test_that("C16: clinicalSummary Cramer's V and Cohen df* bands match effectsize::cramers_v(adjust=FALSE)", {
  # Oracle: Cohen (1988) Table 7.2.1 (cuts = c(0.1, 0.3, 0.5)/sqrt(df*)) and effectsize::cramers_v(adjust=FALSE)
  skip_if_not_installed("effectsize")
  mat3 <- matrix(c(48, 21, 21, 21, 48, 21, 21, 21, 48), 3, byrow = TRUE,
                 dimnames = list(c("A", "B", "C"), c("X", "Y", "Z")))
  v_ref <- effectsize::cramers_v(mat3, adjust = FALSE)$Cramers_v
  res <- chisqposttest(data = .val_agg_table(mat3), rows = "rows", cols = "cols", counts = "n",
                       showClinicalSummary = TRUE)
  txt <- as.character(res$clinicalSummary$content)
  expect_match(txt, sprintf("%.3f", v_ref), fixed = TRUE)
  expect_match(txt, "effect size was medium", fixed = TRUE)
})

test_that("C19 / VAL-chisqposttest-11: the overall table blanks Pearson X2/df under Fisher omnibus", {
  # Oracle: an exact test has no statistic and no degrees of freedom
  mat1 <- matrix(c(5, 1, 1, 5), 2, byrow = TRUE, dimnames = list(c("High", "Low"), c("Pos", "Neg")))
  res <- chisqposttest(data = .val_agg_table(mat1), rows = "rows", cols = "cols", counts = "n",
                       testSelection = "fisher", exportResults = TRUE)
  expect_true(is.na(res$chisqTable$asDF$value) && is.na(res$chisqTable$asDF$df))
  expect_equal(res$chisqTable$asDF$p, fisher.test(mat1)$p.value)
  expect_error(res$exportTable, "does not exist")   # the option is kept, the table is gone
})

test_that("C21 / VAL-chisqposttest-06: asSource() quotes counts column names with spaces/parentheses", {
  # Oracle: exported R code must parse and reproduce identical tables in a clean session
  mat3 <- matrix(c(30, 10, 10, 10, 30, 10, 10, 10, 30), 3, byrow = TRUE,
                 dimnames = list(c("R1", "R2", "R3"), c("C1", "C2", "C3")))
  d_sp <- .val_agg_table(mat3, "Grade (WHO)", "Marker [pos/neg]", "Freq (n)")
  opts <- ClinicoPath:::chisqposttestOptions$new(rows = "Grade (WHO)", cols = "Marker [pos/neg]", counts = "Freq (n)")
  a <- ClinicoPath:::chisqposttestClass$new(options = opts, data = d_sp); a$run()
  src <- a$asSource()
  expect_no_error(parse(text = src))
})

test_that("C11 / VAL-chisqposttest-04: phiCI footnote discloses boundary V=0 bootstrap under-coverage", {
  # Oracle: Battery F4 simulation (R=197, n_sub=80): empirical 95% coverage at V=0 is 46.2% (53.8% exclude 0)
  mat3 <- matrix(c(30, 10, 10, 10, 30, 10, 10, 10, 30), 3, byrow = TRUE,
                 dimnames = list(c("R1", "R2", "R3"), c("C1", "C2", "C3")))
  res <- chisqposttest(data = .val_agg_table(mat3), rows = "rows", cols = "cols", counts = "n", phiCI = TRUE)
  expect_match(res$posthocTable$notes[["phici"]]$note, "boundary|near 0|bias", ignore.case = TRUE)
})

test_that("C14 / VAL-chisqposttest-10: assumptionsCheck discloses independence-of-observations prerequisite", {
  # Oracle: chi-square test requires independent observations (cannot be verified from counts alone)
  mat3 <- matrix(c(30, 10, 10, 10, 30, 10, 10, 10, 30), 3, byrow = TRUE,
                 dimnames = list(c("R1", "R2", "R3"), c("C1", "C2", "C3")))
  res <- chisqposttest(data = .val_agg_table(mat3), rows = "rows", cols = "cols", counts = "n", showAssumptionsCheck = TRUE)
  expect_match(as.character(res$assumptionsCheck$content), "independen", ignore.case = TRUE)
})

test_that("C13 / VAL-chisqposttest-12: plot critical value precision avoids '2.64*' vs '> 2.64' contradiction", {
  # Oracle: exact |d_11|=2.638921 > qnorm(1-0.05/12)=2.638257 renders '2.639*' under '> 2.638'
  mat_z <- matrix(c(1001669, 2998331, 1000000, 998331, 3001669, 1000000), 2, byrow = TRUE,
                  dimnames = list(c("A", "B"), c("X", "Y", "Z")))
  d_z <- .val_agg_table(mat_z)
  opts_z <- ClinicoPath:::chisqposttestOptions$new(rows = "rows", cols = "cols", counts = "n", plot = TRUE)
  a_z <- ClinicoPath:::chisqposttestClass$new(options = opts_z, data = d_z); a_z$run()
  tmp_png <- tempfile(fileext = ".png")
  on.exit(unlink(tmp_png), add = TRUE)
  grDevices::png(tmp_png, width = 500, height = 350)
  on.exit(if (grDevices::dev.cur() > 1L) grDevices::dev.off(), add = TRUE)
  a_z$.__enclos_env__$private$.plot(a_z$results$plot, ggtheme = ggplot2::theme_minimal(), theme = list())
  grDevices::dev.off()
  p <- if (exists("get_last_plot", envir = asNamespace("ggplot2"))) ggplot2::get_last_plot() else ggplot2::last_plot()
  gb <- ggplot2::ggplot_build(p)
  expect_match(p$labels$subtitle, "> 2.638", fixed = TRUE)
  expect_false(grepl("> 2.64", p$labels$subtitle, fixed = TRUE))
  # Rendered flagged label (2.64*) strictly exceeds the rendered 3dp cutoff (2.638)
  starred <- gb$data[[2]]$label[grepl("\\*$", gb$data[[2]]$label)]
  expect_true(length(starred) == 2L)
  expect_true(all(abs(as.numeric(sub("\\*$", "", starred))) > 2.638))
})

test_that("C16 / VAL-chisqposttest-13: clinicalSummary avoids printing 'significant at alpha = 0.05 (p = 0.050)'", {
  # Oracle: exact p = 0.0499958 < 0.05 should not display rounded 'p = 0.050' alongside 'significant at alpha = 0.05'
  mat_p <- matrix(c(2549, 2451, 2451, 2549), 2, byrow = TRUE, dimnames = list(c("A", "B"), c("X", "Y")))
  res <- chisqposttest(data = .val_agg_table(mat_p), rows = "rows", cols = "cols", counts = "n", showClinicalSummary = TRUE)
  expect_false(grepl("p = 0.050", as.character(res$clinicalSummary$content), fixed = TRUE))
})

test_that("C17 / VAL-chisqposttest-14: reportSentences Methods names post-hoc adjustment when pairwise tests ran", {
  # Oracle: STROBE/SAMPL reporting standard requires Methods to name post-hoc procedure and multiplicity adjustment
  mat3 <- matrix(c(30, 10, 10, 10, 30, 10, 10, 10, 30), 3, byrow = TRUE,
                 dimnames = list(c("R1", "R2", "R3"), c("C1", "C2", "C3")))
  res <- chisqposttest(data = .val_agg_table(mat3), rows = "rows", cols = "cols", counts = "n", copyReadySentences = TRUE)
  methods_part <- sub("<h5>Results:</h5>.*", "", as.character(res$reportSentences$content))
  expect_match(methods_part, "Bonferroni|pairwise|post-hoc", ignore.case = TRUE)
})

test_that("C16 / VAL-chisqposttest-15: clinicalSummary attributes Cohen (1988) convention for Cramer's V bands", {
  # Oracle: Cohen (1988) effect-size bands are conventions and should be attributed where displayed
  mat3 <- matrix(c(30, 10, 10, 10, 30, 10, 10, 10, 30), 3, byrow = TRUE,
                 dimnames = list(c("R1", "R2", "R3"), c("C1", "C2", "C3")))
  res <- chisqposttest(data = .val_agg_table(mat3), rows = "rows", cols = "cols", counts = "n", showClinicalSummary = TRUE)
  expect_match(as.character(res$clinicalSummary$content), "Cohen", ignore.case = TRUE)
})

test_that("C15 / VAL-chisqposttest-17: ignored residualsCutoff warning also fires when plot=TRUE & showResiduals=FALSE", {
  # Oracle: plot uses the same critical value logic as residualsAnalysis
  mat3 <- matrix(c(30, 10, 10, 10, 30, 10, 10, 10, 30), 3, byrow = TRUE,
                 dimnames = list(c("R1", "R2", "R3"), c("C1", "C2", "C3")))
  res <- chisqposttest(data = .val_agg_table(mat3), rows = "rows", cols = "cols", counts = "n",
                       showResiduals = FALSE, plot = TRUE, residualsCriterion = "bonferroni", residualsCutoff = 3.0)
  expect_match(.native_notice_text(res), "cutoff box is not in use", fixed = TRUE)
})

test_that("C22 / VAL-chisqposttest-18: detailedComparisons is not left visible-empty when posthoc='none'", {
  # Oracle: result item visibility contract (visible iff populated or explained)
  mat3 <- matrix(c(30, 10, 10, 10, 30, 10, 10, 10, 30), 3, byrow = TRUE,
                 dimnames = list(c("R1", "R2", "R3"), c("C1", "C2", "C3")))
  res <- chisqposttest(data = .val_agg_table(mat3), rows = "rows", cols = "cols", counts = "n",
                       posthoc = "none", showDetailedTables = TRUE)
  expect_false(isTRUE(res$detailedComparisons$visible) && identical(as.character(res$detailedComparisons$content), "<div></div>"))
})

test_that("C18 & C19 / VAL-chisqposttest-19: detailedComparisons and notices avoid malformed 'p = <2e-16'", {
  # Oracle: format.pval() already returns '< 2.2e-16' below .Machine$double.eps; pasting after 'p = ' creates 'p = <'
  mat_sep <- diag(c(100, 100, 100)); rownames(mat_sep) <- c("A", "B", "C"); colnames(mat_sep) <- c("X", "Y", "Z")
  res <- chisqposttest(data = .val_agg_table(mat_sep), rows = "rows", cols = "cols", counts = "n",
                       showDetailedTables = TRUE, exportResults = TRUE)
  expect_false(grepl("p\\s*=\\s*(&lt;|<)", as.character(res$detailedComparisons$content)))
  expect_false(grepl("p\\s*=\\s*<", .native_notice_text(res)))
})

test_that("C19 / VAL-chisqposttest-20: posthocTable shows the bootstrap intervals and attaches seed note consistently", {
  # Oracle: the seed is named only when an interval that depends on it is shown
  mat3 <- matrix(c(30, 10, 10, 10, 30, 10, 10, 10, 30), 3, byrow = TRUE,
                 dimnames = list(c("R1", "R2", "R3"), c("C1", "C2", "C3")))
  res <- chisqposttest(data = .val_agg_table(mat3), rows = "rows", cols = "cols", counts = "n",
                       phiCI = TRUE, exportResults = TRUE, seed = 42)
  has_ci <- all(grepl("^\\[0\\.[0-9]+, [01]\\.[0-9]+\\]$", res$posthocTable$asDF$phi_ci))
  has_seed <- !is.null(res$posthocTable$notes[["seed"]]$note)
  expect_true(has_ci)
  expect_true(has_seed)
  res_no_ci <- chisqposttest(data = .val_agg_table(mat3), rows = "rows", cols = "cols", counts = "n",
                             phiCI = FALSE, exportResults = TRUE, seed = 42)
  expect_true(is.null(res_no_ci$posthocTable$notes[["seed"]]$note))
})

test_that("C25 / VAL-chisqposttest-16 & 21: refs exclude unused chisq.posthoc.test and cite cochran1954/haberman1973/pwr", {
  # Oracle: E7 citation check against chisqposttest.b.R usage and official citation("pwr")
  mat3 <- matrix(c(30, 10, 10, 10, 30, 10, 10, 10, 30), 3, byrow = TRUE,
                 dimnames = list(c("R1", "R2", "R3"), c("C1", "C2", "C3")))
  res <- chisqposttest(data = .val_agg_table(mat3), rows = "rows", cols = "cols", counts = "n")
  refs <- unlist(res$.__enclos_env__$private$.refs)
  expect_false("chisq.posthoc.test" %in% refs)
  expect_true("cochran1954" %in% refs)
  expect_true("haberman1973" %in% refs)
})

# ==============================================================================
# Independent Review Regression Tests (IR-01 through IR-13, 2026-12-14)
# ==============================================================================

test_that("IR-01: Fisher omnibus, Fisher pairwise, and error states serialize blank (no ProtoBuf d: nan)", {
  local_jamovi_protobuf()
  mat1 <- matrix(c(5, 1, 1, 5), 2, byrow = TRUE, dimnames = list(c("High", "Low"), c("Pos", "Neg")))
  r_fis2 <- chisqposttest(data = .val_agg_table(mat1), rows = "rows", cols = "cols", counts = "n", testSelection = "fisher")
  expect_true(is.na(r_fis2$chisqTable$asDF$value[1]))
  expect_true(is.na(r_fis2$chisqTable$asDF$df[1]))
  expect_false(grepl("d:\\s*nan", as.character(r_fis2$chisqTable$asProtoBuf()), ignore.case = TRUE))

  mat2 <- matrix(c(4, 0, 2, 2, 0, 4), 3, byrow = TRUE, dimnames = list(c("G1", "G2", "G3"), c("Pos", "Neg")))
  r_fis3 <- chisqposttest(data = .val_agg_table(mat2), rows = "rows", cols = "cols", counts = "n", testSelection = "fisher")
  expect_true(all(is.na(r_fis3$posthocTable$asDF$chi)))
  expect_true(all(is.na(r_fis3$posthocTable$asDF$df)))
  expect_false(grepl("d:\\s*nan", as.character(r_fis3$posthocTable$asProtoBuf()), ignore.case = TRUE))

  d_emp <- data.frame(rows = factor(character(0)), cols = factor(character(0)))
  a_emp <- ClinicoPath:::chisqposttestClass$new(
    options = ClinicoPath:::chisqposttestOptions$new(rows = "rows", cols = "cols"), data = d_emp)
  expect_error(a_emp$run(), "no (complete) rows", fixed = TRUE)
  r_emp <- a_emp$results
  expect_true(is.na(r_emp$chisqTable$asDF$value[1]))
  expect_false(grepl("d:\\s*nan", as.character(r_emp$chisqTable$asProtoBuf()), ignore.case = TRUE))
})

test_that("IR-02: Fisher exact on balanced 4x4 (N=665) does not hang and finishes promptly", {
  m4 <- matrix(c(45, 42, 40, 38, 40, 46, 41, 39, 38, 41, 47, 40, 41, 39, 38, 48), 4, byrow = TRUE,
               dimnames = list(paste0("R", 1:4), paste0("C", 1:4)))
  t0 <- proc.time()[3]
  res <- chisqposttest(data = .val_agg_table(m4), rows = "rows", cols = "cols", counts = "n",
                       testSelection = "fisher", seed = 42)
  expect_lt(proc.time()[3] - t0, 5.0)
  expect_true(is.finite(res$chisqTable$asDF$p[1]))
  expect_match(res$chisqTable$asDF$stat[1], "Monte Carlo", fixed = TRUE)
})

test_that("IR-03: ProtoBuf restore marks assumptionsCheck, todo, clinicalSummary, reportSentences stale on clearWith changes", {
  local_jamovi_protobuf()
  mat1 <- matrix(c(5, 1, 1, 5), 2, byrow = TRUE, dimnames = list(c("High", "Low"), c("Pos", "Neg")))
  a1 <- ClinicoPath:::chisqposttestClass$new(
    options = ClinicoPath:::chisqposttestOptions$new(rows = "rows", cols = "cols", counts = "n",
                                                     testSelection = "auto", showAssumptionsCheck = TRUE),
    data = .val_agg_table(mat1)
  )
  a1$init(); a1$run()
  pb1 <- a1$results$asProtoBuf()
  a2 <- ClinicoPath:::chisqposttestClass$new(
    options = ClinicoPath:::chisqposttestOptions$new(rows = "rows", cols = "cols", counts = "n",
                                                     testSelection = "fisher", showAssumptionsCheck = TRUE),
    data = .val_agg_table(mat1)
  )
  a2$init(); a2$postInit()
  a2$results$fromProtoBuf(pb1, "testSelection", character())
  expect_true(isTRUE(a2$results$assumptionsCheck$.__enclos_env__$private$.stale))
  expect_true(isTRUE(a2$results$todo$.__enclos_env__$private$.stale))

  m5 <- matrix(c(25,22,20,21,23, 21,26,22,20,22, 20,21,27,23,20, 22,20,21,26,22, 23,22,20,21,25), 5, byrow = TRUE,
               dimnames = list(paste0("R", 1:5), paste0("C", 1:5)))
  s1 <- ClinicoPath:::chisqposttestClass$new(
    options = ClinicoPath:::chisqposttestOptions$new(rows = "rows", cols = "cols", counts = "n",
                                                     testSelection = "fisher", seed = 42,
                                                     showClinicalSummary = TRUE, copyReadySentences = TRUE),
    data = .val_agg_table(m5)
  )
  s1$init(); s1$run()
  pb_s1 <- s1$results$asProtoBuf()
  s2 <- ClinicoPath:::chisqposttestClass$new(
    options = ClinicoPath:::chisqposttestOptions$new(rows = "rows", cols = "cols", counts = "n",
                                                     testSelection = "fisher", seed = 99,
                                                     showClinicalSummary = TRUE, copyReadySentences = TRUE),
    data = .val_agg_table(m5)
  )
  s2$init(); s2$postInit()
  s2$results$fromProtoBuf(pb_s1, "seed", character())
  expect_true(isTRUE(s2$results$clinicalSummary$.__enclos_env__$private$.stale))
  expect_true(isTRUE(s2$results$reportSentences$.__enclos_env__$private$.stale))
})

test_that("IR-04: posthocTable 'twolevel' footnote clears on non-significant, 2x2, and empty transitions", {
  mat2 <- matrix(c(4, 0, 2, 2, 0, 4), 3, byrow = TRUE, dimnames = list(c("G1", "G2", "G3"), c("Pos", "Neg")))
  a <- ClinicoPath:::chisqposttestClass$new(
    options = ClinicoPath:::chisqposttestOptions$new(rows = "rows", cols = "cols", counts = "n",
                                                     testSelection = "chisquare"),
    data = .val_agg_table(mat2)
  )
  a$init(); a$run()
  expect_false(is.null(a$results$posthocTable$notes[["twolevel"]]))

  mat_ns <- matrix(rep(20, 6), 3, byrow = TRUE, dimnames = list(c("G1", "G2", "G3"), c("Pos", "Neg")))
  a$.__enclos_env__$private$.data <- .val_agg_table(mat_ns); a$run()
  expect_true(is.null(a$results$posthocTable$notes[["twolevel"]]))

  mat1 <- matrix(c(5, 1, 1, 5), 2, byrow = TRUE, dimnames = list(c("High", "Low"), c("Pos", "Neg")))
  a$.__enclos_env__$private$.data <- .val_agg_table(mat1); a$run()
  expect_true(is.null(a$results$posthocTable$notes[["twolevel"]]))

  a$.__enclos_env__$private$.data <- data.frame(rows = factor(character(0)), cols = factor(character(0)), n = numeric(0))
  expect_error(a$run(), "no (complete) rows", fixed = TRUE)
  expect_true(is.null(a$results$posthocTable$notes[["twolevel"]]))
})

test_that("IR-05: HTML-tag-like category '<pT2' is sanitized in the ProtoBuf cells of every table", {
  local_jamovi_protobuf()
  mat_p <- matrix(c(40, 10, 5, 10, 35, 10, 5, 10, 40), 3, byrow = TRUE,
                  dimnames = list(c("<pT2", "pT2", ">=pT3"), c("HER2 0/1+", "HER2 2+ & FISH+", "Ki-67 >= 20%")))
  res <- chisqposttest(data = .val_agg_table(mat_p), rows = "rows", cols = "cols", counts = "n",
                       showResiduals = TRUE, showDetailedTables = TRUE)
  expect_false(grepl("<pT2", as.character(res$posthocTable$asProtoBuf()), fixed = TRUE))
  for (name in c("contingencyTable", "residualCells", "pairwiseCells"))
    expect_false(grepl("<pT2", as.character(res[[name]]$asProtoBuf()), fixed = TRUE), info = name)
  expect_equal(res$contingencyTable$asDF$rowLevel[1], "< pT2")
})

test_that("IR-06, IR-07, IR-08, IR-09, IR-10, IR-11, IR-13: clinical wording, alpha/m precision, MC B, and ultra-tight p", {
  # IR-06: weightedDataInfo warns against survey/sampling weights and drops 'count/weight'
  mat1 <- matrix(c(14, 10, 10, 14), 2, byrow = TRUE, dimnames = list(c("A", "B"), c("X", "Y")))
  r_cnt <- chisqposttest(data = .val_agg_table(mat1), rows = "rows", cols = "cols", counts = "n", showEducational = TRUE)
  w_txt <- as.character(r_cnt$weightedDataInfo$content)
  expect_match(w_txt, "frequency counts", fixed = TRUE)
  expect_match(w_txt, "survey|sampling", ignore.case = TRUE)
  expect_false(grepl("count/weight", w_txt, fixed = TRUE))
  # without the panel the note under the table says it
  r_plain <- chisqposttest(data = .val_agg_table(mat1), rows = "rows", cols = "cols", counts = "n")
  expect_false(r_plain$weightedDataInfo$visible)
  expect_match(r_plain$contingencyTable$notes$counts$note, "not survey weights", fixed = TRUE)

  # IR-07: alpha/m = 0.001/25 = 0.00004 does not print 'alpha = 0'
  mat56 <- matrix(c(80,10,10,10,10,10, 10,80,10,10,10,10, 10,10,80,10,10,10, 10,10,10,80,10,10, 10,10,10,10,80,80),
                  5, byrow = TRUE, dimnames = list(paste0("R", 1:5), paste0("C", 1:6)))
  r_mti <- chisqposttest(data = .val_agg_table(mat56), rows = "rows", cols = "cols", counts = "n",
                         sig = 0.001, posthoc = "bonferroni", showEducational = TRUE, testSelection = "chisquare")
  mti_flat <- gsub("\\s+", " ", as.character(r_mti$multipleTestingInfo$content))
  expect_match(mti_flat, "4e-05|0\\.00004")
  expect_false(grepl("\u03b1 = 0(<|\\s|$)", mti_flat))

  # IR-08: non-sparse V=0 table does not call BCa fallback 'sparse comparison(s)'
  mat_v0 <- matrix(c(1000, 1000, 1000, 1000, 1800, 200), 3, byrow = TRUE, dimnames = list(c("A", "B", "C"), c("X", "Y")))
  r_v0 <- chisqposttest(data = .val_agg_table(mat_v0), rows = "rows", cols = "cols", counts = "n", phiCI = TRUE, seed = 42)
  expect_false(grepl("for sparse comparison", .native_notice_text(r_v0), fixed = TRUE))
  expect_match(.native_notice_text(r_v0), "boundary V = 0", fixed = TRUE)

  # IR-09: residualsAnalysis guidance qualifies unadjusted 2.0 rule vs active Bonferroni criterion
  mat3 <- matrix(c(30, 10, 10, 10, 30, 10, 10, 10, 30), 3, byrow = TRUE, dimnames = list(c("R1","R2","R3"), c("C1","C2","C3")))
  r_res <- chisqposttest(data = .val_agg_table(mat3), rows = "rows", cols = "cols", counts = "n", showResiduals = TRUE)
  expect_match(sub("<table.*", "", as.character(r_res$residualsAnalysis$content)), "unadjusted|Bonferroni", ignore.case = TRUE)

  # IR-10: pairwise Fisher MC discloses B=100,000 in the posthocTable notes and reportSentences
  mat36 <- matrix(c(500,400,300,400,500,300, 300,500,400,300,400,500, 450,350,450,350,450,350), 3, byrow = TRUE,
                  dimnames = list(c("G1","G2","G3"), paste0("C", 1:6)))
  r_mc <- chisqposttest(data = .val_agg_table(mat36), rows = "rows", cols = "cols", counts = "n",
                        testSelection = "fisher", sig = 0.001, seed = 42, copyReadySentences = TRUE)
  expect_match(r_mc$posthocTable$notes$montecarlo$note, "100,000 simulated tables", fixed = TRUE)
  expect_match(as.character(r_mc$reportSentences$content), "100,000", fixed = TRUE)

  # IR-11: detailedComparisons renders an explanation rather than visible-empty '<div></div>' on 2x2
  mat_2s <- matrix(c(30, 5, 5, 30), 2, byrow = TRUE, dimnames = list(c("A", "B"), c("X", "Y")))
  r_det2 <- chisqposttest(data = .val_agg_table(mat_2s), rows = "rows", cols = "cols", counts = "n", showDetailedTables = TRUE)
  expect_false(identical(as.character(r_det2$detailedComparisons$content), "<div></div>"))

  # IR-13: ultra-tight p=0.04999999 (<0.05) never prints 'p = 0.050000' alongside 'significant at alpha = 0.05'
  mat_ut <- matrix(c(1042271, 1040271, 1040271, 1042271), 2, byrow = TRUE, dimnames = list(c("A", "B"), c("X", "Y")))
  r_ut <- chisqposttest(data = .val_agg_table(mat_ut), rows = "rows", cols = "cols", counts = "n", showClinicalSummary = TRUE)
  expect_false(grepl("p = 0.050000", as.character(r_ut$clinicalSummary$content), fixed = TRUE))
  expect_match(as.character(r_ut$clinicalSummary$content), "p = 0.04999999", fixed = TRUE)
})

test_that("Release check: empty variable selection initializes safely and full-options run populates native grids and prose", {
  df_empty_vars <- data.frame(
    Treatment = factor(c("Drug A", "Drug B", "Placebo", NA)),
    Response = factor(c("Complete", "Partial", "None", "Complete"))
  )
  # No rows or cols selected: must not crash in jmvcore::select() with invalid row.names length
  expect_no_error({
    r_empty <- chisqposttest(data = df_empty_vars)
  })
  r_empty <- chisqposttest(data = df_empty_vars)
  expect_match(as.character(r_empty$todo$content), "Welcome to Chi-Square Post-Hoc Tests", fixed = TRUE)
  expect_true(is.na(r_empty$chisqTable$asDF$stat[1]))

  # Full-options run on aggregated counts data populates every result item
  mat_full <- matrix(c(26, 9, 3, 11, 16, 7, 3, 8, 21), 3, byrow = TRUE,
                     dimnames = list(c("Drug A", "Drug B", "Placebo"), c("Complete", "Partial", "None")))
  r_all <- chisqposttest(
    data = .val_agg_table(mat_full), rows = "rows", cols = "cols", counts = "n",
    posthoc = "bonferroni", exp = TRUE, plot = TRUE, showResiduals = TRUE,
    showEducational = TRUE, showDetailedTables = TRUE, phiCI = TRUE,
    exportResults = TRUE, showClinicalSummary = TRUE, copyReadySentences = TRUE,
    showAssumptionsCheck = TRUE, showGlossary = TRUE
  )
  expect_equal(nrow(r_all$chisqTable$asDF), 1L)
  expect_equal(nrow(r_all$contingencyTable$asDF), 4L)       # three categories and the total
  expect_equal(nrow(r_all$residualCells$asDF), 3L)
  expect_equal(nrow(r_all$pairwiseCells$asDF), 3L * 3L + 3L * 4L)
  expect_true(nrow(r_all$posthocTable$asDF) == 6L)
  expect_true(r_all$posthocTable$columns$phi_ci$title == "Bootstrap 95% CI (Cram\u00e9r's V)")
  for (panel in c("assumptionsCheck", "clinicalSummary", "educationalOverview",
                  "weightedDataInfo", "residualsGuidance",
                  "residualsAnalysis", "multipleTestingInfo", "detailedComparisons",
                  "reportSentences", "glossaryPanel")) {
    expect_true(nchar(as.character(r_all[[panel]]$content)) > 20L, info = panel)
  }
  expect_true(isTRUE(r_all$plot$visible))
  expect_true(is.list(r_all$plot$state) && is.matrix(r_all$plot$state$stdres))
})

test_that("Review hygiene: silent plot render, no notice for the excl option without effect, no duplicate todo warning banner, and RNG preservation", {
  mat_small <- matrix(c(7, 1, 1, 7), 2, byrow = TRUE,
                      dimnames = list(c("A", "B"), c("X", "Y")))
  # 1. Assumption STRONG_WARNING appears in notices and is not duplicated in todo
  r_small <- chisqposttest(data = .val_agg_table(mat_small), rows = "rows", cols = "cols", counts = "n")
  expect_match(.native_notice_text(r_small), "Sample too small", fixed = TRUE)
  expect_false(r_small$todo$visible)
  expect_identical(trimws(r_small$todo$content), "")

  # 2. excl has no effect and no control, so it raises no notice
  r_excl <- chisqposttest(data = .val_agg_table(mat_small), rows = "rows", cols = "cols", counts = "n", excl = FALSE)
  expect_identical(.native_notice_text(r_excl), .native_notice_text(r_small))

  # 3. .plot() emits no ggplot2 scale-replacement message chatter
  mat3 <- matrix(c(26, 9, 3, 11, 16, 7, 3, 8, 21), 3, byrow = TRUE,
                 dimnames = list(c("Drug A", "Drug B", "Placebo"), c("Complete", "Partial", "None")))
  r_p <- chisqposttest(data = .val_agg_table(mat3), rows = "rows", cols = "cols", counts = "n", plot = TRUE)
  tf <- tempfile(fileext = ".png")
  on.exit(unlink(tf), add = TRUE)
  msgs <- character()
  png(tf, width = 600, height = 400)
  withCallingHandlers(
    print(r_p$plot),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  dev.off()
  expect_length(msgs, 0L)

  # 4. withr::local_seed() inside phiCI = TRUE leaves caller's .Random.seed untouched
  set.seed(12345)
  before_seed <- .Random.seed
  invisible(chisqposttest(data = .val_agg_table(mat3), rows = "rows", cols = "cols", counts = "n",
                          phiCI = TRUE, seed = 99))
  expect_identical(.Random.seed, before_seed)
})

test_that("Security audit: G1 syntax-pane escaping, C3 backtick column names, and I backend option backstops", {
  df_s <- data.frame(
    Treatment = factor(c("A", "A", "B", "B", "C", "C")),
    Response  = factor(c("X", "Y", "X", "Y", "X", "Y")),
    Count     = c(20, 5, 10, 15, 3, 22)
  )

  # G1a: quote-breaking, trailing-backslash, and newline strings on options stay literal strings
  payloads <- c(
    'holm", sig = {stop("X"); 0.05}, exp = "TRUE',
    "holm\\",
    "holm\n#injected"
  )
  for (nm in c("posthoc", "sig", "seed", "exp", "testSelection", "residualsCriterion", "residualsCutoff")) {
    for (p in payloads) {
      an <- ClinicoPath:::chisqposttestClass$new(
        options = ClinicoPath:::chisqposttestOptions$new(rows = "Treatment", cols = "Response"),
        data = df_s
      )
      o <- an$options$option(nm)
      o$value <- p
      src <- an$asSource()
      ex <- parse(text = src)[[1]]
      expect_identical(ex[[nm]], p)
      expect_identical(setdiff(names(as.list(ex))[-1], c("data", "rows", "cols", nm)), character(0))
      expect_false(any(vapply(as.list(ex)[-1], is.call, logical(1))))
    }
  }

  # G1b: undeclared option names and list/named-vector payloads are dropped safely
  an_u <- ClinicoPath:::chisqposttestClass$new(
    options = ClinicoPath:::chisqposttestOptions$new(rows = "Treatment", cols = "Response"),
    data = df_s
  )
  an_u$options$.addOption(jmvcore:::Option$new('posthoc = "holm", sig = {stop("X"); 0.05}, exp', TRUE))
  o_p <- an_u$options$option("posthoc")
  o_p$value <- list(`a", sig = {stop("X"); 0.05}, b` = "x")
  o_s <- an_u$options$option("seed")
  o_s$value <- c(`a", exp = TRUE` = 99L)
  ex_u <- parse(text = an_u$asSource())[[1]]
  expect_identical(names(as.list(ex_u))[-1], c("data", "rows", "cols"))

  # G1c: list payload injected into rows returns empty string instead of unescaped deparse()
  an_rl <- ClinicoPath:::chisqposttestClass$new(
    options = ClinicoPath:::chisqposttestOptions$new(rows = "Treatment", cols = "Response"),
    data = df_s
  )
  o_r <- an_rl$options$option("rows")
  o_r$value <- list(`a", sig = {stop("X"); 0.05}, b` = 1)
  expect_identical(an_rl$asSource(), "")

  # C3: column names containing backticks and function calls work in counts mode without formula parsing
  bt_col <- 'a` + stop("RCE_BACKTICK") + `b'
  df_bt <- df_s
  names(df_bt) <- c(bt_col, "Response", "Count")
  an_bt <- ClinicoPath:::chisqposttestClass$new(
    options = ClinicoPath:::chisqposttestOptions$new(rows = bt_col, cols = "Response", counts = "Count"),
    data = df_bt
  )
  an_bt$run()
  expect_equal(an_bt$results$chisqTable$asDF$value[1], 23.7012987, tolerance = 1e-5)

  # I: direct private$.run() rejects out-of-range options even when init() is bypassed
  an_bad <- ClinicoPath:::chisqposttestClass$new(
    options = ClinicoPath:::chisqposttestOptions$new(rows = "Treatment", cols = "Response", counts = "Count"),
    data = df_s
  )
  an_bad$init()
  o_sig <- an_bad$options$option("sig")
  o_sig$value <- -1
  expect_error(an_bad$.__enclos_env__$private$.run(), "Significance level")
})
