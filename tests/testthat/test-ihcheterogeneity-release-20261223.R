# Regression tests for the 2026-12-23 pre-submission review of ihcheterogeneity
# (findings IH-A to IH-E). Each fails on the code before the fix.

local({
  # Portable package resolution (never resolves a foreign installed ClinicoPath)
  pkg <- local({
    if (file.exists("../../DESCRIPTION")) read.dcf("../../DESCRIPTION", "Package")[[1]]
    else if (file.exists("DESCRIPTION")) read.dcf("DESCRIPTION", "Package")[[1]]
    else testthat::testing_package()
  })
  ns <- asNamespace(pkg)
  fn <- function(name) get(name, envir = ns, inherits = FALSE)
  ihc <- fn("ihcheterogeneity")

  # Three equally good measurements; each correlation (about 0.93) meets a 0.9
  # threshold as a point estimate while its lower 95% limit does not.
  set.seed(3)
  t3 <- runif(60, 20, 80)
  three <- data.frame(ws = t3 + rnorm(60, 0, 4), c1 = t3 + rnorm(60, 0, 4), c2 = t3 + rnorm(60, 0, 4))

  test_that("IH-A: with two regions the lower-CI caveat names each region; one region keeps its caveat", {
    res <- ihc(data = three, wholesection = "ws", biopsy1 = "c1", biopsy2 = "c2",
               correlation_threshold = 0.9, bias_margin = 10,
               showInterpretation = TRUE, showReportSentences = TRUE)
    txt <- "The lower 95% confidence limits of the correlations of regions 'c1' (0.886), 'c2' (0.867) with the reference are below the 0.9 threshold"
    expect_match(res$interpretation$content, txt, fixed = TRUE)
    expect_match(res$report_sentences$content, txt, fixed = TRUE)
    # The one-region caveat is unchanged.
    res <- ihc(data = three, wholesection = "ws", biopsy1 = "c1",
               correlation_threshold = 0.9, bias_margin = 10,
               showInterpretation = TRUE, showReportSentences = TRUE)
    expect_match(res$interpretation$content, "Its 95% CI extends down to 0.886, below the threshold.", fixed = TRUE)
    expect_match(res$report_sentences$content, "but the lower confidence limit does not", fixed = TRUE)
    expect_false(grepl("lower 95% confidence limits of the correlations", res$interpretation$content, fixed = TRUE))
  })

  test_that("IH-A: without a reference the caveat names each pair of regions", {
    res <- ihc(data = three, biopsy1 = "ws", biopsy2 = "c1", biopsy3 = "c2",
               correlation_threshold = 0.9, bias_margin = 10,
               showInterpretation = TRUE, showReportSentences = TRUE)
    txt <- "The lower 95% confidence limits of the correlations of the region pairs 'ws / c1' (0.886), 'ws / c2' (0.867), 'c1 / c2' (0.868)"
    expect_match(res$interpretation$content, txt, fixed = TRUE)
    expect_match(res$report_sentences$content, txt, fixed = TRUE)
  })

  # c1 compresses the scale (true slope 0.75): +8 points at low Ki-67 and -10
  # at high, both end CIs entirely beyond the margin; c2 has slope 1 and no bias.
  set.seed(5)
  t5 <- runif(60, 5, 95)
  scale_bias <- data.frame(ws = t5 + rnorm(60, 0, 3),
                           c1 = pmax(0, 50 + 0.75 * (t5 - 50) + rnorm(60, 0, 3)),
                           c2 = t5 + rnorm(60, 0, 3))

  test_that("IH-B: a slope beyond the margin at both ends is not 'neither shown' and not 'met'", {
    res <- ihc(data = scale_bias, wholesection = "ws", biopsy1 = "c1", biopsy2 = "c2",
               showInterpretation = TRUE, showReportSentences = TRUE, showSummary = TRUE)
    impact <- res$samplingbiastable$asDF$clinical_impact
    expect_match(impact[1], "Beyond the \u00b12.5 margin at both ends of the observed range; agreement across the range is not supported", fixed = TRUE)
    expect_false(grepl("inconclusive", impact[1], fixed = TRUE))
    interp <- res$interpretation$content
    expect_match(interp, "It lies beyond the \u00b12.5 margin at both ends of the observed range, so agreement across the range is not supported.", fixed = TRUE)
    expect_false(grepl("neither ruled out nor shown", interp, fixed = TRUE))
    expect_false(grepl("Agreement thresholds met", interp, fixed = TRUE))
    expect_match(interp, "Agreement not confirmed, the difference changes with the level:", fixed = TRUE)
    expect_match(res$summary$content, "agreement was not confirmed, because a difference between measurements changes with the level", fixed = TRUE)
    expect_match(.native_notice_text(res), "Difference changes with the level", fixed = TRUE)
    # Never graded material: the material banner stays off.
    expect_false(grepl("Material systematic difference", .native_notice_text(res), fixed = TRUE))
    # Control: the slope-1 region without bias alone keeps "Agreement thresholds met".
    res <- ihc(data = scale_bias, wholesection = "ws", biopsy1 = "c2", showInterpretation = TRUE)
    expect_match(res$samplingbiastable$asDF$clinical_impact[1], "ruled out, within the 5% margin", fixed = TRUE)
    expect_match(res$interpretation$content, "<strong>Agreement thresholds met:</strong>", fixed = TRUE)
  })

  test_that("IH-C: ordinal scores - Methods and methodology do not describe margin rules that were not applied", {
    set.seed(8)
    al <- data.frame(ref = sample(c(0, 2:8), 40, TRUE))
    al$c1 <- pmin(8, pmax(0, al$ref + sample(-1:1, 40, TRUE)))
    al$c2 <- pmin(8, pmax(0, al$ref + sample(-1:1, 40, TRUE)))
    res <- ihc(data = al, wholesection = "ref", biopsy1 = "c1", biopsy2 = "c2",
               showReportSentences = TRUE, showAssumptions = TRUE)
    rep <- res$report_sentences$content
    expect_false(grepl("ruled out when its 90% CI lay within the margin", rep, fixed = TRUE))
    expect_match(rep, "the percentage-margin rules were not applied", fixed = TRUE)
    expect_match(res$assumptions$content, "The percentage-margin rules (ruled out, material) were not applied", fixed = TRUE)
  })

  data("ihcheterogeneity_test", package = pkg, envir = environment())
  bundled <- ihcheterogeneity_test

  test_that("IH-D: the summary prints the ICC with the precision of the table (0.897 is 'Good', not 0.90)", {
    res <- ihc(data = bundled, wholesection = "wholesection", biopsy1 = "biopsy1", biopsy2 = "biopsy2",
               biopsy3 = "biopsy3", biopsy4 = "biopsy4", showSummary = TRUE)
    expect_match(res$summary$content, "Good (ICC = 0.897)", fixed = TRUE)
    expect_match(res$summary$content, "Average correlation of 0.921", fixed = TRUE)
  })

  test_that("IH-D: a CV next to a band edge is never printed on the other side of it", {
    cls <- fn("ihcheterogeneityClass")
    obj <- cls$new(options = fn("ihcheterogeneityOptions")$new())
    fmt <- obj$.__enclos_env__$private$.fmtCV
    expect_identical(fmt(10.04, 20), "10.04")
    expect_identical(fmt(20.03, 20), "20.03")
    expect_identical(fmt(12.6, 20), "12.6")
  })

  test_that("IH-E: every comparison not ruled out is named, not only the largest", {
    res <- ihc(data = bundled, wholesection = "wholesection", biopsy1 = "biopsy1", biopsy2 = "biopsy2",
               biopsy3 = "biopsy3", biopsy4 = "biopsy4", showInterpretation = TRUE, showReportSentences = TRUE)
    txt <- "The differences of regions 'biopsy1', 'biopsy2' from the reference were not ruled out either."
    expect_match(res$interpretation$content, txt, fixed = TRUE)
    expect_match(res$report_sentences$content, txt, fixed = TRUE)
  })

  test_that("IH-B: a level-dependent difference never softens a moderate or inadequate grade", {
    verdict <- fn("ihcheterogeneityClass")$private_methods$.verdict
    m <- list(level_beyond = TRUE, overall_corr = 0.6, within_cv = 37.9)
    expect_identical(verdict(m, 20, 0.8), "inadequate")
    m$overall_corr <- 0.7; m$within_cv <- 25
    expect_identical(verdict(m, 20, 0.8), "moderate")
    m$overall_corr <- 0.95; m$within_cv <- 10
    expect_identical(verdict(m, 20, 0.8), "level")
    m$level_beyond <- FALSE; m$bias_equivalent <- TRUE
    expect_identical(verdict(m, 20, 0.8), "met")
  })

  # Follow-ups of the 2026-12-23 check-module review ------------------------
  priv_of <- function(df, ...) {
    opts <- fn("ihcheterogeneityOptions")$new(...)
    a <- fn("ihcheterogeneityClass")$new(options = opts, data = df)
    a$init(); suppressWarnings(a$run())
    a$.__enclos_env__$private
  }

  test_that("IH-B: a level difference carried by one high-level case is not 'beyond the margin'", {
    # Null data (same Ki-67, multiplicative error): the slope rests on cases 7-8.
    d <- data.frame(ws = c(34.5, 11.2, 10.2, 12.1, 13.7, 0.8, 42, 55.8, 13.9, 16.1, 26.5, 30.6),
                    c1 = c(32.4, 12.9, 14.1, 18.8, 13.2, 1.5, 63.4, 69.2, 8.1, 15.4, 32.3, 39.4))
    res <- ihc(data = d, wholesection = "ws", biopsy1 = "c1", showInterpretation = TRUE)
    expect_false(grepl("Agreement not confirmed, the difference changes with the level", res$interpretation$content, fixed = TRUE))
    expect_false(grepl("Beyond the", res$samplingbiastable$asDF$clinical_impact[1], fixed = TRUE))
    # A robust slope (60 cases, slope 0.75) still is.
    res <- ihc(data = scale_bias, wholesection = "ws", biopsy1 = "c1", showInterpretation = TRUE)
    expect_match(res$interpretation$content, "Agreement not confirmed, the difference changes with the level", fixed = TRUE)
  })

  test_that("numbers near a threshold, band edge or margin never print on the wrong side", {
    P <- priv_of(three, wholesection = "ws", biopsy1 = "c1")
    m <- list(has_reference = TRUE, ref_corr = c(c1 = 0.93, c2 = 0.95),
              ref_ci = list(c1 = c(0.8996, 0.96), c2 = c(0.92, 0.97)))
    expect_match(P$.ciBelowText(m, 0.9), "'c1' (0.8996)", fixed = TRUE)
    expect_identical(P$.fmtCV(10.00004, 20), "10.00004")
    expect_identical(P$.fmtCV(20.00004, 20), "20.00004")
    expect_identical(P$.fmtCV(12.34, 20), "12.3")
    r <- list(margin_abs = 2.46, prop = list(fit = c(3.6, -1), ends = c(10, 90)),
              end_ci90 = rbind(c(2.47, 4.7), c(-2, 0)))
    ev <- P$.endValues(r)
    expect_false(identical(ev$margin, ev$ci[1, 1]))
  })

  test_that("IH-E: a second comparison beyond the margin is described in full", {
    set.seed(21)
    t <- runif(80, 5, 95)
    dfp <- data.frame(a = t + rnorm(80, 0, 1.5), b = t + rnorm(80, 0, 1.5), c = t - 0.25 * (t - 50) + rnorm(80, 0, 1.5))
    res <- ihc(data = dfp, biopsy1 = "a", biopsy2 = "b", biopsy3 = "c", showInterpretation = TRUE)
    impact <- res$samplingbiastable$asDF$clinical_impact
    skip_if_not(sum(grepl("^Changes with the level.*Beyond the", impact)) >= 2, "fixture no longer gives two beyond-margin pairs")
    interp <- res$interpretation$content
    expect_match(interp, "The difference between regions 'c' and 'a' changes with the level", fixed = TRUE)
    expect_match(interp, "The difference between regions 'c' and 'b' changes with the level", fixed = TRUE)
    expect_false(grepl("'c' vs 'b' was not ruled out either", interp, fixed = TRUE))
  })

  # Audit MEDIUM (2026-12-23): a value printed beside the margin, threshold or
  # ICC band edge it was judged against keeps the decimals that put it on its
  # true side ("5.0%" beside "inconclusive at the 5% margin" for a limit of 5.04).
  ihc_private <- function(...) {
    a <- fn("ihcheterogeneityClass")$new(options = fn("ihcheterogeneityOptions")$new(...),
                                         data = data.frame(x = 1))
    list(a = a, p = a$.__enclos_env__$private)
  }

  test_that("percentage CIs beside the margin print on their true side", {
    p <- ihc_private(bias_margin = 5)$p
    r <- list(rel = 2, rel_ci90 = c(-1.2, 5.04), rel_ci_material = c(-2.5, 6.1), level_material = 0.95,
              constant = FALSE, material = FALSE, equivalent = FALSE, prop_shown = FALSE,
              name = "A", pooled = FALSE, pair = FALSE, mean_diff = 1.5)
    expect_identical(p$.impactText(r), "+2.0% (90% CI -1.20% to 5.04%): inconclusive at the 5% margin")
    expect_match(p$.openRowSentence(r, list(r)), "(90% CI -1.20% to 5.04%)", fixed = TRUE)
    mat <- modifyList(r, list(rel = 7, material = TRUE, rel_ci_material = c(5.04, 9.1)))
    expect_identical(p$.impactText(mat), "+7.0% (95% CI 5.04% to 9.10%): shown to exceed the 5% margin")
    expect_match(p$.biasSentence(mat), "95% CI 5.04% to 9.10%", fixed = TRUE)
    # A limit clear of the margin keeps one decimal.
    expect_identical(p$.impactText(modifyList(r, list(rel_ci90 = c(-1.2, 4.3)))),
                     "+2.0% (90% CI -1.2% to 4.3%): inconclusive at the 5% margin")
  })

  test_that("correlations, the summary threshold and the ICC print on their true side", {
    p <- ihc_private()$p
    m <- list(has_reference = TRUE, overall_corr = 0.85, overall_ci = c(0.7996, 0.95), ref_corr = c(A = 0.85),
              shown_below = character(0), point_below = character(0), within_cv = 10, bias_rows = list(),
              reference_constant = FALSE, ordinal = FALSE, unassessed = character(0))
    expect_match(p$.formatClinicalAssessment(m, 20, 0.8),
                 "Its 95% CI extends down to 0.7996, below the threshold.", fixed = TRUE)

    s <- ihc_private(correlation_threshold = 0.825, showSummary = TRUE)
    s$p$.generatePlainLanguageSummary(list(
      has_reference = TRUE, overall_corr = 0.823, shown_below = character(0), within_cv = 10,
      icc = 0.90004, icc_lower = 0.85, icc_upper = 0.95, icc_method = "icc", bias_rows = list(),
      n_biopsies = 1, n_cases = 20, ordinal = FALSE, reference_constant = FALSE,
      unassessed = character(0), point_below = character(0)))
    summary <- s$a$results$summary$content
    expect_match(summary, "Average correlation of 0.823, below your 0.825 threshold.", fixed = TRUE)
    expect_match(summary, "Excellent reliability band (ICC = 0.90004).", fixed = TRUE)
  })
})
