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
    expect_match(res$notices$content, "Difference changes with the level", fixed = TRUE)
    # Never graded material: the material banner stays off.
    expect_false(grepl("Material systematic difference", res$notices$content, fixed = TRUE))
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
})
