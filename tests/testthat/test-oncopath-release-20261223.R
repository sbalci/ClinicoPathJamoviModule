# Regression tests for the 2026-12-23 pre-submission critical review of OncoPath.

local({
  # Portable package resolution (never resolves a foreign installed ClinicoPath)
  pkg <- local({
    if (file.exists("../../DESCRIPTION")) read.dcf("../../DESCRIPTION", "Package")[[1]]
    else if (file.exists("DESCRIPTION")) read.dcf("DESCRIPTION", "Package")[[1]]
    else testthat::testing_package()
  })
  ns <- asNamespace(pkg)
  fn <- function(name) get(name, envir = ns, inherits = FALSE)

  # SW-A: a patient whose only row is excluded leaves every denominator; the
  # notice and the copy-ready text must say so instead of "remaining rows".
  swim_lost <- data.frame(
    id = sprintf("P%02d", 1:10), s = 0,
    e = c(3, 5, 7, 9, 11, 13, 15, 17, 19, NA),
    resp = c("CR", "PR", "PR", "SD", "PD", "PD", "SD", "CR", "PD", "CR")
  )

  test_that("swimmerplot: a patient with no usable row is named as excluded from every denominator", {
    res <- fn("swimmerplot")(data = swim_lost, patientID = "id", startTime = "s",
                             endTime = "e", responseVar = "resp", showCopyReady = TRUE)
    notices <- .native_notice_text(res)
    expect_match(notices, "1 patient has no usable row", fixed = TRUE)
    expect_match(notices, "P10", fixed = TRUE)
    copy <- res$copyReadyReport$content
    expect_match(copy, "A further patient whose start and end times were missing or invalid was excluded", fixed = TRUE)
    # SW-D: one response per patient still says the categories were taken as recorded
    expect_match(copy, "taken as recorded in the data", fixed = TRUE)
  })

  test_that("swimmerplot: no lost-patient sentence when every patient keeps a row", {
    d <- swim_lost
    d$e[10] <- 21
    res <- fn("swimmerplot")(data = d, patientID = "id", startTime = "s",
                             endTime = "e", responseVar = "resp", showCopyReady = TRUE)
    expect_false(grepl("A further patient", res$copyReadyReport$content, fixed = TRUE))
  })

  test_that("swimmerplot: a patient lost to an end before the start is not called 'missing'", {
    d <- swim_lost
    d$e[10] <- 21
    d$s[3] <- 20  # P03: start 20, end 7
    res <- fn("swimmerplot")(data = d, patientID = "id", startTime = "s",
                             endTime = "e", responseVar = "resp", showCopyReady = TRUE)
    expect_match(.native_notice_text(res), "end time before the start time", fixed = TRUE)
    copy <- res$copyReadyReport$content
    expect_match(copy, "A further patient whose start and end times were missing or invalid was excluded", fixed = TRUE)
    expect_false(grepl("no usable start and end times", copy, fixed = TRUE))
  })

  # DM-L1: a test below chance as coded (sensitivity ~0.27, specificity ~0.33;
  # the TP/FN swap of an informative test) must be flagged.
  dm_swapped <- data.frame(
    study = paste0("S", 1:8),
    tp = c(10, 12, 8, 15, 9, 11, 14, 7),
    fp = c(30, 35, 28, 40, 33, 36, 31, 29),
    fn = c(30, 28, 25, 35, 27, 30, 33, 24),
    tn = c(15, 18, 14, 20, 16, 17, 15, 13)
  )

  test_that("diagnosticmeta: below-chance pooled accuracy raises a warning and a table note", {
    res <- fn("diagnosticmeta")(data = dm_swapped, study = "study",
                                true_positives = "tp", false_positives = "fp",
                                false_negatives = "fn", true_negatives = "tn")
    expect_match(.native_notice_text(res), "worse than chance", fixed = TRUE)
    expect_match(res$bivariateresults$notes$below_chance$note, "worse than chance", fixed = TRUE)
  })

  test_that("diagnosticmeta: no below-chance warning for an informative test", {
    d <- dm_swapped
    d[, c("tp", "fn")] <- d[, c("fn", "tp")]
    res <- fn("diagnosticmeta")(data = d, study = "study",
                                true_positives = "tp", false_positives = "fp",
                                false_negatives = "fn", true_negatives = "tn")
    expect_false(grepl("worse than chance", .native_notice_text(res), fixed = TRUE))
  })

  # DM-L2: a covariate level with one study is named in a meta-regression note.
  test_that("diagnosticmeta: meta-regression names a covariate level with fewer than 3 studies", {
    d <- dm_swapped
    d[, c("tp", "fn")] <- d[, c("fn", "tp")]
    d$modality <- c(rep("CT", 4), rep("MRI", 3), "PET")
    res <- fn("diagnosticmeta")(data = d, study = "study",
                                true_positives = "tp", false_positives = "fp",
                                false_negatives = "fn", true_negatives = "tn",
                                covariate = "modality", meta_regression = TRUE)
    notes <- vapply(res$metaregression$notes, function(n) n$note, "")
    expect_true(any(grepl("PET (1)", notes, fixed = TRUE)))
  })

  # WF-R1: one row per lesion in percentage input must be named as invalid,
  # escalated when most patients repeat a visit time.
  wf_lesions <- data.frame(id = c("P1", "P1", "P2", "P2", "P3", "P3"), t = 2,
                           y = c(-50, 10, -15, 25, -40, -35))

  test_that("waterfall: repeated visit times name per-lesion data as the likely cause", {
    res <- fn("waterfall")(data = wf_lesions, patientID = "id", responseVar = "y",
                           timeVar = "t", inputType = "percentage")
    n <- .native_notice_prefixed(res)
    expect_match(n, "one row per lesion", fixed = TRUE)
    expect_match(n, "Strong warning: Repeated visit times", fixed = TRUE)
  })

  test_that("waterfall: several rows without a time variable mention lesions", {
    res <- fn("waterfall")(data = wf_lesions, patientID = "id", responseVar = "y",
                           inputType = "percentage")
    expect_match(.native_notice_text(res), "If the rows are lesions", fixed = TRUE)
  })

  # WF-R3: sort by ID draws the IDs in natural order.
  test_that("waterfall: sortBy = id draws patient IDs in natural order", {
    d <- data.frame(id = c("PT10", "PT2", "PT1", "PT3"), y = c(-40, 10, -20, 25))
    res <- fn("waterfall")(data = d, patientID = "id", responseVar = "y",
                           inputType = "percentage", sortBy = "id")
    grDevices::png(tempfile(fileext = ".png"))
    on.exit(grDevices::dev.off(), add = TRUE)
    expect_no_error(print(res$waterfallplot))
    p <- ggplot2::last_plot()
    if (is.null(p)) skip("waterfall plot object not reachable")
    labs <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$get_labels()
    expect_identical(as.character(unname(labs)), c("PT1", "PT2", "PT3", "PT10"))
  })

  # Check-module review 2026-12-23 ---------------------------------------
  test_that("diagnosticmeta: a DOR below 1 with a CI across 1 is not called worse than chance", {
    tp <- c(27, 19, 16, 15, 18, 23, 19, 26, 17, 20)
    tn <- c(17, 18, 22, 16, 20, 16, 20, 13, 27, 18)
    u <- data.frame(study = paste0("S", 1:10), tp = tp, fn = 40 - tp, tn = tn, fp = 40 - tn)
    res <- fn("diagnosticmeta")(data = u, study = "study", true_positives = "tp", false_positives = "fp",
                                false_negatives = "fn", true_negatives = "tn")
    dor <- res$bivariateresults$asDF
    dor <- dor[nrow(dor), ]
    skip_if_not(dor$estimate < 1 && dor$ci_upper > 1, "fixture no longer gives DOR < 1 with CI across 1")
    expect_false(grepl("worse than chance", .native_notice_text(res), fixed = TRUE))
    expect_match(res$bivariateresults$notes$below_chance$note, "not shown to discriminate", fixed = TRUE)
  })

  test_that("diagnosticmeta: a sparse reference level and an ordered covariate are described correctly", {
    d <- dm_swapped
    d[, c("tp", "fn")] <- d[, c("fn", "tp")]
    notes_for <- function(cov) {
      d$cov <- cov
      res <- fn("diagnosticmeta")(data = d, study = "study", true_positives = "tp", false_positives = "fp",
                                  false_negatives = "fn", true_negatives = "tn",
                                  covariate = "cov", meta_regression = TRUE)
      n <- vapply(res$metaregression$notes, function(n) n$note, "")
      n[grepl("fewer than 3 studies", n, fixed = TRUE)]
    }
    ref <- notes_for(c("CT", rep("MRI", 4), rep("US", 3)))
    expect_true(length(ref) > 0)
    expect_true(all(grepl("CT is the reference level", ref, fixed = TRUE)))
    ord <- notes_for(factor(c(rep("low", 4), rep("mid", 2), rep("high", 2)), c("low", "mid", "high"), ordered = TRUE))
    expect_true(length(ord) > 0)
    expect_true(all(grepl("polynomial-contrast", ord, fixed = TRUE)))
    br <- notes_for(c(rep("CT", 4), rep("MRI", 3), "PET [old protocol]"))
    expect_true(any(grepl("PET\u00a0[old protocol] (1)", br, fixed = TRUE)))
  })

  test_that("waterfall: numeric patient IDs sort by value under sortBy = id", {
    d <- data.frame(id = c(99999, 100000, 100001, 2, 10), y = c(-40, 10, -20, 25, -5))
    res <- fn("waterfall")(data = d, patientID = "id", responseVar = "y",
                           inputType = "percentage", sortBy = "id")
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    print(res$waterfallplot)
    b <- ggplot2::ggplot_build(ggplot2::last_plot())
    bars <- b$data[[1]][order(b$data[[1]]$x), "y"]
    expect_equal(bars, c(25, -5, -40, 10, -20))
  })

  # Audit MEDIUM (2026-12-23): one responder whose response is at their last
  # scan has an unknown duration of response, not a duration of 0.
  test_that("waterfall: naive DoR is blank for a single responder with no later assessment", {
    d <- data.frame(id = c("P1", "P1", "P2", "P2", "P3", "P3"), t = c(0, 2, 0, 2, 0, 2),
                    m = c(100, 50, 100, 90, 100, 110))
    res <- fn("waterfall")(data = d, patientID = "id", responseVar = "m", timeVar = "t",
                           inputType = "raw", measurementUnit = "mm", showResponseDuration = TRUE)
    rdt <- res$responseDurationTable
    expect_identical(rdt$getCell(rowKey = "dor_naive", "value")$value, "")
    expect_identical(rdt$getCell(rowKey = "dor_naive", "detail")$value,
                     "Not estimable: no responder has an assessment after the first response")
    expect_identical(rdt$getCell(rowKey = "dor_km", "detail")$value,
                     "Not estimable with fewer than 2 responders")
  })
})
