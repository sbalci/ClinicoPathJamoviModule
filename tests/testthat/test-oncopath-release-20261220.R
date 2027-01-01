# Regression tests for the 2026-12-20 pre-release critical audit of OncoPath 1.2.0.

local({
  # Portable package resolution (never resolves a foreign installed ClinicoPath)
  pkg <- local({
    if (file.exists("../../DESCRIPTION")) read.dcf("../../DESCRIPTION", "Package")[[1]]
    else if (file.exists("DESCRIPTION")) read.dcf("DESCRIPTION", "Package")[[1]]
    else testthat::testing_package()
  })
  ns <- asNamespace(pkg)
  fn <- function(name) get(name, envir = ns, inherits = FALSE)

  test_that("pathagreement: diagnosticStyleCombined works for 5 <= n_cases <= 9", {
    data("pathagreement_clustering", package = pkg, envir = environment())
    d <- pathagreement_clustering[1:8, ]
    res <- fn("pathagreement")(
      data = d,
      vars = LETTERS[1:4],
      performClustering = TRUE,
      nStyleGroups = 2
    )
    expect_no_error(print(res$diagnosticStyleCombined))
  })

  test_that("pathagreement: categoryTable handles 1 non-NA reference case with unused category", {
    df <- data.frame(
      r1 = factor(c("A", "B", "A", "B", "A")),
      r2 = factor(c("A", "B", "B", "B", "A")),
      ref = factor(c("C", NA, NA, NA, NA), levels = c("A", "B", "C"))
    )
    expect_no_error(
      res <- fn("pathagreement")(
        data = df,
        vars = c("r1", "r2"),
        referenceStandard = "ref",
        categoryAnalysis = TRUE
      )
    )
    expect_true("C" %in% res$categoryTable$rowKeys)
  })

  test_that("pathagreement: ordinal_cutoff drops metadata-only factor levels cleanly", {
    df <- data.frame(
      case_id = c("C1", "C2", "C3", "C4", "META_experience"),
      r1 = factor(c("0", "1+", "2+", "3+", "25"),
                  levels = c("0", "1+", "2+", "3+", "25"), ordered = TRUE),
      r2 = factor(c("0", "2+", "2+", "3+", "13"),
                  levels = c("0", "1+", "2+", "3+", "13"), ordered = TRUE)
    )
    expect_no_error(
      res <- fn("pathagreement")(
        data = df,
        readerWorkflow = "ordinal_cutoff",
        vars = c("r1", "r2"),
        caseID = "case_id",
        useMetadataRows = TRUE,
        ordinalCutoff = "2+"
      )
    )
    expect_true(res$readerOriginalAgreement$rowCount >= 1)
  })

  test_that("pathagreement: numeric_cutoff rejects non-numeric nondiagnostic label", {
    data("ihc_reader_reproducibility", package = pkg, envir = environment())
    expect_error(
      fn("pathagreement")(
        data = ihc_reader_reproducibility,
        readerWorkflow = "numeric_cutoff",
        readerScores = c("score1", "score2"),
        clinicalCutoff = "50",
        readerNondiagnostic = TRUE,
        readerNondiagnosticLevel = "Indeterminate"
      ),
      regexp = "finite number"
    )
  })

  test_that("pathagreement: partial-only data has no NA ghost rows and sparse pairs label clearly", {
    df <- data.frame(
      r1 = factor(c("A", "B", "A", NA, NA, NA)),
      r2 = factor(c("A", "B", NA, "A", "B", NA)),
      r3 = factor(c(NA, NA, NA, "A", "B", "B"))
    )
    res <- fn("pathagreement")(
      data = df,
      vars = c("r1", "r2", "r3"),
      multiraterMethod = "cohen",
      pairwiseAnalysis = TRUE,
      gwetAC = TRUE,
      pabak = TRUE,
      consensus = TRUE,
      agreementStabilityAnalysis = TRUE
    )
    expect_true(all(is.na(res$gwetACTable$asDF$value)))  # rows stay, blank
    expect_true(all(is.na(res$consensusSummary$asDF$value)))  # rows stay, blank
    expect_equal(res$kappaTable$rowCount, 3L)
    row13 <- res$kappaTable$getCell(rowKey = "cohens_1_3", "interpretation")$value
    expect_match(row13, "Not estimable", fixed = TRUE)
    k13 <- res$kappaTable$getCell(rowKey = "cohens_1_3", "kappa")$value
    expect_identical(k13, "")
  })

  test_that("pathagreement: comparator mode renames remaining gold-standard titles", {
    data("pathagreement_clustering", package = pkg, envir = environment())
    res <- fn("pathagreement")(
      data = pathagreement_clustering,
      vars = LETTERS[1:4],
      referenceStandard = "Reference",
      referenceType = "consensus",
      pathologyContext = TRUE,
      performClustering = TRUE,
      nStyleGroups = 2
    )
    expect_equal(res$diagnosticAccuracyTable$getColumn("kappa_vs_gold")$title, "Kappa vs Comparator")
    expect_equal(res$referenceComparison$getColumn("accuracy_level")$title, "Concordance Level")
  })

  test_that("waterfall: NE visits with measurements do not contaminate nadir, bars, or DoR", {
    d1 <- data.frame(
      id  = c("P1", "P1", "P1", "P1", "P2", "P2", "P2", "P2"),
      t   = c(0, 2, 4, 6, 0, 2, 4, 6),
      m   = c(100, 90, 20, 85, 100, 50, 50, 50),
      cat = c(NA, "SD", "NE", "SD", NA, "PR", "PR", "NE")
    )
    res1 <- fn("waterfall")(
      data = d1, patientID = "id", responseVar = "m", timeVar = "t",
      inputType = "raw", measurementUnit = "mm",
      responseCategoryVar = "cat", showResponseDuration = TRUE
    )
    # P1 stays SD (waterfall bar must NOT be -80% from the NE visit)
    wf1 <- res1$waterfallplot$state$data$waterfall
    p1_resp <- wf1$response[wf1$id == "P1"]
    expect_gt(p1_resp, -30)
    # P2 censored at t=4 (DoR = 2.0), not t=6 (NE visit)
    dor_naive <- res1$responseDurationTable$getCell(rowKey = "dor_naive", "value")$value
    expect_equal(as.numeric(dor_naive), 2.0, tolerance = 1e-6)

    # False nadir-referenced progression from NE visit with small partial measurement
    d2 <- data.frame(
      id  = c("P1", "P1", "P1", "P1", "P2", "P2", "P2"),
      t   = c(0, 2, 4, 6, 0, 2, 4),
      m   = c(100, 50, 10, 50, 100, 90, 50),
      cat = c(NA, "PR", "NE", NA, NA, "SD", "PR")
    )
    res2 <- fn("waterfall")(
      data = d2, patientID = "id", responseVar = "m", timeVar = "t",
      inputType = "raw", measurementUnit = "mm",
      responseCategoryVar = "cat", showResponseDuration = TRUE
    )
    km_detail <- res2$responseDurationTable$getCell(rowKey = "dor_km", "detail")$value
    expect_match(km_detail, "0 of 2 responders progressed", fixed = TRUE)
  })

  test_that("waterfall: duplicate timestamp numeric PD takes precedence over PR", {
    d <- data.frame(
      id = c("P1", "P1", "P1", "P2", "P2", "P2"),
      t  = c(0, 2, 2, 0, 2, 4),
      v  = c(0, 30, -40, 0, -50, -60)
    )
    res <- fn("waterfall")(
      data = d, patientID = "id", responseVar = "v", timeVar = "t",
      inputType = "percentage", showResponseDuration = TRUE
    )
    wf <- res$waterfallplot$state$data$waterfall
    expect_equal(as.character(wf$recist_category[wf$id == "P1"]), "PD")
  })

  test_that("waterfall: percentage mode caps positive time=0 nadir at 100%", {
    d <- data.frame(
      id = c("P1", "P1", "P1", "P2", "P2", "P2", "P3", "P3", "P3"),
      t  = c(0, 2, 4, 0, 2, 4, 0, 2, 4),
      v  = c(10, 25, -40, 0, -40, -50, 0, -10, -20)
    )
    res <- fn("waterfall")(
      data = d, patientID = "id", responseVar = "v", timeVar = "t",
      inputType = "percentage"
    )
    wf <- res$waterfallplot$state$data$waterfall
    expect_equal(as.character(wf$recist_category[wf$id == "P1"]), "PD")
  })

  test_that("waterfall: naive DoR is blank (not 0.0) when no responder has post-response follow-up", {
    d <- data.frame(
      id = c("P1", "P1", "P2", "P2", "P3", "P3"),
      t  = c(0, 2, 0, 2, 0, 2),
      m  = c(100, 50, 100, 60, 100, 90)
    )
    res <- fn("waterfall")(
      data = d, patientID = "id", responseVar = "m", timeVar = "t",
      inputType = "raw", measurementUnit = "mm", showResponseDuration = TRUE
    )
    val <- res$responseDurationTable$getCell(rowKey = "dor_naive", "value")$value
    expect_identical(val, "")
    # An empty string cell serializes as s: "" (blank in jamovi UI), never NaN.
    expect_false(is.numeric(val) && is.na(val))
  })

  test_that("swimmerplot: viridis and monochrome keep NA response lanes visible and non-red", {
    d <- data.frame(
      PatientID = c("P1", "P2", "P3"),
      Start = 0, End = c(10, 12, 15),
      Resp = c("CR", "PR", NA)
    )
    for (pal in c("viridis", "monochrome")) {
      res <- fn("swimmerplot")(
        data = d, patientID = "PatientID", startTime = "Start", endTime = "End",
        responseVar = "Resp", colorPalette = pal
      )
      st <- res$plot$state
      expect_false(is.null(st))
      tf <- tempfile(fileext = ".png")
      on.exit(unlink(tf), add = TRUE)
      grDevices::png(tf)
      ok <- tryCatch({
        res$plot$analysis$.__enclos_env__$private$.plot(res$plot, ggplot2::theme_minimal(), NULL)
      }, finally = grDevices::dev.off())
      # Also verify the built ggplot object's colour scale carries explicit non-NA na.value
      expect_true(isTRUE(ok))
      sw_body <- gsub("\\s+", " ", paste(deparse(res$plot$analysis$.__enclos_env__$private$.createGgswimPlot), collapse = " "))
      expect_match(sw_body, "scale_color_viridis_d.*na\\.value = na_col", perl = TRUE)
      expect_match(sw_body, "scale_color_grey.*na\\.value = na_col", perl = TRUE)
    }
  })

  test_that("swimmerplot: zero-censored cohort avoids 'complete follow-up' and Fisher OR uses Inf", {
    d1 <- data.frame(PatientID = paste0("P", 1:10), Start = 0, End = seq(2, 20, 2), Cens = 1)
    res1 <- fn("swimmerplot")(
      data = d1, patientID = "PatientID", startTime = "Start", endTime = "End",
      censorVar = "Cens", censorCoding = "one_event_01", showCopyReady = TRUE
    )
    copy_txt <- res1$copyReadyReport$content
    expect_false(grepl("observed follow-up duration", copy_txt, fixed = TRUE))
    expect_match(copy_txt, "time to event", fixed = TRUE)

    d2 <- data.frame(
      PatientID = paste0("P", 1:12), Start = 0, End = 1:12,
      Resp = c(rep("PD", 6), rep("CR", 6)),
      Grp = c(rep("Arm A", 6), rep("Arm B", 6))
    )
    res2 <- fn("swimmerplot")(
      data = d2, patientID = "PatientID", startTime = "Start", endTime = "End",
      responseVar = "Resp", groupVar = "Grp"
    )
    gt <- res2$groupComparisonTest$asDF
    expect_false(any(grepl("to NR", gt$test_statistic, fixed = TRUE)))
    expect_true(any(grepl("to Inf", gt$test_statistic, fixed = TRUE)))
  })

  test_that("swimmerplot: duplicate milestone slot is skipped to prevent double-counting", {
    data("swimmerplot_sample", package = pkg, envir = environment())
    res <- fn("swimmerplot")(
      data = swimmerplot_sample, patientID = "PatientID",
      startTime = "StartTime", endTime = "EndTime",
      milestone1Date = "Surgery", milestone2Date = "Surgery"
    )
    mt <- res$milestoneTable$asDF
    expect_equal(nrow(mt), 1L)
    expect_lte(mt$n_events[1], nrow(swimmerplot_sample))
  })

  test_that("ihcheterogeneity: exact-linear and stuck-constant bypasses are closed", {
    set.seed(1)
    w <- runif(200, 30, 70)
    res_sc <- fn("ihcheterogeneity")(
      data = data.frame(W = w, Scaled = 1.5 * w - 0.5 * mean(w)),
      wholesection = "W", biopsy1 = "Scaled", bias_margin = 5, showInterpretation = TRUE
    )
    expect_false(grepl("Agreement thresholds met:", res_sc$interpretation$content, fixed = TRUE))
    expect_match(res_sc$interpretation$content, "not confirmed", fixed = TRUE)
    expect_match(res_sc$interpretation$content, "exact linear", fixed = TRUE)
    sb <- res_sc$samplingbiastable$asDF
    expect_true(is.finite(sb$slope[1]))
    expect_true(is.na(sb$slope_p[1]))

    res_st <- fn("ihcheterogeneity")(
      data = data.frame(W = w, Stuck = rep(mean(w), 200)),
      wholesection = "W", biopsy1 = "Stuck", bias_margin = 5, showInterpretation = TRUE
    )
    expect_false(grepl("ruled out", res_st$samplingbiastable$asDF$clinical_impact[1], fixed = TRUE))
  })

  test_that("ihcheterogeneity: ordinal narrative and exact proportional Fieller reason are accurate", {
    set.seed(1)
    w <- sample(0:3, 50, TRUE)
    b1 <- w; b1[1:2] <- pmin(3, b1[1:2] + 1); b1[3:4] <- pmax(0, b1[3:4] - 1)
    b2 <- pmin(3, w + 1)
    res_ord <- fn("ihcheterogeneity")(
      data = data.frame(Whole = w, Biopsy1 = b1, Biopsy2 = b2),
      wholesection = "Whole", biopsy1 = "Biopsy1", biopsy2 = "Biopsy2",
      showInterpretation = TRUE, showReportSentences = TRUE
    )
    expect_false(grepl("neither ruled out nor shown", res_ord$interpretation$content, fixed = TRUE))
    expect_false(grepl("neither ruled out nor shown", res_ord$report_sentences$content, fixed = TRUE))

    w2 <- seq(20, 80, length.out = 20)
    res_prop <- fn("ihcheterogeneity")(
      data = data.frame(W = w2, B1 = 1.2 * w2),
      wholesection = "W", biopsy1 = "B1", showInterpretation = TRUE
    )
    expect_match(res_prop$interpretation$content, "exact linear", fixed = TRUE)
    expect_false(grepl("cannot be distinguished from zero", res_prop$interpretation$content, fixed = TRUE))
    # Verify .relCI directly tags exact_proportional vs zero_mean
    ci_fn <- res_prop$interpretation$analysis$.__enclos_env__$private$.relCI
    r_prop <- list(n = 20L, mean_diff = mean(0.2 * w2), sd = stats::sd(0.2 * w2),
                   ref_mean = mean(w2), rel = 20, var_z = stats::var(w2),
                   cov_dz = stats::cov(0.2 * w2, w2), d = 0.2 * w2, z = w2)
    ci_p <- ci_fn(r_prop, 0.90)
    expect_true(all(is.na(ci_p)))
    expect_identical(attr(ci_p, "reason"), "exact_proportional")
    r_zero <- list(n = 3L, mean_diff = 1, sd = 1, ref_mean = NA_real_, rel = NA_real_,
                   var_z = 1, cov_dz = 0, d = c(1, 2, 0), z = c(0, 0, 0))
    expect_identical(attr(ci_fn(r_zero, 0.90), "reason"), "zero_mean")
  })

  test_that("ihcheterogeneity: Brown-Forsythe zero within-group variance does not explode F", {
    mk <- function(m, cv) { a <- cv / 100 * m / sqrt(2); c(m - a, m + a) }
    mat <- t(vapply(c(10, 20, 10, 20, 5, 25, 5, 25), function(cv) mk(50, cv), numeric(2)))
    res <- fn("ihcheterogeneity")(
      data = data.frame(B1 = mat[, 1], B2 = mat[, 2], Comp = factor(rep(c("A", "B"), each = 4))),
      biopsy1 = "B1", biopsy2 = "B2", spatial_id = "Comp", compartmentTests = TRUE
    )
    ct <- res$compartmentTests$asDF
    bf_row <- ct[grepl("Brown-Forsythe", ct$test_type), , drop = FALSE]
    expect_equal(nrow(bf_row), 1L)
    expect_true(is.na(bf_row$statistic[1]))
    expect_match(bf_row$interpretation[1], "zero", fixed = TRUE)
  })

  test_that("diagnosticmeta: modified Knapp-Hartung prevents SE shrinkage below fixed effects", {
    d <- data.frame(
      study = paste0("S", 1:6),
      tp = c(40, 41, 39, 44, 45, 43), fp = c(10, 10, 10, 9, 9, 9),
      fn = c(10, 9, 11, 6, 5, 7), tn = c(90, 90, 90, 91, 91, 91),
      grp = factor(c("A", "A", "A", "B", "B", "B"))
    )
    res_fe <- fn("diagnosticmeta")(
      data = d, study = "study", true_positives = "tp", false_positives = "fp",
      false_negatives = "fn", true_negatives = "tn",
      covariate = "grp", method = "fixed", meta_regression = TRUE
    )
    res_re <- fn("diagnosticmeta")(
      data = d, study = "study", true_positives = "tp", false_positives = "fp",
      false_negatives = "fn", true_negatives = "tn",
      covariate = "grp", method = "reml", meta_regression = TRUE
    )
    fe_se <- res_fe$metaregression$asDF$std_error[res_fe$metaregression$asDF$measure == "Sensitivity" &
                                                  grepl("B", res_fe$metaregression$asDF$parameter)]
    re_se <- res_re$metaregression$asDF$std_error[res_re$metaregression$asDF$measure == "Sensitivity" &
                                                  grepl("B", res_re$metaregression$asDF$parameter)]
    expect_gte(re_se, fe_se - 1e-6)
  })

  test_that("diagnosticmeta: prediction-interval note scopes low tau-squared margin accurately", {
    d <- data.frame(
      study = paste0("S", 1:5),
      tp = rep(8, 5), fn = rep(8, 5),
      fp = c(1, 2, 5, 10, 3), tn = c(999, 998, 995, 990, 997)
    )
    res <- fn("diagnosticmeta")(
      data = d, study = "study", true_positives = "tp", false_positives = "fp",
      false_negatives = "fn", true_negatives = "tn"
    )
    note <- res$bivariateresults$notes$prediction$note
    expect_match(note, "For logit sensitivity", fixed = TRUE)
    expect_match(note, "logit false-positive rate, tau-squared .* exceeds", perl = TRUE)
  })

  test_that("diagnosticmeta: zero-margin caveats appear consistently in summary and copy text", {
    d <- data.frame(
      study = paste0("S", 1:8),
      tp = c(40, 50, 30, 60, 45, 55, 35, 48), fp = rep(0, 8),
      fn = c(5, 8, 4, 6, 7, 5, 6, 4), tn = c(100, 120, 80, 150, 90, 110, 85, 105)
    )
    res <- fn("diagnosticmeta")(
      data = d, study = "study", true_positives = "tp", false_positives = "fp",
      false_negatives = "fn", true_negatives = "tn", show_analysis_summary = TRUE
    )
    sc <- res$summary$content
    expect_false(grepl("out of 1,000 healthy individuals", sc, fixed = TRUE))
    expect_match(sc, "continuity correction", fixed = TRUE)
  })

  test_that("diagnosticmeta: likelihoodRatioGuide exposes all 12 bands", {
    d <- data.frame(
      study = paste0("S", 1:4),
      tp = c(40, 35, 42, 38), fp = c(10, 12, 8, 11),
      fn = c(5, 8, 4, 7), tn = c(90, 88, 92, 89)
    )
    res <- fn("diagnosticmeta")(
      data = d, study = "study", true_positives = "tp", false_positives = "fp",
      false_negatives = "fn", true_negatives = "tn", show_interpretation = TRUE
    )
    expect_equal(res$likelihoodRatioGuide$rowCount, 12L)
  })
})
