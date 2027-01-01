local({
  desc <- testthat::test_path("..", "..", "DESCRIPTION")
  pkg <- if (file.exists(desc)) read.dcf(desc, "Package")[1L] else testthat::testing_package()
  stopifnot(is.character(pkg), length(pkg) == 1L, !is.na(pkg), nzchar(pkg))
  ns <- asNamespace(pkg)
  diagnostic <- get("diagnosticmeta", envir = ns, inherits = FALSE)
  ihc <- get("ihcheterogeneity", envir = ns, inherits = FALSE)
  examples <- new.env(parent = emptyenv())
  utils::data("diagnosticmeta_test_categorical", "ihcheterogeneity_test",
              package = pkg, envir = examples)
  studies <- as.data.frame(examples$diagnosticmeta_test_categorical)
  cases <- as.data.frame(examples$ihcheterogeneity_test)

  test_that("diagnosticmeta starts with instructions when no columns are assigned", {
    x <- diagnostic(studies)
    expect_true(x$instructions$visible)
    expect_length(.native_notices(x), 0)
    expect_true(all(is.na(x$bivariateresults$asDF$estimate)))
    expect_gt(length(.native_notices(diagnostic(studies, study = "study"))), 0)
  })

  test_that("IHC starts with the welcome panel when no columns are assigned", {
    x <- ihc(cases)
    expect_true(x$welcome$visible)
    expect_length(.native_notices(x), 0)
    expect_equal(x$samplingbiastable$rowCount, 0)
    expect_gt(length(.native_notices(ihc(cases, wholesection = "wholesection"))), 0)
  })

  fit <- function(d, ...) {
    diagnostic(d, "study", "true_positives", "false_positives", "false_negatives",
               "true_negatives", ...)
  }

  test_that("missing moderator labels are excluded even as explicit NA factor levels", {
    regression <- function(d) {
      fit(d, covariate = "imaging_modality", meta_regression = TRUE)
    }
    d <- studies
    d$imaging_modality[1:5] <- NA
    ordinary <- regression(d)
    d$imaging_modality <- addNA(d$imaging_modality)
    explicit <- regression(d)
    expect_equal(explicit$metaregression$asDF, ordinary$metaregression$asDF)
    expect_equal(explicit$bivariateresults$asDF, ordinary$bivariateresults$asDF)
    expect_match(explicit$metaregression$notes$covariate_missing$note, "5 of 20")
    expect_equal(explicit$metaregression$rowCount, 6)
  })

  test_that("named NA and missing labels remain distinguishable", {
    d <- studies
    levels(d$imaging_modality) <- c(levels(d$imaging_modality), "NA")
    d$imaging_modality[1:4] <- "NA"
    d$imaging_modality[5] <- NA
    d$imaging_modality <- addNA(d$imaging_modality)
    x <- fit(d, covariate = "imaging_modality", meta_regression = TRUE)$metaregression
    expect_equal(x$rowCount, 8)
    expect_equal(sum(x$asDF$parameter == "imaging_modality NA"), 2)
    expect_match(x$notes$covariate_missing$note, "1 of 20")
  })

  test_that("reciprocal-N warning allows zero sensitivity and increased pooling", {
    d <- studies
    d$true_positives[1] <- 0
    ref <- fit(d, method = "fixed", zero_cell_correction = "constant")
    x <- fit(d, method = "fixed", zero_cell_correction = "reciprocal_n",
             show_individual_studies = TRUE)
    expect_equal(x$individualstudies$asDF$sensitivity[1], 0)
    expect_gt(x$bivariateresults$asDF$estimate[1], ref$bivariateresults$asDF$estimate[1])
    expect_match(.native_notice_text(x), "which cell is zero")
    expect_false(grepl("pulled toward lower values", .native_notice_text(x), fixed = TRUE))
  })

  compare <- function(d, ...) {
    ihc(d, biopsy1 = "biopsy1", biopsy2 = "biopsy2", biopsy3 = "biopsy3",
        biopsy4 = "biopsy4", analysis_type = "reproducibility",
        showReportSentences = TRUE, showAssumptions = TRUE, ...)
  }
  split_panel <- cases
  split_panel[1:25, c("biopsy1", "biopsy2")] <- NA
  split_panel[26:50, c("biopsy3", "biopsy4")] <- NA

  test_that("IHC reports when no all-region mean comparison is possible", {
    x <- compare(split_panel, wholesection = "wholesection")
    # The comparison that could not be made keeps its row, blank.
    expect_equal(x$samplingbiastable$asDF$n, c(25, 25, 25, 25, NA))
    for (text in c(x$report_sentences$content, x$assumptions$content)) {
      expect_match(text, "4 of 5")
      expect_match(text, "skipped 1")
      expect_match(text, "mean of all regions could not be compared")
      expect_false(grepl("used cases with every selected region", text, fixed = TRUE))
    }
    full <- compare(cases, wholesection = "wholesection")
    expect_equal(full$samplingbiastable$rowCount, 5)
    expect_match(full$report_sentences$content, "used cases with every selected region")
  })

  test_that("IHC reports tested and skipped pairs consistently", {
    x <- compare(split_panel)
    expect_equal(sum(!is.na(x$samplingbiastable$asDF$n)), 2)
    expect_equal(x$samplingbiastable$rowCount, 6)
    expect_match(x$samplingbiastable$notes$multiplicity$note, "99.2%", fixed = TRUE)
    for (text in c(x$report_sentences$content, x$assumptions$content,
                   x$samplingbiastable$notes$pairwise$note)) {
      expect_match(text, "2 of 6")
      expect_match(text, "skipped 4")
      expect_false(grepl("every pair of regions", text, fixed = TRUE))
    }
    expect_equal(compare(cases)$samplingbiastable$rowCount, 6)
  })
})
