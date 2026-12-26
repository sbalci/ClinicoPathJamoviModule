local({
  pkg <- if (file.exists("../../DESCRIPTION")) {
    read.dcf("../../DESCRIPTION", "Package")[[1]]
  } else if (file.exists("DESCRIPTION")) {
    read.dcf("DESCRIPTION", "Package")[[1]]
  } else {
    testthat::testing_package()
  }
  ns <- asNamespace(pkg)
  pa <- get("pathagreement", envir = ns, inherits = FALSE)

  test_that("metadata without an ID blocks estimation and clears the previous reader results", {
    d <- data.frame(id = c("META_experience", paste0("C", 1:4)),
                    a = c(31, 60, 60, 40, 40), b = c(65, 60, 60, 40, 40),
                    gold = factor(c(NA, "Y", "Y", "N", "N")))
    opts <- ns$pathagreementOptions$new(
      readerWorkflow = "numeric_cutoff", readerScores = c("a", "b"), clinicalCutoff = "50",
      referenceStandard = "gold", referencePositive = "Y", referenceNegative = "N",
      useMetadataRows = TRUE, caseID = "id", readerCode = TRUE)
    a <- ns$pathagreementClass$new(data = d, options = opts)
    a$run()
    previous <- a$results$cutoffAgreementTable$asDF
    expect_equal(previous$n, rep(4, 5))
    expect_equal(previous$estimate[c(1, 3)], c(1, 1))
    expect_true(nzchar(a$results$readerRCode$content))
    rerun <- function(name) {
      id <- opts$option("caseID")
      id$value <- name
      # Keep the same data and result objects when changing the ID selection.
      a$.__enclos_env__$private$.readerRun()
    }
    rerun(NULL)
    expect_match(a$results$readerSettings$asDF$value[1], "case ID")
    for (key in c("cutoffAgreementTable", "readerAccuracyTable", "readerDataSummary",
                  "cutoffDisagreementCases")) {
      expect_equal(a$results[[key]]$rowCount, 0L, info = key)
    }
    expect_equal(a$results$readerRCode$content, "")
    rerun("id")
    expect_equal(a$results$cutoffAgreementTable$asDF, previous)
    expect_true(nzchar(a$results$readerRCode$content))
  })

  test_that("a peer comparison describes category use without diagnosing error", {
    d <- data.frame(a = factor(rep(c("A", "B"), each = 5)),
                    b = factor(rep(c("A", "B"), c(9, 1))))
    d$c <- d$b
    d$ref <- d$a
    r <- pa(d, vars = c("a", "b", "c"), referenceStandard = "ref", referenceType = "disease",
            pathologyContext = TRUE, raterBiasAnalysis = TRUE, showInlineComments = TRUE)
    expect_equal(r$diagnosticAccuracyTable$asDF$accuracy, c(100, 60, 60))
    bias <- r$raterBiasTable$asDF
    expect_equal(bias$bias_score, c(0.4, 0, 0))
    expect_match(bias$tendency[1], "Uses 'A' less often than peers", fixed = TRUE)
    expect_false(any(grepl("diagnoses|training|calibrat|Excellent",
                            c(bias$tendency, bias$recommendation))))
    expect_true(any(grepl("diagnostic accuracy", r$raterBiasTable$notes$peers$note)))
  })

  test_that("reader names containing the pair separator stay distinct in every display", {
    d <- data.frame(a = factor(rep(c("Y", "N"), each = 5)),
                    b = factor(rep(c("Y", "N"), c(7, 3))),
                    c = factor(rep(c("N", "Y"), each = 5)))
    d$d <- d$c
    names(d) <- c("R1", "R2 vs R3", "R1 vs R2", "R3")
    r <- pa(d, vars = names(d), multiraterMethod = "cohen", pairwiseAnalysis = TRUE)
    expect_equal(anyDuplicated(r$kappaTable$asDF$method), 0L)
    expect_equal(anyDuplicated(r$pairwiseTable$rowKeys), 0L)
    pairs <- r$pairwiseTable$asDF
    expect_equal(anyDuplicated(pairs$rater_pair), 0L)
    expect_equal(pairs$kappa, c(.6, -1, -1, -.6, -.6, 1))
    reader <- pa(d, vars = names(d), readerWorkflow = "binary", readerPositive = "Y",
                 readerNegative = "N", referenceAccuracy = FALSE)
    tab <- reader$cutoffAgreementTable$asDF
    expect_equal(length(unique(tab$pair)), 6L)
    expect_equal(tab$estimate[tab$metric == "kappa"], pairs$kappa)
  })

  test_that("the summary counts categories in the selected coefficient's population", {
    d <- data.frame(a = factor(c("A", "B", "A", "B", "A", "B", rep("C", 4))),
                    b = factor(c("A", "B", "A", "B", "B", "A", rep("C", 4))),
                    c = factor(c("A", "A", "A", "B", "A", "B", rep(NA, 4))))
    for (method in c("krippendorff", "cohen")) {
      r <- pa(d, vars = names(d), multiraterMethod = method, showClinicalSummary = TRUE)
      expect_match(r$clinicalSummary$content, if (method == "cohen") "2 raters" else "3 raters")
      expect_match(r$clinicalSummary$content, "10 cases")
      expect_match(r$clinicalSummary$content, "3 categories")
      expect_equal(r$overviewTable$asDF$cases, 6L)
    }
    d$c[] <- NA
    r <- pa(d, vars = names(d), multiraterMethod = "krippendorff", showClinicalSummary = TRUE)
    expect_match(r$clinicalSummary$content, "2 raters")
    expect_match(r$reportTemplate$content, "among 2 raters")
    expect_match(r$warnings$content, "Rater c has no observed ratings")
    expect_false(grepl("Rater c used only 1 category", r$warnings$content))
  })

  test_that("an inactive reference is not counted as missing", {
    d <- data.frame(a = factor(c("Y", "N", "U", "Y")), b = factor(c("Y", "N", "Y", "U")),
                    ref = factor(c("Y", "N", "Y", "N")))
    run <- function(flag) {
      pa(d, vars = c("a", "b"), readerWorkflow = "binary", readerPositive = "Y",
         readerNegative = "N", readerNondiagnostic = TRUE, readerNondiagnosticLevel = "U",
         referenceStandard = "ref", referencePositive = "Y", referenceNegative = "N",
         referenceAccuracy = flag)
    }
    off <- run(FALSE)
    on <- run(TRUE)
    expect_equal(off$readerDataSummary$rowCount, 2L)
    expect_equal(unique(off$readerAvailability$asDF$reference), "Reference not assessed")
    expect_equal(sum(off$readerAvailability$asDF$n), 8)
    expect_equal(on$readerDataSummary$asDF$missing, c(0, 0, 0))
    expect_equal(off$cutoffAgreementTable$asDF, on$cutoffAgreementTable$asDF)
  })

  test_that("long settings omit stale wide reader choices and ignore disabled references", {
    d <- expand.grid(id = 1:4, reader = c("R1", "R2"), arm = c("Pre", "Post"))
    d$score <- rep(c(1, 2), 8)
    d$ref <- factor(rep(c("P", "N"), each = 8))
    r <- pa(d, readerWorkflow = "numeric_cutoff", readerFormat = "long", caseID = "id",
            readerID = "reader", modality = "arm", rating = "score", clinicalCutoff = "2",
            baselineModality = "Pre", comparisonModality = "Post", readerPairs = "selected",
            readerPair1 = "old1", readerPair2 = "old2", referenceStandard = "ref",
            referenceAccuracy = FALSE)
    settings <- r$readerSettings$asDF
    expect_equal(settings$value[settings$setting == "Pair selection"], "Not applicable to long input")
    expect_equal(r$readerDataSummary$rowCount, 4L)
  })

  test_that("the overview and weights message identify the estimator actually used", {
    d <- data.frame(a = ordered(c(0, 0, 0, 1, 1, 2, 2, 0)),
                    b = ordered(c(0, 0, 1, 1, 2, 2, 0, 0)),
                    c = ordered(c(-1, 0, 1, 1, 1, 2, 2, 0)))
    for (vars in list(names(d), c("a", "c"))) {
      r <- do.call(pa, list(data = d, vars = vars, multiraterMethod = "krippendorff",
                            krippMethod = "ratio"))
      expect_equal(r$overviewTable$asDF$primary_method, r$kappaTable$asDF$method)
      expect_match(r$warnings$content, "Falling back")
    }
    r <- pa(d, vars = names(d), exct = TRUE, wght = "squared")
    expect_match(r$warnings$content, "Conger")
    expect_false(grepl("Fleiss' kappa has no weighted form", r$warnings$content))
  })
})
