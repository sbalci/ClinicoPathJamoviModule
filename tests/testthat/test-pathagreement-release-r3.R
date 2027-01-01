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
  long <- function(d, baseline = "A", comparison = "B", width = "") {
    pa(d, readerWorkflow = "numeric_cutoff", readerFormat = "long", caseID = "case",
       readerID = "reader", modality = "arm", rating = "score", clinicalCutoff = ".5",
       baselineModality = baseline, comparisonModality = comparison,
       referenceStandard = "gold", referencePositive = "P", referenceNegative = "N",
       referenceType = "disease", readerModalityComparison = TRUE, nearCutoffWidth = width)
  }
  long_data <- function() {
    d <- expand.grid(reader = c("R1", "R2"), arm = c("A", "B"))
    d$case <- 1e15 + c(1, 1, 2, 2)
    d$gold <- factor(rep("P", 4), levels = c("P", "N"))
    d$score <- c(0, 0, 1, 1)
    d
  }

  test_that("disjoint modalities do not acquire false matches through ID rounding", {
    d <- long_data()
    x <- long(d)$readerModalityContrast$asDF
    expect_equal(x$cases, rep(0, 3))
    expect_equal(x$excluded_cases, rep(2, 3))
    expect_true(all(is.na(x$difference)))
    d$case <- sprintf("%.17g", d$case)
    expect_equal(x, long(d)$readerModalityContrast$asDF)
  })

  test_that("reader and modality IDs retain all significant digits", {
    d <- long_data()
    d$case <- "C1"
    d$reader <- 1e15 + c(1, 2, 1, 2)
    d$arm <- 1e15 + c(3, 3, 4, 4)
    x <- long(d, "1000000000000003", "1000000000000004")$readerModalityContrast$asDF
    expect_equal(x$readers, rep(2, 3))
    expect_equal(x$difference, c(100, NA, 100))
  })

  test_that("large numeric case and cluster IDs stay distinct in both workflows", {
    d <- data.frame(id = 1e15 + 1:4, a = factor(c(1, 1, 0, 0)), b = factor(c(0, 1, 0, 1)))
    r <- pa(d, vars = c("a", "b"), caseID = "id", readerCluster = "id",
            readerWorkflow = "binary", readerPositive = "1", readerNegative = "0",
            readerBootstrap = TRUE, bootstrapSamples = 100)
    expect_equal(r$cutoffAgreementTable$asDF$units, rep(4, 5))
    expect_equal(r$cutoffAgreementTable$asDF$attempted, rep(100, 5))
    cases <- r$cutoffDisagreementCases$asDF
    expect_equal(cases$row, c(1, 4))
    expect_identical(cases$case, sprintf("%.17g", d$id[c(1, 4)]))
    s <- pa(d, vars = c("a", "b"), caseID = "id", consensus = TRUE, show_consensus_table = TRUE)
    expect_identical(s$consensusTable$asDF$case_id, sprintf("%.17g", d$id))
  })

  test_that("adjacent cutoff scores reconstruct each call and each mapping count", {
    d <- data.frame(a = c(.3, .1 + .2, .14), b = c(.1 + .2, .3, .6))
    r <- pa(d, readerScores = c("a", "b"), readerWorkflow = "numeric_cutoff",
            clinicalCutoff = "0.3", positiveRule = "gt", readerNondiagnostic = TRUE,
            readerNondiagnosticLevel = "-999")
    scores <- r$cutoffDisagreementCases$asDF
    expect_identical(as.numeric(scores$score1), d$a)
    expect_identical(as.numeric(scores$score2), d$b)
    m <- r$readerMapping$asDF
    expect_equal(m$n, rep(1, 6))
    expect_identical(m$call, ifelse(c(d$a, d$b) > .3, "Positive", "Negative"))
    expect_equal(r$cutoffAgreementTable$asDF$estimate[2], 1)
  })

  test_that("numeric reader labels round-trip with a decimal comma preference", {
    old <- options(OutDec = ",")
    on.exit(options(old), add = TRUE)
    scores <- c(.3, .1 + .2, NA_real_, 1e15 + 1, 1e15 + 2)
    expect_identical(as.numeric(ns$.paReaderScoreText(scores)), scores)
  })

  test_that("a slightly negative kappa with 98 percent agreement has qualified text", {
    d <- data.frame(a = factor(c(rep(0, 98), 1, 0)), b = factor(c(rep(0, 99), 1)))
    r <- pa(d, vars = c("a", "b"), showClinicalSummary = TRUE, showStatisticalGlossary = TRUE)
    expect_equal(r$kappaTable$asDF$kappa, (.98 - .9802) / (1 - .9802))
    txt <- r$clinicalSummary$content
    expect_false(grepl("systematically disagree", txt))
    expect_match(txt, "98%")
    expect_match(txt, "99(\\.0)?%")
    expect_match(txt, "95% CI -0.024 to 0.004", fixed = TRUE)
    expect_false(grepl("Kappa/alpha value", r$statisticalGlossary$content, fixed = TRUE))
  })

  test_that("the direction at five percentage points follows the actual proportions", {
    x <- factor(c("C", rep("A", 9), rep("B", 10)))
    y <- factor(c(rep("A", 10), rep("B", 10)), levels = levels(x))
    r <- pa(data.frame(a = x, b = x, c = y, d = y), vars = letters[1:4],
            performClustering = TRUE, nStyleGroups = 2)
    p <- r$styleGroupProfiles$asDF
    # The second group never used C: 0% against 5%.
    expect_identical(p$relative_frequency[p$category == "C"], c("Higher", "Lower"))
    expect_identical(p$relative_frequency[p$category == "A"], c("Lower", "Higher"))
    expect_identical(p$relative_frequency[p$category == "B"], rep("Similar", 2))
  })

  test_that("partial alpha, empty ratings and sparse references use distinct explanations", {
    d <- data.frame(a = factor(c(1, 1, 0)), b = factor(c(0, 1, 0)),
                    c = factor(rep(NA, 3), levels = 0:1), g = factor(c(1, NA, NA)))
    r <- pa(d, vars = c("a", "b", "c"), kripp = TRUE, sft = TRUE)
    expect_equal(r$krippTable$asDF$alpha, 4/9)
    expect_match(r$overviewTable$asDF$primary_method, "Krippendorff")
    expect_match(r$kappaTable$asDF$interpretation, "no jointly complete")
    f <- r$raterFrequencyTables$frequencyTable$asDF
    expect_true(all(is.na(f$percentage[f$rater == "c"])))
    expect_false(any(is.nan(f$percentage)))
    r <- pa(d, vars = c("a", "b"), referenceStandard = "g", pathologyContext = TRUE)
    expect_match(.native_notice_text(r), "at least two retained cases")
  })

  test_that("incomplete transitions provide a next step while other estimates remain", {
    d <- data.frame(a = ordered(c(1, 1, 0, 0)), b = ordered(c(0, 1, 0, 1)))
    r <- pa(d, vars = names(d), readerWorkflow = "ordinal_cutoff", ordinalCutoff = "1",
            readerTransitions = TRUE)
    expect_equal(r$readerTransitionsTable$rowCount, 0)
    expect_match(r$readerSettings$asDF$value[1], "baseline and comparison")
    expect_equal(r$cutoffAgreementTable$asDF$estimate[1], .5)
    expect_identical(long(long_data(), width = "unused")$readerModalitySummary$asDF,
                     long(long_data())$readerModalitySummary$asDF)
  })

  test_that("changing the reference role invalidates the confusion plot", {
    o <- ns$pathagreementOptions$new()
    a <- ns$pathagreementClass$new(options = o, data = data.frame())
    deps <- a$results$confusionMatrixPlot$.__enclos_env__$private$.clearWith
    expect_true("referenceType" %in% unlist(deps))
  })

  test_that("reader table translations leave classifications and counts unchanged", {
    d <- data.frame(a = factor(c("P", "N", "U")), b = factor(c("P", "P", "N")),
                    g = factor(c("P", "N", "P")))
    o <- ns$pathagreementOptions$new(vars = c("a", "b"), readerWorkflow = "binary",
      readerPositive = "P", readerNegative = "N", readerNondiagnostic = TRUE,
      readerNondiagnosticLevel = "U", referenceStandard = "g",
      referencePositive = "P", referenceNegative = "N")
    meta <- list(domain = "messages", lang = "xx", plural_forms = "nplurals=2; plural=(n != 1)")
    translations <- list(meta, list("POS"), list("DET"), list("OBS"))
    names(translations) <- c("", "positive", "determinate", "Observed agreement")
    o$.__enclos_env__$private$.translator <- getFromNamespace("Translator", "jmvcore")$new(
      list(domain = "messages", locale_data = list(messages = translations)))
    a <- ns$pathagreementClass$new(data = d, options = o)
    a$run()
    v <- a$results$readerAvailability$asDF
    expect_equal(sum(v$n[v$reference == "POS" & v$result == "DET"]), 3)
    x <- a$results$cutoffAgreementTable$asDF
    expect_identical(x$metric[1], "OBS")
    expect_equal(x$estimate[1], .5)
  })

  test_that("the syntax pane quotes literal variables and string labels", {
    vars <- c("Reader one", "Reader (2) / %", 'Reader "3"', "A\\B")
    o <- ns$pathagreementOptions$new(vars = vars, caseID = "Case ID", readerPositive = 'A "label"')
    a <- ns$pathagreementClass$new(options = o, data = data.frame())
    expr <- parse(text = a$asSource())[[1]]
    expect_identical(expr$vars, as.call(c(list(as.name("c")), as.list(vars))))
    expect_identical(expr$caseID, "Case ID")
    expect_identical(expr$readerPositive, 'A "label"')
  })
})
