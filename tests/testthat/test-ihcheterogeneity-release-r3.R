local({
  pkg <- if (file.exists("../../DESCRIPTION")) {
    read.dcf("../../DESCRIPTION", "Package")[[1]]
  } else if (file.exists("DESCRIPTION")) {
    read.dcf("DESCRIPTION", "Package")[[1]]
  } else {
    testthat::testing_package()
  }
  ns <- asNamespace(pkg)
  ihc <- get("ihcheterogeneity", envir = ns, inherits = FALSE)
  run <- function(d, ...) ihc(
    data = d, analysis_type = "reproducibility", showInterpretation = TRUE,
    showReportSentences = TRUE, showAssumptions = TRUE, ...
  )

  test_that("rank reversal without an interval never cites its upper limit", {
    d <- data.frame(ref = 30:59, a = 59:30, b = 30:59 + c(-0.1, 0.1))
    for (r in list(run(d, wholesection = "ref", biopsy1 = "a", biopsy2 = "b"),
                   run(d, biopsy1 = "ref", biopsy2 = "a"))) {
      for (text in c(r$report_sentences$content, r$interpretation$content)) {
        expect_false(grepl("upper 95% (confidence )?limit below", text))
        expect_match(text, "inverse rank")
      }
    }
  })

  test_that("methods distinguish constant paired offsets from estimable tests", {
    d <- data.frame(ref = 30:59, a = 30:59 + 1)
    r <- run(d, wholesection = "ref", biopsy1 = "a")
    tab <- r$samplingbiastable$asDF
    expect_true(is.na(tab$p_value[1]) && is.na(tab$loa_lower[1]))
    for (text in c(r$report_sentences$content, r$assumptions$content)) {
      expect_match(text, "constant paired differences")
      expect_false(grepl("assessed with a paired t-test|Paired t-test of region", text))
    }
    d$b <- d$ref + rep(c(-2, 2), 15)
    mixed <- run(d, wholesection = "ref", biopsy1 = "a", biopsy2 = "b")
    expect_match(mixed$report_sentences$content, "constant paired differences")
    expect_match(mixed$report_sentences$content, "When paired differences varied")
  })

  test_that("limits of agreement identify distance from zero and precise adjusted levels", {
    ref <- 30:59
    d <- data.frame(ref = ref, Narrow = ref + 20 + c(-.1, .1), Wide = ref + c(-5, 5))
    r <- run(d, wholesection = "ref", biopsy1 = "Narrow", biopsy2 = "Wide")
    expect_match(r$report_sentences$content, "furthest from zero")
    expect_match(r$report_sentences$content, "19.80 to 20.20", fixed = TRUE)
    x <- as.data.frame(lapply(1:15, function(i) ref + i + c(-.03, .03) * i))
    names(x) <- paste0("region", 1:15)
    b <- run(x, biopsies = names(x))$samplingbiastable
    expect_equal(nrow(b$asDF), choose(15, 2))
    expect_match(b$notes$multiplicity$note, "99.95% CI", fixed = TRUE)
    expect_false(any(grepl("100% CI", b$asDF$clinical_impact, fixed = TRUE)))
  })

  test_that("spatial summaries expose the actual CV denominator without optional tests", {
    d <- data.frame(a = c(0, 0, 20:25), b = c(0, 0, 35, 22, 25, 27, 22, 27),
                    grp = factor(rep(c("A", "B"), c(3, 5))))
    r <- run(d, biopsy1 = "a", biopsy2 = "b", spatial_id = "grp",
             compareCompartments = TRUE, compartmentTests = FALSE)
    tab <- r$spatialanalysistable$asDF
    expect_equal(tab$n_cases, c(3, 5))
    expect_equal(tab$n_cv, c(1, 5))
    expect_equal(tab$cv_percent[1], 100 * sd(c(20, 35)) / mean(c(20, 35)))
    expect_match(r$compartmentComparison$notes$cv_counts$note, "A (1/3)", fixed = TRUE)
  })

  test_that("pair labels remain distinct even with embedded comparison words", {
    x <- data.frame(a = 30:59, b = 31:60, c = 34:63, d = 41:70)
    names(x) <- c("S", "R vs S", "P vs R", "P")
    rows <- run(x, biopsies = names(x))$samplingbiastable$asDF
    expect_equal(length(unique(rows$comparison)), 6)
    expect_equal(sort(rows$mean_diff), c(1, 3, 4, 7, 10, 11))
  })
})
