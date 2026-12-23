# Regression tests for the 2026-12-23 cold audit of pathagreement (F1-F5).

local({
  # Portable package resolution (never resolves a foreign installed ClinicoPath)
  pkg <- local({
    if (file.exists("../../DESCRIPTION")) read.dcf("../../DESCRIPTION", "Package")[[1]]
    else if (file.exists("DESCRIPTION")) read.dcf("DESCRIPTION", "Package")[[1]]
    else testthat::testing_package()
  })
  ns <- asNamespace(pkg)
  fn <- function(name) get(name, envir = ns, inherits = FALSE)
  pa <- function(...) fn("pathagreement")(...)
  note_text <- function(table) vapply(table$notes, function(n) n$note, character(1))

  # Two ordinal readers on a 4-grade IHC scale, built so the 2x2 grid of
  # agreement is fixed (no dependence on bundled data).
  lv <- c("Absent", "Weak", "Moderate", "Strong")
  g1 <- rep(lv, times = c(12, 14, 10, 8))
  g2 <- c(rep(c("Absent", "Weak"), c(9, 3)), rep(c("Absent", "Weak", "Moderate"), c(2, 10, 2)),
          rep(c("Weak", "Moderate", "Strong"), c(2, 7, 1)), rep(c("Moderate", "Strong"), c(3, 5)))
  ihc2 <- data.frame(r1 = ordered(g1, lv), r2 = ordered(g2, lv))

  # F1 ---------------------------------------------------------------------
  test_that("pathagreement F1: a weighted kappa is never labelled Cohen's Kappa", {
    vk <- vcd::Kappa(table(ihc2$r1, ihc2$r2), weights = "Fleiss-Cohen")$Weighted[["value"]]
    res <- pa(data = ihc2, vars = c("r1", "r2"), wght = "squared", pairwiseAnalysis = TRUE,
              agreementStabilityAnalysis = TRUE, bootstrapSamples = 100,
              showClinicalSummary = TRUE)
    k <- res$kappaTable$asDF
    expect_equal(k$kappa, vk, tolerance = 1e-8)
    expect_identical(k$method, "Weighted Kappa (quadratic weights)")
    expect_match(note_text(res$kappaTable)[["weights"]], "Quadratic (Fleiss-Cohen)", fixed = TRUE)
    expect_match(note_text(res$pairwiseTable)[["weights"]], "Quadratic (Fleiss-Cohen)", fixed = TRUE)
    expect_identical(res$stabilityTable$asDF$statistic[2], "Weighted Kappa (quadratic weights)")
    expect_match(res$reportTemplate$content,
                 "Agreement was assessed using Weighted Kappa (quadratic weights).", fixed = TRUE)
    expect_identical(res$overviewTable$asDF$primary_method, "Weighted Kappa (quadratic weights)")

    lin <- pa(data = ihc2, vars = c("r1", "r2"), wght = "equal")
    expect_identical(lin$kappaTable$asDF$method, "Weighted Kappa (linear weights)")

    unw <- pa(data = ihc2, vars = c("r1", "r2"))
    expect_identical(unw$kappaTable$asDF$method, "Cohen's Kappa")
    expect_false("weights" %in% names(unw$kappaTable$notes))
  })

  test_that("pathagreement F1: forced pairwise Cohen rows carry the weights in their label", {
    d <- ihc2
    d$r3 <- d$r2[c(2:nrow(d), 1)]
    res <- pa(data = d, vars = c("r1", "r2", "r3"), multiraterMethod = "cohen", wght = "equal")
    expect_identical(res$kappaTable$asDF$method[1], "Weighted Kappa (linear weights): r1 vs r2")
  })

  # F2 ---------------------------------------------------------------------
  test_that("pathagreement F2: a rater who never used a grade keeps the ordinal statistics", {
    d <- ihc2
    d$r2[d$r2 == "Absent"] <- "Weak"
    d$r2 <- droplevels(d$r2)                 # a jamovi column holds only used levels
    full <- data.frame(a = factor(as.character(d$r1), lv), b = factor(as.character(d$r2), lv))
    oracle_wk <- vcd::Kappa(table(full$a, full$b), weights = "Fleiss-Cohen")$Weighted[["value"]]
    oracle_alpha <- irr::kripp.alpha(rbind(as.integer(full$a), as.integer(full$b)), "ordinal")$value
    oracle_icc <- psych::ICC(cbind(as.integer(full$a), as.integer(full$b)), lmer = FALSE)$results
    oracle_icc <- oracle_icc$ICC[oracle_icc$type == "ICC2"]

    res <- pa(data = d, vars = c("r1", "r2"), wght = "squared", kripp = TRUE,
              krippMethod = "ordinal", icc = TRUE, gwetAC = TRUE)
    expect_equal(res$kappaTable$asDF$kappa, oracle_wk, tolerance = 1e-8)
    expect_identical(res$kappaTable$asDF$method, "Weighted Kappa (quadratic weights)")
    expect_identical(res$krippTable$asDF$data_type, "ordinal")
    expect_equal(res$krippTable$asDF$alpha, oracle_alpha, tolerance = 1e-8)
    expect_equal(res$iccTable$asDF$icc_value, oracle_icc, tolerance = 1e-8)
    expect_match(res$gwetACTable$asDF$coefficient[2], "ordinal weights", fixed = TRUE)
    msgs <- res$warnings$content
    expect_match(msgs, "one shared ordered scale", fixed = TRUE)
    expect_match(msgs, "r2: Absent", fixed = TRUE)
    expect_false(grepl("unordered text categories", msgs, fixed = TRUE))
    expect_false(grepl("reverted to unweighted", msgs, fixed = TRUE))
  })

  test_that("pathagreement F2: contradictory orders name the raters and levels", {
    d <- data.frame(
      r1 = ordered(rep(c("Benign", "EIN"), 10), levels = c("Benign", "EIN")),
      r2 = ordered(rep(c("Benign", "EIN"), 10), levels = c("EIN", "Benign"))
    )
    res <- pa(data = d, vars = c("r1", "r2"), wght = "equal", kripp = TRUE, krippMethod = "ordinal")
    msgs <- res$warnings$content
    expect_match(msgs, "r1 places Benign before EIN, but r2 places EIN before Benign", fixed = TRUE)
    expect_match(msgs, "category orders could not be combined", fixed = TRUE)
    expect_false(grepl("unordered text categories", msgs, fixed = TRUE))
    expect_identical(res$kappaTable$asDF$method, "Cohen's Kappa")
    expect_identical(res$krippTable$asDF$data_type, "nominal")
  })

  test_that("pathagreement F2: levels no rater orders against each other are not guessed", {
    set.seed(11)
    a <- sample(c("A", "B", "D"), 40, TRUE)
    b <- ifelse(a == "B", "C", a)
    d <- data.frame(r1 = ordered(a, c("A", "B", "D")), r2 = ordered(b, c("A", "C", "D")))
    res <- pa(data = d, vars = c("r1", "r2"), wght = "squared")
    expect_match(res$warnings$content, "No rater used both B and C", fixed = TRUE)
    expect_identical(res$kappaTable$asDF$method, "Cohen's Kappa")
  })

  # Non-regression guard (passes before and after the fix): unordered ratings
  # with different level sets keep their previous messages and estimates.
  test_that("pathagreement F2: unordered ratings behave as before", {
    set.seed(1)
    x <- sample(c("Benign", "Atypical", "Malignant"), 50, TRUE)
    y <- ifelse(runif(50) < 0.7, x, "Benign")
    d <- data.frame(r1 = factor(x), r2 = factor(y, levels = c("Malignant", "Benign", "Atypical")))
    d$r2 <- droplevels(d$r2)
    res <- pa(data = d, vars = c("r1", "r2"), wght = "squared", kripp = TRUE, krippMethod = "ordinal")
    expect_equal(res$kappaTable$asDF$kappa, irr::kappa2(data.frame(x, y))$value, tolerance = 1e-10)
    expect_identical(res$kappaTable$asDF$method, "Cohen's Kappa")
    expect_match(res$warnings$content, "Weighted kappa requires ordered factors", fixed = TRUE)
    expect_match(res$warnings$content, "unordered text categories", fixed = TRUE)
  })

  # F3 ---------------------------------------------------------------------
  test_that("pathagreement F3: complete-agreement sentences state their own denominator", {
    set.seed(3)
    d <- data.frame(A = ihc2$r1, B = ihc2$r2, C = ihc2$r2[c(3:44, 1:2)], D = ihc2$r1[c(2:44, 1)])
    for (v in names(d)) d[[v]][sample(44, 8)] <- NA
    complete <- sum(stats::complete.cases(d))
    partial <- sum(rowSums(!is.na(d)) >= 2)
    expect_gt(partial, complete)
    res <- pa(data = d, vars = names(d), multiraterMethod = "krippendorff",
              krippMethod = "ordinal", showClinicalSummary = TRUE)
    expect_match(res$reportTemplate$content,
                 sprintf("of the %d cases rated by every rater.", complete), fixed = TRUE)
    expect_match(res$clinicalSummary$content,
                 sprintf("of the %d cases rated by every rater", complete), fixed = TRUE)
    expect_match(note_text(res$overviewTable)[["population"]],
                 sprintf("Krippendorff's alpha used %d cases with at least two ratings", partial), fixed = TRUE)
  })

  # F4 ---------------------------------------------------------------------
  test_that("pathagreement F4: heatmap uses fixed kappa limits and an empty diagonal", {
    d <- ihc2
    d$r3 <- d$r2[c(2:nrow(d), 1)]
    res <- pa(data = d, vars = c("r1", "r2", "r3"), heatmap = TRUE, heatmapTheme = "jamovi")
    f <- tempfile(fileext = ".png")
    on.exit(unlink(f))
    res$heatmapPlot$saveAs(f)
    p <- ggplot2::last_plot()
    diag_vals <- p$data$value[as.character(p$data$Var1) == as.character(p$data$Var2)]
    expect_true(all(is.na(diag_vals)))
    lim <- p$scales$get_scales("fill")$get_limits()
    expect_equal(lim[2], 1)
    expect_lte(lim[1], 0)
  })

  # F5 ---------------------------------------------------------------------
  test_that("pathagreement F5: no NaN complete-agreement cell when no case is fully rated", {
    d <- ihc2[1:20, ]
    d$r3 <- d$r2
    d$r1[1:10] <- NA
    d$r2[11:20] <- NA
    res <- pa(data = d, vars = c("r1", "r2", "r3"), multiraterMethod = "krippendorff")
    cell <- res$overviewTable$getCell(rowNo = 1, "overall_agreement")$value
    expect_identical(cell, "")
    expect_match(note_text(res$overviewTable)[["population"]], "at least two ratings", fixed = TRUE)
  })

  # Follow-ups ----------------------------------------------------------------
  # Ordinal-cutoff reader workflow: a reader who never used a grade is put on the
  # shared scale instead of stopping the analysis; true order conflicts still stop it.
  test_that("pathagreement reader ordinal cutoff merges a reader's unused grade", {
    prep <- fn(".paReaderPrepare")
    sc <- c("I", "II", "III", "IV")
    a <- rep(sc, times = c(5, 5, 5, 5))
    b <- rep(c("I", "II", "IV", "IV"), times = 5)          # reader b never called III
    d <- data.frame(a = ordered(a, sc), b = ordered(b, c("I", "II", "IV")))
    p <- prep(d, list(readerWorkflow = "ordinal_cutoff", vars = c("a", "b"),
                      ordinalCutoff = "III", positiveRule = "ge", referenceAccuracy = FALSE))
    expect_true(p$ready)
    expect_identical(p$scale, sc)
    expect_identical(unname(p$calls[, "a"]), a %in% c("III", "IV"))
    expect_identical(unname(p$calls[, "b"]), b %in% c("III", "IV"))
    expect_error(prep(d, list(readerWorkflow = "ordinal_cutoff", vars = c("a", "b"),
                              ordinalCutoff = "V", referenceAccuracy = FALSE)),
                 "Unknown ordinal boundary. Available: I, II, III, IV", fixed = TRUE)

    res <- pa(data = d, vars = c("a", "b"), readerWorkflow = "ordinal_cutoff",
              ordinalCutoff = "III", referenceAccuracy = FALSE)
    s <- res$readerSettings$asDF
    expect_identical(s$value[s$setting == "Ordinal order"], "I, II, III, IV")
  })

  test_that("pathagreement reader ordinal cutoff names the cause when no shared order exists", {
    prep <- fn(".paReaderPrepare")
    opts <- list(readerWorkflow = "ordinal_cutoff", vars = c("a", "b"),
                 ordinalCutoff = "II", referenceAccuracy = FALSE)
    x <- rep(c("I", "II", "III"), 4)
    conflict <- data.frame(a = ordered(x, c("I", "II", "III")), b = ordered(x, c("I", "III", "II")))
    expect_error(prep(conflict, opts),
                 "a places II before III while b places III before II", fixed = TRUE)
    gap <- data.frame(a = ordered(rep(c("I", "II", "IV"), 4), c("I", "II", "IV")),
                      b = ordered(rep(c("I", "III", "IV"), 4), c("I", "III", "IV")))
    expect_error(prep(gap, opts), "no reader used both II and III", fixed = TRUE)
  })

  test_that("pathagreement interval Krippendorff downgrade names ordered categories correctly", {
    x <- rep(c("I", "II", "III"), 6)
    y <- x[c(2:18, 1)]
    d <- data.frame(a = ordered(x, c("I", "II", "III")), b = ordered(y, c("I", "III", "II")))
    res <- pa(data = d, vars = c("a", "b"), kripp = TRUE, krippMethod = "interval")
    msgs <- res$warnings$content
    expect_match(msgs, "these rating variables are ordered text categories", fixed = TRUE)
    expect_false(grepl("unordered text categories", msgs, fixed = TRUE))
  })
})
