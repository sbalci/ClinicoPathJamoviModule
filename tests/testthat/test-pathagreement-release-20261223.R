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
    msgs <- .native_notice_text(res)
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
    msgs <- .native_notice_text(res)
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
    expect_match(.native_notice_text(res), "No rater used both B and C", fixed = TRUE)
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
    expect_match(.native_notice_text(res), "Weighted kappa requires ordered factors", fixed = TRUE)
    expect_match(.native_notice_text(res), "unordered text categories", fixed = TRUE)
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
    msgs <- .native_notice_text(res)
    expect_match(msgs, "these rating variables are ordered text categories", fixed = TRUE)
    expect_false(grepl("unordered text categories", msgs, fixed = TRUE))
  })

  # Check-module review 2026-12-23 ---------------------------------------
  test_that("pathagreement: integer-coded ordinal raters are merged by value, not refused", {
    merge <- fn(".paMergeOrdinalLevels")
    # IHC 0-3: one rater never used 1 or 2, the other never used 3.
    d <- data.frame(r1 = ordered(c(0, 0, 1, 1, 2, 2, 0, 1, 2, 2)),
                    r2 = ordered(c(0, 0, 0, 3, 3, 3, 0, 3, 3, 3)))
    m <- merge(d)
    expect_identical(m$status, "merged")
    expect_identical(m$scale, c("0", "1", "2", "3"))
    # HER2 0/1+/3+ vs 0/2+/3+ coded as integers
    expect_identical(merge(data.frame(a = ordered(c(0, 1, 3)), b = ordered(c(0, 2, 3))))$scale,
                     c("0", "1", "2", "3"))
    # Text labels with the same gap are still reported, never guessed.
    t <- data.frame(a = ordered(c("Absent", "Weak", "Moderate"), c("Absent", "Weak", "Moderate")),
                    b = ordered(c("Absent", "Strong", "Absent"), c("Absent", "Strong")))
    expect_identical(merge(t)$status, "undetermined")
    # A reverse-coded numeric rater is not silently re-sorted.
    rv <- data.frame(a = ordered(c(0, 1, 2), c(0, 1, 2)), b = ordered(c(0, 2, 0), c(2, 0)))
    expect_identical(merge(rv)$status, "conflict")

    res <- pa(data = d, vars = c("r1", "r2"), wght = "squared", kripp = TRUE,
              krippMethod = "ordinal", icc = TRUE)
    lv <- as.character(0:3)
    vk <- vcd::Kappa(table(factor(d$r1, lv), factor(d$r2, lv)), weights = "Fleiss-Cohen")$Weighted[["value"]]
    expect_equal(res$kappaTable$asDF$kappa[1], vk, tolerance = 1e-8)
    expect_false(grepl("therefore use nominal scoring", .native_notice_text(res), fixed = TRUE))
  })

  test_that("pathagreement: an order conflict says ICC is not calculated, not 'nominal'", {
    lv <- c("A", "B", "C"); x <- rep(lv, 6); y <- x[c(2:18, 1)]
    res <- pa(data = data.frame(a = ordered(x, lv), b = ordered(y, rev(lv))), vars = c("a", "b"), icc = TRUE)
    msgs <- .native_notice_text(res)
    expect_match(msgs, "Gwet's AC2 therefore use nominal scoring, and ICC is not calculated.", fixed = TRUE)
    expect_false(grepl("ICC and Gwet's AC2 therefore use nominal", msgs, fixed = TRUE))
  })

  test_that("pathagreement: a rater pair with no estimable kappa is labelled n/a in the heatmap", {
    set.seed(9)
    lv <- c("G1", "G2", "G3")
    truth <- sample(lv, 60, TRUE)
    near <- function(x) ifelse(runif(60) < 0.8, x, sample(lv, 60, TRUE))
    d <- data.frame(r1 = ordered(near(truth), lv), r2 = ordered(near(truth), lv), r3 = ordered(near(truth), lv))
    d$r1[1:30] <- NA
    d$r2[31:60] <- NA   # r1 and r2 share no case
    res <- pa(data = d, vars = c("r1", "r2", "r3"), multiraterMethod = "cohen",
              pairwiseAnalysis = TRUE, heatmap = TRUE)
    f <- tempfile(fileext = ".png")
    on.exit(unlink(f), add = TRUE)
    res$heatmapPlot$saveAs(f)
    labels <- unlist(lapply(ggplot2::layer_data(ggplot2::last_plot(), 2)$label, as.character))
    expect_equal(sum(labels == "n/a"), 2)  # r1-r2 and r2-r1, never the diagonal
  })

  test_that("pathagreement: a reverse-coded numeric rater gets nominal Krippendorff's alpha, as the message says", {
    set.seed(4)
    t <- sample(0:2, 40, TRUE)
    u <- ifelse(runif(40) < 0.8, t, sample(0:2, 40, TRUE))
    d <- data.frame(a = ordered(t, levels = 0:2), b = ordered(u, levels = 2:0))
    res <- pa(data = d, vars = c("a", "b"), kripp = TRUE, krippMethod = "ordinal")
    k <- res$krippTable$asDF
    expect_identical(as.character(k$data_type[1]), "nominal")
    expect_equal(k$alpha[1], irr::kripp.alpha(rbind(t, u), "nominal")$value, tolerance = 1e-8)
    expect_match(.native_notice_text(res), "Krippendorff's alpha and Gwet's AC2 therefore use nominal scoring", fixed = TRUE)
    # Integer grades that merge by value keep ordinal alpha.
    m <- data.frame(r1 = ordered(c(0, 0, 1, 1, 2, 2, 0, 1, 2, 2)), r2 = ordered(c(0, 0, 0, 3, 3, 3, 0, 3, 3, 3)))
    res <- pa(data = m, vars = c("r1", "r2"), kripp = TRUE, krippMethod = "ordinal")
    expect_identical(as.character(res$krippTable$asDF$data_type[1]), "ordinal")
  })

  # Audit MEDIUMs (2026-12-23) -------------------------------------------------
  test_that("pathagreement M1: the unweighted fallback reason is a table note with the right reason", {
    d <- data.frame(a = factor(c("x", "y", "x", "y", "x", "y", "x", "x")),
                    b = factor(c("x", "y", "y", "y", "x", "y", "x", "y")))
    res <- pa(data = d, vars = c("a", "b"), wght = "squared", showClinicalSummary = TRUE)
    expect_identical(res$kappaTable$asDF$interpretation, "Moderate")
    expect_identical(note_text(res$kappaTable)[["weights"]],
                     "Weighted kappa needs ordered ratings, and not every rating variable is ordered, so unweighted kappa was used.")
    report <- res$reportTemplate$content
    expect_match(report, "was moderate (", fixed = TRUE)
    expect_false(grepl("note:", report, fixed = TRUE))
  })

  test_that("pathagreement M2: the single-pair report keeps its pair whatever the label's language", {
    set.seed(3)
    lv <- c("G1", "G2", "G3")
    truth <- sample(lv, 30, TRUE)
    rate <- function() ordered(ifelse(runif(30) < 0.8, truth, sample(lv, 30, TRUE)), lv)
    d <- data.frame(a = rate(), b = rate(), c = rate())
    meta <- list(domain = "messages", lang = "xx", plural_forms = "nplurals=2; plural=(n != 1)")
    opts <- fn("pathagreementOptions")$new(vars = c("a", "b", "c"), multiraterMethod = "cohen",
                                           wght = "equal", showClinicalSummary = TRUE)
    # The label's translation drops " vs ", as the Turkish one does.
    opts$.__enclos_env__$private$.translator <- getFromNamespace("Translator", "jmvcore")$new(
      list(domain = "messages", locale_data = list(messages = stats::setNames(
        list(meta, list("PSEUDO {first} - {second}")),
        c("", "Weighted Kappa (linear weights): {first} vs {second}")))))
    a <- fn("pathagreementClass")$new(options = opts, data = d)
    a$init(); a$run()
    expect_identical(a$results$kappaTable$asDF$method[1], "PSEUDO a - b")
    report <- a$results$reportTemplate$content
    expect_match(report, "Agreement between a and b was", fixed = TRUE)
    expect_false(grepl("among 3 raters evaluating", report, fixed = TRUE))
  })

  test_that("pathagreement M3: style heatmap rows are labelled with the case on that row", {
    clus <- get("pathagreement_clustering", envir = asNamespace(pkg))
    grobs <- list()
    testthat::local_mocked_bindings(
      arrangeGrob = function(...) { grobs[[length(grobs) + 1]] <<- list(...); grid::nullGrob() },
      .package = "gridExtra")
    res <- pa(data = clus, vars = c("A", "B", "C", "D", "E"), caseID = "Case_ID", performClustering = TRUE,
              showClusteringHeatmap = TRUE)
    f <- tempfile(fileext = ".png")
    res$diagnosticStyleHeatmap$saveAs(f)
    res$diagnosticStyleCombined$saveAs(f)
    expect_length(grobs, 2)
    for (h in list(grobs[[1]][[3]], grobs[[2]][[4]])) {
      hd <- h$data
      rater <- if ("RaterName" %in% names(hd)) as.character(hd$RaterName) else as.character(hd$Rater)
      ids <- clus$Case_ID[hd$OriginalCase]
      # Every tile's diagnosis is the rating of the case it stands for.
      truth <- mapply(function(id, r) as.character(clus[[r]][clus$Case_ID == id]), ids, rater)
      expect_identical(unname(truth), as.character(hd$Diagnosis))
      # Each axis label names the case on its row (it was the clustered position).
      id_at <- tapply(ids, as.integer(as.character(hd$Case)), unique)
      y <- ggplot2::ggplot_build(h)$layout$panel_params[[1]]$y
      at <- as.integer(round(abs(as.numeric(as.character(y$get_breaks())))))
      expect_identical(as.vector(y$get_labels()), as.vector(id_at[as.character(at)]))
    }
  })

  # The copy-ready report is translated whole: headings, sentences, statistics
  # and the method and band words spliced into them.
  test_that("pathagreement: the copy-ready report has no English left in Turkish", {
    catalog <- system.file("i18n", "tr.json", package = pkg)
    skip_if(!nzchar(catalog), "no compiled Turkish catalog (the umbrella ships none)")
    # jmvcore's own JSON reader: OncoPath does not import jsonlite.
    tr <- getFromNamespace("Translator", "jmvcore")$new(getFromNamespace("fromJSON", "jmvcore")(catalog))
    set.seed(3)
    lv <- c("G1", "G2", "G3")
    truth <- sample(lv, 30, TRUE)
    rate <- function() ordered(ifelse(runif(30) < 0.8, truth, sample(lv, 30, TRUE)), lv)
    d <- data.frame(a = rate(), b = rate(), c = rate())
    english <- c("Main result", "Additional detail", "Clinical interpretation", "Tip:", "Copy-ready",
                 "Agreement", "agreement", "raters", "cases", "Landis and Koch", "guidelines",
                 "Krippendorff's Alpha", "95% CI", "Almost", "Fleiss'", "below the conventional")
    runs <- list(two = list(vars = c("a", "b")),
                 pair = list(vars = c("a", "b", "c"), multiraterMethod = "cohen", wght = "equal"),
                 fleiss = list(vars = c("a", "b", "c")),
                 kripp = list(vars = c("a", "b", "c"), multiraterMethod = "krippendorff", krippMethod = "ordinal"))
    for (nm in names(runs)) {
      opts <- do.call(fn("pathagreementOptions")$new, c(runs[[nm]], showClinicalSummary = TRUE))
      opts$.__enclos_env__$private$.translator <- tr
      a <- fn("pathagreementClass")$new(options = opts, data = d)
      a$init(); a$run()
      report <- gsub("\\s+", " ", gsub("<[^>]+>", " ", a$results$reportTemplate$content))
      expect_match(report, "Ana sonuç:", fixed = TRUE)
      if (nm != "kripp") expect_match(report, "%95 GA", fixed = TRUE)
      for (w in english) expect_false(grepl(w, report, fixed = TRUE), info = paste(nm, w))
    }
  })

  # The measurement scale named in the Krippendorff downgrade messages is a
  # translated word inside the sentence (it was the raw option value).
  test_that("pathagreement: the Krippendorff scale messages are translated with their scale", {
    catalog <- system.file("i18n", "tr.json", package = pkg)
    skip_if(!nzchar(catalog), "no compiled Turkish catalog (the umbrella ships none)")
    tr <- getFromNamespace("Translator", "jmvcore")$new(getFromNamespace("fromJSON", "jmvcore")(catalog))
    x <- c("A", "B", "C", "A", "B", "C", "A", "B", "C", "C")
    y <- c("A", "B", "B", "A", "C", "C", "A", "B", "C", "B")
    runs <- list(
      conflict = list(d = data.frame(a = ordered(x, c("A", "B", "C")), b = ordered(y, c("C", "B", "A"))), m = "interval",
                      en = "Krippendorff's alpha for interval data requires numeric categories; these rating variables are ordered text categories",
                      tr = "Krippendorff alfası, aralık (interval) ölçekli veriler için sayısal kategoriler gerektirir; bu değerlendirme değişkenleri sıralı metin"),
      unordered = list(d = data.frame(a = factor(x), b = factor(y)), m = "ratio",
                       en = "Krippendorff's alpha for ratio data requires numeric categories with an ordering",
                       tr = "Krippendorff alfası, oran (ratio) ölçekli veriler için sıralı sayısal kategoriler gerektirir; bu değerlendirme değişkenleri sırasız"),
      labels = list(d = data.frame(a = ordered(x, c("A", "B", "C")), b = ordered(y, c("A", "B", "C"))), m = "interval",
                    en = "Krippendorff's alpha for interval data needs numeric categories; these categories are labels",
                    tr = "Krippendorff alfası, aralık (interval) ölçekli veriler için sayısal kategoriler gerektirir; bu kategoriler etiket"))
    for (nm in names(runs)) for (lang in c("en", "tr")) {
      opts <- fn("pathagreementOptions")$new(vars = c("a", "b"), kripp = TRUE, krippMethod = runs[[nm]]$m)
      if (lang == "tr") opts$.__enclos_env__$private$.translator <- tr
      a <- fn("pathagreementClass")$new(options = opts, data = runs[[nm]]$d)
      a$init(); a$run()
      text <- gsub("\\s+", " ", gsub("<[^>]+>", " ", .native_notice_text(a)))
      expect_match(text, runs[[nm]][[lang]], fixed = TRUE, info = paste(nm, lang))
    }
  })
})
