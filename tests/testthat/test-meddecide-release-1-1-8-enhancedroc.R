# Pre-release 1.1.8 regression tests for enhancedROC (independent re-review 2026-11-30,
# group C: C-1 .. C-4). Portable between ClinicoPath and meddecide.

.r118enhancedroc_pkg <- function() {
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) read.dcf(description, fields = "Package")[[1L]]
               else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(trimws(package))) {
        stop("Cannot determine package under test", call. = FALSE)
    }
    package
}

.r118enhancedroc_run <- function(...) {
    fn <- get("enhancedROC", envir = asNamespace(.r118enhancedroc_pkg()), inherits = FALSE)
    args <- utils::modifyList(list(validationNegative = NULL), list(...), keep.null = TRUE)
    suppressWarnings(do.call(fn, args))
}

.r118enhancedroc_text <- function(x) {
    txt <- gsub("<[^>]+>", " ", paste(x, collapse = " "))
    for (e in list(c("&#x27;", "'"), c("&quot;", "\""), c("&lt;", "<"), c("&gt;", ">"), c("&amp;", "&"))) {
        txt <- gsub(e[1], e[2], txt, fixed = TRUE)
    }
    trimws(gsub("[[:space:]]+", " ", txt))
}

test_that("wide numeric identifiers keep patient, site and partition identity", {
    d <- data.frame(
        y = factor(rep(c("N", "P"), 20)),
        score = (seq_len(40) %% 11) + rep(c(0, 2), 20),
        id = 1e16 + 2 * seq_len(40),
        site = 1e15 + rep(1:2, each = 20),
        partition = 1e15 + rep(3:4, each = 20)
    )
    d_text <- d
    identifiers <- c("id", "site", "partition")
    d_text[identifiers] <- lapply(d[identifiers], function(x) factor(sprintf("%.0f", x)))
    analyze <- function(data, siteID = "site") .r118enhancedroc_run(
        data = data, outcome = "y", predictors = "score", positiveClass = "P",
        validationPanel = TRUE, validationNegative = "N", direction = "higher",
        modelVersion = "fixed", thresholdSource = "prespecified", impactCutoffs = "4",
        patientID = "id", siteID = siteID, partitionID = "partition",
        validationBootstrap = TRUE, validationDraws = 100, seed = 21
    )
    main <- .r118enhancedroc_run(data = d, outcome = "y", predictors = "score",
        positiveClass = "P", direction = "higher", patientID = "id")
    expect_match(.native_notice_text(main$results), "Patient clustering is inactive", fixed = TRUE)

    actual <- analyze(d)$results
    reference <- analyze(d_text)$results
    expect_equal(actual$validationContext$asDF, reference$validationContext$asDF)
    expect_equal(actual$frozenMetrics$asDF, reference$frozenMetrics$asDF)
    expect_equal(unique(actual$frozenMetrics$asDF$clusters), c(40, 20))

    # Repeated IDs really do share a cluster and remain subject to scope checks.
    conflict <- d
    conflict$id[21] <- conflict$id[1]
    expect_error(analyze(conflict), "Patient IDs span sites", fixed = TRUE)
    expect_error(analyze(conflict, siteID = NULL), "Patient overlap across partitions", fixed = TRUE)
    conflict$y[21] <- "P"
    expect_error(analyze(conflict), "Reference status is inconsistent", fixed = TRUE)
})

test_that("C-1: interval-method notes and footnotes survive the default (notes off) page", {
    skip_if_not_installed("pROC")
    set.seed(9)
    d3 <- data.frame(y = factor(rep(c("low", "mid", "high"), c(30, 25, 35)), levels = c("low", "mid", "high")))
    d3$m <- stats::rnorm(90) + as.integer(d3$y)
    r <- .r118enhancedroc_run(data = d3, outcome = "y", positiveClass = NULL, predictors = "m",
        multiClassROC = TRUE, useBootstrap = TRUE, bootstrapSamples = 200)
    t <- r$results$multiClassAUC
    expect_true("ci" %in% names(t$notes))
    expect_match(t$notes[["ci"]]$note, "bootstrap", fixed = TRUE)
    # the per-cell footnote naming the actual interval type and resample count
    fn <- t$getCell(rowNo = 1, "auc_lower")$footnotes
    expect_gte(length(fn), 1L)
    expect_match(paste(fn, collapse = " "), "usable resamples", fixed = TRUE)

    set.seed(1)
    d <- data.frame(y = factor(rep(c("N", "P"), c(60, 40)), levels = c("N", "P")),
                    m = c(stats::rnorm(60), stats::rnorm(40, 1)))
    r2 <- .r118enhancedroc_run(data = d, outcome = "y", positiveClass = "P", predictors = "m",
        partialAuc = TRUE, bootstrapPartialAUC = TRUE, bootstrapSamples = 200)
    pa <- r2$results$partialAucAnalysis
    expect_true("pauc_ci" %in% names(pa$notes))
    expect_match(pa$notes[["pauc_ci"]]$note, "McClish-normalized", fixed = TRUE)
})

test_that("C-2: in-sample calibration and sample-prevalence caveats survive the default page", {
    skip_if_not_installed("pROC")
    set.seed(17)
    d <- data.frame(y = factor(c(rep("P", 40), rep("N", 60)), levels = c("N", "P")),
                    m = 50 + 10 * c(stats::rnorm(40, 1), stats::rnorm(60)))
    r <- .r118enhancedroc_run(data = d, outcome = "y", positiveClass = "P", predictors = "m",
        clinicalMetrics = TRUE, calibrationAnalysis = TRUE, brierScore = TRUE, hosmerLemeshow = TRUE)
    cal <- r$results$calibrationSummary
    expect_true("scale" %in% names(cal$notes))
    expect_match(cal$notes[["scale"]]$note, "fitted to these same data", fixed = TRUE)
    hl <- r$results$hosmerLemeshowTable
    expect_true("hl_caution" %in% names(hl$notes))
    clin <- r$results$clinicalApplicationMetrics
    expect_true("prevalence" %in% names(clin$notes))
    expect_match(clin$notes[["prevalence"]]$note, "consecutive or cross-sectional", fixed = TRUE)
    # the numbers themselves are unchanged: in-sample logistic Brier
    yb <- d$y == "P"
    fit <- stats::fitted(stats::glm(yb ~ d$m, family = stats::binomial()))
    expect_equal(cal$getCell(rowNo = 1, "brier_score")$value, mean((fit - yb)^2), tolerance = 1e-10)
})

test_that("C-3: a round seed is printed as typed, not in scientific notation", {
    skip_if_not_installed("pROC")
    set.seed(8)
    d <- data.frame(y = factor(c(rep("P", 30), rep("N", 50)), levels = c("N", "P")),
                    m = c(stats::rnorm(30, 1), stats::rnorm(50)))
    r <- .r118enhancedroc_run(data = d, outcome = "y", positiveClass = "P", predictors = "m",
        useBootstrap = TRUE, bootstrapSamples = 200, bootstrapMethod = "percentile", seed = 100000)
    a <- r$results$aucSummary
    expect_identical(a$notes[["seed"]]$note, "Random seed: 100000")
    expect_match(a$notes[["ci_method"]]$note, "random seed 100000", fixed = TRUE)
    expect_false(grepl("e+05", a$notes[["ci_method"]]$note, fixed = TRUE))
})

test_that("C-4: no negative zero optimism, no redundant screening note, hull of a below-chance curve", {
    skip_if_not_installed("pROC")
    # (1) perfect separation: optimism is exactly 0, printed without a minus sign
    set.seed(2)
    d <- data.frame(y = c(rep(1, 15), rep(0, 25)), p = c(stats::runif(15, .6, 1), stats::runif(25, 0, .5)))
    d$p[1] <- 1; d$p[40] <- 0   # this fixture's mean optimism is about -1e-17 (printed "-0.0000" before)
    r <- .r118enhancedroc_run(data = d, outcome = "y", positiveClass = NULL, predictors = "p",
        internalValidation = TRUE, bootstrapSamples = 200)
    txt <- .r118enhancedroc_text(r$results$analysisSummary$content)
    expect_match(txt, "Optimism = 0.0000", fixed = TRUE)
    expect_false(grepl("-0.0000", txt, fixed = TRUE))

    # (2) screening note only when the sample prevalence is the one used
    set.seed(12)
    d2 <- data.frame(y = factor(c(rep("P", 35), rep("N", 55)), levels = c("N", "P")),
                     m = c(stats::rnorm(35, 1), stats::rnorm(55)))
    r_user <- .r118enhancedroc_run(data = d2, outcome = "y", positiveClass = "P", predictors = "m",
        clinicalContext = "screening", useObservedPrevalence = FALSE, prevalence = 0.02)
    expect_false(grepl("Screening Context Note", .r118enhancedroc_text(.native_notice_text(r_user$results)), fixed = TRUE))
    r_obs <- .r118enhancedroc_run(data = d2, outcome = "y", positiveClass = "P", predictors = "m",
        clinicalContext = "screening")
    expect_match(.r118enhancedroc_text(.native_notice_text(r_obs$results)), "Screening Context Note", fixed = TRUE)

    # (3) a curve below the diagonal: its hull is the diagonal (AUC 0.5), and the row says why
    set.seed(17)
    d3 <- data.frame(y = factor(c(rep("P", 30), rep("N", 50)), levels = c("N", "P")),
                     l = c(stats::rnorm(30, -2), stats::rnorm(50)))
    r3 <- .r118enhancedroc_run(data = d3, outcome = "y", positiveClass = "P", predictors = "l",
        direction = "higher", convexHull = TRUE)
    h <- r3$results$convexHullTable$asDF
    expect_lt(h$empirical_auc, 0.5)
    expect_gte(h$hull_auc, 0.5)   # the hull always contains the chance diagonal
    expect_match(h$interpretation, "below the chance diagonal", fixed = TRUE)
})
