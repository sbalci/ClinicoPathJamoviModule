# Pre-release 1.1.7 regression tests for the 6 diagnostic test analyses
# (decision, decisioncalculator, decisioncombine, decisioncompare,
# sequentialtests, utils-nomogrammer). Portable between ClinicoPath and meddecide.

.r117_pkg <- function() {
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) read.dcf(description, fields = "Package")[[1L]]
               else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(trimws(package))) {
        stop("Cannot determine package under test", call. = FALSE)
    }
    package
}

.r117_ns <- function() {
    asNamespace(.r117_pkg())
}

.r117_text <- function(x) {
    txt <- gsub("<[^>]+>", " ", paste(x, collapse = " "))
    for (e in list(c("&#x2F;", "/"), c("&#x27;", "'"), c("&quot;", "\""),
                   c("&lt;", "<"), c("&gt;", ">"), c("&amp;", "&"))) {
        txt <- gsub(e[1], e[2], txt, fixed = TRUE)
    }
    trimws(gsub("[[:space:]]+", " ", txt))
}

.r117_row <- function(df, key) {
    df[gsub('^"|"$', "", rownames(df)) == key, , drop = FALSE]
}

.r117_mk2x2 <- function(TP, FP, FN, TN, tl = c("pos", "neg"), gl = c("dis", "non")) {
    data.frame(
        test = factor(rep(c(tl[1], tl[1], tl[2], tl[2]), c(TP, FP, FN, TN)), levels = tl),
        ref  = factor(rep(c(gl[1], gl[2], gl[1], gl[2]), c(TP, FP, FN, TN)), levels = gl)
    )
}

.r117_dec <- function(d, gn = "non", tn = "neg", ...) {
    ns <- .r117_ns()
    ns$decision(
        data = d,
        gold = "ref",
        goldPositive = "dis",
        goldNegative = gn,
        newtest = "test",
        testPositive = "pos",
        testNegative = tn,
        ...
    )
}

.r117_dc <- function(d, ...) {
    ns <- .r117_ns()
    args <- utils::modifyList(
        list(
            gold = "gold", goldPositive = "D", goldNegative = "N",
            test1 = "t1", test1Positive = "+", test1Negative = "-",
            test2 = "t2", test2Positive = "+", test2Negative = "-",
            test3 = NULL, test3Positive = NULL, test3Negative = NULL,
            stratify = NULL
        ),
        list(...),
        keep.null = TRUE
    )
    opts <- do.call(ns$decisioncompareOptions$new, args)
    a <- ns$decisioncompareClass$new(options = opts, data = d)
    a$init()
    a$run()
    a
}

.r117_dcomb <- function(d, t2 = "t2", t3 = NULL, ...) {
    ns <- .r117_ns()
    opts <- ns$decisioncombineOptions$new(
        gold = "gold",
        goldPositive = "D",
        test1 = "t1",
        test1Positive = "pos",
        test2 = t2,
        test2Positive = if (is.null(t2)) NULL else "pos",
        test3 = t3,
        test3Positive = if (is.null(t3)) NULL else "pos",
        ...
    )
    a <- ns$decisioncombineClass$new(options = opts, data = d)
    a$init()
    a$run()
    a
}

# ---- S2-1: 32-bit integer overflow in epiR::epi.tests() --------------------

test_that("S2-1: decisioncalculator handles counts > 46340 without integer overflow warnings", {
    skip_if_not_installed("epiR")
    ns <- .r117_ns()
    res <- expect_no_warning(
        ns$decisioncalculator(TP = 46341L, FP = 1L, FN = 1L, TN = 46341L, ci = TRUE)
    )
    dor_expected <- 46341^2
    expect_equal(res$advancedMetricsTable$asDF$dor[1], dor_expected, tolerance = 1e-6)
    num <- res$epirTable_number$asDF
    dor_row <- .r117_row(num, "diag.or")
    expect_equal(dor_row$est, dor_expected, tolerance = 1e-6)
    expect_true(is.finite(dor_row$lower) && is.finite(dor_row$upper))
    rat <- res$epirTable_ratio$asDF
    se_row <- .r117_row(rat, "se")
    expect_equal(se_row$est, 46341 / 46342, tolerance = 1e-10)
    expect_true(is.finite(se_row$lower) && is.finite(se_row$upper))
})

test_that("S2-1: decision casts conf_table to double before epiR::epi.tests()", {
    skip_if_not_installed("epiR")
    d <- .r117_mk2x2(46341L, 1L, 1L, 46341L)
    res <- expect_no_warning(.r117_dec(d, ci = TRUE))
    num <- res$epirTable_number$asDF
    dor_row <- .r117_row(num, "diag.or")
    expect_equal(dor_row$est, 46341^2, tolerance = 1e-6)
    expect_true(is.finite(dor_row$lower) && is.finite(dor_row$upper))
    se_row <- .r117_row(res$epirTable_ratio$asDF, "se")
    expect_equal(se_row$est, 46341 / 46342, tolerance = 1e-10)
})

test_that("S2-1: decisioncompare casts conf_table to double before epiR::epi.tests()", {
    skip_if_not_installed("epiR")
    ns <- .r117_ns()
    d <- data.frame(
        gold = factor(c("D", "D", "N", "N"), levels = c("D", "N")),
        t1 = factor(c("+", "-", "+", "-"), levels = c("+", "-")),
        t2 = factor(c("+", "-", "+", "-"), levels = c("+", "-"))
    )
    opts <- ns$decisioncompareOptions$new(
        gold = "gold", goldPositive = "D", goldNegative = "N",
        test1 = "t1", test1Positive = "+", test1Negative = "-",
        test2 = "t2", test2Positive = "+", test2Negative = "-",
        test3 = NULL, test3Positive = NULL, test3Negative = NULL,
        stratify = NULL, ci = TRUE
    )
    a <- ns$decisioncompareClass$new(options = opts, data = d)
    a$init()
    int_tab <- as.table(matrix(c(46341L, 1L, 1L, 46341L), nrow = 2, byrow = TRUE))
    expect_identical(storage.mode(int_tab), "integer")
    expect_no_warning(a$.__enclos_env__$private$.populateConfidenceIntervals(1L, "t1", int_tab))
    se_row <- .r117_row(a$results$epirTable1$asDF, "se")
    expect_equal(se_row$est, 46341 / 46342, tolerance = 1e-10)
    expect_true(is.finite(se_row$lower) && is.finite(se_row$upper))
})

# ---- S2-2: decisioncompare 3-test disjoint empty pairwise guard ------------

test_that("S2-2: decisioncompare 3-test disjoint data reports no statistical comparison", {
    # Each of the 3 tests is observed on its own disjoint 20-row block:
    # neither Cochran's Q nor any pairwise McNemar test has overlapping cases.
    n_blk <- 20L
    gold_blk <- factor(rep(c("D", "N"), each = 10L), levels = c("D", "N"))
    call_blk <- factor(c(rep("+", 8L), rep("-", 2L), rep("+", 2L), rep("-", 8L)),
                       levels = c("+", "-"))
    na_blk <- factor(rep(NA_character_, n_blk), levels = c("+", "-"))
    d <- data.frame(
        gold = c(gold_blk, gold_blk, gold_blk),
        t1 = c(call_blk, na_blk, na_blk),
        t2 = c(na_blk, call_blk, na_blk),
        t3 = c(na_blk, na_blk, call_blk)
    )
    a <- .r117_dc(
        d,
        test3 = "t3", test3Positive = "+", test3Negative = "-",
        statComp = TRUE, showSummary = TRUE, showReportSentence = TRUE
    )
    sm <- .r117_text(a$results$summaryReport$content)
    rp <- .r117_text(a$results$reportSentence$content)
    expect_match(sm, "No statistical comparison between the tests could be computed", fixed = TRUE)
    expect_match(sm, "neither the global Cochran's Q test nor any pairwise McNemar test produced a result", fixed = TRUE)
    expect_false(grepl("pairwise comparisons and their confidence intervals in the tables above are unaffected", sm, fixed = TRUE))
    expect_match(rp, "No statistical comparison between the tests could be computed", fixed = TRUE)
    expect_match(rp, "Report the per-test performance only", fixed = TRUE)
    expect_false(grepl("Report the pairwise comparisons and their confidence intervals instead", rp, fixed = TRUE))
})

# ---- S2-3: decision {analyzed} vs analysed typo ----------------------------

test_that("S2-3: decision missingDataSummary renders analyzed integer count instead of ellipsis", {
    d <- .r117_mk2x2(10L, 2L, 3L, 15L)
    d$test[1:2] <- NA
    res <- .r117_dec(d, od = TRUE)
    txt <- .r117_text(res$missingDataSummary$content)
    expect_match(txt, "28 of 30 cases analyzed.", fixed = TRUE)
    expect_false(grepl("{analyzed}", txt, fixed = TRUE))
    expect_false(grepl("\u2026", txt, fixed = TRUE))
})

# ---- S2-4: decisioncombine McNemar mid-p at ties (gained == lost > 0) ------

test_that("S2-4: decisioncombine McNemar mid-p matches Fagerland (2013) eq. 6 at ties", {
    # Direct check on .pairedChange for ties, zero discordance, and non-ties.
    d_min <- data.frame(
        gold = factor(rep(c("D", "N"), each = 10L), levels = c("D", "N")),
        t1 = factor(rep(c("pos", "neg"), each = 10L), levels = c("pos", "neg")),
        t2 = factor(rep(c("pos", "neg"), each = 10L), levels = c("pos", "neg"))
    )
    a <- .r117_dcomb(d_min, t2 = "t2", t3 = NULL)
    pc <- a$.__enclos_env__$private$.pairedChange

    # Tie: gained = 1, lost = 1 (discordant = 2) -> 1 - 0.5 * dbinom(1, 2, 0.5) = 0.75
    r_tie1 <- pc(c(TRUE, FALSE, TRUE, FALSE), c(FALSE, TRUE, TRUE, FALSE), way = 0L)
    expect_identical(c(r_tie1$gained, r_tie1$lost), c(1L, 1L))
    expect_equal(r_tie1$p, 0.75, tolerance = 1e-12)

    # Tie: gained = 2, lost = 2 (discordant = 4) -> 1 - 0.5 * dbinom(2, 4, 0.5) = 13/16 = 0.8125
    r_tie2 <- pc(c(TRUE, TRUE, FALSE, FALSE, TRUE), c(FALSE, FALSE, TRUE, TRUE, TRUE), way = 0L)
    expect_identical(c(r_tie2$gained, r_tie2$lost), c(2L, 2L))
    expect_equal(r_tie2$p, 1 - 0.5 * stats::dbinom(2, 4, 0.5), tolerance = 1e-12)

    # Zero discordance -> p = 1
    r_zero <- pc(c(TRUE, FALSE), c(TRUE, FALSE), way = 0L)
    expect_identical(r_zero$p, 1)

    # Non-tie: gained = 1, lost = 5 (discordant = 6) -> 2*pbinom(1,6,.5) - dbinom(1,6,.5) = 0.125
    r_asym <- pc(c(TRUE, rep(FALSE, 5L), TRUE), c(FALSE, rep(TRUE, 5L), TRUE), way = 0L)
    expect_equal(r_asym$p, 0.125, tolerance = 1e-12)

    # End-to-end 3-test Majority vs Test 1 with an exact sensitivity tie (gained = 2, lost = 2):
    # Among D: "+/+/+" (10), "+/-/-" (2: t1 right, majority wrong -> lost=2),
    #          "-/+/+" (2: majority right, t1 wrong -> gained=2), "-/-/-" (6).
    mk_pat <- function(pats, counts, gold_val) {
        x <- rep(pats, counts)
        out <- data.frame(gold = factor(rep(gold_val, length(x)), levels = c("D", "N")))
        for (j in 1:3) {
            s <- substr(x, 2 * j - 1, 2 * j - 1)
            out[[paste0("t", j)]] <- factor(ifelse(s == "+", "pos", "neg"), levels = c("pos", "neg"))
        }
        out
    }
    d3 <- rbind(
        mk_pat(c("+/+/+", "+/-/-", "-/+/+", "-/-/-"), c(10L, 2L, 2L, 6L), "D"),
        mk_pat(c("+/+/+", "+/-/-", "-/+/+", "-/-/-"), c(2L, 3L, 3L, 12L), "N")
    )
    a3 <- .r117_dcomb(d3, t2 = "t2", t3 = "t3", showPairedComparison = TRUE)
    pt <- a3$results$pairedComparisonTable$asDF
    row_maj1 <- .r117_row(pt, "majority_1")
    expect_identical(c(row_maj1$sensGained, row_maj1$sensLost), c(2L, 2L))
    expect_equal(row_maj1$sensP, 13 / 16, tolerance = 1e-12)
})

# ---- S2-5: decision comparator mode allows zero-margin candidate tests -----

test_that("S2-5: decision comparator mode computes PPA/NPA/OPA for never-positive and never-negative tests", {
    # Never-positive test: TP=0, FP=0, FN=10, TN=20
    d_neg <- .r117_mk2x2(0L, 0L, 10L, 20L)
    for (mode in c("method", "consensus")) {
        r <- .r117_dec(d_neg, referenceType = mode, ci = TRUE)
        cm <- r$comparatorMetrics$asDF
        expect_equal(cm$estimate[1], 0, tolerance = 1e-12, info = mode)
        expect_equal(cm$estimate[2], 1, tolerance = 1e-12, info = mode)
        expect_equal(cm$estimate[3], 20 / 30, tolerance = 1e-12, info = mode)
        expect_equal(cm$lower[1], 0, tolerance = 1e-12, info = mode)
        expect_equal(cm$upper[2], 1, tolerance = 1e-12, info = mode)
        expect_true(is.na(cm$estimate[4]), info = mode)
        expect_match(r$comparatorReport$content, "PPA 0.0% (0/10), NPA 100.0% (20/20)", fixed = TRUE, info = mode)
    }

    # Never-negative test: TP=10, FP=20, FN=0, TN=0 (both explicit and NULL testNegative)
    d_pos <- .r117_mk2x2(10L, 20L, 0L, 0L)
    for (tn in list("neg", NULL)) {
        r <- .r117_dec(d_pos, tn = tn, referenceType = "method", ci = TRUE)
        cm <- r$comparatorMetrics$asDF
        expect_equal(cm$estimate[1], 1, tolerance = 1e-12)
        expect_equal(cm$estimate[2], 0, tolerance = 1e-12)
        expect_equal(cm$estimate[3], 10 / 30, tolerance = 1e-12)
        expect_true(is.na(cm$estimate[5]))
        rules <- .r117_row(r$referenceDefinition$asDF, "Positive and negative rules")$value
        expect_match(rules, "test: positive = pos; negative = neg", fixed = TRUE)
    }

    # Disease reference mode MUST still reject zero-margin candidate tests
    expect_error(.r117_dec(d_neg, referenceType = "disease"), "2x2 table cannot be formed", fixed = TRUE)
    expect_error(.r117_dec(d_pos, referenceType = "disease"), "2x2 table cannot be formed", fixed = TRUE)

    # Comparator mode MUST still reject when 0 determinate pairs remain
    d_empty <- .r117_mk2x2(5L, 5L, 5L, 5L)
    d_empty$test[] <- NA
    expect_error(.r117_dec(d_empty, referenceType = "method"), "No analyzed cases remain", fixed = TRUE)
})

# ---- S3-1: decisioncompare IEEE 754 half-up rounding tolerance -------------

test_that("S3-1: decisioncompare rounds exact .x5 fractions half-up consistently", {
    # 23/80 = 28.75% and 51/80 = 63.75% suffered downward IEEE 754 error without tolerance.
    d <- data.frame(
        gold = factor(rep("D", 80L), levels = c("D", "N")),
        t1 = factor(c(rep("+", 23L), rep("-", 57L)), levels = c("+", "-")),
        t2 = factor(c(rep("+", 51L), rep("-", 29L)), levels = c("+", "-"))
    )
    a <- .r117_dc(d, statComp = TRUE, showSummary = TRUE, showReportSentence = TRUE)
    priv <- a$.__enclos_env__$private
    expect_equal(priv$.halfUp(23 / 80 * 100, 1L), 28.8)
    expect_equal(priv$.halfUp(51 / 80 * 100, 1L), 63.8)
    expect_identical(priv$.formatP(0.0285), "= 0.029")
    expect_identical(priv$.formatP(0.0625), "= 0.063")

    sm <- .r117_text(a$results$summaryReport$content)
    rp <- .r117_text(a$results$reportSentence$content)
    expect_match(sm, "accuracy 28.8% vs 63.8%.", fixed = TRUE)
    expect_match(rp, "accuracy was 28.8% for t1 and 63.8% for t2", fixed = TRUE)
    expect_false(grepl("28.7%|63.7%", paste(sm, rp)))
})

# ---- S3-2: decisioncombine .calcWilsonCI endpoint clamping -----------------

test_that("S3-2: decisioncombine Wilson CI clamps 0/n to exact 0 and n/n to exact 1", {
    mk <- function(cD, cN) {
        pats <- c(names(cD), names(cN))
        counts <- c(cD, cN)
        x <- rep(pats, counts)
        d <- data.frame(gold = factor(rep(rep(c("D", "N"), c(length(cD), length(cN))), counts),
                                      levels = c("D", "N")))
        for (j in 1:2) {
            s <- substr(x, 2 * j - 1, 2 * j - 1)
            d[[paste0("t", j)]] <- factor(ifelse(s == "+", "pos", "neg"), levels = c("pos", "neg"))
        }
        d
    }
    # Test 1 has 0 TP -> Sens = 0/10; Serial loses 0 specificity vs Test 1 (lost = 0 -> way = -1)
    d <- mk(c("+/+" = 0L, "+/-" = 0L, "-/+" = 6L, "-/-" = 4L),
            c("+/+" = 0L, "+/-" = 1L, "-/+" = 10L, "-/-" = 89L))
    a <- .r117_dcomb(d, t2 = "t2", t3 = NULL, showPairedComparison = TRUE)
    priv <- a$.__enclos_env__$private

    for (n in c(1L, 5L, 10L, 15L, 40L, 100L)) {
        ci0 <- priv$.calcWilsonCI(0, n)
        cin <- priv$.calcWilsonCI(n, n)
        expect_identical(ci0[1], 0)
        expect_identical(cin[2], 1)
    }

    ci_tbl <- a$results$combinationTableCI$asDF
    sens_t1 <- .r117_row(ci_tbl, "Test 1 alone_sens")
    expect_identical(sens_t1$lower, 0)

    paired <- a$results$pairedComparisonTable$asDF
    # Serial vs Test 1: sensLost = 0 (since t1 had 0 TP), way = -1 -> upper bound must be exact 0
    ser1 <- .r117_row(paired, "serial_1")
    expect_identical(ser1$sensLost, 0L)
    expect_identical(ser1$sensUpper, 0)
})

# ---- S3-3: decisioncombine heatmap & forest notice for exact-zero ratios ---

test_that("S3-3: decisioncombine heatmap colors exact-zero ratios at low pole and forest notice separates them", {
    mk <- function(cD, cN) {
        pats <- c(names(cD), names(cN))
        counts <- c(cD, cN)
        x <- rep(pats, counts)
        d <- data.frame(gold = factor(rep(rep(c("D", "N"), c(length(cD), length(cN))), counts),
                                      levels = c("D", "N")))
        for (j in 1:2) {
            s <- substr(x, 2 * j - 1, 2 * j - 1)
            d[[paste0("t", j)]] <- factor(ifelse(s == "+", "pos", "neg"), levels = c("pos", "neg"))
        }
        d
    }
    # "+/+" is empty (NA LR+); "Test 1 alone" has TP=0, FP=1 (exact 0 LR+ with [0, U] CI);
    # "Test 2 alone" has TP=6, FP=10 (positive finite LR+).
    d <- mk(c("+/+" = 0L, "+/-" = 0L, "-/+" = 6L, "-/-" = 4L),
            c("+/+" = 0L, "+/-" = 1L, "-/+" = 10L, "-/-" = 89L))
    a_heat <- .r117_dcomb(d, t2 = "t2", t3 = NULL, showHeatmap = TRUE, filterStatistic = "lrPos")

    # Capture the ggplot printed by .plotHeatmap
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    expect_true(isTRUE(a_heat$.__enclos_env__$private$.plotHeatmap(
        a_heat$results$heatmapPlot, ggtheme = ggplot2::theme_minimal())))

    # Also test exact-zero fill vs NA fill directly via ggplot_build on the printed plot
    built_plot <- NULL
    local_env <- new.env(parent = environment(a_heat$.__enclos_env__$private$.plotHeatmap))
    local_env$print <- function(x, ...) { built_plot <<- x; invisible(x) }
    fn_copy <- a_heat$.__enclos_env__$private$.plotHeatmap
    environment(fn_copy) <- local_env
    fn_copy(a_heat$results$heatmapPlot, ggtheme = ggplot2::theme_minimal())
    expect_s3_class(built_plot, "ggplot")
    gb <- ggplot2::ggplot_build(built_plot)
    tile_data <- gb$data[[1]]
    text_data <- gb$data[[2]]
    y_labs <- gb$layout$panel_params[[1]]$y$get_labels()
    t1_y <- which(y_labs == "Test 1 alone")
    pp_y <- which(y_labs == "+/+")
    t1_fill <- tile_data$fill[tile_data$y == t1_y]
    pp_fill <- tile_data$fill[tile_data$y == pp_y]
    t1_label <- text_data$label[text_data$y == t1_y]
    expect_identical(t1_label, "0.00")
    expect_false(identical(t1_fill, pp_fill))
    expect_identical(tolower(t1_fill), "#ef8a8a")

    # Forest notice separates exact-zero rows from unestimable rows
    a_for <- .r117_dcomb(d, t2 = "t2", t3 = NULL, showForest = TRUE, filterStatistic = "all")
    notices <- .r117_text(.native_notice_text(a_for$results))
    expect_match(notices, "ratio estimate of exactly 0", fixed = TRUE)
    expect_match(notices, "cannot be placed on a logarithmic axis", fixed = TRUE)

    # Pure exact-zero omission (only Test 1 alone has LR+ = 0, no empty patterns):
    d_zero_only <- mk(c("+/+" = 0L, "+/-" = 0L, "-/+" = 6L, "-/-" = 4L),
                      c("+/+" = 1L, "+/-" = 1L, "-/+" = 10L, "-/-" = 88L))
    a_zo <- .r117_dcomb(d_zero_only, t2 = "t2", t3 = NULL, showForest = TRUE, filterStatistic = "lrPos")
    notices_zo <- .r117_text(.native_notice_text(a_zo$results))
    expect_match(notices_zo, "ratio estimate of exactly 0", fixed = TRUE)
    expect_false(grepl("have no estimate with a confidence interval", notices_zo, fixed = TRUE))
})

# ---- S3-4: decisioncalculator assumptions panel tailored to .diagRatioRules -

test_that("S3-4: decisioncalculator assumptions panel claims Haldane-Anscombe only when applied", {
    ns <- .r117_ns()

    # TP = 0, FP = 1, FN = 10, TN = 99: LR+ and DOR are "zero", LR- is "raw" (no "corrected")
    r_zero <- ns$decisioncalculator(TP = 0, FP = 1, FN = 10, TN = 99, showAbout = TRUE)
    a_zero <- .r117_text(r_zero$assumptions$content)
    expect_false(grepl("Haldane-Anscombe", a_zero, fixed = TRUE))
    expect_match(a_zero, "reported as exactly 0 without point-estimate correction", fixed = TRUE)

    # TP = 1, FP = 0, FN = 99, TN = 1: LR+ and DOR are "undefined", LR- is "raw" (no "corrected")
    r_undef <- ns$decisioncalculator(TP = 1, FP = 0, FN = 99, TN = 1, showAbout = TRUE)
    a_undef <- .r117_text(r_undef$assumptions$content)
    expect_false(grepl("Haldane-Anscombe", a_undef, fixed = TRUE))
    expect_match(a_undef, "left blank as not estimable", fixed = TRUE)

    # TP = 45, FP = 0, FN = 5, TN = 50: LR+ and DOR are "corrected"
    r_corr <- ns$decisioncalculator(TP = 45, FP = 0, FN = 5, TN = 50, showAbout = TRUE)
    a_corr <- .r117_text(r_corr$assumptions$content)
    expect_match(a_corr, "Haldane-Anscombe continuity correction (+0.5) was applied only to ratios", fixed = TRUE)
    expect_false(grepl("reported as exactly 0", a_corr, fixed = TRUE))

    # TP = 50, FP = 5, FN = 0, TN = 45: DOR is "corrected", LR- is "zero"
    r_both <- ns$decisioncalculator(TP = 50, FP = 5, FN = 0, TN = 45, showAbout = TRUE)
    a_both <- .r117_text(r_both$assumptions$content)
    expect_match(a_both, "Haldane-Anscombe continuity correction", fixed = TRUE)
    expect_match(a_both, "reported as exactly 0 without point-estimate correction", fixed = TRUE)
})

# ---- S3-5: sequentialtests sensitivity analysis plot range [0.001, 0.999] --

test_that("S3-5: sequentialtests sensitivity analysis plot covers [0.001, 0.999]", {
    ns <- .r117_ns()
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)

    for (prev in c(0.001, 0.005, 0.999)) {
        opts <- ns$sequentialtestsOptions$new(
            test1_sens = 0.9, test1_spec = 0.85,
            test2_sens = 0.85, test2_spec = 0.95,
            prevalence = prev,
            strategy = "serial_positive",
            show_plots = TRUE
        )
        a <- ns$sequentialtestsClass$new(options = opts, data = data.frame())
        a$init()
        a$run()

        captured <- NULL
        local_env <- new.env(parent = environment(a$.__enclos_env__$private$.plot_sensitivity_analysis))
        local_env$print <- function(x, ...) { captured <<- x; invisible(x) }
        fn_copy <- a$.__enclos_env__$private$.plot_sensitivity_analysis
        environment(fn_copy) <- local_env
        expect_true(isTRUE(fn_copy(a$results$plot_sensitivity_analysis, ggtheme = ggplot2::theme_minimal())))
        expect_s3_class(captured, "ggplot")
        xs <- captured$data$Prevalence
        expect_equal(min(xs), 0.001, tolerance = 1e-12)
        expect_equal(max(xs), 0.999, tolerance = 1e-12)
        expect_true(any(abs(xs - prev) < 1e-12))
        expect_true(all(is.finite(captured$data$Value)))
    }
})

# ---- S3-6: utils-nomogrammer.R explicit NULL & extreme logodds -------------

test_that("S3-6: nomogrammer handles explicit NULL arguments and extreme log-odds cleanly", {
    nom <- .r117_ns()$nomogrammer
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)

    # Explicit NULL for unused pair
    p1 <- expect_no_warning(nom(Prevalence = 0.3, Sens = NULL, Spec = NULL, Plr = 4.5, Nlr = 0.125))
    expect_s3_class(p1, "ggplot")
    p2 <- expect_no_warning(nom(Prevalence = 0.3, Sens = 0.9, Spec = 0.8, Plr = NULL, Nlr = NULL))
    expect_s3_class(p2, "ggplot")

    # Extreme log-odds where post_prob_pos saturates to 1.0 in IEEE 754
    p3 <- expect_no_warning(nom(Prevalence = 0.999, Plr = 1e15, Nlr = 0.1, Detail = TRUE, NullLine = TRUE))
    expect_s3_class(p3, "ggplot")
    expect_no_error(gb <- ggplot2::ggplot_build(p3))
    expect_true(all(is.finite(gb$data[[1]]$y)))
    expect_match(p3$labels$subtitle, ">99.999%", fixed = TRUE)

    # Exact chance diagonal Sens = 1/3, Spec = 2/3 should not warn PLR < 1
    p4 <- expect_no_warning(nom(Prevalence = 0.5, Sens = 1 / 3, Spec = 2 / 3))
    expect_s3_class(p4, "ggplot")
})

# ---- S4 polish: pp=TRUE accuracy notes, Fagan chance notice, Youden CI -----

test_that("S4: pp=TRUE sets observed-sample accuracy note in decisioncalculator and decisioncompare", {
    ns <- .r117_ns()

    # decisioncalculator epirTable_ratio
    r_pp <- ns$decisioncalculator(TP = 90, FP = 30, FN = 20, TN = 80, ci = TRUE, pp = TRUE, pprob = 0.05)
    expect_match(r_pp$epirTable_ratio$notes$sample_accuracy$note,
                 "prevalence observed in this sample", fixed = TRUE)
    expect_match(r_pp$epirTable_ratio$notes$sample_accuracy$note,
                 "not at the supplied population prevalence", fixed = TRUE)
    r_nopp <- ns$decisioncalculator(TP = 90, FP = 30, FN = 20, TN = 80, ci = TRUE, pp = FALSE)
    expect_null(r_nopp$epirTable_ratio$notes[["sample_accuracy"]])

    # decisioncompare comparisonTable
    d <- data.frame(
        gold = factor(rep(c("D", "N"), each = 25L), levels = c("D", "N")),
        t1 = factor(c(rep("+", 20L), rep("-", 5L), rep("+", 5L), rep("-", 20L)), levels = c("+", "-")),
        t2 = factor(c(rep("+", 18L), rep("-", 7L), rep("+", 3L), rep("-", 22L)), levels = c("+", "-"))
    )
    a_pp <- .r117_dc(d, pp = TRUE, pprob = 0.05)
    expect_match(a_pp$results$comparisonTable$notes$sample_accuracy$note,
                 "Overall accuracy is computed at the prevalence observed", fixed = TRUE)
    a_nopp <- .r117_dc(d, pp = FALSE)
    expect_null(a_nopp$results$comparisonTable$notes[["sample_accuracy"]])
})

test_that("S4: decisioncalculator chance-diagonal Fagan keeps drawable=TRUE with INFO notice", {
    ns <- .r117_ns()
    r <- ns$decisioncalculator(TP = 10, FP = 10, FN = 20, TN = 20, fagan = TRUE)
    expect_true(isTRUE(r$plot1$state$drawable))
    expect_match(.native_notice_text(r), "Uninformative test on Fagan nomogram", fixed = TRUE)
})

test_that("S4: decision qualifies Youden's Index interpretation when 95% CI includes 0", {
    # Small sample: TP=3, FP=1, FN=1, TN=3 -> J = 0.500 (Acceptable band), Agresti-Caffo 95% CI includes 0
    r_small <- .r117_dec(.r117_mk2x2(3L, 1L, 1L, 3L),
                         showClinicalInterpretation = TRUE, showNaturalLanguage = TRUE)
    notices <- .r117_text(.native_notice_text(r_small))
    interp <- .r117_text(r_small$clinicalInterpretation$content)
    summary <- .r117_text(r_small$naturalLanguageSummary$content)

    expect_match(notices, "Discrimination is not established in this sample", fixed = TRUE)
    expect_match(interp, "Point estimate only: the 95% confidence interval for Youden's index", fixed = TRUE)
    expect_match(interp, "includes 0", fixed = TRUE)
    expect_match(summary, "Precision Caveat:", fixed = TRUE)
    expect_match(summary, "includes 0", fixed = TRUE)

    # Larger sample: TP=35, FP=15, FN=15, TN=35 -> J = 0.400, 95% CI strictly above 0
    r_large <- .r117_dec(.r117_mk2x2(35L, 15L, 15L, 35L),
                         showClinicalInterpretation = TRUE, showNaturalLanguage = TRUE)
    expect_false(grepl("Discrimination is not established", .r117_text(.native_notice_text(r_large)), fixed = TRUE))
    expect_false(grepl("Point estimate only:", .r117_text(r_large$clinicalInterpretation$content), fixed = TRUE))
    expect_false(grepl("Precision Caveat:", .r117_text(r_large$naturalLanguageSummary$content), fixed = TRUE))
})
