# Regression tests for meddecide 1.2.0 pre-release critical reevaluation (2026-12-20)

local_meddecide_pkg <- local({
    desc_path <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(desc_path)) {
        read.dcf(desc_path, fields = "Package")[1, 1]
    } else {
        pkg <- testthat::testing_package()
        if (!nzchar(pkg)) stop("Cannot determine package under test.")
        pkg
    }
})

local_get <- function(name) {
    get(name, envir = asNamespace(local_meddecide_pkg), inherits = FALSE)
}

local_notice_text <- function(results) {
    texts <- character(0)
    walk <- function(el) {
        if (inherits(el, "Notice") && isTRUE(el$visible)) {
            texts <<- c(texts, as.character(el$content))
        } else if (inherits(el, "Group") || inherits(el, "Array")) {
            for (item in el$items) walk(item)
        }
    }
    walk(results)
    texts
}

local_table_notes <- function(tbl) {
    vapply(tbl$notes, function(n) as.character(n$note), character(1))
}

local_has_numeric_na <- function(res) {
    hits <- character(0)
    walk <- function(el, path = "") {
        if (!isTRUE(el$visible)) return()
        if (inherits(el, "Table") && el$rowCount > 0) {
            for (r in seq_len(el$rowCount)) {
                for (cn in names(el$columns)) {
                    if (el$columns[[cn]]$type %in% c("number", "integer")) {
                        val <- el$getCell(rowNo = r, col = cn)$value
                        if (is.numeric(val) && length(val) == 1L && (is.na(val) || is.nan(val))) {
                            hits <<- c(hits, sprintf("%s[%d,%s]", paste0(path, el$name), r, cn))
                        }
                    }
                }
            }
        } else if (inherits(el, "Group") || inherits(el, "Array")) {
            for (item in el$items) walk(item, paste0(path, el$name, "/"))
        }
    }
    walk(res)
    hits
}

# ---- agreement ----

test_that("agreement paired comparison handles single-category 3-rater condition without Inf", {
    df <- data.frame(
        A1 = factor(rep("Pos", 15), levels = c("Pos", "Neg")),
        A2 = factor(rep("Pos", 15), levels = c("Pos", "Neg")),
        A3 = factor(rep("Pos", 15), levels = c("Pos", "Neg")),
        B1 = factor(c(rep("Pos", 8), rep("Neg", 7)), levels = c("Pos", "Neg")),
        B2 = factor(c(rep("Pos", 7), rep("Neg", 8)), levels = c("Pos", "Neg")),
        B3 = factor(c(rep("Pos", 8), rep("Neg", 7)), levels = c("Pos", "Neg"))
    )
    agreement <- local_get("agreement")
    res <- agreement(
        data = df, vars = c("A1", "A2", "A3"),
        pairedAgreementTest = TRUE, conditionBVars = c("B1", "B2", "B3"),
        pairedBootN = 500
    )
    tbl <- res$pairedAgreementGroup$pairedAgreementTable$asDF
    krow <- tbl[grepl("kappa", rownames(tbl), fixed = TRUE), , drop = FALSE]
    expect_equal(nrow(krow), 1L)
    expect_false(any(is.infinite(c(krow$condition_a, krow$condition_b, krow$difference))))
    expect_identical(res$pairedAgreementGroup$pairedAgreementTable$getCell(rowKey = "kappa", col = "interpretation")$value, "Not estimable")
})

test_that("agreement Lin's CCC preserves exact Cb and finite CI when pearson_r == 0", {
    df <- data.frame(R1 = c(-2, -1, 0, 1, 2, -2, -1, 0, 1, 2), R2 = c(1, 1, 1, 1, 1, 3, 3, 3, 3, 3))
    agreement <- local_get("agreement")
    res <- agreement(data = df, vars = c("R1", "R2"), linCCC = TRUE)
    ccc_df <- res$iccGroup$linCCCTable$asDF
    sd_x <- stats::sd(df$R1); sd_y <- stats::sd(df$R2); n <- nrow(df)
    v <- sd_x / sd_y
    u <- (mean(df$R1) - mean(df$R2)) / sqrt(sd_x * sd_y * (n - 1) / n)
    cb_expected <- 2 / (v + 1 / v + u^2)
    se_expected <- cb_expected / sqrt(n - 2)
    z <- stats::qnorm(0.975)
    expect_equal(ccc_df$bias_factor[1], cb_expected, tolerance = 1e-8)
    expect_equal(ccc_df$ccc[1], 0, tolerance = 1e-12)
    expect_equal(ccc_df$ci_lower[1], max(-1, -z * se_expected), tolerance = 1e-6)
    expect_equal(ccc_df$ci_upper[1], min(1, z * se_expected), tolerance = 1e-6)
    notes <- local_table_notes(res$iccGroup$linCCCTable)
    expect_false(any(grepl("identical", notes, fixed = TRUE)))
})

test_that("agreement Bhapkar reports unidirectional discordance accurately", {
    df <- data.frame(
        R1 = factor(rep("A", 20), levels = c("A", "B", "C")),
        R2 = factor(rep("B", 20), levels = c("A", "B", "C"))
    )
    agreement <- local_get("agreement")
    res <- agreement(data = df, vars = c("R1", "R2"), bhapkar = TRUE, stuartMaxwell = TRUE)
    notices <- local_notice_text(res)
    expect_true(any(grepl("one direction", notices, ignore.case = TRUE)))
    expect_false(any(grepl("fewer than two categories carry a discordant case", notices, fixed = TRUE)))
})

test_that("agreement Kendall's W handles constant raters without crashing", {
    df <- data.frame(R1 = rep(1, 10), R2 = rep(1, 10), R3 = rep(1, 10))
    agreement <- local_get("agreement")
    res <- agreement(data = df, vars = c("R1", "R2", "R3"), kendallW = TRUE)
    notices <- local_notice_text(res)
    expect_true(any(grepl("constant ratings", notices, ignore.case = TRUE)))
    expect_false(any(grepl("missing value where TRUE/FALSE needed", notices, fixed = TRUE)))
})

test_that("agreement Fleiss kappa lower CI is clamped to -1", {
    df <- data.frame(
        R1 = factor(c("A", "B", "A")),
        R2 = factor(c("B", "C", "A")),
        R3 = factor(c("C", "A", "B"))
    )
    agreement <- local_get("agreement")
    res <- agreement(data = df, vars = c("R1", "R2", "R3"), confLevel = 0.99)
    expect_gte(res$irrtable$asDF$ci_lower[1], -1)
})

test_that("agreement PABAK does not advise substituting PABAK under high rater bias", {
    df <- data.frame(
        R1 = factor(c(rep("Pos", 16), rep("Neg", 4)), levels = c("Pos", "Neg")),
        R2 = factor(c(rep("Pos", 4), rep("Neg", 16)), levels = c("Pos", "Neg"))
    )
    agreement <- local_get("agreement")
    res <- agreement(data = df, vars = c("R1", "R2"), pabak = TRUE)
    interp <- as.character(res$gwetGroup$pabakTable$asDF$interpretation[1])
    expect_false(grepl("PABAK may be more appropriate", interp, fixed = TRUE))
    expect_match(interp, "bias", ignore.case = TRUE)
})

test_that("agreement embedded sample size cites 1992, avoids contradictory rounding, and removes 2*raters floor", {
    agreement <- local_get("agreement")
    res1 <- agreement(
        agreementSampleSize = TRUE, ssMetric = "fleiss",
        ssNCategories = 2, ssNRaters = 3,
        ssKappaNull = 0.40, ssKappaAlt = 0.85,
        ssAlpha = 0.05, ssPower = 0.80
    )
    notes1 <- paste(local_table_notes(res1$pairedAgreementGroup$agreementSampleSizeTable), collapse = " ")
    expect_match(notes1, "Donner & Eliasziw 1992", fixed = TRUE)
    expect_false(grepl("Donner & Eliasziw 1987", notes1, fixed = TRUE))
    expect_false(grepl("smallest expected count is 5 and .* below 5", notes1))

    res2 <- agreement(
        agreementSampleSize = TRUE, ssMetric = "fleiss",
        ssNCategories = 5, ssNRaters = 6,
        ssKappaNull = 0.20, ssKappaAlt = 0.80,
        ssAlpha = 0.05, ssPower = 0.80
    )
    ss_df <- res2$pairedAgreementGroup$agreementSampleSizeTable$asDF
    n_req <- ss_df$value[grepl("Required", ss_df$parameter)]
    expect_lt(n_req[1], 12)
    notes2 <- paste(local_table_notes(res2$pairedAgreementGroup$agreementSampleSizeTable), collapse = " ")
    expect_match(notes2, "kappaSizePower", fixed = TRUE)
})

test_that("agreement bootstrap CI blanks zero-width intervals on perfect agreement", {
    df <- data.frame(
        R1 = factor(c(rep("A", 10), rep("B", 10))),
        R2 = factor(c(rep("A", 10), rep("B", 10)))
    )
    agreement <- local_get("agreement")
    res <- agreement(data = df, vars = c("R1", "R2"), bootstrapCI = TRUE, nBoot = 100)
    b_df <- res$advancedGroup$bootstrapCITable$asDF
    expect_true(all(grepl("Not estimable", b_df$ci_method, fixed = TRUE)))
    expect_true(all(is.na(b_df$ci_lower)))
    expect_true(all(is.na(b_df$ci_upper)))
})

test_that("agreement specificCluster ignores unused all-NA rows", {
    df <- data.frame(
        R1 = factor(c(rep("Pos", 6), rep("Neg", 6), NA)),
        R2 = factor(c(rep("Pos", 5), rep("Neg", 7), NA)),
        Cl = c(paste0("P", 1:12), NA)
    )
    agreement <- local_get("agreement")
    res <- agreement(
        data = df, vars = c("R1", "R2"),
        specificAgreement = TRUE, specificCIMethod = "bootstrap",
        specificCluster = "Cl", nBoot = 100
    )
    expect_gt(res$specificAgreementGroup$specificAgreementTable$rowCount, 0L)
})

test_that("agreement_rho_ci does not warn when hessian is not positive definite", {
    fn <- local_get("agreement_rho_ci")
    fit <- list(
        ok = TRUE, s2_case = 1, s2_rater = 0.25, s2_cluster = NA_real_,
        vcov_sd = matrix(c(-1, 0, 0, -1), nrow = 2, dimnames = list(c("case", "rater"), c("case", "rater"))),
        boundary = FALSE, hessian_pd = FALSE, converged = TRUE
    )
    expect_no_warning(out <- fn(fit, conf = 0.95))
    expect_false(isTRUE(out$ci_ok))
    expect_identical(out$reason, "hessian_not_pd")
})

# ---- kappaSizeCI ----

test_that("kappaSizeCI explanation is self-consistent when n_fixed < n_min < 11", {
    kappaSizeCI <- local_get("kappaSizeCI")
    res <- kappaSizeCI(
        outcome = "3", citype = "two_sided", kappa0 = 0.60, kappaL = 0.10, kappaU = 0.86,
        props = "0.11, 0.70, 0.19", raters = "6", alpha = 0.05, showExplanations = TRUE
    )
    txt <- res$text2$content
    expect_match(txt, "minimum 11 reported above", fixed = TRUE)
    expect_false(grepl("needs 9, and that is the figure reported", txt, fixed = TRUE))
})

# ---- lassologistic ----

test_that("lassologistic .init does not duplicate fixed rows on rerun", {
    set.seed(123)
    n <- 80
    x1 <- rnorm(n); x2 <- rnorm(n); x3 <- rnorm(n)
    y <- factor(ifelse(rbinom(n, 1, plogis(1.2 * x1 - 0.8 * x2)) == 1, "Pos", "Neg"))
    df <- data.frame(y = y, x1 = x1, x2 = x2, x3 = x3)
    opts <- local_get("lassologisticOptions")$new(
        outcome = "y", outcomeLevel = "Pos", explanatory = c("x1", "x2", "x3"),
        showModelComparison = TRUE
    )
    an <- local_get("lassologisticClass")$new(options = opts, data = df)
    an$run()
    r1 <- an$results$performance$rowCount
    v1 <- an$results$validationTable$rowCount
    an$.__enclos_env__$private$.status <- "none"
    an$init()
    an$run()
    expect_equal(an$results$performance$rowCount, r1)
    expect_equal(an$results$validationTable$rowCount, v1)
    expect_no_error(an$results$performance$asDF)
    expect_no_error(an$results$validationTable$asDF)
    expect_length(local_has_numeric_na(an$results), 0L)
})

# ---- psychopdaROC ----

test_that("psychopdaROC cohort pooling handles 0 usable markers, numeric collisions, and 'Fixed Effects' label", {
    psychopdaROC <- local_get("psychopdaROC")
    pool_fn <- local_get(".psychopdaPoolAUC")

    # Oracle check
    aucs <- c(0.72, 0.85, 0.78)
    ses <- c(0.06, 0.05, 0.07)
    p <- pool_fn(aucs, ses)
    y <- qlogis(aucs); v <- (ses / (aucs * (1 - aucs)))^2; w <- 1 / v
    fe <- sum(w * y) / sum(w)
    expect_equal(p$fixed$auc, plogis(fe), tolerance = 1e-12)

    # Zero-variance / tiny SE guard
    expect_null(pool_fn(c(0.5, 0.8), c(1e-200, 0.05)))

    # 0 usable markers -> omits method/independence notes
    df_sep <- data.frame(
        marker = c(1, 2, 3, 4, 10, 11, 12, 13, 1, 2, 3, 4, 10, 11, 12, 13),
        cls = factor(rep(c(rep("Neg", 4), rep("Pos", 4)), 2)),
        cohort = factor(rep(c("C1", "C2"), each = 8))
    )
    expect_no_warning(
        r0 <- psychopdaROC(
            data = df_sep, dependentVars = "marker", classVar = "cls",
            positiveClass = "Pos", negativeClass = "Neg",
            subGroup = "cohort", metaAnalysis = TRUE, refVar = NULL
        )
    )
    notes0 <- names(r0$metaAnalysisTable$notes)
    expect_false("method" %in% notes0)
    expect_false("independence" %in% notes0)
    expect_true("no_pool" %in% notes0)

    # Large numeric subGroup IDs must not collapse into identical rows in R6
    set.seed(7)
    df_num <- data.frame(
        marker = c(rnorm(10, 0), rnorm(10, 1.5), rnorm(10, 0), rnorm(10, 0.5)),
        cls = factor(rep(c(rep("Neg", 10), rep("Pos", 10)), 2)),
        cohort = c(rep(1e15 + 1, 20), rep(1e15 + 2, 20))
    )
    opts_n <- local_get("psychopdaROCOptions")$new(
        dependentVars = "marker", classVar = "cls",
        positiveClass = "Pos", negativeClass = "Neg",
        subGroup = "cohort", metaAnalysis = TRUE, refVar = NULL
    )
    an_n <- local_get("psychopdaROCClass")$new(options = opts_n, data = df_num)
    an_n$run()
    auc_df <- an_n$results$aucSummaryTable$asDF
    expect_equal(nrow(auc_df), 2L)
    expect_false(isTRUE(all.equal(auc_df$auc[1], auc_df$auc[2])))

    # Cohort literally named "Fixed Effects" must get distinct row_id in forest plot state
    set.seed(8)
    df_fe <- data.frame(
        marker = c(rnorm(15, 0), rnorm(15, 1.5), rnorm(15, 0), rnorm(15, 0.8)),
        cls = factor(rep(c(rep("Neg", 15), rep("Pos", 15)), 2)),
        cohort = factor(rep(c("Fixed Effects", "Cohort B"), each = 30))
    )
    r_fe <- psychopdaROC(
        data = df_fe, dependentVars = "marker", classVar = "cls",
        positiveClass = "Pos", negativeClass = "Neg",
        subGroup = "cohort", metaAnalysis = TRUE, forestPlot = TRUE, refVar = NULL
    )
    st <- r_fe$metaAnalysisForestPlot$get(key = "marker")$state$data
    expect_equal(length(unique(st$row_id)), nrow(st))
    expect_length(local_has_numeric_na(r_fe), 0L)
})

test_that("psychopdaROC effect sizes do not crash on a constant marker", {
    set.seed(11)
    df <- data.frame(
        m1 = rep(5, 40),
        m2 = c(rnorm(20, 0), rnorm(20, 1)),
        cls = factor(c(rep("Neg", 20), rep("Pos", 20)))
    )
    psychopdaROC <- local_get("psychopdaROC")
    res <- psychopdaROC(
        data = df, dependentVars = c("m1", "m2"), classVar = "cls",
        positiveClass = "Pos", negativeClass = "Neg",
        effectSizeAnalysis = TRUE, run = TRUE, refVar = NULL
    )
    expect_equal(res$effectSizeTable$rowCount, 1L)
    expect_match(res$effectSizeTable$asDF$effect_magnitude[1], "Not estimable", fixed = TRUE)
})

# ---- enhancedROC ----

test_that("enhancedROC keeps finite CITL for constant and separated risks and blanks unused cells", {
    enhancedROC <- local_get("enhancedROC")
    df <- data.frame(
        y = factor(c(rep("Neg", 20), rep("Pos", 20))),
        p_const = rep(0.5, 40),
        p_sep = c(rep(0.2, 20), rep(0.8, 20))
    )
    res <- enhancedROC(
        data = df, outcome = "y", positiveClass = "Pos",
        predictors = c("p_const", "p_sep"),
        predictionScale = "probability",
        calibrationAnalysis = TRUE, calibrationMetrics = TRUE,
        brierScore = TRUE, validationNegative = NULL
    )
    cal <- res$results$calibrationSummary$asDF
    expect_match(cal$interpretation[1], "Constant predicted risk", fixed = TRUE)
    expect_equal(cal$calibration_in_large[1], 0, tolerance = 1e-6)
    expect_equal(cal$calibration_in_large[2], 0, tolerance = 1e-6)
    expect_length(local_has_numeric_na(res), 0L)

    # Frozen validation keeps converged CITL with an extreme valid probability
    dv_score <- local_get(".dvScoreMetrics")
    set.seed(1)
    p_ext <- c(1e-9, seq(0.05, 0.95, length.out = 39))
    y_ext <- c(0L, rbinom(39, 1, p_ext[-1]))
    sc <- dv_score(y = y_ext, scores = p_ext, cutoff = 0.5, higher = TRUE, probability = TRUE)
    expect_true(is.finite(sc["calibration_in_large"]))
})

# ---- decisioncombine & decisioncompare ----

test_that("decisioncombine handles showPairedComparison toggle and hides individualTest3 for 2 tests", {
    df <- data.frame(
        G = factor(c(rep("D", 15), rep("H", 15))),
        T1 = factor(c(rep("P", 12), rep("N", 3), rep("P", 4), rep("N", 11))),
        T2 = factor(c(rep("P", 10), rep("N", 5), rep("P", 2), rep("N", 13)))
    )
    decisioncombine <- local_get("decisioncombine")
    res <- decisioncombine(
        data = df, gold = "G", goldPositive = "D",
        test1 = "T1", test1Positive = "P",
        test2 = "T2", test2Positive = "P",
        test3Positive = NULL, showIndividual = TRUE, showPairedComparison = TRUE
    )
    expect_false(isTRUE(res$individualTest3$test3Contingency$visible))
    expect_false(isTRUE(res$individualTest3$test3Stats$visible))
    expect_equal(res$pairedComparisonTable$rowCount, 4L)
    expect_length(local_has_numeric_na(res), 0L)
})

test_that("decisioncompare guards n_analyzed == 0 with excludeIndeterminate = FALSE", {
    df <- data.frame(
        gold = factor(c(rep("Pos", 10), rep("Neg", 10), rep(NA, 20))),
        t1 = factor(c(rep(NA, 20), rep("Pos", 10), rep("Neg", 10))),
        t2 = factor(rep(c("Pos", "Neg"), 20))
    )
    decisioncompare <- local_get("decisioncompare")
    res <- decisioncompare(
        df, gold = "gold", goldPositive = "Pos", goldNegative = "Neg",
        test1 = "t1", test1Positive = "Pos", test1Negative = "Neg",
        test2 = "t2", test2Positive = "Pos", test2Negative = "Neg",
        test3Positive = NULL, test3Negative = NULL,
        opa = TRUE, ci = TRUE, pp = TRUE, pprob = 0.10
    )
    expect_identical(res$opaTable$getCell(rowNo = 1, col = "opa")$value, "")
    expect_null(res$epirTable1$notes$pv_prevalence)
    expect_length(local_has_numeric_na(res), 0L)
})

# ---- decision, decisioncalculator, sequentialtests, nogoldstandard, decisioncurve ----

test_that("decisioncalculator assumptions panel does not recommend discrepant resolution", {
    decisioncalculator <- local_get("decisioncalculator")
    res <- decisioncalculator(TP = 20, FP = 5, FN = 4, TN = 30, ci = TRUE, showAbout = TRUE)
    html <- res$assumptions$content
    expect_match(html, "Avoid discrepant resolution", fixed = TRUE)
})

test_that("sequentialtests uses Youden-based plausibility checks and blanks NA table cells", {
    sequentialtests <- local_get("sequentialtests")
    res_hi <- sequentialtests(test1_sens = 0.45, test1_spec = 0.99, test2_sens = 0.85, test2_spec = 0.90)
    expect_false(any(grepl("Test 1 Uninformative", local_notice_text(res_hi), fixed = TRUE)))
    expect_false(any(grepl("Test 1 Low Discrimination", local_notice_text(res_hi), fixed = TRUE)))

    res_inv <- sequentialtests(test1_sens = 0.50, test1_spec = 0.50, test2_sens = 0.85, test2_spec = 0.90)
    expect_true(any(grepl("does not raise disease probability", local_notice_text(res_inv), fixed = TRUE)))
    expect_identical(res_inv$population_flow_table$getCell(rowNo = 1, col = "test_pos")$value, "")
})

test_that("nogoldstandard any_positive summary notes specificity fixed at 100%", {
    set.seed(5)
    df <- data.frame(
        T1 = factor(sample(c("Pos", "Neg"), 50, TRUE)),
        T2 = factor(sample(c("Pos", "Neg"), 50, TRUE)),
        T3 = factor(sample(c("Pos", "Neg"), 50, TRUE))
    )
    nogoldstandard <- local_get("nogoldstandard")
    res <- nogoldstandard(
        data = df, test1 = "T1", test1Positive = "Pos",
        test2 = "T2", test2Positive = "Pos",
        test3 = "T3", test3Positive = "Pos",
        test4Positive = NULL, test5Positive = NULL,
        method = "any_positive", showSummary = TRUE, bootstrap = FALSE
    )
    expect_match(res$clinical_summary$content, "fixed at 100% by construction", fixed = TRUE)
})

test_that("decisioncurve guards .init re-init and allows constant numeric binary rule", {
    set.seed(2)
    df <- data.frame(
        y = factor(c(rep("Yes", 25), rep("No", 25))),
        p = plogis(rnorm(50)),
        rule_const = rep(1, 50)
    )
    opts <- local_get("decisioncurveOptions")$new(
        outcome = "y", outcomePositive = "Yes",
        models = "p", decisionRuleVar = "rule_const", decisionRulePositive = "1"
    )
    an <- local_get("decisioncurveClass")$new(options = opts, data = df)
    an$run()
    r1 <- an$results$resultsTable$rowCount
    an$.__enclos_env__$private$.status <- "none"
    an$init()
    expect_equal(an$results$resultsTable$rowCount, r1)
})
