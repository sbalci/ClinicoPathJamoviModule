# Pre-release regression tests for meddecide 1.1.7: agreement and kappaSize*.
# Portable across ClinicoPath and meddecide (uses helper-agreement.R and
# resolves package namespace dynamically).

.rel117_pkg <- function() {
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) read.dcf(description, fields = "Package")[[1L]]
               else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(trimws(package)))
        stop("Cannot determine package under test", call. = FALSE)
    package
}

.rel117_fn <- function(name) {
    get(name, envir = asNamespace(.rel117_pkg()), inherits = FALSE)
}

.rel117_root <- function() {
    p <- testthat::test_path("..", "..")
    if (file.exists(file.path(p, "jamovi", "agreement.u.yaml"))) p else ""
}

test_that("S1-1: mixed factor and numeric ratings are not space-padded in agreement metrics", {
    skip_if_not_installed("irr")
    d <- data.frame(
        R1 = factor(rep(c("1", "10"), 15), levels = c("1", "10")),
        R2 = rep(c(1, 10), 15),
        R3 = rep(c(1, 10), 15),
        B1 = factor(rep(c("1", "10"), 15), levels = c("1", "10")),
        B2 = factor(rep(c("1", "10"), 15), levels = c("1", "10")),
        B3 = factor(rep(c("1", "10"), 15), levels = c("1", "10"))
    )

    # 2-rater headline, bootstrap CI, iota, paired agreement comparison
    a2 <- agreement_run(
        d, vars = c("R1", "R2"),
        bootstrapCI = TRUE, nBoot = 100, seed = 42,
        iota = TRUE,
        pairedAgreementTest = TRUE, conditionBVars = c("B1", "B2"), pairedBootN = 500
    )$results

    expect_equal(a2$irrtable$asDF$peragree[1], 100, tolerance = 1e-10)
    expect_equal(a2$irrtable$asDF$kappa[1], 1, tolerance = 1e-10)

    bt <- a2$advancedGroup$bootstrapCITable$asDF
    expect_equal(bt$estimate[bt$metric == "Proportion of exact agreement"], 1, tolerance = 1e-10)
    expect_equal(bt$estimate[grepl("Cohen", bt$metric)], 1, tolerance = 1e-10)

    expect_equal(a2$maxwellREGroup$iotaTable$asDF$iota_value[1], 1, tolerance = 1e-10)

    pt <- a2$pairedAgreementGroup$pairedAgreementTable$asDF
    expect_equal(pt$condition_a, c(1, 1), tolerance = 1e-10)
    expect_equal(pt$condition_b, c(1, 1), tolerance = 1e-10)
    expect_equal(pt$difference, c(0, 0), tolerance = 1e-10)
    expect_equal(pt$p_value, c(1, 1), tolerance = 1e-10)

    # 3-rater Light's kappa and paired agreement comparison
    a3 <- agreement_run(
        d, vars = c("R1", "R2", "R3"),
        lightKappa = TRUE,
        pairedAgreementTest = TRUE, conditionBVars = c("B1", "B2", "B3"), pairedBootN = 500
    )$results
    expect_equal(a3$lightKappaTableGroup$lightKappaTable$asDF$kappa[1], 1, tolerance = 1e-10)
    pt3 <- a3$pairedAgreementGroup$pairedAgreementTable$asDF
    expect_equal(pt3$difference, c(0, 0), tolerance = 1e-10)
    expect_equal(pt3$p_value, c(1, 1), tolerance = 1e-10)
})

test_that("S1-2: Finn coefficient maps mixed factor+numeric and character subsets onto one scale", {
    skip_if_not_installed("irr")
    # Mixed factor("0","1") + numeric 0/1 identical ratings -> +1.000 (not inverted -1.000)
    d_mix <- data.frame(
        R1 = factor(rep(c("0", "1"), 10), levels = c("0", "1")),
        R2 = rep(c(0, 1), 10)
    )
    r_mix <- agreement_run(d_mix, vars = c("R1", "R2"), finn = TRUE, finnLevels = 2)$results
    expect_equal(r_mix$lightKappaTableGroup$finnTable$asDF$finn_value[1], 1, tolerance = 1e-10)

    # Multi-level character subsets {"A","C"} vs {"A","B","C"} -> 0.875
    d_chr <- data.frame(
        R1 = c("A", "C", "A", "C", "A", "C"),
        R2 = c("A", "B", "A", "C", "A", "C"),
        stringsAsFactors = FALSE
    )
    r_chr <- agreement_run(d_chr, vars = c("R1", "R2"), finn = TRUE, finnLevels = 3)$results
    expect_equal(r_chr$lightKappaTableGroup$finnTable$asDF$finn_value[1], 0.875, tolerance = 1e-10)
})

test_that("S1-3 and S3-4: Gwet's AC handles 0 shared cases, single-category SE=NaN, nominal AC2, and unrounded t-CI", {
    skip_if_not_installed("irrCAC")

    # 1. Zero shared cases -> clean notice, no crash, no NaN
    d_zero <- data.frame(
        R1 = factor(c("A", "B", NA, NA), levels = c("A", "B")),
        R2 = factor(c(NA, NA, "A", "B"), levels = c("A", "B"))
    )
    r_zero <- agreement_run(d_zero, vars = c("R1", "R2"), gwet = TRUE)$results
    tbl_zero <- r_zero$gwetGroup$gwetTable
    expect_true(nzchar(agreement_subanalysis_notice(tbl_zero)))
    expect_true(is.na(tbl_zero$asDF$coefficient[1]))

    # 2. Unanimous single-category numeric ratings -> blank SE/CI/p, se0 note, no "Almost perfect"
    d_single <- data.frame(R1 = rep(1, 12), R2 = rep(1, 12))
    r_single <- agreement_run(d_single, vars = c("R1", "R2"), gwet = TRUE)$results
    tbl_single <- r_single$gwetGroup$gwetTable
    df_single <- tbl_single$asDF
    expect_true(is.na(df_single$se[1]) && !is.nan(df_single$se[1]))
    expect_true(is.na(df_single$ci_lower[1]) && is.na(df_single$ci_upper[1]) && is.na(df_single$p[1]))
    notes_single <- agreement_notes(tbl_single)
    expect_true("se0" %in% names(notes_single))
    expect_false(grepl("Almost perfect", notes_single[["interpretation"]], fixed = TRUE))

    # 3. Unordered nominal factors with gwetWeights = "linear" -> downgrade to AC1 + weight_override
    withr::local_seed(17)
    lv <- c("TypeA", "TypeB", "TypeC")
    x <- sample(lv, 40, replace = TRUE)
    y <- ifelse(stats::runif(40) < 0.7, x, sample(lv, 40, replace = TRUE))
    d_nom <- data.frame(R1 = factor(x, levels = lv), R2 = factor(y, levels = lv))
    r_nom_w <- agreement_run(d_nom, vars = c("R1", "R2"), gwet = TRUE, gwetWeights = "linear")$results
    r_nom_u <- agreement_run(d_nom, vars = c("R1", "R2"), gwet = TRUE, gwetWeights = "unweighted")$results
    expect_identical(r_nom_w$gwetGroup$gwetTable$asDF$method[1], "Gwet's AC1 (unweighted)")
    expect_equal(r_nom_w$gwetGroup$gwetTable$asDF$coefficient[1],
                 r_nom_u$gwetGroup$gwetTable$asDF$coefficient[1], tolerance = 1e-10)
    expect_true("weight_override" %in% names(agreement_notes(r_nom_w$gwetGroup$gwetTable)))

    # 4. Unrounded t-interval computed from coef and se (not 3-dp parsed conf.int)
    df_u <- r_nom_u$gwetGroup$gwetTable$asDF
    t_crit <- stats::qt(0.975, df = nrow(d_nom) - 1L)
    expect_equal(df_u$ci_lower[1], max(-1, df_u$coefficient[1] - t_crit * df_u$se[1]), tolerance = 1e-10)
    expect_equal(df_u$ci_upper[1], min(1, df_u$coefficient[1] + t_crit * df_u$se[1]), tolerance = 1e-10)
})

test_that("S2-1: kappa planning uses normalized inputs and conditional advice", {
    skip_if_not_installed("kappaSize")
    fn_fixed <- .rel117_fn("kappaSizeFixedN")
    fn_ci <- .rel117_fn("kappaSizeCI")

    # Binary p > 0.5 restores entered proportion in Summary pane; 0.001 step triggers slightly-lower note
    r_hi <- suppressWarnings(fn_fixed(
        outcome = "2", kappa0 = 0.60, props = "0.80, 0.20", raters = "2",
        alpha = 0.05, n = 100L, showSummary = TRUE
    ))
    expect_match(r_hi$text_summary$content, "Event Proportion: 0.8", fixed = TRUE)
    expect_match(r_hi$text_summary$content, "slightly lower than the bound", fixed = TRUE)

    # Unnormalized 3-category props within 0.001 normalize before hitting engine
    r_un <- suppressWarnings(fn_fixed(
        outcome = "3", kappa0 = 0.60, props = "0.333, 0.333, 0.3335", raters = "3",
        alpha = 0.05, n = 100L, showSummary = TRUE
    ))
    expect_true(nzchar(r_un$text_summary$content))
    expect_false(grepl("could not be run", r_un$text_summary$content, fixed = TRUE))

    # The default planning note identifies the binding target without promising attainment.
    r_ci <- suppressWarnings(fn_ci())
    expect_match(.kappa_notes(r_ci), "The lower target governs sample size.", fixed = TRUE)
    expect_match(.kappa_notes(r_ci), "The probability of reaching it is unknown.", fixed = TRUE)
    expect_false(grepl("\\benrol\\b", .kappa_notes(r_ci), ignore.case = TRUE))

    # Check enrollment wording where the small-sample notice actually recommends it.
    r_small <- fn_ci(citype = "one_sided", props = "0.5", kappa0 = 0.9, kappaL = 0.1)
    expect_match(.kappa_warnings(r_small), "consider enrolling at least 25 subjects", fixed = TRUE)

    r_low <- suppressWarnings(fn_fixed(
        outcome = "2", kappa0 = 0.20, props = "0.20, 0.80", raters = "2",
        alpha = 0.05, n = 15L
    ))
    expect_match(.kappa_warnings(r_low), "the planned interval includes chance agreement", fixed = TRUE)
    expect_match(.kappa_warnings(r_low), "Consider evaluating a larger sample or more raters.", fixed = TRUE)
    expect_match(.kappa_warnings(r_low), "increases the risk of a false positive", fixed = TRUE)
    expect_match(.kappa_warnings(r_low), "enrolling more subjects", fixed = TRUE)
    expect_false(grepl("\\benrol\\b", .kappa_notes(r_low), ignore.case = TRUE))
})

test_that("S2-2: Bhapkar does not blow up to ~1e16 under 100% one-way discordance", {
    d <- data.frame(
        R1 = factor(rep("A", 20), levels = c("A", "B")),
        R2 = factor(rep("B", 20), levels = c("A", "B"))
    )
    r <- agreement_run(d, vars = c("R1", "R2"), bhapkar = TRUE)$results
    tb <- r$raterBiasGroup$bhapkarTable
    expect_true(is.na(tb$asDF$chisq[1]))
    expect_true(nzchar(agreement_subanalysis_notice(tb)))
})

test_that("S2-3: confusionMatrix and multiAnnotatorConcordance guard continuous data and empty row/col sums", {
    withr::local_seed(23)
    d_cont <- data.frame(
        R1 = stats::rnorm(30, 50, 10),
        R2 = stats::rnorm(30, 50, 10),
        R3 = stats::rnorm(30, 50, 10)
    )
    r_cont <- agreement_run(
        d_cont, vars = c("R1", "R2", "R3"),
        confusionMatrix = TRUE,
        multiAnnotatorConcordance = TRUE, predictionRater = "R1"
    )$results
    expect_equal(r_cont$advancedGroup$confusionMatrixTable$rowCount, 0L)
    expect_true("type_error" %in% names(agreement_notes(r_cont$advancedGroup$confusionMatrixTable)))
    expect_true("type_error" %in% names(agreement_notes(r_cont$advancedGroup$concordanceF1Table)))
    expect_true(all(is.na(r_cont$advancedGroup$concordanceF1Table$asDF$value)))

    # Empty reference row (C never assigned by R1, assigned by R2) -> NA under row normalization
    d_cat <- data.frame(
        R1 = factor(c("A", "A", "B", "B", "A", "B"), levels = c("A", "B", "C")),
        R2 = factor(c("A", "B", "B", "C", "A", "C"), levels = c("A", "B", "C"))
    )
    r_row <- agreement_run(
        d_cat, vars = c("R1", "R2"),
        confusionMatrix = TRUE, confusionNormalize = "row"
    )$results$advancedGroup$confusionMatrixTable$asDF
    expect_true(all(is.na(r_row$proportion[r_row$reference_class == "C"])))

    # Empty predicted column (C never assigned by R2, assigned by R1) -> NA under column normalization
    d_cat2 <- data.frame(R1 = d_cat$R2, R2 = d_cat$R1)
    r_col <- agreement_run(
        d_cat2, vars = c("R1", "R2"),
        confusionMatrix = TRUE, confusionNormalize = "column"
    )$results$advancedGroup$confusionMatrixTable$asDF
    expect_true(all(is.na(r_col$proportion[r_col$predicted_class == "C"])))
})

test_that("S2-4: bootstrapCI omits unweighted Fleiss kappa when weights are requested for 3+ raters", {
    skip_if_not_installed("irrCAC")
    withr::local_seed(29)
    lv <- c("G1", "G2", "G3")
    base <- sample(lv, 30, replace = TRUE)
    mk <- function() factor(ifelse(stats::runif(30) < 0.75, base, sample(lv, 30, TRUE)),
                            levels = lv, ordered = TRUE)
    d <- data.frame(R1 = mk(), R2 = mk(), R3 = mk())
    r <- agreement_run(d, vars = names(d), wght = "equal", bootstrapCI = TRUE, nBoot = 100, seed = 42)$results
    bt <- r$advancedGroup$bootstrapCITable
    expect_true(agreement_blank_row(bt, "kappa", "metric"))   # the row stays, without a value
    expect_true("weights_unsupported" %in% names(agreement_notes(bt)))
})

test_that("S2-5: raterClustering and caseClustering emit domain notices on 0-overlap euclidean/manhattan pairs", {
    # R1 only rates rows 1..5, R3 only rates rows 6..10 -> 0 overlap between R1 and R3
    d_rc <- data.frame(
        R1 = c(10.1, 12.2, 14.3, 16.4, 18.5, NA, NA, NA, NA, NA),
        R2 = c(10.2, 12.1, 14.5, 16.0, 18.2, 20.1, 22.3, 24.4, 26.5, 28.6),
        R3 = c(NA, NA, NA, NA, NA, 20.2, 22.0, 24.1, 26.3, 28.4)
    )
    # Rows 1..5 rated only by R1 & R2; rows 6..10 rated only by R3 & R4 -> 0 overlap between row 1 and row 6
    d_cc <- data.frame(
        R1 = c(10.1, 12.2, 14.3, 16.4, 18.5, NA, NA, NA, NA, NA),
        R2 = c(10.2, 12.1, 14.5, 16.0, 18.2, NA, NA, NA, NA, NA),
        R3 = c(NA, NA, NA, NA, NA, 20.1, 22.3, 24.4, 26.5, 28.6),
        R4 = c(NA, NA, NA, NA, NA, 20.2, 22.0, 24.1, 26.3, 28.4)
    )
    for (metric in c("euclidean", "manhattan")) {
        rr <- agreement_run(
            d_rc, vars = names(d_rc),
            raterClustering = TRUE, clusterDistance = metric, clusterMethod = "hierarchical"
        )$results$raterClusterGroup$raterClusterTable
        expect_true(nzchar(agreement_subanalysis_notice(rr)), info = paste("rater", metric))
        # one row per rater, laid in .init(); the refusal leaves them blank
        expect_equal(rr$rowCount, 3L, info = paste("rater", metric))
        for (key in rr$rowKeys) expect_true(agreement_blank_row(rr, key, "rater"), info = paste("rater", metric, key))

        rc <- agreement_run(
            d_cc, vars = names(d_cc),
            caseClustering = TRUE, caseClusterDistance = metric, caseClusterMethod = "hierarchical"
        )$results$raterClusterGroup$caseClusterTable
        expect_true(nzchar(agreement_subanalysis_notice(rc)), info = paste("case", metric))
        expect_equal(rc$rowCount, 0L, info = paste("case", metric))
    }
})

test_that("S3-1: computedVariablesInfo clears with vars and on <2 rater early return", {
    root <- .rel117_root()
    if (nzchar(root)) {
        ry <- yaml::read_yaml(file.path(root, "jamovi", "agreement.r.yaml"))
        cvi <- Filter(function(x) identical(x$name, "computedVariablesInfo"), ry$items)[[1L]]
        expect_true("vars" %in% cvi$clearWith)
    }

    ns <- asNamespace(.rel117_pkg())
    d <- data.frame(R1 = factor(c("A", "B", "A", "B")))
    opts <- ns$agreementOptions$new(vars = "R1")
    a <- ns$agreementClass$new(options = opts, data = d)
    a$init()
    a$results$computedVariablesInfo$setContent("<div>stale computed info</div>")
    suppressWarnings(suppressMessages(a$run()))
    expect_identical(a$results$computedVariablesInfo$content, "")
})

test_that("S3-2: pairedAgreementTest honors exct = TRUE for 3+ raters", {
    skip_if_not_installed("irr")
    withr::local_seed(37)
    lv <- c("A", "B", "C")
    n <- 40
    d <- data.frame(
        A1 = factor(sample(lv, n, TRUE, prob = c(0.6, 0.3, 0.1)), levels = lv),
        A2 = factor(sample(lv, n, TRUE, prob = c(0.2, 0.5, 0.3)), levels = lv),
        A3 = factor(sample(lv, n, TRUE, prob = c(0.1, 0.2, 0.7)), levels = lv),
        B1 = factor(sample(lv, n, TRUE, prob = c(0.5, 0.3, 0.2)), levels = lv),
        B2 = factor(sample(lv, n, TRUE, prob = c(0.3, 0.4, 0.3)), levels = lv),
        B3 = factor(sample(lv, n, TRUE, prob = c(0.2, 0.3, 0.5)), levels = lv)
    )
    r_ex <- agreement_run(
        d, vars = c("A1", "A2", "A3"),
        pairedAgreementTest = TRUE, conditionBVars = c("B1", "B2", "B3"),
        exct = TRUE, pairedBootN = 500, seed = 42
    )$results$pairedAgreementGroup$pairedAgreementTable$asDF
    krow <- r_ex[grepl("Conger", r_ex$metric, fixed = TRUE), ]
    expect_equal(nrow(krow), 1L)
    expect_equal(krow$condition_a, irr::kappam.fleiss(d[, 1:3], exact = TRUE)$value, tolerance = 1e-10)
    expect_equal(krow$condition_b, irr::kappam.fleiss(d[, 4:6], exact = TRUE)$value, tolerance = 1e-10)
})

test_that("S3-3: PABAK uses max(n_cat_scale, n_cat_observed) without q=2 vs multi-category contradiction", {
    d <- data.frame(
        R1 = factor(c("A", "B", "A", "B", "A", "B", "A", "B", "A", "B"), levels = c("A", "B")),
        R2 = factor(c("B", "B", "C", "B", "B", "C", "B", "B", "C", "B"), levels = c("B", "C"))
    )
    r <- agreement_run(d, vars = c("R1", "R2"), pabak = TRUE)$results$gwetGroup$pabakTable
    df <- r$asDF
    po <- mean(as.character(d$R1) == as.character(d$R2))
    expect_equal(df$pabak[1], (3 * po - 1) / 2, tolerance = 1e-10)
    expect_true(is.na(df$prevalenceIndex[1]) && is.na(df$biasIndex[1]))
    notes <- agreement_notes(r)
    expect_match(notes[["q_source"]], "q = 3", fixed = TRUE)
    expect_true("multicategory" %in% names(notes))
})

test_that("S3-5: Krippendorff ratio alpha explains NaN on negative/zero-sum values", {
    skip_if_not_installed("irr")
    d <- data.frame(
        R1 = c(-5, -2, 1, 3, -4, 2, -1, 4),
        R2 = c(-4, -1, 2, 4, -3, 1, 1, 3)
    )
    r <- agreement_run(d, vars = c("R1", "R2"), kripp = TRUE, krippMethod = "ratio")$results
    kt <- r$krippTableGroup$krippTable
    expect_true(is.na(kt$asDF$alpha[1]) && !is.nan(kt$asDF$alpha[1]))
    notes <- agreement_notes(kt)
    expect_true("ratio_domain" %in% names(notes))
    expect_match(notes[["ratio_domain"]], "Interval", fixed = TRUE)
})

test_that("S3-6: agreement.u.yaml enabling/labeling and continuous loaTable note", {
    root <- .rel117_root()
    if (nzchar(root)) {
        uy_txt <- paste(readLines(file.path(root, "jamovi", "agreement.u.yaml"), warn = FALSE), collapse = "\n")
        expect_match(uy_txt, "name: krippMethod\\s+enable: \\(kripp \\|\\| bootstrapCI\\)")
        expect_match(uy_txt, "name: ssNCategories\\s+format: number\\s+enable: \\(agreementSampleSize && !ssMetric:icc\\)")
        expect_match(uy_txt, "Create Consensus Variable \\(Categorical\\)")
        expect_match(uy_txt, "Case Agreement Categorization \\(Categorical\\)")
    }

    withr::local_seed(41)
    d_cont <- data.frame(R1 = stats::rnorm(25, 10, 2), R2 = stats::rnorm(25, 10, 2))
    r <- agreement_run(d_cont, vars = c("R1", "R2"), loaVariable = TRUE)$results
    expect_true("continuous" %in% names(agreement_notes(r$loaTable)))
    expect_true("continuous" %in% names(agreement_notes(r$loaDetailTable)))
})

test_that("S3-7: specific-agreement note, latent cluster fallback, BA constant average, pairwise ref, and pooled Cochran check", {
    # 1. Specific agreement bootstrap note says pairwise complete
    d_sa <- data.frame(
        R1 = factor(rep(c("N", "N", "Y", "Y", "Y"), 8)),
        R2 = factor(rep(c("N", "Y", "Y", "Y", "N"), 8)),
        R3 = factor(c(rep(NA, 10), rep(c("N", "Y"), 15)))
    )
    sa_tbl <- agreement_run(
        d_sa, vars = c("R1", "R2", "R3"),
        specificAgreement = TRUE, specificCIMethod = "bootstrap", nBoot = 100, seed = 11
    )$results$specificAgreementGroup$specificAgreementTable
    expect_match(agreement_notes(sa_tbl)[["ci_bootstrap"]], "pairwise complete", fixed = TRUE)
    expect_false(grepl("complete across all selected raters", agreement_notes(sa_tbl)[["ci_bootstrap"]], fixed = TRUE))

    # 2. Bland-Altman proportionalBias with constant pair averages -> clean note, no subscript error
    d_ba <- data.frame(R1 = c(1.1, 2.2, 3.3, 4.4, 5.5, 6.6), R2 = c(8.9, 7.8, 6.7, 5.6, 4.5, 3.4))
    ba_tbl <- agreement_run(
        d_ba, vars = c("R1", "R2"),
        blandAltmanPlot = TRUE, proportionalBias = TRUE
    )$results$blandAltmanGroup$blandAltmanStats
    expect_true(is.na(ba_tbl$asDF$propBiasP[1]))
    expect_false(grepl("subscript out of bounds", paste(agreement_notes(ba_tbl), collapse = " "), fixed = TRUE))
    expect_match(agreement_notes(ba_tbl)[["prop_bias_failed"]], "paired averages are constant", fixed = TRUE)

    # 3. Pairwise kappa with nominal referenceRater and wght = "equal" downgrades cleanly
    d_pw <- data.frame(
        R1 = factor(rep(c("G1", "G2", "G3"), 10), levels = c("G1", "G2", "G3"), ordered = TRUE),
        R2 = factor(rep(c("G1", "G2", "G3"), 10), levels = c("G1", "G2", "G3"), ordered = TRUE),
        Ref = factor(rep(c("G1", "G3", "G2"), 10), levels = c("G1", "G2", "G3"), ordered = FALSE)
    )
    pw_tbl <- agreement_run(
        d_pw, vars = c("R1", "R2"), pairwiseKappa = TRUE, referenceRater = "Ref", wght = "equal"
    )$results$pairwiseKappaTable
    expect_true("weight_override" %in% names(agreement_notes(pw_tbl)))
    expect_equal(pw_tbl$rowCount, 2L)

    # 4. Agreement sample size Cochran check pools binary 3+-rater cells (Altaye, Donner & Klar 2001)
    # 2 categories, 6 raters, k0 = 0.4, k1 = 0.6: N = 51; unpooled has 2/7 cells < 5 (min 2.87 -> sparse),
    # whereas pooled 3 cells (all 0, any split, all 1) have min 10.68 (0/3 < 5 -> not sparse).
    # At k1 = 0.7 (N = 23), pooled cells are genuinely sparse and quote 3 cells (not 7).
    skip_if_not_installed("kappaSize")
    d_ss <- data.frame(R1 = factor(c("A", "B", "A", "B")), R2 = factor(c("A", "B", "B", "A")))
    ss_tbl <- agreement_run(
        d_ss, vars = c("R1", "R2"),
        agreementSampleSize = TRUE, ssMetric = "fleiss",
        ssNCategories = 2, ssNRaters = 6, ssKappaNull = 0.4, ssKappaAlt = 0.6
    )$results$pairedAgreementGroup$agreementSampleSizeTable
    expect_false("sparse" %in% names(agreement_notes(ss_tbl)))
    ss_tbl_sp <- agreement_run(
        d_ss, vars = c("R1", "R2"),
        agreementSampleSize = TRUE, ssMetric = "fleiss",
        ssNCategories = 2, ssNRaters = 6, ssKappaNull = 0.4, ssKappaAlt = 0.7
    )$results$pairedAgreementGroup$agreementSampleSizeTable
    expect_match(agreement_notes(ss_tbl_sp)[["sparse"]], "2 of 3 cells are below 5", fixed = TRUE)

    # 5. Pathologist grading latent model with < 3 institutions drops cluster_var and updates rho label
    skip_if_not_installed("ordinal")
    withr::local_seed(43)
    I <- 80; J <- 4; labs <- paste0("G", 1:4)
    u <- stats::rnorm(I, 0, sqrt(1.5))
    d_lat <- as.data.frame(lapply(seq_len(J), function(j)
        factor(as.character(cut(u + stats::rnorm(I), c(-Inf, -1, 0, 1, Inf), labels = labs)),
               levels = labs, ordered = TRUE)))
    names(d_lat) <- paste0("P", seq_len(J))
    d_lat$inst <- factor(rep(c("HospA", "HospB"), each = I / 2))
    r_lat <- agreement_run(
        d_lat, vars = paste0("P", seq_len(J)),
        latentModel = TRUE, clusterVariable = "inst"
    )$results$gradingGroup$latentModelTable
    expect_false("cluster_var" %in% r_lat$rowKeys)
    lat_df <- r_lat$asDF
    rownames(lat_df) <- gsub('"', "", rownames(lat_df), fixed = TRUE)
    expect_identical(lat_df["rho", "quantity"], "Latent ICC(2,1)")
    expect_true("cluster" %in% names(agreement_notes(r_lat)))
})

test_that("S4: about panel uses div cards, iota note updated, 1-rater pooling singular, and Images declare requiresData: false", {
    # 1. .createAboutPanel has no <table> and updated Fleiss description
    ns <- asNamespace(.rel117_pkg())
    a <- ns$agreementClass$new(options = ns$agreementOptions$new(), data = data.frame())
    a$init()
    about <- a$.__enclos_env__$private$.createAboutPanel()
    expect_false(grepl("<table|<tr|<td", about))
    expect_match(about, "Common (pooled) marginal probabilities across raters; handles incomplete ratings.", fixed = TRUE)
    expect_false(grepl("Fixed marginal probabilities", about, fixed = TRUE))

    # 2. .calculateIota 2-rater scope note does not claim Exact kappa stops the analysis
    d2 <- data.frame(
        R1 = factor(rep(c("A", "B"), 10)),
        R2 = factor(rep(c("A", "B", "B", "A"), 5))
    )
    iota_tbl <- agreement_run(d2, vars = c("R1", "R2"), iota = TRUE)$results$maxwellREGroup$iotaTable
    expect_false(grepl("will stop the analysis", agreement_notes(iota_tbl)[["scope"]], fixed = TRUE))

    # 3. 1-rater inter/intra-rater pooling note uses singular "1 rater"
    d_ii <- data.frame(
        R1_T1 = factor(rep(c("A", "B"), 10)),
        R1_T2 = factor(rep(c("A", "B", "A", "A"), 5))
    )
    ii_tbl <- agreement_run(
        d_ii, vars = c("R1_T1", "R1_T2"),
        interIntraRater = TRUE, interIntraSeparator = "_"
    )$results$maxwellREGroup$interIntraRaterInterTable
    pool_note <- agreement_notes(ii_tbl)[["pooling"]]
    expect_match(pool_note, "2 reads made by 1 rater, not 2 raters", fixed = TRUE)
    expect_false(grepl("1 raters", pool_note, fixed = TRUE))

    # 4. Every Image item in jamovi/agreement.r.yaml explicitly declares requiresData: false
    root <- .rel117_root()
    if (nzchar(root)) {
        ry <- yaml::read_yaml(file.path(root, "jamovi", "agreement.r.yaml"))
        images <- list()
        walk <- function(node) {
            if (is.list(node)) {
                if (identical(node$type, "Image")) images[[length(images) + 1L]] <<- node
                for (el in node) walk(el)
            }
        }
        walk(ry$items)
        expect_true(length(images) >= 9L)
        for (img in images) {
            expect_identical(img$requiresData, FALSE, info = img$name)
        }
    }
})
