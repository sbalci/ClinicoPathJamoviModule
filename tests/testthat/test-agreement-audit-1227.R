# Audit 2026-12-27. Exercise the same namespace in the umbrella and shipped module.
audit1227_get <- function(name) {
    desc <- testthat::test_path("..", "..", "DESCRIPTION")
    pkg <- if (file.exists(desc)) read.dcf(desc, fields = "Package")[[1L]]
           else testthat::testing_package()
    if (length(pkg) != 1L || is.na(pkg) || !nzchar(pkg)) stop("Missing test package")
    get(name, envir = asNamespace(pkg), inherits = FALSE)
}

test_that("A1-A3 teaching examples separate calibration, linear association and agreement", {
    res <- audit1227_get("agreement")(showLinCCCGuide = TRUE, showMeanPearsonGuide = TRUE)
    lin <- agreement_item(res, "linCCCExplanation")$content
    pearson <- agreement_item(res, "meanPearsonExplanation")$content
    expect_false(grepl("Apply [+]4%|accuracy loss|HER2 gene copy|not clinically significant", lin))
    expect_match(lin, "independent data")
    expect_match(lin, "HER2/CEP17 ratio")
    x <- matrix(c(10,20,30,11,19,31), ncol = 2)
    # ICC(A,1) from the balanced two-way ANOVA mean squares.
    ms_row <- 2 * var(rowMeans(x))
    ms_col <- 3 * var(colMeans(x))
    ms_err <- sum((sweep(sweep(x, 1, rowMeans(x)), 2, colMeans(x)) + mean(x))^2) / 2
    icc <- (ms_row - ms_err) / (ms_row + ms_err + 2 * (ms_col - ms_err) / 3)
    expect_match(pearson, sprintf("ICC(A,1) = %.4f", icc), fixed = TRUE)
    expect_match(pearson, "Spearman.*rank")
    expect_false(grepl("rank nuclear sizes identically|identify high vs. low", pearson))
})

test_that("A4 setup progress and very large agreement designs are reportable", {
    a <- agreement_run(data.frame(A = 1:10), vars = "A")
    expect_match(a$results$welcome$content, "1/2")
    ss <- audit1227_get("agreement")
    r <- ss(agreementSampleSize = TRUE, ssNCategories = 2L,
            ssKappaNull = .50, ssKappaAlt = .50001)
    expect_match(r$welcome$content, "0/2")
    tbl <- r$pairedAgreementGroup$agreementSampleSizeTable
    n <- tbl$asDF$value[2L]
    expect_gt(n, .Machine$integer.max)
    expect_equal(tail(tbl$asDF$value, 1), 2 * n)
    expect_identical(agreement_subanalysis_notice(tbl), "")
    multi <- ss(agreementSampleSize = TRUE, ssMetric = "fleiss",
                ssNCategories = 3L, ssNRaters = 3L)
    note <- agreement_notes(multi$pairedAgreementGroup$agreementSampleSizeTable)
    expect_match(unname(note["power_shortfall"]), "only binary")
})

test_that("K1 a planning target does not give an assurance probability", {
    fn <- audit1227_get("kappaSizeCI")
    up <- fn(props = "0.5", kappaL = .1, kappaU = .61)
    expect_match(up$methodology$content, "upper target")
    expect_match(fn()$methodology$content, "lower target")
    for (r in list(up, fn(), fn(citype = "one_sided"))) {
        expect_false(grepl("Roughly half", r$methodology$content))
        expect_match(r$methodology$content, "probability")
    }
})

test_that("K1 sparse counts follow the governing restricted fit", {
    opt <- audit1227_get("kappaSizeCIOptions")$new(raters = "6")
    pr <- audit1227_get("kappaSizeCIClass")$new(options = opt, data = data.frame())$.__enclos_env__$private
    pars <- pr$.prepareParameters()
    n <- pr$.minimumN(pars)
    # Independently fit the pooled binomial mixture directly in prevalence space.
    cells <- function(p, k) {
        all_yes <- (1 - k) * p^6 + k * p
        all_no <- (1 - k) * (1 - p)^6 + k * (1 - p)
        c(all_yes, all_no, 1 - all_yes - all_no)
    }
    q <- cells(.2, .6)
    expected <- vapply(c(.4, .8), function(k) {
        p <- optimize(function(x) -sum(q * log(cells(x, k))), c(0, 1), tol = 1e-10)$minimum
        min(n * cells(p, k))
    }, numeric(1))
    expect_equal(pr$.sparseVerdict(pars, n)$min, min(expected), tolerance = 1e-6)
})

test_that("F1 and F2 fixed-N statements are conditional and use normalized proportions", {
    fn <- audit1227_get("kappaSizeFixedN")
    small <- fn(props = "0.5", n = 30L, kappa0 = .2, showExplanations = TRUE)
    expect_match(.kappa_warnings(small), "expected lower bound is at or below zero")
    expect_false(grepl("cannot demonstrate|cannot rule out|relax the significance",
                       paste(.kappa_warnings(small), small$text2$content)))
    mid <- .kappa_warnings(fn(n = 82L))
    expect_match(mid, "descriptive")
    expect_false(grepl("cannot support a reliability claim|The study excludes", mid))
    norm <- fn(props = "0.20, 0.8005", showExplanations = TRUE)
    expect_match(norm$text2$content, "0.19990005")
    expect_match(norm$text2$content, "0.80009995")
})

test_that("P1 simulated candidate reports stopping reason and any target shortfall", {
    # Script only the simulated proportions to cover both rare exits deterministically.
    run <- function(achieved) {
        klass <- R6::R6Class("testKappaSearch", inherit = audit1227_get("kappaSizePowerClass"),
            private = list(.simPowerBinary = function(raters, p, kappa0, kappa1, alpha, N, R)
                if (N == 316) .59 else achieved))
        opt <- audit1227_get("kappaSizePowerOptions")$new(raters = "6", props = "0.05")
        a <- klass$new(options = opt, data = data.frame())
        a$run()
        a$results
    }
    band <- run(.7975)
    cap <- run(.61)
    expect_match(.kappa_warnings(band), "within tolerance")
    expect_match(.kappa_warnings(cap), "five steps")
    for (r in list(band, cap)) {
        expect_match(.kappa_warnings(r), "below the target")
        expect_match(r$methodology$content, "candidate")
        expect_match(gsub("\\s+", " ", r$text2$content), "below the target")
    }
    expect_match(.kappa_warnings(band), "0.7975", fixed = TRUE)
})
