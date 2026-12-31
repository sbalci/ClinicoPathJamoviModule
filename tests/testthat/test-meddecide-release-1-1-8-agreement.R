# Pre-release 1.1.8 regression tests for agreement (re-review 2026-11-30, findings A-1 to A-9).
# Portable between ClinicoPath and meddecide. Oracles are independent packages or closed forms.

.r118agreement_pkg <- function() {
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) read.dcf(description, fields = "Package")[[1L]]
               else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(trimws(package))) {
        stop("Cannot determine package under test", call. = FALSE)
    }
    package
}

.r118agreement_run <- function(data, ...) {
    ns <- asNamespace(.r118agreement_pkg())
    options <- get("agreementOptions", ns, inherits = FALSE)$new(...)
    analysis <- get("agreementClass", ns, inherits = FALSE)$new(options = options, data = data)
    suppressWarnings(suppressMessages(analysis$run()))
    analysis
}

.r118agreement_item <- function(analysis, name) {
    find <- function(g) {
        if (!is.null(g$items[[name]])) return(g$items[[name]])
        for (x in g$items) if (inherits(x, "Group")) { h <- find(x); if (!is.null(h)) return(h) }
        NULL
    }
    find(analysis$results)
}

.r118agreement_notes <- function(table) {
    vapply(table$notes, function(n) n$note, character(1))
}

# Two rater columns reproducing a square count table (rows = rater A, columns = rater B).
.r118agreement_from_table <- function(M, lv) {
    k <- length(lv)
    w <- as.vector(t(M))  # row-major: (1,1), (1,2), ...
    a <- rep(rep(lv, each = k), times = w)
    b <- rep(rep(lv, times = k), times = w)
    data.frame(A = factor(a, levels = lv, ordered = TRUE),
               B = factor(b, levels = lv, ordered = TRUE))
}

test_that("A-1 Stuart-Maxwell and Bhapkar use df = k - 1 (DescTools, irr) and k - components when disconnected", {
    testthat::skip_if_not_installed("DescTools")
    cases <- list(
        list(M = matrix(c(15, 9, 0, 1, 11, 11, 0, 7, 16), 3, byrow = TRUE), lv = c("Low", "Mid", "High")),
        list(M = matrix(c(9, 7, 5, 0, 8, 6, 6, 8, 0, 5, 5, 10, 0, 1, 3, 7), 4, byrow = TRUE),
             lv = c("G1", "G2", "G3", "G4")))
    for (cs in cases) {
        d <- .r118agreement_from_table(cs$M, cs$lv)
        tab <- table(d$A, d$B)
        expect_equal(unname(as.matrix(tab)), cs$M)
        a <- .r118agreement_run(d, vars = c("A", "B"), stuartMaxwell = TRUE, bhapkar = TRUE)
        sm <- .r118agreement_item(a, "stuartMaxwellTable")$asDF
        bh <- .r118agreement_item(a, "bhapkarTable")$asDF
        ds <- DescTools::StuartMaxwellTest(tab)
        ib <- irr::bhapkar(cbind(as.integer(d$A), as.integer(d$B)))
        df_or <- as.numeric(ds$parameter)
        expect_equal(df_or, length(cs$lv) - 1)
        expect_equal(sm$df, df_or)
        expect_equal(sm$chisq, as.numeric(ds$statistic), tolerance = 1e-8)
        expect_equal(sm$p, as.numeric(ds$p.value), tolerance = 1e-8)
        # irr::bhapkar prints Chisq(k - 1); its value is the statistic.
        expect_equal(bh$df, df_or)
        expect_equal(bh$chisq, ib$value, tolerance = 1e-8)
        expect_equal(bh$p, stats::pchisq(ib$value, df_or, lower.tail = FALSE), tolerance = 1e-8)
    }
    # Two blocks of categories never confused with each other: rank(V) = 4 - 2.
    M <- matrix(c(5, 3, 0, 0, 2, 6, 0, 0, 0, 0, 7, 4, 0, 0, 1, 8), 4, byrow = TRUE)
    a <- .r118agreement_run(.r118agreement_from_table(M, paste0("G", 1:4)),
                            vars = c("A", "B"), stuartMaxwell = TRUE)
    sm <- .r118agreement_item(a, "stuartMaxwellTable")$asDF
    expect_equal(sm$df, 2)
    expect_equal(sm$chisq, 2, tolerance = 1e-8)  # 0.2 + 1.8, the two blocks' own tests
})

test_that("A-2 iota uses complete cases when a rating is missing, and equals Conger's kappa there", {
    set.seed(2)
    n <- 60
    truth <- sample(1:3, n, TRUE, prob = c(.3, .5, .2))
    mk <- function() { x <- truth; f <- runif(n) < .3; x[f] <- sample(1:3, sum(f), TRUE); x }
    R <- sapply(1:4, function(i) mk())
    lv <- c("G1", "G2", "G3")
    d <- as.data.frame(lapply(1:4, function(i) factor(lv[R[, i]], levels = lv)))
    names(d) <- paste0("R", 1:4)
    set.seed(3)
    for (i in 1:4) d[sample(n, 5), i] <- NA
    cc <- stats::na.omit(sapply(d, as.character))
    a <- .r118agreement_run(d, vars = names(d), iota = TRUE)
    tbl <- .r118agreement_item(a, "iotaTable")
    out <- tbl$asDF
    expect_equal(out$iota_value, irr::kappam.fleiss(cc, exact = TRUE)$value, tolerance = 1e-8)
    expect_equal(out$subjects, nrow(cc))
    expect_match(.r118agreement_notes(tbl)[["listwise"]], "16 of 60 cases were dropped", fixed = TRUE)
})

test_that("A-3 PABAK names rater bias, not the prevalence paradox, when one rater never calls positive", {
    L <- c("Neg", "Pos")
    x <- c(rep(1, 12), rep(2, 8))
    d <- data.frame(A = factor(L[x], L), B = factor(rep("Neg", 20), L))
    a <- .r118agreement_run(d, vars = c("A", "B"), pabak = TRUE)
    out <- .r118agreement_item(a, "pabakTable")$asDF
    expect_equal(out$biasIndex, 8 / 20)       # |b - c| / n
    expect_equal(out$prevalenceIndex, 12 / 20) # |a - d| / n
    expect_false(grepl("paradox", out$interpretation, ignore.case = TRUE))
    expect_match(out$interpretation, "rater bias", fixed = TRUE)
    expect_match(out$interpretation, "prevalence", fixed = TRUE)
})

test_that("A-4 a kappa exactly on a cut-point takes the higher band despite floating point", {
    # (22/30 - 1/3) / (2/3) = 0.6 exactly; computed it is 0.59999999999999987.
    M <- matrix(c(8, 0, 4, 1, 9, 1, 1, 1, 5), 3, byrow = TRUE)
    d <- .r118agreement_from_table(M, c("Neg", "Low", "High"))
    d$A <- factor(d$A, ordered = FALSE); d$B <- factor(d$B, ordered = FALSE)
    expect_lt(irr::kappa2(d)$value, 0.6)
    a <- .r118agreement_run(d, vars = c("A", "B"), showSummary = TRUE)
    expect_match(.r118agreement_item(a, "summary")$content, "substantial agreement", fixed = TRUE)
    expect_equal(a$.__enclos_env__$private$.kappaBandLabel(irr::kappa2(d)$value), "Substantial")
    expect_equal(a$.__enclos_env__$private$.iccBandLabel(0.75 - 1e-15), "Good")
})

test_that("A-5 the summary describes negative kappa relative to chance in this sample", {
    L <- c("Neg", "Pos")
    x <- c(rep(1, 12), rep(2, 8))
    d <- data.frame(A = factor(L[x], L), B = factor(L[3 - x], L))
    a <- .r118agreement_run(d, vars = c("A", "B"), showSummary = TRUE)
    txt <- .r118agreement_item(a, "summary")$content
    expect_lt(.r118agreement_item(a, "irrtable")$asDF$kappa, 0)
    expect_match(txt, "below the chance estimate in this sample", fixed = TRUE)
    expect_match(txt, "sampling variation", fixed = TRUE)
    expect_false(grepl("little more often than chance", txt, fixed = TRUE))
})

test_that("A-5 zero kappa can coincide with 82 percent raw agreement", {
    # Under independence with 90% in one category, expected agreement is 82%.
    d <- .r118agreement_from_table(matrix(c(81, 9, 9, 1), 2), c("Neg", "Pos"))
    a <- .r118agreement_run(d, vars = c("A", "B"), showSummary = TRUE)
    tab <- .r118agreement_item(a, "irrtable")$asDF
    txt <- .r118agreement_item(a, "summary")$content
    expect_equal(tab$peragree, 0.82)
    expect_equal(tab$kappa, 0, tolerance = 1e-10)
    expect_equal(tab$p, 1, tolerance = 1e-10)
    expect_match(txt, "two-sided test", fixed = TRUE)
    expect_match(txt, "null hypothesis that kappa = 0", fixed = TRUE)
    expect_match(txt, "agreement above or below chance", fixed = TRUE)
    expect_false(grepl("rules out zero agreement|no better than chance|little more often", txt))
})

test_that("A-6 perfect agreement with two raters shows no interval built from the null SE", {
    L <- c("Neg", "Pos")
    x <- c(rep(1, 12), rep(2, 8))
    d <- data.frame(A = factor(L[x], L), B = factor(L[x], L))
    for (ci in c("wald", "fisherz")) {
        a <- .r118agreement_run(d, vars = c("A", "B"), kappaCIMethod = ci)
        tbl <- .r118agreement_item(a, "irrtable")
        out <- tbl$asDF
        expect_equal(out$kappa, 1)
        expect_true(is.na(out$ci_lower) && is.na(out$ci_upper))
        expect_equal(out$p, irr::kappa2(cbind(x, x))$p.value)  # the H0 test stays
        expect_match(.r118agreement_notes(tbl)[["ci_method"]], "No confidence interval", fixed = TRUE)
    }
})

test_that("A-7 the TDI verdict prints the TDI with enough digits to differ from the limit", {
    set.seed(4)
    n <- 40
    t <- rnorm(n, 50, 10)
    d <- data.frame(A = t + rnorm(n, 0, 4), B = t + 3 + rnorm(n, 0, 4))
    oracle <- unname(stats::quantile(abs(d$A - d$B), 0.9))
    expect_gt(oracle, 10)
    a <- .r118agreement_run(d, vars = c("A", "B"), tdi = TRUE, tdiLimit = 10, tdiCoverage = 90)
    out <- .r118agreement_item(a, "tdiTable")$asDF
    expect_equal(out$tdi_estimate, oracle, tolerance = 1e-8)
    expect_match(out$interpretation, "TDI=10.04 exceeds the prespecified limit (10)", fixed = TRUE)
    expect_false(grepl("(0%)", out$interpretation, fixed = TRUE))
})

test_that("A-8 the institution homogeneity conclusion does not blame the raters for case mix", {
    set.seed(8)
    K <- 4; nk <- 20; n <- K * nk
    inst <- rep(paste0("Inst", 1:K), each = nk)
    t <- 50 + rep(rnorm(K, 0, 5), each = nk) + rnorm(n, 0, 8)
    d <- data.frame(A = t + rnorm(n, 0, 3), B = t + 2 + rnorm(n, 0, 3), C = t - 1 + rnorm(n, 0, 3),
                    inst = factor(inst))
    a <- .r118agreement_run(d, vars = c("A", "B", "C"), hierarchicalKappa = TRUE, clusterVariable = "inst")
    out <- .r118agreement_item(a, "homogeneityTestTable")$asDF
    expect_lt(out$p_value, 0.05)
    expect_false(grepl("raters as a group", out$conclusion, fixed = TRUE))
    expect_match(out$conclusion, "case mix or site-level scoring", fixed = TRUE)
})

test_that("A-9 the All-Pairs note says its z and p are a Wald test on the non-null SE", {
    set.seed(2)
    n <- 60
    truth <- sample(1:3, n, TRUE)
    mk <- function() { x <- truth; f <- runif(n) < .3; x[f] <- sample(1:3, sum(f), TRUE); x }
    d <- as.data.frame(lapply(1:3, function(i) factor(c("G1", "G2", "G3")[mk()])))
    names(d) <- c("R1", "R2", "R3")
    a <- .r118agreement_run(d, vars = names(d), allPairsKappa = TRUE)
    tbl <- .r118agreement_item(a, "allPairsKappaTable")
    out <- tbl$asDF
    expect_equal(out$z, out$kappa / out$se, tolerance = 1e-8)
    expect_match(.r118agreement_notes(tbl)[["summary"]], "Wald test of H0: kappa = 0", fixed = TRUE)
})

test_that("A-6 no visible cell of the headline or All-Pairs table is a double NA (shown as NaN)", {
    # Perfect agreement with a rare category: vcd has no non-null SE, so there is no interval.
    L <- c("Neg", "Pos")
    x <- c(1, rep(2, 19))
    double_na_cells <- function(tbl) {
        bad <- character(0)
        for (key in tbl$rowKeys) for (col in tbl$columns) {
            if (!isTRUE(col$visible)) next
            v <- tbl$getCell(rowKey = key, col$name)$value
            if (is.double(v) && length(v) == 1L && is.na(v)) bad <- c(bad, paste(key, col$name))
        }
        bad
    }
    d2 <- data.frame(A = factor(L[x], L), B = factor(L[x], L))
    head_tbl <- .r118agreement_item(.r118agreement_run(d2, vars = c("A", "B")), "irrtable")
    expect_equal(head_tbl$asDF$kappa, 1)
    expect_true(is.na(head_tbl$asDF$ci_lower))
    expect_match(.r118agreement_notes(head_tbl)[["ci_method"]], "No confidence interval is shown", fixed = TRUE)
    expect_identical(double_na_cells(head_tbl), character(0))

    d3 <- data.frame(A = factor(L[x], L), B = factor(L[x], L), C = factor(L[x], L))
    ap <- .r118agreement_item(.r118agreement_run(d3, vars = c("A", "B", "C"), allPairsKappa = TRUE),
                              "allPairsKappaTable")
    expect_equal(nrow(ap$asDF), 3)
    expect_true(all(ap$asDF$kappa == 1))
    expect_identical(double_na_cells(ap), character(0))
})

test_that("no number cell anywhere in the results is left as a double NA (jamovi shows NaN)", {
    set.seed(11)
    n <- 160
    lat <- rnorm(n)
    grade <- function() factor(cut(lat + rnorm(n, 0, 0.5), c(-Inf, -0.3, 0.5, 1.3, Inf),
                                   labels = c("G1", "G2", "G3", "G4")), ordered = TRUE)
    d <- data.frame(R1 = grade(), R2 = grade(), R3 = grade(), R4 = grade())
    double_na <- function(item) {
        if (inherits(item, "Table")) {
            hits <- character()
            for (col in item$columns) for (i in seq_len(item$rowCount)) {
                v <- item$getCell(rowNo = i, col$name)$value
                if (is.double(v) && length(v) == 1L && is.na(v))
                    hits <- c(hits, paste0(item$name, ":", col$name, "[", i, "]"))
            }
            return(hits)
        }
        if (inherits(item, "Group") || inherits(item, "Array"))
            return(unlist(lapply(item$items, double_na)))
        character()
    }
    # Each run below left NA_real_ cells in 1.1.7 (sweep of 2026-11-30): weights requested
    # for 4 raters (refused, headline kappa NA), the latent grading model's unavailable SEs,
    # and rater-cluster similarities of singleton clusters.
    a <- .r118agreement_run(d, vars = c("R1", "R2", "R3", "R4"), wght = "equal")
    expect_length(double_na(a$results), 0)
    a <- .r118agreement_run(d, vars = c("R1", "R2", "R3", "R4"), latentModel = TRUE,
                            raterClustering = TRUE)
    expect_length(double_na(a$results), 0)
})
