# Pre-release 1.1.8 regression tests for decision, decisioncalculator and decisioncompare
# (review group D, findings D-1 to D-7). Portable between ClinicoPath and meddecide.
# Oracles are closed forms computed here, never read from the module.

.r118diagnostic_pkg <- function() {
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) read.dcf(description, fields = "Package")[[1L]]
               else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(trimws(package))) {
        stop("Cannot determine package under test", call. = FALSE)
    }
    package
}

.r118diagnostic_ns <- function() asNamespace(.r118diagnostic_pkg())

.r118diagnostic_text <- function(x) {
    txt <- gsub("<[^>]+>", " ", paste(x, collapse = " "))
    for (e in list(c("&#x2F;", "/"), c("&#x27;", "'"), c("&quot;", "\""),
                   c("&lt;", "<"), c("&gt;", ">"), c("&amp;", "&"))) {
        txt <- gsub(e[1], e[2], txt, fixed = TRUE)
    }
    trimws(gsub("[[:space:]]+", " ", txt))
}

# Visible cells that jamovi would render as "NaN": a double NA (jmvcore sends it as a number).
.r118diagnostic_nan <- function(table) {
    out <- character(0)
    for (col in table$columns) {
        if (!isTRUE(col$visible)) next
        for (i in seq_len(table$rowCount)) {
            v <- table$getCell(rowNo = i, col$name)$value
            if (is.double(v) && length(v) == 1L && is.na(v)) out <- c(out, paste(i, col$name))
        }
    }
    out
}

.r118diagnostic_row <- function(df, key) {
    df[gsub('^"|"$', "", rownames(df)) == key, , drop = FALSE]
}

.r118diagnostic_2x2 <- function(TP, FN, FP, TN) {
    data.frame(gold = factor(rep(c("P", "P", "N", "N"), c(TP, FN, FP, TN))),
               test = factor(rep(c("P", "N", "P", "N"), c(TP, FN, FP, TN))))
}

.r118diagnostic_dec <- function(d, ...) {
    suppressWarnings(.r118diagnostic_ns()$decision(data = d, gold = "gold", goldPositive = "P",
        goldNegative = "N", newtest = "test", testPositive = "P", testNegative = "N", ...))
}

.r118diagnostic_dc <- function(d, ...) {
    ns <- .r118diagnostic_ns()
    args <- utils::modifyList(
        list(gold = "g", goldPositive = "D", goldNegative = "H",
             test1 = "a", test1Positive = "pos", test1Negative = "neg",
             test2 = "b", test2Positive = "pos", test2Negative = "neg",
             test3 = NULL, test3Positive = NULL, test3Negative = NULL, stratify = NULL),
        list(...), keep.null = TRUE)
    a <- ns$decisioncompareClass$new(options = do.call(ns$decisioncompareOptions$new, args), data = d)
    a$init()
    a$run()
    a
}

# 60 cases, 25 diseased. Test a: TP 20, FP 0. Test b: never positive. Stratum "S0" holds only
# non-diseased cases.
.r118diagnostic_cmp_data <- function() {
    dis <- rep(c(1, 0), c(25, 35))
    data.frame(
        g = factor(ifelse(dis == 1, "D", "H")),
        a = factor(c(rep("pos", 20), rep("neg", 5), rep("neg", 35))),
        b = factor(rep("neg", 60), levels = c("neg", "pos")),
        s = factor(c(rep("S1", 25), rep("S0", 15), rep("S1", 20))))
}

test_that("D-1 decision: an undefined or unbounded NNDx cell is blank, not NaN", {
    # TP 3, FN 2, FP 1, TN 4: Youden 0.4, Agresti-Caffo interval crosses 0, so the NNDx
    # interval has no upper bound. TP 1, FN 10, FP 10, TN 1: Youden < 0, NNDx undefined.
    r <- .r118diagnostic_dec(.r118diagnostic_2x2(3, 2, 1, 4), ci = TRUE)
    expect_equal(.r118diagnostic_nan(r$epirTable_number), character(0))
    nndx <- .r118diagnostic_row(r$epirTable_number$asDF, "nndx")
    expect_equal(nndx$est, 1 / (3 / 5 - 1 / 5))
    expect_true(is.na(nndx$upper))
    r2 <- .r118diagnostic_dec(.r118diagnostic_2x2(1, 10, 10, 1), ci = TRUE)
    expect_equal(.r118diagnostic_nan(r2$epirTable_number), character(0))
})

test_that("D-2 decisioncompare: OPA criterion column is blank and hidden unless requested", {
    a <- .r118diagnostic_dc(.r118diagnostic_cmp_data(), opa = TRUE)
    expect_equal(.r118diagnostic_nan(a$results$opaTable), character(0))
    yaml_path <- c(testthat::test_path("..", "..", "jamovi", "decisioncompare.r.yaml"))
    skip_if_not(file.exists(yaml_path), "source tree not available")
    y <- yaml::read_yaml(yaml_path)
    opa <- Filter(function(x) identical(x$name, "opaTable"), y$items)[[1]]
    col <- Filter(function(x) identical(x$name, "niMargin"), opa$columns)[[1]]
    expect_identical(col$visible, "(useOpaCriterion)")
})

test_that("D-3 decisioncompare: 0/0 rates are blank with a note, not NaN", {
    a <- .r118diagnostic_dc(.r118diagnostic_cmp_data(), stratify = "s")
    expect_equal(.r118diagnostic_nan(a$results$comparisonTable), character(0))
    expect_equal(.r118diagnostic_nan(a$results$stratifiedTable), character(0))
    st <- a$results$stratifiedTable$asDF
    s0 <- st[st$stratum == "S0", ]
    expect_true(all(is.na(s0$Sens)))            # no diseased case in S0
    expect_equal(s0$Spec, c(1, 1))              # 15/15 negative for both tests
    expect_false(is.null(a$results$stratifiedTable$notes$not_estimable))
    # Comparison table: test b is never positive, so its PPV is 0/0; its NPV is 35/60.
    ct <- a$results$comparisonTable$asDF
    expect_true(is.na(.r118diagnostic_row(ct, "test_2")$PPV))
    expect_equal(.r118diagnostic_row(ct, "test_2")$NPV, 35 / 60)
})

test_that("D-4 decisioncompare: epiR's NaN predictive value is blanked, not shown beside 0-1", {
    a <- .r118diagnostic_dc(.r118diagnostic_cmp_data(), ci = TRUE)
    t2 <- a$results$epirTable2
    expect_equal(.r118diagnostic_nan(t2), character(0))
    pv <- .r118diagnostic_row(t2$asDF, "pv.pos")
    expect_true(is.na(pv$est) && is.na(pv$lower) && is.na(pv$upper))
    expect_false(is.null(t2$notes$not_estimable))
    # Test a is still filled: sensitivity 20/25 with its Clopper-Pearson interval.
    se <- .r118diagnostic_row(a$results$epirTable1$asDF, "se")
    expect_equal(se$est, 0.8)
    expect_equal(c(se$lower, se$upper), as.numeric(stats::binom.test(20, 25)$conf.int))
})

test_that("D-5 decision: Fagan nomogram discloses the corrected LR and prints 62.5%", {
    # TP 20, FN 5, FP 0, TN 15: LR+ from the 0.5-corrected table = (20.5/26)/(0.5/16) = 25.23;
    # at prevalence 25/40 = 62.5% that gives Post(+) 97.7%, while the table PPV is 20/20 = 100%.
    ns <- .r118diagnostic_ns()
    opts <- ns$decisionOptions$new(gold = "gold", goldPositive = "P", goldNegative = "N",
        newtest = "test", testPositive = "P", testNegative = "N", fagan = TRUE)
    analysis <- ns$decisionClass$new(options = opts, data = .r118diagnostic_2x2(20, 5, 0, 15))
    analysis$init()
    suppressWarnings(analysis$run())
    r <- analysis$results
    expect_equal(r$ratioTable$asDF$PPV, 1)
    expect_match(.r118diagnostic_text(.native_notice_text(r)),
                 "post-test probabilities therefore need not equal the predictive values", fixed = TRUE)
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    analysis$.__enclos_env__$private$.plot1(r$plot1, ggtheme = ggplot2::theme_grey())
    subtitle <- ggplot2::last_plot()$labels$subtitle
    expect_match(subtitle, "62.5%", fixed = TRUE)
    lrp <- (20.5 / 26) / (0.5 / 16)
    o <- 0.625 / 0.375 * lrp
    expect_match(subtitle, sprintf("%.1f%%", 100 * o / (1 + o)), fixed = TRUE)
})

test_that("D-6 decisioncalculator: with a supplied prior, a note names which metrics use it", {
    r <- suppressWarnings(.r118diagnostic_ns()$decisioncalculator(TP = 90, FP = 30, FN = 20, TN = 80,
                                                                   pp = TRUE, pprob = 0.01))
    se <- 90 / 110; sp <- 80 / 110
    ppv <- se * 0.01 / (se * 0.01 + (1 - sp) * 0.99)
    am <- r$advancedMetricsTable$asDF
    expect_equal(am$f1Score, 2 * se * ppv / (se + ppv))
    expect_equal(am$mcc, (90 * 80 - 30 * 20) / sqrt(120 * 110 * 110 * 100))
    note <- r$advancedMetricsTable$notes$prior$note
    expect_false(is.null(note))
    expect_match(note, "F1 score uses the positive predictive value at the population prevalence", fixed = TRUE)
    r0 <- suppressWarnings(.r118diagnostic_ns()$decisioncalculator(TP = 90, FP = 30, FN = 20, TN = 80))
    expect_null(r0$advancedMetricsTable$notes$prior)
})

test_that("D-7 decisioncompare: a supplied prior and 95% CIs run together, as in decision", {
    a <- .r118diagnostic_dc(.r118diagnostic_cmp_data(), pp = TRUE, pprob = 0.05, ci = TRUE)
    ct <- a$results$comparisonTable$asDF
    se <- 20 / 25; sp <- 1
    row1 <- .r118diagnostic_row(ct, "test_1")
    expect_equal(row1$PPV, se * 0.05 / (se * 0.05 + (1 - sp) * 0.95))
    expect_equal(row1$NPV, sp * 0.95 / (sp * 0.95 + (1 - se) * 0.05))
    e1 <- a$results$epirTable1
    # The CI table keeps the sample-prevalence estimate with its own interval.
    pvn <- .r118diagnostic_row(e1$asDF, "pv.neg")
    expect_equal(pvn$est, 35 / 40)
    expect_equal(c(pvn$lower, pvn$upper),
                 as.numeric(stats::binom.test(35, 40)$conf.int))
    note <- e1$notes$pv_prevalence$note
    expect_false(is.null(note))
    expect_match(note, "41.7%", fixed = TRUE)   # 25/60 observed
    expect_match(note, "5.0%", fixed = TRUE)
})

test_that("decisioncompare CI notes preserve rare and near-certain population prevalence", {
    for (scenario in list(c(0.0004, "0.040%"), c(0.9996, "99.960%"))) {
        a <- .r118diagnostic_dc(.r118diagnostic_cmp_data(),
                                pp = TRUE, pprob = as.numeric(scenario[1]), ci = TRUE)
        note <- a$results$comparisonTable$notes$sample_accuracy$note
        expect_match(note, scenario[2], fixed = TRUE)
        for (table in list(a$results$epirTable1, a$results$epirTable2)) {
            expect_match(table$notes$pv_prevalence$note, scenario[2], fixed = TRUE)
        }
    }
})
