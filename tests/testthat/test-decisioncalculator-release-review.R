# Regression tests from the `decisioncalculator` release review.
#
# Each case corresponds to a defect confirmed in the shipped code. Statistics are checked
# against epiR::epi.tests or derived by hand, never against the module's own arithmetic.

skip_if_not_installed("epiR")

# TP = 90, FP = 30, FN = 20, TN = 80 -- deliberately asymmetric so a transposed 2x2 shows.
TP0 <- 90; TN0 <- 80; FP0 <- 30; FN0 <- 20

epir_ref <- function(TP, FP, FN, TN) {
    e <- as.data.frame(epiR::epi.tests(
        as.table(matrix(c(TP, FP, FN, TN), nrow = 2, byrow = TRUE)))$detail)
    function(stat) e$est[e$statistic == stat]
}

notices_of <- function(res)
    gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", paste(.native_notice_prefixed(res), collapse = " ")))


test_that("point estimates match epiR::epi.tests and the 2x2 is not transposed", {
    g <- epir_ref(TP0, FP0, FN0, TN0)
    r <- decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0)$ratioTable$asDF

    expect_equal(r$Sens[1],   g("se"),      tolerance = 1e-10)
    expect_equal(r$Spec[1],   g("sp"),      tolerance = 1e-10)
    expect_equal(r$PPV[1],    g("pv.pos"),  tolerance = 1e-10)
    expect_equal(r$NPV[1],    g("pv.neg"),  tolerance = 1e-10)
    expect_equal(r$LRP[1],    g("lr.pos"),  tolerance = 1e-8)
    expect_equal(r$LRN[1],    g("lr.neg"),  tolerance = 1e-8)
    # sensitivity is TP/(TP+FN), not TP/(TP+FP) -- these differ on this table
    expect_equal(r$Sens[1], TP0 / (TP0 + FN0), tolerance = 1e-12)
    expect_false(isTRUE(all.equal(r$Sens[1], TP0 / (TP0 + FP0))))
})


test_that("a supplied prior moves PPV and NPV, and the table says which prevalence is used", {
    # This is the CRITICAL the sibling `decision` had: the Prevalence cell was overwritten
    # with the prior while PPV/NPV stayed at the study-prevalence values.
    g <- epir_ref(TP0, FP0, FN0, TN0)
    se <- g("se"); sp <- g("sp"); p <- 0.05

    r <- decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0,
                            pp = TRUE, pprob = p)$ratioTable$asDF

    expect_equal(r$PrevalenceD[1], p, tolerance = 1e-12)
    expect_equal(r$PPV[1], p * se / (p * se + (1 - p) * (1 - sp)), tolerance = 1e-10)
    expect_equal(r$NPV[1], (1 - p) * sp / ((1 - p) * sp + p * (1 - se)), tolerance = 1e-10)
    # sensitivity and specificity are properties of the test, not the population
    expect_equal(r$Sens[1], se, tolerance = 1e-12)
    expect_equal(r$Spec[1], sp, tolerance = 1e-12)

    # ...and without a prior it reports the study prevalence with the raw 2x2 values
    r0 <- decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0)$ratioTable$asDF
    expect_equal(r0$PrevalenceD[1], (TP0 + FN0) / (TP0 + TN0 + FP0 + FN0), tolerance = 1e-12)
    expect_equal(r0$PPV[1], TP0 / (TP0 + FP0), tolerance = 1e-12)
})


test_that("confidence intervals match epiR on every bound", {
    ci <- decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0,
                             ci = TRUE)$epirTable_ratio$asDF
    e <- as.data.frame(epiR::epi.tests(
        as.table(matrix(c(TP0, FP0, FN0, TN0), nrow = 2, byrow = TRUE)))$detail)

    pick <- function(label) ci[ci$statsnames == label, ][1, ]
    for (pair in list(c("Test sensitivity", "se"), c("Test specificity", "sp"),
                      c("Positive predictive value", "pv.pos"),
                      c("Negative predictive value", "pv.neg"))) {
        got <- pick(pair[1]); ref <- e[e$statistic == pair[2], ]
        expect_equal(got$est,   ref$est,   tolerance = 1e-10, info = pair[1])
        expect_equal(got$lower, ref$lower, tolerance = 1e-10, info = pair[1])
        expect_equal(got$upper, ref$upper, tolerance = 1e-10, info = pair[1])
    }
    # statistics with no interval are not rows of the interval table (DC-IR-02: their NA limits
    # reached jamovi as "NaN"); advancedMetricsTable carries balanced accuracy and F1
    expect_false(any(grepl("Balanced accuracy|F1 score", ci$statsnames)))
})


test_that("tables do not accumulate rows across re-runs", {
    # jmvcore's addRow() with an existing rowKey DUPLICATES rather than replacing (verified
    # on a bare Table: rowCount 2 -> 4 -> 6 over three passes, after which $asDF fails with
    # "duplicate 'row.names' are not allowed"). jamovi re-runs .run() on the SAME object on
    # every option change, so any table rebuilt with addRow() must call deleteRows() first.
    tbl <- jmvcore::Table$new(options = jmvcore::Options$new(), name = "t", title = "t",
                              columns = list(list(`name` = "a", `type` = "number")))
    for (i in 1:2) tbl$addRow(rowKey = i, values = list(a = i))
    expect_equal(tbl$rowCount, 2L)
    for (i in 1:2) tbl$addRow(rowKey = i, values = list(a = i))
    expect_equal(tbl$rowCount, 4L, label = "addRow duplicates on a repeated key")

    # library-audit 2026-09-16 meddecide [LOW]: the CI tables are no longer rebuilt on each run.
    # Their statistic set is fixed, so .init() scaffolds the rows and .run() fills them with
    # setRow() - which cannot accumulate. Clearing them here would delete that scaffold, so the
    # expectation is now the opposite of the one this test carried before.
    src <- readLines(testthat::test_path("..", "..", "R", "decisioncalculator.b.R"))
    for (nm in c("epirTable_ratio", "epirTable_number")) {
        expect_false(any(grepl(paste0(nm, "\\$deleteRows\\(\\)"), src)),
                     info = paste(nm, "is scaffolded in .init() and must not be cleared"))
        expect_true(any(grepl(paste0("self\\$results\\$", nm, "\\$addRow\\(rowKey = key"), src)),
                    info = paste(nm, "rows are seeded in .init()"))
    }
    expect_true(any(grepl("table\\$setRow\\(rowKey = stats\\[i\\]", src)),
                info = "the epiR values are written by statistic key")
    expect_equal(sum(grepl("multipleCutoffTable\\$addRow\\(", src)), 3L)
    # rows are only ever ADDED in .init(); .run() may fill them from several paths
    expect_gte(sum(grepl("multipleCutoffTable\\$setRow\\(", src)), 3L)
})


test_that("the option-only Fagan plot does not require dataset rows", {
    spec <- yaml::read_yaml(testthat::test_path("..", "..", "jamovi",
                                                "decisioncalculator.r.yaml"))
    item_names <- vapply(spec$items, function(item) item$name, character(1))
    plot <- spec$items[[which(item_names == "plot1")]]

    expect_identical(plot$type, "Image")
    expect_identical(plot$requiresData, FALSE)
})


test_that("the Fagan nomogram renders on a zero cell", {
    # nomogrammer rejects a sensitivity or specificity of exactly 0 or 1, which any zero
    # cell produces, so the plot silently failed for precisely the sparse tables that most
    # need one. The LRs it receives are Haldane-Anscombe corrected, so the proportions now
    # come from the same corrected table.
    pdf(NULL); on.exit(dev.off(), add = TRUE)

    render_with <- function(...) {
        args <- utils::modifyList(
            list(TP = TP0, TN = TN0, FP = FP0, FN = FN0, fagan = TRUE), list(...))
        r <- do.call(decisioncalculator, args)
        o <- do.call(ClinicoPath:::decisioncalculatorOptions$new, args)
        a <- ClinicoPath:::decisioncalculatorClass$new(options = o)
        a$results$plot1$setState(r$plot1$state)
        suppressWarnings(
            a$.__enclos_env__$private$.plot1(a$results$plot1,
                                             ggtheme = ggplot2::theme_minimal()))
    }

    expect_true(isTRUE(render_with()))               # normal
    expect_true(isTRUE(render_with(FP = 0)))         # specificity == 1
    # FN = 0 makes LR- exactly 0 since 2026-10-21 (XA-01), which a log-odds nomogram cannot
    # place: it now declines with a reason instead of drawing a corrected LR-.
    expect_false(isTRUE(render_with(FN = 0)))
    expect_match(notices_of(decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = 0, fagan = TRUE)),
                 "negative likelihood ratio is exactly 0")
    expect_true(isTRUE(render_with(pp = TRUE, pprob = 0.05)))

    # a test whose positive result argues AGAINST disease cannot be drawn on a nomogram;
    # it must decline with an explanation rather than crash
    expect_false(isTRUE(render_with(TP = 0)))
    expect_match(notices_of(decisioncalculator(TP = 0, TN = TN0, FP = FP0, FN = FN0,
                                               fagan = TRUE)),
                 "Fagan nomogram not drawn")
})


test_that("the cut-off comparison names the best alternative, not the first", {
    # The verdict was an if/else-if chain, so when BOTH alternatives beat the current
    # cut-off only cutoff1 was ever named -- even when cutoff2 was far better.
    r <- decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0, multiplecuts = TRUE,
                            tp1 = 95,  fp1 = 28, tn1 = 82,  fn1 = 15,   # a little better
                            tp2 = 105, fp2 = 10, tn2 = 100, fn2 = 5)    # much better
    rec <- as.character(r$multipleCutoffTable$asDF$recommendation[3])

    expect_match(rec, "Higher specificity example")
    expect_false(grepl("Higher sensitivity example", rec))
})


test_that("cut-off comparisons report point estimates without arbitrary grades", {
    r <- decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0, multiplecuts = TRUE,
                            tp1 = 91, fp1 = 30, tn1 = 80, fn1 = 19,
                            tp2 = 90, fp2 = 31, tn2 = 79, fn2 = 20)
    rec <- as.character(r$multipleCutoffTable$asDF$recommendation[3])

    expect_match(rec, "Youden's J")
    expect_false(grepl("excellent|good|fair|poor|optimal", rec, ignore.case = TRUE))
})


test_that("external prevalence is applied consistently to every cut-off row", {
    p <- 0.05
    r <- decisioncalculator(
        TP = TP0, TN = TN0, FP = FP0, FN = FN0,
        pp = TRUE, pprob = p, multiplecuts = TRUE,
        tp1 = 100, fp1 = 40, tn1 = 70, fn1 = 10,
        tp2 = 80, fp2 = 15, tn2 = 95, fn2 = 30)
    x <- r$multipleCutoffTable$asDF

    bayes <- function(se, sp)
        p * se / (p * se + (1 - p) * (1 - sp))
    expect_equal(x$ppv, bayes(x$sensitivity, x$specificity), tolerance = 1e-10)
    expect_false(isTRUE(all.equal(x$ppv[1], 100 / 140)))
})


test_that("confidence intervals and external prevalence coexist without false PPV intervals", {
    r <- decisioncalculator(
        TP = TP0, TN = TN0, FP = FP0, FN = FN0,
        ci = TRUE, pp = TRUE, pprob = 0.05)
    ratio <- r$epirTable_ratio$asDF
    number <- r$epirTable_number$asDF

    expect_true(all(c("Test sensitivity", "Test specificity", "Diagnostic accuracy") %in%
                        ratio$statsnames))
    expect_false(any(ratio$statsnames %in% c(
        "Apparent prevalence", "Reference-standard prevalence in this sample",
        "Positive predictive value",
        "Negative predictive value", "Proportion of subjects with outcome ruled out",
        "Proportion of subjects with outcome ruled in",
        "False-positive rate among outcome-negative subjects",
        "False-negative rate among outcome-positive subjects",
        "False-discovery proportion among test-positive subjects",
        "False-omission proportion among test-negative subjects"
    )))
    expect_true(all(c("Diagnostic odds ratio", "Youden's index") %in% number$statsnames))
    expect_match(notices_of(r), "Partial confidence intervals")
})


test_that("fractional frequencies retain point estimates but omit binomial intervals", {
    r <- decisioncalculator(TP = 90.5, TN = 80.5, FP = 30.5, FN = 20.5, ci = TRUE)
    expect_equal(r$ratioTable$asDF$Sens[1], 90.5 / (90.5 + 20.5), tolerance = 1e-12)
    # library-audit 2026-09-16 meddecide [LOW]: the rows are the fixed statistic set, scaffolded in
    # .init(), so they are present and blank rather than absent; the notice below says why.
    expect_true(nrow(r$epirTable_ratio$asDF) > 0)
    expect_true(all(is.na(r$epirTable_ratio$asDF$est)))
    expect_true(all(is.na(r$epirTable_number$asDF$est)))
    expect_match(notices_of(r), "Fractional frequencies are used for point estimates only")

    cut <- decisioncalculator(
        TP = 90.5, TN = 80.5, FP = 30.5, FN = 20.5,
        multiplecuts = TRUE,
        tp1 = 100.5, fp1 = 39.5, tn1 = 70.5, fn1 = 9.5,
        tp2 = 80.5, fp2 = 14.5, tn2 = 95.5, fn2 = 29.5)
    expect_match(notices_of(cut), "Cut-off intervals omitted for fractional counts")
    expect_false(grepl("intervals do not overlap|overlaps the current",
                       cut$multipleCutoffTable$asDF$recommendation[3]))
})


test_that("epiR outcome and error proportions have their correct labels", {
    x <- decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0,
                            ci = TRUE)$epirTable_ratio$asDF$statsnames
    expect_true(all(c(
        "Proportion of subjects with outcome ruled out",
        "Proportion of subjects with outcome ruled in",
        "False-positive rate among outcome-negative subjects",
        "False-negative rate among outcome-positive subjects",
        "False-discovery proportion among test-positive subjects",
        "False-omission proportion among test-negative subjects"
    ) %in% x))
})


test_that("with no positive call F1 is exactly 0 and the undefined MCC is missing", {
    # F1 = 2TP / (2TP + FP + FN) = 0 / 20 is defined although PPV (0/0) is not; this used to expect
    # a missing F1, from the harmonic-mean form. MCC has a zero denominator and stays missing.
    x <- decisioncalculator(TP = 0, FP = 0, TN = 80, FN = 20)$advancedMetricsTable$asDF
    expect_equal(x$f1Score[1], 0)
    expect_true(is.na(x$mcc[1]))
})


test_that("illustrative defaults use one cohort and are explicitly non-clinical", {
    spec <- yaml::read_yaml(testthat::test_path("..", "..", "jamovi",
                                                "decisioncalculator.a.yaml"))
    opts <- setNames(spec$options, vapply(spec$options, `[[`, character(1), "name"))
    n0 <- opts$TP$default + opts$FP$default + opts$TN$default + opts$FN$default
    n1 <- opts$tp1$default + opts$fp1$default + opts$tn1$default + opts$fn1$default
    n2 <- opts$tp2$default + opts$fp2$default + opts$tn2$default + opts$fn2$default
    expect_equal(c(n0, n1, n2), c(220, 220, 220))
    expect_identical(opts$showWelcome$default, FALSE)
    expect_match(spec$description$main, "illustrative only")
    expect_match(opts$multiplecuts$description$ui, "not clinical guides")
})


test_that("UI dependencies, references, and theme behavior match the repaired contract", {
    u_path <- testthat::test_path("..", "..", "jamovi", "decisioncalculator.u.yaml")
    u_text <- paste(readLines(u_path), collapse = "\n")
    expect_false(grepl("enable: \\(!pp\\)|enable: \\(!ci", u_text))
    expect_match(u_text, "enable: \\(pp\\)")

    r_spec <- yaml::read_yaml(testthat::test_path("..", "..", "jamovi",
                                                 "decisioncalculator.r.yaml"))
    items <- setNames(r_spec$items, vapply(r_spec$items, `[[`, character(1), "name"))
    expect_true("ci" %in% items$epirTable_ratio$clearWith)
    expect_true(all(c("TP", "FP", "TN", "FN", "pp", "pprob") %in%
                        items$multipleCutoffTable$clearWith))
    expect_null(items$notices)   # notices are native banners since 2026-12-19, not a results item
    expect_true("fagan" %in% items$faganSummary$clearWith)
    expect_identical(
        items$ratioTable$columns[[which(vapply(
            items$ratioTable$columns,
            function(column) identical(column$name, "AccurT"),
            logical(1)
        ))]]$title,
        "Sample Accuracy"
    )
    expect_identical(
        items$multipleCutoffTable$columns[[which(vapply(
            items$multipleCutoffTable$columns,
            function(column) identical(column$name, "accuracy"),
            logical(1)
        ))]]$title,
        "Sample Accuracy"
    )
    expect_identical(r_spec$refs[[1]], "ClinicoPathJamoviModule")
    expect_false(any(c("sensspecwiki", "Fagan2") %in% unlist(r_spec)))

    backend <- paste(readLines(testthat::test_path("..", "..", "R",
                                                  "decisioncalculator.b.R")), collapse = "\n")
    # jamovi's theme reaches the nomogram through nomogrammer(Theme = ggtheme), as in decision and
    # cotest (library-audit 2026-10-23 meddecide [INFO], Fagan line colors).
    expect_match(backend, "Theme = ggtheme", fixed = TRUE)
    expect_false(grepl("YOUDEN_EXCELLENT|ACCURACY_EXCELLENT|>25 strong|>0.8 excellent",
                       backend, ignore.case = TRUE))
})


test_that("cut-offs describing different cohorts are flagged", {
    # Moving a threshold on one cohort changes neither the reference-positive nor the
    # reference-negative count, so a difference in either means separate studies.
    # (validate-function 2026-10-06 VAL-07: the guard used to compare totals only.)
    r <- decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0, multiplecuts = TRUE,
                            tp1 = 95,  fp1 = 28, tn1 = 82,  fn1 = 15,
                            tp2 = 150, fp2 = 20, tn2 = 200, fn2 = 30)
    expect_match(notices_of(r), "Cut-offs describe different cohorts")

    # matched totals produce no such notice
    ok <- decisioncalculator(TP = 90, TN = 80, FP = 30, FN = 20, multiplecuts = TRUE,
                             tp1 = 95, fp1 = 25, tn1 = 85, fn1 = 15,
                             tp2 = 85, fp2 = 35, tn2 = 75, fn2 = 25)
    expect_false(grepl("Cut-offs describe different cohorts", notices_of(ok)))
    # same totals, different reference-positive count: 120/100 vs 110/110
    same_total <- decisioncalculator(TP = 90, TN = 80, FP = 30, FN = 20, multiplecuts = TRUE,
                                     tp1 = 110, fn1 = 10, fp1 = 30, tn1 = 70)
    expect_match(notices_of(same_total), "Cut-offs describe different cohorts")
})


test_that("invalid counts are reported through notices, not silently computed", {
    for (case in list(
        list(args = list(TP = -10, TN = 80, FP = 20, FN = 10), notice = "Negative counts detected"),
        list(args = list(TP = 0, TN = 0, FP = 0, FN = 0),      notice = "All counts are zero"),
        list(args = list(TP = Inf, TN = 80, FP = 20, FN = 10), notice = "Non-finite counts"),
        list(args = list(TP = 0, TN = 100, FP = 50, FN = 0),   notice = "No reference-positive subjects"),
        list(args = list(TP = 100, TN = 0, FP = 0, FN = 50),   notice = "No reference-negative subjects"))) {
        res <- do.call(diagnostic_error_results, c(list(analysis = "decisioncalculator"), case$args))
        expect_match(notices_of(res), case$notice, info = case$notice)
    }
})


test_that("non-finite illustrative cut-off counts are rejected through notices", {
    cutoff_counts <- c("tp1", "fp1", "tn1", "fn1", "tp2", "fp2", "tn2", "fn2")
    for (count_name in cutoff_counts) {
        args <- list(multiplecuts = TRUE)
        args[[count_name]] <- Inf
        result <- do.call(decisioncalculator, args)
        expect_match(notices_of(result), "Invalid cut-off inputs", info = count_name)
        expect_match(notices_of(result), "finite numbers", info = count_name)
    }
})


test_that("extreme prevalence and very sparse groups produce graded warnings", {
    # A SUPPLIED prevalence of 0.1% is the intended (screening) use, so it is INFO, not a
    # STRONG WARNING (review-function 2026-10-07); a sample prevalence that extreme stays STRONG.
    extreme <- decisioncalculator(TP = 90, TN = 80, FP = 30, FN = 20,
                                  pp = TRUE, pprob = 0.001)
    extreme_notice <- notices_of(extreme)
    expect_match(extreme_notice, "Info: Extreme prevalence")
    expect_match(extreme_notice, "0.1%")
    mixed <- notices_of(decisioncalculator(TP = 1, TN = 1, FP = 1, FN = 1,
                                           pp = TRUE, pprob = 0.001))
    expect_lt(
        regexpr("Strong warning", mixed)[1],
        regexpr("Info:", mixed)[1],
        label = "strong warnings should be displayed before informational notices"
    )

    sparse <- decisioncalculator(TP = 1, TN = 1, FP = 1, FN = 1)
    sparse_notice <- notices_of(sparse)
    expect_match(sparse_notice, "Strong warning: Very sparse reference groups")
    expect_match(sparse_notice, "not a clinical adequacy threshold")
})


test_that("population prevalence is scoped to prevalence-dependent measures", {
    spec <- yaml::read_yaml(testthat::test_path("..", "..", "jamovi",
                                                "decisioncalculator.a.yaml"))
    opts <- setNames(spec$options, vapply(spec$options, `[[`, character(1), "name"))
    expect_match(opts$pp$description$ui, "sample accuracy")
    expect_match(opts$pp$description$ui, "predictive values")

    result <- decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0,
                                 pp = TRUE, pprob = 0.05, fnote = TRUE)
    expect_equal(result$ratioTable$asDF$AccurT[1],
                 (TP0 + TN0) / (TP0 + TN0 + FP0 + FN0), tolerance = 1e-12)
    table_text <- gsub("[[:space:]]+", " ", result$ratioTable$asString())
    expect_match(table_text, "Sample Accuracy")
    expect_match(table_text, "not at the supplied population prevalence")
})


test_that("pprob bounds are owned by the wrapper without dead backend validation", {
    # jamovi/decisioncalculator.a.yaml declares min: 0.001 / max: 0.999, enforced by jmvcore
    # in the generated wrapper before .run() is reached.
    expect_error(decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0,
                                    pp = TRUE, pprob = 0),
                 "pprob must be between")
    expect_error(decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0,
                                    pp = TRUE, pprob = 1),
                 "pprob must be between")

    backend <- paste(readLines(testthat::test_path("..", "..", "R",
                                                   "decisioncalculator.b.R")), collapse = "\n")
    expect_false(grepl("Invalid prior probability", backend, fixed = TRUE))
})


test_that("a zero cell continuity-corrects the ratios and says so", {
    r <- decisioncalculator(TP = TP0, TN = TN0, FP = 0, FN = FN0)
    x <- r$ratioTable$asDF

    expect_true(is.finite(x$LRP[1]))            # not Inf
    expect_equal(x$Spec[1], 1, tolerance = 1e-12)  # the table keeps the uncorrected value
    expect_match(notices_of(r), "Continuity correction applied")
    # validate-function 2026-10-06 VAL-02/VAL-11: the LR/DOR intervals now use the same
    # corrected counts as the point estimates (raw counts gave Inf/NaN and [1, 1]); the
    # notice says so, and that the proportions stay on the observed counts.
    # Wording changed 2026-10-21 (XA-01): the notice now states the denominator-only rule.
    expect_match(notices_of(r), "0.5 is then added to all four cells for that ratio and its confidence interval")
    expect_match(notices_of(r), "use the observed counts")
})


# ── follow-up: limitations closed after the first review pass ────────────────────────

test_that("the Fagan reading is shown in jamovi, not printed to the console", {
    # nomogrammer prints its summary (prevalence, LRs, post-test probabilities) to stdout
    # under Verbose = TRUE. jamovi never shows stdout, so the most clinically useful part
    # of the figure was invisible. It is now rendered beside the plot, at the tables'
    # precision rather than nomogrammer's whole percents.
    r <- decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0, fagan = TRUE)
    panel <- tryCatch(paste(r$faganSummary$content, collapse = ""), error = function(e) NULL)
    skip_if(is.null(panel) || !nzchar(panel),
            "faganSummary not compiled yet - run jmvtools::prepare()")

    txt <- gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", panel))
    x <- r$ratioTable$asDF
    expect_match(txt, "Pre-test probability")
    expect_match(txt, sprintf("%.1f%%", 100 * x$PostTestProbDisease[1]), fixed = TRUE)
    expect_match(txt, sprintf("%.1f%%", 100 * x$PostTestProbNeg[1]), fixed = TRUE)
})


test_that("the Fagan reading tracks the supplied prior and matches Bayes", {
    r <- decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0,
                            fagan = TRUE, pp = TRUE, pprob = 0.05)
    x <- r$ratioTable$asDF

    # whatever the panel prints, the underlying quantities must be the odds-form Bayes
    # update from the DISPLAYED prevalence -- this holds with or without regeneration
    pre_odds <- x$PrevalenceD[1] / (1 - x$PrevalenceD[1])
    expect_equal(x$PostTestProbDisease[1],
                 (pre_odds * x$LRP[1]) / (1 + pre_odds * x$LRP[1]), tolerance = 1e-10)
    expect_equal(x$PostTestProbNeg[1],
                 (pre_odds * x$LRN[1]) / (1 + pre_odds * x$LRN[1]), tolerance = 1e-10)
    expect_equal(x$PrevalenceD[1], 0.05, tolerance = 1e-12)

    panel <- tryCatch(paste(r$faganSummary$content, collapse = ""), error = function(e) NULL)
    skip_if(is.null(panel) || !nzchar(panel), "faganSummary not compiled yet")
    txt <- gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", panel))
    expect_match(txt, "population prevalence you supplied")
})


test_that("the cut-off verdict reports whether the Youden's J intervals overlap", {
    # A formal paired test is impossible from four marginal counts per scenario, but an
    # Agresti-Caffo interval on each scenario's J is computable; non-overlap is a
    # conservative signal of a difference. (It used Wilson ACCURACY intervals while ranking
    # on J - validate-function 2026-10-06 VAL-06.)
    overlapping <- decisioncalculator(
        TP = TP0, TN = TN0, FP = FP0, FN = FN0, multiplecuts = TRUE,
        tp1 = 100, fp1 = 25, tn1 = 85, fn1 = 10,
        tp2 = 95,  fp2 = 28, tn2 = 82, fn2 = 15)
    rec1 <- as.character(overlapping$multipleCutoffTable$asDF$recommendation[3])
    expect_match(rec1, "overlaps the current cut-off")
    expect_match(rec1, "do not show a difference")

    separated <- decisioncalculator(
        TP = TP0, TN = TN0, FP = FP0, FN = FN0, multiplecuts = TRUE,
        tp1 = 108, fp1 = 4,  tn1 = 106, fn1 = 2,
        tp2 = 95,  fp2 = 28, tn2 = 82,  fn2 = 15)
    rec2 <- as.character(separated$multipleCutoffTable$asDF$recommendation[3])
    expect_match(rec2, "do not overlap")

    # and the table says why a formal test is not offered
    notes <- paste(vapply(as.list(separated$multipleCutoffTable$notes),
                          function(n) n$note, character(1)), collapse = " ")
    expect_match(notes, "no paired test of the difference is performed")
})


test_that("an invalid cut-off scenario does not blank the summary panel or the nomogram", {
    # The optional cut-off comparison used to `return()` out of .run(), so one bad
    # scenario frequency also threw away summary/about/assumptions/glossary and left
    # plot1 without a state -- an empty Fagan nomogram -- even though every primary
    # table above had already been filled.
    r <- decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0,
                            multiplecuts = TRUE,
                            tp1 = -10, fp1 = 40, tn1 = 70, fn1 = 10,
                            showSummary = TRUE, showAbout = TRUE)

    expect_gt(nchar(r$summary$content), 0)
    expect_false(is.null(r$plot1$state))
    # downstream of the early return, and the primary tables are unaffected
    expect_gt(nchar(r$about$content), 0)
    expect_equal(r$ratioTable$asDF$Sens[1], TP0 / (TP0 + FN0), tolerance = 1e-12)
    # the omission is explained rather than silent
    expect_match(notices_of(r), "must be non-negative finite numbers")
    expect_match(notices_of(r), "the rest of the analysis are unaffected", fixed = TRUE)
})


test_that("fractional counts skip only the epiR interval tables", {
    # NOT a regression guard for the early-return defect above, despite the similar
    # shape: the pre-fix build passes the first two assertions here too, because
    # fractional counts never entered the block that carried the `return()`. Measured
    # on the installed pre-fix build: nchar(summary) = 3057, plot1$state non-NULL.
    # What this test does pin is the BLAST RADIUS of the `epir_ok == FALSE` path --
    # the two interval tables blank and nothing else does. Guarding the genuine
    # epiR-absent early return needs a namespace mock, which this does not do.
    r <- decisioncalculator(TP = 90.5, TN = 80.5, FP = 30.5, FN = 20.5,
                            ci = TRUE, showSummary = TRUE)

    expect_gt(nchar(r$summary$content), 0)
    expect_false(is.null(r$plot1$state))
    expect_true(all(is.na(r$epirTable_ratio$asDF$est)))
})


test_that("user-typed labels starting with '<' survive jamovi's HTML-parsed table cells", {
    # jamovi parses a text cell as HTML: "<LOD" (unclosed tag) and "<high>" (empty
    # element) rendered as BLANK cells. A "<" before a letter must reach the cell broken.
    # Default counts: scenario 2 (80/30/95/15) has the highest Youden's J (0.591 vs 0.545),
    # so the verdict cell on the current row quotes its name.
    r <- decisioncalculator(TP = TP0, TN = TN0, FP = FP0, FN = FN0, multiplecuts = TRUE,
                            cutoff1 = "<LOD rule", cutoff2 = "<high> cut-off",
                            showWorkload = TRUE, analysisUnit = "<slide>")
    m <- r$multipleCutoffTable$asDF
    w <- r$screeningWorkload$asDF
    cells <- c(m$cutoffName, m$recommendation, w$unit)

    expect_false(any(grepl("<[A-Za-z/!?]", cells)))
    expect_match(m$cutoffName[1], "LOD rule", fixed = TRUE)
    expect_match(m$cutoffName[2], "high> cut-off", fixed = TRUE)
    expect_match(m$recommendation[3], "high> cut-off", fixed = TRUE)
    expect_true(all(grepl("slide>", w$unit, fixed = TRUE)))
})


test_that("asSource() escapes the free-text options so the syntax parses back to them", {
    # jmvcore pastes a String option between quotes unescaped, so a crafted scenario name
    # closed the literal and turned the argument into R code (security audit 2026-10-07).
    crafted <- '" |> paste0(Sys.getpid()) == "'
    a <- ClinicoPath:::decisioncalculatorClass$new(
        options = ClinicoPath:::decisioncalculatorOptions$new(
            multiplecuts = TRUE, cutoff1 = crafted, cutoff2 = 'Low "rule-out" C:\\x',
            showWorkload = TRUE, prevalenceScenarios = "0.01, 0.1", analysisUnit = 'lesion "A"'),
        data = data.frame(x = 1))
    a$run()
    expr <- parse(text = a$asSource())
    call <- expr[[1]]
    expect_equal(call$cutoff1, crafted)
    expect_equal(call$cutoff2, 'Low "rule-out" C:\\x')
    expect_equal(call$prevalenceScenarios, "0.01, 0.1")
    expect_equal(call$analysisUnit, 'lesion "A"')
    expect_false("Sys.getpid" %in% all.names(expr))
    # defaults stay unexported
    b <- ClinicoPath:::decisioncalculatorClass$new(
        options = ClinicoPath:::decisioncalculatorOptions$new(), data = data.frame(x = 1))
    b$run()
    expect_false(grepl("cutoff1", b$asSource(), fixed = TRUE))
})

test_that("each LR interval uses the counts of its own point estimate (2026-10-21)", {
    # FP = 0 corrects LR+ only. LR- stays on raw counts, and so must its interval: it was
    # built from the all-cells +0.5 table (0.078-0.356 around a raw-count 0.1667).
    res <- ClinicoPath::decisioncalculator(TP = 25, FN = 5, FP = 0, TN = 30, ci = TRUE)
    df <- res$epirTable_number$asDF
    keys <- gsub("^\"|\"$", "", rownames(df))
    lrn <- df[keys == "lr.neg", ]
    hand <- exp(log((5 / 30) / (30 / 30)) + c(-1, 1) * qnorm(0.975) * sqrt(1 / 5 - 1 / 30 + 1 / 30 - 1 / 30))
    expect_equal(lrn$est, 5 / 30, tolerance = 1e-8)
    expect_equal(c(lrn$lower, lrn$upper), hand, tolerance = 1e-6)
    # LR+ (FP = 0) on all cells + 0.5, finite on both sides: the limits decision prints for this
    # table (upper 801.15), where this table used to leave the upper limit blank.
    lrp <- df[keys == "lr.pos", ]
    est <- (25.5 / 31) / (0.5 / 31)
    hand_p <- exp(log(est) + c(-1, 1) * qnorm(0.975) * sqrt(1 / 25.5 - 1 / 31 + 1 / 0.5 - 1 / 31))
    expect_equal(c(lrp$est, lrp$lower, lrp$upper), c(est, hand_p), tolerance = 1e-6)
    expect_equal(lrp$upper, 801.15, tolerance = 1e-4)
})
