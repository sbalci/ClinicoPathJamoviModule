# Regression tests for the jjstatsplot 1.1.7 group-A independent review (2026-11-30):
# jjbetweenstats, jjwithinstats, jjdotplotstats, jjdotchart. Each test fails on 1.1.6.
# Audit script with the oracle comparisons: development-scripts/audit_jjstatsplot_A.R

.relA_pkg <- local({
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) read.dcf(description, fields = "Package")[[1L]]
               else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(trimws(package)))
        stop("Cannot determine package under test", call. = FALSE)
    package
})

.relA_run <- function(fn, data, ...) {
    ns <- asNamespace(.relA_pkg)
    opts <- get(paste0(fn, "Options"), envir = ns, inherits = FALSE)$new(...)
    an <- get(paste0(fn, "Class"), envir = ns, inherits = FALSE)$new(options = opts, data = data)
    an$init()
    suppressWarnings(an$run())
    an
}

# The ggplot the renderer prints (private$.plot() prints and returns TRUE).
.relA_plot <- function(an, item = "plot") {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    ret <- suppressWarnings(suppressMessages(
        an$.__enclos_env__$private[[paste0(".", item)]](
            an$results[[item]], ggplot2::theme_grey(), list(palette = "jmv"))))
    if (inherits(ret, "ggplot")) ret else ggplot2::last_plot()
}

# library-audit 2026-12-05 jjstatsplot [MEDIUM] DONE: jjwithinstats and jjdotchart notices now emit via native jmvcore::Notice
.relA_txt <- function(x) gsub("\\s+", " ", paste(deparse(x), collapse = ""))
.relA_html <- function(an, item) gsub("\\s+", " ", gsub("<[^>]+>", " ", an$results[[item]]$content))
.relA_notices <- function(an) {
    ns <- Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), an$results$items)
    gsub("\\s+", " ", paste(vapply(ns, function(it) as.character(it$content), character(1)), collapse = " "))
}

.relA_d3 <- function() {
    set.seed(1)
    invisible(rnorm(27))
    data.frame(y = c(rnorm(10, 10, 2), rnorm(12, 12, 4), rnorm(14, 14, 3)),
               g = factor(rep(c("A", "B", "C"), c(10, 12, 14))))
}

test_that("jjbetweenstats: 3-group Bayesian plot carries the Bayes factor subtitle", {
    skip_if_not_installed("BayesFactor")
    d3 <- .relA_d3()
    an <- .relA_run("jjbetweenstats", d3, dep = "y", group = "g",
                    typestatistics = "bayes", resultssubtitle = TRUE, k = 4)
    sub <- .relA_plot(an)$labels$subtitle
    expect_false(is.null(sub))
    log_bf01 <- as.numeric(sub('.*BF\\["01"\\]\\) == "(-?[0-9.]+)".*', "\\1", .relA_txt(sub)))
    set.seed(20250101)
    bf <- BayesFactor::anovaBF(y ~ g, d3, rscaleFixed = sqrt(2) / 2, progress = FALSE)
    expect_equal(log_bf01, -as.numeric(bf@bayesFactor$bf[1]), tolerance = 1e-3)
})

test_that("jjbetweenstats: split-by 3-group Bayesian panels each carry a subtitle", {
    skip_if_not_installed("BayesFactor")
    d3 <- .relA_d3()
    d3$s <- factor(rep(c("m", "f"), 18))
    an <- .relA_run("jjbetweenstats", d3, dep = "y", group = "g", grvar = "s",
                    typestatistics = "bayes", resultssubtitle = TRUE)
    p2 <- .relA_plot(an, "plot2")
    has_sub <- vapply(seq_along(p2), function(i) !is.null(p2[[i]]$labels$subtitle), logical(1))
    expect_gte(length(has_sub), 2L)
    expect_true(all(has_sub))
})

test_that("jjbetweenstats and jjdotplotstats: a verdict sentence prints p to 3 decimals", {
    set.seed(1)
    d2 <- data.frame(y = c(rnorm(12, 10, 2), rnorm(15, 12, 4)),
                     g = factor(rep(c("A", "B"), c(12, 15))))
    # Welch p = 0.1599: "0.16" beside a verdict lets 0.0548 read as "p = 0.05 ... not significant".
    rep_b <- .relA_html(.relA_run("jjbetweenstats", d2, dep = "y", group = "g",
                                  resultssubtitle = TRUE, showexplanations = TRUE), "report")
    expect_match(rep_b, "p = 0.160,", fixed = TRUE)
    ex_d <- .relA_html(.relA_run("jjdotplotstats", d2, dep = "y", group = "g",
                                 resultssubtitle = TRUE, showexplanation = TRUE), "explanation")
    expect_match(ex_d, "p = 0.160 (not statistically significant", fixed = TRUE)
})

test_that("jjwithinstats: constant paired differences give no subtitle for any test type", {
    # 1.1.6: robust printed t = -Inf, p = 2.23e-308, AKP = -Inf; nonparametric printed
    # rank-biserial r = +1.00 [1.00, 1.00] although every value increased (effectsize sign bug).
    wc <- data.frame(a = 1:10, b = 1:10 + 2)
    for (ty in c("parametric", "nonparametric", "robust", "bayes")) {
        an <- .relA_run("jjwithinstats", wc, dep1 = "a", dep2 = "b",
                        typestatistics = ty, resultssubtitle = TRUE)
        expect_null(.relA_plot(an)$labels$subtitle, label = ty)
        expect_match(.relA_notices(an), "Constant paired differences", fixed = TRUE)
    }
})

test_that("jjwithinstats: the constant-change notice distinguishes the subtitle from the signed-rank test", {
    measurements <- data.frame(before = 1:10, after = 1:10 - 2)
    oracle <- stats::wilcox.test(measurements$before, measurements$after, paired = TRUE,
                               exact = FALSE, correct = TRUE)$p.value
    for (show_changes in c(TRUE, FALSE)) {
        an <- .relA_run("jjwithinstats", measurements, dep1 = "before", dep2 = "after",
                        typestatistics = "nonparametric", resultssubtitle = TRUE,
                        pairedEffects = show_changes)
        expect_null(.relA_plot(an)$labels$subtitle)
        messages <- .relA_notices(an)
        expect_match(messages, "the plot subtitle is omitted", ignore.case = TRUE)
        expect_false(grepl("test statistic cannot be computed", messages, fixed = TRUE))
        expect_identical(an$results$pairedChanges$visible, show_changes)
        if (show_changes) {
            expect_equal(an$results$pairedChanges$asDF$p, oracle, tolerance = 1e-10)
            expect_match(messages, "signed[- ]rank", ignore.case = TRUE)
            expect_match(messages, "Paired Changes", fixed = TRUE)
        } else {
            expect_false(grepl("Paired Changes", messages, fixed = TRUE))
        }
    }

    measurements$after <- measurements$before
    unchanged <- .relA_run("jjwithinstats", measurements, dep1 = "before", dep2 = "after",
                           typestatistics = "nonparametric", resultssubtitle = TRUE,
                           pairedEffects = TRUE)
    messages <- .relA_notices(unchanged)
    expect_match(messages, "No within-subject change", fixed = TRUE)
    expect_match(messages, "standardized effect size", fixed = TRUE)
    expect_false(grepl("Constant paired differences|Paired Changes", messages))
    expect_equal(unchanged$results$pairedChanges$asDF$estimate, 0)
    expect_true(is.na(unchanged$results$pairedChanges$asDF$p))
})

test_that("jjdotchart: two group summaries do not produce a degenerate test", {
    # 1.1.6 printed t(1) with Hedges' g = 0.00 [0.00, 0.00]: J(df = 1) is exactly 0.
    k2 <- data.frame(y = c(1, 2, 3, 5), g = factor(c("A", "A", "B", "B")))
    an <- .relA_run("jjdotchart", k2, dep = "y", group = "g", typestatistics = "parametric")
    expect_null(.relA_plot(an)$labels$subtitle)
    expect_match(.relA_notices(an), "needs at least three", fixed = TRUE)
})

test_that("jjdotchart: boundary rank-biserial r = 1 lies inside its displayed interval", {
    set.seed(5)
    spc <- data.frame(y = rnorm(30, 50, 10), g = factor(rep(c("G+1", "G(2)", "G 3"), 10)))
    an <- .relA_run("jjdotchart", spc, dep = "y", group = "g", testvalue = 0, k = 4,
                    typestatistics = "nonparametric")
    s <- .relA_txt(.relA_plot(an)$labels$subtitle)
    nums <- as.numeric(gsub('"', "", regmatches(s, gregexpr('"-?[0-9.]+"', s))[[1]]))
    # V, p, r, CI low, CI high, n
    expect_equal(nums[3], 1)
    expect_lte(nums[4], nums[3])
    expect_gte(nums[5], nums[3])
})
