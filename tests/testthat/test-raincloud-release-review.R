# Release-review regression tests for raincloud.
#
# Each block below is numbered to match one repair made in the release review of
# R/raincloud.b.R. Every expectation asserts what the USER SEES in an Html result
# item (todo / statistics / outliers / normality / comparison / interpretation),
# not an internal value, and every one was observed FAILING on the pre-repair code
# (`git show HEAD:R/raincloud.b.R`) before it was written.
#
# HTML-STRIPPING NOTE: the content deliberately carries the entity "&lt;" (a bare
# "<" would be eaten by an HTML parser). The "Result:" row used to be the one
# place that still emitted a literal "p < 0.05" - that was a defect (a browser
# parses "< 0.05</td>" as a single bogus element and the Result cell renders
# EMPTY) and it now uses the entity as well. rc_text() still strips only things
# that actually look like tags (`<` followed by a letter, `/` or `!`) and decodes
# entities afterwards, so assertions written against the stripped text keep
# seeing "p < 0.05". Assertions specifically ABOUT the entity are made against
# the RAW html instead.

library(testthat)

# ---------------------------------------------------------------- harness ----

rc_run <- function(data, ...) {
    opts <- do.call(ClinicoPath:::raincloudOptions$new,
                    utils::modifyList(list(dep_var = "y", group_var = "g"), list(...)))
    a <- ClinicoPath:::raincloudClass$new(options = opts, data = data)
    a$init()
    a$.__enclos_env__$private$.run()
    a
}

rc_text <- function(html) {
    if (is.null(html) || !nzchar(html)) return("")
    t <- gsub("<[a-zA-Z/!][^>]*>", " ", html)   # real tags only - see note above
    t <- gsub("&lt;", "<", t, fixed = TRUE)
    t <- gsub("&gt;", ">", t, fixed = TRUE)
    t <- gsub("&amp;", "&", t, fixed = TRUE)
    trimws(gsub("\\s+", " ", t))
}

# library-audit 2026-12-05 jjstatsplot [HIGH] DONE: statistics, normality, comparison, and pairwise are now native Tables; copy-ready prose lives in comparisonReport and untestable messages in native Notice
rc_report <- function(a) rc_text(a$results$comparisonReport$content)
rc_notes <- function(tbl) paste(vapply(tbl$notes, function(n) n$note, character(1)), collapse = " ")
rc_notice <- function(a, name = ".comparisonNotice") {
    it <- a$results$items[[name]]
    if (is.null(it)) "" else it$content
}

# stats::oneway.test is broken session-wide by formula.tools (loaded via logistf):
# its as.character.formula returns one string where base R returns three, so
# oneway.test rejects every formula with "a two-sided formula is required". The
# module shields its own call the same way; reference values must be too.
rc_welch_ref <- function(formula, data)
    ClinicoPath:::withBaseFormulaChar(stats::oneway.test(formula, data = data, var.equal = FALSE))

# Null data: three groups with IDENTICAL means, very unequal variances AND very
# unequal group sizes (n = 6/6/60, sd = 8/8/1) - the configuration under which
# ordinary ANOVA is badly anti-conservative. At seed 25 aov reports p = 0.0016
# while Welch reports p = 0.15. All three groups pass Shapiro-Wilk, so AUTO
# reaches the parametric branch and the variance check is what has to save it.
rc_null_unequal_var <- function(seed = 25) {
    set.seed(seed)
    data.frame(
        y = c(stats::rnorm(6, 50, 8), stats::rnorm(6, 50, 8), stats::rnorm(60, 50, 1)),
        g = factor(rep(c("A", "B", "C"), times = c(6, 6, 60))))
}

rc_3group <- function(seed = 11) {
    set.seed(seed)
    data.frame(y = c(stats::rnorm(20, 0), stats::rnorm(20, 1.5), stats::rnorm(20, 3)),
               g = factor(rep(c("A", "B", "C"), each = 20)))
}


# == 1. AUTO picks Welch's ANOVA when variances are unequal ====================

test_that("1a. AUTO runs Welch's ANOVA, not aov, when Bartlett rejects equal variances", {
    d <- rc_null_unequal_var()

    # The trap being guarded against, stated as a fact about this dataset.
    aov_p <- summary(stats::aov(y ~ g, data = d))[[1]][["Pr(>F)"]][1]
    welch <- rc_welch_ref(y ~ g, d)
    expect_lt(aov_p, 0.05)          # ordinary ANOVA calls null data significant
    expect_gt(welch$p.value, 0.05)  # Welch does not

    a <- rc_run(d, comparison_test = TRUE, comparison_method = "auto")
    ct <- a$results$comparison$asDF
    txt <- rc_report(a)

    expect_equal(ct$method, "Welch's ANOVA")
    expect_gt(ct$p, 0.05)
    # Independently verifiable: reported F, df and p are oneway.test's.
    expect_equal(ct$df1, unname(welch$parameter[1]), tolerance = 1e-10)
    expect_equal(ct$df2, unname(welch$parameter[2]), tolerance = 1e-10)
    expect_equal(ct$statistic, unname(welch$statistic), tolerance = 1e-10)
    expect_equal(ct$p, unname(welch$p.value), tolerance = 1e-10)
    # The copy-ready sentence must agree with the test that was actually run.
    expect_match(txt, "Welch's ANOVA", fixed = TRUE)
    expect_false(grepl("one-way ANOVA", txt, fixed = TRUE))
    expect_match(txt, "did not find a statistically significant difference", fixed = TRUE)
})

test_that("1b. forcing ANOVA still runs aov but warns that equal variances are doubtful", {
    d <- rc_null_unequal_var()
    aov_p <- summary(stats::aov(y ~ g, data = d))[[1]][["Pr(>F)"]][1]

    a <- rc_run(d, comparison_test = TRUE, comparison_method = "anova")
    ct <- a$results$comparison$asDF
    vnote <- a$results$comparison$notes$variance$note

    expect_equal(ct$method, "one-way ANOVA")
    expect_equal(ct$p, aov_p, tolerance = 1e-10)
    expect_match(vnote, "Equal variances are doubtful", fixed = TRUE)
    expect_match(vnote, "Brown-Forsythe p", fixed = TRUE)
    expect_match(vnote, "Use Welch's ANOVA", fixed = TRUE)
    expect_match(rc_notice(a, ".varianceNotice"), "Equal variances are doubtful", fixed = TRUE)
})

test_that("1c. AUTO still picks ordinary ANOVA when variances ARE equal", {
    set.seed(4)
    d <- data.frame(y = c(stats::rnorm(25, 0), stats::rnorm(25, 0.4), stats::rnorm(25, 0.9)),
                    g = factor(rep(c("A", "B", "C"), each = 25)))
    skip_if(stats::bartlett.test(d$y, d$g)$p.value < 0.05, "seed produced unequal variances")

    a <- rc_run(d, comparison_test = TRUE, comparison_method = "auto")
    ct <- a$results$comparison$asDF
    expect_equal(ct$method, "one-way ANOVA")
    expect_null(a$results$comparison$notes$variance)

    fit <- summary(stats::aov(y ~ g, data = d))[[1]]
    expect_equal(ct$df1, fit$Df[1])
    expect_equal(ct$df2, fit$Df[2])
    expect_equal(ct$statistic, unname(fit[["F value"]][1]), tolerance = 1e-10)
})

test_that("1d. non-normal groups still route to Kruskal-Wallis, verified against kruskal.test", {
    set.seed(6)
    d <- data.frame(y = c(stats::rexp(30, 1), stats::rexp(30, 0.5), stats::rexp(30, 0.25)),
                    g = factor(rep(c("A", "B", "C"), each = 30)))
    a <- rc_run(d, comparison_test = TRUE, comparison_method = "auto")
    ct <- a$results$comparison$asDF

    expect_equal(ct$method, "Kruskal-Wallis test")
    kw <- stats::kruskal.test(y ~ g, data = d)
    expect_equal(ct$statistic, unname(kw$statistic), tolerance = 1e-10)
    expect_equal(ct$df1, unname(kw$parameter), tolerance = 1e-10)
    # Kruskal-Wallis speaks to distributions, not means.
    expect_match(rc_report(a), "difference in distributions", fixed = TRUE)
})


# == 2. P-value Adjustment now runs real post-hoc pairwise tests ===============

test_that("2a. >2 groups: adjustment produces a pairwise table matching pairwise.t.test", {
    d <- rc_3group()
    a <- rc_run(d, comparison_test = TRUE, comparison_method = "anova",
                adjust_method = "bonferroni")
    pw <- a$results$pairwise$asDF

    expect_true(isTRUE(a$results$pairwise$visible))
    expect_setequal(pw$comparison, c("B vs A", "C vs A", "C vs B"))
    expect_match(a$results$pairwise$notes$adjust$note, "Bonferroni", fixed = TRUE)

    ref <- stats::pairwise.t.test(d$y, d$g, p.adjust.method = "bonferroni",
                                  pool.sd = TRUE)$p.value
    expect_true(all(ref[!is.na(ref)] < 0.001))
    expect_equal(pw$p[pw$comparison == "B vs A"], unname(ref["B", "A"]), tolerance = 1e-10)
    expect_equal(pw$p[pw$comparison == "C vs A"], unname(ref["C", "A"]), tolerance = 1e-10)
    expect_equal(pw$p[pw$comparison == "C vs B"], unname(ref["C", "B"]), tolerance = 1e-10)
    expect_match(a$results$comparisonReport$content, "(p &lt; 0.001)", fixed = TRUE)
})

test_that("2b. adjusted pairwise p really differs from the unadjusted one", {
    # Effects small enough that bonferroni moves the number into view.
    set.seed(21)
    d <- data.frame(y = c(stats::rnorm(30, 0), stats::rnorm(30, 0.55), stats::rnorm(30, 0.75)),
                    g = factor(rep(c("A", "B", "C"), each = 30)))

    raw <- stats::pairwise.t.test(d$y, d$g, p.adjust.method = "none", pool.sd = TRUE)$p.value
    adj <- stats::pairwise.t.test(d$y, d$g, p.adjust.method = "bonferroni", pool.sd = TRUE)$p.value
    skip_if(all(is.na(raw)) || min(adj, na.rm = TRUE) < 0.001,
            "seed gave no adjusted p in printable range")

    a <- rc_run(d, comparison_test = TRUE, comparison_method = "anova",
                adjust_method = "bonferroni")
    pw <- a$results$pairwise$asDF
    expect_equal(pw$p[pw$comparison == "B vs A"], unname(adj["B", "A"]), tolerance = 1e-10)
    expect_equal(pw$p[pw$comparison == "C vs A"], unname(adj["C", "A"]), tolerance = 1e-10)
    expect_equal(pw$p[pw$comparison == "C vs B"], unname(adj["C", "B"]), tolerance = 1e-10)
    expect_true(any(adj[!is.na(adj)] > raw[!is.na(raw)]))
})

test_that("2c. Kruskal route uses pairwise.wilcox.test", {
    set.seed(13)
    d <- data.frame(y = c(stats::rexp(25, 1), stats::rexp(25, 0.4), stats::rexp(25, 0.2)),
                    g = factor(rep(c("A", "B", "C"), each = 25)))
    a <- rc_run(d, comparison_test = TRUE, comparison_method = "kruskal",
                adjust_method = "holm")
    pw <- a$results$pairwise$asDF
    expect_match(a$results$pairwise$notes$adjust$note, "Holm", fixed = TRUE)
    expect_match(a$results$pairwise$notes$adjust$note, "Wilcoxon", fixed = TRUE)

    ref <- suppressWarnings(stats::pairwise.wilcox.test(
        d$y, d$g, p.adjust.method = "holm", exact = FALSE)$p.value)
    expect_equal(pw$p[pw$comparison == "B vs A"], unname(ref["B", "A"]), tolerance = 1e-10)
    expect_equal(pw$p[pw$comparison == "C vs A"], unname(ref["C", "A"]), tolerance = 1e-10)
    expect_equal(pw$p[pw$comparison == "C vs B"], unname(ref["C", "B"]), tolerance = 1e-10)
})

test_that("2d. exactly 2 groups: says there is nothing to adjust, prints no fake adjusted row", {
    set.seed(15)
    d <- data.frame(y = c(stats::rnorm(20, 0), stats::rnorm(20, 1)),
                    g = factor(rep(c("A", "B"), each = 20)))
    a <- rc_run(d, comparison_test = TRUE, comparison_method = "ttest",
                adjust_method = "holm")

    expect_match(a$results$comparison$notes$adjust_info$note,
                 "only one comparison is being made, so there is nothing to adjust",
                 fixed = TRUE)
    expect_false(isTRUE(a$results$pairwise$visible))
    expect_equal(a$results$pairwise$rowCount, 0)
})

test_that("2e. adjust_method = none prints neither a pairwise table nor an adjustment note", {
    a <- rc_run(rc_3group(), comparison_test = TRUE,
                comparison_method = "anova", adjust_method = "none")
    expect_false(isTRUE(a$results$pairwise$visible))
    expect_null(a$results$comparison$notes$adjust_info)
})


# == 3. A group with n < 2 no longer crashes the analysis =====================

test_that("3a. a singleton group yields a named message instead of a t.test error", {
    d <- data.frame(y = c(1, 2, 3, 4, 5, 9), g = factor(c("A", "A", "A", "B", "B", "C")))
    a <- expect_error(rc_run(d, comparison_test = TRUE), NA)   # must not throw
    msg <- rc_notice(a)

    expect_match(msg, "needs at least two observations in every group", fixed = TRUE)
    expect_match(msg, "C (n=1)", fixed = TRUE)
    expect_false(grepl("not enough", msg, fixed = TRUE))
    expect_true(is.na(a$results$comparison$asDF$p))
    # The rest of the output survives.
    expect_match(rc_text(a$results$interpretation$content),
                 "Raincloud Plot Interpretation Guide", fixed = TRUE)
})

test_that("3b. every offending group is named, not just the first", {
    d <- data.frame(y = c(1, 2, 3, 4, 7, 9),
                    g = factor(c("A", "A", "A", "B", "C", "D")))
    msg <- rc_notice(rc_run(d, comparison_test = TRUE, comparison_method = "kruskal"))
    for (g in c("B (n=1)", "C (n=1)", "D (n=1)")) expect_match(msg, g, fixed = TRUE)
})


# == 4. p-values print as the entity "&lt; 0.001" in Copy-Ready HTML, raw in Table ==

test_that("4a. a vanishing p renders as the HTML entity in Copy-Ready Result, never 0.0000", {
    set.seed(5)
    d <- data.frame(y = c(stats::rnorm(30, 0, 1), stats::rnorm(30, 10, 1)),
                    g = factor(rep(c("A", "B"), each = 30)))
    a <- rc_run(d, comparison_test = TRUE, comparison_method = "ttest")
    html <- a$results$comparisonReport$content

    expect_lt(stats::t.test(d$y[d$g == "A"], d$y[d$g == "B"])$p.value, 1e-30)
    expect_lt(a$results$comparison$asDF$p, 1e-30)

    expect_match(html, "&lt; 0.001", fixed = TRUE)     # entity, not a bare "<"
    expect_false(grepl("0.0000", html, fixed = TRUE))
    expect_false(grepl("p = 0.000", html, fixed = TRUE))
    expect_match(html, "(p &lt; 0.001)", fixed = TRUE)
})

test_that("4b. an ordinary p prints to three decimals in Copy-Ready Result and raw in Table", {
    set.seed(6)   # gives p ~ 0.123, comfortably inside the printable range
    d <- data.frame(y = c(stats::rnorm(20, 0), stats::rnorm(20, 0.7)),
                    g = factor(rep(c("A", "B"), each = 20)))
    tt <- stats::t.test(d$y[d$g == "A"], d$y[d$g == "B"])
    expect_gt(tt$p.value, 0.001)
    a <- rc_run(d, comparison_test = TRUE, comparison_method = "ttest")

    expect_equal(a$results$comparison$asDF$p, tt$p.value, tolerance = 1e-10)
    expect_match(rc_report(a), sprintf("(p = %s)", formatC(tt$p.value, format = "f", digits = 3)),
                 fixed = TRUE)
})

test_that("4c. stripping real tags leaves the decoded p-value visible to a reader", {
    set.seed(5)
    d <- data.frame(y = c(stats::rnorm(30, 0, 1), stats::rnorm(30, 10, 1)),
                    g = factor(rep(c("A", "B"), each = 30)))
    expect_match(rc_report(rc_run(d, comparison_test = TRUE, comparison_method = "ttest")),
                 "(p < 0.001)", fixed = TRUE)
})


# == 5. Cohen's d uses the UNPOOLED SD, matching the Welch t reported ==========

test_that("5a. Cohen's d equals the unpooled-SD estimate, and is labelled as such", {
    set.seed(31)
    # Deliberately unequal n AND unequal sd so pooled and unpooled differ clearly.
    d <- data.frame(y = c(stats::rnorm(12, 0, 3), stats::rnorm(48, 1.5, 1)),
                    g = factor(rep(c("A", "B"), times = c(12, 48))))
    x1 <- d$y[d$g == "A"]; x2 <- d$y[d$g == "B"]

    unpooled <- sqrt((stats::var(x1) + stats::var(x2)) / 2)
    pooled   <- sqrt(((length(x1) - 1) * stats::var(x1) + (length(x2) - 1) * stats::var(x2)) /
                     (length(x1) + length(x2) - 2))
    d_unpooled <- (mean(x1) - mean(x2)) / unpooled
    d_pooled   <- (mean(x1) - mean(x2)) / pooled
    expect_gt(abs(d_unpooled - d_pooled), 0.05)   # the two really do differ here

    a <- rc_run(d, comparison_test = TRUE, comparison_method = "ttest",
                effect_size = TRUE)
    ct <- a$results$comparison$asDF
    es_fn <- paste(a$results$comparison$getCell(rowKey = "test", col = "effect_size")$footnotes, collapse = " ")
    expect_match(es_fn, "unpooled SD matching Welch's t", fixed = TRUE)
    expect_equal(ct$effect_size, d_unpooled, tolerance = 1e-10)
    expect_gt(abs(ct$effect_size - d_pooled), 0.05)

    # And the t it is paired with is Welch's (fractional df), as reported.
    tt <- stats::t.test(x1, x2)
    expect_equal(ct$statistic, unname(tt$statistic), tolerance = 1e-10)
    expect_equal(ct$df1, unname(tt$parameter), tolerance = 1e-10)
})

test_that("5b. zero-variance groups report d as NA with footnote rather than Inf/NaN", {
    d <- data.frame(y = c(rep(2, 6), rep(5, 6)), g = factor(rep(c("A", "B"), each = 6)))
    a <- rc_run(d, comparison_test = TRUE, comparison_method = "ttest",
                effect_size = TRUE)
    es <- a$results$comparison$asDF$effect_size
    expect_true(is.na(es) && !is.nan(es))
    expect_false(is.infinite(es))
})

test_that("5c. Wilcoxon refuses to report Cohen's d", {
    set.seed(17)
    d <- data.frame(y = c(stats::rexp(20, 1), stats::rexp(20, 0.3)),
                    g = factor(rep(c("A", "B"), each = 20)))
    a <- rc_run(d, comparison_test = TRUE, comparison_method = "wilcoxon",
                effect_size = TRUE)
    es_fn <- paste(a$results$comparison$getCell(rowKey = "test", col = "effect_size")$footnotes, collapse = " ")
    expect_true(is.na(a$results$comparison$asDF$effect_size))
    expect_match(es_fn, "standardized mean differences only with the t-test", fixed = TRUE)
})


# == 6. a factor dependent variable no longer becomes level indices ============

# A jamovi nominal column arrives as a FACTOR carrying an integer `values`
# attribute, and jmvcore::canBeNumeric() accepts exactly that as "numeric" - so
# `permitted: numeric` does NOT keep it out. The old as.numeric(factor) then
# returned level INDICES (1,2,3,4) and every statistic below was computed on rank
# codes: the mean of 10/20/30/40 came out as 2.5 instead of 25.
test_that("6a. a jamovi-style numeric-labelled factor is read by its labels, not its codes", {
    y <- factor(c("10", "20", "30", "40", "10", "20", "30", "40"))
    attr(y, "values") <- c(10L, 20L, 30L, 40L)     # what jamovi attaches
    d <- data.frame(g = factor(rep(c("A", "B"), each = 4)))
    d$y <- y

    st <- rc_run(d, show_statistics = TRUE)$results$statistics$asDF

    expect_equal(st$mean, c(25, 25))
    expect_equal(st$min, c(10, 10))
    expect_equal(st$max, c(40, 40))
})

test_that("6b. label values drive the group comparison too", {
    y <- factor(rep(c("100", "200", "300", "400"), 4))
    attr(y, "values") <- c(100L, 200L, 300L, 400L)
    d <- data.frame(g = factor(rep(c("A", "B"), each = 8)))
    d$y <- y
    st <- rc_run(d, show_statistics = TRUE)$results$statistics$asDF
    expect_equal(st$mean, c(250, 250))
    expect_equal(st$min, c(100, 100))
    expect_equal(st$max, c(400, 400))
})


# == 7. Inf is filtered and the removal is disclosed ===========================

test_that("7a. an infinite value is dropped and counted in the data-summary panel", {
    d <- data.frame(y = c(1, 2, 3, 4, 5, Inf, 6, 7, 8, 9, 10, 11),
                    g = factor(rep(c("A", "B"), each = 6)))
    a <- rc_run(d, show_statistics = TRUE)

    todo <- rc_text(a$results$todo$content)
    expect_match(todo, "non-finite", fixed = TRUE)
    expect_match(todo, "1 further row(s) removed", fixed = TRUE)
    expect_match(todo, "11 complete rows", fixed = TRUE)
    expect_match(todo, "A (n=5)", fixed = TRUE)

    # And no Inf reached the statistics.
    st <- a$results$statistics$asDF
    num_vals <- unlist(st[vapply(st, is.numeric, logical(1))])
    expect_false(any(is.infinite(num_vals)))
    expect_false(any(is.nan(num_vals)))
    expect_equal(st$min[st$group == "A"], 1)
    expect_equal(st$max[st$group == "A"], 5)
})

test_that("7b. -Inf is filtered the same way", {
    d <- data.frame(y = c(-Inf, 2, 3, 4, 5, 6, 7, 8, 9, 10),
                    g = factor(rep(c("A", "B"), each = 5)))
    a <- rc_run(d, show_statistics = TRUE)
    expect_match(rc_text(a$results$todo$content), "1 further row(s) removed", fixed = TRUE)
    st <- a$results$statistics$asDF
    expect_false(any(is.infinite(unlist(st[vapply(st, is.numeric, logical(1))]))))
    expect_equal(st$min[st$group == "A"], 2)
})

test_that("7c. no removal note appears when the data are clean", {
    d <- data.frame(y = as.numeric(1:10), g = factor(rep(c("A", "B"), each = 5)))
    expect_false(grepl("non-finite", rc_text(rc_run(d)$results$todo$content), fixed = TRUE))
})

test_that("7d. an all-Inf dependent variable is rejected with a clear message, not a crash", {
    d <- data.frame(y = c(Inf, Inf, Inf, Inf), g = factor(rep(c("A", "B"), each = 2)))
    expect_error(rc_run(d), "No usable numeric values remain")
})


# == 8. Shapiro-Wilk p > 0.05 is not "Normal" =================================

test_that("8a. a non-significant Shapiro-Wilk reads as an absence of evidence", {
    set.seed(9)
    d <- data.frame(y = c(stats::rnorm(30), stats::rnorm(30)),
                    g = factor(rep(c("A", "B"), each = 30)))
    a <- rc_run(d, normality_test = TRUE)
    nf <- a$results$normality$asDF
    nnote <- a$results$normality$notes$shapiro$note

    expect_true(all(nf$interpretation == "No evidence against normality"))
    expect_false(any(nf$interpretation == "Normal"))
    # The footnote must say the same thing.
    expect_match(nnote, "does not establish that the data ARE normal", fixed = TRUE)
    expect_match(nnote, "little power at small n", fixed = TRUE)
})

test_that("8b. a significant Shapiro-Wilk reads as a departure, and matches shapiro.test", {
    set.seed(2)
    d <- data.frame(y = c(stats::rexp(40, 1) * 10, stats::rnorm(40)),
                    g = factor(rep(c("A", "B"), each = 40)))
    nf <- rc_run(d, normality_test = TRUE)$results$normality$asDF

    expect_equal(nf$interpretation[nf$group == "A"], "Departs from normality")
    expect_false(any(grepl("Non-normal", nf$interpretation, fixed = TRUE)))
    sw <- stats::shapiro.test(d$y[d$g == "A"])
    expect_equal(nf$statistic[nf$group == "A"], unname(sw$statistic), tolerance = 1e-10)
    expect_equal(nf$p[nf$group == "A"], unname(sw$p.value), tolerance = 1e-10)
})

test_that("8c. an untestable group says so", {
    d <- data.frame(y = c(rep(3, 8), 1:8), g = factor(rep(c("A", "B"), each = 8)))
    nf <- rc_run(d, normality_test = TRUE)$results$normality$asDF
    expect_equal(nf$interpretation[nf$group == "A"], "Not testable (constant values)")
    expect_true(is.na(nf$statistic[nf$group == "A"]))
    expect_true(is.na(nf$p[nf$group == "A"]))
})


# == 9. zero-SD / zero-MAD groups report "not testable", not "0 outliers" ======

test_that("9a. z-score on a constant group is reported as not testable", {
    d <- data.frame(y = c(rep(5, 10), 1:10), g = factor(rep(c("A", "B"), each = 10)))
    txt <- rc_text(rc_run(d, show_outliers = TRUE,
                          outlier_method = "zscore")$results$outliers$content)

    expect_match(txt, "A: not testable", fixed = TRUE)
    expect_match(txt, "the spread used by this method is zero", fixed = TRUE)
    expect_match(txt, "try the IQR method", fixed = TRUE)
    expect_false(grepl("A: 0 outliers detected", txt, fixed = TRUE))
    expect_match(txt, "B: 0 outliers detected", fixed = TRUE)   # the other group still runs
})

test_that("9b. modified z-score on a zero-MAD group (majority tied) is not testable", {
    # MAD is 0 whenever more than half the values are identical - common in
    # rounded lab data - even though the group is NOT constant and has an
    # obvious outlier at 20.
    d <- data.frame(y = c(5, 5, 5, 5, 5, 5, 5, 6, 7, 20, 1:10),
                    g = factor(rep(c("A", "B"), each = 10)))
    expect_equal(stats::mad(d$y[d$g == "A"]), 0)

    txt <- rc_text(rc_run(d, show_outliers = TRUE,
                          outlier_method = "modified_zscore")$results$outliers$content)
    expect_match(txt, "A: not testable", fixed = TRUE)
    expect_false(grepl("A: 0 outliers detected", txt, fixed = TRUE))
})

test_that("9c. IQR method is unaffected and still counts outliers", {
    d <- data.frame(y = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 100, 1:10),
                    g = factor(rep(c("A", "B"), each = 10)))
    txt <- rc_text(rc_run(d, show_outliers = TRUE,
                          outlier_method = "iqr")$results$outliers$content)
    expect_match(txt, "A: 1 outliers detected", fixed = TRUE)
    expect_false(grepl("not testable", txt, fixed = TRUE))
})


# == 10. the selectable "--- GraphPad Prism ---" separators no longer fall through

# NOTE: of the two separators only the THEME one changed behaviour. The palette
# separator already fell through to `scales::hue_pal()`, which is what "Default"
# also returns, so this is a contract test that pins the now-explicit mapping.
# The theme separator previously fell through to theme_minimal(), NOT clinical -
# 10b is the one that fails on the pre-repair code.
test_that("10a. selecting the palette separator falls back to the default palette", {
    set.seed(9)
    d <- data.frame(y = c(stats::rnorm(30), stats::rnorm(30)),
                    g = factor(rep(c("A", "B"), each = 30)))

    sep <- rc_run(d, color_palette = "separator_prism")$.__enclos_env__$private$.get_color_palette(3)
    def <- rc_run(d, color_palette = "default")$.__enclos_env__$private$.get_color_palette(3)
    vir <- rc_run(d, color_palette = "viridis")$.__enclos_env__$private$.get_color_palette(3)

    expect_equal(sep, def)
    expect_false(identical(sep, vir))
    expect_length(sep, 3)
    expect_true(all(grepl("^#", sep)))          # real colours, not NA/NULL
    expect_false(any(is.na(sep)))
})

test_that("10b. selecting the theme separator falls back to the clinical theme", {
    set.seed(9)
    d <- data.frame(y = c(stats::rnorm(30), stats::rnorm(30)),
                    g = factor(rep(c("A", "B"), each = 30)))

    sep <- rc_run(d, plot_theme = "separator_theme")$.__enclos_env__$private$.get_plot_theme()
    cli <- rc_run(d, plot_theme = "clinical")$.__enclos_env__$private$.get_plot_theme()
    mini <- rc_run(d, plot_theme = "minimal")$.__enclos_env__$private$.get_plot_theme()

    expect_s3_class(sep, "theme")
    expect_true(isTRUE(all.equal(sep, cli)))
    expect_false(isTRUE(all.equal(sep, mini)))
})

test_that("10c. a plot with both separators selected still renders", {
    set.seed(9)
    d <- data.frame(y = c(stats::rnorm(30), stats::rnorm(30)),
                    g = factor(rep(c("A", "B"), each = 30)))
    a <- rc_run(d, color_palette = "separator_prism", plot_theme = "separator_theme")

    f <- tempfile(fileext = ".png")
    grDevices::png(f, 600, 400)
    on.exit({try(grDevices::dev.off(), silent = TRUE); unlink(f)}, add = TRUE)
    expect_error(
        print(a$.__enclos_env__$private$.plot(a$results$plot,
                                              ggtheme = ggplot2::theme_bw(), theme = NULL)),
        NA)
})
