# Unit tests for the private methods of jjridges, run against the REAL class.
#
# History: until 2026-12-18 this file hand-built a fake `self` as a plain list and rebound the
# private methods onto it. It never executed (it opened with library(ClinicoPathJamoviModule),
# the repository name), and once that was fixed the mock could not follow the R6 class, so all
# twelve tests were skipped. They are rewritten here on jjridgesClass$new(), the pattern of
# test-jjridges-release-review.R. Expected numbers come from an independent calculation
# (stats::t.test, wilcox.test, p.adjust, WRS2::yuen, plain mean/sd), not from the method's own
# output.

rj_new <- function(data, ...) {
    a <- jjridgesClass$new(options = jjridgesOptions$new(...), data = data)
    a$init()
    a
}
rj_private <- function(a) a$.__enclos_env__$private
rj_iris <- function(...) rj_new(datasets::iris, x_var = "Sepal.Length", y_var = "Species", ...)
rj_error <- function(expr) tryCatch({ force(expr); NA_character_ }, error = function(e) conditionMessage(e))

# 80 rows: two groups (y), crossed with a two-level fill and a two-level facet, 10 per cell
rj_strata <- function() {
    set.seed(20261218)
    data.frame(
        x     = rnorm(80, mean = rep(c(0, 1, 2, 3, 1, 2, 3, 4), each = 10)),
        y     = factor(rep(c("G1", "G2"), each = 40)),
        fill  = factor(rep(rep(c("F1", "F2"), each = 20), times = 2)),
        facet = factor(rep(rep(c("S1", "S2"), each = 10), times = 4))
    )
}


test_that("jjridgesClass initializes correctly", {
    # Only the grouping variable chosen: the welcome panel is shown and nothing is computed.
    # (jmvcore cannot build an analysis with NO variable at all outside jamovi, so one is given.)
    waiting <- rj_new(datasets::iris, y_var = "Species")
    expect_true(waiting$results$instructions$visible)
    expect_match(waiting$results$instructions$content, "Ridge Plot Instructions", fixed = TRUE)
    waiting$run()
    expect_identical(waiting$results$statistics$rowCount, 0)

    ready <- rj_iris()
    expect_false(ready$results$instructions$visible)
    kinds <- vapply(c("instructions", "plot", "statistics", "tests", "interpretation",
                      "clinicalSummary", "reportSummary", "aboutPanel", "assumptionsPanel"),
                    function(nm) class(ready$results[[nm]])[1], character(1))
    expect_identical(unname(kinds[c("plot", "statistics", "tests")]), c("Image", "Table", "Table"))
    expect_true(all(kinds[setdiff(names(kinds), c("plot", "statistics", "tests"))] == "Html"))
})


test_that("data preparation (.prepareData) works correctly", {
    pd <- rj_private(rj_iris())$.prepareData(emit_notices = FALSE)
    expect_s3_class(pd, "data.frame")
    expect_named(pd, c("x", "y"))
    expect_identical(nrow(pd), nrow(datasets::iris))
    expect_true(is.numeric(pd$x))
    expect_true(is.factor(pd$y))
    expect_equal(pd$x, datasets::iris$Sepal.Length)

    d <- rj_strata()
    pd2 <- rj_private(rj_new(d, x_var = "x", y_var = "y", fill_var = "fill", facet_var = "facet"))$
        .prepareData(emit_notices = FALSE)
    expect_named(pd2, c("x", "y", "fill", "facet"))
    expect_true(is.factor(pd2$fill) && is.factor(pd2$facet))

    # missing and infinite values are dropped, and a level left with no rows goes with them
    bad <- data.frame(x = c(1, 2, NA, Inf, 5, 6, 7), y = factor(c("A", "A", "A", "B", "B", NA, "C")))
    bad$x[7] <- NA                      # "C" loses its only row
    pd3 <- rj_private(rj_new(bad, x_var = "x", y_var = "y"))$.prepareData(emit_notices = FALSE)
    expect_equal(pd3$x, c(1, 2, 5))
    expect_identical(levels(pd3$y), c("A", "B"))
})


test_that("input validation (.validateInputs) works correctly", {
    iris <- datasets::iris
    expect_match(rj_error(rj_private(rj_new(iris, y_var = "Species"))$.validateInputs()),
                 "Please select a continuous variable for X", fixed = TRUE)
    expect_match(rj_error(rj_private(rj_new(iris, x_var = "Sepal.Length"))$.validateInputs()),
                 "Please select a grouping variable for Y", fixed = TRUE)
    expect_match(rj_error(rj_private(rj_new(iris[0, ], x_var = "Sepal.Length", y_var = "Species"))$
                              .validateInputs()),
                 "No data available for analysis", fixed = TRUE)
    # a grouping variable that is numeric is refused, not silently converted
    expect_match(rj_error(rj_private(rj_new(iris, x_var = "Sepal.Length", y_var = "Sepal.Width"))$
                              .validateInputs()),
                 "Y variable should be categorical", fixed = TRUE)

    # valid input: no warning
    expect_length(rj_private(rj_iris())$.validateInputs(), 0)

    # too few distinct X values to draw a density
    flat <- data.frame(v = rep(c(1, 2), 10), g = factor(rep(c("A", "B"), each = 10)))
    expect_match(rj_private(rj_new(flat, x_var = "v", y_var = "g"))$.validateInputs(),
                 "very few unique values", fixed = TRUE)
})


test_that("data validation (.validateData) works correctly", {
    p <- rj_private(rj_iris())
    two <- factor(rep(c("A", "B"), each = 40))

    expect_match(rj_error(p$.validateData(data.frame(x = 1:10, y = factor(rep("A", 10))))),
                 "At least 2 groups required", fixed = TRUE)
    expect_match(rj_error(p$.validateData(data.frame(x = numeric(0), y = factor(character(0))))),
                 "No valid data available", fixed = TRUE)

    # clean, well-sized data: nothing to say
    clean <- data.frame(x = c(seq(1, 5, length.out = 40), seq(2, 6, length.out = 40)), y = two)
    expect_length(p$.validateData(clean), 0)

    # fewer than 10 rows in total
    expect_match(p$.validateData(data.frame(x = 1:6, y = factor(rep(c("A", "B"), each = 3)))),
                 "Sample size (n=6) is below recommended minimum of 10", fixed = TRUE)

    # a group with fewer than 3 observations is named
    small <- p$.validateData(data.frame(x = 1:12, y = factor(c(rep("A", 10), rep("B", 2)))))
    expect_true(any(grepl("fewer than 3 observations", small, fixed = TRUE) &
                        grepl(": B", small, fixed = TRUE)))

    # 3 of 40 values per group lie more than 3 SD from their own group mean (7.5% > 5%)
    spike <- c(seq(-1, 1, length.out = 37), 100, 100, 100)
    z <- abs((spike - mean(spike)) / stats::sd(spike))
    expect_identical(sum(z > 3), 3L)                       # the fixture does what it claims
    out <- p$.validateData(data.frame(x = c(spike, spike + 5), y = two))
    expect_true(any(grepl("within-group extreme outliers detected (7.5%)", out, fixed = TRUE)))

    # two well-separated but clean groups are NOT outliers of each other
    apart <- data.frame(x = c(seq(0, 1, length.out = 40), seq(100, 101, length.out = 40)), y = two)
    expect_false(any(grepl("outliers", p$.validateData(apart), fixed = TRUE)))

    # one strongly right-skewed group is named; the symmetric one is not
    skewed <- stats::qlnorm(stats::ppoints(40), sdlog = 1.5)
    sk <- p$.validateData(data.frame(x = c(skewed, seq(1, 5, length.out = 40)), y = two))
    expect_true(any(grepl("high skewness detected (A)", sk, fixed = TRUE)))
})


test_that("statistical summary (.generateStatistics) works correctly", {
    a <- rj_iris()
    p <- rj_private(a)
    pd <- p$.prepareData(emit_notices = FALSE)
    p$.generateStatistics(pd)
    tab <- a$results$statistics$asDF

    expect_identical(as.character(tab$group), levels(datasets::iris$Species))
    by <- split(datasets::iris$Sepal.Length, datasets::iris$Species)
    expect_equal(tab$n, unname(lengths(by)))
    expect_equal(tab$mean, unname(vapply(by, mean, numeric(1))))
    expect_equal(tab$sd, unname(vapply(by, stats::sd, numeric(1))))
    expect_equal(tab$median, unname(vapply(by, stats::median, numeric(1))))
    expect_equal(tab$q1, unname(vapply(by, stats::quantile, numeric(1), probs = 0.25)))
    expect_equal(tab$max, unname(vapply(by, max, numeric(1))))

    # a second pass replaces the rows; it used to append a full set each time
    p$.generateStatistics(pd)
    expect_identical(a$results$statistics$rowCount, 3)

    # with a fill variable there is one row per group x fill cell, labelled "group [fill]"
    d <- rj_strata()
    af <- rj_new(d, x_var = "x", y_var = "y", fill_var = "fill")
    pf <- rj_private(af)
    pf$.generateStatistics(pf$.prepareData(emit_notices = FALSE))
    tf <- af$results$statistics$asDF
    expect_identical(as.character(tf$group), c("G1 [F1]", "G1 [F2]", "G2 [F1]", "G2 [F2]"))
    expect_equal(tf$mean[1], mean(d$x[d$y == "G1" & d$fill == "F1"]))
})


test_that("effect size calculations (.calculateEffectSizeWithCI) work correctly", {
    set.seed(42)
    lo <- rnorm(30, mean = 0, sd = 1)
    hi <- rnorm(30, mean = 1, sd = 1)
    d <- data.frame(v = c(lo, hi), g = factor(rep(c("A", "B"), each = 30)))
    est <- function(ty) rj_private(rj_new(d, x_var = "v", y_var = "g", effsize_type = ty))$
        .calculateEffectSizeWithCI(lo, hi)

    for (ty in c("d", "g", "cliff_delta", "hodges_lehmann")) {
        r <- est(ty)
        expect_true(is.finite(r$effect_size), info = ty)
        expect_lt(r$effect_size, 0)                 # first group is the lower one
        expect_lt(r$ci_lower, r$effect_size)
        expect_gt(r$ci_upper, r$effect_size)
    }
    # definitions, computed here
    expect_equal(est("d")$effect_size,
                 (mean(lo) - mean(hi)) / sqrt((stats::var(lo) + stats::var(hi)) / 2))
    expect_equal(est("cliff_delta")$effect_size, mean(outer(lo, hi, ">")) - mean(outer(lo, hi, "<")))
    expect_equal(est("hodges_lehmann")$effect_size, stats::median(as.vector(outer(lo, hi, "-"))))
    # Hedges' g shrinks Cohen's d towards zero
    expect_lt(abs(est("g")$effect_size), abs(est("d")$effect_size))
    # swapping the groups flips the sign and nothing else
    swapped <- rj_private(rj_new(d, x_var = "v", y_var = "g", effsize_type = "d"))$
        .calculateEffectSizeWithCI(hi, lo)
    expect_equal(swapped$effect_size, -est("d")$effect_size)
})


test_that("p-value adjustment (.adjustPValues) works correctly", {
    pv <- c(0.01, 0.05, 0.1, 0.001)
    adj <- function(method, x) rj_private(rj_iris(p_adjust_method = method))$.adjustPValues(x)

    expect_identical(adj("none", pv), pv)
    for (m in c("bonferroni", "holm", "fdr"))
        expect_equal(adj(m, pv), stats::p.adjust(pv, method = m), info = m)

    # a missing p-value keeps its place and does not count as a comparison
    with_na <- adj("bonferroni", c(0.01, NA, 0.05))
    expect_true(is.na(with_na[2]))
    expect_equal(with_na[c(1, 3)], stats::p.adjust(c(0.01, 0.05), method = "bonferroni"))
    expect_true(all(is.na(adj("holm", c(NA_real_, NA_real_)))))
})


test_that("statistical tests (.performSingleTest) work correctly", {
    set.seed(1)
    x1 <- rnorm(30, mean = 0, sd = 1)
    x2 <- rnorm(30, mean = 1, sd = 1)
    d <- data.frame(v = c(x1, x2), g = factor(rep(c("G1", "G2"), each = 30)))
    one <- function(ty, ...) rj_private(rj_new(d, x_var = "v", y_var = "g", test_type = ty))$
        .performSingleTest(x1, x2, "G1", "G2", ...)

    welch <- stats::t.test(x1, x2, var.equal = FALSE)
    par <- one("parametric")
    expect_identical(par$test_method, "Welch t-test")
    expect_identical(par$comparison, "G1 vs G2")
    expect_equal(unname(par$statistic), unname(welch$statistic))
    expect_equal(par$p_value, welch$p.value)
    expect_equal(c(par$ci_lower, par$ci_upper), as.numeric(welch$conf.int))

    wil <- stats::wilcox.test(x1, x2, conf.int = TRUE)
    non <- one("nonparametric")
    expect_identical(non$test_method, "Wilcoxon")
    expect_equal(unname(non$statistic), unname(wil$statistic))
    expect_equal(non$p_value, wil$p.value)

    # the stratum is appended to the comparison label
    expect_identical(one("parametric", "facet=S1")$comparison, "G1 vs G2 (facet=S1)")

    skip_if_not_installed("WRS2")
    yuen <- WRS2::yuen(v ~ g, data = d)
    rob <- one("robust")
    expect_identical(rob$test_method, "Yuen (robust)")
    expect_equal(rob$p_value, yuen$p.value)
    expect_equal(abs(rob$statistic), abs(as.numeric(yuen$test)))

    skip_if_not_installed("BayesFactor")
    bay <- one("bayes")
    expect_identical(bay$test_method, "Bayesian t-test (BF10)")  # 1.2.1 release review: label names BF10
    expect_true(is.na(bay$p_value))                 # a Bayes factor has no p-value
    bf <- BayesFactor::extractBF(BayesFactor::ttestBF(x = x1, y = x2))$bf
    expect_equal(bay$statistic, bf, tolerance = 1e-6)
})


test_that(".generateTests works with and without stratification", {
    # the strata are named for the user's variables, so give them names of their own
    d <- rj_strata()
    names(d)[names(d) == "fill"] <- "arm"
    names(d)[names(d) == "facet"] <- "site"
    tests_of <- function(...) {
        a <- rj_new(d, x_var = "x", y_var = "y", show_stats = TRUE, test_type = "parametric",
                    p_adjust_method = "none", effsize_type = "d", ...)
        p <- rj_private(a)
        p$.generateTests(p$.prepareData(emit_notices = FALSE))
        a$results$tests$asDF
    }
    welch_p <- function(rows) stats::t.test(rows$x[rows$y == "G1"], rows$x[rows$y == "G2"])$p.value

    plain <- tests_of()
    expect_identical(nrow(plain), 1L)
    expect_identical(as.character(plain$comparison), "G1 vs G2")
    expect_equal(plain$p_value, welch_p(d))

    by_site <- tests_of(facet_var = "site")
    expect_identical(as.character(by_site$comparison),
                     c("G1 vs G2 (site=S1)", "G1 vs G2 (site=S2)"))
    expect_equal(by_site$p_value, c(welch_p(d[d$site == "S1", ]), welch_p(d[d$site == "S2", ])))

    # one comparison per facet x fill cell, facet named first, in factor-level order
    by_both <- tests_of(fill_var = "arm", facet_var = "site")
    expect_identical(as.character(by_both$comparison),
                     c("G1 vs G2 (site=S1 / arm=F1)", "G1 vs G2 (site=S1 / arm=F2)",
                       "G1 vs G2 (site=S2 / arm=F1)", "G1 vs G2 (site=S2 / arm=F2)"))
    expect_equal(by_both$p_value[2], welch_p(d[d$site == "S1" & d$arm == "F2", ]))
})


test_that("plot creation (.createPlot) returns a ggplot object", {
    skip_if_not_installed("ggridges")
    geoms <- list()
    for (pt in c("ridgeline", "density_ridges", "density_ridges_gradient", "histogram_ridges",
                 "violin_ridges")) {
        p <- rj_private(rj_iris(plot_type = pt))
        g <- suppressMessages(p$.createPlot(p$.prepareData(emit_notices = FALSE)))
        expect_s3_class(g, "ggplot")
        built <- suppressMessages(suppressWarnings(ggplot2::ggplot_build(g)))
        # every plot type draws all three groups from all 150 rows
        expect_identical(nrow(g$data), 150L, info = pt)
        expect_gt(nrow(built$data[[1]]), 0)
        geoms[[pt]] <- class(g$layers[[1]]$geom)[1]
    }
    # the plot type is not ignored: a violin and a density ridge are different layers
    expect_false(identical(geoms[["violin_ridges"]], geoms[["density_ridges"]]))
})


test_that(".applyClinicalPreset applies overrides correctly", {
    preset <- function(ps, ...) {
        p <- rj_private(rj_iris(clinicalPreset = ps, ...))
        p$.applyClinicalPreset(emit_notices = FALSE)
        p
    }

    # density_ridges is already the default plot type, so only the changed options are recorded
    bio <- preset("biomarker_distribution")
    expect_null(bio$overrides$plot_type)
    expect_identical(bio$.option("plot_type"), "density_ridges")
    expect_true(bio$overrides$add_boxplot)
    expect_identical(bio$overrides$theme_style, "theme_pubr")
    expect_identical(bio$.option("p_adjust_method"), "fdr")

    trt <- preset("treatment_response")
    expect_identical(trt$overrides$plot_type, "violin_ridges")
    expect_true(trt$overrides$show_stats)
    expect_identical(trt$overrides$effsize_type, "cliff_delta")
    expect_identical(trt$.option("p_adjust_method"), "bonferroni")

    # a value the user changed is kept; the preset fills only options still at their default
    kept <- preset("treatment_response", plot_type = "histogram_ridges", effsize_type = "g")
    expect_identical(kept$.option("plot_type"), "histogram_ridges")
    expect_identical(kept$.option("effsize_type"), "g")
    expect_identical(kept$.option("test_type"), "nonparametric")

    expect_length(preset("custom")$overrides, 0)
})


test_that(".option helper respects overrides", {
    p <- rj_private(rj_iris(scale = 1.5))
    expect_identical(p$.option("plot_type"), "density_ridges")

    p$overrides <- list(plot_type = "density_ridges_gradient")
    expect_identical(p$.option("plot_type"), "density_ridges_gradient")
    expect_identical(p$.option("scale"), 1.5)             # no override: the user's option
    expect_null(p$.option("non_existent_option"))
})
