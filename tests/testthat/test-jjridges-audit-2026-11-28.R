# Regression tests for the 2026-11-28 jjstatsplot module audit (jjridges).
jr_data <- function() {
    set.seed(11)
    data.frame(v = c(rnorm(30, 10), rnorm(30, 11), rnorm(30, 12)),
               g = factor(rep(c("A", "B", "C"), each = 30)))
}

test_that("a clinical preset fills defaults but keeps a value the user changed", {
    # biomarker_distribution sets test_type = nonparametric and effsize_type = cliff_delta.
    res_default <- jjridges(data = jr_data(), x_var = "v", y_var = "g",
                            clinicalPreset = "biomarker_distribution")
    expect_match(res_default$tests$asDF$method[1], "Wilcoxon", fixed = TRUE)

    res_edit <- jjridges(data = jr_data(), x_var = "v", y_var = "g",
                         clinicalPreset = "biomarker_distribution",
                         test_type = "robust", effsize_type = "hodges_lehmann")
    expect_match(res_edit$tests$asDF$method[1], "Yuen", fixed = TRUE)
    expect_equal(res_edit$tests$getColumn("effect_size")$title, "Hodges-Lehmann shift")
})

test_that("the effect-size column names the measure it holds", {
    titles <- c(d = "Cohen's d", g = "Hedges' g", cliff_delta = "Cliff's delta",
                hodges_lehmann = "Hodges-Lehmann shift")
    for (et in names(titles)) {
        tt <- if (et %in% c("cliff_delta", "hodges_lehmann")) "nonparametric" else "parametric"
        res <- jjridges(data = jr_data(), x_var = "v", y_var = "g", show_stats = TRUE,
                        test_type = tt, effsize_type = et)
        expect_equal(res$tests$getColumn("effect_size")$title, titles[[et]], info = et)
    }
})

test_that("the parametric test is labelled as Welch's", {
    res <- jjridges(data = jr_data(), x_var = "v", y_var = "g", show_stats = TRUE, test_type = "parametric")
    tb <- res$tests$asDF
    expect_equal(unique(tb$method), "Welch t-test")
    d <- jr_data()
    expect_equal(tb$statistic[1], unname(t.test(d$v[d$g == "A"], d$v[d$g == "B"])$statistic), tolerance = 1e-8)
})

test_that("plot, statistics and interpretation follow their declarative visibility", {
    res <- jjridges(data = jr_data(), x_var = "v", y_var = "g")
    expect_true(res$plot$visible)
    expect_true(res$statistics$visible)
    expect_false(res$interpretation$visible)   # opt-in
    expect_true(jjridges(data = jr_data(), x_var = "v", y_var = "g",
                         showInterpretation = TRUE)$interpretation$visible)
    expect_false(res$tests$visible)
})
