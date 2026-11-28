# Regression tests for the 2026-11-28 jjstatsplot module audit (jjpiestats).
pie_txt <- function(h) gsub("\\s+", " ", gsub("<[^>]*>", " ", h))
pie_subtitle <- function(res) {
    f <- tempfile(fileext = ".png"); res$plot2$saveAs(f)
    gsub("\\s+", " ", paste(deparse(ggplot2::last_plot()$labels$subtitle), collapse = ""))
}
pie_data <- function() {
    set.seed(21)
    data.frame(resp = factor(sample(c("Yes", "No"), 120, TRUE)),
               arm = factor(rep(c("A", "B", "C"), 40)))
}

test_that("a clinical preset does not override the user's options in the backend", {
    d <- pie_data()
    res <- jjpiestats(data = d, dep = "resp", group = "arm", clinicalpreset = "biomarker",
                      resultssubtitle = FALSE, label = "percentage")
    expect_true(is.null(pie_subtitle(res)) || identical(pie_subtitle(res), "NULL"))

    res_b <- jjpiestats(data = d, dep = "resp", group = "arm", clinicalpreset = "treatment",
                        typestatistics = "bayes", resultssubtitle = TRUE)
    expect_match(pie_subtitle(res_b), "BF", fixed = TRUE)
    expect_false(grepl("chi", pie_subtitle(res_b), fixed = TRUE))
})

test_that("the summary names the test that ran, not the type label", {
    d <- pie_data()
    for (ty in c("parametric", "nonparametric", "robust")) {
        res <- jjpiestats(data = d, dep = "resp", group = "arm", typestatistics = ty, showSummary = TRUE)
        expect_match(pie_txt(res$summary$content),
                     "Statistical method: Pearson's chi-squared test of independence", fixed = TRUE)
    }
    res1 <- jjpiestats(data = d, dep = "resp", showSummary = TRUE)
    expect_match(pie_txt(res1$summary$content), "goodness-of-fit", fixed = TRUE)
})

test_that("Cramer's V landmarks are scaled for tables larger than 2 x 2", {
    set.seed(22)
    d3 <- data.frame(y = factor(sample(c("L", "M", "H"), 150, TRUE)), g = factor(rep(c("A", "B", "C"), 50)))
    res <- jjpiestats(data = d3, dep = "y", group = "g", showInterpretation = TRUE)
    txt <- pie_txt(res$interpretation$content)
    expect_match(txt, sprintf("Small effect: V = %.2f", 0.1 / sqrt(2)), fixed = TRUE)
    expect_match(txt, "min(rows, columns) - 1 = 2", fixed = TRUE)

    res2 <- jjpiestats(data = pie_data()[pie_data()$arm != "C", ], dep = "resp", group = "arm",
                       showInterpretation = TRUE)
    expect_match(pie_txt(res2$interpretation$content), "Small effect: V = 0.10", fixed = TRUE)
})

test_that("the preset events file sets controls that exist in the options panel", {
    js <- readLines(testthat::test_path("..", "..", "jamovi", "js", "jjpiestats.events.js"))
    used <- unique(regmatches(js, regexpr("ui\\.[A-Za-z_]+", js)))
    opts <- vapply(yaml::read_yaml(testthat::test_path("..", "..", "jamovi", "jjpiestats.a.yaml"))$options,
                   `[[`, "", "name")
    expect_true(all(sub("^ui\\.", "", used) %in% opts))
})
