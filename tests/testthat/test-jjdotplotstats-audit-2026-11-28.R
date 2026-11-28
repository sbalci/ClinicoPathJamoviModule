# Regression tests for the 2026-11-28 jjstatsplot module audit (jjdotplotstats).
dp_txt <- function(h) gsub("\\s+", " ", gsub("<[^>]*>", " ", h))
dp_subtitle <- function(res) {
    f <- tempfile(fileext = ".png"); res$plot$saveAs(f)
    gsub("\\s+", " ", paste(deparse(ggplot2::last_plot()$labels$subtitle), collapse = ""))
}
dp_data <- function() {
    set.seed(9); g <- factor(rep(c("A", "B", "C"), each = 30))
    repeat { y <- rnorm(90) + 0.7 * (g == "C"); p <- kruskal.test(y ~ g)$p.value; if (p > 0.001 && p < 0.005) break }
    data.frame(g, y, s = factor(rep(c("x", "y"), 45)))
}

test_that("a p-value between 1e-4 and 0.005 is not printed as 0.00", {
    d <- dp_data()
    res <- jjdotplotstats(data = d, dep = "y", group = "g", typestatistics = "nonparametric",
                          resultssubtitle = TRUE, showexplanation = TRUE)
    expect_match(dp_subtitle(res), 'italic(p) == "1.80e-03"', fixed = TRUE)
    expect_match(dp_txt(res$explanation$content), "p = 1.80e-03 (statistically significant", fixed = TRUE)
    expect_false(grepl("p = 0.00 ", dp_txt(res$explanation$content), fixed = TRUE))
})

test_that("the Bayes explanation states the prior the subtitle uses", {
    res <- jjdotplotstats(data = dp_data(), dep = "y", group = "g", typestatistics = "bayes",
                          resultssubtitle = TRUE, showexplanation = TRUE)
    expect_match(dp_txt(res$explanation$content), "standardized effects (r = 0.707)", fixed = TRUE)
    expect_match(dp_subtitle(res), '"JZS" == "0.71"', fixed = TRUE)
})

test_that("plot titles with several placeholders carry no stray dollar sign", {
    res <- jjdotplotstats(data = dp_data(), dep = "y", group = "g", grvar = "s")
    expect_equal(res$plot2$title, "y - g by s")
    expect_equal(res$plot$title, "y - g")
})

test_that("the SD of a one-observation group is reported as not estimable", {
    set.seed(3)
    d1 <- data.frame(g = factor(c("A", rep("B", 9))), y = c(1, rnorm(9)))
    res <- jjdotplotstats(data = d1, dep = "y", group = "g", typestatistics = "parametric", showexplanation = TRUE)
    expect_match(dp_txt(res$explanation$content), "A (n = 1, mean = 1.00, SD = not estimable)", fixed = TRUE)
})
