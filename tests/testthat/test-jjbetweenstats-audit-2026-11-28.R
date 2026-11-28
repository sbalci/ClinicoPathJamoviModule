# Regression tests for the 2026-11-28 jjstatsplot module audit (jjbetweenstats).
bw_txt <- function(h) gsub("\\s+", " ", gsub("<[^>]*>", " ", h))
bw_data <- function() {
    set.seed(5); g <- factor(rep(c("A", "B"), each = 30))
    repeat { y1 <- rnorm(60) + 0.55 * (g == "B"); if (t.test(y1 ~ g)$p.value > 0.026 && t.test(y1 ~ g)$p.value < 0.045) break }
    data.frame(g, y1, y2 = rnorm(60))
}

test_that("the copy-ready verdict honours the multiple-endpoint correction", {
    d <- bw_data()
    p_raw <- c(t.test(y1 ~ g, d)$p.value, t.test(y2 ~ g, d)$p.value)
    for (m in c("bonferroni", "holm", "fdr")) {
        res <- jjbetweenstats(data = d, dep = c("y1", "y2"), group = "g", resultssubtitle = TRUE, showexplanations = TRUE,
                              multiEndpointCorrection = m)
        rep_txt <- bw_txt(res$report$content)
        p_adj <- stats::p.adjust(p_raw, method = c(bonferroni = "bonferroni", holm = "holm", fdr = "BH")[[m]])
        y1_sig <- p_adj[1] < 0.05
        expect_equal(grepl("showed a statistically significant difference in y1", rep_txt, fixed = TRUE), y1_sig)
        expect_match(rep_txt, sprintf("-adjusted p = %.3f", p_adj[1]), fixed = TRUE)
        expect_match(rep_txt, "adjustment of the p-values across the 2 dependent variables", fixed = TRUE)
    }
    # Bonferroni over two endpoints moves p = 0.03 above alpha
    res <- jjbetweenstats(data = d, dep = c("y1", "y2"), group = "g", resultssubtitle = TRUE, showexplanations = TRUE,
                          multiEndpointCorrection = "bonferroni")
    expect_match(bw_txt(res$report$content), "showed no statistically significant difference in y1", fixed = TRUE)
})

test_that("without a correction the verdict uses the raw p-value", {
    d <- bw_data()
    res <- jjbetweenstats(data = d, dep = c("y1", "y2"), group = "g", resultssubtitle = TRUE, showexplanations = TRUE,
                          multiEndpointCorrection = "none")
    rep_txt <- bw_txt(res$report$content)
    expect_match(rep_txt, "showed a statistically significant difference in y1", fixed = TRUE)
    expect_false(grepl("-adjusted p =", rep_txt, fixed = TRUE))
})

test_that("a single endpoint is never adjusted", {
    d <- bw_data()
    res <- jjbetweenstats(data = d, dep = "y1", group = "g", resultssubtitle = TRUE, showexplanations = TRUE,
                          multiEndpointCorrection = "bonferroni")
    expect_false(grepl("-adjusted p =", bw_txt(res$report$content), fixed = TRUE))
})
