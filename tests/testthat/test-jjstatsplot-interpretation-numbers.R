test_that("arc diagram reports small nonzero weights consistently", {
    data <- data.frame(source = c("a", "a", "a", "b"), target = c("b", "c", "d", "c"),
                       weight = c(3e-10, 2e-10, 1e-10, 1e-10))
    plots <- jjarcdiagram(data, source = "source", target = "target", weight = "weight",
                         showStats = TRUE, showSummary = TRUE)
    expect_equal(plots$networkStats$getCell(rowKey = "weighted", col = "value")$value, 6e-10)
    expect_match(plots$networkInterpretation$content, "(6e-10 weighted strength)", fixed = TRUE)
    expect_match(plots$reportSentence$content, "with a weighted strength of 6e-10", fixed = TRUE)
})

test_that("scatter plots explain omitted intervals and tied-rank inference accurately", {
    small <- jjscatterstats(data.frame(x = 1:3, y = c(3, 2, 4)), dep = "x", group = "y",
                            showSummary = TRUE)
    expect_match(small$summary$content, "confidence interval unavailable", fixed = TRUE)
    expect_false(grepl("not defined at the boundary", small$summary$content, fixed = TRUE))

    d <- data.frame(x = rep(c(0, 1), c(9, 1)), y = rep(c(0, 2), c(9, 1)))
    tied <- jjscatterstats(d, dep = "x", group = "y", typestatistics = "nonparametric",
                          showSummary = TRUE)
    expect_match(tied$summary$content, "p = 0.100", fixed = TRUE)
    # library-audit 2026-12-05 jjstatsplot [MEDIUM] DONE: jjscatterstats warnings now emit via native jmvcore::Notice
    tied_notices <- paste(vapply(
        Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), tied$items),
        function(it) as.character(it$content), character(1)
    ), collapse = "\n")
    expect_match(tied_notices, "exact permutation p-value", fixed = TRUE)
    expect_false(grepl("Student-t approximation", tied_notices, fixed = TRUE))
})
