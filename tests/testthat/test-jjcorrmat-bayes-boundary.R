test_that("Bayesian correlation matrix does not report certainty at a computational boundary", {
    # The second variable is almost, but not exactly, an affine copy of the first.
    data <- data.frame(x = 1:8, near = 1:8 + c(rep(0, 7), 1e-6),
                       y = c(3, 0, 5, 8, 2, 1, 9, 4))
    expect_lt(stats::cor(data$x, data$near), 1)
    expect_error(
        jjcorrmat(data, dep = c("x", "near"), typestatistics = "bayes"),
        "No Bayesian correlation could be estimated for perfectly or nearly collinear pairs",
        fixed = TRUE
    )

    result <- suppressMessages(jjcorrmat(
        data, dep = c("x", "near", "y"), typestatistics = "bayes"
    ))
    table <- result$table$asDF
    boundary <- table[table$var2 == "near", ]
    expect_true(all(is.na(boundary[c("r", "cred_low", "cred_high", "bf")])))
    available <- table[table$var1 == "x" & table$var2 == "y", ]
    bayes_factor <- BayesFactor::correlationBF(y = data$y, x = data$x, rscale = 0.707)
    expect_equal(available$bf, exp(bayes_factor@bayesFactor$bf[1]), tolerance = 1e-9)
    expect_true(all(is.finite(c(available$r, available$cred_low, available$cred_high))))
    # library-audit 2026-12-05 jjstatsplot [MEDIUM] DONE: jjcorrmat warnings now emit via native jmvcore::Notice
    notices_txt <- paste(vapply(
        Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), result$items),
        function(it) as.character(it$content), character(1)
    ), collapse = "\n")
    expect_match(notices_txt,
                 "Bayesian estimates are unavailable for perfectly or nearly collinear pairs",
                 fixed = TRUE)
})
