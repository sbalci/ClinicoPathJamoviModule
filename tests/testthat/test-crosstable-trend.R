# Cochran-Armitage test for trend in crosstable (option trendTest).

library(testthat)

.ctt_package <- if (file.exists(file.path("..", "..", "DESCRIPTION"))) {
    unname(read.dcf(file.path("..", "..", "DESCRIPTION"), fields = "Package")[1L, 1L])
} else testthat::testing_package()
if (!nzchar(.ctt_package)) stop("No package context for these tests")
crosstable <- get("crosstable", envir = asNamespace(.ctt_package), inherits = FALSE)

# Site counts behind Figure 3 of doi:10.1016/j.humpath.2026.106341: 0/21, 4/102, 3/64, 5/63, 2/24.
trend_data <- function(k = c(0, 4, 3, 5, 2), n = c(21, 102, 64, 63, 24)) {
    data.frame(
        site = factor(rep(seq_along(n), n), ordered = TRUE),
        btc = factor(unlist(Map(function(a, b) rep(c("Yes", "No"), c(a, b - a)), k, n)),
                     levels = c("No", "Yes")))
}
# do.call(): a bare symbol here would be read as the name of a column
trend_run <- function(data, vars = "btc", group = "site", ...)
    suppressWarnings(do.call(crosstable, list(data = data, vars = vars, group = group, trendTest = TRUE, ...)))
trend_note <- function(res)
    paste(vapply(res$trendTable$notes, function(n) n$note, character(1)), collapse = " ")
# Cochran (1954) / Armitage (1955), written out, so that the oracle is not the function under test.
trend_oracle <- function(k, n, s = seq_along(n)) {
    N <- sum(n); p <- sum(k) / N
    sum(s * (k - n * p))^2 / (p * (1 - p) * (sum(n * s^2) - sum(n * s)^2 / N))
}

test_that("the trend test matches the Cochran-Armitage formula in every style", {
    chi <- trend_oracle(c(0, 4, 3, 5, 2), c(21, 102, 64, 63, 24))
    expect_equal(round(pchisq(chi, 1, lower.tail = FALSE), 4), 0.1001)
    for (sty in c("arsenal", "finalfit", "gtsummary", "nejm", "lancet", "hmisc")) {
        tab <- trend_run(trend_data(), sty = sty)$trendTable$asDF
        expect_equal(tab$statistic, chi, tolerance = 1e-8, info = sty)
        expect_equal(tab$p, pchisq(chi, 1, lower.tail = FALSE), tolerance = 1e-8, info = sty)
        expect_equal(as.numeric(tab$df), 1, info = sty)
        expect_identical(as.character(tab$level), "Yes", info = sty)
        expect_identical(as.character(tab$direction), "increasing", info = sty)
    }
})

test_that("direction follows the counted category", {
    n <- rep(40, 4)
    down <- trend_run(trend_data(c(30, 20, 10, 5), n))$trendTable$asDF
    expect_identical(as.character(down$direction), "decreasing")
    expect_lt(down$p, 0.001)
    flat <- trend_run(trend_data(rep(10, 4), n))$trendTable$asDF
    expect_identical(as.character(flat$direction), "none")
    expect_equal(flat$p, 1)
    # U-shaped: the groups differ, without a linear trend
    u <- trend_run(trend_data(c(30, 5, 5, 30), n))$trendTable$asDF
    expect_identical(as.character(u$direction), "none")
    expect_equal(u$p, 1)
})

test_that("an unordered or two-level grouping variable gives no test, and says why", {
    d <- trend_data()
    d$site <- factor(d$site, ordered = FALSE)
    res <- trend_run(d)
    expect_true(is.na(suppressWarnings(as.numeric(res$trendTable$asDF$p))))
    expect_match(trend_note(res), "Ordinal")

    res <- trend_run(trend_data(c(5, 10), c(30, 30)))
    expect_true(is.na(suppressWarnings(as.numeric(res$trendTable$asDF$p))))
    expect_match(trend_note(res), "at least three groups")
})

test_that("only two-category variables are tested, and coded 0/1 columns count", {
    d <- trend_data()
    set.seed(1)
    d$age <- rnorm(nrow(d), 60, 10)
    d$grade <- factor(rep_len(c("G1", "G2", "G3"), nrow(d)))
    d$`Event (0/1)` <- as.integer(d$btc == "Yes")
    res <- trend_run(d, vars = c("btc", "age", "grade", "Event (0/1)"))
    tab <- res$trendTable$asDF
    p <- suppressWarnings(as.numeric(tab$p))
    expect_identical(as.character(tab$variable), c("btc", "age", "grade", "Event (0/1)"))
    expect_identical(is.na(p), c(FALSE, TRUE, TRUE, FALSE))
    expect_equal(p[4], p[1])
    expect_identical(as.character(tab$level)[4], "1")
    expect_match(trend_note(res), "exactly two categories")
    expect_match(trend_note(res), "not adjusted")
})

test_that("a group without data keeps the distance between the others", {
    k <- c(4, 0, 9, 14); n <- c(30, 30, 30, 30)
    d <- trend_data(k, n)
    d$btc[d$site == 2] <- NA
    tab <- trend_run(d)$trendTable$asDF
    expect_equal(tab$statistic, trend_oracle(k[-2], n[-2], c(1, 3, 4)), tolerance = 1e-8)
})

test_that("missing values are left out of the variable they belong to", {
    d <- trend_data(c(5, 10, 15), c(40, 40, 40))
    d$btc[c(1, 50, 120)] <- NA
    d$site[2] <- NA
    used <- d[!is.na(d$site) & !is.na(d$btc), ]
    k <- as.numeric(table(used$site, used$btc)[, "Yes"])
    tab <- trend_run(d)$trendTable$asDF
    expect_equal(tab$statistic, trend_oracle(k, as.numeric(table(used$site))), tolerance = 1e-8)
})

test_that("sparse tables carry a caution and full tables do not", {
    expect_match(trend_note(trend_run(trend_data())), "approximate")
    expect_no_match(trend_note(trend_run(trend_data(c(10, 15, 20), c(50, 50, 50)))), "approximate")
})

test_that("the table is off by default and the option is last in the signature", {
    res <- suppressWarnings(crosstable(data = trend_data(), vars = "btc", group = "site"))
    expect_false(res$trendTable$visible)
    expect_equal(res$trendTable$rowCount, 0)
    expect_identical(utils::tail(names(formals(crosstable)), 1), "trendTest")
})
