test_that("robust partial intervals condition on the same controls as the coefficient", {
    data <- withr::with_seed(918L, {
        n <- 50L
        z <- stats::rnorm(n)
        x <- z + stats::rnorm(n)
        y <- x / 3 + z + stats::rnorm(n)
        data.frame(x, y, z, sparse = c(rep(0, n - 1L), 1))
    })
    seed <- 20250101L

    # An independent residual-regression oracle controls for z after Winsorization.
    # The sparse variable is constant after clipping and cannot enter the fit.
    partial_r <- function(d) {
        winsor <- function(v) {
            trim <- floor(0.2 * length(v))
            limits <- sort(v)[c(trim + 1L, length(v) - trim)]
            pmax(limits[1L], pmin(v, limits[2L]))
        }
        w <- as.data.frame(lapply(d[c("x", "y", "z")], winsor))
        stats::cor(stats::residuals(stats::lm(x ~ z, data = w)),
                   stats::residuals(stats::lm(y ~ z, data = w)))
    }
    draws <- withr::with_seed(seed, {
        n <- nrow(data)
        replicate(599L, partial_r(data[sample.int(n, replace = TRUE), ]))
    })
    alpha <- 1 - 0.95
    confidence_limits <- sort(draws)[c(floor(alpha / 2 * length(draws) + 0.5),
                                     length(draws) - floor(alpha / 2 * length(draws) + 0.5) + 1L)]

    for (variables in list(c("x", "y", "z", "sparse"), c("sparse", "x", "y", "z"))) {
        result <- do.call(jjcorrmat, list(data = data, dep = variables, partial = TRUE,
                                          typestatistics = "robust", bayesseed = seed, conflevel = 0.95))
        correlations <- result$table$asDF
        pair <- correlations[correlations$var1 == "x" & correlations$var2 == "y", ]
        expect_equal(pair$n, nrow(data))
        expect_equal(pair$r, partial_r(data), tolerance = 1e-10)
        expect_equal(c(pair$conf_low, pair$conf_high), confidence_limits, tolerance = 1e-10)
        expect_true(all(is.na(correlations$r[correlations$var1 == "sparse" |
                                             correlations$var2 == "sparse"])))
    }
})
