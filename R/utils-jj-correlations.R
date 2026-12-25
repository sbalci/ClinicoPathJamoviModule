# The same split label must use the same random stream in both scatter analyses,
# regardless of panel order or whether the other panels can be estimated.
.jjCorrelationPanelSeed <- function(seed, label) {
    key <- paste0(seed, "|", as.character(label))
    h <- digest::digest(key, algo = "crc32", serialize = FALSE)
    as.integer(strtoi(substr(h, 1L, 7L), base = 16L)) + 1L
}

.jjWinsorize <- function(v, tr = 0.2) {
    n <- length(v)
    g <- floor(tr * n)
    if (g <= 0L) return(v)
    s <- sort(v)
    v[v < s[g + 1L]] <- s[g + 1L]
    v[v > s[n - g]] <- s[n - g]
    v
}

# Zero-order Spearman and Winsorized Pearson. The caller controls the seed.
# The matrix, dedicated scatter and automatic scatter all report these values.
.jjPairCorrelation <- function(self, x, y, type, conf_level = 0.95) {
    ok <- is.finite(x) & is.finite(y)
    x <- x[ok]
    y <- y[ok]
    n <- length(x)
    invalid <- list(valid = FALSE, type = type, n = n, conf_level = conf_level)
    if (n < 3L || length(unique(x)) < 2L || length(unique(y)) < 2L) return(invalid)
    ci <- c(NA_real_, NA_real_)

    if (identical(type, "nonparametric")) {
        rx <- rank(x)
        ry <- rank(y)
        # Test the ranks themselves. Near-perfect associations must not enter
        # the exact boundary calculation because of a floating-point tolerance.
        perfect <- all(rx == ry) || all(rx + ry == n + 1)
        rho <- stats::cor(rx, ry)
        if (perfect) {
            rho <- sign(rho)
            # Count the attainable extremes among distinct permutations of Y.
            # Only symmetric tie patterns can attain both signs with fixed margins.
            counts <- as.numeric(table(ry))
            extremes <- 1L + as.integer(identical(counts, rev(counts)))
            log_perms <- lfactorial(n) - sum(lfactorial(counts))
            pv <- min(1, extremes * exp(-log_perms))
        } else {
            exact <- !anyDuplicated(rx) && !anyDuplicated(ry) && n <= 1290L
            pv <- stats::cor.test(x, y, method = "spearman", exact = exact)$p.value
            if (n > 3L && abs(rho) < 1) {
                # Bonett & Wright (2000) standard error on the Fisher z scale.
                z <- stats::qnorm(1 - (1 - conf_level) / 2)
                se <- sqrt((1 + rho^2 / 2) / (n - 3))
                ci <- tanh(atanh(rho) + c(-1, 1) * z * se)
            }
        }
        return(list(
            valid = TRUE, type = type, method = .("Spearman correlation"),
            estimate = rho, statistic = (n^3 - n) * (1 - rho) / 6, df = NULL,
            p.value = as.numeric(pv), conf.low = ci[1L], conf.high = ci[2L],
            conf_level = conf_level, n = n
        ))
    }

    if (!identical(type, "robust")) return(invalid)
    xw <- .jjWinsorize(x)
    yw <- .jjWinsorize(y)
    collapsed <- c(length(unique(xw)) < 2L, length(unique(yw)) < 2L)
    if (any(collapsed)) {
        invalid$collapsed <- collapsed
        return(invalid)
    }
    rw <- stats::cor(xw, yw)
    # Wilcox (2012, section 9.3.2). The t statistic uses n - 2. Its
    # reference distribution uses the effective sample size after trimming.
    df <- n - 2 * floor(0.2 * n) - 2
    tw <- if (abs(rw) >= 1) sign(rw) * Inf else rw * sqrt((n - 2) / (1 - rw^2))
    pw <- 2 * stats::pt(-abs(tw), df = df)

    # Wilcox (2012, section 9.3.4). Resample pairs and Winsorize each draw.
    if (n > 3L && abs(rw) < 1 - 1e-15) {
        draws <- numeric(599L)
        for (i in seq_along(draws)) {
            idx <- sample.int(n, n, replace = TRUE)
            xb <- .jjWinsorize(x[idx])
            yb <- .jjWinsorize(y[idx])
            draws[i] <- if (length(unique(xb)) < 2L || length(unique(yb)) < 2L)
                NA_real_ else stats::cor(xb, yb)
        }
        draws <- sort(draws[is.finite(draws)])
        nb <- length(draws)
        if (nb >= 50L) {
            lo <- max(1L, as.integer(floor((1 - conf_level) * nb / 2 + 0.5)))
            ci <- draws[c(lo, nb - lo + 1L)]
        }
    }
    list(
        valid = TRUE, type = type, method = .("Winsorized Pearson correlation"),
        estimate = rw, statistic = tw, df = df, p.value = pw,
        conf.low = ci[1L], conf.high = ci[2L], conf_level = conf_level, n = n
    )
}
