# Regression tests for the 2026-11-28 jjstatsplot module audit (linechart).
lc_draw <- function(res) {
    f <- tempfile(fileext = ".png"); grDevices::png(f); on.exit(grDevices::dev.off())
    print(res$plot); ggplot2::last_plot()
}
lc_line <- function(p) {
    i <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomLine"), logical(1)))[1]
    ggplot2::layer_data(p, i)
}
lc_long <- function() {
    set.seed(7)
    d <- data.frame(pid = rep(1:20, 4), visit = rep(c(0, 3, 6, 12), each = 20), arm = rep(c("A", "B"), 10))
    d$marker <- 50 + d$visit * ifelse(d$arm == "A", 1, -0.5) + rnorm(80, 0, 8)
    d
}

test_that("repeated X values draw the per-X mean, not a zigzag through raw rows", {
    long <- lc_long()
    res <- linechart(data = long, xvar = "visit", yvar = "marker")
    ld <- lc_line(lc_draw(res))
    expect_equal(nrow(ld), 4L)
    expect_equal(sort(ld$y), sort(aggregate(marker ~ visit, long, mean)$marker))
    expect_true(any(grepl("share the same X value", capture.output(print(res)), fixed = TRUE)))

    res_g <- linechart(data = long, xvar = "visit", yvar = "marker", groupby = "arm")
    expect_equal(nrow(lc_line(lc_draw(res_g))), 8L)
})

test_that("distinct X values still connect the observed values", {
    set.seed(1)
    one <- data.frame(t = 1:10, y = cumsum(rnorm(10)))
    res <- linechart(data = one, xvar = "t", yvar = "y")
    expect_equal(lc_line(lc_draw(res))$y, one$y)
    expect_false(any(grepl("share the same X value", capture.output(print(res)), fixed = TRUE)))
})

test_that("a chosen palette is not replaced by the jamovi theme", {
    long <- lc_long()
    for (pal in list(c("viridis", "#440154"), c("colorblind", "#E69F00"))) {
        res <- linechart(data = long, xvar = "visit", yvar = "marker", groupby = "arm", colorPalette = pal[1])
        expect_equal(toupper(lc_line(lc_draw(res))$colour[1]), pal[2])
    }
})

test_that("the default palette keeps jamovi's line colours", {
    long <- lc_long()
    res <- linechart(data = long, xvar = "visit", yvar = "marker", groupby = "arm")
    expect_equal(toupper(unique(lc_line(lc_draw(res))$colour)),
                 toupper(jmvcore::colorPalette(n = 2, pal = "jmv", type = "color")))
})

test_that("an all-missing Y is reported as missing, not as non-numeric", {
    expect_error(linechart(data = data.frame(t = 1:5, y = NA_real_), xvar = "t", yvar = "y"),
                 "no non-missing values")
})
