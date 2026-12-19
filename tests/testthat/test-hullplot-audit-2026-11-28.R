# Regression tests for the 2026-11-28 jjstatsplot module audit (hullplot).
hp_txt <- function(h) gsub("\\s+", " ", gsub("<[^>]*>", " ", h))
hp_data <- function() {
    set.seed(61)
    data.frame(x = c(rnorm(40, 0), rnorm(40, 3)), y = c(rnorm(40, 0), rnorm(40, 2)),
               g = factor(rep(c("A", "B"), each = 40)))
}
hp_plot <- function(res) {
    f <- tempfile(fileext = ".png"); grDevices::png(f, 600, 450); on.exit(grDevices::dev.off())
    print(res$plot); ggplot2::last_plot()
}

test_that("hulls are a rounded offset (radius = expand), so no miter spikes", {
    for (e in c(0, 0.05, 0.1)) {
        p <- hp_plot(hullplot(data = hp_data(), x_var = "x", y_var = "y", group_var = "g", hull_expand = e))
        hull <- Filter(function(l) inherits(l$geom, "GeomMarkHull"), p$layers)[[1]]
        expect_equal(as.numeric(hull$geom_params$radius), e, info = e)
        expect_equal(as.numeric(hull$geom_params$expand), e, info = e)
    }
})

test_that("axis margins grow with the hull padding, more on y for a wide plot", {
    p0 <- hp_plot(hullplot(data = hp_data(), x_var = "x", y_var = "y", group_var = "g", hull_expand = 0))
    p1 <- hp_plot(hullplot(data = hp_data(), x_var = "x", y_var = "y", group_var = "g", hull_expand = 0.1))
    mx <- function(p, ax) p$scales$get_scales(ax)$expand[1]
    expect_equal(mx(p0, "x"), 0.05)
    expect_equal(mx(p1, "x"), 0.05 + 0.1 / 0.8)
    expect_gt(mx(p1, "y"), mx(p1, "x"))
})

test_that("the guide does not read hull overlap as similarity or separation as difference", {
    res <- hullplot(data = hp_data(), x_var = "x", y_var = "y", group_var = "g",
                    show_interpretation = TRUE)
    txt <- hp_txt(res$interpretation$content)
    expect_false(grepl("Overlapping hulls indicate similar characteristics", txt, fixed = TRUE))
    expect_false(grepl("Distinct hulls suggest clear group differences", txt, fixed = TRUE))
    expect_match(txt, "one outlying observation can create overlap", fixed = TRUE)
})

test_that("a clean run shows no notice, and the welcome panel is cleared with non-empty markup", {
    res <- hullplot(data = hp_data(), x_var = "x", y_var = "y", group_var = "g")
    expect_length(.native_notices(res), 0L)
    # the jamovi client skips an empty Html update, so "" would leave the old text on screen
    expect_true(nzchar(res$todo$content))
})
