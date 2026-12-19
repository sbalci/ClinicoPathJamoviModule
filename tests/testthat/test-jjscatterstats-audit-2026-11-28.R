# Regression tests for the 2026-11-28 jjstatsplot module audit (jjscatterstats).
sc_txt <- function(h) gsub("\\s+", " ", gsub("<[^>]*>", " ", h))

test_that("a non-significant correlation is not described as an association", {
    set.seed(12)
    repeat {
        d <- data.frame(x = rnorm(12)); d$y <- 0.5 * d$x + rnorm(12)
        ct <- cor.test(d$x, d$y)
        if (ct$p.value > 0.05 && abs(ct$estimate) >= 0.3) break
    }
    res <- jjscatterstats(data = d, dep = "x", group = "y", showSummary = TRUE)
    txt <- sc_txt(res$summary$content)
    expect_match(txt, "but the result is not statistically significant", fixed = TRUE)
    expect_false(grepl("This indicates a", txt, fixed = TRUE))
})

test_that("a significant correlation keeps its strength sentence", {
    set.seed(13)
    d <- data.frame(x = rnorm(60)); d$y <- 0.8 * d$x + rnorm(60, sd = 0.5)
    res <- jjscatterstats(data = d, dep = "x", group = "y", showSummary = TRUE)
    txt <- sc_txt(res$summary$content)
    expect_match(txt, "This indicates a", fixed = TRUE)
    expect_false(grepl("not statistically significant", txt, fixed = TRUE))
})

test_that("plot titles with several placeholders carry no stray dollar sign", {
    set.seed(14)
    d <- data.frame(a = rnorm(30), b = rnorm(30), g = factor(rep(c("u", "v"), 15)))
    res <- jjscatterstats(data = d, dep = "a", group = "b", grvar = "g")
    expect_equal(res$plot2$title, "a vs b by g")
    expect_equal(res$plot$title, "a vs b")
})

test_that("an unrecognized color falls back to the default and is reported", {
    set.seed(15)
    d <- data.frame(a = rnorm(30), b = rnorm(30))
    res <- jjscatterstats(data = d, dep = "a", group = "b", smoothlinecolor = "notacolour",
                          xsidefill = "#12345")
    f <- tempfile(fileext = ".png"); grDevices::png(f)
    expect_no_error(print(res$plot))
    grDevices::dev.off()
    w <- sc_txt(.native_notice_text(res))
    expect_match(w, "Color not recognized", fixed = TRUE)
    expect_match(w, "'notacolour'", fixed = TRUE)
    expect_match(w, "'#12345'", fixed = TRUE)
})
