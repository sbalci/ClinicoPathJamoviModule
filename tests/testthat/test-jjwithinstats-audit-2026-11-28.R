# Regression tests for the 2026-11-28 jjstatsplot module audit (jjwithinstats).
jw_txt <- function(h) gsub("\\s+", " ", gsub("<[^>]*>", " ", h))
jw_subtitle <- function(res) {
    f <- tempfile(fileext = ".png"); res$plot$saveAs(f)
    gsub("\\s+", " ", paste(deparse(ggplot2::last_plot()$labels$subtitle), collapse = ""))
}

test_that("identical measurements draw no NA or spurious subtitle and say why", {
    set.seed(41)
    x <- round(rnorm(40, 50, 10), 1)
    d <- data.frame(pre = x, post = x)
    for (ty in c("parametric", "nonparametric")) {
        res <- jjwithinstats(data = d, dep1 = "pre", dep2 = "post", typestatistics = ty,
                             resultssubtitle = TRUE)
        sub <- jw_subtitle(res)
        expect_false(grepl("NA", sub, fixed = TRUE), info = ty)
        expect_false(grepl("1.00, CI", sub, fixed = TRUE), info = ty)
        msgs <- paste(jw_txt(res$todo$content), jw_txt(.native_notice_text(res)))
        expect_match(msgs, "No within-subject change", fixed = TRUE)
    }
})

test_that("real paired change still gets its subtitle", {
    set.seed(42)
    x <- rnorm(40, 50, 10)
    d <- data.frame(pre = x, post = x + rnorm(40, 3, 2))
    res <- jjwithinstats(data = d, dep1 = "pre", dep2 = "post", resultssubtitle = TRUE)
    expect_match(jw_subtitle(res), "italic(\"t\")", fixed = TRUE)
    expect_false(grepl("No within-subject change",
                       paste(jw_txt(res$todo$content), jw_txt(.native_notice_text(res))), fixed = TRUE))
})

test_that("fewer than 3 complete subjects is refused once, with the counts", {
    d <- data.frame(pre = c(1, 2, NA, 4), post = c(2, NA, 3, 5))
    expect_error(jjwithinstats(data = d, dep1 = "pre", dep2 = "post"),
                 "2 of 4 subjects are complete (50% have a missing measurement)", fixed = TRUE)
})
