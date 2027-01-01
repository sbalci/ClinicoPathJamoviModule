# Regression tests for the 2026-11-28 jjstatsplot module audit (jjhistostats).
hs_txt <- function(h) gsub("\\s+", " ", gsub("<[^>]*>", " ", h))
hs_subtitle <- function(res) {
    f <- tempfile(fileext = ".png"); res$plot$saveAs(f)
    s <- ggplot2::last_plot()$labels$subtitle
    if (is.null(s)) return("")
    gsub("\\s+", " ", paste(deparse(s), collapse = ""))
}
hs_age <- function() { set.seed(51); data.frame(age = round(rnorm(500, 60, 10), 1)) }

test_that("a clinical preset does not switch on a one-sample test against 0", {
    for (pr in c("lab_values", "biomarkers", "patient_chars", "pathology_scores")) {
        res <- jjhistostats(data = hs_age(), dep = "age", clinicalPreset = pr)
        sub <- hs_subtitle(res)
        expect_false(grepl("italic(p)", sub, fixed = TRUE), info = pr)
    }
})

test_that("an underflowed p-value is printed as a bound, not as 2.23e-308", {
    for (ty in c("parametric", "nonparametric")) {
        res <- jjhistostats(data = hs_age(), dep = "age", typestatistics = ty, resultssubtitle = TRUE)
        sub <- hs_subtitle(res)
        expect_false(grepl("e-308", sub, fixed = TRUE), info = ty)
        expect_match(sub, 'italic(p) < "2.2e-16"', fixed = TRUE, info = ty)
    }
})

test_that("a constant variable is not called guaranteed significant", {
    res <- jjhistostats(data = data.frame(x = rep(5, 30)), dep = "x", resultssubtitle = TRUE)
    expect_false(grepl("guaranteed to be significant", hs_txt(.native_notice_text(res)), fixed = TRUE))
})

test_that("the preset events file no longer sets the subtitle or the test value", {
    js <- paste(readLines(testthat::test_path("..", "..", "jamovi", "js", "jjhistostats.events.js")), collapse = "\n")
    expect_false(grepl("ui.resultssubtitle.setValue(true)", js, fixed = TRUE))
    expect_false(grepl("ui.testValue.setValue(0)", js, fixed = TRUE))
})
