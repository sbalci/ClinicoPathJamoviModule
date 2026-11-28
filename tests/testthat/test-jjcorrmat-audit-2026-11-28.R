# Regression tests for the 2026-11-28 jjstatsplot module audit (jjcorrmat).
cm_txt <- function(h) gsub("\\s+", " ", gsub("<[^>]*>", " ", h))
cm_ordinal <- function(codes, levels_codes = sort(unique(codes)), ordered = TRUE) {
    f <- factor(codes, levels = levels_codes, ordered = ordered)
    attr(f, "values") <- as.integer(levels_codes)   # how jamovi delivers an integer column
    f
}

test_that("an ordinal integer column is correlated on its codes, not rejected", {
    set.seed(31)
    grade <- sample(1:3, 80, TRUE)
    d <- data.frame(ki67 = grade * 10 + rnorm(80, sd = 6), age = rnorm(80, 60, 8))
    d$Grade <- cm_ordinal(grade)
    res <- jjcorrmat(data = d, dep = c("ki67", "age", "Grade"), typestatistics = "nonparametric")
    tb <- res$table$asDF
    row <- tb[(tb$var1 == "ki67" & tb$var2 == "Grade") | (tb$var1 == "Grade" & tb$var2 == "ki67"), ]
    expect_equal(nrow(row), 1L)
    expect_equal(row$r, unname(suppressWarnings(cor.test(d$ki67, grade, method = "spearman"))$estimate),
                 tolerance = 1e-6)
})

test_that("a nominal integer column is still rejected as categorical", {
    set.seed(32)
    d <- data.frame(a = rnorm(40), b = rnorm(40))
    d$Site <- cm_ordinal(sample(1:4, 40, TRUE), ordered = FALSE)
    expect_error(jjcorrmat(data = d, dep = c("a", "b", "Site")), "categorical: Site", fixed = TRUE)
})

test_that("failures name the variable that causes them", {
    set.seed(33)
    d <- data.frame(a = rnorm(30), b = rnorm(30), empty = NA_real_)
    expect_error(jjcorrmat(data = d, dep = c("a", "b", "empty")),
                 "Most missing values are in: empty", fixed = TRUE)
    expect_error(jjcorrmat(data = data.frame(a = c(1, 2), b = c(3, 5)), dep = c("a", "b")),
                 "fewer than 3 non-missing values: a, b", fixed = TRUE)
    # pairwise handling does not need complete rows
    res <- jjcorrmat(data = d, dep = c("a", "b", "empty"), naHandling = "pairwise")
    expect_s3_class(res, "jjcorrmatResults")
})

test_that("partial correlation text does not claim causal or complete adjustment", {
    set.seed(34)
    d <- data.frame(a = rnorm(50), b = rnorm(50), c = rnorm(50))
    res <- jjcorrmat(data = d, dep = c("a", "b", "c"), partial = TRUE)
    txt <- paste(vapply(c("explanations", "interpretation"), function(it)
        if (it %in% res$itemNames) cm_txt(res[[it]]$content) else "", ""), collapse = " ")
    expect_false(grepl("remove the influence of confounding", txt, fixed = TRUE))
    expect_false(grepl("suggest a direct relationship", txt, fixed = TRUE))
})
