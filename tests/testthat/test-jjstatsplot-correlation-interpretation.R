correlation_interpretation_namespace <- local({
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) {
        read.dcf(description, fields = "Package")[1L, 1L]
    } else {
        testthat::testing_package()
    }
    asNamespace(package)
})

correlation_interpretation_run <- function(name, data, ...) {
    lookup <- function(suffix) {
        get(paste0(name, suffix), envir = correlation_interpretation_namespace, inherits = FALSE)
    }
    analysis <- lookup("Class")$new(options = lookup("Options")$new(...), data = data)
    suppressMessages({
        analysis$init()
        analysis$run()
    })
    analysis
}

correlation_interpretation_fixture <- function(n, r) {
    x <- seq(-1, 1, length.out = n)
    x <- x / stats::sd(x)
    quadratic <- x^2 - mean(x^2)
    quadratic <- quadratic / stats::sd(quadratic)
    data.frame(x, y = r * x + sqrt(1 - r^2) * quadratic)
}

test_that("Scatter describes the two-sided Bayes factor separately from posterior direction", {
    data <- correlation_interpretation_fixture(30, 0.58)
    reference <- function(y) {
        model <- BayesFactor::correlationBF(data$x, y, rscale = 0.707)
        as.numeric(BayesFactor::extractBF(model)$bf)
    }
    expect_equal(reference(data$y), reference(-data$y))
    for (direction in c(1, -1)) {
        reflected <- transform(data, y = direction * y)
        analysis <- correlation_interpretation_run(
            "jjscatterstats", reflected, dep = "x", group = "y",
            typestatistics = "bayes", showSummary = TRUE)
        summary <- analysis$results$summary$content
        expect_match(summary, "evidence for a correlation under the two-sided alternative", fixed = TRUE)
        expect_false(grepl("evidence for a (positive|negative) association", summary))
        expect_identical(grepl("posterior median r = -", summary, fixed = TRUE), direction < 0)
    }
})

test_that("Scatter and Matrix retain p-value precision at the significance threshold", {
    for (p in c(0.0499, 0.0501)) {
        n <- 12L
        t <- stats::qt(p / 2, n - 2L, lower.tail = FALSE)
        data <- correlation_interpretation_fixture(n, t / sqrt(t^2 + n - 2L))
        reference <- stats::cor.test(data$x, data$y)
        expect_equal(reference$p.value, p, tolerance = 1e-14)
        expect_gt(reference$conf.int[1L], 0)
        scatter <- correlation_interpretation_run(
            "jjscatterstats", data, dep = "x", group = "y", showSummary = TRUE, k = 2)
        scatter_text <- scatter$results$summary$content
        expect_match(scatter_text, paste0("p = ", p), fixed = TRUE)
        expect_identical(grepl("not statistically significant", scatter_text, fixed = TRUE), p > 0.05)
        expect_false(grepl("compatible with no association", scatter_text, fixed = TRUE))
        if (p > 0.05)
            expect_match(scatter_text, "under the p-value criterion", fixed = TRUE)

        private <- scatter$.__enclos_env__$private
        stats <- private$.computeCorrStats(data$x, data$y, conf_level = 0.95)
        subtitle <- paste(deparse(private$.buildPlotmathExpr(stats, digits = 2L)), collapse = " ")
        subtitle <- gsub("[[:space:]]+", " ", subtitle)
        expect_match(subtitle, paste0('italic(p) == "', p), fixed = TRUE)

        matrix <- correlation_interpretation_run(
            "jjcorrmat", data, dep = c("x", "y"), showexplanations = TRUE)
        matrix_text <- matrix$results$interpretation$content
        expect_match(matrix_text, paste0("adjusted p = ", p), fixed = TRUE)
        expect_identical(grepl("not statistically significant", matrix_text, fixed = TRUE), p > 0.05)
    }
})

test_that("Horizontal Box-Violin reports the exact side of its p-value threshold", {
    x <- sin(seq_len(15))
    y <- cos(seq_len(15))
    scale <- sqrt(stats::var(x) / length(x) + stats::var(y) / length(y))
    df <- stats::t.test(x, y)$parameter
    for (p in c(0.0499, 0.0501)) {
        shift <- scale * stats::qt(p / 2, df, lower.tail = FALSE)
        observations <- data.frame(response = c(x - mean(x), y - mean(y) + shift),
                                   group = factor(rep(c("A", "B"), each = length(x))))
        expect_equal(stats::t.test(response ~ group, data = observations)$p.value, p,
                     tolerance = 1e-12)
        fit <- correlation_interpretation_run(
            "jjdotplotstats", observations, dep = "response", group = "group",
            resultssubtitle = TRUE, showexplanation = TRUE, k = 2)
        explanation <- fit$results$explanation$content
        expect_match(explanation, paste0("p = ", p), fixed = TRUE)
        expect_identical(grepl("not statistically significant", explanation, fixed = TRUE), p > 0.05)
    }
})

test_that("Correlation Matrix separates association evidence from clinical importance", {
    data <- correlation_interpretation_fixture(50, 0.58)
    analysis <- correlation_interpretation_run(
        "jjcorrmat", data, dep = c("x", "y"), showexplanations = TRUE)
    text <- analysis$results$interpretation$content
    expect_match(text, "moderate positive association", fixed = TRUE)
    expect_match(text, "Clinical importance depends on the outcome", fixed = TRUE)
    expect_false(grepl("suggests a meaningful association", text, fixed = TRUE))
})
