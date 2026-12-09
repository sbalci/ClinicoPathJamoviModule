release_comparison_namespace <- local({
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) {
        read.dcf(description, fields = "Package")[1L, 1L]
    } else {
        testthat::testing_package()
    }
    asNamespace(package)
})

release_comparison_run <- function(name, data, ...) {
    lookup <- function(suffix) {
        get(paste0(name, suffix), envir = release_comparison_namespace, inherits = FALSE)
    }
    analysis <- lookup("Class")$new(options = lookup("Options")$new(...), data = data)
    suppressMessages({
        analysis$init()
        analysis$run()
    })
    analysis
}

release_comparison_notices <- function(analysis) {
    items <- Filter(function(item) inherits(item, "Notice") && isTRUE(item$visible),
                    analysis$results$items)
    paste(vapply(items, function(item) item$content, character(1)), collapse = "\n")
}

release_comparison_render <- function(analysis, image, renderer) {
    plots <- list()
    capture <- function(plot) {
        if (is.data.frame(plot$data) && nrow(plot$data) > 0L)
            plots[[length(plots) + 1L]] <<- plot
    }
    suppressMessages(trace(
        "ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
        tracer = bquote(.(capture)(plot))))
    on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))), add = TRUE)
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    rendered <- suppressMessages(suppressWarnings(
        analysis$.__enclos_env__$private[[renderer]](
            analysis$results[[image]], ggplot2::theme_grey(), list(palette = "jmv"))))
    expect_true(rendered)
    plots
}

release_comparison_missing_data <- function(explicit) {
    x <- rep(seq_len(6), 4)
    strata <- rep(c("Alpha", "Beta", "NA", NA_character_), each = 6)
    g <- if (explicit) ordered(strata, exclude = NULL) else ordered(strata)
    attr(g, "values") <- seq_along(levels(g)) * 10L
    data.frame(x = x, y = x + sin(seq_along(x)), g = g)
}

test_that("scatter split removes actual missing levels and reports the pooled and split counts", {
    data <- release_comparison_missing_data(TRUE)
    analysis <- release_comparison_run(
        "jjscatterstats", data, dep = "x", group = "y", grvar = "g",
        resultssubtitle = TRUE, showSummary = TRUE, marginal = FALSE)
    notices <- release_comparison_notices(analysis)
    expect_match(notices, "Completed pooled Pearson correlation on 24 complete pairs", fixed = TRUE)
    expect_match(notices, "18 complete pairs across 3 groups", fixed = TRUE)
    expect_false(grepl("{split_n}", notices, fixed = TRUE))

    panels <- release_comparison_render(analysis, "plot2", ".plot2")
    groups <- vapply(panels, function(panel) as.character(panel$data$g[1L]), character(1))
    expect_equal(sort(groups, na.last = TRUE), c("Alpha", "Beta", "NA"))
    expect_true(all(vapply(panels, function(panel) nrow(panel$data) == 6, logical(1))))
    expect_true(anyNA(levels(data$g)))

    prepared <- analysis$.__enclos_env__$private$.prepData()
    expect_true(is.ordered(prepared$g))
    expect_identical(attr(prepared$g, "values"), c(10L, 20L, 30L))
    expect_identical(sum(is.na(prepared$g)), 6L)
})

test_that("Correlation Matrix uses the same split samples for actual and ordinary missing codes", {
    for (handling in c("listwise", "pairwise")) {
        fit <- function(explicit) {
            release_comparison_run(
                "jjcorrmat", release_comparison_missing_data(explicit), dep = c("x", "y"),
                grvar = "g", naHandling = handling, showexplanations = TRUE)
        }
        ordinary <- fit(FALSE)
        explicit <- fit(TRUE)
        expect_equal(explicit$results$table$asDF, ordinary$results$table$asDF)
        notices <- release_comparison_notices(explicit)
        expect_identical(notices, release_comparison_notices(ordinary))
        expect_match(notices, if (handling == "listwise") "18" else "6 row(s)", fixed = TRUE)
        explanation <- explicit$results$interpretation$content
        expect_identical(explanation, ordinary$results$interpretation$content)
        expect_length(gregexpr("<strong>NA</strong>", explanation, fixed = TRUE)[[1L]], 1L)
        expect_match(explanation, "<strong>NA</strong> (n = 6)", fixed = TRUE)
    }
})

test_that("Correlation Matrix uses the same magnitude labels and separates subgroup hypotheses", {
    make_group <- function(n, group) {
        x <- seq(-1, 1, length.out = n)
        x <- x / stats::sd(x)
        z <- x^2 - mean(x^2)
        z <- z / stats::sd(z)
        data.frame(x, y = 0.58 * x + sqrt(1 - 0.58^2) * z, g = group)
    }
    data <- rbind(make_group(8, "Small"), make_group(60, "Large"))
    data$g <- factor(data$g, levels = c("Small", "Large"))
    oracle <- lapply(split(data, data$g), function(sub) stats::cor.test(sub$x, sub$y))
    expect_equal(vapply(oracle, function(test) unname(test$estimate), numeric(1)),
                 c(Small = 0.58, Large = 0.58))
    expect_gt(oracle$Small$p.value, 0.05)
    expect_lt(oracle$Large$p.value, 0.05)

    grouped <- release_comparison_run(
        "jjcorrmat", data, dep = c("x", "y"), grvar = "g", showexplanations = TRUE)
    grouped_text <- grouped$results$interpretation$content
    expect_match(grouped_text, "<strong>Small</strong> (n = 8): 1 of 1 pairs moderate or stronger", fixed = TRUE)
    expect_match(grouped_text, "<strong>Large</strong> (n = 60): 1 of 1 pairs moderate or stronger", fixed = TRUE)
    expect_match(grouped_text, "direct between-group contrast", fixed = TRUE)

    pooled <- release_comparison_run(
        "jjcorrmat", data[data$g == "Large", ], dep = c("x", "y"), showexplanations = TRUE)
    expect_match(pooled$results$interpretation$content, "Moderate or stronger correlations", fixed = TRUE)
    expect_false(grepl("Strong correlations (", pooled$results$interpretation$content, fixed = TRUE))
})

test_that("Between-Groups keeps descriptive Welch panels when the omnibus test is undefined", {
    g <- factor(rep(c("A", "B", "C"), c(7, 8, 10)))
    y <- rep(c(0, 1, 2), c(7, 8, 10))
    y[g != "A"] <- y[g != "A"] + sin(seq_len(18))
    invalid <- data.frame(y, g, stratum = "Constant")
    valid <- data.frame(y = y + cos(seq_along(y)), g, stratum = "Varying")
    formula <- stats::as.formula("y ~ g")
    with_base_formula <- get("withBaseFormulaChar", envir = release_comparison_namespace,
                             inherits = FALSE)
    expect_false(is.finite(with_base_formula(stats::oneway.test(formula, invalid))$statistic))
    expect_true(is.finite(with_base_formula(stats::oneway.test(formula, valid))$statistic))

    fit <- function(data, ...) {
        release_comparison_run(
            "jjbetweenstats", data, dep = "y", group = "g", varequal = FALSE,
            showexplanations = TRUE, resultssubtitle = TRUE, ...)
    }
    failed <- fit(invalid)
    report <- failed$results$report$content
    expect_match(report, "Welch's ANOVA could not be estimated", fixed = TRUE)
    expect_false(grepl("Insert test statistics", report, fixed = TRUE))
    expect_false(grepl("statistical significance was evaluated", report, fixed = TRUE))
    descriptive <- release_comparison_render(failed, "plot", ".plot")
    expect_null(descriptive[[1L]]$labels$subtitle)
    expect_equal(nrow(descriptive[[1L]]$data), nrow(invalid))

    estimated <- fit(valid)
    expect_match(estimated$results$report$content, "was conducted", fixed = TRUE)
    expect_false(grepl("could not be estimated", estimated$results$report$content, fixed = TRUE))
    valid_plots <- release_comparison_render(estimated, "plot", ".plot")
    expect_match(paste(deparse(valid_plots[[1L]]$labels$subtitle), collapse = " "),
                 "Welch", fixed = TRUE)

    strata <- rbind(invalid, valid)
    strata$stratum <- factor(strata$stratum)
    split_fit <- fit(strata, grvar = "stratum")
    split_plots <- release_comparison_render(split_fit, "plot2", ".plot2")
    titles <- vapply(split_plots, function(plot) paste(plot$labels$title, collapse = ""), character(1))
    expect_setequal(titles, c("Constant", "Varying"))
    expect_null(split_plots[[match("Constant", titles)]]$labels$subtitle)
    expect_match(paste(deparse(split_plots[[match("Varying", titles)]]$labels$subtitle),
                       collapse = " "), "Welch", fixed = TRUE)

    mixed <- data.frame(undefined = invalid$y, estimable = valid$y, g = g)
    mixed_fit <- release_comparison_run(
        "jjbetweenstats", mixed, dep = c("undefined", "estimable"), group = "g",
        varequal = FALSE, showexplanations = TRUE, resultssubtitle = TRUE)
    mixed_report <- mixed_fit$results$report$content
    expect_match(mixed_report, "conducted to compare estimable across 3", fixed = TRUE)
    expect_match(mixed_report, "Welch's ANOVA could not be estimated for undefined", fixed = TRUE)

    fisher <- release_comparison_run(
        "jjbetweenstats", invalid, dep = "y", group = "g", varequal = TRUE,
        showexplanations = TRUE, resultssubtitle = TRUE)
    expect_match(fisher$results$report$content, "one-way ANOVA (Fisher)", fixed = TRUE)
    expect_false(grepl("could not be estimated", fisher$results$report$content, fixed = TRUE))

    welch_t <- fit(invalid[invalid$g != "C", ])
    expect_match(welch_t$results$report$content, "Welch's t-test", fixed = TRUE)
    expect_false(grepl("could not be estimated", welch_t$results$report$content, fixed = TRUE))
})
