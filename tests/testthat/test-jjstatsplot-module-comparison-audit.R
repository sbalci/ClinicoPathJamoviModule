module_comparison_namespace <- local({
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) {
        read.dcf(description, fields = "Package")[1L, 1L]
    } else {
        testthat::testing_package()
    }
    asNamespace(package)
})

module_comparison_run <- function(name, data, ...) {
    lookup <- function(suffix) {
        get(paste0(name, suffix), envir = module_comparison_namespace, inherits = FALSE)
    }
    analysis <- lookup("Class")$new(options = lookup("Options")$new(...), data = data)
    suppressMessages({
        analysis$init()
        analysis$run()
    })
    analysis
}

module_comparison_notices <- function(analysis) {
    items <- Filter(function(item) inherits(item, "Notice") && isTRUE(item$visible),
                    analysis$results$items)
    paste(vapply(items, function(item) item$content, character(1)), collapse = "\n")
}

module_comparison_render <- function(analysis, image, renderer) {
    plots <- list()
    capture <- function(plot) {
        if (is.data.frame(plot$data) && nrow(plot$data) > 0L)
            plots[[length(plots) + 1L]] <<- plot
    }
    suppressMessages(trace("ggplot_build", where = asNamespace("ggplot2"), print = FALSE,
                           tracer = bquote(.(capture)(plot))))
    on.exit(suppressMessages(untrace("ggplot_build", where = asNamespace("ggplot2"))), add = TRUE)
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    outcome <- suppressMessages(suppressWarnings(tryCatch(
        analysis$.__enclos_env__$private[[renderer]](
            analysis$results[[image]], ggplot2::theme_grey(), list(palette = "jmv")),
        error = identity)))
    list(outcome = outcome, plots = plots)
}

module_comparison_data <- function() {
    x <- rep(seq_len(12), 3)
    data.frame(x, y = sin(x) + x / 5 + rep(c(0, 0.25, 0.5), each = 12),
               g = factor(rep(c("Arm A", "Arm B", "Arm C"), each = 12)))
}

test_that("scatter reports zero complete pairs and skips all plot renderers", {
    data <- data.frame(x = c(1, 2, 3, NA, NA, NA), y = c(NA, NA, NA, 4, 5, 6),
                       g = factor(rep(c("First", "Second"), 3)))
    for (marginal in c(FALSE, TRUE)) {
        analysis <- module_comparison_run(
            "jjscatterstats", data, dep = "x", group = "y", grvar = "g", colorvar = "g",
            resultssubtitle = TRUE, addGGPubrPlot = TRUE, marginal = marginal)
        info <- module_comparison_notices(analysis)
        expect_match(info, "0 complete pairs", fixed = TRUE)
        expect_false(grepl("the plot below shows the points", info, fixed = TRUE))
        renderers <- c(plot = ".plot", plot2 = ".plot2", plot3 = ".plot3",
                       ggpubrPlot = ".plotGGPubr", ggpubrPlot2 = ".plotGGPubr2")
        for (image in names(renderers)) {
            rendered <- module_comparison_render(analysis, image, renderers[[image]])
            expect_false(rendered$outcome)
        }
    }
    valid <- module_comparison_run(
        "jjscatterstats", module_comparison_data(), dep = "x", group = "y", grvar = "g",
        marginal = TRUE, resultssubtitle = TRUE)
    expect_true(module_comparison_render(valid, "plot", ".plot")$outcome)
    expect_true(module_comparison_render(valid, "plot2", ".plot2")$outcome)
})

test_that("horizontal comparisons describe active inference and dependent multiple tests", {
    fit <- function(...) {
        module_comparison_run("jjdotplotstats", module_comparison_data(), dep = "y", group = "g", ...)
    }
    descriptive <- module_comparison_notices(fit(
        resultssubtitle = FALSE, showexplanation = FALSE, bfmessage = FALSE, pairwisedisplay = "none"))
    expect_match(descriptive, "Comparing 3 groups with N = 36 observations", fixed = TRUE)
    expect_false(grepl("using a parametric", descriptive, fixed = TRUE))

    inferential <- module_comparison_notices(fit(resultssubtitle = TRUE, pairwisedisplay = "none"))
    expect_match(inferential, "using a parametric", fixed = TRUE)

    adjusted <- module_comparison_notices(fit(pairwisedisplay = "all", padjustmethod = "holm"))
    expect_false(grepl("without any adjustment", adjusted, fixed = TRUE))
    unadjusted <- module_comparison_notices(fit(pairwisedisplay = "all", padjustmethod = "none"))
    expect_match(unadjusted, "3 comparisons", fixed = TRUE)
    expect_match(unadjusted, "share groups", fixed = TRUE)
    expect_false(grepl("14 percent", unadjusted, fixed = TRUE))
})

test_that("Between-Groups copy-ready text reflects displayed omnibus and pairwise results", {
    fit <- function(...) {
        module_comparison_run("jjbetweenstats", module_comparison_data(), dep = "y", group = "g",
                              showexplanations = TRUE, bfmessage = FALSE, ...)$results$report$content
    }
    descriptive <- fit(resultssubtitle = FALSE, pairwisecomparisons = FALSE)
    expect_match(descriptive, "Descriptive summaries were produced", fixed = TRUE)
    expect_false(grepl("Effect sizes are reported|statistical significance was evaluated|Insert test statistics",
                       descriptive))

    pairwise <- fit(resultssubtitle = FALSE, pairwisecomparisons = TRUE)
    expect_match(pairwise, "Post-hoc pairwise comparisons used", fixed = TRUE)
    expect_false(grepl("Effect sizes are reported", pairwise, fixed = TRUE))

    omnibus <- fit(resultssubtitle = TRUE, pairwisecomparisons = FALSE)
    expect_match(omnibus, "was conducted", fixed = TRUE)
    expect_match(omnibus, "Effect sizes are reported", fixed = TRUE)
})

test_that("paired publication points and Bayesian guidance follow the display controls", {
    data <- data.frame(before = seq_len(12), after = seq_len(12) + sin(seq_len(12)) + 0.35)
    fit <- function(...) {
        module_comparison_run("jjwithinstats", data, dep1 = "before", dep2 = "after",
                              addGGPubrPlot = TRUE, ggpubrPlotType = "paired", ...)
    }
    companion <- function(analysis) {
        rendered <- module_comparison_render(analysis, "ggpubrPlot", ".plotGGPubr")
        expect_true(rendered$outcome)
        rendered$plots[[1L]]
    }
    for (points in c(FALSE, TRUE)) {
        p <- companion(fit(ggpubrAddPoints = points, ggpubrShowLines = TRUE))
        layers <- vapply(p$layers, function(layer) class(layer$geom)[1L], character(1))
        expect_identical("GeomPoint" %in% layers, points)
        expect_true("GeomLine" %in% layers)
    }
    for (show in c(FALSE, TRUE)) {
        analysis <- fit(typestatistics = "bayes", ggpubrAddStats = TRUE,
                        resultssubtitle = show, pairedEffects = FALSE)
        notice <- companion(analysis)$labels$subtitle
        expect_identical(grepl("see the main figure", notice, fixed = TRUE), show)
        if (!show)
            expect_match(notice, "Enable 'Statistical results'", fixed = TRUE)
    }
})

test_that("table-cell formatting preserves ordinary contrast, unit, and matrix labels", {
    data <- module_comparison_data()
    names(data)[1:2] <- c("Marker at baseline", "Marker after therapy")
    matrix <- module_comparison_run(
        "jjcorrmat", data, dep = names(data)[1:2], grvar = "g")$results$table$asDF
    expect_setequal(c(matrix$var1, matrix$var2), names(data)[1:2])
    expect_setequal(matrix$group, levels(data$g))

    paired <- module_comparison_run(
        "jjwithinstats", data, dep1 = names(data)[1L], dep2 = names(data)[2L],
        pairedEffects = TRUE, pairedUnits = "mg/dL (fasting)")$results$pairedChanges$asDF
    expect_identical(paired$contrast, "Marker after therapy \u2212 Marker at baseline")
    expect_identical(paired$units, "mg/dL (fasting)")
})
