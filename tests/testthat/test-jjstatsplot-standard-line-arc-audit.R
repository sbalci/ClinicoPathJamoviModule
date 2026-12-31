standard_line_arc_namespace <- function() {
    desc <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(desc)) read.dcf(desc, "Package")[[1]] else testthat::testing_package()
    asNamespace(package)
}

test_that("line chart trend statistics are invariant to a time origin", {
    ns <- standard_line_arc_namespace()
    fit <- get("linechart", envir = ns, inherits = FALSE)
    x <- 1:6
    y <- c(1, 5, 3, 8, 0, 4)
    shifted <- 1700000000 + x
    clock <- as.POSIXct(shifted, origin = "1970-01-01", tz = "UTC")
    reference <- summary(stats::lm(y ~ x))

    for (input in list(x, shifted, clock)) {
        result <- fit(data = data.frame(x = input, y = y), xvar = "x", yvar = "y", trendline = TRUE)
        table <- result$correlation
        expect_equal(unname(table$getCell("value", rowKey = "slope")$value),
                     unname(reference$coefficients["x", "Estimate"]), tolerance = 1e-12)
        expect_equal(table$getCell("pvalue", rowKey = "slope")$value,
                     unname(reference$coefficients["x", "Pr(>|t|)"]), tolerance = 1e-12)
        expect_equal(table$getCell("value", rowKey = "r2")$value,
                     reference$r.squared, tolerance = 1e-12)
        if (inherits(input, "POSIXct")) {
            expect_match(table$getCell("interpretation", rowKey = "slope")$value,
                         "one second", fixed = TRUE)
        }
    }

    cls <- get("linechartClass", envir = ns, inherits = FALSE)
    opts <- get("linechartOptions", envir = ns, inherits = FALSE)
    data <- data.frame(x = rep(clock, 2), y = c(y, y + 2), g = factor(rep(c("A", "B"), each = 6)))
    analysis <- cls$new(options = opts$new(xvar = "x", yvar = "y", groupby = "g", trendline = TRUE),
                        data = data)
    trends <- analysis$.__enclos_env__$private$.calculateCorrelation(data)$group_trends
    expect_true(all(vapply(trends, `[[`, FALSE, "valid")))
    expect_equal(unname(vapply(trends, `[[`, 0, "slope")), rep(reference$coefficients["x", 1], 2),
                 tolerance = 1e-12)
})

test_that("line chart draws a fitted trend at the original date-time coordinates", {
    ns <- standard_line_arc_namespace()
    cls <- get("linechartClass", envir = ns, inherits = FALSE)
    opts <- get("linechartOptions", envir = ns, inherits = FALSE)
    origin <- 1700000000
    x <- 1:6
    y <- c(1, 5, 3, 8, 0, 4)
    data <- data.frame(x = as.POSIXct(origin + x, origin = "1970-01-01", tz = "UTC"), y = y)
    analysis <- cls$new(options = opts$new(xvar = "x", yvar = "y", trendline = TRUE), data = data)
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = x, y = y))
    trend <- analysis$.__enclos_env__$private$.addTrendlines(plot, data)
    layer <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(trend)))$data[[1]]

    expect_gt(nrow(layer), 2L)
    expect_equal(range(layer$x), origin + range(x))
    expect_equal(layer$y, unname(stats::predict(stats::lm(y ~ x), data.frame(x = layer$x - origin))),
                 tolerance = 1e-7)
})

test_that("arc diagrams describe paths within components and rank hubs across the graph", {
    ns <- standard_line_arc_namespace()
    fit <- get("jjarcdiagram", envir = ns, inherits = FALSE)
    edges <- data.frame(from = factor(c("A", "B", "D")), to = factor(c("B", "C", "E")))
    result <- fit(data = edges, source = "from", target = "to", showStats = TRUE, showSummary = TRUE)

    notices <- Filter(function(item) inherits(item, "Notice"), result$items)
    text <- vapply(notices, function(item) as.character(item$content), "")
    disconnected <- text[grepl("Disconnected Network", text, fixed = TRUE)]
    expect_length(disconnected, 1L)
    expect_match(disconnected, "Betweenness counts shortest paths within components", fixed = TRUE)
    expect_match(disconnected, "across the whole network", fixed = TRUE)
    betweenness <- function(col) result$networkStats$getCell(rowKey = "betweenness", col = col)$value
    expect_equal(betweenness("value"), 1)
    expect_identical(betweenness("details"), "B")
    expect_match(result$reportSentence$content, "ranked across the whole network", fixed = TRUE)
})
