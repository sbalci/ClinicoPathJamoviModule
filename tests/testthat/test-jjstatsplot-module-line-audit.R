module_line_audit_fixture <- function(data) {
    desc <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(desc)) read.dcf(desc, "Package")[[1L]] else testthat::testing_package()
    ns <- asNamespace(package)
    analysis <- get("linechartClass", envir = ns, inherits = FALSE)
    options <- get("linechartOptions", envir = ns, inherits = FALSE)
    instance <- analysis$new(options = options$new(xvar = "x", yvar = "y", groupby = "g", trendline = TRUE),
                             data = data, datasetId = "line-audit", analysisId = 1L)
    instance$init()
    instance
}

test_that("Line Chart refreshes notices and trend rows when a case filter changes", {
    d <- data.frame(x = c(1, 2, 4, 5, 6, 7, 10, 11), y = c(1, 4, 5, 7, 4, 9, 3, 11),
                    g = factor(rep(c("A", "B"), each = 4)))
    analysis <- module_line_audit_fixture(d)
    notices <- function() {
        items <- Filter(function(item) inherits(item, "Notice") && isTRUE(item$visible),
                        analysis$results$items)
        sum(vapply(items, function(item) identical(item$name, "smallSampleTrend"), logical(1L)))
    }
    # The probe notice used to be unequalIntervals, which no longer fires for a numeric X
    # (module audit 2026-12-21 [LOW]); smallSampleTrend fires for the filtered rows only.
    for (i in 1:3) {
        analysis$run()
        expect_equal(notices(), 0L)
    }

    filtered <- d[d$g == "A", , drop = FALSE]
    filtered$x <- seq_len(nrow(filtered))
    analysis$.__enclos_env__$private$.data <- filtered
    analysis$run()
    fresh <- module_line_audit_fixture(filtered)
    fresh$run()
    expect_equal(analysis$results$correlation$asDF, fresh$results$correlation$asDF)
    expect_equal(notices(), 1L)
    analysis$run()
    expect_equal(notices(), 1L)

    analysis$.__enclos_env__$private$.data <- d
    analysis$run()
    expect_equal(sum(startsWith(unlist(analysis$results$correlation$rowKeys), "group_")), 2L)
    expect_equal(notices(), 0L)
})

test_that("Line Chart protects real less-than labels in the Group Names cell", {
    d <- data.frame(x = 1:8, y = c(2, 1, 4, 8, 7, 11, 10, 14),
                    g = factor(rep(c("<LOD", "Reference"), each = 4)))
    analysis <- module_line_audit_fixture(d)
    analysis$run()
    names <- analysis$results$summary$getCell("details", rowKey = "group_names")$value
    expect_match(names, "< LOD, Reference", fixed = TRUE)
})
