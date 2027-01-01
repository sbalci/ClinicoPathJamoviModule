# The generated Options/Results classes and the backend R6 class are internal to the
# ClinicoPath namespace: they are visible under devtools::load_all(export_all = TRUE)
# but NOT on the search path of an installed build, which is what jamovi ships. Bind
# them explicitly so this file tests the artifact that actually ships.
chisqposttestClass <- getFromNamespace("chisqposttestClass", "ClinicoPath")
chisqposttestOptions <- getFromNamespace("chisqposttestOptions", "ClinicoPath")

# ⚠️ WARNING: These tests only verify that the function runs without errors.
# They do NOT validate statistical correctness of:
# - Chi-square statistics
# - P-values
# - Effect sizes
# - Multiple testing corrections
# - Pairwise comparison results
#
# For statistical validation, see test-chisqposttest-integration.R which actually
# validates results against known correct values and checks enforcement of
# statistical best practices (omnibus significance prerequisite, etc.).

test_that("chisqposttest works", {
  skip_if_not_installed('jmvReadWrite')

    # Load test data
    data("histopathology", package = "ClinicoPath")
    
    # Test 1: Basic functionality with significant result
    testthat::expect_silent({
        results <- ClinicoPath::chisqposttest(
            data = histopathology,
            rows = "Sex",
            cols = "Group",
            posthoc = "bonferroni",
            sig = 0.05,
            excl = TRUE,
            exp = FALSE,
            plot = FALSE
        )
    })
    
    # Test 2: Different adjustment methods
    adjustment_methods <- c("bonferroni", "holm", "fdr", "none")
    
    for (method in adjustment_methods) {
        testthat::expect_silent({
            results <- ClinicoPath::chisqposttest(
                data = histopathology,
                rows = "Sex",
                cols = "Group",
                posthoc = method,
                sig = 0.05,
                excl = TRUE,
                exp = FALSE,
                plot = FALSE
            )
        })
    }
    
    # Test 3: With expected values
    testthat::expect_silent({
        results <- ClinicoPath::chisqposttest(
            data = histopathology,
            rows = "Sex",
            cols = "Group",
            posthoc = "bonferroni",
            sig = 0.05,
            excl = TRUE,
            exp = TRUE,
            plot = FALSE
        )
    })
    
    # Test 4: With plot enabled
    testthat::expect_silent({
        results <- ClinicoPath::chisqposttest(
            data = histopathology,
            rows = "Sex",
            cols = "Group",
            posthoc = "bonferroni",
            sig = 0.05,
            excl = TRUE,
            exp = FALSE,
            plot = TRUE
        )
    })
    
    # Test 5: Different variable combinations
    categorical_vars <- c("Sex", "Race", "Group", "Grade_Level", "LVI", "PNI", "Mortality5yr")
    
    # Test multiple combinations
    testthat::expect_silent({
        results1 <- ClinicoPath::chisqposttest(
            data = histopathology,
            rows = "Race",
            cols = "Mortality5yr",
            posthoc = "fdr",
            sig = 0.05,
            excl = TRUE,
            exp = FALSE,
            plot = FALSE
        )
    })
    
    testthat::expect_silent({
        results2 <- ClinicoPath::chisqposttest(
            data = histopathology,
            rows = "LVI",
            cols = "PNI",
            posthoc = "holm",
            sig = 0.05,
            excl = TRUE,
            exp = FALSE,
            plot = FALSE
        )
    })
    
    # Test 6: Different significance levels
    sig_levels <- c(0.01, 0.05, 0.1)
    
    for (sig in sig_levels) {
        testthat::expect_silent({
            results <- ClinicoPath::chisqposttest(
                data = histopathology,
                rows = "Sex",
                cols = "Group",
                posthoc = "bonferroni",
                sig = sig,
                excl = TRUE,
                exp = FALSE,
                plot = FALSE
            )
        })
    }
    
    # Test 7: Missing data handling
    # Create data with some missing values
    test_data <- histopathology[1:100, ]
    test_data$Sex[1:5] <- NA
    test_data$Group[6:10] <- NA
    
    # Test with exclusion of missing values
    testthat::expect_silent({
        results_excl <- ClinicoPath::chisqposttest(
            data = test_data,
            rows = "Sex",
            cols = "Group",
            posthoc = "bonferroni",
            sig = 0.05,
            excl = TRUE,
            exp = FALSE,
            plot = FALSE
        )
    })
    
    # Test without exclusion of missing values
    testthat::expect_silent({
        results_no_excl <- ClinicoPath::chisqposttest(
            data = test_data,
            rows = "Sex",
            cols = "Group",
            posthoc = "bonferroni",
            sig = 0.05,
            excl = FALSE,
            exp = FALSE,
            plot = FALSE
        )
    })
    
    # Test 8: Edge case - variables with many categories
    testthat::expect_silent({
        results_grade <- ClinicoPath::chisqposttest(
            data = histopathology,
            rows = "Grade_Level",
            cols = "Race",
            posthoc = "fdr",
            sig = 0.05,
            excl = TRUE,
            exp = FALSE,
            plot = FALSE
        )
    })
})

test_that("chisqposttest handles errors appropriately", {
    
    # Load test data
    data("histopathology", package = "ClinicoPath")
    
    # Test 1: Missing data argument should not cause crash
    testthat::expect_silent({
        results <- ClinicoPath::chisqposttest()
    })
    
    # Test 2: Invalid variable names are refused by jmvcore at the wrapper,
    # before .run() is entered, so the analysis never sees them. The message
    # must name the offending variable rather than failing obscurely.
    testthat::expect_error(
        ClinicoPath::chisqposttest(
            data = histopathology,
            rows = "NonexistentVar",
            cols = "Group"
        ),
        "NonexistentVar"
    )
    
    testthat::expect_error(
        ClinicoPath::chisqposttest(data = histopathology, rows = "Sex", cols = "Sex"),
        "Rows and columns must be two different variables"
    )

    # Test 4: Continuous variables (should handle gracefully)
    testthat::expect_silent({
        results <- ClinicoPath::chisqposttest(
            data = histopathology,
            rows = "Age",
            cols = "OverallTime"
        )
    })
    
    testthat::expect_error(
        ClinicoPath::chisqposttest(data = histopathology[0, ], rows = "Sex", cols = "Group"),
        "Data contains no"
    )
})

test_that("chisqposttest parameter validation", {
    
    data("histopathology", package = "ClinicoPath")
    
    # Test valid parameter ranges
    testthat::expect_silent({
        # Minimum significance level
        results1 <- ClinicoPath::chisqposttest(
            data = histopathology,
            rows = "Sex",
            cols = "Group",
            sig = 0.001
        )
        
        # Maximum significance level
        results2 <- ClinicoPath::chisqposttest(
            data = histopathology,
            rows = "Sex",
            cols = "Group",
            sig = 0.1
        )
    })
    
    # Test all boolean combinations
    boolean_options <- expand.grid(
        excl = c(TRUE, FALSE),
        exp = c(TRUE, FALSE),
        plot = c(TRUE, FALSE)
    )
    
    for (i in 1:nrow(boolean_options)) {
        testthat::expect_silent({
            results <- ClinicoPath::chisqposttest(
                data = histopathology,
                rows = "Sex",
                cols = "Group",
                excl = boolean_options$excl[i],
                exp = boolean_options$exp[i],
                plot = boolean_options$plot[i]
            )
        })
    }
})

test_that("chisqposttest output structure", {
    
    data("histopathology", package = "ClinicoPath")
    
    # Create a result object
    results <- ClinicoPath::chisqposttest(
        data = histopathology,
        rows = "Sex",
        cols = "Group",
        posthoc = "bonferroni",
        sig = 0.05,
        excl = TRUE,
        exp = FALSE,
        plot = FALSE
    )
    
    # Test that results object exists and has expected structure
    testthat::expect_true(!is.null(results))
    
    # For jamovi modules, the results are typically handled internally
    # This test ensures the function completes without error
    testthat::expect_silent({
        # The jamovi framework handles the results internally
        # So we just ensure the function runs without throwing errors
        invisible(results)
    })
})

test_that("chisqposttest with different data types", {
    
    # Create test data with different factor levels
    test_data <- data.frame(
        var1 = factor(c(rep("A", 30), rep("B", 30), rep("C", 40)),
                     levels = c("A", "B", "C")),
        var2 = factor(c(rep("X", 20), rep("Y", 40), rep("Z", 40)),
                     levels = c("X", "Y", "Z")),
        var3 = factor(c(rep("P", 50), rep("Q", 50)),
                     levels = c("P", "Q")),
        stringsAsFactors = TRUE
    )
    
    # A 2 x 2 comparison needs two distinct variables.
    test_data$var4 <- factor(rep(c("U", "V"), 50))
    results_2x2 <- ClinicoPath::chisqposttest(
        data = test_data, rows = "var3", cols = "var4", posthoc = "bonferroni"
    )
    testthat::expect_equal(as.vector(chisq_wide(results_2x2$contingencyTable, "observed")), rep(25, 4))
    testthat::expect_equal(results_2x2$chisqTable$asDF$value[1], 0)

    # Test 3x3 table
    testthat::expect_silent({
        results_3x3 <- ClinicoPath::chisqposttest(
            data = test_data,
            rows = "var1",
            cols = "var2",
            posthoc = "fdr"
        )
    })
    
    # Test 3x2 table
    testthat::expect_silent({
        results_3x2 <- ClinicoPath::chisqposttest(
            data = test_data,
            rows = "var1",
            cols = "var3",
            posthoc = "holm"
        )
    })
})

test_that("chisqposttest adjustment methods work correctly", {
    
    data("histopathology", package = "ClinicoPath")
    
    # Test that different adjustment methods produce different results
    # when there are multiple comparisons
    
    adjustment_methods <- c("bonferroni", "holm", "fdr", "none")
    results_list <- list()
    
    for (method in adjustment_methods) {
        testthat::expect_silent({
            results_list[[method]] <- ClinicoPath::chisqposttest(
                data = histopathology,
                rows = "Race",  # This should have multiple levels
                cols = "Group",
                posthoc = method,
                sig = 0.05,
                excl = TRUE,
                exp = FALSE,
                plot = FALSE
            )
        })
    }
    
    # All methods should complete without error
    testthat::expect_equal(length(results_list), length(adjustment_methods))
})

test_that("pairwise chunking threshold counts both table dimensions", {
    count_comparisons <-
        chisqposttestClass$private_methods$.pairwiseComparisonCount

    # A dimension with fewer than 3 levels contributes no pairwise comparison:
    # with 2 levels the only "pair" is the whole table, which the omnibus test
    # already answers, and reporting it as a post-hoc row produced a
    # Bonferroni-doubled p that could contradict the omnibus result.
    expect_equal(count_comparisons(matrix(1, nrow = 2, ncol = 8)), 28)  # 0 + choose(8,2)
    expect_equal(count_comparisons(matrix(1, nrow = 6, ncol = 6)), 30)  # choose(6,2) x 2
    expect_equal(count_comparisons(matrix(1, nrow = 2, ncol = 2)), 0)   # nothing to decompose
})

test_that("chisqposttest source code quotes special variable names once", {
    options <- chisqposttestOptions$new(
        rows = "tumor grade",
        cols = "response-group"
    )
    analysis <- chisqposttestClass$new(options = options)
    source <- analysis$asSource()

    expect_error(parse(text = source), NA)
    expect_equal(lengths(regmatches(source, gregexpr("rows =", source, fixed = TRUE))), 1)
    expect_equal(lengths(regmatches(source, gregexpr("cols =", source, fixed = TRUE))), 1)
    expect_match(source, 'rows = "tumor grade"', fixed = TRUE)
    expect_match(source, 'cols = "response-group"', fixed = TRUE)
})
