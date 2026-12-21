
# Use the installed package. Sourcing R/outlierdetection.b.R into this environment
# detaches it from namespace:ClinicoPath, so jmvcore's `.` translation function is
# unreachable and translated strings fail with `could not find function "."`.
library(ClinicoPath)

# The generated Options class and the backend class are namespace-internal, so bind
# them explicitly rather than relying on them being on the search path.
outlierdetectionOptions <- getFromNamespace("outlierdetectionOptions", "ClinicoPath")
outlierdetectionClass <- getFromNamespace("outlierdetectionClass", "ClinicoPath")

test_that("warnings panel captures small sample size", {
  skip_if_not_installed('jmvReadWrite')
    # Create small dataset (N < 30)
    data <- data.frame(
        x = rnorm(20),
        y = rnorm(20)
    )
    
    # Initialize module
    options <- outlierdetectionOptions$new(
        vars = c("x", "y"),
        method_category = "composite"
    )
    
    # Run analysis
    analysis <- outlierdetectionClass$new(options = options, data = data)
    analysis$run()
    
    # Check if warnings result populated
    # Note: setContent in .b.R populates the warnings result
    # We inspect the private messages or the result object
    
    # In Jamovi unit tests, we can access results via $results
    # The warnings are in $results$warnings
    
    # Access the HTML content
    warnings_html <- .native_notice_text(analysis$results)
    
    # Verify warning message present
    expect_true(!is.null(warnings_html))
    expect_true(grepl("Sample size is small", warnings_html))
})

test_that("skewness warning triggers for standard methods on skewed data", {
    # Create skewed var (log-normalish)
    set.seed(123)
    data <- data.frame(
        skewed = exp(rnorm(100)) 
    )
    
    # Use standard Z-score which should trigger warning
    options <- outlierdetectionOptions$new(
        vars = c("skewed"),
        method_category = "univariate",
        univariate_methods = "zscore"
    )
    
    analysis <- outlierdetectionClass$new(options = options, data = data)
    analysis$run()
    
    warnings_html <- .native_notice_text(analysis$results)
    expect_true(grepl("highly skewed", warnings_html))
    # the notice compares the rules by name (the Robust Z-score flags more tail
    # values than the standard one) - assert on that rather than exact phrasing
    expect_true(grepl("Robust Z-score", warnings_html))
})

test_that("composite method comparison table generates", {
    data <- data.frame(
        x = c(rnorm(98), 10, 12), # 2 obvious outliers
        y = c(rnorm(98), 10, 12)
    )
    
    options <- outlierdetectionOptions$new(
        vars = c("x", "y"),
        method_category = "composite",
        show_method_comparison = TRUE
    )
    
    analysis <- outlierdetectionClass$new(options = options, data = data)
    analysis$run()
    
    mc_df <- analysis$results$method_comparison$asDF
    mc_notes <- paste(vapply(analysis$results$method_comparison$notes, function(n) n$note, ""), collapse = " ")

    # Check if agreement note and method rows exist
    expect_true(grepl("Agreement Between Methods", mc_notes))
    expect_gt(nrow(mc_df), 0L)
    expect_true(any(sapply(c("Zscore", "IQR", "Mahalanobis", "Robust"), function(p) any(grepl(p, mc_df$method, ignore.case = TRUE)))))
})
