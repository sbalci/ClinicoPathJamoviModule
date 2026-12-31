# Test suite for raincloud function
# This suite performs rigorous checks on statistical outputs.

library(testthat)

# Helper function to get a clean analysis object for testing private methods.
#
# This used to build a bare jmvcore::Options$new() and poke `..<name>` private
# fields into it. Those fields do not exist on a generic Options object, so NO
# option was ever actually set - every test below silently ran on whatever
# self$options fell back to - and `raincloudClass` was referenced unqualified,
# which is not visible under devtools::load_all(export_all = FALSE), so the whole
# file errored out before reaching a single assertion. Use the generated
# raincloudOptions constructor, which validates and applies the options for real.
get_raincloud_analysis <- function(data, dep, group, options = list()) {
  opts <- do.call(ClinicoPath:::raincloudOptions$new,
                  utils::modifyList(list(dep_var = dep, group_var = group), options))
  ClinicoPath:::raincloudClass$new(options = opts, data = data)
}


# library-audit 2026-12-05 jjstatsplot [HIGH] DONE: statistics, normality, and comparison are now native Tables with unrounded numeric values
# 1. Test Summary Statistics Generation
describe("Raincloud Summary Statistics", {

  test_that(".generate_statistics calculates correct values", {
    skip_if_not_installed("jmvcore")
    skip_if_not_installed("dplyr")

    test_data <- data.frame(
      value = c(10, 20, 30, 40, 50),
      category = factor(rep("A", 5))
    )

    analysis <- get_raincloud_analysis(test_data, "value", "category",
                                       options = list(show_statistics = TRUE))
    analysis$init()
    analysis$.__enclos_env__$private$.generate_statistics(test_data, "value", "category")
    st <- analysis$results$statistics$asDF

    expect_equal(st$group, "A")
    expect_equal(st$n, 5L)
    expect_equal(st$mean, 30, tolerance = 1e-10)
    expect_equal(st$median, 30, tolerance = 1e-10)
    expect_equal(st$sd, stats::sd(test_data$value), tolerance = 1e-10)
    expect_equal(st$iqr, stats::IQR(test_data$value), tolerance = 1e-10)
  })
})


# 2. Test Outlier Detection
describe("Raincloud Outlier Detection", {

  test_that(".generate_outlier_analysis correctly finds outliers (IQR)", {
    skip_if_not_installed("jmvcore")
    
    # Create data with a clear outlier
    test_data <- data.frame(
      value = c(1, 2, 3, 4, 5, 100),
      category = factor(rep("A", 6))
    )
    
    analysis <- get_raincloud_analysis(test_data, "value", "category", 
                                     options = list(show_outliers = TRUE, outlier_method = "iqr"))
    analysis$init()
    
    analysis$.__enclos_env__$private$.generate_outlier_analysis(test_data, "value", "category")
    
    # Expect to find 1 outlier (the value 100)
    expect_identical(.jj_outliers(analysis$results), c(A = 1L))
    expect_match(.jj_notes(analysis$results$outliers), "Total potential outliers in assessed groups: 1", fixed = TRUE)
  })
})


# 3. Test Normality Testing
describe("Raincloud Normality Testing", {

  test_that(".generate_normality_tests works for normal data", {
    skip_if_not_installed("jmvcore")
    set.seed(123)
    test_data <- data.frame(
      value = rnorm(50, mean = 10, sd = 2),
      category = factor(rep("A", 50))
    )

    analysis <- get_raincloud_analysis(test_data, "value", "category",
                                       options = list(normality_test = TRUE))
    analysis$init()
    analysis$.__enclos_env__$private$.generate_normality_tests(test_data, "value", "category")
    nf <- analysis$results$normality$asDF

    expect_equal(nf$interpretation, "No evidence against normality")
    expect_false(identical(nf$interpretation, "Normal"))
  })

  test_that(".generate_normality_tests works for non-normal data", {
    skip_if_not_installed("jmvcore")
    test_data <- data.frame(
      value = c(rep(1, 20), rep(10, 20)), # Bimodal distribution
      category = factor(rep("A", 40))
    )

    analysis <- get_raincloud_analysis(test_data, "value", "category",
                                       options = list(normality_test = TRUE))
    analysis$init()
    analysis$.__enclos_env__$private$.generate_normality_tests(test_data, "value", "category")
    nf <- analysis$results$normality$asDF

    expect_equal(nf$interpretation, "Departs from normality")
  })
})


# 4. Test Group Comparison Logic
describe("Raincloud Group Comparison", {

  test_that("auto method chooses t-test for two normal groups", {
    skip_if_not_installed("jmvcore")
    set.seed(1)
    test_data <- data.frame(
      value = c(rnorm(20, 10, 2), rnorm(20, 15, 2)),
      category = factor(rep(c("A", "B"), each = 20))
    )

    analysis <- get_raincloud_analysis(test_data, "value", "category",
                                       options = list(comparison_test = TRUE, comparison_method = "auto"))
    analysis$init()
    analysis$.__enclos_env__$private$.generate_group_comparisons(test_data, "value", "category")
    ct <- analysis$results$comparison$asDF

    expect_equal(ct$method, "Welch's t-test")
    expect_lt(ct$p, 0.001)
    expect_false(grepl("Highly significant", analysis$results$comparisonReport$content))
  })

  test_that("auto method chooses Wilcoxon for two non-normal groups", {
    skip_if_not_installed("jmvcore")
    set.seed(1)
    test_data <- data.frame(
      value = c(rexp(20, 1), rexp(20, 0.1)),
      category = factor(rep(c("A", "B"), each = 20))
    )

    analysis <- get_raincloud_analysis(test_data, "value", "category",
                                       options = list(comparison_test = TRUE, comparison_method = "auto"))
    analysis$init()
    analysis$.__enclos_env__$private$.generate_group_comparisons(test_data, "value", "category")

    expect_equal(analysis$results$comparison$asDF$method, "Wilcoxon rank-sum test")
  })

  test_that("auto method chooses ANOVA for three normal groups", {
    skip_if_not_installed("jmvcore")
    set.seed(1)
    test_data <- data.frame(
      value = c(rnorm(20, 10, 2), rnorm(20, 15, 2), rnorm(20, 20, 2)),
      category = factor(rep(c("A", "B", "C"), each = 20))
    )

    analysis <- get_raincloud_analysis(test_data, "value", "category",
                                       options = list(comparison_test = TRUE, comparison_method = "auto"))
    analysis$init()
    analysis$.__enclos_env__$private$.generate_group_comparisons(test_data, "value", "category")

    expect_equal(analysis$results$comparison$asDF$method, "one-way ANOVA")
    expect_gt(bartlett.test(test_data$value, test_data$category)$p.value, 0.05)
  })

  test_that("auto method chooses Kruskal-Wallis for three non-normal groups", {
    skip_if_not_installed("jmvcore")
    set.seed(1)
    test_data <- data.frame(
      value = c(rexp(20, 1), rexp(20, 0.5), rexp(20, 0.1)),
      category = factor(rep(c("A", "B", "C"), each = 20))
    )

    analysis <- get_raincloud_analysis(test_data, "value", "category",
                                       options = list(comparison_test = TRUE, comparison_method = "auto"))
    analysis$init()
    analysis$.__enclos_env__$private$.generate_group_comparisons(test_data, "value", "category")

    expect_equal(analysis$results$comparison$asDF$method, "Kruskal-Wallis test")
  })

  test_that("t-test calculation is correct", {
    skip_if_not_installed("jmvcore")

    test_data <- data.frame(
      value = c(1, 2, 3, 10, 11, 12),
      category = factor(rep(c("A", "B"), each = 3))
    )

    manual_test <- t.test(value ~ category, data = test_data)

    analysis <- get_raincloud_analysis(test_data, "value", "category",
                                       options = list(comparison_test = TRUE, comparison_method = "ttest"))
    analysis$init()
    analysis$.__enclos_env__$private$.generate_group_comparisons(test_data, "value", "category")
    ct <- analysis$results$comparison$asDF

    expect_lt(manual_test$p.value, 0.001)
    expect_equal(ct$p, unname(manual_test$p.value), tolerance = 1e-10)
    expect_equal(ct$statistic, unname(manual_test$statistic), tolerance = 1e-10)
    expect_match(analysis$results$comparisonReport$content, "&lt; 0.001", fixed = TRUE)
    expect_false(grepl("p = 0.000", analysis$results$comparisonReport$content, fixed = TRUE))
  })

  test_that("a p-value above 0.001 matches t.test() raw in the Table and 3 decimals in Copy-Ready Result", {
    skip_if_not_installed("jmvcore")

    set.seed(6)
    test_data <- data.frame(
      value = c(rnorm(20, 0), rnorm(20, 0.7)),
      category = factor(rep(c("A", "B"), each = 20))
    )
    manual_test <- t.test(value ~ category, data = test_data)
    expect_gt(manual_test$p.value, 0.001)

    analysis <- get_raincloud_analysis(test_data, "value", "category",
                                       options = list(comparison_test = TRUE, comparison_method = "ttest"))
    analysis$init()
    analysis$.__enclos_env__$private$.generate_group_comparisons(test_data, "value", "category")

    expect_equal(analysis$results$comparison$asDF$p, unname(manual_test$p.value), tolerance = 1e-10)
    expect_match(analysis$results$comparisonReport$content,
                 sprintf("p = %s", formatC(manual_test$p.value, format = "f", digits = 3)),
                 fixed = TRUE)
  })
})
