# Positive agreement conditions on the rule. PPV conditions on a test instead.
ngs_rule_analysis <- function(data, method, alpha = .055, bootstrap = FALSE) {
  desc <- testthat::test_path("..", "..", "DESCRIPTION")
  pkg <- if (file.exists(desc)) read.dcf(desc, fields = "Package")[1, 1] else
    testthat::testing_package()
  stopifnot(length(pkg) == 1, !is.na(pkg), nzchar(pkg))
  item <- function(name) get(name, envir = asNamespace(pkg), inherits = FALSE)
  opts <- item("nogoldstandardOptions")$new(
    test1 = "A", test1Positive = "1", test2 = "B", test2Positive = "1",
    method = method, showSummary = TRUE, bootstrap = bootstrap, nboot = 100,
    alpha = alpha, seed = 42
  )
  analysis <- item("nogoldstandardClass")$new(options = opts, data = data)
  analysis$run()
  analysis
}

ngs_rule_notices <- function(res) {
  items <- Filter(function(x) inherits(x, "Notice"), res$items)
  paste(vapply(items, function(x) x$content, ""), collapse = " ")
}

test_that("empty rule groups are undefined even when agreement would be forced", {
  d <- data.frame(A = factor(rep(0:1, 30)), B = factor(rep(1:0, 30)))
  for (method in c("all_positive", "composite", "any_positive")) {
    r <- ngs_rule_analysis(d, method)$results
    any_rule <- method == "any_positive"
    empty <- if (any_rule) "no rule-negative cases" else "no rule-positive cases"
    tbl <- r$test_metrics$asDF
    expect_equal(r$prevalence$asDF$estimate, as.numeric(any_rule))
    expect_true(all(is.na(if (any_rule) tbl$specificity else tbl$sensitivity)))
    expect_equal(if (any_rule) tbl$sensitivity else tbl$specificity, c(.5, .5))
    expect_equal(if (any_rule) tbl$npv else tbl$ppv, c(0, 0))
    expect_match(r$clinical_summary$content, empty, fixed = TRUE)
    expect_match(r$test_metrics$notes$incorporation$note, empty, fixed = TRUE)
    expect_match(ngs_rule_notices(r), empty, fixed = TRUE)
    expect_false(grepl("on every dataset", ngs_rule_notices(r), fixed = TRUE))
    expect_match(r$test_metrics$notes$ci_provenance$note, "94.5%", fixed = TRUE)
  }
})

test_that("rule notes follow the conditioning group on repeated runs", {
  d <- data.frame(A = factor(rep(0:1, 30)), B = factor(rep(c(1, 0, 0, 1), 15)))
  for (method in c("all_positive", "any_positive")) {
    analysis <- ngs_rule_analysis(d, method)
    r <- analysis$results
    pr <- analysis$.__enclos_env__$private
    expect_match(r$clinical_summary$content, "fixed at 100% by construction", fixed = TRUE)
    pr$.data <- transform(d, B = factor(rep(1:0, 30)))
    pr$.run()
    expect_match(r$test_metrics$notes$incorporation$note, "undefined", fixed = TRUE)
    expect_match(r$clinical_summary$content, "no rule-", fixed = TRUE)
    pr$.data <- d
    pr$.run()
    expect_match(r$clinical_summary$content, "fixed at 100% by construction", fixed = TRUE)
    expect_false(grepl("no rule-", r$test_metrics$notes$incorporation$note, fixed = TRUE))
    expect_false(grepl("no rule-", ngs_rule_notices(r), fixed = TRUE))
  }
})

test_that("fractional confidence levels are preserved for Wilson and bootstrap intervals", {
  d <- data.frame(A = factor(rep(0:1, 30)), B = factor(rep(c(1, 0, 0, 1), 15)))
  for (boot in c(FALSE, TRUE)) {
    r <- ngs_rule_analysis(d, "all_positive", bootstrap = boot)$results
    expect_match(r$test_metrics$notes$ci_provenance$note, "94.5%", fixed = TRUE)
  }
  r <- ngs_rule_analysis(d, "all_positive", alpha = .06)$results
  expect_match(r$test_metrics$notes$ci_provenance$note, "94%", fixed = TRUE)
})
