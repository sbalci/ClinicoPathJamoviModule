# Exercise user-visible validation, not merely whether the R wrapper returns.
lassocox_edge_data <- function(n = 80, seed = 123) {
  withr::local_seed(seed)
  x <- matrix(rnorm(n * 5), n, 5, dimnames = list(NULL, paste0("var", 1:5)))
  event <- rexp(n, exp(.5 * x[, 1] - .3 * x[, 2]))
  censor <- rexp(n, .3)
  data.frame(time = pmin(event, censor),
    status = factor(ifelse(event <= censor, "event", "censored")), x)
}

lassocox_edge_analysis <- function(data, predictors = paste0("var", 1:5), ...) {
  skip_if_not_installed("glmnet")
  args <- modifyList(list(elapsedtime = "time", outcome = "status",
    outcomeLevel = "event", censorLevel = "censored", explanatory = predictors,
    cv_plot = FALSE, coef_plot = FALSE, survival_plot = FALSE), list(...))
  opts <- do.call(getFromNamespace("lassocoxOptions", "ClinicoPath")$new, args)
  getFromNamespace("lassocoxClass", "ClinicoPath")$new(options = opts, data = data)
}

lassocox_edge_run <- function(data, ...) {
  a <- lassocox_edge_analysis(data, ...)
  a$run()
  a$results
}

# The per-check rows (Status, Check, Value, Detail) are the suitabilityChecks Table, one line
# per row here; the suitabilityReport Html keeps the overall verdict and the recommendations.
lassocox_edge_checks <- function(results) {
  paste(do.call(paste, as.data.frame(results$suitabilityChecks)), collapse = "\n")
}

lassocox_edge_valid <- function(result) {
  expect_gt(result$modelSummary$rowCount, 0)
  expect_false(grepl("Analysis Error", .native_notice_text(result), fixed = TRUE))
  expect_true(all(is.finite(as.numeric(as.data.frame(result$performance)$value))))
}

# Validation failures reach jamovi as an analysis error -- .run() has no catch-all
# (library audit 2026-09-15): the message arrives verbatim, the fixed rows built in
# .init() stay in place with their values cleared, and no stale plot state survives.
lassocox_edge_error <- function(data, message, ...) {
  a <- lassocox_edge_analysis(data, ...)
  err <- tryCatch(a$run(), error = function(e) e)
  expect_s3_class(err, "error")
  expect_match(conditionMessage(err), message)
  expect_false(grepl("^Error (creating design matrix|in cross-validation)", conditionMessage(err)))
  expect_true(all(is.na(as.data.frame(a$results$modelSummary)$value)))
  expect_null(a$results$cv_plot$state)
}

test_that("lassocox reports missing predictor rows and retained sample size", {
  d <- lassocox_edge_data()
  d$var1[1:12] <- NA_real_
  d$var3[15:24] <- NA_real_
  r <- lassocox_edge_run(d)
  lassocox_edge_valid(r)
  expect_true(.native_notice_has(r, "WARNING", "Excluded 22 row"))
  tab <- as.data.frame(r$modelSummary)
  expect_equal(tab$value[tab$statistic == "Sample Size"], "58")
})

test_that("lassocox rejects all-censored data visibly", {
  d <- lassocox_edge_data()
  d$status[] <- "censored"
  lassocox_edge_error(d, "one observed value")
})

test_that("lassocox warns about few events and reduces stratified folds", {
  d <- lassocox_edge_data()
  d$status[] <- "censored"
  d$status[1:5] <- "event"
  r <- lassocox_edge_run(d)
  lassocox_edge_valid(r)
  expect_true(.native_notice_has(r, "STRONG_WARNING", "Only 5 events"))
  expect_true(.native_notice_has(r, "WARNING", "from 10 to 5"))
})

test_that("lassocox reports a constant numeric predictor without dropping the fit", {
  d <- lassocox_edge_data()
  d$var5 <- 1
  r <- lassocox_edge_run(d)
  lassocox_edge_valid(r)
  expect_true(.native_notice_has(r, "WARNING", "Removed constant explanatory variables: var5"))
  checks <- lassocox_edge_checks(r)
  expect_match(checks, "Removed constant candidate predictors: var5")
  expect_false(grepl("Complete data with no constant predictors", checks))
})

test_that("lassocox handles a single-level factor as an explicit constant", {
  d <- lassocox_edge_data()
  d$group <- factor(rep("one", nrow(d)))
  r <- lassocox_edge_run(d, predictors = c(paste0("var", 1:3), "group"))
  lassocox_edge_valid(r)
  expect_true(.native_notice_has(r, "WARNING", "Removed constant explanatory variables: group"))
})

test_that("lassocox accepts predictor names containing spaces and punctuation", {
  d <- lassocox_edge_data()
  names(d)[3:4] <- c("Marker A (ng/ml)", "Gene-B")
  r <- lassocox_edge_run(d, predictors = names(d)[3:7], showEncoding = TRUE)
  lassocox_edge_valid(r)
  expect_setequal(as.data.frame(r$encoding)$variable, names(d)[3:7])
})

test_that("lassocox handles a finite large-scale predictor without erasing it", {
  d <- lassocox_edge_data()
  d$var1 <- d$var1 * 1e8
  r <- lassocox_edge_run(d, showEncoding = TRUE)
  lassocox_edge_valid(r)
  expect_true("var1" %in% as.data.frame(r$encoding)$variable)
})

test_that("lassocox rejects negative follow-up times visibly", {
  d <- lassocox_edge_data()
  d$time[1] <- -1
  lassocox_edge_error(d, "negative values")
})

test_that("lassocox rejects zero follow-up without automatic adjustment", {
  d <- lassocox_edge_data()
  d$time[1] <- 0
  lassocox_edge_error(d, "not been automatically adjusted")
})

test_that("lassocox distinguishes usable missingness from too few complete rows", {
  d <- lassocox_edge_data()
  d$var1[1:40] <- NA_real_
  lassocox_edge_valid(lassocox_edge_run(d))
  d$var1[1:72] <- NA_real_
  lassocox_edge_error(d, "Too few complete cases")
})

test_that("lassocox retains a valid fit with perfectly correlated predictors", {
  d <- lassocox_edge_data()
  d$var4 <- d$var1
  d$var5 <- 2 * d$var1 + 3
  r <- lassocox_edge_run(d)
  lassocox_edge_valid(r)
  expect_match(lassocox_edge_checks(r), "Concern Multicollinearity Max \\|r\\| = 1\\.00 Near-perfect collinearity")
  # LASSO need not select exactly one representative of every correlated group.
})

test_that("lassocox supports the two-predictor minimum", {
  d <- lassocox_edge_data()
  r <- lassocox_edge_run(d, predictors = c("var1", "var2"))
  lassocox_edge_valid(r)
  tab <- as.data.frame(r$modelSummary)
  expect_equal(tab$value[tab$statistic == "Encoded Predictor Columns"], "2")
})
