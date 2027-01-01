# Saved probabilities must describe the current model, including when no model can be fitted.
ll_daily_data <- function() withr::with_seed(823, {
  d <- data.frame(x = rnorm(96), z = rnorm(96))
  d$y <- factor(ifelse(runif(96) < plogis(.2 + d$x - .5 * d$z), 'P', 'N'),
    levels = c('P', 'N'))
  d <- d[-seq_len(11), ]
  d$x[c(9, 41)] <- NA_real_; d$z[13] <- NA_real_
  d
})
ll_daily_run <- function() {
  pkg <- testthat::testing_package()
  if (is.null(pkg) || !nzchar(pkg)) pkg <- read.dcf('DESCRIPTION')[1, 'Package']
  fun <- get('lassologistic', envir = asNamespace(pkg), inherits = FALSE)
  r <- do.call(fun, list(data = ll_daily_data(), outcome = 'y', outcomeLevel = 'P',
    explanatory = c('x', 'z'), penalty = 'ridge', lambda = 'lambda.min', nfolds = 5,
    scoringSystem = TRUE, showSummary = TRUE, showExplanations = TRUE,
    showMethodologyNotes = TRUE, includeClinicalGuidance = TRUE,
    showVariableImportance = TRUE, showModelComparison = TRUE))
  a <- r$analysis
  output <- a$options$option('predictions'); output$value <- list(value = TRUE)
  a$run()
  r
}
ll_daily_values <- function(r) r$predictions$.__enclos_env__$private$.values[[1]]
ll_daily_rows <- function(r) r$predictions$.__enclos_env__$private$.rowNums
ll_daily_set <- function(a, name, value) {
  option <- a$options$option(name); option$value <- value
}

test_that('LL01 enabled saved risks clear on pending selections and recover with row identities', {
  for (case in list(list(name = 'outcomeLevel', value = NULL, restore = 'P'),
                   list(name = 'outcomeLevel', value = '', restore = 'P'),
                   list(name = 'outcome', value = NULL, restore = 'y'),
                   list(name = 'explanatory', value = NULL, restore = c('x', 'z')),
                   list(name = 'explanatory', value = 'x', restore = c('x', 'z')))) {
    r <- ll_daily_run(); a <- r$analysis
    old <- ll_daily_values(r); rows <- ll_daily_rows(r)
    coef <- r$coefficients$asDF
    expect_true(a$options$predictions)
    expect_equal(length(old), nrow(ll_daily_data()))
    expect_true(any(is.finite(old)))
    expect_true(any(is.na(old)))
    expect_equal(as.integer(rows), as.integer(rownames(ll_daily_data())))
    ll_daily_set(a, case$name, case$value); a$run()
    expect_true(a$complete)
    expect_true(a$options$predictions)
    expect_equal(ll_daily_values(r), rep(NA_real_, length(old)))
    expect_identical(ll_daily_rows(r), rows)
    expect_true(all(is.na(r$performance$asDF$value)))
    expect_null(r$roc_plot$state)
    ll_daily_set(a, case$name, case$restore); a$run()
    expect_true(a$complete)
    expect_identical(ll_daily_values(r), old)
    expect_identical(ll_daily_rows(r), rows)
    expect_equal(r$coefficients$asDF, coef)
  }
})

test_that('LL01 saved risks also clear if a validated model fit fails', {
  r <- ll_daily_run(); a <- r$analysis; priv <- a$.__enclos_env__$private
  old <- ll_daily_values(r); rows <- ll_daily_rows(r); fit <- priv$.fitLasso
  unlockBinding('.fitLasso', priv)
  priv$.fitLasso <- function(...) stop('injected fitting failure')
  lockBinding('.fitLasso', priv)
  expect_error(a$run(), 'injected fitting failure', fixed = TRUE)
  expect_equal(ll_daily_values(r), rep(NA_real_, length(old)))
  expect_identical(ll_daily_rows(r), rows)
  unlockBinding('.fitLasso', priv); priv$.fitLasso <- fit; lockBinding('.fitLasso', priv)
  a$run()
  expect_identical(ll_daily_values(r), old)
  expect_identical(ll_daily_rows(r), rows)
})

test_that('LL01 invalid event refusal retains prior result tables but clears saved risks', {
  r <- ll_daily_run(); a <- r$analysis
  old <- ll_daily_values(r); rows <- ll_daily_rows(r); coef <- r$coefficients$asDF
  ll_daily_set(a, 'outcomeLevel', 'Absent')
  expect_error(a$run(), 'not found in the outcome', fixed = TRUE)
  expect_equal(ll_daily_values(r), rep(NA_real_, length(old)))
  expect_identical(ll_daily_rows(r), rows)
  expect_equal(r$coefficients$asDF, coef)
  ll_daily_set(a, 'outcomeLevel', 'P'); a$run()
  expect_identical(ll_daily_values(r), old)
  expect_identical(ll_daily_rows(r), rows)
})
