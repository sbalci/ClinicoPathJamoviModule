# Public R lifecycle: an unset required selection has no current binary population.
# The fixed class-imbalance scaffold remains; computed cells must not describe an older run.
er_daily_fixture <- function() {
  data.frame(y = factor(rep(c('P', 'N'), c(12, 18)), levels = c('N', 'P')),
    x = rep(c(.9, .6, .3, .1, .7), 6),
    z = factor(rep(c('P', 'N'), c(18, 12)), levels = c('N', 'P')),
    x2 = rep(0:1, 15))
}
er_daily_run <- function(...) {
  pkg <- testthat::testing_package()
  if (is.null(pkg) || !nzchar(pkg)) pkg <- read.dcf('DESCRIPTION')[1, 'Package']
  fun <- get('enhancedROC', envir = asNamespace(pkg), inherits = FALSE)
  do.call(fun, utils::modifyList(list(data = er_daily_fixture(), outcome = 'y', positiveClass = 'P',
    validationNegative = NULL, predictors = 'x', detectImbalance = TRUE,
    showAnalysisSummary = TRUE, showClinicalReport = TRUE, showTableNotes = TRUE), list(...), keep.null = TRUE))
}
er_daily_set <- function(a, name, value) {
  option <- a$options$option(name)
  option$value <- value
}
er_daily_cols <- c('n_positive', 'n_negative', 'ratio', 'prevalence', 'prc_baseline',
  'imbalance_severity', 'recommendation')

test_that('ER01 pending selections clear every previously computed imbalance cell and recover', {
  cases <- list(list(name = 'positiveClass', value = NULL, restore = 'P'),
    list(name = 'positiveClass', value = '', restore = 'P'),
    list(name = 'outcome', value = NULL, restore = 'y'),
    list(name = 'predictors', value = NULL, restore = 'x'))
  for (case in cases) {
    r <- er_daily_run(); a <- r$analysis; table <- r$results$imbalanceMetrics
    previous <- table$asDF
    auc <- r$results$aucSummary$asDF
    titles <- lapply(er_daily_cols, function(col) table$getColumn(col)$title)
    expect_equal(previous$n_positive, 12)
    expect_equal(previous$n_negative, 18)
    expect_equal(previous$prevalence, .4)
    er_daily_set(a, case$name, case$value)
    a$init(); a$run()
    expect_true(a$complete)
    expect_equal(table$rowCount, 1)
    for (col in er_daily_cols) {
      expect_identical(table$getCell(col, rowNo = 1)$value, '', info = paste(case$name, col))
    }
    expect_identical(lapply(er_daily_cols, function(col) table$getColumn(col)$title), titles)
    expect_true(all(is.na(r$results$aucSummary$asDF$auc)))
    expect_identical(r$results$analysisSummary$content, '<div></div>')
    expect_identical(r$results$clinicalReport$content, '<div></div>')
    expect_null(r$results$rocCurvePlot$state)
    er_daily_set(a, case$name, case$restore)
    a$init(); a$run()
    expect_true(a$complete)
    expect_equal(table$asDF, previous)
    expect_equal(r$results$aucSummary$asDF, auc)
    expect_false(is.null(r$results$rocCurvePlot$state))
  }
})

test_that('ER01 refused positive class preserves prior results and recovers', {
  r <- er_daily_run(); a <- r$analysis
  previous <- r$results$imbalanceMetrics$asDF
  er_daily_set(a, 'positiveClass', 'Not observed')
  a$init()
  expect_error(a$run(), 'Invalid Positive Class Selection')
  expect_equal(r$results$imbalanceMetrics$asDF, previous)
  er_daily_set(a, 'positiveClass', 'P')
  a$init(); a$run()
  expect_true(a$complete)
  expect_equal(r$results$imbalanceMetrics$asDF, previous)
})

# Switching a selected column on a reused public analysis must equal a fresh public call.
test_that('ER02 current variable selections replace cached names on each public rerun', {
  # The R wrapper keeps only initially selected columns. Both columns used below are
  # selected initially; this tests option changes, not an engine dataset reload.
  for (changes in list(list(outcome = 'x2', positiveClass = '1', predictors = 'x'),
                       list(predictors = 'x2'))) {
    r <- er_daily_run(predictors = c('x', 'x2')); a <- r$analysis
    fresh <- do.call(er_daily_run, changes)
    expect_false(isTRUE(all.equal(r$results$aucSummary$asDF$auc,
      fresh$results$aucSummary$asDF$auc)))
    for (name in names(changes)) er_daily_set(a, name, changes[[name]])
    a$init(); expect_no_error(a$run())
    expect_true(a$complete)
    expect_equal(r$results$aucSummary$asDF, fresh$results$aucSummary$asDF)
    expect_equal(r$results$imbalanceMetrics$asDF, fresh$results$imbalanceMetrics$asDF)
    expect_equal(r$results$optimalCutoffSummary$asDF, fresh$results$optimalCutoffSummary$asDF)
    expect_identical(r$results$analysisSummary$content, fresh$results$analysisSummary$content)
    expect_identical(r$results$rocCurvePlot$state, fresh$results$rocCurvePlot$state)
    for (name in names(changes)) er_daily_set(a, name, switch(name, outcome = 'y', positiveClass = 'P', predictors = c('x', 'x2')))
    a$init(); expect_no_error(a$run())
    expect_equal(r$results$aucSummary$asDF, er_daily_run(predictors = c('x', 'x2'))$results$aucSummary$asDF)
  }
})
