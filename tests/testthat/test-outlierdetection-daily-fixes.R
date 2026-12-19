library(testthat)
test_that('OD01 invalid reruns clear previous computed outputs and recover', {
  ns <- asNamespace('ClinicoPath')
  opts <- get('outlierdetectionOptions', ns)$new(vars='x', method_category='univariate', univariate_methods='zscore', show_method_comparison=TRUE, show_visualization=TRUE, show_exclusion_summary=TRUE, show_interpretation=TRUE)
  dat <- data.frame(x=c(seq(-1,1,length.out=39),20))
  obj <- get('outlierdetectionClass', ns)$new(options=opts, data=dat)
  p <- obj$.__enclos_env__$private
  html_panels <- c('outlier_summary','exclusion_recommendations','interpretation')
  for (invalid in c('unset','empty','missing')) {
    p$.data <- dat; opt <- opts$option('vars'); opt$value <- 'x'; p$.run()
    expect_gt(obj$results$outlier_table$rowCount, 0L)
    expect_true(nchar(as.character(obj$results$outlier_summary$content))>100)
    expect_false(is.null(obj$results$plot$state))
    if (invalid=='unset') opt$value <- character(0)
    if (invalid=='empty') p$.data <- dat[FALSE,,drop=FALSE]
    if (invalid=='missing') p$.data <- data.frame(x=rep(NA_real_,40))
    if (invalid == "missing") {
      expect_error(p$.run(), "0 of 40 rows")
    } else {
      p$.run()
    }
    for (panel in html_panels) {
      expect_false(any(nzchar(trimws(as.character(obj$results[[panel]]$content)))),
                   info = paste(invalid, panel))
    }
    expect_equal(obj$results$outlier_table$rowCount, 0L, info=invalid)
    expect_equal(obj$results$method_comparison$rowCount, 0L, info=invalid)
    expect_null(obj$results$plot$state, info=invalid)
    p$.data <- dat; opt$value <- 'x'; p$.run()
    expect_gt(obj$results$outlier_table$rowCount, 0L)
    expect_true(nchar(as.character(obj$results$outlier_summary$content))>100)
    expect_false(is.null(obj$results$plot$state))
  }
})
