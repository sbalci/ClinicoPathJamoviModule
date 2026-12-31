library(testthat)
test_that('vartree clears computed outputs when unset, keeps them when refused, and recovers', {
  d <- data.frame(Stage=factor(c('I','I','II','II','II','I')))
  for (mode in c('empty','unset','excluded')) {
    opts <- ClinicoPath:::vartreeOptions$new(vars='Stage', pattern=TRUE, ptable=TRUE, showInterpretation=TRUE, excl=TRUE)
    a <- ClinicoPath:::vartreeClass$new(options=opts, data=d)
    p <- a$.__enclos_env__$private
    p$.run()
    expect_match(as.character(a$results$reportSentence$content), 'N=6', fixed=TRUE)
    expect_match(as.character(a$results$text1$content), '<svg', fixed=TRUE)
    shown <- function() list(a$results$text1$content, a$results$reportSentence$content,
      a$results$interpretation$content, a$results$text2$asDF)
    before <- shown()
    if (mode=='empty') p$.data <- d[FALSE,,drop=FALSE]
    if (mode=='unset') { o <- opts$option('vars'); o$value <- NULL }
    if (mode=='excluded') p$.data <- data.frame(Stage=factor(rep(NA_character_,6)))
    if (mode == "empty") {
      expect_error(p$.run(), "dataset has no rows")
    } else if (mode == "excluded") {
      expect_error(p$.run(), "All cases were removed")
    } else {
      p$.run()
    }
    if (mode == 'unset') {
      for (id in c('text1','reportSentence','interpretation')) {
        expect_true(all(!nzchar(trimws(as.character(a$results[[id]]$content)))), info=paste(mode,id))
      }
      expect_equal(a$results$text2$rowCount, 0L, info=paste(mode,'text2'))
      expect_false(grepl('Analysis Complete', as.character(.native_notice_text(a$results)), fixed=TRUE))
    } else {
      expect_identical(shown(), before, info=mode)
    }
    p$.data <- d; o <- opts$option('vars'); o$value <- 'Stage'; p$.run()
    expect_match(as.character(a$results$reportSentence$content), 'N=6', fixed=TRUE)
    expect_match(as.character(a$results$text1$content), '<svg', fixed=TRUE)
  }
})
