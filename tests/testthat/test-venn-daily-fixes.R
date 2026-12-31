library(testthat)
test_that('deselecting clears prior Venn results, refused reruns keep them, and both recover', {
 ns <- asNamespace('ClinicoPath')
 d <- data.frame(A=factor(c('Yes','Yes','No','No')), B=factor(c('Yes','No','Yes','No')))
 for (bad in c('empty','missing','deselected')) {
  a <- get('vennClass',ns)$new(options=get('vennOptions',ns)$new(var1='A',var2='B',var1true='Yes',var2true='Yes',clinicalSummary=TRUE,reportSentences=TRUE,showSetCalculations=TRUE,showMembershipTable=TRUE),data=d)
  a$init(); a$run()
  expect_equal(a$results$summary$asDF$trueCount,c(2L,2L))
  p <- a$.__enclos_env__$private
  opt <- a$options$option('var2')
  shown <- function() list(a$results$summary$asDF, a$results$membershipTable$asDF,
   lapply(c('clinicalSummary','reportSentences','setCalculations'), function(nm) a$results[[nm]]$content),
   lapply(c('plotGgvenn','plotGgVennDiagram','plotUpsetR','plotComplexUpset'), function(nm) a$results[[nm]]$state))
  before <- shown()
  if (bad=='empty') p$.data <- d[FALSE,,drop=FALSE]
  if (bad=='missing') { z <- d; z$A[] <- NA; p$.data <- z }
  if (bad=='deselected') opt$value <- NULL
  if (bad == "empty") {
   expect_error(a$run(), "Dataset is empty")
  } else if (bad == "missing") {
   expect_error(a$run(), "contains only missing values")
  } else {
   a$run()
   for (nm in c('clinicalSummary','reportSentences','setCalculations'))
    expect_false(grepl('[0-9]',as.character(a$results[[nm]]$content)),info=paste(bad,nm))
   for (nm in c('plotGgvenn','plotGgVennDiagram','plotUpsetR','plotComplexUpset'))
    expect_null(a$results[[nm]]$state,info=paste(bad,nm))
   expect_equal(a$results$membershipTable$rowCount,0L,info=bad)
   sm <- a$results$summary$asDF
   expect_true(all(is.na(sm$trueCount)),info=bad)
  }
  if (bad != 'deselected') expect_identical(shown(), before, info=bad)
  p$.data <- d; opt$value <- 'B'; a$run()
  expect_equal(a$results$summary$asDF$trueCount,c(2L,2L))
 }
})
