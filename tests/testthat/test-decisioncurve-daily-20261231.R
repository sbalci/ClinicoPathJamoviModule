# DC31-01: an incomplete selection returns normally, so old computed tables must clear.
dc31_namespace <- function() {
  override <- getOption('dc31.replay.env')
  if (!is.null(override)) return(override)
  desc <- testthat::test_path('..','..','DESCRIPTION')
  pkg <- if(file.exists(desc)) read.dcf(desc,fields='Package')[[1L]] else testthat::testing_package()
  if(length(pkg)!=1L || is.na(pkg) || !nzchar(pkg)) stop('Missing package context')
  asNamespace(pkg)
}
dc31_fit <- function() {
  d <- data.frame(y=factor(rep(c('yes','no'),20),levels=c('yes','no')),
    p=rep(c(.8,.3,.5,.1),10),q=rep(c(.6,.4,.1,.9),10))
  do.call(get('decisioncurve',dc31_namespace()),list(data=d,outcome='y',outcomePositive='yes',
    models=c('p','q'),decisionRulePositive=NULL,showTable=TRUE,showPlot=TRUE,
    showBenefitRange=TRUE,weightedAUC=TRUE,calculateClinicalImpact=TRUE,
    showDecisionConsequences=TRUE,resourceUtilization=TRUE,costBenefitAnalysis=TRUE,
    showInterpretation=TRUE,compareModels=TRUE,multiModelComparison=TRUE,bootReps=100,
    showInterventionAvoided=TRUE,showRelativeUtility=TRUE,showStandardizedNetBenefit=TRUE))
}
dc31_tables <- c('resultsTable','benefitRangeTable','weightedAUCTable','clinicalImpactTable',
  'decisionConsequencesTable','resourceUtilizationTable','costBenefitTable',
  'comparisonTable','modelComparisonEnhanced')
dc31_images <- c('dcaPlot','clinicalImpactPlot','interventionsAvoidedPlot',
  'relativeUtilityPlot','standardizedNetBenefitPlot')

testthat::test_that('DC31-01 public valid-pending-valid reuse clears tables, notes and plots', {
  r <- dc31_fit(); a <- r$analysis
  expected <- lapply(setNames(dc31_tables,dc31_tables),function(nm)r[[nm]]$asDF)
  titles <- lapply(setNames(dc31_tables,dc31_tables),function(nm)
    vapply(r[[nm]]$columns,function(col)col$title,character(1)))
  for (choice in list(list('outcomePositive',NULL),list('outcomePositive',''),
                      list('models',NULL),list('outcome',NULL))) {
    key <- choice[[1L]]; opt <- a$options$option(key); old <- opt$value
    opt$value <- choice[[2L]]
    testthat::expect_no_error(a$run())
    for (nm in dc31_tables) {
      testthat::expect_equal(r[[nm]]$rowCount,0)
      testthat::expect_length(r[[nm]]$notes,0)
      testthat::expect_identical(vapply(r[[nm]]$columns,function(col)col$title,character(1)),
                                titles[[nm]])
    }
    for (nm in dc31_images) testthat::expect_null(r[[nm]]$state)
    for (nm in c('procedureNotes','summaryText'))
      testthat::expect_identical(r[[nm]]$content,'<div></div>')
    opt$value <- old
    testthat::expect_no_error(a$run())
    for (nm in dc31_tables) testthat::expect_equal(r[[nm]]$asDF,expected[[nm]])
    for (nm in dc31_images) testthat::expect_false(is.null(r[[nm]]$state))
  }
})

testthat::test_that('DC31-01 refusals retain the last valid results and recover', {
  r <- dc31_fit(); a <- r$analysis
  expected <- lapply(setNames(dc31_tables,dc31_tables),function(nm)r[[nm]]$asDF)
  states <- lapply(setNames(dc31_images,dc31_images),function(nm)r[[nm]]$state)
  opt <- a$options$option('outcomePositive'); opt$value <- 'not-a-level'
  testthat::expect_error(a$run(),'Positive Outcome Level Required')
  for (nm in dc31_tables) testthat::expect_equal(r[[nm]]$asDF,expected[[nm]])
  for (nm in dc31_images) testthat::expect_identical(r[[nm]]$state,states[[nm]])
  opt$value <- 'yes'; testthat::expect_no_error(a$run())
  for (nm in dc31_tables) testthat::expect_equal(r[[nm]]$asDF,expected[[nm]])
})
