# NGS28-01: parse syntax only; never evaluate malformed restored values.
ngs28_namespace <- function() {
  desc <- testthat::test_path('..', '..', 'DESCRIPTION')
  package <- if (file.exists(desc)) read.dcf(desc, fields = 'Package')[[1L]] else testthat::testing_package()
  if (length(package) != 1L || is.na(package) || !nzchar(package)) stop('Missing package context')
  asNamespace(package)
}
ngs28_object <- function() {
  ns <- ngs28_namespace()
  get('nogoldstandardClass', ns, inherits = FALSE)$new(
    options = get('nogoldstandardOptions', ns, inherits = FALSE)$new(), data = data.frame())
}
ngs28_parse <- function(a) tryCatch(parse(text = a$asSource())[[1L]], error = function(e) NULL)
ngs28_names <- function() setdiff(names(formals(get('nogoldstandard', ngs28_namespace(), inherits = FALSE))), 'data')
ngs28_base_names <- function() names(as.list(ngs28_parse(ngs28_object())))[-1L]

test_that('NGS28-01 every restored scalar string stays one literal argument', {
  base_names <- ngs28_base_names()
  values <- c('x", pprob = {stop("NGS28_CANARY"); .4}, analysisUnit = "y', 'trailing\\', 'line1\nline2')
  for (name in ngs28_names()) for (value in values) {
    a <- ngs28_object(); option <- a$options$option(name); option$value <- value
    call <- ngs28_parse(a)
    expect_identical(if (is.null(call)) NULL else call[[name]], value, info = name)
    expect_identical(sort(if (is.null(call)) NULL else names(as.list(call))[-1L]), sort(union(base_names, name)), info = name)
    expect_false(anyDuplicated(names(as.list(call))[-1L]) > 0L, info = name)
  }
})

test_that('NGS28-01 undeclared option names do not reach generated syntax', {
  for (name in c('undeclared', 'pprob = .3, analysisUnit')) {
    a <- ngs28_object(); a$options$.addOption(jmvcore:::Option$new(name, .2))
    call <- ngs28_parse(a)
    expect_false(is.null(call))
    expect_setequal(names(as.list(call))[-1L], ngs28_base_names())
  }
})

test_that('NGS28-01 unsupported restored values are omitted', {
  values <- list(list(value = 'quote"\\'), c('x", stop("NGS28_VECTOR"), "y', 'z'), c(1, 2), c(TRUE, FALSE), numeric())
  for (name in ngs28_names()) for (value in values) {
    a <- ngs28_object(); option <- a$options$option(name); option$value <- value
    call <- ngs28_parse(a)
    expect_false(is.null(call), info = name)
    expect_identical(sort(names(as.list(call))[-1L]), sort(setdiff(ngs28_base_names(), name)), info = name)
  }
})

test_that('NGS28-01 ordinary options and required NULL levels retain their contract', {
  a <- ngs28_object()
  values <- list(test1 = 'Tümör "A" \\path', test1Positive = '+',
    test2 = 'Assay (2)', test2Positive = '+', test3 = 'Assay 3', test3Positive = '+',
    method = 'composite', bootstrap = TRUE, nboot = 100L, alpha = .1,
    seed = 23L, verbose = TRUE, showSummary = TRUE, clinicalPreset = 'tumor_markers')
  for (name in names(values)) { option <- a$options$option(name); option$value <- values[[name]] }
  call <- ngs28_parse(a); expect_false(is.null(call))
  for (name in names(values)) expect_equal(call[[name]], values[[name]], info = name)
  expect_identical(call[['test4Positive']], NULL)
  expect_identical(call[['test5Positive']], NULL)
  expect_identical(call[['data']], quote(data))
})

# NGS28-03: a normal incomplete-selection return must not expose old computed output.
test_that('NGS28-03 incomplete selections clear results and recover on the same instance', {
  ns <- ngs28_namespace()
  pat <- expand.grid(t1=0:1,t2=0:1,t3=0:1)
  dat <- pat[rep(1:8,c(305,55,85,95,135,65,55,205)),]
  dat[] <- lapply(dat,function(x) factor(x,levels=0:1))
  for (method in c('composite','latent_class')) {
    opts <- get('nogoldstandardOptions',ns,inherits=FALSE)$new(
      test1='t1',test1Positive='1',test2='t2',test2Positive='1',
      test3='t3',test3Positive='1',method=method,verbose=TRUE,showSummary=TRUE)
    a <- get('nogoldstandardClass',ns,inherits=FALSE)$new(options=opts,data=dat)
    a$run()
    metric <- a$results$test_metrics$asDF
    prevalence <- a$results$prevalence$asDF
    expect_true(nzchar(a$results$diagnostics$content))
    for (incomplete in c('missing_positive','one_test')) {
      unset <- if(incomplete=='missing_positive')'test3Positive' else
        c('test2','test2Positive','test3','test3Positive')
      for(n in unset) {o<-opts$option(n);o$value<-NULL}
      a$run()
      for(n in c('agreement_stats','test_metrics','crosstab','model_fit','conditional_dependence'))
        expect_equal(a$results[[n]]$rowCount,0,info=paste(method,incomplete,n))
      expect_true(all(is.na(unlist(a$results$prevalence$asDF))),info=method)
      expect_null(a$results$agreement_plot$state,info=method)
      expect_identical(a$results$diagnostics$content,'',info=method)
      expect_identical(a$results$clinical_summary$content,'',info=method)
      for(n in c('test2','test3')) {o<-opts$option(n);o$value<-if(n=='test2')'t2' else 't3'}
      for(n in c('test2Positive','test3Positive')) {o<-opts$option(n);o$value<-'1'}
      a$run()
      expect_equal(a$results$test_metrics$asDF,metric,tolerance=1e-8)
      expect_equal(a$results$prevalence$asDF,prevalence,tolerance=1e-8)
    }
    o<-opts$option('verbose');o$value<-FALSE;a$run()
    expect_identical(a$results$diagnostics$content,'')
  }
})
