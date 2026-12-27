# DCMP27-01: parse syntax only; never evaluate malformed restored values.
cmp27_namespace <- function() {
  desc <- testthat::test_path('..', '..', 'DESCRIPTION')
  package <- if (file.exists(desc)) read.dcf(desc, fields = 'Package')[[1L]] else testthat::testing_package()
  if (length(package) != 1L || is.na(package) || !nzchar(package)) stop('Missing package context')
  asNamespace(package)
}
cmp27_object <- function() {
  ns <- cmp27_namespace()
  get('decisioncompareClass', ns, inherits = FALSE)$new(
    options = get('decisioncompareOptions', ns, inherits = FALSE)$new(), data = data.frame())
}
cmp27_parse <- function(a) tryCatch(parse(text = a$asSource())[[1L]], error = function(e) NULL)
cmp27_names <- function() setdiff(names(formals(get('decisioncompare', cmp27_namespace(), inherits = FALSE))), 'data')
cmp27_base_names <- function() names(as.list(cmp27_parse(cmp27_object())))[-1L]

test_that('DCMP27-01 every restored scalar string stays one literal argument', {
  base_names <- cmp27_base_names()
  values <- c('x", pprob = {stop("DCMP27_CANARY"); .4}, analysisUnit = "y', 'trailing\\', 'line1\nline2')
  for (name in cmp27_names()) for (value in values) {
    a <- cmp27_object(); option <- a$options$option(name); option$value <- value
    call <- cmp27_parse(a)
    expect_identical(if (is.null(call)) NULL else call[[name]], value, info = name)
    expect_identical(sort(if (is.null(call)) NULL else names(as.list(call))[-1L]), sort(union(base_names, name)), info = name)
    expect_false(anyDuplicated(names(as.list(call))[-1L]) > 0L, info = name)
  }
})

test_that('DCMP27-01 undeclared option names do not reach generated syntax', {
  for (name in c('undeclared', 'pprob = .3, analysisUnit')) {
    a <- cmp27_object(); a$options$.addOption(jmvcore:::Option$new(name, .2))
    call <- cmp27_parse(a)
    expect_false(is.null(call))
    expect_setequal(names(as.list(call))[-1L], cmp27_base_names())
  }
})

test_that('DCMP27-01 unsupported restored values are omitted', {
  values <- list(list(value = 'quote"\\'), c('x", stop("DCMP27_VECTOR"), "y', 'z'), c(1, 2), c(TRUE, FALSE), numeric())
  for (name in cmp27_names()) for (value in values) {
    a <- cmp27_object(); option <- a$options$option(name); option$value <- value
    call <- cmp27_parse(a)
    expect_false(is.null(call), info = name)
    expect_identical(sort(names(as.list(call))[-1L]), sort(setdiff(cmp27_base_names(), name)), info = name)
  }
})

test_that('DCMP27-01 ordinary options and required NULL levels retain their contract', {
  a <- cmp27_object()
  values <- list(gold = 'Tümör "A" \\path', goldPositive = '+', goldNegative = '-',
    test1 = 'Assay (1)', test1Positive = '+', test1Negative = '-',
    test2 = 'Assay 2', test2Positive = '+', test2Negative = '-',
    statComp = TRUE, ciMethod = 'exact', pp = TRUE, pprob = .05,
    niMargin = 80, analysisUnit = 'patient', referenceDescription = 'three "experts"')
  for (name in names(values)) { option <- a$options$option(name); option$value <- values[[name]] }
  call <- cmp27_parse(a); expect_false(is.null(call))
  for (name in names(values)) expect_equal(call[[name]], values[[name]], info = name)
  expect_identical(call[['test3Positive']], NULL)
  expect_identical(call[['test3Negative']], NULL)
  expect_identical(call[['data']], quote(data))
})
