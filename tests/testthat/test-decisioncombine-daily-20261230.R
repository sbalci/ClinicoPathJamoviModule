# DCB30-01: inspect parsed syntax; malformed restored strings are never evaluated.
dcb30_namespace <- function() {
  override <- getOption('dcb30.replay.env')
  if (!is.null(override)) return(override)
  desc <- testthat::test_path('..', '..', 'DESCRIPTION')
  package <- if (file.exists(desc)) read.dcf(desc, fields = 'Package')[[1L]] else testthat::testing_package()
  if (length(package) != 1L || is.na(package) || !nzchar(package)) stop('Missing package context')
  asNamespace(package)
}
dcb30_object <- function() {
  ns <- dcb30_namespace()
  get('decisioncombineClass', ns)$new(
    options = get('decisioncombineOptions', ns)$new(gold = 'Reference', test1 = 'Assay'),
    data = data.frame())
}
dcb30_parse <- function(a) tryCatch(parse(text = a$asSource())[[1L]], error = function(e) NULL)
dcb30_names <- function() setdiff(names(formals(get('decisioncombine', dcb30_namespace()))), 'data')
dcb30_base_names <- function() names(as.list(dcb30_parse(dcb30_object())))[-1L]

test_that('DCB30-01 restored scalar strings remain single literal arguments', {
  base_names <- dcb30_base_names()
  values <- c('x", seed = {stop("DCB30_CANARY"); 42}, filterPattern = "y', 'trailing\\', 'line1\nline2')
  for (name in dcb30_names()) for (value in values) {
    a <- dcb30_object(); option <- a$options$option(name); option$value <- value
    call <- dcb30_parse(a)
    expect_identical(if (is.null(call)) NULL else call[[name]], value, info = name)
    expect_identical(sort(if (is.null(call)) NULL else names(as.list(call))[-1L]),
                     sort(union(base_names, name)), info = name)
    expect_false(anyDuplicated(names(as.list(call))[-1L]) > 0L, info = name)
  }
})

test_that('DCB30-01 undeclared restored option names are omitted', {
  for (name in c('undeclared', 'seed = 7, filterPattern')) {
    a <- dcb30_object(); a$options$.addOption(jmvcore:::Option$new(name, .2))
    call <- dcb30_parse(a)
    expect_false(is.null(call))
    expect_identical(sort(names(as.list(call))[-1L]), sort(dcb30_base_names()))
  }
})

test_that('DCB30-01 unsupported restored lists and vectors are omitted', {
  values <- list(list(value = 'quote"\\'), c('x", stop("DCB30_VECTOR"), "y', 'z'), c(1, 2), c(TRUE, FALSE), numeric())
  for (name in dcb30_names()) for (value in values) {
    a <- dcb30_object(); option <- a$options$option(name); option$value <- value
    call <- dcb30_parse(a)
    expect_false(is.null(call), info = name)
    expect_identical(sort(names(as.list(call))[-1L]), sort(setdiff(dcb30_base_names(), name)), info = name)
  }
})

test_that('DCB30-01 valid options, data placeholder and required NULL levels survive', {
  a <- dcb30_object()
  values <- list(gold = 'Tümör "A" \\path', goldPositive = '+', test1 = 'Assay (1)',
    test1Positive = '+', test2 = 'Assay 2', test2Positive = '+',
    showIndividual = TRUE, showFrequency = TRUE, showCITables = FALSE,
    nBoot = 200L, seed = 12L, filterStatistic = 'sens', filterPattern = 'mixed')
  for (name in names(values)) { option <- a$options$option(name); option$value <- values[[name]] }
  call <- dcb30_parse(a); expect_false(is.null(call))
  for (name in names(values)) expect_equal(call[[name]], values[[name]], info = name)
  expect_identical(call[['test3Positive']], NULL)
  expect_true('test3Positive' %in% names(as.list(call)))
  expect_identical(call[['data']], quote(data))
})
