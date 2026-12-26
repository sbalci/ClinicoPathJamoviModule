# DC26-01: inspect syntax trees only; never execute restored-option payloads.
dc26_namespace <- function() {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) read.dcf(description, fields = "Package")[[1L]]
             else testthat::testing_package()
  if (length(package) != 1L || is.na(package) || !nzchar(package))
    stop("Cannot determine package under test")
  asNamespace(package)
}
dc26_object <- function() {
  ns <- dc26_namespace()
  get("decisioncalculatorClass", ns, inherits = FALSE)$new(
    options = get("decisioncalculatorOptions", ns, inherits = FALSE)$new(),
    data = data.frame())
}
dc26_parse <- function(a) tryCatch(parse(text = a$asSource())[[1L]],
                                  error = function(e) NULL)

test_that("DC26-01 restored character values remain literals in every declared option", {
  ns <- dc26_namespace()
  option_names <- names(formals(get("decisioncalculator", ns, inherits = FALSE)))
  # Restored files bypass option constructors. The syntax pane can be regenerated
  # even when the option type check refuses computation. No payload is evaluated.
  values <- c('0.2", pprob = {stop("DC26_CANARY"); 0.4}, cutoff2 = "x',
              "trailing\\", "line1\nline2")
  for (name in option_names) {
    for (value in values) {
      a <- dc26_object()
      option <- a$options$option(name)
      option$value <- value
      call <- dc26_parse(a)
      expect_identical(if (is.null(call)) NULL else call[[name]], value,
                       info = paste(name, encodeString(value)))
      expect_identical(if (is.null(call)) NULL else names(as.list(call))[-1L], name,
                       info = paste(name, "must introduce no extra arguments"))
    }
  }
})

test_that("DC26-01 restored undeclared names and list values are omitted from syntax", {
  for (name in c("undeclared", 'TP = 1, pprob = {stop("DC26_CANARY"); 0.4}, cutoff2')) {
    a <- dc26_object()
    a$options$.addOption(jmvcore:::Option$new(name, 0.2))
    call <- dc26_parse(a)
    expect_false(is.null(call))
    expect_length(as.list(call)[-1L], 0L)
  }
  ns <- dc26_namespace()
  for (name in names(formals(get("decisioncalculator", ns, inherits = FALSE)))) {
    a <- dc26_object()
    option <- a$options$option(name)
    option$value <- list(value = 'quote" and slash\\')
    call <- dc26_parse(a)
    expect_false(is.null(call), info = name)
    expect_length(as.list(call)[-1L], 0L)
  }
})

test_that("DC26-01 valid scalar options keep the public syntax contract", {
  a <- dc26_object()
  values <- list(TP = 40, FN = 10, FP = 6, TN = 144, pp = TRUE,
                 pprob = 0.05, ci = TRUE, faganColors = "classic",
                 cutoff1 = 'Tümör "A" \\path', analysisUnit = "lesion")
  for (name in names(values)) {
    option <- a$options$option(name)
    option$value <- values[[name]]
  }
  call <- dc26_parse(a)
  expect_false(is.null(call))
  for (name in names(values)) expect_equal(call[[name]], values[[name]], info = name)
  expect_length(as.list(dc26_parse(dc26_object()))[-1L], 0L)
})

test_that("DC26-01 restored non-scalar values are omitted from scalar-option syntax", {
  ns <- dc26_namespace()
  values <- list(c('x", stop("DC26_VECTOR"), "y', "z"), c(1, 2),
                 c(TRUE, FALSE), numeric())
  for (name in names(formals(get("decisioncalculator", ns, inherits = FALSE)))) {
    for (value in values) {
      a <- dc26_object()
      option <- a$options$option(name)
      option$value <- value
      call <- dc26_parse(a)
      expect_false(is.null(call), info = name)
      expect_length(as.list(call)[-1L], 0L)
    }
  }
})
