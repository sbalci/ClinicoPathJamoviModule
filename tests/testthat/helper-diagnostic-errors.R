# Inspect refused analyses through the real jmvcore error handler. Public R API
# refusal is tested separately; this helper additionally checks engine state.
diagnostic_error_results <- function(analysis, data = data.frame(), ...) {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) read.dcf(description, fields = "Package")[[1L]]
             else testthat::testing_package()
  if (length(package) != 1L || is.na(package) || !nzchar(trimws(package)))
    stop("Cannot determine package under test", call. = FALSE)
  ns <- asNamespace(package)
  options <- do.call(get(paste0(analysis, "Options"), ns, inherits = FALSE)$new, list(...))
  object <- get(paste0(analysis, "Class"), ns, inherits = FALSE)$new(options = options, data = data)
  object$init()
  suppressWarnings(object$run(noThrow = TRUE))
  testthat::expect_identical(object$status, "error")
  testthat::expect_true(object$errored)
  testthat::expect_false(object$complete)
  object$results
}
