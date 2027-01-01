# Inspect retained guidance through the same noThrow/status contract as the engine.
.audit_failed_result <- function(name, ...) {
  args <- list(...)
  pkg <- local({
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) {
      read.dcf(description, fields = "Package")[1, 1]
    } else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(package))
      stop("The package under test could not be determined.")
    package
  })
  ns <- asNamespace(pkg)
  data <- args$data
  args$data <- NULL
  options <- do.call(get(paste0(name, "Options"), ns, inherits = FALSE)$new, args)
  analysis <- get(paste0(name, "Class"), ns, inherits = FALSE)$new(options = options, data = data)
  analysis$init(noThrow = TRUE)
  analysis$run(noThrow = TRUE)
  testthat::expect_identical(analysis$status, "error")
  analysis$results
}
# The sentence jamovi shows over a refused analysis; the result panels keep the previous run.
refusal_message <- function(results) results$.__enclos_env__$private$.error
run_singlearm_failed <- function(...) .audit_failed_result("singlearm", ...)

# The rows known from the options are laid out before the run. When there is no result they stay
# and only their label columns have text: the values that a table shows, without those columns.
shown_values <- function(table, labels = character()) {
    values <- unlist(lapply(table$columns[setdiff(names(table$columns), labels)],
                            function(column) lapply(column$cells, function(cell) cell$value)))
    as.character(values[!is.na(values) & nzchar(values)])
}
