# A refused run leaves the previous results in place (review guide section 5, round 11).
# Everything a reader sees: cells, notes, text, plot state and visible notices, all the way down.
# Output items (columns written to the data sheet) are left out: jamovi does not grey those.
refused_run_snapshot <- function(x) {
  if (inherits(x, "Output")) return(NULL)
  if (inherits(x, "Notice")) return(if (isTRUE(x$visible)) x$content)
  if (inherits(x, "Image")) return(x$state)
  if (inherits(x, "Table")) return(list(keys = x$rowKeys, notes = x$notes,
    cells = lapply(x$columns, function(col) lapply(col$cells, function(cell) cell$value))))
  if (inherits(x, "Group") || inherits(x, "Array"))
    return(stats::setNames(lapply(x$items, refused_run_snapshot), vapply(x$items, function(i) paste(i$name), "")))
  if (inherits(x, "Html") || inherits(x, "Preformatted")) x$content
}
refused_run_filled <- function(a) length(Filter(function(v) !is.null(v) && !v %in% c("", "<div></div>"), rapply(
  refused_run_snapshot(a$results), function(v) paste(base::format(v), collapse = " "), how = "unlist")))
refused_run_class <- function(name) {
  desc <- testthat::test_path("..", "..", "DESCRIPTION")
  ns <- asNamespace(if (file.exists(desc)) read.dcf(desc, "Package")[[1L]] else testthat::testing_package())
  if (!exists(paste0(name, "Class"), ns, inherits = FALSE)) testthat::skip(paste(name, "is not in this package"))
  function(data, ...) {
    a <- get(paste0(name, "Class"), ns, inherits = FALSE)$new(data = data,
      options = do.call(get(paste0(name, "Options"), ns, inherits = FALSE)$new, list(...)))
    a$init(); a$.__enclos_env__$private$.data <- data
    utils::capture.output(suppressWarnings(suppressMessages(a$.__enclos_env__$private$.run())))
    a
  }
}
# Run the same analysis again with changed options (or data), as jamovi does, then put them back.
refused_run_again <- function(a, data, ...) {
  vals <- list(...); o <- a$options; env <- o$.__enclos_env__$private$.env
  old <- stats::setNames(lapply(names(vals), function(n) env[[n]]), names(vals))
  set <- function(v) for (n in names(v)) { opt <- o$option(n); opt$value <- v[[n]]; assign(n, v[[n]], envir = env) }
  on.exit(set(old))
  set(vals)
  p <- a$.__enclos_env__$private; p$.data <- data
  utils::capture.output(suppressWarnings(suppressMessages(p$.run())))
  invisible(a)
}
expect_refused_run_keeps <- function(a, data, message, ...) {
  before <- refused_run_snapshot(a$results)
  testthat::expect_gt(refused_run_filled(a), 3)
  testthat::expect_error(refused_run_again(a, data, ...), message)
  testthat::expect_identical(refused_run_snapshot(a$results), before)
}

# library-audit 2026-12-29 meddecide [MEDIUM] DONE: validation comes before any clearing.
test_that("a refused nogoldstandard run leaves the previous results in place", {
  run <- refused_run_class("nogoldstandard")
  set.seed(1); sick <- rep(c(TRUE, FALSE), c(60, 90))
  call <- function() factor(ifelse(ifelse(sick, stats::runif(150) < .85, stats::runif(150) < .1), "pos", "neg"))
  d <- data.frame(a = call(), b = call(), c = call(), e = call())
  a <- run(d, test1 = "a", test1Positive = "pos", test2 = "b", test2Positive = "pos", test3 = "c", test3Positive = "pos",
           test4 = "e", test4Positive = "pos", showSummary = TRUE, verbose = TRUE, showMethodGuide = TRUE)
  expect_false(is.null(a$results$agreement_plot$state))
  expect_refused_run_keeps(a, d[0, ], "no rows")
  expect_refused_run_keeps(a, d, "selected more than once", test2 = "a")
  gap <- d; gap$a[1:5] <- NA; gap$b <- factor("neg", levels = c("neg", "pos"))   # warns about exclusions, then refuses
  expect_refused_run_keeps(a, gap, "Only one result was observed")
  gap$b <- d$b
  refused_run_again(a, gap)
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "Excluded 5 case")
  refused_run_again(a, d, test2 = NULL, test3 = NULL, test4 = NULL)
  expect_null(a$results$agreement_plot$state)
  expect_equal(a$results$test_metrics$rowCount, 0)
  expect_identical(a$results$clinical_summary$content, "")
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "requires at least 3 tests")
  expect_refused_run_keeps(refused_run_again(a, d), d[0, ], "no rows")               # filled again after the welcome state
})

test_that("a refused lassologistic run leaves the previous results in place", {
  run <- refused_run_class("lassologistic")
  set.seed(2); x1 <- stats::rnorm(120); x2 <- stats::rnorm(120)
  d <- data.frame(y = factor(ifelse(x1 + stats::rnorm(120) > 0, "yes", "no")), x1 = x1, x2 = x2, x3 = stats::rnorm(120),
                  id = seq_len(120))
  a <- run(d, outcome = "y", outcomeLevel = "yes", explanatory = c("x1", "x2", "x3"), nfolds = 5, showSummary = TRUE,
           showVariableImportance = TRUE)
  expect_false(is.null(a$results$cv_plot$state))
  expect_refused_run_keeps(a, d, "only once", explanatory = c("x1", "x1"))
  expect_refused_run_keeps(a, transform(d, x2 = 1, x3 = 1), "non-constant")
  expect_refused_run_keeps(a, d[c(which(d$y == "yes"), which(d$y == "no")[1:4]), ], "at least 5 cases")
  refused_run_again(a, d, explanatory = "x1")
  expect_null(a$results$cv_plot$state)
  expect_equal(a$results$coefficients$rowCount, 0)
})
