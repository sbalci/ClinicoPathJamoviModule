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
test_that("a refused multisurvival run leaves the previous results in place", {
  run <- refused_run_class("multisurvival")
  set.seed(3); n <- 160; x <- stats::rnorm(n); arm <- factor(rep(c("A", "B"), n / 2))
  time <- stats::rexp(n, .03 * exp(.5 * x + .6 * (arm == "B")))
  d <- data.frame(time = round(pmin(time, 60), 2) + .1, status = factor(ifelse(time < 60, "Dead", "Alive")), arm = arm, x = x)
  a <- run(d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", explanatory = "arm", contexpl = "x",
           hr = TRUE, ph_cox = TRUE, km = TRUE, person_time = TRUE, calculateRiskScore = TRUE, showExplanations = TRUE,
           showSummaries = TRUE)
  expect_false(is.null(a$results$plot$state))
  expect_refused_run_keeps(a, d, "must be different variables", elapsedtime = "status")
  expect_refused_run_keeps(a, d, "cannot also be predictors", explanatory = "status")
  expect_refused_run_keeps(a, transform(d, time = replace(time, 3, -5)), "Negative survival times")
  expect_refused_run_keeps(a, transform(d, time = replace(time, 3, Inf)), "finite follow-up")
  expect_refused_run_keeps(a, d, "No complete records", uselandmark = TRUE, landmark = 100)
  expect_refused_run_keeps(a, transform(d, arm = factor("A", levels = c("A", "B"))), "only one value")   # the last check
  cleared <- function() {
    expect_null(a$results$plot$state)
    expect_false(grepl("Hazard|HR", paste(a$results$text$content, collapse = "")))
    expect_identical(a$results$riskScoreMetrics$content %in% c("", "<div></div>") || is.null(a$results$riskScoreMetrics$content), TRUE)
  }
  refused_run_again(a, d, explanatory = NULL, contexpl = NULL)                                # nothing to model
  cleared()
  refused_run_again(a, d)
  refused_run_again(a, transform(d, status = factor("Alive", levels = c("Alive", "Dead"))))   # no event: ends normally
  cleared()
})

test_that("a refused outcomeorganizer run leaves the previous results in place", {
  run <- refused_run_class("outcomeorganizer")
  d <- data.frame(id = rep(1:40, each = 2), time = rep(c(5, 9), 40), adm = 7,
                  status = factor(rep(c("AWOD", "DOD", "AWD", "DOOC"), each = 2, length.out = 80)))
  a <- run(d, outcome = "status", multievent = TRUE, dod = "DOD", dooc = "DOOC", awd = "AWD", awod = "AWOD",
           analysistype = "compete", patientID = "id", followupTime = "time", useHierarchy = TRUE, eventPriority = 1,
           outputTable = TRUE, diagnostics = TRUE, visualization = TRUE, showNaturalSummary = TRUE, showGlossary = TRUE)
  expect_false(is.null(a$results$outcomeViz$state))
  expect_refused_run_keeps(a, d[0, ], "no \\(complete\\) rows")
  expect_refused_run_keeps(a, d, "none is selected", analysistype = "rfs")
  expect_refused_run_keeps(a, d, "must be 1 or greater", eventPriority = 0)
  clash <- transform(d, time = NA_real_, status = factor(rep(c("DOD", "DOOC"), 40), levels = levels(d$status)))
  expect_refused_run_keeps(a, clash, "Conflicting causes of death")                            # the last check
  refused_run_again(a, d, dod = NULL, dooc = NULL, awd = NULL, awod = NULL)                    # ends normally
  for (panel in c("summary", "naturalSummary", "eventRecodeInfo")) expect_identical(a$results[[panel]]$content, "<div></div>")
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "no outcome level has been assigned")
  refused_run_again(a, d)
  refused_run_again(a, d, outcome = NULL)
  for (panel in c("summary", "naturalSummary", "eventRecodeInfo")) expect_identical(a$results[[panel]]$content, "<div></div>")
  expect_match(a$results$todo$content, "outcome", ignore.case = TRUE)                          # the welcome panel
  expect_false(grepl("DOOC", paste(.native_notice_of(a$results, "WARNING"), .native_notice_of(a$results, "INFO"))))
})

test_that("a refused lassocox run leaves the previous results in place", {
  run <- refused_run_class("lassocox")
  set.seed(4); n <- 120; x1 <- stats::rnorm(n); time <- stats::rexp(n, .03 * exp(x1))
  d <- data.frame(time = pmin(time, 60) + .1, status = factor(ifelse(time < 40, "Dead", "Alive")), x1 = x1,
                  x2 = stats::rnorm(n), x3 = stats::rnorm(n))
  a <- run(d, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead", censorLevel = "Alive",
           explanatory = c("x1", "x2", "x3"), nfolds = 5, showSummary = TRUE, showExplanations = TRUE,
           showVariableImportance = TRUE, showModelComparison = TRUE)
  expect_false(is.null(a$results$cv_plot$state))
  expect_refused_run_keeps(a, d, "must be different variables", elapsedtime = "status")
  expect_refused_run_keeps(a, d, "is not present", outcomeLevel = "Relapse")
  expect_refused_run_keeps(a, transform(d, time = replace(time, 2, 0)), "contains zero values")
  expect_refused_run_keeps(a, transform(d, x2 = 1, x3 = 1), "At least two non-constant.*Removed constant explanatory variables: x2, x3")
  expect_refused_run_keeps(a, transform(d, x1 = 1, x2 = 1, x3 = 1), "No valid explanatory.*Removed constant explanatory variables: x1, x2, x3")
  few <- d; few$status[which(few$status == "Dead")[-(1:2)]] <- "Alive"
  expect_refused_run_keeps(a, few, "at least 3 events and 3 censored")   # the last check
  refused_run_again(a, d, explanatory = NULL)
  expect_null(a$results$cv_plot$state)
  expect_equal(a$results$coefficients$rowCount, 0)
  expect_true(is.na(a$results$performance$getCell(rowNo = 1, "value")$value))
})
