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
test_that("a refused diagnosticmeta run leaves the previous results in place", {
  run <- refused_run_class("diagnosticmeta")
  d <- data.frame(s = paste("Study", 1:8), tp = c(45, 38, 60, 25, 71, 33, 52, 48), fp = c(5, 8, 3, 6, 9, 4, 7, 2),
                  fn = c(6, 9, 5, 7, 10, 3, 8, 4), tn = c(90, 70, 85, 60, 95, 66, 80, 77))
  a <- run(d, study = "s", true_positives = "tp", false_positives = "fp", false_negatives = "fn", true_negatives = "tn",
           heterogeneity_analysis = TRUE, publication_bias = TRUE, forest_plot = TRUE, sroc_plot = TRUE, funnel_plot = TRUE,
           show_individual_studies = TRUE, show_analysis_summary = TRUE, show_interpretation = TRUE)
  expect_false(is.null(a$results$forestplot$state))
  expect_refused_run_keeps(a, d, "different column", true_positives = "fp")
  expect_refused_run_keeps(a, transform(d, tp = replace(tp, 1, Inf)), "Infinite")
  few <- transform(d, tp = replace(tp, 1:6, NA), s = "same")     # excludes and warns, then refuses
  expect_refused_run_keeps(a, few, "At least 3 studies.*6 of 8 studies were excluded.*leaving 2.*Missing counts: 6")
  halves <- transform(d, tp = replace(tp, 1:6, 4.5), fn = replace(fn, 7, NA))
  expect_refused_run_keeps(a, halves, "6 study/studies have fractional counts.*7 of 8 studies were excluded.*Missing counts: 1")
  refused_run_again(a, transform(d, tp = replace(tp, 1, NA)))
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "were excluded before analysis")
  refused_run_again(a, d, true_positives = NULL)
  expect_null(a$results$forestplot$state)
  expect_equal(a$results$individualstudies$rowCount, 0)
  expect_true(all(is.na(a$results$bivariateresults$asDF$estimate)))
  expect_true(a$results$instructions$visible)
})

test_that("a refused ihcheterogeneity run leaves the previous results in place", {
  run <- refused_run_class("ihcheterogeneity")
  w <- c(12, 25, 31, 44, 52, 60, 71, 83, 38, 19)
  d <- data.frame(w = w, b1 = w + c(1, -2, 3, 0, 2, -1, 4, -3, 1, 2), b2 = w + c(-1, 2, 1, 3, -2, 0, 1, 2, -4, 1),
                  r = factor(rep(c("core", "edge"), 5)))
  a <- run(d, wholesection = "w", biopsy1 = "b1", biopsy2 = "b2", spatial_id = "r", compareCompartments = TRUE,
           showInterpretation = TRUE, showSummary = TRUE, showReportSentences = TRUE, showAssumptions = TRUE)
  expect_false(is.null(a$results$biopsyplot$state))
  expect_refused_run_keeps(a, d[0, ], "no rows")
  expect_refused_run_keeps(a, transform(d, w = NA_real_), "has no values", biopsies = "b1")   # warns first
  expect_refused_run_keeps(a, transform(d, b1 = replace(b1, 2, Inf)), "Infinite")
  expect_refused_run_keeps(a, d[1:3, ], "Insufficient data")
  expect_refused_run_keeps(a, d[c("w", "b1", "b2")], "Spatial ID variable")
  refused_run_again(a, d, biopsies = "b1")
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "selected more than once")
  refused_run_again(a, d, biopsy1 = NULL, biopsy2 = NULL)
  expect_null(a$results$biopsyplot$state)
  expect_equal(a$results$reproducibilitytable$rowCount, 0)
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "Select at least one regional measurement")
})

test_that("a refused pathagreement run leaves the previous results in place", {
  run <- refused_run_class("pathagreement")
  g <- c("Low", "High", "Mid", "Low", "High", "Mid", "Low", "High", "Mid", "Low", "High", "Mid")
  d <- data.frame(a = factor(g), b = factor(replace(g, 2, "Mid")), c = factor(replace(g, 5, "Low")), ref = factor(g))
  a <- run(d, vars = c("a", "b", "c"), heatmap = TRUE, pairwiseAnalysis = TRUE, categoryAnalysis = TRUE, sft = TRUE,
           performClustering = TRUE, showClinicalSummary = TRUE, consensus = TRUE)
  expect_false(is.null(a$results$heatmapPlot$state))
  expect_refused_run_keeps(a, d[1, ], "at least 2 cases")
  expect_refused_run_keeps(a, d, "separate column", referenceStandard = "a")
  expect_refused_run_keeps(a, d, "Target kappa", sampleSizePlanning = TRUE, targetKappa = 1)
  one <- d; for (v in c("a", "b", "c")) one[[v]] <- factor("Low", levels = c("Low", "Mid"))   # warns about unused levels, then refuses
  expect_refused_run_keeps(a, one, "at least 2 categories")
  apart <- d; apart$a[1:8] <- NA; apart$b[5:12] <- NA; apart$c[] <- NA
  expect_refused_run_keeps(a, apart, "No jointly complete cases", pairwiseAnalysis = FALSE)
  refused_run_again(a, d[1:8, ])
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "Very few complete cases")
  refused_run_again(a, d, vars = NULL)
  expect_null(a$results$heatmapPlot$state)
  expect_equal(a$results$styleSummaryTable$rowCount, 0)
  expect_false(grepl("Very few complete cases", paste(unlist(refused_run_snapshot(a$results)), collapse = " ")))
})

test_that("a refused swimmerplot run leaves the previous results in place", {
  run <- refused_run_class("swimmerplot")
  d <- data.frame(id = paste0("P", 1:6), start = 0, end = c(5, 8, 12, 3, 9, 15), resp = factor(c("CR", "PR", "SD", "PD", "PR", "CR")))
  a <- run(d, patientID = "id", startTime = "start", endTime = "end", responseVar = "resp",
           showCopyReady = TRUE, exportTimeline = TRUE, exportSummary = TRUE)
  expect_false(is.null(a$results$plot$state))
  expect_refused_run_keeps(a, transform(d, end = replace(end, 1, Inf)), "Infinite")
  # These two also write guidance into the setup panel; every result stays.
  before <- refused_run_snapshot(a$results)
  kept <- setdiff(names(before), "instructions")
  expect_error(refused_run_again(a, d, timeType = "datetime"), "numeric values")
  expect_identical(refused_run_snapshot(a$results)[kept], before[kept])
  expect_match(a$results$instructions$content, "Raw values")
  expect_error(refused_run_again(a, transform(d, end = -1)), "No valid data rows")
  expect_identical(refused_run_snapshot(a$results)[kept], before[kept])
  refused_run_again(a, transform(d, end = replace(end, 1, -1)))
  expect_equal(a$results$summary$asDF$value[1], 5)
  refused_run_again(a, d, endTime = NULL)
  expect_null(a$results$plot$state)
  expect_equal(a$results$timelineData$rowCount, 0)
  expect_true(all(is.na(a$results$summary$asDF$value)))
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "End Time is still empty")
})

test_that("a refused waterfall run leaves the previous results in place", {
  run <- refused_run_class("waterfall")
  d <- data.frame(id = rep(paste0("P", 1:6), each = 2), t = rep(c(0, 3), 6),
                  r = c(0, -100, 0, -45, 0, -10, 0, 30, 0, -35, 0, 5), g = factor(rep(c("A", "B"), each = 6)))
  a <- run(d, patientID = "id", responseVar = "r", timeVar = "t", groupVar = "g", showSpiderPlot = TRUE,
           showResponseDuration = TRUE, generateCopyReadyReport = TRUE, showClinicalSummary = TRUE)
  expect_false(is.null(a$results$waterfallplot$state))
  expect_gt(a$results$clinicalMetrics$rowCount, 0)
  expect_refused_run_keeps(a, transform(d, r = 50 + seq_len(12)), "raw tumor measurements")
  none <- transform(d, r = NA_real_, id = replace(id, 1, NA))    # warns about the missing ID, then refuses
  expect_refused_run_keeps(a, none, "No patients with valid response data")
  refused_run_again(a, transform(d, id = replace(id, 1, NA)))
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "no patient ID were excluded")
  refused_run_again(a, d, responseVar = NULL)
  expect_equal(a$results$clinicalMetrics$rowCount, 0)
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "Response Measurement is still empty")
})
