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
test_that("a refused benford run leaves the previous results in place", {
  run <- refused_run_class("benford")
  d <- data.frame(x = c(1.02^(1:300), 11.5), few = c(1:20, rep(NA, 281)), neg = c(-1, 0, 1.03^(1:299)))
  a <- run(d, var = "x", showReport = TRUE, showDetails = TRUE, showAbout = TRUE, showGuidelines = TRUE)
  expect_false(is.null(a$results$plot$state))
  expect_match(a$results$text$content, "Mantissa Arc Test", fixed = TRUE)
  expect_gt(a$results$digitDistribution$rowCount, 0)
  expect_refused_run_keeps(a, d[0, ], "no rows")
  expect_refused_run_keeps(a, d, "too few valid observations", var = "few")
  expect_refused_run_keeps(a, transform(d, neg = replace(neg, 9, Inf)), "non-positive", var = "neg")   # warns first
  expect_refused_run_keeps(a, d, "invalid number of digits", digits = 4L)
  p <- a$.__enclos_env__$private; before <- refused_run_snapshot(a$results)     # the computation itself fails
  expect_error(p$.handleRunError(simpleError("boom")), "could not be completed")
  expect_identical(refused_run_snapshot(a$results), before)
  refused_run_again(a, d, var = NULL)
  expect_null(a$results$plot$state)
  expect_equal(a$results$digitDistribution$rowCount, 0)
  expect_identical(a$results$text$content, "")
  expect_match(a$results$welcome$content, "<h", fixed = TRUE)
  expect_true(run(d, var = NULL)$results$welcome$visible)       # the options decide (.r.yaml)
})

test_that("a refused categorize run leaves the previous results in place", {
  run <- refused_run_class("categorize")
  d <- data.frame(x = c(1:39, 60), tied = c(rep(0, 30), 1:10), const = 5, txt = rep(c("a", "b"), 20))
  a <- run(d, var = "x", showsummary = TRUE)
  expect_false(is.null(a$results$plot$state))
  expect_refused_run_keeps(a, d, "zero variability", var = "const")
  expect_refused_run_keeps(a, d, "integer between 2 and 20", nbins = 1L)
  expect_refused_run_keeps(a, d, "Invalid manual break points", method = "manual", breaks = "1,b")
  expect_refused_run_keeps(a, d, "Median split is not possible", method = "median", var = "tied")
  expect_refused_run_keeps(a, d, "Break point validation failed", method = "manual", breaks = "10,10.000000000001")
  for (gone in list(list(var = NULL), list(method = "manual", breaks = ""))) {
    refused_run_again(a, d)
    do.call(refused_run_again, c(list(a, d), gone))
    expect_null(a$results$plot$state)
    expect_equal(a$results$freqTable$rowCount, 0)
    expect_equal(a$results$breakpointsTable$rowCount, 0)
  }
})

test_that("a refused chisqposttest run leaves the previous results in place", {
  run <- refused_run_class("chisqposttest")
  d <- data.frame(r = factor(rep(c("a", "b", "c"), each = 40)), k = factor(rep(c("x", "y", "x", "y", "y", "x"), c(30, 10, 12, 28, 20, 20))),
                  one = "same", n = 1, bad = 0.5, zero = rep(c(1, 1, 0), each = 40))
  a <- run(d, rows = "r", cols = "k", plot = TRUE, showResiduals = TRUE, showDetailedTables = TRUE, exportResults = TRUE,
           showClinicalSummary = TRUE, copyReadySentences = TRUE, showAssumptionsCheck = TRUE)
  expect_false(is.null(a$results$plot$state))
  expect_refused_run_keeps(a, d, "Significance level", sig = 0.5)
  expect_refused_run_keeps(a, d, "whole numbers", counts = "bad")
  expect_refused_run_keeps(a, transform(d, r = replace(r, 1:5, NA)), "at least 2 rows and 2 columns", cols = "one")   # reports dropped rows first
  expect_refused_run_keeps(a, d, "chi-square test is undefined", counts = "zero")
  refused_run_again(a, d, cols = NULL)
  expect_null(a$results$plot$state)
  expect_equal(a$results$posthocTable$rowCount, 0)
  expect_equal(a$results$contingencyTable$rowCount, 0)
})

test_that("a refused crosstable run leaves the previous results in place", {
  run <- refused_run_class("crosstable")
  d <- data.frame(s = rep(c("I", "II", "III"), 20), y = c(1:59, 90), g = rep(c("A", "B"), 30), one = "A", none = NA_character_)
  half <- transform(d, s = ifelse(g == "A", NA, s), y = ifelse(g == "B", NA, y))
  shown <- c(arsenal = "tablestyle1", finalfit = "finalfitTable", gtsummary = "tablestyle3", nejm = "tablestyle4")
  for (sty in names(shown)) {
    a <- run(d, vars = c("s", "y"), group = "g", sty = sty, showSMD = TRUE, showSummary = TRUE, p_adjust = "holm")
    expect_refused_run_keeps(a, d[0, ], "no rows")
    expect_refused_run_keeps(a, d, "Only one group", group = "one")
    expect_refused_run_keeps(a, d, "Nothing left to tabulate", vars = "none")              # names the left-out variable first
    expect_refused_run_keeps(a, half, "No complete rows", excl = TRUE)
    p <- a$.__enclos_env__$private                                                         # the engine itself fails
    engine <- c(arsenal = ".tableArsenal", finalfit = ".tableFinalfit", gtsummary = ".tableGtsummary", nejm = ".tableTangram")[[sty]]
    works <- p[[engine]]; unlockBinding(engine, p); p[[engine]] <- function(...) stop("engine down")
    expect_refused_run_keeps(a, transform(d, y = replace(y, 1, Inf)), "engine down")
    p[[engine]] <- works
    refused_run_again(a, d, vars = NULL)
    item <- a$results[[shown[[sty]]]]
    if (sty == "finalfit") expect_equal(item$rowCount, 0) else expect_false(grepl("<table", item$content, fixed = TRUE))
    # the options decide (.r.yaml), so the next analysis object hides it from the start
    expect_false(run(d, vars = NULL, group = "g", sty = sty, showSMD = TRUE)$results$smdTable$visible)
  }
})

test_that("a refused dataquality run leaves the previous results in place", {
  run <- refused_run_class("dataquality")
  d <- data.frame(x = c(1:28, NA, NA), s = rep(c("a", "b", NA), 10))
  a <- run(d, vars = c("x", "s"), check_duplicates = TRUE, check_missing = TRUE, plot_data_overview = TRUE,
           plot_missing_patterns = TRUE, plot_data_types = TRUE, showExplanations = TRUE)
  expect_false(is.null(a$results$plotDataOverview$state))
  expect_refused_run_keeps(a, d, "threshold", missing_threshold_visual = 150)
  expect_refused_run_keeps(a, d[0, ], "no rows")
  expect_refused_run_keeps(a, d["s"], "Variables not found in dataset: x")
  refused_run_again(a, d, vars = NULL)
  expect_null(a$results$plotDataOverview$state)
  expect_false(any(is.finite(suppressWarnings(as.numeric(a$results$visualOverview$asDF$count)))))
  expect_true(a$results$todo$visible)
})

test_that("a refused outlierdetection run leaves the previous results in place", {
  run <- refused_run_class("outlierdetection")
  d <- data.frame(a = c(seq(10, 30, length.out = 59), 90), b = c(cos(1:59) * 5 + 40, 5), k = 3, tied = c(rep(0, 45), 1:15))
  d$twice <- 2 * d$a
  a <- run(d, vars = c("a", "b"), show_method_comparison = TRUE, show_exclusion_summary = TRUE,
           show_visualization = TRUE, show_interpretation = TRUE)
  expect_false(is.null(a$results$plot$state))
  expect_refused_run_keeps(a, d[0, ], "no rows")
  expect_refused_run_keeps(a, d, "constant values", vars = c("a", "k"))
  expect_refused_run_keeps(a, d, "median absolute deviation", vars = "tied", method_category = "univariate")
  expect_refused_run_keeps(a, d, "exactly from the other", vars = c("a", "twice"), method_category = "multivariate")
  expect_refused_run_keeps(a, transform(d, a = tied, b = cos(1:60)), "could not be computed",             # the detection itself fails
                           method_category = "multivariate", multivariate_methods = "mcd")
  expect_refused_run_keeps(a, transform(d, a = replace(a, 1:30, NA), b = replace(b, 31:60, NA)), "No complete cases")
  refused_run_again(a, d, vars = NULL)
  expect_null(a$results$plot$state)
  expect_equal(a$results$outlier_table$rowCount, 0)
  expect_equal(a$results$method_comparison$rowCount, 0)
})

test_that("a refused reportcat run leaves the previous results in place", {
  run <- refused_run_class("reportcat")
  d <- data.frame(s = rep(c("I", "II", "III"), 10), g = rep(c("A", NA), 15), num = 1:30 / 7, none = NA_character_)
  a <- run(d, vars = c("s", "g"), showSummaries = TRUE, showInterpretation = TRUE, showReportSentences = TRUE, showAssumptions = TRUE,
           showAbout = TRUE, styledTable = TRUE)
  expect_match(a$results$reportSentences$content, "most", fixed = TRUE)
  expect_refused_run_keeps(a, d[0, ], "no rows")
  expect_refused_run_keeps(a, d, "Non-categorical variables", vars = c("s", "num"))
  expect_refused_run_keeps(a, d, "empty or all-missing", vars = "none")
  refused_run_again(a, d, vars = NULL)
  expect_equal(a$results$frequencies$rowCount, 0)
  expect_match(a$results$todo$content, "<h", fixed = TRUE)
  expect_true(run(d, vars = NULL)$results$todo$visible)
})

test_that("a refused summarydata run leaves the previous results in place", {
  run <- refused_run_class("summarydata")
  d <- data.frame(x = c(1:29, 200), y = 30:1 / 3, txt = "a", none = NA_real_)
  a <- run(d, vars = c("x", "y"), distr = TRUE, outliers = TRUE, report_sentences = TRUE, show_guidance = TRUE,
           summary_text = TRUE, styledTable = TRUE)
  expect_refused_run_keeps(a, d[0, ], "no rows")
  kept <- a$results$text$content                                                           # no effect any more, so no refusal
  refused_run_again(a, d, decimal_places = 9L)
  expect_identical(a$results$text$content, kept)
  expect_refused_run_keeps(a, d, "No usable numeric variables", vars = c("txt", "none"))    # names each one first
  refused_run_again(a, d, vars = NULL)
  expect_equal(a$results$statistics$rowCount, 0)
  expect_false(grepl("200", a$results$outlierReport$content, fixed = TRUE))
  expect_match(a$results$todo$content, "<h", fixed = TRUE)
  expect_true(run(d, vars = NULL)$results$todo$visible)
})

test_that("a refused tableone run leaves the previous results in place", {
  run <- refused_run_class("tableone")
  d <- data.frame(s = rep(c("I", "II", "III"), 10), y = c(1:29, 90), none = NA_character_)
  half <- transform(d, s = replace(s, 1:15, NA), y = replace(y, 16:30, NA))
  shown <- c(t1 = "tablestyle1", t2 = "tablestyle2", t3 = "tablestyle3", t4 = "frequencyTable")
  for (sty in names(shown)) {
    a <- run(d, vars = c("s", "y"), sty = sty, showSummary = TRUE, showAbout = TRUE, showReportSentence = TRUE)
    expect_refused_run_keeps(a, d[0, ], "no rows")
    expect_refused_run_keeps(a, d, "Nothing to summarize", vars = "none")
    if (sty != "t4") expect_refused_run_keeps(a, half, "left no cases", excl = TRUE)       # t4 drops y, so cases remain
    refused_run_again(a, d, vars = NULL)
    item <- a$results[[shown[[sty]]]]
    if (sty == "t4") expect_equal(item$rowCount, 0) else expect_false(grepl("III", item$content, fixed = TRUE))
  }
  a <- run(d, vars = c("s", "y"), sty = "t4", showSummary = TRUE, showReportSentence = TRUE)
  expect_refused_run_keeps(a, d, "categorical", vars = "y")                               # Simple style without a categorical variable
})

test_that("a refused agepyramid run leaves the previous results in place", {
  run <- refused_run_class("agepyramid")
  d <- data.frame(age = c(20:79, 45, 46), sex = factor(rep(c("F", "M"), 31)), bad = NA_real_)
  a <- run(d, age = "age", gender = "sex", female = "F", male = "M", enableGGCharts = TRUE, showSummary = TRUE, showExplanations = TRUE)
  expect_false(is.null(a$results$plot$state))
  expect_false(is.null(a$results$plotGGCharts$state))
  expect_refused_run_keeps(a, d[0, ], "no \\(complete\\) rows")
  expect_refused_run_keeps(a, d, "selected for both sides", male = "F")
  expect_refused_run_keeps(a, d, "is not a level of", female = "X")
  expect_refused_run_keeps(a, transform(d, age = replace(bad, 1:3, -5)), "age")             # reports unusable ages first
  expect_refused_run_keeps(a, d, "bands|break", bin_width = 0.001)
  for (gone in list(list(age = NULL), list(female = NULL, male = NULL), list(male = NULL))) {
    refused_run_again(a, d)
    do.call(refused_run_again, c(list(a, d), gone))
    expect_null(a$results$plot$state)
    expect_equal(a$results$pyramidTable$rowCount, 0)
  }
})

test_that("a refused alluvial run leaves the previous results in place", {
  run <- refused_run_class("alluvial")
  d <- data.frame(g = rep(c("A", "B"), 30), s = rep(c("I", "II", "III"), 20), k = 1:60 + 0.5, w = rep(1:3, 20),
                  neg = c(-1, rep(1, 59)), huge = 1e308, zero = c(5, rep(0, 59)), gap = c(NA, rep("u", 59)))
  a <- run(d, vars = c("g", "s"), engine = "ggalluvial", weight = "w", showFlowTable = TRUE, condensationvar = "g")
  expect_false(is.null(a$results$plot$state))
  expect_gt(a$results$flowTable$rowCount, 0)
  expect_refused_run_keeps(a, d[0, ], "No Data Available")
  expect_refused_run_keeps(a, d, "Continuous Variable Not Allowed", vars = c("g", "k"))
  expect_refused_run_keeps(a, d, "Negative Weights", weight = "neg")
  expect_refused_run_keeps(a, d, "Weight Variable Reused", vars = c("g", "w"))
  expect_refused_run_keeps(a, d, "No Positive Weights", weight = "zero", vars = c("g", "gap"), excl = TRUE)
  expect_refused_run_keeps(a, d, "total weight is too large", weight = "huge")              # the last check there is
  refused_run_again(a, d, vars = NULL)
  expect_null(a$results$plot$state)
  expect_equal(a$results$flowTable$rowCount, 0)
})

test_that("a refused checkdata run leaves the previous results in place", {
  run <- refused_run_class("checkdata")
  d <- data.frame(x = c(1:28, NA, 400), none = NA_real_)
  a <- run(d, var = "x", showDistribution = TRUE, showDuplicates = TRUE, showPatterns = TRUE, showSummary = TRUE,
           showAbout = TRUE, showCaveats = TRUE)
  expect_gt(a$results$outliers$rowCount, 0)
  expect_refused_run_keeps(a, d, "between 0.1 and 20", rareCategoryThreshold = 50)
  expect_refused_run_keeps(a, d, "between 0 and 10", cvMinMean = -1)
  expect_refused_run_keeps(a, d[0, ], "contains no observations")
  refused_run_again(a, d, var = NULL)
  expect_equal(a$results$outliers$rowCount, 0)
  expect_equal(a$results$distribution$rowCount, 0)
  expect_false(grepl("400", a$results$naturalSummary$content, fixed = TRUE))
})

test_that("a refused vartree run leaves the previous results in place", {
  run <- refused_run_class("vartree")
  d <- data.frame(g = rep(c("A", "B"), 30), s = rep(c("I", "II", "III"), 20), y = 1:60, id = sprintf("p%02d", 1:60),
                  id2 = sprintf("q%02d", 60:1), huge = rep(c(-1.79e308, 1.79e308), each = 30))
  half <- transform(d, g = replace(g, 1:30, NA), s = replace(s, 31:60, NA))
  many <- d[rep(1:60, 20), ]; many$id <- sprintf("p%04d", 1:1200)
  a <- run(d, vars = c("g", "s"), pattern = TRUE, ptable = TRUE, summaryvar = "y", showInterpretation = TRUE)
  expect_gt(a$results$text2$rowCount, 0)
  expect_match(a$results$text1$content, "<svg", fixed = TRUE)
  expect_refused_run_keeps(a, d[0, ], "no rows")
  expect_refused_run_keeps(a, d, "must be numeric", summaryvar = "id")
  expect_refused_run_keeps(a, half, "No complete observations", excl = TRUE)
  expect_refused_run_keeps(a, many, "more than 1000 nodes", vars = "id", pattern = FALSE, ptable = FALSE)
  expect_refused_run_keeps(a, d, "standard deviation is too large", summaryvar = "huge")
  refused_run_again(a, d, vars = NULL)
  expect_equal(a$results$text2$rowCount, 0)
  expect_false(grepl("<svg", a$results$text1$content, fixed = TRUE))
  expect_true(a$results$todo$visible)
})

test_that("a refused venn run leaves the previous results in place", {
  run <- refused_run_class("venn")
  d <- data.frame(p = factor(rep(c("pos", "neg"), 20)), q = factor(rep(c("pos", "neg", "neg", "pos"), 10)), none = factor(NA, levels = "pos"))
  half <- transform(d, p = replace(p, 1:20, NA), q = replace(q, 21:40, NA))
  a <- run(d, var1 = "p", var1true = "pos", var2 = "q", var2true = "pos", show_upsetR = TRUE, show_complexUpset = TRUE,
           clinicalSummary = TRUE, reportSentences = TRUE, showSetCalculations = TRUE, showMembershipTable = TRUE)
  expect_false(is.null(a$results$plotGgvenn$state))
  expect_gt(a$results$membershipTable$rowCount, 0)
  expect_refused_run_keeps(a, d[0, ], "Dataset is empty")
  expect_refused_run_keeps(a, d, "only missing values", var2 = "none")
  expect_refused_run_keeps(a, d, "level 'high' not found", var2true = "high")
  expect_refused_run_keeps(a, half, "nothing to count or draw", show_ggvenn = FALSE, show_upsetR = FALSE, show_complexUpset = FALSE)
  expect_refused_run_keeps(a, transform(d, p = replace(p, 1, NA)), "selected more than once", var2 = "p")   # reports the dropped case first
  for (gone in list(list(var2 = NULL), list(var2true = NULL))) {
    refused_run_again(a, d)
    do.call(refused_run_again, c(list(a, d), gone))
    expect_null(a$results$plotGgvenn$state)
    expect_null(a$results$plotUpsetR$state)
    expect_equal(a$results$membershipTable$rowCount, 0)
    expect_identical(a$results$clinicalSummary$content, "<div></div>")
  }
})

# jamovi restores a panel's text on the next run but not that code had shown it, so the options alone decide.
test_that("a refused crosstable run shows the panels that still hold the previous text", {
  d <- data.frame(g = factor(rep(c("A", "B"), 30)), x = c(1:59, 40) + .5, s = factor(rep(c("u", "v", "u"), 20)))
  run <- refused_run_class("crosstable")
  for (sty in c("nejm", "gtsummary")) {
    a <- run(d, vars = c("x", "s"), group = "g", sty = sty, p_adjust = "BH")
    held <- c("notes", if (sty == "gtsummary") "qvalueExplanation")
    for (name in held) expect_true(nzchar(gsub("<[^>]*>|\\s", "", a$results[[name]]$content)), label = paste(sty, name))
    # what the next analysis object starts from: the options, and no run yet
    ns <- environment(run)$ns
    fresh <- get("crosstableClass", ns)$new(data = d, options = get("crosstableOptions", ns)$new(
      vars = c("x", "s"), group = "g", sty = sty, p_adjust = "BH"))
    fresh$init()
    for (name in held) expect_true(fresh$results[[name]]$visible, label = paste(sty, name))
    text <- lapply(held, function(name) a$results[[name]]$content)
    expect_error(refused_run_again(a, d[0, ]), "no rows")
    for (name in held) expect_true(a$results[[name]]$visible, label = paste(sty, name))
    expect_identical(lapply(held, function(name) a$results[[name]]$content), text)
  }
})

# The categorical summary does the same, before any run and after a refused one.
test_that("a refused reportcat run keeps the requested panels on screen", {
  run <- refused_run_class("reportcat")
  d <- data.frame(g = factor(rep(c("A", "B"), 30)), s = factor(rep(c("u", "v", "u"), 20)))
  a <- run(d, vars = c("g", "s"), showSummaries = TRUE, showInterpretation = TRUE, showReportSentences = TRUE,
           showAssumptions = TRUE, showAbout = TRUE, styledTable = TRUE)
  fresh <- run(d, vars = NULL)                         # an object with the same class and no results yet
  names <- c("text", "text1", "clinicalSummary", "reportSentences", "assumptions", "aboutAnalysis")
  for (name in names) expect_true(nzchar(gsub("<[^>]*>|\\s", "", a$results[[name]]$content)), label = name)
  expect_error(refused_run_again(a, d[0, ]), "no rows")
  for (name in names) expect_true(a$results[[name]]$visible, label = name)
  for (name in names) expect_false(fresh$results[[name]]$visible, label = name)
})
