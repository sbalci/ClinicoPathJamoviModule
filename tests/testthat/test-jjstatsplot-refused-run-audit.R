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
test_that("a refused lollipop run leaves the previous results in place", {
  run <- refused_run_class("lollipop")
  d <- data.frame(g = factor(rep(LETTERS[1:4], each = 5)), v = 1:20 + .5)
  a <- run(d, dep = "v", group = "g")
  expect_refused_run_keeps(a, d, "Color threshold", conditionalColor = TRUE, colorThreshold = NaN)
  expect_refused_run_keeps(a, d[0, ], "no rows")
  one <- d; one$g <- factor("A"); one$v[1] <- Inf   # warns about Inf, then refuses the single group
  expect_refused_run_keeps(a, one, "at least 2")
  refused_run_again(a, transform(d, v = replace(v, 1, Inf)))
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "infinite value")
  refused_run_again(a, d, dep = NULL)              # nothing chosen: an ordinary run, so it does clear
  expect_null(a$results$plot$state)
})

# library-audit 2026-12-29 meddecide [MEDIUM] DONE: validation comes before any clearing.
test_that("a refused advancedraincloud run leaves the previous results in place", {
  run <- refused_run_class("advancedraincloud")
  d <- data.frame(id = factor(rep(1:12, 2)), t = factor(rep(c("pre", "post"), each = 12), levels = c("pre", "post")),
                  v = c(1:12, 1:12 + rep(c(1, 3, 6), 4)) + .5, cov = 1:24)
  a <- run(d, y_var = "v", x_var = "t", id_var = "id", baseline_group = "pre", show_statistics = TRUE,
           show_comparisons = TRUE, show_effect_size = TRUE, show_change_scores = TRUE, show_missing_info = TRUE,
           show_interpretation = TRUE, generate_report = TRUE, include_methods = TRUE, show_mcid = TRUE)
  expect_true(a$results$plot$state$ready)
  expect_refused_run_keeps(a, d, "Point transparency", point_alpha = 7)
  expect_refused_run_keeps(a, d[0, ], "no complete rows")
  neg <- d; neg$v[1:2] <- c(-1, Inf)               # notes the infinite value, then refuses the log scale
  expect_refused_run_keeps(a, neg, "Log transformation cannot be applied", log_transform = TRUE)
  two <- d[c(1, 13), ]                             # trimming at the 5th/95th percentiles leaves nothing
  expect_refused_run_keeps(a, two, "No observations remain after outlier exclusion", outlier_method = "trim")
  refused_run_again(a, transform(d, v = replace(v, 1, Inf)))
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "non-finite value")
  refused_run_again(a, d, y_var = NULL)            # nothing chosen: an ordinary run, so it does clear
  expect_null(a$results$plot$state)
  expect_equal(a$results$summaryTable$rowCount, 0)
  expect_identical(a$results$clinical_report$content, "<div></div>")
  expect_match(a$results$todo$content, "Welcome")
  expect_no_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "non-finite value")
})

test_that("a refused hullplot run leaves the previous results in place", {
  run <- refused_run_class("hullplot")
  d <- data.frame(x = rep(1:10, 3) + rep(c(0, 5, 9), each = 10), y = rep(c(2, 5, 1, 8, 3, 9, 4, 7, 6, 10), 3) + .5,
                  g = factor(rep(c("A", "B", "C"), each = 10)), col = factor(rep(c("u", "v"), 15)))
  a <- run(d, x_var = "x", y_var = "y", group_var = "g", hull_expand = .3, show_statistics = TRUE,
           outlier_detection = TRUE, show_summary = TRUE, show_assumptions = TRUE, show_interpretation = TRUE)
  expect_true(a$results$plot$state$ready)
  expect_refused_run_keeps(a, d, "Hull transparency", hull_alpha = 4)
  expect_refused_run_keeps(a, d[0, ], "no rows")
  gone <- d; gone$col <- factor(NA)                # the colour variable leaves no row to plot
  expect_refused_run_keeps(a, gone, "No complete cases", color_var = "col")
  refused_run_again(a, d, group_var = NULL)        # nothing chosen: an ordinary run, so it does clear
  expect_null(a$results$plot$state)
  expect_equal(a$results$statistics$rowCount, 0)
  expect_identical(a$results$summary$content, "<div></div>")
  expect_match(a$results$todo$content, "Welcome")
  expect_no_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "hull expansion")
})

test_that("a refused jjbarstats run leaves the previous results in place", {
  run <- refused_run_class("jjbarstats")
  d <- data.frame(pre = factor(rep(c("no", "yes"), c(30, 30))), post = factor(rep(c("no", "yes", "no", "yes"), c(18, 12, 6, 24))),
                  three = factor(rep(c("a", "b", "c"), 20)), num = 1:60 + .5)
  a <- run(d, dep = "post", group = "pre", resultssubtitle = TRUE, showexplanations = TRUE)
  expect_refused_run_keeps(a, d, "appears to be continuous", dep = "num")
  expect_refused_run_keeps(a, d[0, ], "Dataset is empty")
  # the first outcome is valid and raises its notices; only then is the second refused
  expect_refused_run_keeps(a, d, "requires a 2", dep = c("post", "three"), paired = TRUE)
  refused_run_again(a, d, paired = TRUE)
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "Paired Data Assumption")
  refused_run_again(a, d, group = NULL)            # nothing chosen: an ordinary run, so it does clear
  expect_identical(a$results$summary$content, "<div></div>")
  expect_identical(a$results$report$content, "<div></div>")
  expect_match(a$results$todo$content, "Getting Started")
  expect_no_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "Paired Data Assumption")
})

test_that("a refused jjcorrmat run leaves the previous results in place", {
  run <- refused_run_class("jjcorrmat")
  d <- data.frame(a = 1:20 + .5, b = rep(c(3, 1, 4, 1, 5), 4) + 1:20 / 9, c = rep(c(2, 7, 1, 8), 5) + 1:20 / 7,
                  same = rep(c(1, 2), c(19, 1)), g = factor(rep(c("m", "f"), 10)))
  a <- run(d, dep = c("a", "b", "c"), showexplanations = TRUE, padjustmethod = "none")
  expect_equal(a$results$table$rowCount, 3)
  expect_refused_run_keeps(a, d, "Significance level", siglevel = 9)
  expect_refused_run_keeps(a, d[0, ], "no complete rows")
  expect_refused_run_keeps(a, d[1:3, ], "No correlations could be computed", partial = TRUE)   # only the computation shows it
  expect_refused_run_keeps(a, d, "Winsorization collapsed", dep = c("a", "same"), typestatistics = "robust")
  expect_refused_run_keeps(a, transform(d, b = 2 * a), "No Bayesian correlation", dep = c("a", "b"), typestatistics = "bayes")
  refused_run_again(a, d, grvar = "g")             # accepted runs start from an empty table
  expect_equal(a$results$table$rowCount, 6)
  refused_run_again(a, d, showexplanations = FALSE)
  expect_equal(a$results$table$rowCount, 3)
  expect_identical(a$results$summary$content, "<div></div>")
  refused_run_again(a, d, dep = "a")               # too few chosen: an ordinary run, so it does clear
  expect_equal(a$results$table$rowCount, 0)
  expect_match(a$results$todo$content, "Quick Start")
  expect_no_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "multiple comparisons")
})

test_that("a refused jjdotchart run leaves the previous results in place", {
  run <- refused_run_class("jjdotchart")
  d <- data.frame(g = factor(rep(LETTERS[1:5], each = 6)), v = rep(c(4, 6, 7, 5, 9), each = 6) + rep(c(-1, 0, 1, 2, -2, .5), 5))
  a <- run(d, dep = "v", group = "g", testvalue = 3, showWeightedTable = TRUE)
  expect_true(a$results$plot$state)
  expect_refused_run_keeps(a, d, "must be distinct", group = "v")
  expect_refused_run_keeps(a, d, "finite number", testvalue = NaN)
  expect_refused_run_keeps(a, d[0, ], "no rows")
  one <- d[1:6, ]; one$v[1:2] <- c(NA, Inf)        # notes both excluded rows, then refuses the single group
  expect_refused_run_keeps(a, one, "at least two groups")
  refused_run_again(a, transform(d, v = replace(v, 1:2, c(NA, Inf))))
  shown <- paste(unlist(refused_run_snapshot(a$results)), collapse = " ")
  expect_match(shown, "missing values were excluded")
  expect_match(shown, "infinite value")
  refused_run_again(a, d, group = NULL)            # nothing chosen: an ordinary run, so it does clear
  expect_false(isTRUE(a$results$plot$state))
  expect_equal(a$results$summary$rowCount, 0)
  expect_match(a$results$todo$content, "Required to start")
  expect_no_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "infinite value")
})

test_that("a refused jjdotplotstats run leaves the previous results in place", {
  run <- refused_run_class("jjdotplotstats")
  d <- data.frame(g = factor(rep(c("A", "B", "C"), each = 12)), v = rep(c(4, 6, 9), each = 12) + rep(c(-1, 0, 1, 2, -2, .5), 6))
  a <- run(d, dep = "v", group = "g", resultssubtitle = TRUE, showexplanation = TRUE)
  expect_true(a$results$plot$state$valid)
  expect_refused_run_keeps(a, d, "distinct columns", group = "v")
  expect_refused_run_keeps(a, d[0, ], "no complete rows")
  expect_refused_run_keeps(a, d[1:12, ], "At least two groups")
  expect_refused_run_keeps(a, transform(d, v = 5), "takes the same value")
  refused_run_again(a, d, group = NULL)            # nothing chosen: an ordinary run, so it does clear
  expect_false(a$results$plot$state$valid)
  expect_identical(a$results$explanation$content, "<div></div>")
  expect_match(a$results$todo$content, "Welcome")
  expect_no_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "Comparing 3 groups")
})

test_that("a refused jjsegmentedtotalbar run leaves the previous results in place", {
  run <- refused_run_class("jjsegmentedtotalbar")
  d <- expand.grid(s = c("low", "mid", "high"), x = c("A", "B", "C"))
  d$n <- c(20, 30, 10, 15, 25, 35, 30, 20, 12)
  a <- run(d, x_var = "x", y_var = "n", fill_var = "s", show_plot = TRUE, y_is_count = TRUE,
           show_statistical_tests = TRUE, showInterpretation = TRUE, showSummary = TRUE, showExplanations = TRUE,
           analysis_preset = "biomarker")
  expect_equal(nrow(a$results$plot$state$data), 9)
  expect_gt(a$results$statistical_tests$rowCount, 0)
  expect_refused_run_keeps(a, d, "must be distinct", fill_var = "x")
  expect_refused_run_keeps(a, d[0, ], "No data available")
  half <- d; half$s[1] <- NA; half$n[2] <- 7.5     # notes the missing segment, then refuses the fraction
  expect_refused_run_keeps(a, half, "whole numbers")
  refused_run_again(a, transform(d, s = replace(s, 1, NA)))
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "will be removed")
  refused_run_again(a, d, y_var = NULL)            # nothing chosen: an ordinary run, so it does clear
  expect_null(a$results$plot$state)
  expect_equal(a$results$composition_table$rowCount, 0)
  expect_equal(a$results$statistical_tests$rowCount, 0)
  expect_identical(a$results$clinical_summary$content, "<div></div>")
  expect_no_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "will be removed")
})

test_that("a refused raincloud run leaves the previous results in place", {
  run <- refused_run_class("raincloud")
  d <- data.frame(g = factor(rep(c("A", "B", "C"), each = 8)), v = c(1:8, 3:10, c(2, 9, 4, 8, 12, 14, 7, 11)) + .5,
                  col = factor(rep(c("u", "v"), 12)))
  a <- run(d, dep_var = "v", group_var = "g", show_statistics = TRUE, show_outliers = TRUE, normality_test = TRUE,
           comparison_test = TRUE, adjust_method = "holm")
  expect_true(a$results$plot$state$ready)
  expect_equal(a$results$pairwise$rowCount, 3)
  expect_refused_run_keeps(a, d, "cannot be the grouping", dep_var = "g")
  expect_refused_run_keeps(a, d[0, ], "no complete rows")
  expect_refused_run_keeps(a, transform(d, v = Inf), "No usable numeric values")
  gone <- d; gone$col <- factor(NA)                # the colour variable leaves no row to plot
  expect_refused_run_keeps(a, gone, "No complete cases", color_var = "col")
  refused_run_again(a, d, dep_var = NULL)          # nothing chosen: an ordinary run, so it does clear
  expect_null(a$results$plot$state)
  expect_equal(a$results$statistics$rowCount, 0)
  expect_equal(a$results$comparison$rowCount, 0)
  expect_identical(a$results$interpretation$content, "<div></div>")
  expect_match(a$results$todo$content, "Welcome")
})

# library-audit 2026-12-29 meddecide [MEDIUM] DONE: validation comes before any clearing.
test_that("a refused arc diagram run leaves the previous results in place", {
  run <- refused_run_class("jjarcdiagram")
  d <- data.frame(s = c("A", "B", "C", "A", "D", "E"), t = c("B", "C", "D", "E", "E", "A"), w = 1:6 + .5)
  a <- run(d, source = "s", target = "t", weight = "w", weightMode = "distance", showStats = TRUE,
           showSummary = TRUE, showGlossary = TRUE, showAssumptions = TRUE)
  expect_refused_run_keeps(a, d, "outside their permitted range", labelSize = 99)
  expect_refused_run_keeps(a, d[0, ], "No data available")
  zero <- transform(d, w = replace(w, 1, 0), s = replace(s, 2, NA))   # warns about the lost row, then refuses
  expect_refused_run_keeps(a, zero, "zero-length edge")
  refused_run_again(a, transform(d, s = replace(s, 2, NA)))
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "were excluded because of missing")
  refused_run_again(a, d, source = NULL)
  expect_match(a$results$todo$content, "Welcome")
  for (nm in c("networkInterpretation", "assumptions", "reportSentence", "glossary"))
    expect_identical(a$results[[nm]]$content, "<div></div>", info = nm)
  expect_false(any(nzchar(unlist(lapply(c("count", "value", "details"), function(col)
    lapply(a$results$networkStats$getColumn(col)$cells, function(cell) cell$value))))))
  expect_false(any(vapply(Filter(function(i) inherits(i, "Notice"), a$results$items), function(i) i$visible, NA)))
})

test_that("a refused between-group run leaves the previous results in place", {
  run <- refused_run_class("jjbetweenstats")
  set.seed(1)
  d <- data.frame(g = factor(rep(c("a", "b"), each = 12)), v = c(rnorm(12), 5 + rnorm(12)), w = rnorm(24))
  a <- run(d, dep = c("v", "w"), group = "g", showexplanations = TRUE)
  expect_refused_run_keeps(a, d[0, ], "no \\(complete\\) rows")
  expect_refused_run_keeps(a, d, "cannot also be selected", grvar = "v")
  expect_refused_run_keeps(a, transform(d, g = factor("a")), "at least 2 groups")
  refused_run_again(a, d, group = NULL)
  expect_match(a$results$todo$content, "Next step")
  for (nm in c("clinicalSummary", "about", "summary", "assumptions", "interpretation", "report"))
    expect_identical(a$results[[nm]]$content, "<div></div>", info = nm)
  expect_false(any(vapply(Filter(function(i) inherits(i, "Notice"), a$results$items), function(i) i$visible, NA)))
})

test_that("a refused histogram run leaves the previous results in place", {
  run <- refused_run_class("jjhistostats")
  d <- data.frame(v = c(1:19, 200) + .5)
  a <- run(d, dep = "v", showInterpretation = TRUE, enableOneSampleTest = TRUE, binfill = "nocolour",
           addDistributionDiagnostics = TRUE, ggpubrDensityColor = "alsonocolour")
  expect_refused_run_keeps(a, d, "finite positive number", changebinwidth = TRUE, binwidth = -1)
  expect_refused_run_keeps(a, d[0, , drop = FALSE], "no complete rows")
  codes <- transform(d, v = factor(v))   # numeric labels pass the first checks; .prepareData() refuses the factor
  expect_refused_run_keeps(a, codes, "requires numeric variables")
  expect_true(a$results$interpretation$visible)
  refused_run_again(a, d, dep = NULL)
  expect_match(a$results$todo$content, "Welcome")
  expect_identical(a$results$interpretation$content, "<div></div>")
  expect_false(any(vapply(Filter(function(i) inherits(i, "Notice"), a$results$items), function(i) i$visible, NA)))
})

test_that("a refused ridge plot run leaves the previous results in place", {
  run <- refused_run_class("jjridges")
  set.seed(1)
  d <- data.frame(x = rnorm(60) + rep(0:2, each = 20), y = factor(rep(c("a", "b", "c"), each = 20)))
  a <- run(d, x_var = "x", y_var = "y", show_stats = TRUE, showInterpretation = TRUE,
           showClinicalSummary = TRUE, showReportSummary = TRUE, showAboutPanel = TRUE, showAssumptions = TRUE)
  expect_true(a$results$plot$state$ready)
  expect_gt(a$results$tests$rowCount, 0)
  expect_refused_run_keeps(a, d, "Ridge scale", scale = NaN)
  one <- transform(d, y = factor("a"), x = replace(x, 1:2, c(NA, Inf)))   # two notices, then the refusal
  expect_refused_run_keeps(a, one, "At least 2 groups")
  refused_run_again(a, transform(d, x = replace(x, 1, Inf)))
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "infinite value")
  refused_run_again(a, d, x_var = NULL)
  expect_null(a$results$plot$state)
  expect_equal(a$results$tests$rowCount, 0)
  expect_equal(a$results$statistics$rowCount, 0)
  for (nm in c("clinicalSummary", "reportSummary", "interpretation", "aboutPanel", "assumptionsPanel"))
    expect_identical(a$results[[nm]]$content, "<div></div>", info = nm)
})

test_that("a refused scatter plot run leaves the previous results in place", {
  run <- refused_run_class("jjscatterstats")
  set.seed(1)
  d <- data.frame(x = 1:30, y = 1:30 + rnorm(30, 0, 4))
  a <- run(d, dep = "x", group = "y", showSummary = TRUE, showExplanations = TRUE, clinicalPreset = "biomarker_correlation")
  expect_refused_run_keeps(a, d[0, ], "no \\(complete\\) rows")
  expect_refused_run_keeps(a, transform(d, y = rep(c("p", "q"), 15)), "must be numeric")
  refused_run_again(a, transform(d, y = replace(y, 1, Inf)))
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "infinite value")
  refused_run_again(a, d, dep = NULL)
  for (nm in c("summary", "explanations", "presetInfo"))
    expect_identical(a$results[[nm]]$content, "<div></div>", info = nm)
  expect_false(any(vapply(Filter(function(i) inherits(i, "Notice"), a$results$items), function(i) i$visible, NA)))
})

test_that("a refused within-group run leaves the previous results in place", {
  run <- refused_run_class("jjwithinstats")
  set.seed(1)
  d <- data.frame(a = rnorm(20), b = 1 + rnorm(20), c = 2 + rnorm(20), t = rep(c("p", "q"), 10))
  a <- run(d, dep1 = "a", dep2 = "b", dep3 = "c", pairedEffects = TRUE, showExplanations = TRUE,
           clinicalpreset = "biomarker")
  shown <- function(x) c(x$results$plot$visible, x$results$interpretation$visible, x$results$summary$visible)
  expect_gt(a$results$pairedChanges$rowCount, 0)
  expect_refused_run_keeps(a, d, "different variable", dep2 = "a")
  expect_refused_run_keeps(a, d, "contains no usable numbers", dep2 = "t")
  expect_refused_run_keeps(a, transform(d, a = replace(a, 3:20, NA)), "at least 3 subjects")
  expect_true(all(shown(a)))
  # jamovi builds a new object for each run and does not restore visibility: .init() must not hide the plot
  cls <- get("jjwithinstatsClass", environment(run)$ns); opt <- get("jjwithinstatsOptions", environment(run)$ns)
  b <- cls$new(data = d, options = opt$new(dep1 = "a", dep2 = "a"))
  expect_error(b$init(), "different variable")
  expect_true(b$results$plot$visible)
  refused_run_again(a, transform(d, a = replace(a, 3, Inf)))
  expect_match(paste(unlist(refused_run_snapshot(a$results)), collapse = " "), "infinite or undefined")
  refused_run_again(a, d, dep1 = NULL)
  expect_equal(a$results$pairedChanges$rowCount, 0)
  one <- cls$new(data = d, options = opt$new(dep1 = "a"))   # nothing to draw yet: the schema hides it
  one$init()
  expect_false(any(shown(one)))
  expect_identical(a$results$summary$content, "<div></div>")
})

test_that("a refused waffle chart run leaves the previous results in place", {
  run <- refused_run_class("jwaffle")
  d <- data.frame(g = factor(rep(c("a", "b", "c"), 10)), n = 1:30, f = factor(rep(c("m", "f"), each = 15)))
  d$g[1] <- NA
  a <- run(d, groups = "g", counts = "n", facet = "f", showSummaries = TRUE, showExplanations = TRUE)
  expect_refused_run_keeps(a, d, "Number of rows", rows = 99)
  expect_refused_run_keeps(a, d[0, ], "no \\(complete\\) rows")
  expect_refused_run_keeps(a, transform(d, g = factor("a", levels = c("a", "b")), n = replace(n, 2:4, NA)),
                           "Only one category found")
  one <- transform(d, n = ifelse(g %in% "a", n, 0), g = replace(g, 2:9, NA))
  expect_refused_run_keeps(a, one, "at least two categories with positive counts")
  refused_run_again(a, d, groups = NULL)
  expect_match(a$results$todo$content, "Welcome")
  for (nm in c("analysisSummary", "methodExplanation"))
    expect_identical(a$results[[nm]]$content, "<div></div>", info = nm)
  expect_false(any(vapply(Filter(function(i) inherits(i, "Notice"), a$results$items), function(i) i$visible, NA)))
})

test_that("a refused line chart run leaves the previous results in place", {
  run <- refused_run_class("linechart")
  set.seed(1)
  d <- data.frame(x = rep(1:10, 2), y = 1:20 + rnorm(20), g = factor(rep(c("a", "b"), each = 10)))
  a <- run(d, xvar = "x", yvar = "y", groupby = "g", trendline = TRUE)
  expect_false(is.null(a$results$plot$state))
  expect_gt(a$results$correlation$rowCount, 0)
  expect_refused_run_keeps(a, d[0, ], "no rows")
  expect_refused_run_keeps(a, d, "must be different", yvar = "x")
  expect_refused_run_keeps(a, transform(d, y = replace(y * 0, 1, NA)), "no variation")
  refused_run_again(a, d, xvar = NULL)
  expect_null(a$results$plot$state)
  expect_equal(a$results$correlation$rowCount, 0)
  expect_identical(a$results$naturalSummary$content, "<div></div>")
  expect_true(all(unlist(lapply(a$results$summary$columns$value$cells, function(cell) cell$value)) == ""))
})

test_that("a refused automatic plot run leaves the previous results in place", {
  run <- refused_run_class("statsplot2")
  set.seed(1)
  d <- data.frame(v = rnorm(40) + rep(0:1, 20), g = factor(rep(c("a", "b"), 20)), s = factor(rep(c("m", "f"), each = 20)))
  a <- run(d, dep = "v", group = "g", grvar = "s", showExplanations = TRUE, showSummary = TRUE)
  expect_refused_run_keeps(a, d[0, ], "no rows")
  expect_refused_run_keeps(a, transform(d, g = factor("a")), "single level")
  thin <- transform(d, s = factor(seq_len(40)))   # the last check in .run(): no split level can be drawn
  expect_refused_run_keeps(a, thin, "fewer than 2 complete observations")
  refused_run_again(a, d, dep = NULL, group = NULL)
  expect_match(a$results$todo$content, "Welcome")
  for (nm in c("summary", "ExplanationMessage"))
    expect_identical(a$results[[nm]]$content, "<div></div>", info = nm)
  expect_false(any(vapply(Filter(function(i) inherits(i, "Notice"), a$results$items), function(i) i$visible, NA)))
})
