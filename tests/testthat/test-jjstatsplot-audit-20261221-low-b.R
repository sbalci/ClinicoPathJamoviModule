# Regression tests for the LOW findings of the module audit of 2026-12-21
# (docs/audit/MODULE_AUDIT_REPORT_20261221-2358.md), group B: jjbarstats, jjpiestats,
# jjsegmentedtotalbar, jjdotchart and statsplot2. Each test fails on the code before the fix.

pkg <- "ClinicoPath"
ns_get <- function(nm) getFromNamespace(nm, pkg)
new_analysis <- function(fn, data, ...) {
  ns_get(paste0(fn, "Class"))$new(options = ns_get(paste0(fn, "Options"))$new(...), data = data)
}
run_analysis <- function(fn, data, ...) {
  a <- new_analysis(fn, data, ...)
  a$init()
  a$run()
  a
}
priv <- function(a) a$.__enclos_env__$private
mock_private <- function(a, name, fun) {
  env <- priv(a)
  unlockBinding(name, env)
  assign(name, fun, envir = env)
}
notice_list_text <- function(a) {
  paste(vapply(priv(a)$.noticeList, function(n) paste(n$type, n$title, n$content), character(1)),
        collapse = "\n")
}
notice_text <- function(a) {
  it <- Filter(function(i) inherits(i, "Notice") && isTRUE(i$visible), a$results$items)
  paste(vapply(it, function(i) i$content, character(1)), collapse = "\n")
}
strip_html <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", x))
rendered_plot <- function(image) {
  tf <- tempfile(fileext = ".png")
  on.exit(unlink(tf))
  image$saveAs(tf)
  ggplot2::last_plot()
}
bar_data <- function() {
  set.seed(21)
  data.frame(y = factor(sample(c("a", "b"), 60, TRUE)), g = factor(sample(c("A", "B"), 60, TRUE)))
}

# ---- jjbarstats -------------------------------------------------------------------------

test_that("jjbarstats cache key changes with the type of statistic", {
  d <- bar_data()
  hash_of <- function(type) priv(run_analysis("jjbarstats", d, dep = "y", group = "g",
                                              typestatistics = type))$.data_hash
  expect_false(identical(hash_of("parametric"), hash_of("bayes")))
})

test_that("jjbarstats reports an expected-count check that could not run, never 'satisfied'", {
  d <- bar_data()
  a <- run_analysis("jjbarstats", d, dep = "y", group = "g")
  mock_private(a, ".getWeightedTable", function(...) matrix(0, 2, 2))  # chisq.test() errors
  fc <- priv(a)$.computeFisherDecision(d, "y")
  expect_true(is.na(fc$assumption_violated))
  pe <- priv(a)
  pe$.noticeList <- list()
  pe$.emitDataQualityNotices(d)
  txt <- notice_list_text(a)
  expect_match(txt, "Expected-count check not run", fixed = TRUE)
  expect_match(txt, "could not run", fixed = TRUE)
})

test_that("jjbarstats plot error names the variable, not the progress label", {
  d <- bar_data()
  a <- run_analysis("jjbarstats", d, dep = "y", group = "g")
  mock_private(a, ".callGGBarStats", function(...) stop("boom"))
  err <- tryCatch(priv(a)$.createBarPlot(d, "y", ggplot2::theme_gray(), progress_label = "main plot"),
                  error = function(e) conditionMessage(e))
  expect_match(err, "Bar chart creation failed for y.", fixed = TRUE)
  expect_false(grepl("main plot", err, fixed = TRUE))
})

# ---- jjpiestats -------------------------------------------------------------------------

pie_data <- function() {
  set.seed(5)
  data.frame(y = factor(sample(c("Lo", "Mid", "Hi"), 90, TRUE)), g = factor(sample(c("A", "B"), 90, TRUE)))
}

test_that("jjpiestats Summary and Methods name the overall pie's goodness-of-fit test and null", {
  a <- run_analysis("jjpiestats", pie_data(), dep = "y", group = "g", resultssubtitle = TRUE,
                    showSummary = TRUE, showReport = TRUE)
  for (item in c("summary", "report"))
    expect_match(strip_html(a$results[[item]]$content),
                 "The overall pie chart of y also tests its categories against equal proportions, using Pearson's chi-squared goodness-of-fit test.",
                 fixed = TRUE)
  b <- run_analysis("jjpiestats", pie_data(), dep = "y", group = "g", resultssubtitle = TRUE,
                    ratio = "0.2,0.3,0.5", showReport = TRUE)
  expect_match(strip_html(b$results$report$content), "against the expected proportions entered (0.2,0.3,0.5)", fixed = TRUE)
  # no group: the analysis is the goodness-of-fit test itself, no extra sentence
  c1 <- run_analysis("jjpiestats", pie_data(), dep = "y", resultssubtitle = TRUE, showSummary = TRUE)
  expect_false(grepl("overall pie chart", c1$results$summary$content, fixed = TRUE))
})

test_that("jjpiestats does not report expected proportions as matched when no test reads them", {
  a <- run_analysis("jjpiestats", pie_data(), dep = "y", ratio = "0.2,0.3,0.5")
  txt <- notice_text(a)
  expect_match(txt, "Expected proportions not used", fixed = TRUE)
  expect_false(grepl("Matched to the categories", txt, fixed = TRUE))
  on <- run_analysis("jjpiestats", pie_data(), dep = "y", ratio = "0.2,0.3,0.5", resultssubtitle = TRUE)
  expect_match(notice_text(on), "Matched to the categories", fixed = TRUE)
})

test_that("jjpiestats rescales expected proportions with any positive total, as jjbarstats does", {
  d <- pie_data()
  a <- run_analysis("jjpiestats", d, dep = "y", ratio = "1,1,2", resultssubtitle = TRUE)
  txt <- notice_text(a)
  expect_match(txt, "'1,1,2' sums to 4, so it was rescaled to sum to 1.", fixed = TRUE)
  expect_false(grepl("Expected proportions ignored", txt, fixed = TRUE))
  expect_equal(priv(a)$.effectiveOptionsList()$ratio, c(0.25, 0.25, 0.5))
  oracle <- stats::chisq.test(table(d$y), p = c(0.25, 0.25, 0.5))
  sub <- ggstatsplot::extract_stats(rendered_plot(a$results$plot1))$subtitle_data
  expect_equal(unname(sub$statistic), unname(oracle$statistic), tolerance = 1e-8)
})

test_that("jjpiestats setup panel has no '(cached)' suffix and Analysis settings say Yes/No", {
  a <- run_analysis("jjpiestats", pie_data(), dep = "y", group = "g", messages = TRUE)
  todo <- strip_html(a$results$todo$content)
  expect_false(grepl("cached", todo, fixed = TRUE))
  expect_match(todo, "Pie chart analysis ready for y, grouped by g.", fixed = TRUE)
  expect_match(todo, "Data prepared: 90 observations.", fixed = TRUE)
  txt <- notice_text(a)
  expect_match(txt, "Paired: No.", fixed = TRUE)
  expect_false(grepl("Paired: FALSE", txt, fixed = TRUE))
})

test_that("jjpiestats assumptions panel says when the expected-count check could not run", {
  d <- data.frame(y = factor(c("a", "b", "a", "b")), g = factor(c("A", "A", "B", "B")), n = c(5, 6, 7, 8))
  a <- run_analysis("jjpiestats", d, dep = "y", group = "g", counts = "n")
  bad <- transform(d, n = 0)   # every weight dropped: the table is empty and chisq.test() errors
  txt <- strip_html(priv(a)$.generateAssumptionsContent(bad))
  expect_match(txt, "The expected-count check could not run", fixed = TRUE)
  expect_false(grepl("No issue was detected", txt, fixed = TRUE))
})

test_that("jjpiestats slice labels use Percentage Decimal Digits, not the statistics' digits", {
  d <- data.frame(y = factor(rep(c("a", "b", "c"), each = 10)))
  lbl <- function(...) rendered_plot(run_analysis("jjpiestats", d, dep = "y", label = "percentage", ...)$results$plot1)$data$.label
  expect_true(all(lbl(digits = 4) == "33%"))          # was "33.3333%"
  expect_true(all(lbl(digitsperc = 1) == "33.3%"))
})

# ---- jjsegmentedtotalbar ----------------------------------------------------------------

test_that("jjsegmentedtotalbar summary quotes the per-panel test when one panel is non-empty", {
  d <- expand.grid(x = c("A", "B"), f = c("yes", "no"), p = c("P1", "P2"))
  d$n <- c(20, 5, 5, 20, 0, 0, 0, 0)
  a <- ns_get("jjsegmentedtotalbar")(data = d, x_var = "x", y_var = "n", fill_var = "f", facet_var = "p",
                                     y_is_count = TRUE, show_statistical_tests = TRUE, showSummary = TRUE)
  s <- a$clinical_summary$content
  expect_false(grepl("no test of whether the composition differs", s, fixed = TRUE))
  p <- stats::chisq.test(matrix(c(20, 5, 5, 20), 2), correct = FALSE)$p.value
  expect_match(s, sprintf("Pearson's chi-square test indicated an association between x and f (%s)",
                          if (p < 0.001) "p < 0.001" else sprintf("p = %.3f", p)), fixed = TRUE)
})

test_that("jjsegmentedtotalbar label controls are enabled when a preset draws percentage labels", {
  path <- testthat::test_path("..", "..", "jamovi", "jjsegmentedtotalbar.u.yaml")
  skip_if_not(file.exists(path), "jamovi/ sources are not in the installed-check layout")
  u <- yaml::read_yaml(path)
  find_ctrl <- function(x, nm) {
    if (is.list(x) && identical(x$name, nm)) return(x)
    if (is.list(x)) for (el in x) { r <- find_ctrl(el, nm); if (!is.null(r)) return(r) }
    NULL
  }
  expect_equal(find_ctrl(u, "percentage_format")$enable,
               "(plot_type:stacked && (show_percentages || !analysis_preset:custom))")
  expect_equal(find_ctrl(u, "label_threshold")$enable,
               "(plot_type:stacked && (show_percentages || show_counts || !analysis_preset:custom))")
})

test_that("jjsegmentedtotalbar clears a filled table to a valid empty table", {
  d <- expand.grid(x = c("A", "B"), f = c("yes", "no"))
  d$n <- c(20, 5, 5, 20)
  a <- run_analysis("jjsegmentedtotalbar", d, x_var = "x", y_var = "n", fill_var = "f",
                    y_is_count = TRUE, show_statistical_tests = TRUE)
  tab <- a$results$statistical_tests
  expect_gt(tab$rowCount, 0)
  priv(a)$.clearTableRows(tab)
  expect_equal(tab$rowCount, 0L)
  expect_equal(nrow(tab$asDF), 0L)
})

# ---- jjdotchart -------------------------------------------------------------------------

test_that("jjdotchart rejects a missing reference value without replacing the option", {
  d <- data.frame(g = factor(rep(c("A", "B", "C"), each = 5)), y = rnorm(15))
  a <- new_analysis("jjdotchart", d, dep = "y", group = "g", testvalue = NA)
  a$init(noThrow = TRUE)
  expect_true(is.na(a$options$testvalue))   # was overwritten with Inf
  expect_error(a$run(), "Reference value must be a finite number", fixed = TRUE)
  expect_true(is.na(a$options$testvalue))
})

# ---- statsplot2 -------------------------------------------------------------------------

test_that("statsplot2 renderer reuses the prepared data and raises no notices", {
  set.seed(8)
  d <- data.frame(y = c(rnorm(39), Inf), g = factor(rep(c("A", "B"), 20)))
  a <- run_analysis("statsplot2", d, dep = "y", group = "g")
  calls <- 0L
  orig <- priv(a)$.prepareDataForPlot
  mock_private(a, ".prepareDataForPlot", function(...) { calls <<- calls + 1L; orig(...) })
  rendered_plot(a$results$plot)
  expect_identical(calls, 0L)               # the cached plot's data is reused
  # A render with no run behind it (reopened .omv) prepares again, silently.
  pe <- priv(a)
  pe$.cached_plot <- NULL
  pe$.noticeList <- list()
  rendered_plot(a$results$plot)
  expect_identical(calls, 1L)
  expect_length(priv(a)$.noticeList, 0L)    # "Non-finite values excluded" was raised from the renderer
})

test_that("statsplot2 long-format reshape notice is INFO", {
  set.seed(11)
  lg <- data.frame(id = rep(1:30, each = 2), t = factor(rep(c("T1", "T2"), 30)),
                   r = factor(sample(c("CR", "PD"), 60, TRUE)))
  a <- run_analysis("statsplot2", lg, dep = "r", group = "t", subjectID = "id", direction = "repeated")
  types <- vapply(Filter(function(n) identical(n$title, "Long-format repeated categorical data reshaped"),
                         priv(a)$.noticeList), function(n) n$type, character(1))
  expect_identical(types, "INFO")
})

test_that("statsplot2 notices keep a variable name that looks like an HTML tag", {
  set.seed(9)
  d <- data.frame(y = c(rnorm(39), Inf), g = factor(rep(c("A", "B"), 20)), check.names = FALSE)
  names(d)[1] <- "<b>"
  a <- run_analysis("statsplot2", d, dep = "<b>", group = "g")
  txt <- notice_text(a)
  expect_match(txt, "'< b>' contains 1 non-finite value(s)", fixed = TRUE)   # was "'' contains ..."
})
