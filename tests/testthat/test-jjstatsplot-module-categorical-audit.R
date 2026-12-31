module_cat_new <- function(name, data, ...) {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[[1L]]
  } else {
    testthat::testing_package()
  }
  namespace <- asNamespace(package)
  options <- get(paste0(name, "Options"), namespace, inherits = FALSE)$new(...)
  get(paste0(name, "Class"), namespace, inherits = FALSE)$new(
    options = options, data = data, datasetId = "module-categorical-audit", analysisId = 1L
  )
}

module_cat_run <- function(name, data, ...) {
  analysis <- module_cat_new(name, data, ...)
  analysis$run()
  analysis
}

module_cat_notices <- function(analysis) {
  visible <- Filter(function(item) inherits(item, "Notice") && isTRUE(item$visible),
    analysis$results$items)
  paste(vapply(visible, function(item) as.character(item$content), ""), collapse = "\n")
}

module_cat_change <- function(analysis, option, value, data) {
  # Apply the value and binding updates made by Options$fromProtoBuf().
  item <- analysis$options$option(option)
  item$value <- value
  assign(option, value, envir = analysis$options$.__enclos_env__$private$.env)
  analysis$.__enclos_env__$private$.data <- data
  analysis$optionsChangedHandler(option)
  analysis$run()
}

module_cat_html <- function(item) paste(as.character(item$content), collapse = "")

test_that("stratified bar analysis warns about opposite odds ratios of zero and infinity", {
  data <- expand.grid(category = c("A", "B"), segment = c("No", "Yes"),
    panel = c("First", "Second"))
  data$n <- c(20, 0, 0, 20, 0, 20, 20, 0)
  run <- function(d) module_cat_run("jjsegmentedtotalbar", d, x_var = "category",
    y_var = "n", fill_var = "segment", facet_var = "panel", y_is_count = TRUE,
    show_statistical_tests = TRUE, fisher_exact = TRUE)

  analysis <- run(data)
  counts <- stats::xtabs(n ~ category + segment + panel, data = data)
  expect_equal(analysis$results$statistical_tests$asDF$p_value[1L],
    stats::mantelhaen.test(counts, correct = FALSE)$p.value)
  expect_equal(vapply(seq_len(dim(counts)[3L]), function(i) {
    unname(stats::fisher.test(counts[, , i])$estimate)
  }, numeric(1L)), c(Inf, 0))
  expect_match(module_cat_notices(analysis), "Opposing Stratum Directions", fixed = TRUE)

  data$n <- rep(c(20, 0, 0, 20), 2L)
  expect_false(grepl("Opposing Stratum Directions", module_cat_notices(run(data)), fixed = TRUE))
})

test_that("Pie interpretation matches hidden, Fisher and Pearson chart results", {
  data <- expand.grid(y = c("A", "B"), g = c("C", "T"))
  data$n <- c(1, 3, 4, 1)
  run <- function(d, subtitle) module_cat_run("jjpiestats", d, dep = "y", group = "g", counts = "n",
    typestatistics = "nonparametric", showInterpretation = TRUE, showAssumptions = TRUE,
    resultssubtitle = subtitle)

  hidden <- module_cat_html(run(data, FALSE)$results$interpretation)
  expect_match(hidden, "Statistical subtitles are disabled", fixed = TRUE)
  expect_false(grepl("exact p-value reported|the chart subtitle reports", hidden))

  fisher <- module_cat_html(run(data, TRUE)$results$interpretation)
  expect_match(fisher, "p-value of Fisher", fixed = TRUE)
  expect_match(fisher, "conditional maximum-likelihood estimate", fixed = TRUE)
  expect_false(grepl("Cram\u00e9r's V", fisher, fixed = TRUE))

  data$n <- data$n * 12
  pearson <- module_cat_html(run(data, TRUE)$results$interpretation)
  expect_match(pearson, "Pearson chi-square", fixed = TRUE)
  expect_match(pearson, "Cram\u00e9r's V", fixed = TRUE)
})

test_that("Lollipop threshold colors and extrema are local to compared values", {
  data <- data.frame(value = c(0, 1, 2e8), group = factor(c("A", "B", "C")))
  for (n in c(2L, 3L)) {
    analysis <- module_cat_run("lollipop", data[seq_len(n), ], dep = "value", group = "group",
      conditionalColor = TRUE, colorThreshold = 0, aggregation = "none")
    summary <- analysis$results$summary$asDF
    # 1.2.1 release review: without aggregation the row names the single lowest value.
    expect_identical(summary$details[summary$statistic == "Group With the Lowest Single Value"], "A")
    grDevices::pdf(NULL)
    tryCatch({
      expect_true(analysis$.__enclos_env__$private$.plot(analysis$results$plot,
        ggplot2::theme_grey(), list(palette = "jmv")))
      plot <- ggplot2::last_plot()
      actual <- ggplot2::ggplot_build(plot)$data[[2L]]$colour[plot$data$group == "B"]
      expect_identical(actual, "#E69F00")
    }, finally = grDevices::dev.off())
  }
})

test_that("Arc and Lollipop clear previous results after variable deselection", {
  data <- data.frame(from = factor(c("X", "Y", "Z")), to = factor(c("Y", "Z", "X")))
  arc <- module_cat_run("jjarcdiagram", data, source = "from", target = "to", showStats = TRUE,
    showAssumptions = TRUE, showGlossary = TRUE, showSummary = TRUE)
  outputs <- c("networkInterpretation", "assumptions", "glossary", "reportSentence")
  cells <- function() unlist(lapply(arc$results$networkStats$rowKeys, function(key)
    vapply(c("count", "value", "details"), function(col)
      as.character(arc$results$networkStats$getCell(rowKey = key, col = col)$value), "")))
  expect_true(any(nzchar(cells())))
  html <- function() vapply(outputs, function(id) module_cat_html(arc$results[[id]]), "")
  before <- html()
  expect_true(all(nchar(before) > nchar("<div></div>")))
  module_cat_change(arc, "source", NULL, data)
  expect_identical(unname(html()), rep("<div></div>", length(outputs)))
  expect_false(any(nzchar(cells())))

  data <- data.frame(value = c(3, 2, 6, 9), group = factor(c("A", "A", "B", "B")))
  lollipop <- module_cat_run("lollipop", data, dep = "value", group = "group", aggregation = "sum")
  expect_match(module_cat_notices(lollipop), "Small Sample Size", fixed = TRUE)
  module_cat_change(lollipop, "dep", NULL, data)
  expect_identical(module_cat_notices(lollipop), "")
  expect_null(lollipop$results$plot$state)
  expect_match(lollipop$results$todo$title, "Instructions", fixed = TRUE)

  if (requireNamespace("RProtoBuf", quietly = TRUE) && exists("local_jamovi_protobuf")) {
    local_jamovi_protobuf()
    elements <- arc$asProtoBuf(final = TRUE)$results$group$elements
    cleared <- Filter(function(item) item$name %in% outputs, elements)
    expect_identical(vapply(cleared, function(item) item$html$content, ""),
      rep("<div></div>", length(outputs)))
    elements <- lollipop$asProtoBuf(final = TRUE)$results$group$elements
    notices <- Filter(function(item) startsWith(item$name, ".notice"), elements)
    visible <- RProtoBuf::P("jamovi.coms.Visible")
    expect_true(all(vapply(notices, function(item) {
      item$visible %in% c(visible$NO, visible$DEFAULT_NO)
    }, logical(1L))))
  }

  arc_data <- data.frame(from = factor(c("X", "Y", "Z")), to = factor(c("Y", "Z", "X")))
  module_cat_change(arc, "source", "from", arc_data)
  expect_identical(html(), before)
  module_cat_change(lollipop, "dep", "value", data)
  expect_equal(lollipop$results$summary$rowCount, 8L)
  count <- tryCatch(suppressWarnings(lollipop$results$summary$asDF$count[1L]),
    error = conditionMessage)
  expect_equal(count, 2L)
  expect_match(module_cat_notices(lollipop), "Small Sample Size", fixed = TRUE)
})

test_that("Waffle and Lollipop diagnose missing numeric values specifically", {
  data <- data.frame(group = factor(c("A", "B")), n = c(NA_real_, NA_real_))
  waffle <- function(d) module_cat_run("jwaffle", d, groups = "group", counts = "n")
  lollipop <- function(d) module_cat_run("lollipop", d, group = "group", dep = "n")
  expect_match(tryCatch(waffle(data), error = conditionMessage), "has no observed values")
  expect_match(tryCatch(lollipop(data), error = conditionMessage),
    "selected numeric variable has no observed values", fixed = TRUE)

  data$n <- c(0, 0)
  expect_error(waffle(data), "sums to zero")
  data$n <- c("abc", "def")
  expect_error(lollipop(data), "requires a numeric variable|Dependent variable must be numeric")
})
