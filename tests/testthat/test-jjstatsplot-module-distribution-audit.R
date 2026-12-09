module_distribution_namespace <- function() {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[[1L]]
  } else {
    testthat::testing_package()
  }
  asNamespace(package)
}

module_distribution_analysis <- function(name, data, ...) {
  ns <- module_distribution_namespace()
  options <- get(paste0(name, "Options"), envir = ns, inherits = FALSE)$new(...)
  analysis <- get(paste0(name, "Class"), envir = ns, inherits = FALSE)$new(
    options = options, data = data, datasetId = "module-audit", analysisId = 1L)
  suppressMessages(analysis$run())
  analysis
}

module_distribution_notices <- function(analysis) {
  notices <- Filter(function(item) inherits(item, "Notice") && isTRUE(item$visible),
                    analysis$results$items)
  paste(vapply(notices, function(item) item$content, character(1)), collapse = "\n")
}

module_distribution_wire_notices <- function(analysis) {
  visibility <- RProtoBuf::P("jamovi.coms.Visible")
  elements <- analysis$asProtoBuf(final = TRUE)$results$group$elements
  shown <- Filter(function(item) {
    item$has("notice") && item$visible %in% c(visibility$YES, visibility$DEFAULT_YES)
  }, elements)
  paste(vapply(shown, function(item) item$notice$content, character(1)), collapse = "\n")
}

module_distribution_render <- function(analysis) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  rendered <- analysis$.__enclos_env__$private$.plot(
    analysis$results$plot, ggplot2::theme_grey(), list(palette = "jmv"))
  expect_true(isTRUE(rendered))
  ggplot2::last_plot()
}

module_distribution_change_option <- function(analysis, name, value) {
  # Update the active option and its expression binding as Options$fromProtoBuf() does.
  option <- analysis$options$option(name)
  option$value <- value
  values <- analysis$options$.__enclos_env__$private$.env
  values[[name]] <- value
  analysis$optionsChangedHandler(name)
  suppressMessages(analysis$run())
}

test_that("Raincloud describes the stored numeric values of a labelled variable", {
  data <- data.frame(y = factor(rep(1:5, 2)), group = rep(c("A", "B"), each = 5))
  attr(data$y, "values") <- seq(10, 50, by = 10)
  numeric_data <- data
  numeric_data$y <- jmvcore::toNumeric(data$y)
  fit <- function(d) module_distribution_analysis("raincloud", d, dep_var = "y",
                                                   group_var = "group", show_statistics = TRUE)
  coded <- fit(data)
  expect_equal(coded$results$statistics$asDF$mean, c(30, 30))
  expect_equal(coded$results$statistics$asDF, fit(numeric_data)$results$statistics$asDF)
  levels(data$y) <- c("Very low", "Low", "Middle", "High", "Very high")
  attr(data$y, "values") <- seq(10, 50, by = 10)
  expect_equal(fit(data)$results$statistics$asDF$mean, c(30, 30))
})

test_that("Automatic Plot Selection draws wide categorical transitions from a constant baseline", {
  data <- data.frame(before = factor(rep("Low", 8L)),
                     after = factor(rep(c("Low", "High"), each = 4L)))
  analysis <- module_distribution_analysis("statsplot2", data, dep = "after", group = "before",
                                          direction = "repeated", alluvsty = "t1")
  plot <- module_distribution_render(analysis)
  expect_identical(as.character(plot$data$gr), rep("Low", 2L))
  expect_setequal(as.character(plot$data$dp), c("Low", "High"))
  expect_equal(plot$data$n, c(4, 4))
  alternative <- module_distribution_analysis("statsplot2", data, dep = "after", group = "before",
                                              direction = "repeated", alluvsty = "t2")
  expect_s3_class(module_distribution_render(alternative), "ggplot")
  same_categories <- transform(data, after = before)
  expect_error(module_distribution_analysis("statsplot2", same_categories, dep = "after",
                                            group = "before", direction = "repeated"),
               "single category")
})

test_that("wide categorical transitions can converge at a constant follow-up", {
  categories <- c("Low", "High")
  data <- data.frame(before = factor(rep(categories, each = 4L), levels = categories),
                     after = factor(rep("High", 8L), levels = categories))
  fit <- function(style) module_distribution_analysis(
    "statsplot2", data, dep = "after", group = "before", direction = "repeated",
    alluvsty = style
  )
  plot <- module_distribution_render(fit("t1"))
  expected <- subset(as.data.frame(table(data)), Freq > 0L)
  expect_equal(plot$data$n, expected$Freq)
  expect_identical(as.character(plot$data$gr), as.character(expected$before))
  expect_identical(as.character(plot$data$dp), as.character(expected$after))
  expect_s3_class(module_distribution_render(fit("t2")), "ggplot")
})

test_that("Automatic Plot Selection distinguishes eligible split inputs and test sizes", {
  cells <- expand.grid(outcome = c("Low", "High"), arm = c("A", "B"))
  panel <- function(label, counts) {
    transform(cells[rep(seq_len(nrow(cells)), counts), ], centre = label)
  }
  data <- rbind(panel("North", c(6L, 5L, 5L, 6L)), panel("South", rep(5L, 4L)),
                data.frame(outcome = c("Low", NA, "High"), arm = "A",
                           centre = c("Small", "North", NA)))
  local_jamovi_protobuf()
  analysis <- module_distribution_analysis("statsplot2", data, dep = "outcome", group = "arm",
                                            grvar = "centre", showSummary = TRUE)
  notices <- module_distribution_wire_notices(analysis)
  expect_match(notices, "Split panel(s) omitted", fixed = TRUE)
  expect_match(notices, "Complete observations in eligible split panels: 42 of 45", fixed = TRUE)
  expect_match(notices, "2 row(s) carried a missing value", fixed = TRUE)
  expect_match(notices, "Across 2 split panels", fixed = TRUE)
  for (size in c(20L, 22L)) {
    expect_match(analysis$results$summary$content, paste0("n = ", size, "."), fixed = TRUE)
  }

  histories <- data.frame(id = factor(rep(seq_len(6), each = 2L)),
                          visit = rep(c("Baseline", "Follow-up"), 6L),
                          response = rep(c("Low", "High"), 6L),
                          centre = rep(c("North", "Small", "South"), c(6L, 2L, 4L)))
  histories$response[12L] <- NA
  alluvial <- module_distribution_analysis("statsplot2", histories, dep = "response",
                                            group = "visit", subjectID = "id", grvar = "centre",
                                            direction = "repeated")
  notices <- module_distribution_wire_notices(alluvial)
  expect_match(notices, "Subjects with complete histories in eligible split panels: 3 of 6",
               fixed = TRUE)
  expect_match(notices, "1 subject(s) without a complete record", fixed = TRUE)
})

test_that("categorical Line Chart confidence intervals leave a gap for singleton cells", {
  data <- data.frame(visit = factor(rep(LETTERS[1:5], c(4L, 4L, 1L, 4L, 4L))),
                     value = c(1, 3, 5, 2, 2, 4, 6, 3, 10, 6, 8, 7, 9, 7, 9, 8, 12))
  second <- rbind(transform(data, value = value - 1), data.frame(visit = "C", value = 13))
  grouped <- rbind(transform(data, arm = "A"), transform(second, arm = "B"))
  for (parameters in list(list(data = data, groupby = NULL),
                          list(data = grouped, groupby = "arm"))) {
    analysis <- module_distribution_analysis("linechart", parameters$data, xvar = "visit",
                                              yvar = "value", groupby = parameters$groupby,
                                              confidence = TRUE, trendline = FALSE)
    plot <- module_distribution_render(analysis)
    built <- ggplot2::ggplot_build(plot)
    layer <- function(geom) built$data[[which(vapply(plot$layers, function(item) {
      inherits(item$geom, geom)
    }, logical(1)))]]
    ribbon <- layer("GeomRibbon")
    line <- layer("GeomLine")
    expect_equal(sum(is.na(ribbon$ymin) & is.na(ribbon$ymax)), 1L)
    for (i in seq_along(unique(ribbon$group))) {
      expected <- if (i == 1L) data else second
      bounds <- lapply(split(expected$value, expected$visit), function(values) {
        if (length(values) > 1L) unname(stats::t.test(values)$conf.int) else rep(NA_real_, 2L)
      })
      current <- ribbon[ribbon$group == unique(ribbon$group)[i], ]
      expect_equal(current$ymin, unname(vapply(bounds, `[`, numeric(1), 1L)))
      expect_equal(current$ymax, unname(vapply(bounds, `[`, numeric(1), 2L)))
      expect_equal(line$y[line$group == unique(line$group)[i]],
                   as.numeric(tapply(expected$value, expected$visit, mean)))
    }
  }
})

test_that("Hull Plot exported syntax preserves the selected variable and option values", {
  data <- data.frame(x = 1:8, y = c(3, 1, 4, 2, 8, 6, 5, 7), group = rep(c("A", "B"), each = 4),
                     color = rep(c("M", "N"), 4), size = 2:9)
  names(data) <- c("Time (days)", "Signal level", "Study arm", "Sample label", "Point weight")
  title <- 'Group "A" distributions'
  analysis <- module_distribution_analysis(
    "hullplot", data, x_var = names(data)[1], y_var = names(data)[2], group_var = names(data)[3],
    color_var = names(data)[4], size_var = names(data)[5], plot_title = title, show_statistics = TRUE)
  call <- parse(text = analysis$asSource(), keep.source = FALSE)[[1L]]
  arguments <- as.list(call)[-1L]
  expect_identical(arguments$x_var, names(data)[1])
  expect_identical(arguments$y_var, names(data)[2])
  expect_identical(arguments$group_var, names(data)[3])
  expect_identical(arguments$color_var, names(data)[4])
  expect_identical(arguments$size_var, names(data)[5])
  expect_identical(arguments$plot_title, title)
  arguments$data <- data
  wrapper <- get("hullplot", envir = module_distribution_namespace(), inherits = FALSE)
  restored <- do.call(wrapper, arguments)
  expect_equal(restored$statistics$asDF, analysis$results$statistics$asDF)
})

test_that("Raincloud retires comparison notices when comparisons are switched off", {
  local_jamovi_protobuf()
  data <- data.frame(y = rep(4, 10), group = rep(c("A", "B"), each = 5))
  analysis <- module_distribution_analysis("raincloud", data, dep_var = "y", group_var = "group",
                                          comparison_test = TRUE, comparison_method = "ttest")
  text <- "All values of the dependent variable are identical"
  expect_match(module_distribution_notices(analysis), text, fixed = TRUE)
  expect_match(module_distribution_wire_notices(analysis), text, fixed = TRUE)
  module_distribution_change_option(analysis, "comparison_test", FALSE)
  expect_false(grepl(text, module_distribution_notices(analysis), fixed = TRUE))
  expect_false(grepl(text, module_distribution_wire_notices(analysis), fixed = TRUE))
  module_distribution_change_option(analysis, "comparison_test", TRUE)
  expect_match(module_distribution_notices(analysis), text, fixed = TRUE)
})

test_that("Raincloud clears its report and data when a required variable is deselected", {
  local_jamovi_protobuf()
  data <- data.frame(y = seq_len(12), group = rep(c("A", "B"), each = 6))
  analysis <- module_distribution_analysis("raincloud", data, dep_var = "y", group_var = "group",
                                          show_statistics = TRUE, comparison_test = TRUE)
  expect_match(analysis$results$interpretation$content, "12 data points", fixed = TRUE)
  module_distribution_change_option(analysis, "dep_var", NULL)
  expect_identical(analysis$results$interpretation$content, "<div></div>")
  expect_false(grepl("12 data points", analysis$results$interpretation$content, fixed = TRUE))
  expect_equal(analysis$results$statistics$rowCount, 0L)
  expect_equal(analysis$results$comparison$rowCount, 0L)
  expect_null(analysis$results$plot$state)
  analysis$.__enclos_env__$private$.data <- data
  module_distribution_change_option(analysis, "dep_var", "y")
  expect_match(analysis$results$interpretation$content, "12 data points", fixed = TRUE)
  expect_equal(analysis$results$statistics$rowCount, 2L)
})

test_that("Ridgeline Plot retires its success notice after deselecting a variable", {
  local_jamovi_protobuf()
  data <- data.frame(x = rep(1:5, 2), y = factor(rep(c("A", "B"), each = 5)))
  analysis <- module_distribution_analysis("jjridges", data, x_var = "x", y_var = "y",
                                          show_stats = TRUE)
  text <- "Ridge plot analysis completed successfully"
  expect_match(module_distribution_notices(analysis), text, fixed = TRUE)
  module_distribution_change_option(analysis, "x_var", NULL)
  expect_false(grepl(text, module_distribution_notices(analysis), fixed = TRUE))
  expect_false(grepl(text, module_distribution_wire_notices(analysis), fixed = TRUE))
  # A native session re-reads the selected columns. Supply the original in-memory data again.
  analysis$.__enclos_env__$private$.data <- data
  module_distribution_change_option(analysis, "x_var", "x")
  expect_match(module_distribution_notices(analysis), text, fixed = TRUE)
})

test_that("Histogram describes the bar for constant data with a manual width", {
  data <- data.frame(y = rep(4, 20))
  analysis <- module_distribution_analysis("jjhistostats", data, dep = "y", resultssubtitle = TRUE,
                                          changebinwidth = TRUE, binwidth = 1)
  counts <- ggplot2::ggplot_build(module_distribution_render(analysis))$data[[1L]]$count
  expect_equal(sum(counts), nrow(data))
  notices <- module_distribution_notices(analysis)
  expect_match(notices, "constant values", fixed = TRUE)
  expect_false(grepl("will be empty", notices, fixed = TRUE))
  automatic <- module_distribution_analysis("jjhistostats", data, dep = "y")
  expect_match(module_distribution_notices(automatic), "will be empty", fixed = TRUE)
})

test_that("Hull Plot draws an estimable ellipse for nearly collinear points", {
  data <- data.frame(x = 1:8, y = 1:8 + 5e-7 * c(-3, 3, 1, -1, 2, -2, -3, 3),
                     group = factor(rep("A", 8)))
  build <- function(data) module_distribution_analysis("hullplot", data, x_var = "x", y_var = "y",
                                                        group_var = "group", confidence_ellipses = TRUE)
  analysis <- build(data)
  reference <- ggplot2::ggplot(data, ggplot2::aes(x, y)) + ggplot2::stat_ellipse()
  expect_true(all(is.finite(ggplot2::ggplot_build(reference)$data[[1L]]$y)))
  plot <- module_distribution_render(analysis)
  ellipse <- which(vapply(plot$layers, function(layer) inherits(layer$stat, "StatEllipse"),
                          logical(1)))
  expect_length(ellipse, 1L)
  if (length(ellipse) == 1L) {
    vertices <- ggplot2::ggplot_build(plot)$data[[ellipse]]
    expect_equal(nrow(vertices), 52L)
    expect_true(all(is.finite(vertices$x) & is.finite(vertices$y)))
  }
  expect_false(grepl("ellipse omitted", module_distribution_notices(analysis), ignore.case = TRUE))
  exact <- build(transform(data, y = 2 * x))
  expect_match(module_distribution_notices(exact), "ellipse omitted", ignore.case = TRUE)
})
