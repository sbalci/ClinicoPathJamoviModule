categorical_repair_namespace <- function() {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[[1L]]
  } else {
    testthat::testing_package()
  }
  if (length(package) != 1L || is.na(package) || !nzchar(package))
    stop("Cannot determine the package under test", call. = FALSE)
  asNamespace(package)
}

categorical_repair_analysis <- function(name, data, ...) {
  ns <- categorical_repair_namespace()
  options <- get(paste0(name, "Options"), envir = ns, inherits = FALSE)$new(...)
  analysis <- get(paste0(name, "Class"), envir = ns, inherits = FALSE)$new(
    options = options, data = data
  )
  analysis$init()
  analysis$run()
  analysis
}

categorical_repair_plot <- function(analysis, output = "plot2") {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  rendered <- analysis$.__enclos_env__$private[[paste0(".", output)]](
    analysis$results[[output]], ggplot2::theme_grey(), list(palette = "jmv")
  )
  expect_true(isTRUE(rendered))
  ggplot2::last_plot()
}

categorical_repair_notices <- function(analysis) {
  notices <- Filter(function(x) inherits(x, "Notice") && isTRUE(x$visible), analysis$results$items)
  paste(vapply(notices, function(x) as.character(x$content), ""), collapse = "\n")
}

test_that("Bar Charts withhold ineligible split McNemar results and keep the bars", {
  data <- expand.grid(y = c("A", "B"), g = c("A", "B"), s = c("High", "Low"))
  data$n <- c(15, 4, 9, 12, 0, 7, 1, 0)
  analysis <- categorical_repair_analysis("jjbarstats", data, dep = "y", group = "g",
    grvar = "s", counts = "n", paired = TRUE, resultssubtitle = TRUE, proportiontest = FALSE
  )
  plot <- categorical_repair_plot(analysis)
  valid <- plot[[1L]]
  small <- plot[[2L]]
  high <- stats::xtabs(n ~ y + g, data = data[data$s == "High", ])
  expect_identical(valid$labels$title, "High")
  expect_equal(ggstatsplot::extract_stats(valid)$subtitle_data$p.value,
    stats::mcnemar.test(high, correct = FALSE)$p.value)
  expect_identical(small$labels$title, "Low")
  expect_null(small$labels$subtitle)
  expect_gt(nrow(small$data), 0L)
  expect_match(categorical_repair_notices(analysis), "Low.*fewer than 10 pairs")
})

test_that("split Bar Charts trim association margins and preserve the supplied null support", {
  data <- expand.grid(y = c("A", "B", "C"), g = c("Control", "Treated"), s = c("First", "Second"))
  data$n <- seq(12, by = 4, length.out = nrow(data))
  data <- data[!(data$s == "Second" & data$y == "C"), ]
  panel <- data[data$s == "Second", ]
  observed <- stats::xtabs(n ~ y + g, data = panel, drop.unused.levels = TRUE)

  settings <- list(list(ratio = ".5,.2,.3", p = c(.5, .2, .3)), list(ratio = "", p = rep(1 / 3, 3)))
  for (setting in settings) {
    analysis <- categorical_repair_analysis("jjbarstats", data, dep = "y", group = "g",
      grvar = "s", counts = "n", ratio = setting$ratio, resultssubtitle = TRUE, proportiontest = TRUE
    )
    plot <- categorical_repair_plot(analysis)
    second <- plot[[2L]]
    stats <- ggstatsplot::extract_stats(second)
    expect_identical(second$labels$title, "Second")
    expect_match(paste(deparse(second$labels$subtitle), collapse = " "), "Pearson", fixed = TRUE)
    expect_equal(stats$subtitle_data$p.value, stats::chisq.test(observed, correct = FALSE)$p.value)
    expected <- vapply(levels(panel$g), function(group) {
      full_support <- stats::xtabs(n ~ y, data = panel[panel$g == group, ])
      stats::chisq.test(full_support, p = setting$p)$p.value
    }, numeric(1L))
    actual <- stats::setNames(stats$one_sample_data$p.value, as.character(stats$one_sample_data$g))
    expect_equal(actual[names(expected)], expected)
    expect_false(grepl("Subgroup Low Expected Counts", categorical_repair_notices(analysis), fixed = TRUE))
  }
})

test_that("categorical Methods and notices follow the two inferential display controls", {
  data <- expand.grid(y = c("A", "B"), g = c("Control", "Treated"), s = c("First", "Second"))
  data$n <- rep(c(15, 24, 22, 18), 2)
  for (name in c("jjbarstats", "jjpiestats")) {
    report <- if (name == "jjbarstats") list(showexplanations = TRUE) else list(showReport = TRUE)
    arguments <- c(list(name, data, dep = "y", group = "g", grvar = "s", counts = "n"), report)
    descriptive <- do.call(categorical_repair_analysis, c(arguments,
      list(resultssubtitle = FALSE, proportiontest = FALSE)))
    text <- as.character(descriptive$results$report$content)
    expect_match(text, "descriptive", fixed = TRUE)
    expect_false(grepl("Pearson|test statistic|p-value", text))
    expect_false(grepl("omnibus tests|Multiplicity across subgroup panels",
      categorical_repair_notices(descriptive), ignore.case = TRUE))

    proportion_only <- do.call(categorical_repair_analysis, c(arguments,
      list(resultssubtitle = FALSE, proportiontest = TRUE)))
    text <- as.character(proportion_only$results$report$content)
    expect_match(text, "Within-group goodness-of-fit tests", fixed = TRUE)
    expect_false(grepl("test for association|test statistic, p-value", text))

    omnibus <- do.call(categorical_repair_analysis, c(arguments,
      list(resultssubtitle = TRUE, proportiontest = FALSE)))
    expect_match(as.character(omnibus$results$report$content), "Pearson", fixed = TRUE)
    expect_false(grepl("Within-group goodness-of-fit tests", as.character(omnibus$results$report$content), fixed = TRUE))
  }
})

test_that("sparse categorical data keep diagnostics while exact results follow the omnibus control", {
  data <- expand.grid(y = c("A", "B"), g = c("C", "T"), s = c("First", "Second"))
  data$n <- rep(c(1, 3, 4, 1), 2)
  for (name in c("jjbarstats", "jjpiestats")) {
    arguments <- list(name, data, dep = "y", group = "g", grvar = "s", counts = "n",
      showAssumptions = TRUE, proportiontest = FALSE)
    descriptive <- do.call(categorical_repair_analysis, c(arguments, list(resultssubtitle = FALSE)))
    notices <- categorical_repair_notices(descriptive)
    assumptions <- paste(as.character(descriptive$results$assumptions$content), collapse = "")
    expect_match(notices, "expected (cell )?counts (are below|below|<) 5")
    expect_match(assumptions, "expected (cell )?counts (are below|<) 5")
    expect_false(grepl("p =|exact p-values", paste(notices, assumptions), fixed = FALSE))

    omnibus <- do.call(categorical_repair_analysis, c(arguments, list(resultssubtitle = TRUE)))
    notices <- categorical_repair_notices(omnibus)
    if (name == "jjbarstats") {
      expect_match(notices, "reports Fisher's exact test", fixed = TRUE)
    } else {
      expected <- stats::fisher.test(stats::xtabs(n ~ y + g, data[data$s == "First", ]))$p.value
      expect_match(notices, sprintf("First: p = %.3f", expected), fixed = TRUE)
    }
  }

  extra <- expand.grid(y = "D", g = c("C", "T"), s = c("First", "Second"), n = 1)
  larger <- rbind(data, extra)
  arguments <- list("jjpiestats", larger, dep = "y", group = "g", grvar = "s", counts = "n",
    showAssumptions = TRUE, proportiontest = FALSE)
  descriptive <- do.call(categorical_repair_analysis, c(arguments, list(resultssubtitle = FALSE)))
  expect_match(categorical_repair_notices(descriptive), "contingency table", fixed = TRUE)
  expect_false(grepl("p =", categorical_repair_notices(descriptive), fixed = TRUE))
  omnibus <- do.call(categorical_repair_analysis, c(arguments, list(resultssubtitle = TRUE)))
  expected <- stats::fisher.test(stats::xtabs(n ~ y + g, larger))$p.value
  expect_match(categorical_repair_notices(omnibus), sprintf("on this table gives p = %.3f", expected), fixed = TRUE)
})
