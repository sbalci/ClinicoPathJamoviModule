# These regressions exercise the exported jamovi wrappers and actual rendered layers.
.cat_repair_plot <- function(item) {
  path <- tempfile(fileext = ".png")
  on.exit(unlink(path))
  ggplot2::set_last_plot(NULL)
  item$saveAs(path)
  expect_true(file.info(path)$size > 1024)
  ggplot2::last_plot()
}

.cat_repair_notices <- function(r) {
  shown <- Filter(function(x) inherits(x, "Notice") && isTRUE(x$visible), r$items)
  paste(vapply(shown, function(x) x$content, character(1L)), collapse = "\n")
}

.cat_repair_binary <- function() {
  d <- expand.grid(outcome = c("Negative", "Positive"), arm = c("A", "B"))
  d$n <- c(197L, 3L, 189L, 11L)
  d
}

test_that("a sparse one-way null is flagged without changing the Pearson test", {
  d <- .cat_repair_binary()[1:2, ]
  d$n <- c(99L, 1L)
  r <- jjpiestats(data = d, dep = "outcome", counts = "n", ratio = "999,1",
                  showAssumptions = TRUE, showInterpretation = TRUE,
                  resultssubtitle = TRUE, digits = 4L)
  # The null expects 0.1 events. Pearson and the exact binomial land on opposite sides.
  ref <- suppressWarnings(stats::chisq.test(d$n, p = c(.999, .001)))
  expect_lt(ref$p.value, .05)
  expect_gt(stats::binom.test(1, 100, p = .001)$p.value, .05)
  p <- .cat_repair_plot(r$plot1)
  expect_equal(ggstatsplot::extract_stats(p)$subtitle_data$p.value, ref$p.value)
  expect_match(.cat_repair_notices(r), "minimum expected count = 0.1", fixed = TRUE)
  expect_match(r$assumptions$content, "goodness-of-fit", fixed = TRUE)
  expect_false(grepl("No issue was detected", r$assumptions$content, fixed = TRUE))
  expect_false(grepl("group differences|significant associations", r$interpretation$content))
  expect_match(r$interpretation$content, "expected proportions", fixed = TRUE)
})

test_that("group expectation checks use each weighted denominator and the prespecified null", {
  d <- .cat_repair_binary()
  expect_equal(min(stats::chisq.test(matrix(d$n, 2))$expected), 7)
  ref <- suppressWarnings(stats::chisq.test(d$n[1:2], p = c(.995, .005)))
  expect_lt(ref$p.value, .05)
  expect_gt(stats::binom.test(3, 200, p = .005)$p.value, .05)
  for (f in list(jjbarstats, jjpiestats)) {
    run <- function(ratio, tests = TRUE, type = "parametric") {
      f(data = d, dep = "outcome", group = "arm", counts = "n", ratio = ratio,
        proportiontest = tests, resultssubtitle = FALSE,
        showAssumptions = TRUE, showInterpretation = TRUE, typestatistics = type)
    }
    sparse <- run("199,1")
    msg <- .cat_repair_notices(sparse)
    expect_match(msg, "minimum expected count = 1", fixed = TRUE)
    expect_match(msg, "arm = A", fixed = TRUE)
    expect_match(msg, "arm = B", fixed = TRUE)
    expect_match(sparse$assumptions$content, "unreliable", fixed = TRUE)
    expect_match(sparse$interpretation$content, "minimum expected count = 1", fixed = TRUE)
    expect_false(grepl("significant association", sparse$interpretation$content, ignore.case = TRUE))
    expect_false(grepl("minimum expected count", .cat_repair_notices(run("9,1"))))
    expect_false(grepl("minimum expected count", .cat_repair_notices(run("199,1", FALSE))))
    expect_false(grepl("minimum expected count", .cat_repair_notices(run("199,1", TRUE, "bayes"))))
  }
})

test_that("sparse split tests name the affected panel and group and respect panel omissions", {
  d <- expand.grid(outcome = c("No", "Yes"), arm = c("A", "B"), site = c("East", "West"))
  d$n <- c(95, 5, 90, 10, 19, 1, 90, 10)
  for (f in list(jjbarstats, jjpiestats)) {
    r <- f(data = d, dep = "outcome", group = "arm", counts = "n", grvar = "site",
           proportiontest = TRUE, resultssubtitle = FALSE, ratio = "19,1")
    lines <- strsplit(.cat_repair_notices(r), "\n", fixed = TRUE)[[1]]
    warning <- lines[grepl("minimum expected count", lines, fixed = TRUE)]
    expect_match(paste(warning, collapse = " "), "site = West.*arm = A")
    expect_false(any(grepl("site = East|arm = B", warning)))
  }
  d$n <- c(95, 5, 90, 10, 4, 0, 4, 0)
  one <- jjpiestats(data = d, dep = "outcome", counts = "n", grvar = "site",
                     resultssubtitle = TRUE)
  expect_match(.cat_repair_notices(one), "site = West.*minimum expected count = 4")
  grouped_panels <- jjpiestats(data = d, dep = "outcome", group = "arm", grvar = "site",
                               counts = "n", ratio = "19,1", proportiontest = TRUE,
                               resultssubtitle = FALSE)
  expect_match(.cat_repair_notices(grouped_panels), "Affected panels: West", fixed = TRUE)
  expect_false(grepl("minimum expected count", .cat_repair_notices(grouped_panels)))
})

test_that("split notices identify the population of the pooled result", {
  d <- .cat_repair_binary()
  d$site <- factor(c("East", "West", NA, "East"))
  bar <- jjbarstats(data = d, dep = "outcome", group = "arm", grvar = "site", counts = "n")
  pie <- jjpiestats(data = d, dep = "outcome", group = "arm", grvar = "site", counts = "n")
  expect_match(.cat_repair_notices(bar), "pooled bar chart uses 211", fixed = TRUE)
  expect_match(.cat_repair_notices(bar), "missing Subgroup Analysis value", fixed = TRUE)
  expect_match(.cat_repair_notices(pie), "pooled pie chart uses 400", fixed = TRUE)
  expect_match(.cat_repair_notices(pie), "split panels use 211", fixed = TRUE)
})

test_that("pie group labels preserve the reporting threshold along with chi-square and N", {
  d <- .cat_repair_binary()
  d$n <- c(40, 60, 45, 55)
  r <- jjpiestats(data = d, dep = "outcome", group = "arm", counts = "n",
                  proportiontest = TRUE, digits = 2L)
  p <- .cat_repair_plot(r$plot2)
  built <- ggplot2::ggplot_build(p)$data
  labels <- unlist(lapply(built, function(layer) as.character(layer$label)))
  a <- labels[grepl("italic(p)=='0.046'", labels, fixed = TRUE)]
  expect_length(a, 1L)
  expect_match(paste(a, collapse = ""), "chi['gof']^2~(1)==4.00", fixed = TRUE)
  expect_match(paste(a, collapse = ""), "italic(n)=='100'", fixed = TRUE)
})

test_that("arc reports name the leaders by degree and strength separately", {
  d <- data.frame(src = c("A", "A", "A", "A", "E"), dst = c("B", "C", "D", "E", "F"),
                  w = c(1, 1, 1, 1, 100))
  r <- jjarcdiagram(data = d, source = "src", target = "dst", weight = "w",
                    showStats = TRUE, showSummary = TRUE, showAssumptions = TRUE,
                    showGlossary = TRUE, weightMode = "strength")
  expect_match(r$assumptions$content, "Degree counts incident links", fixed = TRUE)
  expect_false(grepl("Optimal range|critical bottlenecks", paste(r$assumptions$content,
                                                                r$glossary$content)))
  stats <- r$networkStats$asDF
  degree <- stats[stats$measure == "Highest Degree", ]
  expect_equal(degree$count, 4)
  expect_identical(degree$details, "A (connections)")
  strength <- stats[stats$measure == "Highest Weighted Strength", ]
  expect_equal(strength$value, 101)
  expect_identical(strength$details, "E (weighted strength)")
  expect_match(r$reportSentence$content, "'A' is the most connected node", fixed = TRUE)
  expect_match(r$reportSentence$content, "'E'.*weighted strength of 101")
  expect_false(grepl("'E' is the most connected", r$reportSentence$content, fixed = TRUE))
})

test_that("lollipop labels and ranges preserve differences at the color threshold", {
  d <- data.frame(value = c(29.99, 30, 30.01), lab = c("A", "B", "C"))
  r <- lollipop(data = d, dep = "value", group = "lab", highlight = NULL,
                showValues = TRUE, conditionalColor = TRUE, colorThreshold = 30)
  tab <- r$summary$asDF
  expect_equal(tab$details[tab$statistic == "Value Range"], "29.99 to 30.01")
  p <- .cat_repair_plot(r$plot)
  labels <- ggplot2::ggplot_build(p)$data[[3L]]$label
  expect_equal(as.numeric(labels), d$value)
  expect_identical(as.character(p$data$color_category),
                   c("below_threshold", "below_threshold", "above_threshold"))
})

test_that("waffle notices retain small positive percentages in each panel", {
  d <- data.frame(g = c("Common", "Rare"), n = c(99999, 1))
  r <- jwaffle(data = d, groups = "g", counts = "n")
  expect_match(.cat_repair_notices(r), "Rare (0.001%)", fixed = TRUE)
  d <- rbind(transform(d, site = "East"), transform(d, site = "West"))
  r <- jwaffle(data = d, groups = "g", counts = "n", facet = "site")
  expect_match(.cat_repair_notices(r), "Rare (0.001% in East)", fixed = TRUE)
  expect_match(.cat_repair_notices(r), "Rare (0.001% in West)", fixed = TRUE)
})

test_that("Holm p-value notes preserve the side of the selected cutoff", {
  d <- expand.grid(arm = c("A", "B"), out = c("Y", "N"), site = c("First", "Second"))
  d$n <- c(50, 10, 10, 50, 31, 21, 21, 31)
  r <- jjsegmentedtotalbar(data = d, x_var = "arm", y_var = "n", fill_var = "out",
                           facet_var = "site", y_is_count = TRUE, show_statistical_tests = TRUE)
  # The larger panel p-value remains unchanged by Holm here.
  adjusted <- stats::pchisq(2 * 10^2 / 52, 1, lower.tail = FALSE)
  expect_lt(adjusted, 0.05)
  expect_match(r$statistical_tests$notes$panel_holm$note,
               paste0("Second: p = ", sprintf("%.4f", adjusted)), fixed = TRUE)
})
