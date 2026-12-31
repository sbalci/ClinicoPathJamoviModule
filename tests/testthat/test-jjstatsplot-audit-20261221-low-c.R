# Regression tests for the LOW findings of the module audit of 2026-12-21 in jjbetweenstats,
# jjdotplotstats, jjwithinstats, raincloud and linechart (docs/audit/MODULE_AUDIT_REPORT_20261221-2358.md).
# Each test fails on the code before the fix.

pkg <- "ClinicoPath"
ns_get <- function(nm) getFromNamespace(nm, pkg)
run_analysis <- function(fn, data, ...) {
  a <- ns_get(paste0(fn, "Class"))$new(options = ns_get(paste0(fn, "Options"))$new(...), data = data)
  a$init()
  a$run()
  a
}
visible_notices <- function(a) Filter(function(i) inherits(i, "Notice") && isTRUE(i$visible), a$results$items)
notice_text <- function(a) paste(vapply(visible_notices(a), function(i) i$content, character(1)), collapse = "\n")
strip_html <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", x))
rendered_plot <- function(image) {
  tf <- tempfile(fileext = ".png")
  on.exit(unlink(tf))
  image$saveAs(tf)
  ggplot2::last_plot()
}
yaml_path <- function(file) testthat::test_path("..", "..", "jamovi", file)
option_titles <- function(file, name) {
  skip_if_not(file.exists(yaml_path(file)), "jamovi/ sources are not in the installed-check layout")
  opts <- yaml::read_yaml(yaml_path(file))$options
  opt <- Filter(function(o) identical(o$name, name), opts)[[1]]
  list(title = opt$title, choices = vapply(opt$options, function(o) o$title, character(1)))
}

test_that("jjbetweenstats Welch companion label keeps p = 0.0496 on its side of 0.05", {
  d <- data.frame(y = c(1, 2, 3, 4, 5, 6), g = factor(rep(c("A", "B", "C"), 2)))
  a <- ns_get("jjbetweenstatsClass")$new(
    options = ns_get("jjbetweenstatsOptions")$new(dep = "y", group = "g", typestatistics = "parametric", varequal = FALSE),
    data = d)
  sl <- a$.__enclos_env__$private$.ggpubrStatLayer(3L)
  p_label <- sl$layer$stat_params$p_label
  expect_true(is.function(p_label))               # was format.pval(p, digits = 2) inside the ggproto
  expect_equal(p_label(0.0496), "Welch ANOVA, p = 0.0496")  # was "Welch ANOVA, p = 0.05"
  expect_equal(p_label(0.0004), "Welch ANOVA, p < 0.001")
  expect_equal(p_label(0.2345), "Welch ANOVA, p = 0.234")
})

test_that("jjbetweenstats pairwise caption still names the unadjusted t-test after translation", {
  set.seed(8)
  d <- data.frame(y = c(rnorm(12, 10), rnorm(12, 12, 3), rnorm(12, 15, 2)), g = factor(rep(c("A", "B", "C"), each = 12)))
  a <- run_analysis("jjbetweenstats", d, dep = "y", group = "g", typestatistics = "parametric",
                    pairwisecomparisons = TRUE, varequal = FALSE, padjustmethod = "none")
  p <- rendered_plot(a$results$plot)
  sec <- Filter(function(sc) !is.null(sc$secondary.axis) && !inherits(sc$secondary.axis, "waiver"), p$scales$scales)
  skip_if(length(sec) == 0L, "ggstatsplot drew no pairwise caption")
  cap <- paste(deparse(sec[[1]]$secondary.axis$name), collapse = " ")
  expect_match(cap, "Pairwise test:", fixed = TRUE)
  expect_match(cap, "Welch's t", fixed = TRUE)
  expect_match(cap, "p-value adjustment:", fixed = TRUE)
})

test_that("jjbetweenstats names the first-group AKP when the pooled AKP cannot be computed", {
  # B winsorizes to a constant and about 1 bootstrap draw in 10 also winsorizes A to a constant,
  # so the pooled variance is 0 there and the pooled-SD interval is -Inf; A's own winsorized SD
  # is not 0, so statsExpressions' first-group-SD AKP is finite and is what the plot shows.
  d <- data.frame(g = factor(rep(c("A", "B"), each = 7)), y = c(1, 1, 1, 1, 2, 3, 4, 5, 5, 5, 5, 5, 5, 6))
  a <- run_analysis("jjbetweenstats", d, dep = "y", group = "g", typestatistics = "robust", resultssubtitle = TRUE)
  priv <- a$.__enclos_env__$private
  st <- priv$.computeStatsResult(d, "g", "y", priv$.prepareOptions())
  skip_if_not(isTRUE(st$ok), "statsExpressions gave no robust result for these data")
  expect_true("akp.fallback" %in% names(st$res))
  diag <- paste(notice_text(a), strip_html(a$results$clinicalSummary$content))
  expect_match(notice_text(a), "could not be computed for y", fixed = TRUE)
  expect_false(grepl("robust effect size is the Algina-Keselman-Penfield d with the pooled", diag, fixed = TRUE))
})

test_that("jjdotplotstats names the first-group AKP when the pooled AKP cannot be computed", {
  # Same data as the jjbetweenstats case above: the pooled-SD bootstrap limit is -Inf.
  d <- data.frame(g = factor(rep(c("A", "B"), each = 7)), y = c(1, 1, 1, 1, 2, 3, 4, 5, 5, 5, 5, 5, 5, 6))
  a <- run_analysis("jjdotplotstats", d, dep = "y", group = "g", typestatistics = "robust",
                    resultssubtitle = TRUE, showexplanation = TRUE)
  expl <- strip_html(a$results$explanation$content)
  expect_match(expl, "first-group winsorized SD", fixed = TRUE)
  expect_match(expl, "could not be computed", fixed = TRUE)
  expect_false(grepl("(pooled winsorized SD)", expl, fixed = TRUE))
})

test_that("jjdotplotstats escapes group levels once in the effect-size label", {
  set.seed(2)
  d <- data.frame(y = c(rnorm(15, 10), rnorm(15, 12)), g = factor(rep(c("A&B", "C"), each = 15)))
  a <- run_analysis("jjdotplotstats", d, dep = "y", group = "g", showexplanation = TRUE)
  html <- a$results$explanation$content
  expect_match(html, "A&amp;B minus C", fixed = TRUE)
  expect_false(grepl("&amp;amp;", html, fixed = TRUE))   # was "(A&amp;amp;B minus C)" in the HTML
})

test_that("jjdotplotstats option titles say what the choices do", {
  adj <- option_titles("jjdotplotstats.a.yaml", "padjustmethod")
  expect_match(adj$choices[1], "Games-Howell", fixed = TRUE)   # was "Holm (recommended)"
  cen <- option_titles("jjdotplotstats.a.yaml", "centralityparameter")
  expect_equal(length(unique(cen$choices)), 3L)                 # mean and median shared one title
})

test_that("jjwithinstats clinical presets give one INFO entry each", {
  d <- data.frame(T1 = c(5, 6, 7, 8, 9, 10, 11, 12, 30, 6), T2 = c(6, 7, 9, 8, 11, 12, 12, 15, 31, 8))
  a <- run_analysis("jjwithinstats", d, dep1 = "T1", dep2 = "T2", clinicalpreset = "laboratory",
                    typestatistics = "parametric")
  txt <- notice_text(a)
  expect_equal(lengths(regmatches(txt, gregexpr("Laboratory", txt, fixed = TRUE))), 1L)  # was 3 banners
  pres <- Filter(function(i) grepl("Laboratory values", i$content, fixed = TRUE), visible_notices(a))
  expect_length(pres, 1L)
  expect_equal(as.integer(pres[[1]]$.__enclos_env__$private$.type), as.integer(jmvcore::NoticeType$INFO))
})

test_that("jjwithinstats two-measurement ggpubr comparison shows the p-value, not stars", {
  d <- data.frame(Pre = rep(20, 7), Post = 20 + c(1.5, -2.5, 3.5, 4.5, 5.5, 6.5, 7.5))
  a <- run_analysis("jjwithinstats", d, dep1 = "Pre", dep2 = "Post", typestatistics = "nonparametric",
                    addGGPubrPlot = TRUE, ggpubrPlotType = "boxplot", ggpubrAddStats = TRUE)
  p <- rendered_plot(a$results$ggpubrPlot)
  b <- ggplot2::ggplot_build(p)
  lbl <- unlist(lapply(b$data, function(x) x$label))
  expect_equal(lbl, "p = 0.0519")   # was "ns"; stats::wilcox.test(exact = FALSE, correct = TRUE)
})

test_that("linechart unequal-interval notice: none for numeric X, INFO for numeric-looking categories", {
  d <- data.frame(x = rep(c(0, 1, 3, 6, 12), 4), y = c(5, 6, 8, 9, 12, 4, 6, 7, 10, 11, 5, 7, 7, 9, 13, 6, 6, 8, 10, 12))
  num <- run_analysis("linechart", d, xvar = "x", yvar = "y")
  expect_false("unequalIntervals" %in% vapply(visible_notices(num), function(i) i$name, character(1)))
  d$x <- factor(d$x, levels = c(0, 1, 3, 6, 12))
  cat_x <- run_analysis("linechart", d, xvar = "x", yvar = "y")
  n <- Filter(function(i) identical(i$name, "unequalIntervals"), visible_notices(cat_x))
  expect_length(n, 1L)
  expect_equal(as.integer(n[[1]]$.__enclos_env__$private$.type), as.integer(jmvcore::NoticeType$INFO))
})

test_that("raincloud option titles name the dependent-variable axis and the pairwise table", {
  expect_equal(option_titles("raincloud.a.yaml", "log_transform")$title, "Log scale for the dependent variable")
  adj <- option_titles("raincloud.a.yaml", "adjust_method")
  expect_match(adj$title, "Pairwise comparisons", fixed = TRUE)
  expect_match(adj$choices[1], "no pairwise comparisons", fixed = TRUE)
})

test_that("raincloud dodges clouds, boxes and dots together when colour differs from group", {
  set.seed(5)
  d <- data.frame(y = rnorm(80, 10, 2), g = factor(rep(c("A", "B"), each = 40)), k = factor(rep(c("x", "y"), 40)))
  a <- ns_get("raincloud")(data = d, dep_var = "y", group_var = "g", color_var = "k")
  p <- rendered_plot(a$plot)
  xs <- lapply(seq_along(p$layers), function(i) {
    ld <- ggplot2::layer_data(p, i)
    sort(unique(round(tapply(ld$x, ld$group, function(v) mean(range(v))), 6)))
  })
  expect_gte(length(xs), 3L)
  for (i in seq_along(xs)[-1]) expect_equal(xs[[i]], xs[[1]])  # halfeye and dots sat at the group centre
  expect_equal(length(xs[[1]]), 4L)
})

test_that("raincloud welcome text makes no outlier claim the box plot does not keep", {
  d <- data.frame(y = rnorm(10), g = factor(rep(c("A", "B"), 5)))
  a <- ns_get("raincloudClass")$new(options = ns_get("raincloudOptions")$new(), data = d)
  a$.__enclos_env__$private$.run()   # no variables selected: .run() writes the welcome text
  txt <- a$results$todo$content
  expect_false(grepl("Median, quartiles, and outliers", txt, fixed = TRUE))
  expect_match(txt, "Pairwise comparisons (p-value adjustment)", fixed = TRUE)
})
