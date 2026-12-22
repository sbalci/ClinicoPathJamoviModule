# Regression tests for the jjstatsplot 1.2.1 release review (group g7: jjridges, linechart).
# Portable under both pkgload::load_all() and installed R CMD check (no source-tree reads).

notice_text <- function(res) {
  out <- character()
  for (it in res$items) if (inherits(it, "Notice") && isTRUE(it$visible)) out <- c(out, it$content)
  paste(out, collapse = " || ")
}
ns_get <- function(nm) getFromNamespace(nm, "ClinicoPath")
# Run an analysis through its class so its private methods can be reached.
run_analysis <- function(fn, data, ...) {
  a <- ns_get(paste0(fn, "Class"))$new(options = ns_get(paste0(fn, "Options"))$new(...), data = data)
  a$init()
  a$run()
  a
}
analysis_private <- function(a) a$.__enclos_env__$private

test_that("linechart joins a character X in natural order and states the join order", {
  set.seed(11)
  d <- data.frame(x = rep(c("Week 1", "Week 2", "Week 10"), each = 4),
                  y = rnorm(12), stringsAsFactors = FALSE)
  a <- run_analysis("linechart", d, xvar = "x", yvar = "y")
  expect_match(notice_text(a$results), "Week 1 \u2192 Week 2 \u2192 Week 10", fixed = TRUE)
  cleaned <- analysis_private(a)$.cleanData()
  expect_identical(levels(cleaned$x), c("Week 1", "Week 2", "Week 10"))

  # A factor keeps the level order its owner set.
  d$x <- factor(d$x, levels = c("Week 10", "Week 1", "Week 2"))
  res2 <- ClinicoPath::linechart(data = d, xvar = "x", yvar = "y")
  expect_match(notice_text(res2), "Week 10 \u2192 Week 1 \u2192 Week 2", fixed = TRUE)
})

test_that("linechart describes a linear band when LOESS falls back (< 4 distinct X)", {
  set.seed(12)
  d <- data.frame(t = rep(1:3, each = 5)); d$y <- d$t + rnorm(15)
  res <- ClinicoPath::linechart(data = d, xvar = "t", yvar = "y", smooth = TRUE, confidence = TRUE)
  txt <- notice_text(res)
  expect_false(grepl("LOESS fit, not the uncertainty", txt, fixed = TRUE))
  expect_match(txt, "straight-line (linear regression) fit", fixed = TRUE)
})

test_that("linechart gives no grouped-data caution for a single-level Group By", {
  set.seed(13)
  d <- data.frame(t = 1:10, y = rnorm(10), g = factor(rep("A", 10)))
  res <- ClinicoPath::linechart(data = d, xvar = "t", yvar = "y", groupby = "g", trendline = TRUE)
  interp <- paste(res$correlation$asDF$interpretation, collapse = " ")
  expect_false(grepl("Simpson", interp, fixed = TRUE))
})

test_that("linechart wording: X-axis categories, distinct X values, numeric Y minimum/maximum", {
  set.seed(14)
  d <- data.frame(v = factor(rep(c("A", "B", "C"), each = 5)), y = rnorm(15) - 10)
  res <- ClinicoPath::linechart(data = d, xvar = "v", yvar = "y", trendline = TRUE)
  expect_match(res$correlation$asDF$interpretation[1], "X-axis categories", fixed = TRUE)
  expect_match(res$naturalSummary$content, "distinct X values", fixed = TRUE)
  # A negative range used to read "-5 - -1"; it is now two numeric rows in the typed Value column.
  sm <- res$summary$asDF
  expect_equal(sm$value[sm$statistic == "Y Minimum"], min(d$y), tolerance = 1e-10)
  expect_equal(sm$value[sm$statistic == "Y Maximum"], max(d$y), tolerance = 1e-10)
})

test_that("jjridges histogram bin width adapts to the scale of X and guards bin counts", {
  set.seed(15)
  d <- data.frame(g = factor(rep(c("A", "B"), each = 60)), x = c(rnorm(60, 0.05, 0.01), rnorm(60, 0.06, 0.01)))
  res <- ClinicoPath::jjridges(data = d, x_var = "x", y_var = "g", plot_type = "histogram_ridges")
  expect_match(notice_text(res), "Freedman-Diaconis", fixed = TRUE)
  a <- run_analysis("jjridges", d, x_var = "x", y_var = "g", plot_type = "histogram_ridges")
  bw <- analysis_private(a)$.histogramBinwidth(d$x)
  expect_equal(bw, 2 * stats::IQR(d$x) / nrow(d)^(1 / 3))
  n_bins <- diff(range(d$x)) / bw
  expect_true(n_bins >= 5 && n_bins <= 500)

  d$big <- d$x * 1e7
  res2 <- ClinicoPath::jjridges(data = d, x_var = "big", y_var = "g",
                                plot_type = "histogram_ridges", binwidth = 1)
  expect_match(notice_text(res2), "widened", fixed = TRUE)
  a2 <- run_analysis("jjridges", d, x_var = "big", y_var = "g",
                     plot_type = "histogram_ridges", binwidth = 1)
  expect_equal(analysis_private(a2)$.histogramBinwidth(d$big), diff(range(d$big)) / 500)
})

test_that("jjridges mean/median overlays are coloured per fill level and sit on dodged violins", {
  set.seed(16)
  d <- data.frame(g = factor(rep(c("S", "L"), each = 80)), sex = factor(rep(c("F", "M"), 80)))
  d$x <- rnorm(160, 50, 5)
  a <- run_analysis("jjridges", d, x_var = "x", y_var = "g", fill_var = "sex",
                    plot_type = "violin_ridges", add_mean = TRUE)
  priv <- analysis_private(a)
  priv$.suppressNotices <- TRUE
  p <- priv$.createPlot(priv$.prepareData(emit_notices = FALSE))
  b <- ggplot2::ggplot_build(p)
  seg_layer <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomSegment"), logical(1)))
  seg <- b$data[[seg_layer]]
  expect_equal(length(unique(seg$colour)), 2L)          # one colour per fill level
  violin_centres <- sort(unique(b$data[[1]]$y))
  seg_mid <- sort((seg$y + seg$yend) / 2)
  expect_equal(seg_mid, violin_centres, tolerance = 1e-8) # each segment on its own violin
})

test_that("jjridges labels BF10, Welch eta squared, dedupes fill==facet labels, and explains ridge height", {
  skip_if_not_installed("BayesFactor")
  set.seed(17)
  d <- data.frame(g = factor(rep(c("A", "B"), each = 20)), s = factor(rep(c("F", "M"), 20)))
  d$x <- rnorm(40)
  res <- ClinicoPath::jjridges(data = d, x_var = "x", y_var = "g", fill_var = "s", facet_var = "s",
                               show_stats = TRUE, test_type = "bayes", effsize_type = "eta",
                               showAboutPanel = TRUE)
  expect_true(all(grepl("BF10", res$tests$asDF$method, fixed = TRUE)))
  expect_identical(res$tests$getColumn("effect_size")$title, "Eta squared (Welch)")
  expect_false(any(grepl("[F] (F)", res$statistics$asDF$group, fixed = TRUE)))
  expect_false(grepl("taller = more observations", res$aboutPanel$content, fixed = TRUE))
  expect_match(res$aboutPanel$content, "same area", fixed = TRUE)
})
