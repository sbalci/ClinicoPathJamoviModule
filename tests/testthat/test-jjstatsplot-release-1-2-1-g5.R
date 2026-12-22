# Regression tests for jjstatsplot 1.2.1 release review, group g5
# (jjscatterstats, jjcorrmat, lollipop). Installed-package safe: no source-tree reads.

ns_get <- function(nm) getFromNamespace(nm, "ClinicoPath")

run_analysis <- function(fn, data, ...) {
  opts <- ns_get(paste0(fn, "Options"))$new(...)
  a <- ns_get(paste0(fn, "Class"))$new(options = opts, data = data)
  a$init()
  a$run()
  a
}

render_last <- function(a, fn, item) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  a$.__enclos_env__$private[[fn]](image = a$results[[item]],
                                  ggtheme = ggplot2::theme_gray(), theme = NULL)
  ggplot2::last_plot()
}

# Exact Pearson r giving two-sided p = 0.0498 with n = 30.
near_cutoff_data <- function() {
  n <- 30
  t_val <- stats::qt(1 - 0.0498 / 2, n - 2)
  r <- t_val / sqrt(n - 2 + t_val^2)
  x <- as.numeric(scale(seq_len(n)))
  e <- stats::resid(stats::lm(cos(seq_len(n)) ~ x))
  e <- e / stats::sd(e)
  data.frame(x = x, y = r * x + sqrt(1 - r^2) * e,
             c = factor(rep(c("a", "b"), 15)))
}

test_that("jjscatterstats plot3 keeps the side of p = 0.05 that the main plot shows", {
  skip_if_not_installed("ggstatsplot")
  d <- near_cutoff_data()
  a <- run_analysis("jjscatterstats", d, dep = "x", group = "y", colorvar = "c")
  sub3 <- render_last(a, ".plot3", "plot3")$labels$subtitle
  expect_match(sub3, "p = 0.0498", fixed = TRUE)
})

test_that("jjscatterstats prints estimates and interval bounds without scientific notation", {
  d <- near_cutoff_data()
  a <- run_analysis("jjscatterstats", d, dep = "x", group = "y", showSummary = TRUE)
  txt <- a$results$summary$content
  expect_true(nzchar(txt))
  # lower bound is 0.0011: fixed notation that keeps its side of zero
  expect_match(txt, "95% CI [0.001, ", fixed = TRUE)
  expect_false(grepl("[0-9]e-0[0-9]", txt))
})

test_that("jjscatterstats Summary flags a robust test and bootstrap interval that disagree", {
  set.seed(1)
  x <- rnorm(40); y <- 0.5 * x + rnorm(40)
  d <- data.frame(x = x, y = y, g = factor(rep(c("B", "A"), each = 20), levels = c("B", "A")))
  a <- run_analysis("jjscatterstats", d, dep = "x", group = "y", grvar = "g",
                    typestatistics = "robust", showSummary = TRUE, k = 5)
  txt <- a$results$summary$content
  expect_true(nzchar(txt))
  expect_match(txt, "disagree for this robust correlation", fixed = TRUE)
})

test_that("jjcorrmat grades very large Bayes factors as extreme evidence", {
  skip_if_not_installed("BayesFactor")
  d <- mtcars[, c("mpg", "hp", "wt", "qsec")]
  a <- run_analysis("jjcorrmat", d, dep = c("mpg", "hp", "wt", "qsec"),
                    typestatistics = "bayes", showexplanations = TRUE)
  txt <- a$results$interpretation$content
  expect_true(nzchar(txt))
  expect_match(txt, "supported by extreme evidence", fixed = TRUE)
})

test_that("jjcorrmat does not advise switching variables after a null result", {
  d <- mtcars[, c("mpg", "hp", "wt")]
  a <- run_analysis("jjcorrmat", d, dep = c("mpg", "hp", "wt"),
                    siglevel = 0, showexplanations = TRUE)
  txt <- a$results$interpretation$content
  expect_true(nzchar(txt))
  expect_false(grepl("different variables", txt, fixed = TRUE))
  expect_match(txt, "does not show that the variables are unrelated", fixed = TRUE)
})

test_that("lollipop names single-value extremes without aggregation and does not claim a comparison", {
  d <- data.frame(y = c(1, 100, 60, 60, 5, 7, 30, 31),
                  g = factor(c("A", "A", "B", "B", "C", "C", "D", "D")))
  a <- run_analysis("lollipop", d, dep = "y", group = "g", highlight = NULL,
                    aggregation = "none", sortBy = "value_desc")
  tab <- a$results$summary$asDF
  expect_true("Group With the Highest Single Value" %in% tab$statistic)
  expect_true("Group With the Lowest Single Value" %in% tab$statistic)
  txt <- a$results$todo$content
  expect_match(txt, "This chart shows", fixed = TRUE)
  expect_false(grepl("This analysis compared", txt, fixed = TRUE))

  a2 <- run_analysis("lollipop", d, dep = "y", group = "g", highlight = NULL,
                     aggregation = "mean")
  expect_true("Highest Value Group" %in% a2$results$summary$asDF$statistic)
})
