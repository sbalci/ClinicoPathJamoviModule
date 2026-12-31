# Resolve the package under test in either the umbrella or the distributed module.
dec25_relation <- function(name) {
  path <- testthat::test_path("..", "..", "DESCRIPTION")
  pkg <- if (file.exists(path)) read.dcf(path, fields = "Package")[[1L]] else
    testthat::testing_package()
  get(name, envir = asNamespace(pkg), inherits = FALSE)
}

dec25_rel_plot <- function(image) {
  force(image)
  tmp <- tempfile(fileext = ".png")
  last <- ggplot2::last_plot()
  on.exit({
    unlink(tmp)
    ggplot2::set_last_plot(last)
  })
  ggplot2::set_last_plot(NULL)
  withr::with_envvar(c(TESTTHAT = "false"), image$saveAs(tmp))
  ggplot2::last_plot()
}

dec25_rel_notices <- function(a) {
  shown <- Filter(function(x) inherits(x, "Notice") && isTRUE(x$visible), a$items)
  paste(vapply(shown, function(x) x$content, ""), collapse = " ")
}

test_that("a rejected correlation matrix update leaves the old results in place", {
  d <- expand.grid(k = 0:10, j = 1:3)
  d$x <- d$j + .02 * (d$k - 5)
  d$y <- d$j + .13 * ((d$k^2) %% 5)
  d$sparse <- replace(rep(NA_real_, 33), 3, 1.23)
  opts <- dec25_relation("jjcorrmatOptions")
  opt <- opts$new(dep = c("x", "y"), showexplanations = TRUE)
  a <- dec25_relation("jjcorrmatClass")$new(options = opt, data = d)
  change <- function(x) {
    field <- a$options$option("dep")
    field$value <- c(x, "y")
    # Supply the changed dataset as the engine does after a column selection.
    a$.__enclos_env__$private$.data <- d
    a$init()
    a$run()
  }
  change("x")
  first <- a$results$table$asDF
  expect_match(a$results$summary$content, "33 observations")
  panels <- function(results) vapply(c("summary", "interpretation", "assumptions", "about"),
                                     function(key) results[[key]]$content, "")
  shown <- list(panels(a$results), dec25_rel_notices(a$results))
  expect_error(change("sparse"), "qualify")
  expect_equal(a$results$table$asDF, first)
  expect_identical(list(panels(a$results), dec25_rel_notices(a$results)), shown)
  fresh <- dec25_relation("jjcorrmatClass")$new(
    options = opts$new(dep = c("sparse", "y"), showexplanations = TRUE), data = d
  )
  expect_error(fresh$run(), "qualify")
  expect_true(all(is.na(fresh$results$table$asDF$r)))   # laid-out row, nothing in it
  expect_false(any(nzchar(gsub("<[^>]+>", "", panels(fresh$results)))))
  expect_false(grepl("Computed", dec25_rel_notices(fresh$results)))
  change("x")
  expect_equal(a$results$table$asDF, first)
  expect_match(a$results$summary$content, "33 observations")
})

test_that("losing all controls retains zero-order inference on complete rows only", {
  matrix_analysis <- dec25_relation("jjcorrmat")
  d <- data.frame(x = 1:6, y = c(1, 2, 3, 5, 4, -10), z = c(rep(1, 5), NA))
  pairs <- function(d, split = NULL) {
    do.call(matrix_analysis, list(
      data = d, dep = c("x", "y", "z"), typestatistics = "nonparametric",
      partial = TRUE, naHandling = "pairwise", grvar = split, showexplanations = TRUE
    ))
  }
  a <- pairs(d)
  # Two perfect orders and eight orders with a single adjacent swap.
  expect_equal(a$table$asDF$p[1], 10 / factorial(5))
  expect_equal(a$table$asDF$p_adj[1], 10 / factorial(5))
  expect_equal(a$table$asDF$n[1], 5)
  expect_match(a$interpretation$content, "not statistically significant")
  expect_match(dec25_rel_notices(a), "zero-order|Zero-order")
  s <- rbind(transform(d, g = "A"), data.frame(
    x = 1:5, y = c(4, 2, 3, 1, 5), z = c(1, 4, 3, 5, 2), g = "B"
  ))
  s$g <- factor(s$g)
  b <- pairs(s, "g")
  expect_equal(b$table$asDF$p[1], 10 / factorial(5))
  expect_equal(sum(grepl("Partial", b$table$asDF$method)), 3L)
  expect_equal(pairs(transform(d, y = -x))$table$asDF$p[1], 2 / factorial(5))
})

test_that("unavailable Bayes factors do not count as negative findings", {
  d <- withr::with_seed(2026, data.frame(x = 1:25, y = 2 * (1:25) + round(rnorm(25), 3)))
  a <- dec25_relation("jjcorrmat")(
    d, dep = c("x", "y"), typestatistics = "bayes", showexplanations = TRUE
  )
  expect_true(is.finite(a$table$asDF$r[1]))
  # A future BayesFactor release may converge for the same near-collinear pair.
  if (is.na(a$table$asDF$bf[1])) {
    expect_match(dec25_rel_notices(a), "Bayes factor.*unavailable")
    expect_match(a$interpretation$content, "Bayes factor.*unavailable")
    expect_false(grepl("No correlations reached|non-significant", a$interpretation$content))
    split <- rbind(transform(d, g = "A"), transform(d, g = "B", y = sin(x)))
    split$g <- factor(split$g)
    b <- dec25_relation("jjcorrmat")(
      split, dep = c("x", "y"), grvar = "g", typestatistics = "bayes", showexplanations = TRUE
    )
    expect_match(dec25_rel_notices(b), "unavailable.*subgroup 'A'")
    expect_match(b$interpretation$content, "Bayes factors are unavailable")
    expect_match(b$interpretation$content, "0 of 1 available Bayes factors")
  } else {
    expect_gt(a$table$asDF$bf[1], 3)
  }
})

test_that("split GAM curves use per-panel knots on complete observations", {
  d <- withr::with_seed(23, data.frame(
    x = rep(1:12, each = 5), y = 1:60 + rnorm(60), g = factor(rep(c("A", "B"), each = 30))
  ))
  fit <- function(data) dec25_relation("jjscatterstats")(
    data, dep = "x", group = "y", grvar = "g", smoothMethod = "gam",
    marginal = FALSE, bfmessage = FALSE
  )
  plots <- dec25_rel_plot(fit(d)$plot2)
  for (i in 1:2) {
    panel <- plots[[i]]
    layer <- ggplot2::ggplot_build(panel)$data[[2L]]
    expect_equal(nrow(layer), 80L)
    if (nrow(layer)) {
      ref <- ggplot2::ggplot(panel$data, ggplot2::aes(x = x, y = y)) +
        ggplot2::geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs", k = 5))
      expect_equal(layer$y, ggplot2::ggplot_build(ref)$data[[1]]$y)
    }
  }
  d$x[1:30] <- rep(1:3, each = 10)
  b <- fit(d)
  expect_match(dec25_rel_notices(b), "linear trend.*A")
  plots <- dec25_rel_plot(b$plot2)
  expect_identical(plots[[1]]$layers[[2]]$stat_params$method, "lm")
  expect_identical(plots[[2]]$layers[[2]]$stat_params$method, "gam")
})

test_that("robust subgroup summaries survive pooled collapse and name local collapse", {
  d <- data.frame(x = c(1:6, rep(0, 24)), y = c(1, 2, 3, 5, 4, 6, 1:24),
                  g = factor(rep(c("A", "B"), c(6, 24))))
  fit <- function(data) dec25_relation("jjscatterstats")(
    data, dep = "x", group = "y", grvar = "g", typestatistics = "robust",
    showSummary = TRUE, marginal = FALSE
  )
  a <- fit(d)
  rw <- cor(c(2, 2, 3, 4, 5, 5), c(2, 2, 3, 5, 4, 5))
  expect_match(a$summary$content, sprintf("r = %.2f", rw), fixed = TRUE)
  expect_match(a$summary$content, sprintf("p = %.3f", 2 * pt(-rw * sqrt(4 / (1 - rw^2)), 2)),
               fixed = TRUE)
  expect_match(a$summary$content, "Winsorization")
  d$x[7:30] <- rep(c(1, 2), c(22, 2))
  b <- fit(d)
  expect_match(b$summary$content, "B:.*Winsorization")
  expect_match(dec25_rel_notices(b), "Winsorization.*in B")
  expect_match(dec25_rel_plot(b$plot2)[[2]]$labels$subtitle, "Winsorization")
})

test_that("automatic Pearson and Bayesian boundary panels omit unavailable inference", {
  d <- data.frame(x = 1:6, y = 2 * (1:6))
  s <- rbind(transform(d, g = "A"), transform(d, y = c(1, 4, 2, 3, 6, 5), g = "B"))
  s$g <- factor(s$g)
  for (m in c("p", "bf")) for (split in c(FALSE, TRUE)) {
    a <- do.call(dec25_relation("statsplot2"), list(
      data = if (split) s else d, dep = "y", group = "x", distribution = m,
      grvar = if (split) "g" else NULL, showSummary = TRUE
    ))
    plots <- dec25_rel_plot(a$plot)
    panel <- if (split) plots[[1]] else plots
    expect_match(dec25_rel_notices(a), "[Pp]erfect|collinear")
    expect_match(a$summary$content, "[Pp]erfect|collinear")
    text <- paste(c(deparse(panel$labels$subtitle), deparse(panel$labels$caption)), collapse = "")
    expect_false(grepl("Inf|2.23e-308|posterior|BF|1[.]00", text))
    expect_null(ggstatsplot::extract_stats(panel)$subtitle_data)
    expect_null(ggstatsplot::extract_stats(panel)$caption_data)
    if (split) {
      other <- ggstatsplot::extract_stats(plots[[2]])$subtitle_data
      expect_equal(other$n.obs, 6)
      if (m == "p") expect_equal(other$p.value, cor.test(1:6, s$y[7:12])$p.value)
    }
  }
})

test_that("zero-cell Fisher explanations respect omission of the odds ratio", {
  d <- data.frame(y = factor(rep(c("A", "B"), c(8, 4))),
                  x = factor(rep(c("g1", "g2"), c(4, 8))))
  a <- dec25_relation("statsplot2")(d, dep = "y", group = "x",
                                    showSummary = TRUE, showExplanations = TRUE)
  p <- fisher.test(table(d$x, d$y))$p.value
  expect_match(a$summary$content, sprintf("p = %.3f", p), fixed = TRUE)
  expect_match(a$ExplanationMessage$content, "odds ratio.*omitted")
  expect_false(grepl("odds ratio are reported", a$ExplanationMessage$content))
  d2 <- d
  d2$y[c(4, 9)] <- d2$y[c(9, 4)]
  both <- rbind(transform(d, panel = "Zero"), transform(d2, panel = "Regular"))
  both$panel <- factor(both$panel)
  b <- dec25_relation("statsplot2")(both, dep = "y", group = "x", grvar = "panel",
                                    showSummary = TRUE, showExplanations = TRUE)
  expect_match(b$ExplanationMessage$content, "odds ratio is omitted in .*Zero")
  expect_match(b$summary$content, "odds ratio [(]conditional MLE[)]")
})

test_that("Pearson panel labels preserve both sides of the significance threshold", {
  samples <- list()
  for (prob in c(0.04992, 0.05008)) {
    x <- as.numeric(scale(1:30))
    z <- as.numeric(scale(resid(lm(sin(1:30) ~ x))))
    t <- qt(1 - prob/2, 28)
    r <- t / sqrt(28 + t^2)
    d <- data.frame(x = x, y = x * r + sqrt(1 - r^2) * z)
    samples[[length(samples) + 1L]] <- d
    expect_equal(cor.test(d$x, d$y)$p.value, prob)
    a <- dec25_relation("statsplot2")(d, dep = "y", group = "x", showSummary = TRUE)
    label <- sprintf("%.5f", prob)
    expect_match(paste(deparse(dec25_rel_plot(a$plot)$labels$subtitle), collapse = ""),
                 label, fixed = TRUE)
    b <- dec25_relation("jjscatterstats")(
      d, dep = "x", group = "y", bfmessage = FALSE, marginal = FALSE,
      addGGPubrPlot = TRUE, ggpubrAddCorr = TRUE
    )
    layers <- ggplot2::ggplot_build(dec25_rel_plot(b$ggpubrPlot))$data
    expect_match(unlist(lapply(layers, function(layer) layer$label)), label, fixed = TRUE)
  }
  d <- rbind(transform(samples[[1]], g = "A"), transform(samples[[2]], g = "B"))
  d$g <- factor(d$g)
  a <- dec25_relation("statsplot2")(d, dep = "y", group = "x", grvar = "g", showSummary = TRUE)
  panels <- dec25_rel_plot(a$plot)
  b <- dec25_relation("jjscatterstats")(
    d, dep = "x", group = "y", grvar = "g", bfmessage = FALSE, marginal = FALSE,
    addGGPubrPlot = TRUE, ggpubrAddCorr = TRUE
  )
  layers <- ggplot2::ggplot_build(dec25_rel_plot(b$ggpubrPlot2))$data
  labels <- unlist(lapply(layers, function(layer) layer$label))
  for (i in 1:2) {
    label <- c("0.04992", "0.05008")[i]
    expect_match(paste(deparse(panels[[i]]$labels$subtitle), collapse = ""), label, fixed = TRUE)
    expect_match(unname(labels[i]), label, fixed = TRUE)
  }
})
