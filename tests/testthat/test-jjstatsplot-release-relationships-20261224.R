# Critical release review of the relationship and distribution displays.
rel_notices <- function(result) {
  items <- Filter(function(x) inherits(x, "Notice") && isTRUE(x$visible), result$items)
  paste(vapply(items, function(x) x$content, character(1)), collapse = " ")
}

rel_scatter <- function(result) {
  image <- tempfile(fileext = ".png")
  on.exit(unlink(image))
  previous <- ggplot2::last_plot()
  on.exit(ggplot2::set_last_plot(previous), add = TRUE)
  ggplot2::set_last_plot(NULL)
  result$plot3$saveAs(image)
  p <- ggplot2::last_plot()
  gt <- ggplot2::ggplotGrob(p)
  panel <- gt$grobs[[which(gt$layout$name == "panel")]]
  n <- sum(vapply(panel$children, function(g) {
    if (inherits(g, "points")) length(g$x) else 0L
  }, integer(1)))
  list(n = n, subtitle = p$labels$subtitle, layer = ggplot2::ggplot_build(p)$data[[1L]])
}

rel_data <- function() {
  data.frame(
    x = 1:24, y = c(1:12, -(1:12)), g = factor(rep(c("A", "B"), each = 12)),
    shape = factor(c(rep(c("A", "B"), 6), rep(NA, 12))),
    size = c(1:12, rep(NA_real_, 12))
  )
}

test_that("scatter retains all complete pairs when a size or shape would hide a subgroup", {
  d <- rel_data()
  # The first 12 points alone have r = +1. All 24 have r = -0.766.
  for (field in c("size", "shape")) {
    opts <- list(data = d, dep = "x", group = "y", resultssubtitle = TRUE)
    opts[[paste0(field, "var")]] <- field
    res <- do.call(ClinicoPath::jjscatterstats, opts)
    points <- rel_scatter(res)
    expect_equal(points$n, 24L)
    expect_match(points$subtitle, "r = -0.77", fixed = TRUE)
    expect_match(points$subtitle, "n = 24", fixed = TRUE)
    expect_match(rel_notices(res), "12 complete pairs", fixed = TRUE)
    expect_match(rel_notices(res), "mapping skipped", fixed = TRUE)
  }
  d$size[13:24] <- Inf
  bad <- ClinicoPath::jjscatterstats(d, dep = "x", group = "y", sizevar = "size")
  expect_match(rel_notices(bad), "mapping skipped", fixed = TRUE)
  expect_equal(rel_scatter(bad)$n, 24L)
})

test_that("aesthetic checks use complete pairs and preserve a valid companion mapping", {
  d <- rel_data()
  d$size <- seq_len(nrow(d))
  d$x[1] <- NA_real_
  d$size[1] <- NA_real_
  res <- ClinicoPath::jjscatterstats(
    d, dep = "x", group = "y", sizevar = "size", shapevar = "shape"
  )
  p <- rel_scatter(res)
  expect_equal(p$n, 23L)
  expect_equal(length(unique(p$layer$size)), 23L)
  expect_false(grepl("Size mapping skipped", rel_notices(res), fixed = TRUE))
  expect_match(rel_notices(res), "Shape mapping skipped", fixed = TRUE)
})

test_that("curvature screens describe a selected sample fit and identify its direction", {
  u <- data.frame(y = seq(-3, 3, length.out = 60))
  u$x <- u$y^2
  res <- ClinicoPath::jjscatterstats(u, dep = "x", group = "y")
  txt <- rel_notices(res)
  expect_match(txt, "Possible curvature", fixed = TRUE)
  expect_match(txt, "predicting 'x' from 'y'", fixed = TRUE)
  expect_match(txt, "100%", fixed = TRUE)
  expect_false(grepl("real association", txt, fixed = TRUE))
  sp <- ClinicoPath::jjscatterstats(u, dep = "y", group = "x",
                                   typestatistics = "nonparametric")
  expect_match(rel_notices(sp), "ranks", fixed = TRUE)
  mat <- ClinicoPath::jjcorrmat(u, dep = c("x", "y"))
  expect_match(rel_notices(mat), "Possible curvature", fixed = TRUE)
  expect_false(grepl("understates the association", rel_notices(mat), fixed = TRUE))
})

test_that("line chart uses conditional permutations for tied perfect rank alignment", {
  # Enumerate every distinct Y permutation to obtain the two-sided reference tail.
  for (x in list(c(1, 1, 1, 2, 2), c(1, 1, 2, 2), c(1, 1, 2, 2, 3, 3))) {
    n <- length(x)
    perms <- function(z) {
      if (length(z) == 1L) return(matrix(z, 1L, 1L))
      do.call(rbind, lapply(unique(z), function(v) cbind(v, perms(z[-match(v, z)]))))
    }
    null <- apply(perms(x), 1, function(v) stats::cor(rank(x), rank(v)))
    p <- mean(abs(null) > 1 - 1e-12)
    for (sign in c(-1, 1)) {
      d <- data.frame(x = x, y = sign * x^2)
      res <- suppressWarnings(ClinicoPath::linechart(d, xvar = "x", yvar = "y", trendline = TRUE))
      tab <- res$correlation$asDF
      row <- tab[grepl("Spearman", tab$measure), ]
      expect_equal(row$value, sign, tolerance = 1e-12)
      expect_equal(row$pvalue, p, tolerance = 1e-12)
      expect_match(row$interpretation, "exact permutation", fixed = TRUE)
    }
  }
})

test_that("categorical ANOVA distinguishes empty residual df from zero variance", {
  extract <- function(d) {
    res <- ClinicoPath::linechart(d, xvar = "x", yvar = "y", trendline = TRUE)
    tab <- res$correlation$asDF
    tab[grepl("ANOVA", tab$measure), ]
  }
  d <- data.frame(x = factor(rep(1:3, each = 3)), y = rep(c(1, 3, 5), each = 3))
  row <- extract(d)
  expect_true(is.na(row$value) && is.na(row$pvalue))
  expect_match(row$interpretation, "zero within-category variation", fixed = TRUE)
  expect_match(row$measure, "df 2, 6", fixed = TRUE)
  no_df <- extract(d[c(1, 4, 7), ])
  expect_match(no_df$interpretation, "residual df = 0", fixed = TRUE)
  d$y[1] <- 2
  ss <- sum((d$y - ave(d$y, d$x))^2)
  f <- ((sum((d$y - mean(d$y))^2) - ss) / 2) / (ss / 6)
  expect_equal(extract(d)$value, f, tolerance = 1e-10)
})

test_that("hull copy and plot guide separate drawn and analyzed groups and rows", {
  d <- rel_data()
  for (option in c("color_var", "size_var")) {
    opts <- list(data = d, x_var = "x", y_var = "y", group_var = "g",
                 show_statistics = TRUE, show_summary = TRUE, show_interpretation = TRUE)
    opts[[option]] <- if (option == "color_var") "shape" else "size"
    res <- do.call(ClinicoPath::hullplot, opts)
    expect_equal(res$statistics$asDF$n, c(12, 12))
    for (html in c(res$summary$content, res$interpretation$content)) {
      expect_match(html, "12 data points from 1 group", fixed = TRUE)
      expect_match(html, "24 observations from 2 groups", fixed = TRUE)
      expect_false(grepl("visualized 2 groups", html, fixed = TRUE))
    }
  }
})

test_that("matrix counts partial and zero-order pairs separately across strata", {
  m <- mtcars[1:24, ]
  m$site <- factor(rep(c("A", "B"), each = 12))
  m$hp[1:12] <- 2
  res <- ClinicoPath::jjcorrmat(
    m, dep = c("mpg", "wt", "hp"), grvar = "site", partial = TRUE, showexplanations = TRUE
  )
  tab <- res$table$asDF
  expect_equal(sum(is.finite(tab$r) & grepl("Partial", tab$method)), 3L)
  expect_equal(sum(is.finite(tab$r) & !grepl("Partial", tab$method)), 1L)
  expect_match(rel_notices(res), "3 partial and 1 zero-order", fixed = TRUE)
  expect_match(res$summary$content, "3 partial and 1 zero-order", fixed = TRUE)
})

test_that("ridge comparisons retain stratum labels for both untestable cases", {
  d <- data.frame(
    x = c(0, 1, 2, 3, 4, rep(1, 4), rep(2, 4), 1, 5, 3, 6, 7, 9, 3, 4),
    g = factor(c("A", rep("B", 4), rep(c("A", "B", "A", "B"), each = 4))),
    site = factor(rep(c("east", "north", "south"), times = c(5, 8, 8)))
  )
  res <- ClinicoPath::jjridges(d, x_var = "x", y_var = "g", facet_var = "site", show_stats = TRUE)
  tab <- res$tests$asDF
  expect_equal(tab$comparison, paste0("A vs B (site=", levels(d$site), ")"))
  expect_true(all(is.na(tab$p_value[1:2])))
  expect_equal(tab$statistic[3], -1.131370849898476, tolerance = 1e-10)
})

# Reuse the same results tree to reproduce an option edit in a live analysis.
rel_set_input <- function(a, name, value) {
  field <- a$options$option(name)
  field$value <- value
  a$init()
  a$run()
  invisible(a$results)
}

test_that("scatter clears old HTML when an axis is emptied and regenerates on restore", {
  opts <- ClinicoPath:::jjscatterstatsOptions$new(
    dep = "x", group = "y", showSummary = TRUE, showExplanations = TRUE
  )
  a <- ClinicoPath:::jjscatterstatsClass$new(options = opts, data = rel_data())
  r <- rel_set_input(a, "dep", "x")
  expect_match(r$summary$content, "n = 24", fixed = TRUE)
  rel_set_input(a, "dep", NULL)
  expect_match(r$todo$content, "Scatter Plot", fixed = TRUE)
  expect_equal(r$summary$content, "<div></div>")
  expect_equal(r$explanations$content, "<div></div>")
  rel_set_input(a, "dep", "x")
  expect_match(r$summary$content, "n = 24", fixed = TRUE)
  expect_match(r$explanations$content, "Pearson", fixed = TRUE)
})

test_that("hull output clears cohort-specific results and restores the requested guides", {
  opts <- ClinicoPath:::hullplotOptions$new(
    x_var = "x", y_var = "y", group_var = "g", show_statistics = TRUE,
    show_summary = TRUE, show_interpretation = TRUE, show_assumptions = TRUE,
    outlier_detection = TRUE
  )
  a <- ClinicoPath:::hullplotClass$new(options = opts, data = rel_data())
  r <- rel_set_input(a, "x_var", "x")
  expect_match(r$summary$content, "24 observations", fixed = TRUE)
  rel_set_input(a, "x_var", NULL)
  expect_match(r$todo$content, "Welcome", fixed = TRUE)
  for (nm in c("summary", "interpretation", "assumptions"))
    expect_equal(r[[nm]]$content, "<div></div>")
  expect_equal(r$statistics$rowCount, 0L)
  expect_equal(r$outliers$rowCount, 0L)
  expect_null(r$plot$state)
  rel_set_input(a, "x_var", "x")
  expect_match(r$summary$content, "24 observations", fixed = TRUE)
  expect_match(r$interpretation$content, "24 data points", fixed = TRUE)
  expect_match(r$assumptions$content, "Data Requirements", fixed = TRUE)
  expect_equal(r$statistics$rowCount, 2L)
  expect_true(r$plot$state$ready)
})
