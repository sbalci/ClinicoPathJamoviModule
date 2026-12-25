# The same tests run against the umbrella namespace and the distributed sibling.
dec25_groups <- function(name) {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[[1L]]
  } else {
    testthat::testing_package()
  }
  get(name, envir = asNamespace(package), inherits = FALSE)
}

dec25_plot <- function(image) {
  file <- tempfile(fileext = ".png")
  on.exit(unlink(file))
  image$saveAs(file)
  expect_gt(file.size(file), 0)
  ggplot2::last_plot()
}

dec25_brackets <- function(p) {
  any(vapply(p$layers, function(l) inherits(l$geom, "GeomSignif"), logical(1)))
}

dec25_visits <- function(d, type, brackets = FALSE, subtitle = TRUE) {
  do.call(dec25_groups("jjwithinstats"), list(
    data = d, dep1 = names(d)[1], dep2 = names(d)[2],
    dep3 = if (ncol(d) >= 3) names(d)[3], typestatistics = type,
    resultssubtitle = subtitle, pairedEffects = TRUE,
    pairwisecomparisons = brackets, pairwisedisplay = "everything",
    showExplanations = TRUE, addGGPubrPlot = TRUE, ggpubrAddStats = TRUE
  ))
}

test_that("Within Groups clears reports before a rejected update and restores them", {
  d <- data.frame(first = 1:33, second = (1:33) + sin(1:33), empty = NA_real_)
  opts <- dec25_groups("jjwithinstatsOptions")$new(
    dep1 = "first", dep2 = "second", showExplanations = TRUE, pairedEffects = TRUE,
    addGGPubrPlot = TRUE
  )
  a <- dec25_groups("jjwithinstatsClass")$new(options = opts, data = d)
  a$init()
  a$run()
  expect_match(a$results$summary$content, "All 33 subjects retained")
  expect_equal(nrow(a$results$pairedChanges$asDF), 1L)
  option <- opts$option("dep1")
  # jmvcore keeps only assigned variables when the original analysis is created.
  state <- a$.__enclos_env__$private
  state$.data$empty <- d$empty
  option$value <- "empty"
  expect_error(a$run(), "0 of 33")
  expect_equal(nrow(a$results$pairedChanges$asDF), 0L)
  for (name in c("summary", "interpretation", "todo")) {
    expect_false(grepl("subjects retained|Test Used|Ready for analysis", a$results[[name]]$content))
  }
  expect_false(isTRUE(a$results$plot$visible))
  expect_false(isTRUE(a$results$ggpubrPlot$visible))
  option$value <- "first"
  a$run()
  expect_match(a$results$summary$content, "All 33 subjects retained")
  expect_equal(nrow(a$results$pairedChanges$asDF), 1L)
  expect_true(a$results$plot$visible && a$results$ggpubrPlot$visible)
  option$value <- "second"
  expect_error(a$run(), "different variable")
  expect_false(grepl("subjects retained", a$results$summary$content))
  expect_equal(nrow(a$results$pairedChanges$asDF), 0L)
})

test_that("Within Groups withholds undefined inference from both plots", {
  d <- data.frame(first = 1:12, second = 2:13, third = 3:14)
  centered <- sweep(as.matrix(d), 1L, rowMeans(d))
  expect_equal(sum(sweep(centered, 2L, colMeans(centered))^2), 0)
  for (type in c("parametric", "robust")) {
    r <- dec25_visits(d, type)
    expect_equal(r$pairedChanges$asDF$estimate, c(1, 2, 1))
    expect_true(all(is.na(r$pairedChanges$asDF$p)))
    expect_null(dec25_plot(r$plot)$labels$subtitle)
    expect_match(dec25_plot(r$ggpubrPlot)$labels$subtitle, "unavailable")
    expect_match(r$summary$content, "unavailable")
  }
  for (subtitle in c(TRUE, FALSE)) {
    r <- dec25_visits(d[1:2], "robust", subtitle = subtitle)
    expect_match(dec25_plot(r$ggpubrPlot)$labels$subtitle, "unavailable")
  }
})

test_that("Within Groups retains valid omnibus tests while guarding pairwise brackets", {
  d <- data.frame(first = 1:12, second = 2:13, third = 3:14)
  for (subtitle in c(FALSE, TRUE)) {
    p <- dec25_plot(dec25_visits(d, "parametric", TRUE, subtitle)$plot)
    expect_null(p$labels$subtitle)
    expect_false(dec25_brackets(p))
  }
  d$third <- d$third + cos(1:12)
  # car::Anova may warn about singular sphericity tests for this fixture.
  fit <- suppressWarnings(dec25_visits(d, "parametric", TRUE))
  notes <- Filter(function(x) inherits(x, "Notice") && isTRUE(x$visible), fit$items)
  expect_match(paste(vapply(notes, function(x) x$content, character(1)), collapse = " "),
               "sphericity correction may be unavailable")
  partial <- dec25_plot(fit$plot)
  expect_match(paste(deparse(partial$labels$subtitle), collapse = " "), "Fisher")
  expect_false(dec25_brackets(partial))
  d$second <- d$second + sin(1:12)
  r <- dec25_visits(d, "parametric", TRUE)
  main <- dec25_plot(r$plot)
  expect_match(paste(deparse(main$labels$subtitle), collapse = " "), "Fisher")
  expect_true(dec25_brackets(main))
  expect_match(dec25_plot(r$ggpubrPlot)$labels$subtitle, "p < 0.001")
})

test_that("Identical visit ranks retain Friedman without undefined Durbin-Conover tests", {
  d <- data.frame(first = 1:12, second = 2:13, third = 3:14)
  oracle <- stats::friedman.test(as.matrix(d))
  r <- dec25_visits(d, "nonparametric", TRUE)
  expect_true(all(is.na(r$pairedChanges$asDF$p)))
  p <- dec25_plot(r$plot)
  expect_false(dec25_brackets(p))
  expect_equal(as.numeric(p$labels$subtitle[[2]][[3]]), unname(oracle$statistic))
  expect_equal(as.numeric(p$labels$subtitle[[3]][[3]]) / oracle$p.value, 1, tolerance = .001)
  expect_match(dec25_plot(r$ggpubrPlot)$labels$subtitle, "Friedman test: p < 0.001")
})

test_that("Friedman companion test uses visit order even for a visit named x", {
  d <- data.frame(
    x = c(1, 2, 4, 8, 9, 11, 13, 14, 16, 19, 20),
    Monday = c(2, 8, 3, 9, 6, 18, 16, 20, 22, 22, 30),
    Tuesday = c(8, 9, 7, 12, 13, 14, 17, 28, 24, 19, 31)
  )
  expected <- formatC(stats::friedman.test(as.matrix(d))$p.value, digits = 3, format = "fg")
  for (name in c("x", "X")) {
    names(d)[1] <- name
    p <- dec25_plot(dec25_visits(d, "nonparametric", TRUE)$ggpubrPlot)
    expect_match(p$labels$subtitle, paste0("Friedman test: p = ", expected), fixed = TRUE)
    expect_identical(levels(p$data$Measurement), names(d))
  }
})

dec25_between <- function(y, type, brackets, site = NULL, subtitle = TRUE) {
  d <- data.frame(g = factor(rep(1:3, each = 11)), y = y)
  if (!is.null(site)) d$site <- factor(site)
  do.call(dec25_groups("jjbetweenstats"), list(
    data = d, dep = "y", group = "g", grvar = if (!is.null(site)) "site",
    typestatistics = type, pairwisecomparisons = brackets, pairwisedisplay = "everything",
    resultssubtitle = subtitle, showexplanations = TRUE,
    addGGPubrPlot = TRUE, ggpubrAddStats = TRUE
  ))
}

test_that("Between Groups checks 20% Winsorized variation before robust inference", {
  g <- rep(1:3, each = 11)
  y <- g + rep(c(-1, rep(0, 9), 1), 3)
  expect_true(all(tapply(y, g, stats::var) > 0))
  expect_true(all(tapply(y, g, function(x) stats::var(sort(x)[3:9])) == 0))
  for (brackets in c(FALSE, TRUE)) {
    r <- dec25_between(y, "robust", brackets)
    expect_match(r$diagnostics$content, "Winsorized variance")
    expect_false(grepl("Welch|package default", r$diagnostics$content))
    expect_match(r$report$content, "Winsorized variance")
    expect_false(grepl("was conducted|Post-hoc|Insert test", r$report$content))
    expect_match(r$clinicalSummary$content, "No test statistic")
    expect_false(grepl("Post-hoc Analysis", r$summary$content))
    expect_null(dec25_plot(r$ggpubrPlot)$labels$caption)
    p <- dec25_plot(r$plot)
    expect_null(p$labels$subtitle)
    expect_false(dec25_brackets(p))
  }
  hidden <- dec25_between(y, "robust", TRUE, subtitle = FALSE)
  expect_false(grepl("switch on", hidden$clinicalSummary$content))
  expect_false(dec25_brackets(dec25_plot(hidden$plot)))
})

test_that("Between Groups preserves estimable robust results including split panels", {
  g <- rep(1:3, each = 11)
  varied <- g + rep(-5:5, 3) / 50
  tied <- g + rep(c(-1, rep(0, 9), 1), 3)
  r <- dec25_between(varied, "robust", TRUE)
  expect_match(r$report$content, "1554.28", fixed = TRUE)
  expect_true(dec25_brackets(dec25_plot(r$plot)))
  # With two groups Yuen's denominator is still positive if one variance is zero.
  pair <- data.frame(g = factor(g[1:22]), y = c(varied[1:11], tied[12:22]))
  between <- dec25_groups("jjbetweenstats")
  two <- between(data = pair, dep = "y", group = "g", typestatistics = "robust",
                 resultssubtitle = TRUE)
  expect_match(paste(deparse(dec25_plot(two$plot)$labels$subtitle), collapse = " "), "Yuen")
  split <- dec25_between(c(tied, varied), "robust", TRUE, rep(c("Tied", "Varied"), each = 33))
  p <- dec25_plot(split$plot2)
  titles <- vapply(seq_along(p), function(i) p[[i]]$labels$title, character(1))
  expect_null(p[[match("Tied", titles)]]$labels$subtitle)
  sub <- p[[match("Varied", titles)]]$labels$subtitle
  expect_match(paste(deparse(sub), collapse = " "), "1554.28", fixed = TRUE)
  companion <- ggplot2::ggplot_build(dec25_plot(split$ggpubrPlot2))$data
  expect_equal(as.integer(companion[[length(companion)]]$PANEL), 2L)
})

test_that("Kruskal-Wallis survives an unavailable bootstrap effect interval", {
  y <- rep(1:3, each = 11)
  oracle <- stats::kruskal.test(y, factor(y))
  r <- dec25_between(y, "nonparametric", TRUE)
  label <- paste(deparse(dec25_plot(r$plot)$labels$subtitle), collapse = " ")
  expect_match(label, "Kruskal-Wallis")
  expect_match(label, sprintf("%.2f", oracle$statistic), fixed = TRUE)
  expect_match(label, sprintf("%.2e", oracle$p.value), fixed = TRUE)
  expect_match(label, "interval unavailable")
  expect_match(r$report$content, sprintf("%.2e", oracle$p.value), fixed = TRUE)
  expect_match(r$report$content, "interval unavailable")
  expect_false(grepl("Insert test|95% confidence|NA to NA", r$report$content))
  expect_match(r$diagnostics$content, "chi-squared approximation")
  expect_false(grepl("Welch|package default", r$diagnostics$content))
})
