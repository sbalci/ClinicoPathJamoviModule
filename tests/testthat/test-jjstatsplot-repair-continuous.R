# Exercise the installed sibling or umbrella implementation, including the saved plot.
repair_continuous <- function(name) {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[[1L]]
  } else {
    testthat::testing_package()
  }
  get(name, envir = asNamespace(package), inherits = FALSE)
}

repair_continuous_render <- function(image) {
  file <- tempfile(fileext = ".png")
  on.exit(unlink(file))
  image$saveAs(file)
  expect_gt(file.size(file), 0)
  ggplot2::last_plot()
}

repair_continuous_data <- function() {
  fixed <- rep(1:3, each = 11)
  data.frame(g = factor(fixed), fixed = fixed, varied = fixed + rep(-5:5, 3) / 50)
}

test_that("Raincloud ordinary ANOVA needs positive pooled within-group variation", {
  rain <- repair_continuous("raincloud")
  d <- repair_continuous_data()
  fit <- function(x) {
    rain(data = data.frame(g = d$g, s = x), dep_var = "s", group_var = "g",
         comparison_test = TRUE, comparison_method = "anova", adjust_method = "holm",
         show_statistics = TRUE)
  }
  r <- fit(d$fixed)
  expect_equal(r$statistics$asDF$mean, as.numeric(1:3))
  expect_match(r$comparison$asDF$method, "Not testable")
  expect_false(any(is.finite(r$comparison$asDF$statistic)))
  expect_false(any(is.finite(r$comparison$asDF$p)))
  expect_true(r$pairwise$visible)
  expect_equal(nrow(r$pairwise$asDF), 3L)
  expect_true(all(is.na(r$pairwise$asDF$p)))
  expect_match(r$pairwise$notes$status$note, "Every group is constant", fixed = TRUE)
  expect_false(grepl("significant|ANOVA|p =", r$comparisonReport$content))

  for (x in list(d$varied, ifelse(d$g == "1", d$fixed, d$varied))) {
    # Independent ratio of mean squares, including a single constant group.
    means <- stats::ave(x, d$g)
    expected <- (sum((means - mean(x))^2) / 2) / (sum((x - means)^2) / 30)
    r <- fit(x)
    expect_equal(r$comparison$asDF$statistic, expected)
    expect_equal(r$comparison$asDF$p, stats::pf(expected, 2, 30, lower.tail = FALSE))
    expect_equal(nrow(r$pairwise$asDF), 3L)
  }
})

test_that("Between Groups renders descriptive panels when groups are constant", {
  d <- repair_continuous_data()
  make <- repair_continuous("jjbetweenstatsOptions")
  analysis <- repair_continuous("jjbetweenstatsClass")
  has_brackets <- function(p) {
    any(vapply(p$layers, function(l) inherits(l$geom, "GeomSignif"), logical(1)))
  }
  for (equal in c(TRUE, FALSE)) {
    opts <- make$new(dep = "varied", group = "g", varequal = equal,
                     pairwisecomparisons = TRUE, pairwisedisplay = "everything",
                     resultssubtitle = TRUE, showexplanations = TRUE)
    a <- analysis$new(options = opts, data = d)
    a$init()
    a$run()
    valid <- repair_continuous_render(a$results$plot)
    label <- if (equal) "Fisher" else "Welch"
    expect_match(paste(deparse(valid$labels$subtitle), collapse = " "), label)
    expect_true(has_brackets(valid))

    # Mimic replacing the selected column while reusing the same results.
    state <- a$.__enclos_env__$private
    state$.data$varied <- d$fixed
    brackets <- opts$option("pairwisecomparisons")
    for (enabled in c(FALSE, TRUE)) {
      brackets$value <- enabled
      a$run()
      expect_match(a$results$report$content, "could not be estimated")
      expect_false(grepl("was conducted|Post-hoc|Insert test", a$results$report$content))
      expect_false(grepl("Post-hoc Analysis", a$results$summary$content))
      p <- repair_continuous_render(a$results$plot)
      expect_null(p$labels$subtitle)
      expect_false(has_brackets(p))
      expect_equal(nrow(p$data), nrow(d))
    }
    state$.data$varied <- d$varied
    a$run()
    restored <- repair_continuous_render(a$results$plot)
    expect_identical(restored$labels$subtitle, valid$labels$subtitle)
    expect_true(has_brackets(restored))
    expect_match(a$results$report$content, "was conducted")
  }
})

test_that("Split By and companion panels retain valid Fisher tests only", {
  between <- repair_continuous("jjbetweenstats")
  d <- repair_continuous_data()
  strata <- rbind(data.frame(g = d$g, y = d$fixed, site = "Fixed"),
                  data.frame(g = d$g, y = d$varied, site = "Varying"))
  strata$site <- factor(strata$site)
  r <- between(data = strata, dep = "y", group = "g", grvar = "site",
               varequal = TRUE, pairwisecomparisons = TRUE, pairwisedisplay = "everything",
               resultssubtitle = TRUE, addGGPubrPlot = TRUE, ggpubrAddStats = TRUE)
  p <- repair_continuous_render(r$plot2)
  titles <- vapply(seq_along(p), function(i) p[[i]]$labels$title, character(1))
  expect_setequal(titles, levels(strata$site))
  expect_null(p[[match("Fixed", titles)]]$labels$subtitle)
  valid <- p[[match("Varying", titles)]]$labels$subtitle
  expect_match(paste(deparse(valid), collapse = " "), "Fisher")
  companion <- repair_continuous_render(r$ggpubrPlot2)
  layers <- ggplot2::ggplot_build(companion)$data
  expect_equal(as.integer(layers[[length(layers)]]$PANEL), 2L)
})

test_that("Friedman inference uses visit order and preserves original visit names", {
  within_plot <- repair_continuous("jjwithinstats")
  d <- data.frame(
    x = c(1, 2, 4, 8, 9, 11, 13, 14, 16, 19, 20),
    Monday = c(2, 8, 3, 9, 6, 18, 16, 20, 22, 22, 30),
    Tuesday = c(8, 9, 7, 12, 13, 14, 17, 28, 24, 19, 31)
  )
  expected <- stats::friedman.test(as.matrix(d))
  fit <- function(first) {
    names(d)[1L] <- first
    r <- do.call(within_plot, list(
      data = d, dep1 = first, dep2 = "Monday", dep3 = "Tuesday",
      typestatistics = "nonparametric", resultssubtitle = TRUE, conflevel = .975,
      k = 4, pairwisecomparisons = TRUE, pairedEffects = TRUE,
      padjustmethod = "bonferroni", showExplanations = TRUE
    ))
    p <- repair_continuous_render(r$plot)
    expect_identical(levels(p$data$measurement), names(d))
    expect_match(r$pairedChanges$asDF$contrast[1L], paste0(first, "$"))
    expect_false(grepl("package default", r$todo$content))
    sub <- paste(deparse(p$labels$subtitle), collapse = " ")
    expect_match(sub, "Friedman")
    expect_match(sub, sprintf("%.4f", expected$statistic), fixed = TRUE)
    expect_match(sub, sprintf("%.4f", expected$p.value), fixed = TRUE)
    list(subtitle = sub, contrasts = r$pairedChanges$asDF$p)
  }
  expect_identical(fit("x"), fit("X"))
})

test_that("Robust Dot Chart identifies the trimse approximation at small sample sizes", {
  chart <- repair_continuous("jjdotchart")
  u <- data.frame(g = factor(rep(LETTERS[1:4], each = 4)),
                  s = c(1:4, 1:3, 7, 2:4, 8, 7:10))
  for (tr in c(.1, .2)) {
    r <- chart(data = u, dep = "s", group = "g", testvalue = 3,
               typestatistics = "robust", trimprop = tr, conflevel = .95)
    tab <- r$summary$asDF
    hw <- stats::qt(.975, 3) * stats::sd(1:4) / (2 * (1 - 2 * tr))
    expect_equal(c(tab$ci_low[1], tab$ci_high[1]), 2.5 + c(-hw, hw))
    note <- r$summary$notes$agg$note
    expect_match(note, "trimse")
    expect_match(note, "[Aa]pprox")
    expect_false(grepl("Yuen", note))
    p <- repair_continuous_render(r$plot)
    expect_match(p$labels$caption, "trimse")
    expect_match(p$labels$caption, "Reference Value")
  }
})
