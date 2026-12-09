# Independent regression oracles for categorical fit tests and paired scaling.
.release_audit_namespace <- local({
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[[1L]]
  } else {
    testthat::testing_package()
  }
  if (length(package) != 1L || is.na(package) || !nzchar(package)) {
    stop("Cannot identify the package under test.", call. = FALSE)
  }
  asNamespace(package)
})
.release_audit_function <- function(name) {
  get(name, envir = .release_audit_namespace, inherits = FALSE)
}
.release_audit_analysis <- function(name, data, ...) {
  options <- .release_audit_function(paste0(name, "Options"))$new(...)
  analysis <- .release_audit_function(paste0(name, "Class"))$new(options = options, data = data)
  analysis$init()
  analysis$run()
  analysis
}
.release_audit_plot <- function(analysis, item, render = paste0(".", item)) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  rendered <- analysis$.__enclos_env__$private[[render]](
    analysis$results[[item]], ggplot2::theme_grey(), list(palette = "jmv"))
  expect_true(isTRUE(rendered))
  if (isTRUE(rendered)) ggplot2::last_plot() else NULL
}
.release_audit_counts <- function() {
  data.frame(
    outcome = factor(rep(c("Low", "Mid", "High"), c(40, 10, 50)),
                     levels = c("Low", "Mid", "High"))
  )
}
.release_audit_notices <- function(analysis) {
  vapply(analysis$.__enclos_env__$private$.noticeList,
         function(notice) paste(notice$title, notice$content), character(1L))
}

test_that("Pie Charts use accepted rounded proportions for the goodness-of-fit subtitle", {
  d <- .release_audit_counts()
  analysis <- .release_audit_analysis(
    "jjpiestats", d, dep = "outcome", ratio = "0.3333,0.3333,0.3333",
    resultssubtitle = TRUE, digits = 4L
  )
  rendered <- .release_audit_plot(analysis, "plot1")
  oracle <- stats::chisq.test(table(d$outcome), p = rep(1 / 3, 3L))
  expect_false(is.null(rendered$labels$subtitle))
  expect_match(paste(deparse(rendered$labels$subtitle), collapse = " "),
               formatC(unname(oracle$statistic), format = "f", digits = 4L), fixed = TRUE)
  expect_true(any(grepl("rescaled", .release_audit_notices(analysis), fixed = TRUE)))
})

test_that("Split Pie Charts test the specified support, including an unobserved category", {
  first <- .release_audit_counts()
  first$stratum <- "First"
  second <- data.frame(
    outcome = factor(rep(c("Low", "Mid"), c(30, 20)), levels = levels(first$outcome)),
    stratum = "Second"
  )
  d <- rbind(first, second)
  d$stratum <- factor(d$stratum)
  analysis <- .release_audit_analysis(
    "jjpiestats", d, dep = "outcome", grvar = "stratum", ratio = "0.4,0.2,0.4",
    resultssubtitle = TRUE, digits = 4L
  )
  plot <- .release_audit_plot(analysis, "plot4")
  second_subtitle <- plot[[2L]]$labels$subtitle
  oracle <- stats::chisq.test(table(second$outcome), p = c(.4, .2, .4))
  expect_match(paste(deparse(second_subtitle), collapse = " "),
               formatC(unname(oracle$statistic), digits = 4L, format = "f"), fixed = TRUE)
  observed_p <- as.numeric(second_subtitle[[3L]][[3L]])
  expect_equal(observed_p / oracle$p.value, 1, tolerance = 0.001)
})

test_that("Split one-way Pie Charts use the pooled outcome levels for an equal null", {
  d <- expand.grid(outcome = c("A", "B", "C"), stratum = c("First", "Second"))
  d$n <- c(20L, 25L, 35L, 30L, 20L, 0L)
  d <- d[d$n > 0L, ]
  oracle <- stats::chisq.test(c(30L, 20L, 0L))
  for (ratio in c("", ".333333333333,.333333333333,.333333333334")) {
    analysis <- .release_audit_analysis("jjpiestats", d, dep = "outcome", grvar = "stratum",
      counts = "n", ratio = ratio, resultssubtitle = TRUE, digits = 4L)
    plot <- .release_audit_plot(analysis, "plot4")
    subtitle <- plot[[2L]]$labels$subtitle
    expect_match(paste(deparse(subtitle), collapse = " "), "28.0000", fixed = TRUE)
    observed_p <- as.numeric(subtitle[[3L]][[3L]])
    expect_equal(observed_p / oracle$p.value, 1, tolerance = 0.001)
  }
})

test_that("A split two-way pie reports when its within-group custom null cannot be shown", {
  d <- data.frame(
    stratum = factor(rep(c("First", "Second"), c(6L, 4L))),
    group = factor(rep(c("A", "B", "A", "B"), c(3L, 3L, 2L, 2L))),
    outcome = factor(c(rep(c("Low", "Mid", "High"), 2L), rep(c("Low", "Mid"), 2L)),
                     levels = c("Low", "Mid", "High")),
    count = c(30L, 25L, 25L, 25L, 30L, 30L, 30L, 20L, 20L, 30L)
  )
  analysis <- .release_audit_analysis(
    "jjpiestats", d, dep = "outcome", group = "group", counts = "count",
    grvar = "stratum", ratio = "0.4,0.2,0.4", resultssubtitle = TRUE, proportiontest = TRUE
  )
  plot <- .release_audit_plot(analysis, "plot4")
  has_proportion_text <- function(panel) any(vapply(
    panel$layers, function(layer) inherits(layer$geom, "GeomText"), logical(1L)))
  expect_true(has_proportion_text(plot[[1L]]))
  expect_false(has_proportion_text(plot[[2L]]))
  expect_false(is.null(plot[[2L]]$labels$subtitle))
  expect_true(any(grepl("Affected panels: Second", .release_audit_notices(analysis), fixed = TRUE)))
})

test_that("Bar Charts use finite normalized weights for each goodness-of-fit test", {
  d <- .release_audit_counts()
  d$group <- "A"
  other <- data.frame(
    outcome = factor(rep(c("Low", "Mid", "High"), c(25, 30, 45)),
                     levels = levels(d$outcome)),
    group = "B"
  )
  d <- rbind(d, other)
  d$group <- factor(d$group)
  expected_p <- vapply(split(d$outcome, d$group), function(x) {
    stats::chisq.test(table(x), p = rep(1 / 3, 3L))$p.value
  }, numeric(1L))

  for (ratio in c("0.3333,0.3333,0.3333", "Inf,1,1")) {
    analysis <- .release_audit_analysis(
      "jjbarstats", d, dep = "outcome", group = "group", proportiontest = TRUE,
      resultssubtitle = TRUE, ratio = ratio
    )
    plot <- .release_audit_plot(analysis, "plot")
    result <- ggstatsplot::extract_stats(plot)$one_sample_data
    observed_p <- setNames(result$p.value, as.character(result$group))
    expect_equal(observed_p[names(expected_p)], expected_p, tolerance = 1e-10)
    expected_notice <- if (startsWith(ratio, "Inf")) "ignored" else "rescaled"
    expect_true(any(grepl(expected_notice, .release_audit_notices(analysis), fixed = TRUE)))
  }
})

test_that("Paired t intervals and subtitles are invariant to a change of measurement units", {
  d <- data.frame(
    before = 1:10,
    after = 1:10 + c(.16, 1.4, 2.02, 2.5, 2.62, 3, 3.15, 3.16, 4, 8)
  )
  jjwithinstats <- .release_audit_function("jjwithinstats")
  for (scale in c(1, 1e-18)) {
    scaled <- d * scale
    result <- jjwithinstats(
      data = scaled, dep1 = "before", dep2 = "after", resultssubtitle = TRUE,
      pairedEffects = TRUE, pairedCIMethod = "standard"
    )
    changes <- result$pairedChanges$asDF
    oracle <- stats::t.test(scaled$after, scaled$before, paired = TRUE)
    expect_equal(changes$estimate / scale, unname(oracle$estimate) / scale, tolerance = 1e-10)
    expect_equal(c(changes$lower, changes$upper) / scale,
                 as.numeric(oracle$conf.int) / scale, tolerance = 1e-10)
    expect_equal(changes$p, oracle$p.value, tolerance = 1e-10)
    # library-audit 2026-12-05 jjstatsplot [MEDIUM] DONE: jjwithinstats messages now emit via native jmvcore::Notice
    within_notices <- paste(vapply(
      Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), result$items),
      function(it) as.character(it$content), character(1)
    ), collapse = "\n")
    expect_false(grepl("Constant paired differences", within_notices, fixed = TRUE))
    analysis <- .release_audit_analysis(
      "jjwithinstats", scaled, dep1 = "before", dep2 = "after", resultssubtitle = TRUE
    )
    rendered <- .release_audit_plot(analysis, "plot")
    expect_match(
      paste(deparse(rendered$labels$subtitle), collapse = " "),
      formatC(abs(unname(oracle$statistic)), format = "f", digits = 2L), fixed = TRUE
    )
  }
})

test_that("The paired companion follows complete subjects through all selected visits", {
  visits <- data.frame(
    First = c(2, 9, 4, 5, 10),
    Second = c(5, NA, 6, 8, 1),
    Third = c(4, 7, 7, 2, 3),
    Fourth = c(8, 4, 9, 1, 2)
  )
  for (n in c(3L, 4L)) {
    analysis <- .release_audit_analysis(
      "jjwithinstats", visits, dep1 = "First", dep2 = "Second", dep3 = "Third",
      dep4 = if (n == 4L) "Fourth", addGGPubrPlot = TRUE, ggpubrPlotType = "paired"
    )
    plot <- .release_audit_plot(analysis, "ggpubrPlot", render = ".plotGGPubr")
    if (is.null(plot)) next
    line <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomLine"), logical(1L)))
    expect_length(line, 1L)
    paths <- ggplot2::ggplot_build(plot)$data[[line]]
    actual <- unname(lapply(split(paths, paths$group), function(row) row$y[order(row$x)]))
    expected <- lapply(c(1L, 3L, 4L, 5L), function(row) unname(unlist(visits[row, seq_len(n)])))
    expect_equal(actual, expected)
  }

  no_lines <- .release_audit_analysis(
    "jjwithinstats", visits, dep1 = "First", dep2 = "Second", dep3 = "Third",
    addGGPubrPlot = TRUE, ggpubrPlotType = "paired", ggpubrShowLines = FALSE
  )
  plot <- .release_audit_plot(no_lines, "ggpubrPlot", render = ".plotGGPubr")
  expect_false(any(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomLine"), logical(1L))))
})

test_that("The line companion plots complete-case visit means and a requested paired test", {
  d <- data.frame(baseline = c(2, 9, 4, 5, 10), followup = c(5, NA, 6, 8, 1))
  analysis <- .release_audit_analysis(
    "jjwithinstats", d, dep1 = "baseline", dep2 = "followup",
    addGGPubrPlot = TRUE, ggpubrPlotType = "line", ggpubrAddStats = TRUE
  )
  plot <- .release_audit_plot(analysis, "ggpubrPlot", render = ".plotGGPubr")
  if (is.null(plot)) return(invisible(NULL))
  expected <- colMeans(d[stats::complete.cases(d), ])
  expect_equal(plot$data$Value, unname(expected))
  oracle <- stats::t.test(d$baseline, d$followup, paired = TRUE)
  expect_match(plot$labels$subtitle, formatC(oracle$p.value, digits = 3, format = "fg"),
               fixed = TRUE)
})

test_that("The diagnostic bar preset describes the measured category frequency", {
  d <- data.frame(
    test = factor(c("Neg", "Pos", "Neg", "Pos")),
    truth = factor(c("Control", "Control", "Case", "Case")),
    count = c(1, 9, 1, 89)
  )
  analysis <- .release_audit_analysis(
    "jjbarstats", d, dep = "test", group = "truth", counts = "count",
    clinicalpreset = "diagnostic"
  )
  notices <- .release_audit_notices(analysis)
  expect_true(any(grepl("'Neg' in 'test': 2 of 100 observations (2.0%)", notices, fixed = TRUE)))
  expect_false(any(grepl("Extreme disease prevalence", notices, fixed = TRUE)))
})

test_that("The histogram interpretation states the symmetry requirement for signed ranks", {
  jjhistostats <- .release_audit_function("jjhistostats")
  d <- data.frame(marker = exp(seq(-1, 3, length.out = 30)))
  result <- jjhistostats(data = d, dep = "marker", resultssubtitle = TRUE,
                         showInterpretation = TRUE)
  expect_match(result$interpretation$content, "assumes symmetry about the null value",
               fixed = TRUE)
  expect_false(grepl("Non-normal distribution: prefer rank-based methods",
                     result$interpretation$content, fixed = TRUE))
})
