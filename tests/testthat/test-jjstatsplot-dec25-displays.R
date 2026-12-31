display_fn <- function(name) {
  path <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(path)) read.dcf(path, fields = "Package")[[1L]] else
    testthat::testing_package()
  get(name, envir = asNamespace(package), inherits = FALSE)
}

display_notices <- function(result) {
  visible <- Filter(function(x) inherits(x, "Notice") && isTRUE(x$visible), result$items)
  paste(vapply(visible, function(x) x$content, ""), collapse = " ")
}

display_data <- function() {
  j <- rep(1:3, each = 11)
  data.frame(g = factor(j), y = j + rep(-5:5, 3) / 50, x = seq_along(j))
}

test_that("rejected measurements leave the reports as they were on the same analysis", {
  d <- display_data()
  for (name in c("raincloud", "jjridges", "linechart")) {
    args <- switch(name,
      raincloud = list(dep_var = "y", group_var = "g", show_statistics = TRUE,
                       comparison_test = TRUE, comparison_method = "anova", adjust_method = "holm"),
      jjridges = list(x_var = "y", y_var = "g", show_stats = TRUE, showReportSummary = TRUE,
                      showClinicalSummary = TRUE, showInterpretation = TRUE),
      linechart = list(xvar = "x", yvar = "y", trendline = TRUE)
    )
    fields <- switch(name, raincloud = c("comparisonReport", "interpretation"),
                     jjridges = c("clinicalSummary", "reportSummary", "interpretation"),
                     linechart = c("naturalSummary", "assumptions"))
    r <- do.call(display_fn(name), c(list(data = d), args))
    a <- r$plot$analysis
    state <- a$.__enclos_env__$private
    content <- function() vapply(fields, function(n) {
      trimws(gsub("<[^>]+>", "", r[[n]]$content))
    }, "")
    tables <- function() if (name == "linechart") list(r$summary$asDF, r$correlation$asDF) else r$statistics$asDF
    before <- content()
    filled <- tables()
    expect_true(nzchar(before[1]), info = name)
    state$.data$y[] <- NA_real_
    expect_error(a$run())
    expect_identical(content(), before, info = name)
    expect_true(isTRUE(r$plot$state$ready), info = name)
    expect_identical(tables(), filled, info = name)
    state$.data$y <- d$y
    a$run()
    expect_identical(content(), before)
    expect_true(isTRUE(r$plot$state$ready))
  }
})

test_that("raincloud and ridge reports preserve small measurements in original units", {
  d <- display_data()
  d$y <- d$y / 10000
  adv <- display_fn("advancedraincloud")(d, y_var = "y", x_var = "g",
                                         generate_report = TRUE, show_statistics = TRUE)
  expect_match(adv$clinical_report$content, "0.0002 (0.00008316", fixed = TRUE)
  ridge <- display_fn("jjridges")(d, x_var = "y", y_var = "g", showReportSummary = TRUE)
  for (value in c("0.0001", "0.0002", "0.0003")) {
    expect_match(ridge$reportSummary$content, paste0("Mean=", value), fixed = TRUE)
  }
  expect_match(ridge$reportSummary$content, "SD=0.000006633", fixed = TRUE)
})

test_that("Wilcoxon approximation and denominator track the nonzero differences", {
  v <- rep(c(rep(0, 46), rep(1, 5)), each = 3) + rep(-1:1, 51) / 10
  d <- data.frame(y = v, g = factor(rep(1:51, each = 3)))
  r <- display_fn("jjdotchart")(d, dep = "y", group = "g", typestatistics = "nonparametric",
                               testvalue = 0, resultssubtitle = TRUE)
  ost <- r$plot$analysis$.__enclos_env__$private$.ostMain
  expect_equal(ost$p.value, 2 * stats::pnorm(-(15 - 7.5 - .5) / sqrt(5 * 3^2 / 4)))
  expect_match(display_notices(r), "5 nonzero differences")
  expect_match(display_notices(r), "normal approximation with a continuity correction")
  expect_match(paste(deparse(ost$expression), collapse = ""), "nonzero")
  expect_match(paste(deparse(ost$expression), collapse = ""), "51")
})

test_that("line order follows declared numeric levels", {
  x <- ordered(rep(3:1, each = 4), levels = 3:1)
  r <- display_fn("linechart")(data.frame(x, y = 1:12), xvar = "x", yvar = "y")
  d <- r$plot$analysis$.__enclos_env__$private$.cleanData()
  expect_equal(levels(d$x), c("3", "2", "1"))
  expect_equal(as.numeric(tapply(d$y, d$x, mean)), c(2.5, 6.5, 10.5))
  expect_match(display_notices(r), "3 \u2192 2 \u2192 1", fixed = TRUE)
})

test_that("LOESS band notices agree with actual estimability in each series", {
  fit <- function(d, ...) display_fn("linechart")(d, xvar = "x", yvar = "y", smooth = TRUE,
                                               confidence = TRUE, trendline = FALSE, ...)
  sample_data <- function(n) {
    set.seed(333)
    data.frame(x = seq_len(n), y = rnorm(n))
  }
  for (n in 4:7) {
    r <- fit(sample_data(n))
    expect_identical(grepl("LOESS confidence band unavailable", display_notices(r)), n < 7)
    expect_identical(grepl("95% confidence interval of a LOESS fit", display_notices(r)), n == 7)
  }
  d <- rbind(transform(sample_data(5), g = "short"), transform(sample_data(9), g = "long"))
  r <- fit(d, groupby = "g")
  expect_match(display_notices(r), "LOESS confidence band unavailable.*short")
  file <- tempfile(fileext = ".png")
  on.exit(unlink(file))
  suppressMessages(suppressWarnings(r$plot$saveAs(file)))
  layers <- suppressMessages(suppressWarnings(ggplot2::ggplot_build(ggplot2::last_plot())$data))
  bounds <- unlist(lapply(layers, function(x) x$ymin))
  expect_true(length(bounds) > 0 && all(is.finite(bounds)))
})

test_that("the hull summary discloses the eligible centroid denominator", {
  d <- data.frame(g = factor(c(rep(c("A","B"), each = 3), "C")),
                  x = c(-1,0,1,9,10,11,0), y = c(-1,1,0,9,11,10,0))
  r <- display_fn("hullplot")(d, x_var = "x", y_var = "y", group_var = "g", show_summary = TRUE)
  expect_match(r$summary$content, "2 of 3 groups")
  expect_match(r$summary$content, "14.14", fixed = TRUE)
})
