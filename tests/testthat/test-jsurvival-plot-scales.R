js_plot_class <- function(name) {
  desc <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(desc)) {
    read.dcf(desc, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  get(name, envir = asNamespace(package), inherits = FALSE)
}

# Capture what the renderer prints, including post-theme changes. Only the
# local function copy sees this print method.
js_plot_capture <- function(renderer, image) {
  plot <- NULL
  intercept <- function(x, ...) {
    plot <<- x
    invisible(NULL)
  }
  environment(renderer) <- list2env(list(print = intercept), parent = environment(renderer))
  renderer(image, ggtheme = ggplot2::theme_classic(), theme = list())
  plot
}

test_that("Single Arm risk counts have their own matching time ticks", {
  d <- data.frame(time = c(1, 12, 12, 20, 25, 36, 50, 55),
                  event = rep(1:0, 4), cohort = "All")
  p <- js_plot_class("singlearmClass")$private_methods$.survPlotLogLog(
    d, "Surv(time, event)", "cohort", risk.table = TRUE, legend = "none",
    break.time.by = 12, xlim = c(0, 60), xlab = "Time (months)"
  )
  ticks <- seq(0, 60, 12)
  expected <- vapply(ticks, function(t) sum(d$time >= t), integer(1))
  expect_equal(p$table$data$time, ticks)
  expect_equal(p$table$data$n.risk, expected)
  expect_equal(ggplot2::ggplot_build(p$table)$layout$panel_params[[1]]$x$get_breaks(),
               ggplot2::ggplot_build(p$plot)$layout$panel_params[[1]]$x$get_breaks())
  expect_false(inherits(p$table$theme$axis.text.x, "element_blank"))
  expect_false(inherits(p$table$theme$axis.ticks.x, "element_blank"))
  expect_identical(p$table$labels$x, "Time (months)")
})

test_that("Continuous histograms count candidate cuts and patient residuals separately", {
  set.seed(135)
  d <- data.frame(time = rexp(150), status = factor(rep(c(1L, 0L, 1L), 50)),
                  marker = round(rnorm(150), 1))
  opts <- js_plot_class("survivalcontOptions")$new(
    elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    contexpl = "marker", findcut = TRUE, residual_diagnostics = TRUE,
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL
  )
  model <- js_plot_class("survivalcontClass")$new(options = opts, data = d)
  model$run()
  priv <- model$.__enclos_env__$private
  cut <- js_plot_capture(priv$.plot4, model$results$plot4)
  residuals <- js_plot_capture(priv$.plot9, model$results$residualsPlot)
  expect_s3_class(residuals, "patchwork")
  hist <- cut$distribution
  candidates <- cut$maxstat$data$cuts
  expect_lt(length(candidates), nrow(d))
  expect_identical(hist$labels$title, "Candidate cut-off values")
  expect_identical(hist$labels$y, "Count")
  expect_equal(sort(hist$data$cuts), sort(candidates))
  x_range <- function(p) ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x.range
  expect_equal(x_range(hist), x_range(cut$maxstat))
  for (panel in list(hist, residuals[[4L]])) {
    expect_false(any(vapply(panel$layers, function(layer)
      inherits(layer$geom, "GeomDensity"), logical(1))))
    bins <- ggplot2::ggplot_build(panel)$data[[1]]
    expect_equal(sum(bins$count), nrow(panel$data))
  }
  expect_identical(residuals[[4L]]$labels$y, "Frequency")
  expect_equal(nrow(residuals[[4L]]$data), nrow(d))
})
