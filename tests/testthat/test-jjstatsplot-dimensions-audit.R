# Exercise the source .init() methods without loading the analysis packages or allocating
# rasters. Mock images record the dimensions actually requested from setSize().
dimension_init_method <- function(analysis) {
  root <- Sys.getenv("CLINICOPATH_DIMENSION_ROOT", testthat::test_path("..", ".."))
  method <- NULL
  visit <- function(node) {
    if (!is.call(node) && !is.expression(node)) return(invisible(NULL))
    if (is.call(node) && identical(node[[1]], quote(`function`))) {
      return(invisible(NULL))
    }
    parts <- as.list(node)
    if (".init" %in% names(parts)) method <<- parts[[".init"]]
    for (part in parts) visit(part)
  }
  path <- file.path(root, "R", paste0(analysis, ".b.R"))
  if (!file.exists(path))
    testthat::skip("These regressions require the package's source backends.")
  visit(parse(path))
  stopifnot(is.call(method))
  eval(method)
}

dimension_requests <- function(analysis, split, dep_count = 1L, optional = FALSE,
                               width = 600, height = 450, group = NULL) {
  recorded <- list()
  image <- function(name) {
    force(name)
    list(
      setSize = function(width, height) {
        recorded[[name]] <<- c(width = width, height = height)
      },
      setVisible = function(...) invisible(NULL),
      setTitle = function(...) invisible(NULL)
    )
  }
  image_names <- c("plot", "plot1", "plot2", "plot4", "ggpubrPlot", "ggpubrPlot2",
                   "densityPlot", "qqPlot", "ecdfPlot")
  dep <- paste0("y", seq_len(dep_count))
  data <- as.data.frame(setNames(rep(list(seq_along(split)), dep_count), dep))
  data$split <- split
  if (!is.null(group)) data$dimension_group <- group
  self <- list(
    options = list(dep = dep, grvar = "split", plotwidth = width, plotheight = height,
                   addGGPubrPlot = optional, addDistributionDiagnostics = optional,
                   group = if (!is.null(group)) "dimension_group", paired = FALSE),
    data = data,
    results = setNames(lapply(image_names, image), image_names)
  )
  private <- list(
    .applyClinicalPreset = function() invisible(NULL),
    .resolveName = function(var, data = NULL) var,
    .layoutTable = function() invisible(NULL)
  )
  init <- dimension_init_method(analysis)
  environment(init) <- environment()
  init()
  recorded
}

expect_bounded_dimensions <- function(requests) {
  expect_gt(length(requests), 0L)
  for (size in requests) {
    expect_true(all(is.finite(size)))
    expect_true(all(size > 0))
    expect_true(all(size <= 4096))
  }
}

test_that("bar and histogram split cardinality cannot request an oversized raster", {
  split <- factor(rep(seq_len(10000L), each = 4L))
  for (analysis in c("jjbarstats", "jjhistostats")) {
    sizes <- dimension_requests(analysis, split)
    expect_bounded_dimensions(sizes)
    expect_equal(unname(sizes$plot2), c(4096, 4096))
  }
})

test_that("many dependent variables keep every main and optional raster bounded", {
  split <- factor(rep(c("A", "B"), each = 3L))
  for (analysis in c("jjbarstats", "jjhistostats")) {
    sizes <- dimension_requests(analysis, split, dep_count = 300L, optional = TRUE)
    expect_bounded_dimensions(sizes)
    expect_equal(unname(sizes$plot["height"]), 4096)
    expect_equal(unname(sizes$plot2["height"]), 4096)
    if (analysis == "jjhistostats") {
      expect_setequal(names(sizes), c("plot", "plot2", "ggpubrPlot", "ggpubrPlot2",
                                     "densityPlot", "qqPlot", "ecdfPlot"))
    }
  }
})

test_that("empty split levels yield finite positive dimensions without phantom panels", {
  splits <- list(
    factor(rep(NA_character_, 6L), levels = c("unused A", "unused B")),
    factor(rep("A", 6L), levels = c("A", paste0("unused", seq_len(10000L))))
  )
  for (analysis in c("jjbarstats", "jjhistostats")) {
    for (split in splits) {
      sizes <- dimension_requests(analysis, split)
      expect_bounded_dimensions(sizes)
      expected_width <- if (analysis == "jjbarstats") 650 else 600
      expect_equal(unname(sizes$plot2), c(expected_width, 450))
    }
  }
})

test_that("normal single and multiple-variable canvas sizes are preserved", {
  split <- factor(rep(c("A", "B", "C", "D"), each = 3L))
  bar <- dimension_requests("jjbarstats", split)
  expect_equal(unname(bar$plot), c(650, 450))
  expect_equal(unname(bar$plot2), c(1300, 900))
  hist <- dimension_requests("jjhistostats", split)
  expect_equal(unname(hist$plot), c(600, 450))
  expect_equal(unname(hist$plot2), c(1200, 900))

  bar_multi <- dimension_requests("jjbarstats", split, dep_count = 2L)
  expect_equal(unname(bar_multi$plot), c(650, 1035))
  expect_equal(unname(bar_multi$plot2), c(1300, 1035))
  hist_multi <- dimension_requests("jjhistostats", split, dep_count = 2L, optional = TRUE)
  expect_equal(unname(hist_multi$plot), c(600, 1035))
  expect_equal(unname(hist_multi$plot2), c(1200, 1035))
  expect_equal(unname(hist_multi$ggpubrPlot), c(600, 1035))
  expect_equal(unname(hist_multi$ggpubrPlot2), c(1200, 1035))
  for (name in c("densityPlot", "qqPlot", "ecdfPlot")) {
    expect_equal(unname(hist_multi[[name]]), c(600, 920))
  }
})

test_that("invalid restored histogram dimensions fall back before layout scaling", {
  split <- factor(rep(c("A", "B", "C", "D"), each = 3L))
  for (bad in c(NA_real_, Inf, -Inf, 0, -10)) {
    sizes <- dimension_requests("jjhistostats", split, width = bad, height = bad)
    expect_bounded_dimensions(sizes)
    expect_equal(unname(sizes$plot), c(600, 450))
    expect_equal(unname(sizes$plot2), c(1200, 900))
  }
})

test_that("pie split and group cardinality cannot request an oversized raster", {
  split <- factor(seq_len(10000L))
  groups <- list(NULL, factor(seq_len(10000L)))
  for (group in groups) {
    sizes <- dimension_requests("jjpiestats", split, group = group)
    expect_bounded_dimensions(sizes)
    expect_equal(unname(sizes$plot4), c(4096, 450))
  }
})

test_that("pie normal and empty split dimensions count observed nonmissing levels", {
  normal_split <- factor(rep(c("A", "B", "C", "D"), each = 3L))
  normal_group <- factor(rep(c("low", "high"), times = 6L))
  ungrouped <- dimension_requests("jjpiestats", normal_split)
  grouped <- dimension_requests("jjpiestats", normal_split, group = normal_group)
  expect_equal(unname(ungrouped$plot4), c(2400, 450))
  expect_equal(unname(grouped$plot4), c(3600, 450))
  expect_equal(unname(grouped$plot1), c(650, 450))
  expect_equal(unname(grouped$plot2), c(650, 450))

  splits <- list(
    factor(rep(NA_character_, 6L), levels = c("unused A", "unused B")),
    factor(rep("A", 6L), levels = c("A", paste0("unused", seq_len(10000L))))
  )
  for (split in splits) {
    groups <- list(NULL, split)
    for (group in groups) {
      sizes <- dimension_requests("jjpiestats", split, group = group)
      expect_bounded_dimensions(sizes)
      expected_width <- if (is.null(group)) 600 else 1200
      expect_equal(unname(sizes$plot4), c(expected_width, 450))
    }
  }
})

test_that("correlation-matrix split cardinality cannot request an oversized raster", {
  split <- factor(seq_len(10000L))
  sizes <- dimension_requests("jjcorrmat", split, dep_count = 2L)
  expect_bounded_dimensions(sizes)
  expect_equal(unname(sizes$plot), c(600, 450))
  expect_equal(unname(sizes$plot2), c(4096, 450))
})

test_that("correlation-matrix split dimensions use observed nonmissing levels", {
  normal_split <- factor(rep(c("A", "B", "C", "D"), each = 3L))
  normal <- dimension_requests("jjcorrmat", normal_split, dep_count = 2L)
  expect_equal(unname(normal$plot2), c(2400, 450))
  splits <- list(
    factor(rep(NA_character_, 6L), levels = c("unused A", "unused B")),
    factor(rep("A", 6L), levels = c("A", paste0("unused", seq_len(10000L))))
  )
  for (split in splits) {
    sizes <- dimension_requests("jjcorrmat", split, dep_count = 2L)
    expect_bounded_dimensions(sizes)
    expect_equal(unname(sizes$plot2), c(600, 450))
  }
})
