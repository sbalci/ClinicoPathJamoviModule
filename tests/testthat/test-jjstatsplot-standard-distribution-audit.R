distribution_audit_namespace <- function() {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[[1L]]
  } else {
    testthat::testing_package()
  }
  if (length(package) != 1L || is.na(package) || !nzchar(package)) {
    stop("Cannot determine package under test", call. = FALSE)
  }
  asNamespace(package)
}

distribution_audit_get <- function(name) {
  get(name, envir = distribution_audit_namespace(), inherits = FALSE)
}

test_that("advancedraincloud excludes explicit missing codes and keeps the literal NA group", {
  labels <- c("A", "A", "A", "B", "B", "B", NA, NA, "NA", "NA")
  data <- data.frame(y = c(2, 3, 4, 9, 10, 11, 100, 101, 40, 41),
                     g = factor(labels, exclude = NULL))
  original <- data
  complete <- !is.na(labels)
  reference <- stats::kruskal.test(data$y[complete], factor(labels[complete]))
  results <- distribution_audit_get("advancedraincloud")(
    data = data, y_var = "y", x_var = "g", show_statistics = TRUE,
    show_comparisons = TRUE, show_missing_info = TRUE
  )
  summary <- results$summaryTable$asDF
  missing <- results$missingDataTable$asDF
  comparison <- results$comparisonTable$asDF
  expect_equal(sum(summary$n), sum(complete))
  expect_identical(as.character(summary$group), c("A", "B", "NA"))
  expect_equal(missing$n[missing$variable == "g"], 2)
  expect_equal(missing$percent[missing$variable == "g"], 0.2)
  expect_equal(comparison$statistic, unname(reference$statistic))
  expect_equal(comparison$p_value, reference$p.value)
  expect_identical(data, original)
})

test_that("advancedraincloud normalizes selected optional factor roles on a local copy", {
  make_labelled <- function(x) {
    f <- ordered(x, levels = c("NA", NA, "A", "B", "unused"), exclude = NULL)
    attr(f, "values") <- c(73, 999, 32, 11, 99)
    attr(f, "label") <- "Retain category labels"
    f
  }
  data <- data.frame(
    y = c(1, 2, 3, 100, 200),
    g = factor(c("one", "one", "two", "two", "two")),
    fill = make_labelled(c("NA", "A", "B", NA, "B")),
    cov = make_labelled(c("A", "B", "NA", "A", NA)),
    id = make_labelled(c(NA, "A", "B", "B", "B"))
  )
  options <- distribution_audit_get("advancedraincloudOptions")$new(
    y_var = "y", x_var = "g", fill_var = "fill", cov_var = "cov", id_var = "id",
    show_statistics = TRUE, show_comparisons = FALSE, show_missing_info = TRUE
  )
  analysis <- distribution_audit_get("advancedraincloudClass")$new(options, data)
  prep <- analysis$.__enclos_env__$private$.prepare_analysis_data(emit_notes = FALSE)
  expect_identical(prep$data$y, c(1, 2, 3))
  expect_identical(levels(prep$source_data$fill), c("NA", "A", "B", "unused"))
  expect_true(is.ordered(prep$source_data$fill))
  expect_identical(attr(prep$source_data$fill, "values"), c(73, 32, 11, 99))
  expect_identical(attr(prep$source_data$fill, "label"), "Retain category labels")
  expect_identical(as.character(prep$source_data$fill[1L]), "NA")
  expect_true(is.na(prep$source_data$id)[1L])
  expect_identical(analysis$data$fill, data$fill)

  analysis$init()
  analysis$run()
  missing <- analysis$results$missingDataTable$asDF
  expect_equal(missing$n[match(c("fill", "cov", "id"), missing$variable)], rep(1, 3))
})

test_that("hullplot ellipse eligibility is invariant to the units of the axes", {
  data <- data.frame(
    x = c(-2, -1, -0.3, 0.2, 1.3, 1.4, 2.1, 2.6),
    y = c(-1.3, 1.4, -0.6, 0.9, -1.1, 0.3, 1.6, -0.4),
    g = factor(rep("A", 8))
  )
  options <- distribution_audit_get("hullplotOptions")$new(
    x_var = "x", y_var = "y", group_var = "g", confidence_ellipses = TRUE
  )
  analysis <- distribution_audit_get("hullplotClass")$new(options, data)
  eligible <- analysis$.__enclos_env__$private$.ellipse_eligibility
  for (units in list(c(1, 1), c(1e-4, 1e-4), c(1e-120, 1e-120), c(1e120, 1e120),
                     c(1e-120, 1e120))) {
    units_label <- paste(units, collapse = ", ")
    scaled <- transform(data, x = x * units[1L], y = y * units[2L])
    expect_identical(eligible(scaled, "x", "y", "g")$eligible, "A", info = units_label)
    collinear <- transform(data, x = x * units[1L], y = 2 * x * units[2L])
    expect_identical(eligible(collinear, "x", "y", "g")$degenerate, "A", info = units_label)
  }
  expect_identical(eligible(transform(data, y = 5), "x", "y", "g")$degenerate, "A")
  expect_identical(eligible(data[1:3, ], "x", "y", "g")$too_small, "A")

  scaled <- transform(data, x = x / 1e4, y = y / 1e4)
  results <- distribution_audit_get("hullplot")(
    data = scaled, x_var = "x", y_var = "y", group_var = "g", confidence_ellipses = TRUE
  )
  notices <- Filter(function(item) inherits(item, "Notice") && isTRUE(item$visible), results$items)
  messages <- vapply(notices, function(item) item$content, "")
  expect_false(any(grepl("Data ellipse omitted", messages, fixed = TRUE)))
})

test_that("jjhistostats rejects nonfinite enabled bin widths before rendering", {
  histogram <- distribution_audit_get("jjhistostats")
  data <- data.frame(x = seq(2, 4, length.out = 30))
  for (invalid in c(NA_real_, NaN, Inf, -Inf, 0)) {
    message <- tryCatch({
      histogram(data = data, dep = "x", changebinwidth = TRUE, binwidth = invalid)
      ""
    }, error = conditionMessage)
    expect_match(message, "Bin width must be a finite positive number", fixed = TRUE,
                 info = as.character(invalid))
  }
  expect_no_error(histogram(data = data, dep = "x", changebinwidth = FALSE, binwidth = NA_real_))
  expect_no_error(histogram(data = data, dep = "x", changebinwidth = TRUE, binwidth = 0.5))
})
