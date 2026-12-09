pie_audit_namespace <- function() {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[[1L]]
  } else {
    testthat::testing_package()
  }
  if (length(package) != 1L || is.na(package) || !nzchar(package))
    stop("Cannot determine the package under test", call. = FALSE)
  asNamespace(package)
}

pie_audit_object <- function(data, ...) {
  ns <- pie_audit_namespace()
  options <- get("jjpiestatsOptions", envir = ns, inherits = FALSE)$new(...)
  get("jjpiestatsClass", envir = ns, inherits = FALSE)$new(options = options, data = data)
}

pie_audit_notices <- function(results) {
  visible <- Filter(function(item) inherits(item, "Notice") && isTRUE(item$visible), results$items)
  unname(vapply(visible, function(notice) as.character(notice$content), ""))
}

test_that("pie charts keep literal missing-like labels and exclude actual factor NAs", {
  ns <- pie_audit_namespace()
  pie <- get("jjpiestats", envir = ns, inherits = FALSE)
  codes <- c("A", "<NA>", NA_character_, "B")
  values <- structure(ordered(codes, levels = codes, exclude = NULL),
    values = c(10, 20, NA_real_, 30), label = "Outcome")
  data <- data.frame(y = rep(values, each = 4))
  original <- data

  normalize <- pie_audit_object(data, dep = "y")$.__enclos_env__$private$.normalizeFactorCol
  cleaned <- normalize(values)
  expect_identical(as.character(cleaned), codes)
  expect_identical(is.na(cleaned), c(FALSE, FALSE, TRUE, FALSE))
  expect_identical(levels(cleaned), c("A", "<NA>", "B"))
  expect_true(is.ordered(cleaned))
  expect_identical(attr(cleaned, "values"), c(10, 20, 30))
  expect_identical(attr(cleaned, "label"), "Outcome")
  expect_identical(normalize(codes), codes)

  result <- pie(data = data, dep = "y", showSummary = TRUE)
  expect_match(as.character(result$summary$content), "12 complete observations", fixed = TRUE)
  expect_true(any(grepl("4 of 16 rows", pie_audit_notices(result), fixed = TRUE)))
  expect_identical(data, original)
})

test_that("pie charts limit complete frequency totals before expanding them", {
  pie <- get("jjpiestats", envir = pie_audit_namespace(), inherits = FALSE)
  data <- expand.grid(y = c("A", "B"), g = c("G1", "G2"), s = c("S1", "S2"))
  over_limit <- "maximum supported for plot expansion"

  # The first fixture is above the expansion ceiling even though each count fits an integer.
  # The second reproduces conversion overflow. These check .run(), which never expands a plot.
  for (counts in list(rep(5000001, nrow(data)), c(3000000000, seq_len(nrow(data) - 1L)))) {
    data$n <- counts
    expect_error(suppressWarnings(pie(data = data, dep = "y", counts = "n")), over_limit)
    expect_error(suppressWarnings(pie(data = data, dep = "y", group = "g", grvar = "s",
      counts = "n")), over_limit)
  }

  data$n <- seq_len(nrow(data))
  incomplete <- data[1, ]
  incomplete$y <- NA
  incomplete$n <- 3000000000
  result <- pie(data = rbind(data, incomplete), dep = "y", group = "g", grvar = "s",
    counts = "n", showSummary = TRUE)
  expect_match(as.character(result$summary$content), "36 weighted observations", fixed = TRUE)
  expect_true(any(grepl("1 of 9 rows", pie_audit_notices(result), fixed = TRUE)))
})

test_that("pie charts reject a self-comparison before writing a Methods statement", {
  pie <- get("jjpiestats", envir = pie_audit_namespace(), inherits = FALSE)
  data <- expand.grid(y = c("A", "B"), g = c("A", "B"))
  data <- data[rep(seq_len(nrow(data)), each = 10), ]
  message <- "Select different outcome and grouping variables"
  for (paired in c(FALSE, TRUE)) {
    expect_error(pie(data = data, dep = "y", group = "y", paired = paired, showReport = TRUE),
      message, fixed = TRUE)
  }

  analysis <- pie_audit_object(data, dep = "y", group = "g", showReport = TRUE)
  analysis$init()
  analysis$run()
  original_report <- as.character(analysis$results$report$content)
  expect_match(original_report, "We compared y distributions across g", fixed = TRUE)
  group_option <- analysis$options$option("group")
  group_option$value <- "y"
  analysis$run(noThrow = TRUE)
  expect_identical(analysis$status, "error")
  expect_false(any(grepl("We compared", as.character(analysis$results$report$content), fixed = TRUE)))
  group_option$value <- "g"
  analysis$run()
  expect_identical(analysis$status, "complete")
  expect_identical(as.character(analysis$results$report$content), original_report)

  pooled <- pie(data = data, dep = "y", group = "g", grvar = "g", showReport = TRUE)
  expect_match(as.character(pooled$report$content), "We compared y distributions across g", fixed = TRUE)
  expect_true(any(grepl("Split variable duplicates another role", pie_audit_notices(pooled), fixed = TRUE)))
})

test_that("the pie analysis settings option describes its result notice", {
  pie <- get("jjpiestats", envir = pie_audit_namespace(), inherits = FALSE)
  data <- data.frame(y = factor(rep(c("A", "B"), each = 12)))
  expect_false(any(grepl("Analysis settings", pie_audit_notices(pie(data = data, dep = "y")), fixed = TRUE)))
  expect_true(any(grepl("Analysis settings",
    pie_audit_notices(pie(data = data, dep = "y", messages = TRUE)), fixed = TRUE)))

  root <- testthat::test_path("..", "..", "jamovi")
  analysis_path <- file.path(root, "jjpiestats.a.yaml")
  ui_path <- file.path(root, "jjpiestats.u.yaml")
  if (all(file.exists(c(analysis_path, ui_path)))) {
    schema <- yaml::read_yaml(analysis_path)
    option <- Filter(function(x) identical(x$name, "messages"), schema$options)[[1L]]
    expect_identical(option$title, "Analysis settings notice")
    expect_identical(option$default, FALSE)
    expect_match(option$description$R, "results notice", fixed = TRUE)
    find_label <- function(node) {
      if (identical(node$name, "messages")) return(node$label)
      unlist(lapply(node$children, find_label), use.names = FALSE)
    }
    expect_identical(find_label(yaml::read_yaml(ui_path)), "Analysis settings notice")
  }
})
