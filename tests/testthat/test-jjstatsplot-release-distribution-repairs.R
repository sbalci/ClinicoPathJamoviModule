release_distribution_namespace <- function() {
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

release_distribution_analysis <- function(name, data, ...) {
  ns <- release_distribution_namespace()
  options <- get(paste0(name, "Options"), envir = ns, inherits = FALSE)$new(...)
  get(paste0(name, "Class"), envir = ns, inherits = FALSE)$new(options = options, data = data)
}

release_distribution_notices <- function(analysis) {
  items <- Filter(function(item) inherits(item, "Notice") && isTRUE(item$visible),
                  analysis$results$items)
  paste(vapply(items, function(item) item$content, character(1)), collapse = "\n")
}

release_distribution_render <- function(analysis) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  rendered <- analysis$.__enclos_env__$private$.plot(
    analysis$results$plot, ggplot2::theme_grey(), list(palette = "jmv"))
  expect_true(isTRUE(rendered))
  ggplot2::last_plot()
}

release_distribution_transitions <- function() {
  data.frame(
    id = factor(rep(seq_len(8), each = 2)),
    time = factor(rep(c("baseline", "followup"), 8)),
    arm = factor(rep(c("control", "treated"), each = 8)),
    response = factor(c("low", "high", "high", "low", "low", "low", "high", "high",
                        "low", "low", "high", "high", "low", "high", "high", "low"))
  )
}

test_that("selecting an ID requires complete subject histories for categorical transitions", {
  data <- data.frame(id = factor(seq_len(12)), time = factor(rep(c("pre", "post"), each = 6)),
                     outcome = factor(rep(c("low", "high"), each = 3, times = 2)))
  options <- list(dep = "outcome", group = "time", direction = "repeated")
  build <- function(data, ...) {
    do.call(release_distribution_analysis, c(list("statsplot2", data), options, list(...)))
  }
  long <- build(data, subjectID = "id")
  long$init()
  expect_error(long$run(), "Found 0 of 12 subjects with complete records", fixed = TRUE)

  wide <- build(data)
  wide$init()
  wide$run()
  expect_equal(sum(release_distribution_render(wide)$data$n), 12)

  data$time <- factor(rep(c("pre", "post", "late"), 4))
  data$id <- factor(rep(seq_len(4), each = 3))
  data$outcome[data$time == "late"] <- NA
  for (exclude in c(FALSE, TRUE)) {
    incomplete <- build(data, subjectID = "id", excl = exclude)
    incomplete$init()
    expect_error(incomplete$run(), "Found 0 of 4 subjects with complete records", fixed = TRUE)
  }
})

test_that("long-format categorical counts distinguish incomplete subjects and missing IDs", {
  data <- release_distribution_transitions()
  data$response[data$id == 1] <- NA
  data$id[16] <- NA
  for (exclude in c(FALSE, TRUE)) {
    analysis <- release_distribution_analysis("statsplot2", data, dep = "response", group = "time",
                                               direction = "repeated", subjectID = "id", excl = exclude)
    analysis$init()
    analysis$run()
    notices <- release_distribution_notices(analysis)
    expect_match(notices, "Subjects used: 6 of 8", fixed = TRUE)
    expect_match(notices, "2 subject(s) without a complete record", fixed = TRUE)
    expect_match(notices, "1 row(s) with missing Subject ID", fixed = TRUE)
  }
})

test_that("alluvial timepoint columns cannot overwrite selected roles", {
  data <- release_distribution_transitions()
  # Also reserve collision suffixes that might occur in user column names.
  names(data) <- c(".tp_2", ".tp_3", ".tp_1", ".tp_1.1")
  analysis <- release_distribution_analysis("statsplot2", data, dep = ".tp_1.1", group = ".tp_3",
                                             grvar = ".tp_1", subjectID = ".tp_2",
                                             direction = "repeated")
  analysis$init()
  analysis$run()
  private <- analysis$.__enclos_env__$private
  prepared <- private$.prepareDataForPlot(private$.detectAnalysisType())
  expect_length(intersect(prepared$tp_cols, names(data)), 0L)
  expect_identical(as.character(prepared$data$.tp_1), rep(c("control", "treated"), each = 4))
  for (i in seq_along(prepared$tp_labels)) {
    expect_identical(prepared$data[[prepared$tp_cols[i]]],
                     data$.tp_1.1[data$.tp_3 == prepared$tp_labels[i]])
  }
  plot <- release_distribution_render(analysis)
  titles <- vapply(seq_along(plot), function(i) plot[[i]]$labels$title, character(1))
  expect_setequal(titles, c(".tp_1 = control", ".tp_1 = treated"))
})

test_that("a zero clinical cutoff explains omission only when it cannot appear on the log scale", {
  data <- data.frame(y = c(1, 3, 4, 5, 7, 8, 9, 10, 11, 12),
                     g = factor(rep(c("A", "B"), each = 5)))
  build <- function(data, cutoff, log = TRUE, enabled = TRUE) {
    analysis <- release_distribution_analysis("advancedraincloud", data, x_var = "g", y_var = "y",
                                              show_clinical_cutoff = enabled, clinical_cutoff = cutoff,
                                              log_transform = log)
    analysis$init()
    suppressMessages(analysis$run())
    analysis
  }
  hlines <- function(plot) Filter(function(layer) inherits(layer$geom, "GeomHline"), plot$layers)
  note <- "A cutoff of 0 has no finite position on the log scale"
  omitted <- build(data, 0)
  plot <- release_distribution_render(omitted)
  expect_length(hlines(plot), 0L)
  expect_match(release_distribution_notices(omitted), note, fixed = TRUE)
  expect_match(paste(plot$labels$caption, collapse = ""), note, fixed = TRUE)

  with_zero <- transform(data, y = replace(y, 1L, 0))
  for (case in list(list(data, 2, TRUE, log(2)), list(with_zero, 0, TRUE, log(.01)),
                    list(data, 0, FALSE, 0))) {
    drawn <- build(case[[1L]], case[[2L]], case[[3L]])
    plot <- suppressMessages(release_distribution_render(drawn))
    expect_false(grepl(note, release_distribution_notices(drawn), fixed = TRUE))
    expect_length(hlines(plot), 1L)
    expect_equal(hlines(plot)[[1L]]$data$yintercept, case[[4L]])
  }
  expect_false(grepl(note, release_distribution_notices(build(data, 0, enabled = FALSE)), fixed = TRUE))
})

test_that("ridges reports plot completion when no requested comparison was computed", {
  data <- data.frame(x = c(1:6, 2:7), y = factor(rep(c("A", "B"), each = 6)),
                     stratum = factor(rep(c("site A", "site B"), each = 6)))
  build <- function(data, ...) {
    analysis <- release_distribution_analysis("jjridges", data, x_var = "x", y_var = "y",
                                               show_stats = TRUE, ...)
    analysis$init()
    analysis$run()
    analysis
  }
  stratified <- build(data, facet_var = "stratum")
  expect_equal(stratified$results$tests$rowCount, 0L)
  expect_true(stratified$results$plot$state$ready)
  notices <- release_distribution_notices(stratified)
  expect_match(notices, "No pairwise comparison could be made", fixed = TRUE)
  expect_match(notices, "No statistical tests produced a result", fixed = TRUE)
  expect_false(grepl("Statistical tests: Parametric", notices, fixed = TRUE))

  constant <- build(transform(data, x = c(rep(1, 6), rep(2, 6))))
  expect_equal(constant$results$tests$rowCount, 1L)
  expect_match(release_distribution_notices(constant), "No statistical tests produced a result",
               fixed = TRUE)

  pooled <- build(data)
  expect_equal(pooled$results$tests$asDF$p_value, stats::t.test(1:6, 2:7)$p.value)
  expect_match(release_distribution_notices(pooled), "Statistical tests: Parametric", fixed = TRUE)

  bayesian <- build(data, test_type = "bayes")
  expect_true(is.finite(bayesian$results$tests$asDF$statistic))
  expect_true(is.na(bayesian$results$tests$asDF$p_value))
  expect_match(release_distribution_notices(bayesian), "Statistical tests: Bayesian", fixed = TRUE)
})
