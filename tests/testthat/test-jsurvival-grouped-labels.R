grouped_label_fn <- function(name) {
  desc <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(desc)) {
    read.dcf(desc, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  get(name, envir = asNamespace(package), inherits = FALSE)
}

grouped_label_data <- function() {
  set.seed(1)
  data.frame(time = rexp(100, 0.05), status = rbinom(100, 1, 0.5),
             grp = factor(rep(c("A", "B"), each = 50)), age = rep(c(36, 57), 50))
}

test_that("unstable slopes are distinguished from failed estimation", {
  # For one binary predictor each bootstrap slope is beta_original / beta_boot.
  # Here 46 slopes are retained and their standard deviation exceeds 2.
  res <- grouped_label_fn("survival")(
    data = grouped_label_data(), elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    explanatory = "grp", dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    bootstrapValidation = TRUE, bootstrapValN = 50, seed = 42, showSummaries = TRUE
  )
  tab <- res$bootstrapValidationTable
  expect_gte(tab$asDF$n_bootstrap[3], 10)
  expect_true(is.na(tab$asDF$corrected[3]))
  notes <- paste(tab$notes$slope_unstable$note, tab$notes$interpretation$note)
  for (text in list(notes, res$bootstrapValidationExplanation$content)) {
    expect_match(text, "slopes varied widely")
    expect_false(grepl("could not be estimated", text, fixed = TRUE))
  }
})

test_that("time units and log-log axes survive translation and landmarks", {
  # Keep this test independent of which locales are installed on the test host.
  tr <- function(text, n = 1) {
    if (!is.character(text) || length(text) != 1L) return(text)
    switch(text, "months" = "ay", "years" = "yıl",
           "Time ({unit})" = "Zaman ({unit})",
           "Time ({unit}) from landmark" = "Zaman ({unit}), landmark'tan itibaren",
           "log(Time) ({unit})" = "log(Zaman) ({unit})",
           "log(Time) ({unit}) from landmark" = "log(Zaman) ({unit}), landmark'tan itibaren",
           "log(-log(Survival))" = "log(-log(Sağkalım))", text)
  }
  opts <- grouped_label_fn("survivalOptions")$new(
    elapsedtime = "time", outcome = "status", outcomeLevel = "1", explanatory = "grp",
    loglog = TRUE, timetypeoutput = "months", age_adjustment = TRUE,
    age_variable = "age", age_time_scale = TRUE, age_stratified_cox = TRUE,
    age_group_cutpoints = "50", age_standardization = TRUE,
    age_standardization_method = "direct", adjusted_curves = TRUE
  )
  opts$.__enclos_env__$private$.translator <- list(translate = tr)
  model <- grouped_label_fn("survivalClass")$new(options = opts, data = grouped_label_data())
  model$run()
  res <- model$results
  expect_match(res$ageStandardizationTable$notes$directrate$note, "person-ay", fixed = TRUE)
  expect_match(res$adjustedCurvesPlot$state$caption, "[0-9] ay,")
  expect_match(res$ageTimeScaleInterpretation$content, " yıl</p>", fixed = TRUE)
  priv <- model$.__enclos_env__$private
  plot_labels <- function() {
    renderer <- priv$.plot7
    labels <- NULL
    capture <- function(plot) labels <<- plot$labels
    environment(renderer) <- list2env(list(print = capture), parent = environment(renderer))
    renderer(res$plot7, ggtheme = ggplot2::theme_classic(), theme = list())
    labels
  }
  expect_identical(plot_labels()$x, "log(Zaman) (ay)")
  expect_identical(plot_labels()$y, "log(-log(Sağkalım))")
  opts$.__enclos_env__$private$.translator <- list(translate = function(text, n = 1) text)
  expect_identical(plot_labels()$x, "log(Time) (months)")
  expect_identical(plot_labels()$y, "log(-log(Survival))")
  landmark <- opts$option("uselandmark")
  landmark$value <- TRUE
  expect_identical(plot_labels()$x, "log(Time) (months) from landmark")
  opts$.__enclos_env__$private$.translator <- list(translate = tr)
  expect_identical(plot_labels()$x, "log(Zaman) (ay), landmark'tan itibaren")
})
