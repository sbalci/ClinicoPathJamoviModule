.model_input_fun <- function(name) {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  getExportedValue(package, name)
}

.model_input_data <- function() {
  withr::local_seed(20261225)
  n <- 180L
  x <- stats::rnorm(n)
  group <- factor(sample(c("A", "B", "NA"), n, replace = TRUE))
  data.frame(
    time = stats::rexp(n, 0.03 * exp(0.55 * x + 0.6 * (group == "NA"))),
    event = stats::rbinom(n, 1, 0.74), group = group, x = x,
    test = factor(sample(c("0", "1"), n, replace = TRUE))
  )
}

test_that("multisurvival removes actual NA levels but keeps the literal NA category", {
  d <- .model_input_data()
  d$group[1:30] <- NA
  expected <- survival::coxph(survival::Surv(time, event) ~ group + x, data = d)
  d$group <- addNA(d$group)
  fit <- .model_input_fun("multisurvival")
  result <- fit(
    data = d, elapsedtime = "time", outcome = "event", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "group", contexpl = "x", ac = TRUE, adjexplanatory = "group",
    ac_summary = TRUE, calculateRiskScore = TRUE
  )
  expect_match(result$text2$content, "Number in model = 150, Missing = 30", fixed = TRUE)
  tab <- result$adjustedCoxTable$asDF
  expect_equal(sum(tab$Variable == "group: NA (vs A)"), 1)
  expect_equal(tab$Pvalue, unname(summary(expected)$coefficients[, "Pr(>|z|)"]))
  expect_equal(sum(result$riskScoreTable$asDF$n_patients), expected$n)

  stratified <- fit(
    data = d, elapsedtime = "time", outcome = "event", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    contexpl = "x", use_stratify = TRUE, stratvar = "group"
  )
  expect_match(stratified$text2$content, "Number in model = 150, Missing = 30", fixed = TRUE)
})

test_that("multisurvival rejects outcome leakage through active predictors and strata", {
  d <- .model_input_data()
  d$dx <- rep(1577836800, nrow(d))
  d$fu <- d$dx + round(d$time + 1) * 86400
  args <- list(
    data = d, elapsedtime = "time", outcome = "event", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL, contexpl = "x"
  )
  fit <- .model_input_fun("multisurvival")
  run <- function(...) do.call(fit, utils::modifyList(args, list(...), keep.null = TRUE))
  expect_error(run(use_stratify = TRUE, stratvar = "event"), "predictors or strata")
  expect_error(run(explanatory = "event"), "predictors or strata")
  expect_error(run(contexpl = c("time", "x")), "predictors or strata")
  expect_error(run(elapsedtime = "event"), "different variables")
  expect_error(run(tint = TRUE, dxdate = "dx", fudate = "dx"), "different variables")
  expect_error(
    run(tint = TRUE, dxdate = "dx", fudate = "fu", contexpl = "fu"),
    "predictors or strata"
  )
  expect_gt(run(use_stratify = FALSE, stratvar = "event")$fittedTable$rowCount, 0L)
})

test_that("multisurvival keeps epoch follow-up columns separate from internal fields", {
  d <- .model_input_data()
  d$time <- round(d$time + 1)
  d$dx <- rep(1577836800, nrow(d))
  d$fu <- d$dx + d$time * 86400
  expected <- survival::coxph(survival::Surv(time, event) ~ group + x, data = d)
  fit <- .model_input_fun("multisurvival")
  for (name in c("start", "row_names", "timetypeoutput")) {
    data <- d
    names(data)[names(data) == "fu"] <- name
    result <- do.call(fit, list(
      data = data, tint = TRUE, dxdate = "dx", fudate = name, timetypeoutput = "days",
      outcome = "event", outcomeLevel = "1", dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
      explanatory = "group", contexpl = "x", ac = TRUE, adjexplanatory = "group",
      ac_summary = TRUE
    ))
    expect_equal(result$adjustedCoxTable$asDF$Pvalue,
                 unname(summary(expected)$coefficients[, "Pr(>|z|)"]), info = name)
  }
})

test_that("an outcome cannot serve as its own diagnostic test in oddsratio", {
  d <- .model_input_data()
  d$event <- factor(d$event)
  fit <- .model_input_fun("oddsratio")
  run <- function(test, positive, enabled = TRUE) {
    do.call(fit, list(
      data = d, outcome = "event", outcomeLevel = "1", outcomeNegativeLevel = "0",
      explanatory = c("group", "x"), showNomogram = enabled,
      diagnosticPredictor = test, predictorLevel = positive,
      predictorNegativeLevel = if (positive == "1") "0" else "1"
    ))
  }
  valid <- run("test", "1")
  expect_equal(valid$diagnosticContingency$rowCount, 2L)
  expect_false(anyNA(valid$diagnosticTable$asDF$est))
  for (positive in c("0", "1")) {
    invalid <- run("event", positive)
    expect_equal(invalid$fittedTable$asDF, valid$fittedTable$asDF)
    expect_identical(as.character(invalid$diagnosticContingency$getCell(rowKey = "1", col = "outcome_positive")$value), "")
    expect_match(.native_notice_text(invalid), "different from the outcome")
    expect_identical(as.character(invalid$diagnosticTable$getCell(rowKey = "sensitivity", col = "est")$value), "")
    expect_identical(as.character(invalid$diagnosticTable$getCell(rowKey = "specificity", col = "est")$value), "")
    expect_false(is.null(invalid$plot_nomogram$state))
  }
  hidden <- run("event", "1", FALSE)
  expect_false(grepl("same as the outcome|different from the outcome", .native_notice_text(hidden)))
})

test_that("stratifying a Cox model clears previously calculated pooled risk outputs", {
  ns <- environment(.model_input_fun("multisurvival"))
  d <- .model_input_data()
  rownames(d) <- as.character(seq(3L, by = 2L, length.out = nrow(d)))
  opts <- get("multisurvivalOptions", ns, inherits = FALSE)$new(
    elapsedtime = "time", outcome = "event", outcomeLevel = "1",
    explanatory = "group", contexpl = "x", stratvar = "test",
    calculateRiskScore = TRUE, plotRiskGroups = TRUE
  )
  analysis <- get("multisurvivalClass", ns, inherits = FALSE)$new(options = opts, data = d)
  results <- analysis$results
  saved <- function(id) results[[id]]$.__enclos_env__$private$.values[[1]]
  stratify <- opts$option("use_stratify")
  analysis$run()
  scores <- saved("addRiskScore")
  groups <- saved("addRiskGroup")
  expect_true(all(is.finite(scores)))
  expect_false(anyNA(groups))
  expect_false(is.null(results$riskGroupPlot$state))

  stratify$value <- TRUE
  analysis$run()
  expect_gt(results$fittedTable$rowCount, 0L)
  expect_equal(results$riskScoreTable$rowCount, 0L)
  expect_null(results$riskGroupPlot$state)
  expect_match(.native_notice_text(analysis), "Pooled risk scores")
  expect_equal(saved("addRiskScore"), rep(NA_real_, nrow(d)))
  expect_equal(saved("addRiskGroup"), rep(NA_integer_, nrow(d)))
  expect_equal(results$addRiskScore$.__enclos_env__$private$.rowNums, as.integer(rownames(d)))

  stratify$value <- FALSE
  analysis$run()
  expect_equal(saved("addRiskScore"), scores)
  expect_equal(saved("addRiskGroup"), groups)
  expect_false(is.null(results$riskGroupPlot$state))
})

test_that("session contrasts cannot relabel reference comparisons in Cox and odds tables", {
  d <- .model_input_data()
  # The contrast suffixes 1 and 2 in contr.sum can be mistaken for level labels.
  levels(d$group) <- c("0", "1", "2")
  fit_cox <- .model_input_fun("multisurvival")
  fit_or <- .model_input_fun("oddsratio")
  cox <- function(data) fit_cox(
    data = data, elapsedtime = "time", outcome = "event", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "group", contexpl = "x", ac = TRUE, adjexplanatory = "group",
    ac_summary = TRUE
  )
  odds <- function(data) fit_or(
    data = data, outcome = "test", outcomeLevel = "1", outcomeNegativeLevel = "0",
    predictorLevel = NULL, predictorNegativeLevel = NULL,
    explanatory = c("group", "x")
  )

  withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
  expected_cox <- survival::coxph(survival::Surv(time, event) ~ group + x, data = d)
  expected_p <- unname(summary(expected_cox)$coefficients[, "Pr(>|z|)"])
  expected_or <- exp(stats::coef(stats::glm(test ~ group + x, data = d,
                                           family = stats::binomial()))[-1L])
  baseline_cox <- cox(d)$fittedTable$asDF
  baseline_or <- odds(d)$fittedTable$asDF
  expect_equal(baseline_or$multi_or[-1L], unname(expected_or), tolerance = 1e-6)

  withr::local_options(contrasts = c("contr.sum", "contr.poly"))
  original <- getOption("contrasts")
  for (explicit in c(FALSE, TRUE)) {
    if (explicit) attr(d$group, "contrasts") <- stats::contr.sum(3)
    m <- cox(d)
    expect_identical(getOption("contrasts"), original)
    expect_equal(m$fittedTable$asDF, baseline_cox)
    expect_equal(m$adjustedCoxTable$asDF$Pvalue, expected_p)
    expect_equal(odds(d)$fittedTable$asDF, baseline_or)
    expect_identical(getOption("contrasts"), original)
  }
})

test_that("an invalid diagnostic comparison explains the missing table", {
  d <- .model_input_data()
  d$event <- factor(d$event)
  fit <- .model_input_fun("oddsratio")
  run <- function(pos = "1", neg = "0", diagnostic = "test") {
    do.call(fit, list(
      data = d, outcome = "event", outcomeLevel = "1", outcomeNegativeLevel = "0",
      explanatory = "x", showNomogram = TRUE, diagnosticPredictor = diagnostic,
      predictorLevel = pos, predictorNegativeLevel = neg
    ))
  }
  note <- function(result) {
    notes <- result$diagnosticContingency$notes
    paste(vapply(notes, function(n) n$note, character(1)), collapse = " ")
  }
  expect_match(note(run(pos = NULL)), "Select the Diagnostic Predictor")
  invalid <- list(run(pos = "absent"), run(neg = "absent"), run(pos = "0"),
                  run(diagnostic = NULL))
  reasons <- c("positive predictor level", "negative predictor level",
               "must be different", "valid paired")
  for (i in seq_along(invalid)) {
    result <- invalid[[i]]
    expect_identical(as.character(result$diagnosticContingency$getCell(rowKey = "1", col = "outcome_positive")$value), "")
    expect_match(note(result), reasons[i])
    expect_false(grepl("Select the Diagnostic Predictor", note(result)))
    expect_gt(result$fittedTable$rowCount, 0L)
  }
  valid <- run()
  expect_equal(valid$diagnosticContingency$rowCount, 2L)
  expect_false(grepl("Select the Diagnostic Predictor", note(valid)))
})

test_that("ordinary forest failures display a message on every render", {
  d <- .model_input_data()
  fit <- .model_input_fun("oddsratio")
  result <- fit(
    data = d, outcome = "test", outcomeLevel = "1", outcomeNegativeLevel = "0",
    explanatory = c("group", "x"), predictorLevel = NULL, predictorNegativeLevel = NULL
  )
  im <- result$plot
  draw <- im$analysis$.__enclos_env__$private$.plot
  warning_text <- .native_notice_text(result)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  testthat::local_mocked_bindings(
    or_plot = function(...) stop("Simulated forest failure"), .package = "finalfit"
  )
  for (i in 1:2) {
    grid::grid.newpage()
    expect_true(draw(im, ggplot2::theme_bw(), list()))
    names <- grid::grid.ls(print = FALSE)$name
    text <- vapply(names, function(n) paste(grid::grid.get(n)$label, collapse = " "), "")
    expect_match(paste(text, collapse = " "), "forest plot could not be drawn")
    expect_identical(.native_notice_text(result), warning_text)
  }
})
