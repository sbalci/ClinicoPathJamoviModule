.model_hr_ns <- function() {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  asNamespace(package)
}

.model_hr_data <- function() {
  withr::local_seed(981470)
  n <- 170L
  x <- stats::rnorm(n)
  z <- factor(sample(c("A", "B", "C"), n, TRUE))
  age <- stats::rnorm(n, 60, 8)
  time <- stats::rexp(n, .02 * exp(.85 * x + (z == "B") * .8 + (age - 62) * .02))
  censor <- stats::rexp(n, .015)
  data.frame(time = pmin(time, censor), status = as.integer(time <= censor),
             x, z, age, site = factor(sample(c("NE", "SW"), n, TRUE)))
}

test_that("adjusted text clears after a missing or unusable grouping choice, and a refused run writes none", {
  jsurv_local_engine()
  ns <- .model_hr_ns()
  d <- .model_hr_data()
  path <- withr::local_tempfile()
  make <- function(group = "z", outcome = "status") {
    opt <- ns$multisurvivalOptions$new(
      elapsedtime = "time", outcome = outcome, outcomeLevel = "1", explanatory = "z",
      contexpl = c("x", "age"), ac = TRUE, adjexplanatory = group,
      ac_summary = TRUE, showSummaries = TRUE
    )
    jsurv_engine_options(opt)
    m <- ns$multisurvivalClass$new(options = opt, data = d, datasetId = "1", analysisId = 5L)
    m$.setStatePathSource(function() path)
    m$init()
    m$postInit()
    m
  }
  panels <- c("adjustedSurvTableSummary", "adjustedMedianSummary",
              "adjustedCoxSummary", "adjustedEstimandPanel")
  html <- function(wire, keys) vapply(keys, function(k) wire[[k]]$html$content, character(1))
  good <- make()
  good$run()
  good$.save()
  outputs <- c("adjustedSurvTable", "adjustedMedianTable", "adjustedCoxTable", "plot_adj")
  baseline <- html(jsurv_engine_results(good), panels)
  expect_true(all(nchar(baseline) > 20))
  for (group in list(NULL, "site")) {
    bad <- make(group)
    expect_identical(bad$options$compProtoBuf(good$options$asProtoBuf()), "adjexplanatory")
    bad$.load()
    preview <- jsurv_engine_results(bad)
    expect_true(all(html(preview, panels) == "<div></div>"))
    # Without a grouping variable the options hide the tables. A variable outside the model is
    # only found in .run(): the tables stay, blank, with the reason.
    shown <- if (is.null(group)) c(1L, 3L) else c(0L, 2L)
    for (key in outputs) expect_true(preview[[key]]$visible %in% shown)
    bad$run()
    wire <- jsurv_engine_results(bad)
    for (key in outputs) expect_true(wire[[key]]$visible %in% shown)
    expect_true(all(html(wire, panels) == "<div></div>"))
    if (is.null(group)) {
      expect_equal(bad$results$adjustedCoxTable$rowCount, 0)
    } else for (key in setdiff(outputs, "plot_adj")) {
      table <- bad$results[[key]]
      expect_equal(table$rowCount, 1)
      expect_true(all(vapply(table$columns, function(col) identical(col$cells[[1]]$value, ""), NA)))
      expect_match(table$notes[["unavailable"]]$note, "not in the model")
    }
    expect_null(bad$results$plot_adj$state$curves)
    expect_true(nchar(wire$multivariableCoxSummary$html$content) > 20)
  }
  rejected <- make(outcome = "z")
  rejected$.load()
  keys <- c(panels, "text", "text2", "multivariableCoxSummary")
  preview <- html(jsurv_engine_results(rejected), keys)
  rejected$run(noThrow = TRUE)
  expect_true(rejected$errored)
  # The panels stay as jamovi loaded them: the refused run writes nothing.
  expect_identical(html(jsurv_engine_results(rejected), keys), preview)
  bad$.save()
  fresh <- make()
  fresh$.load()
  fresh$run()
  restored <- jsurv_engine_results(fresh)
  for (key in outputs) expect_true(restored[[key]]$visible %in% c(0L, 2L))
  expect_identical(html(restored, panels), baseline)
})

test_that("Cox HR formatting distinguishes unit scaling from aliased coefficients", {
  fit <- .model_hr_ns()$multisurvival
  d <- .model_hr_data()
  for (scale in c(.001, -.001, -.05, .0015)) {
    a <- d
    a$x <- d$x * scale
    ref <- survival::coxph(survival::Surv(time, status) ~ z + x + age, data = a)
    expected <- summary(ref)$coefficients["x", ]
    result <- fit(data = a, elapsedtime = "time", outcome = "status", outcomeLevel = "1",
                  dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
                  explanatory = "z", contexpl = c("x", "age"), ac = TRUE,
                  adjexplanatory = "z", ac_summary = TRUE, showSummaries = TRUE, combinedText = TRUE)
    tab <- result$adjustedCoxTable
    row <- which(startsWith(tab$asDF$Variable, "x "))
    expect_length(row, 1L)
    expect_equal(tab$asDF$Pvalue[row] / unname(expected["Pr(>|z|)"]), 1,
                 tolerance = 1e-8)
    expect_false(any(grepl("aliased", tab$columns[[2]]$cells[[row]]$footnotes)))
    main <- result$fittedTable$asDF
    labels <- c(tab$asDF$HR[row], main$HR_multivariable[which(main$variable == "x")],
                result$adjustedCoxSummary$content)
    expect_false(anyNA(labels))
    expect_false(any(grepl("Inf|NaN|(^|[ (,-])0[.]00([ ) ,-]|$)|[0-9]{25}", labels)))
    if (scale == -.05 || scale == .0015) {
      expect_true(all(grepl(sprintf("%.2e", exp(expected["coef"])), labels, fixed = TRUE)))
    }
    if (scale != -.05) expect_match(.native_notice_text(result), "numeric range")
    expect_match(result$multivariableCoxSummary$content, "2 out of 3")
  }
})

test_that("LASSO retains scaled coefficients and suppresses out-of-range numeric HRs", {
  jsurv_local_engine()
  ns <- .model_hr_ns()
  d <- .model_hr_data()
  model <- function(scale) {
    a <- d
    a$x <- d$x * scale
    opt <- ns$lassocoxOptions$new(
      elapsedtime = "time", outcome = "status", outcomeLevel = "1", censorLevel = "0",
      explanatory = c("z", "age", "x"), lambda = "lambda.min", nfolds = 5L,
      survival_plot = TRUE
    )
    jsurv_engine_options(opt)
    m <- ns$lassocoxClass$new(options = opt, data = a, datasetId = "1", analysisId = 6L)
    m$run()
    m
  }
  good <- model(1)
  tab <- good$results$coefficients$asDF
  expect_equal(tab$hazardRatio, exp(tab$coefficient))
  row <- which(tab$variable == "x")
  expect_length(row, 1L)
  for (scale in c(.001, -.001)) {
    extreme <- model(scale)
    out <- extreme$results$coefficients$asDF
    expect_equal(out$coefficient[row] * scale, tab$coefficient[row], tolerance = 1e-8)
    expect_equal(out$importance, tab$importance, tolerance = 1e-8)
    expect_equal(extreme$results$performance$asDF, good$results$performance$asDF)
    expect_equal(extreme$results$survival_plot$state$risk_scores,
                 good$results$survival_plot$state$risk_scores, tolerance = 1e-8)
    expect_true(is.na(out$hazardRatio[row]))
    wire <- jsurv_engine_results(extreme)
    expect_match(.native_notice_text(extreme), "numeric range")
    cell <- wire$coefficients$table$columns[[3L]]$cells[[row]]
    expect_match(as.character(cell), 's: ""', fixed = TRUE)
    expect_match(as.character(cell), "numeric range")
  }
})

test_that("Cox scale warnings leave true aliases distinct and forests label their bounds", {
  ns <- .model_hr_ns()
  d <- .model_hr_data()
  d$site[d$z == "C"] <- "NE"
  d$x <- .001 * d$x
  opt <- ns$multisurvivalOptions$new(
    elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    explanatory = c("z", "site"), contexpl = c("x", "age"),
    interactions = list(c("z", "site")), ac = TRUE, adjexplanatory = "z",
    ac_summary = TRUE, hr = TRUE
  )
  m <- ns$multisurvivalClass$new(options = opt, data = d)
  m$run()
  tab <- m$results$adjustedCoxTable
  aliased <- which(is.na(tab$asDF$Pvalue))
  expect_length(aliased, 1L)
  expect_true(any(grepl("aliased", tab$columns[[2]]$cells[[aliased]]$footnotes)))
  expect_false(grepl("Inf|NaN|NA [(]", m$results$adjustedCoxSummary$content))
  p <- m$.__enclos_env__$private
  plot <- p$.interactionForestPlot(p$.cox_model(), p$.cleandata(),
                                   ggplot2::theme_bw(), list())
  labels <- plot$scales$get_scales("y")$labels
  expect_match(unname(labels[jmvcore::toB64("x")]), ">1e+308", fixed = TRUE)
  expect_match(unname(labels[paste0(jmvcore::toB64("z"), "C:", jmvcore::toB64("site"), "SW")]), "Not estimable")
})
