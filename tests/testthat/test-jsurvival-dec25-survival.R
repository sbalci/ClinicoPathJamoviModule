dec25_km_fn <- function(name) {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  stopifnot(length(package) == 1L, !is.na(package), nzchar(package))
  get(name, envir = asNamespace(package), inherits = FALSE)
}

dec25_km_data <- function() {
  set.seed(36)
  data.frame(
    t = sample(1:10, 140, TRUE), g = factor(sample(c("A", "B"), 140, TRUE)),
    x = rnorm(140), s = factor(sample(0:1, 140, TRUE))
  )
}

dec25_km_run <- function(d, analysis = "survival", ...) {
  terms <- switch(analysis, survival = list(explanatory = "g"),
                  survivalcont = list(contexpl = "x"), list())
  do.call(dec25_km_fn(analysis), c(list(
    data = d, elapsedtime = "t", outcome = "s", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL, showSummaries = TRUE
  ), terms, list(...)))
}

test_that("a competing-risk median withheld at the last event is distinguished from no crossing", {
  d <- data.frame(
    t = rep(1:10, 3), g = factor(rep(c("A", "B", "C"), each = 10)),
    s = factor(c(
      rep("Event", 4), rep("Competing", 4), "Censored", "Event",
      rep("Event", 3), rep("Competing", 5), rep("Censored", 2),
      rep("Event", 5), rep("Competing", 3), rep("Censored", 2)
    ), levels = c("Censored", "Event", "Competing"))
  )
  res <- dec25_km_fn("survival")(
    data = d, elapsedtime = "t", explanatory = "g", outcome = "s", outcomeLevel = "Event",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL, cutp = "9,10", showSummaries = TRUE
  )
  cif <- res$cifTable$asDF
  # At t=9, 20% remain event-free. The last event adds 20 percentage points.
  expect_equal(cif$estimate[cif$group == "A" & cif$cause == "Event of interest"], c(.4, .6))
  expect_equal(res$medianTable$asDF$median, c(NA_real_, NA_real_, 5))
  notes <- res$medianTable$getCell(rowNo = 1, "median")$footnotes
  expect_true(any(grepl("final observation", notes, fixed = TRUE)))
  expect_false(any(grepl("did not reach", notes, fixed = TRUE)))
  for (panel in c("medianSummary", "clinicalInterpretationExplanation",
                  "copyReadySentencesExplanation")) {
    txt <- paste(res[[panel]]$content, collapse = " ")
    expect_match(txt, "A group[^.]*final observation")
    expect_match(txt, "(B group|g is B)[^.]*did not reach 50%")
    expect_match(txt, "(C group|g is C)[^.]*reached 50% at 5")
  }
})

test_that("age standardization needs person-time in every age band with events", {
  d <- dec25_km_data()
  d$age <- rep(c(40, 55), 70)
  for (method in c("direct", "indirect")) {
    rates <- function(df) dec25_km_run(
      df, age_adjustment = TRUE, age_variable = "age", age_standardization = TRUE,
      age_standardization_method = method
    )$ageStandardizationTable
    for (times in list(rep(0, nrow(d)), ifelse(d$age == 40, 0, d$t))) {
      tab <- rates(transform(d, t = times))
      # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): known rows stay, their cells are blank
      expect_true(all(is.na(tab$asDF[-1])))
      expect_true("support" %in% names(tab$notes))
    }
    expect_true(all(is.finite(rates(d)$asDF$smr)))
  }
})

test_that("calibration cannot use the survival time via the spline predictor", {
  d <- dec25_km_data()
  res <- dec25_km_run(d, calibration_curves = TRUE, rcs_analysis = TRUE, rcs_variable = "t")
  expect_true(all(is.na(res$calibrationTable$asDF$value)))
  expect_true(all(is.na(res$calibrationGroupTable$asDF[-1])))
  expect_true("unavailable" %in% names(res$calibrationGroupTable$notes))
  expect_null(res$calibrationPlot$state)
  expect_true("unavailable" %in% names(res$calibrationTable$notes))
  expect_equal(nrow(res$coxTable$asDF), 2L)
  ok <- dec25_km_run(d, calibration_curves = TRUE, rcs_analysis = TRUE, rcs_variable = "x")
  ref <- survival::coxph(survival::Surv(t, s == "1") ~ g + x, data = d)
  expect_equal(ok$calibrationTable$asDF$value[4], unname(summary(ref)$concordance[1]))
})

test_that("a stratified continuous model cannot condition on its outcome", {
  d <- dec25_km_data()
  fit <- function(v) dec25_km_run(
    d, "survivalcont", stratified_cox = TRUE, strata_variable = v
  )
  res <- fit("s")
  # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): known rows stay, their cells are blank
  expect_true(all(is.na(res$stratifiedCoxTable$asDF$hr)))
  expect_true("duplicate_role" %in% names(res$stratifiedCoxTable$notes))
  expect_equal(nrow(res$coxTable$asDF), 1L)
  strata <- survival::strata
  ref <- survival::coxph(survival::Surv(t, s == "1") ~ x + strata(g), data = d)
  expect_equal(fit("g")$stratifiedCoxTable$asDF$hr, unname(exp(stats::coef(ref))))
})

test_that("a default RMST horizon of zero is disclosed and a supported custom horizon works", {
  d <- dec25_km_data()
  d$t[d$t < 9] <- 0
  stopifnot(unname(stats::quantile(d$t, .75)) == 0)
  for (analysis in c("survival", "survivalcont")) {
    res <- dec25_km_run(d, analysis, rmst_analysis = TRUE)
    expect_true(all(is.na(res$rmstTable$asDF$rmst)))
    expect_true("support" %in% names(res$rmstTable$notes))
    expect_false(nzchar(paste(res$rmstSummary$content, collapse = "")))
    custom <- dec25_km_run(d, analysis, rmst_analysis = TRUE, rmst_tau = 4)
    tab <- custom$rmstTable$asDF
    for (i in seq_len(nrow(tab))) {
      a <- if (analysis == "survival") d[d$g == tab$group[i], ] else d
      expect_equal(tab$rmst[i], 4 * (1 - mean(a$t == 0 & a$s == "1")))
    }
  }
})

test_that("short person-time intervals retain their denominators and endpoints", {
  d <- dec25_km_data()
  d$t <- d$t / 1e6
  for (analysis in c("survival", "survivalcont", "singlearm")) {
    res <- dec25_km_run(d, analysis, person_time = TRUE, time_intervals = "0.000003,0.000005")
    tab <- res$personTimeTable$asDF
    expect_equal(tab$person_time[1], sum(d$t))
    expect_true(all(tab$person_time > 0))
    expect_equal(tab$rate, 100 * tab$events / tab$person_time)
    expect_equal(length(unique(tail(tab$interval, 3))), 3L)
    expect_false(grepl("Total follow-up time: <b>0 months", res$personTimeSummary$content))
  }
})

test_that("internal date and unit names never replace source dates or analysis units", {
  d <- dec25_km_data()
  d$dx <- 1609459200
  for (analysis in c("survival", "singlearm", "survivalcont")) {
    terms <- switch(analysis, survival = list(explanatory = "g"),
                    survivalcont = list(contexpl = "x"), list())
    for (v in c("start", "timetypeoutput", "row_names")) {
      dates <- d
      dates[[v]] <- d$dx + 86400 * d$t
      fit <- do.call(dec25_km_fn(analysis), c(list(
        data = dates, tint = TRUE, dxdate = "dx", fudate = v, timetypeoutput = "days",
        outcome = "s", outcomeLevel = "1", dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
        person_time = TRUE
      ), terms))
      expect_equal(fit$personTimeTable$asDF$person_time[1], sum(d$t),
                   info = paste(analysis, v))
    }
  }
})

test_that("a divergent calibration model cannot grade apparent performance", {
  set.seed(30)
  d <- data.frame(
    g = factor(rep(c("A", "B"), each = 40)), t = c(sample(1:40), sample(1:40)),
    s = factor(c(rep(1:0, 20), rep(0, 40)))
  )
  res <- dec25_km_run(d, calibration_curves = TRUE)
  expect_true(all(is.na(res$calibrationTable$asDF$value)))
  expect_true("unavailable" %in% names(res$calibrationTable$notes))
  expect_true(all(is.na(res$calibrationGroupTable$asDF[-1])))
  expect_true("unavailable" %in% names(res$calibrationGroupTable$notes))
  expect_null(res$calibrationPlot$state)
})

test_that("a negative RMST horizon cannot silently select the automatic default", {
  res <- dec25_km_run(dec25_km_data(), rmst_analysis = TRUE, rmst_tau = -1)
  expect_true(all(is.na(res$rmstTable$asDF$rmst)))
  expect_true("support" %in% names(res$rmstTable$notes))
  expect_false("tau_default" %in% names(res$rmstTable$notes))
})

test_that("heavy censoring prompts one caution without recommending endpoint switching", {
  set.seed(871)
  d <- data.frame(
    t = rexp(250, 0.05), x = rnorm(250), s = factor(rep(c(1, rep(0, 11)), length.out = 250))
  )
  r <- dec25_km_run(d, "survivalcont", findcut = FALSE)
  expect_match(r$strongWarnings$content, "High Censoring Rate")
  expect_false(grepl("alternative endpoints", r$strongWarnings$content, fixed = TRUE))
  expect_false(any(grepl("Low event rate", r$clinicalWarnings$content, fixed = TRUE)))
})

test_that("marker teaching text distinguishes survival probabilities from hazards", {
  set.seed(20261225)
  d <- data.frame(t = rexp(150, 0.05), x = rnorm(150), s = factor(rep(c(1, 1, 0), 50)))
  res <- dec25_km_run(
    d, "survivalcont", findcut = TRUE, sc = TRUE,
    residual_diagnostics = TRUE, showExplanations = TRUE
  )
  expect_match(res$survivalPlotsExplanation$content, "Ordinary survival curves cannot establish")
  expect_match(res$survivalPlotsExplanation$content, "log-log plot")
  expect_match(res$coxRegressionExplanation$content, "Lower estimated hazard")
  expect_match(res$residualDiagnosticsExplanation$content, "Transformed martingale residuals")
  expect_false(grepl("protective|absolute benefit|does not affect survival",
                     res$coxRegressionExplanation$content, ignore.case = TRUE))
})
