# Results must agree with the selected comparison, cohort and Cox model.
grouped_identity_fn <- function(name) {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  stopifnot(length(package) == 1L, !is.na(package), nzchar(package))
  get(name, envir = asNamespace(package), inherits = FALSE)
}

grouped_identity_pw <- function(d, test = "logrank") {
  grouped_identity_fn("survival")(
    data = d, elapsedtime = "t", outcome = "s", outcomeLevel = "1", explanatory = "g",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL, pw = TRUE, showSummaries = TRUE,
    weightedLogRank = TRUE, survivalTestType = test, padjustmethod = "holm"
  )
}

grouped_identity_pairs <- function() {
  data.frame(t = c(2:21, 6:25, rep(1, 20)),
             s = factor(c(rep(1, 40), rep(0, 20))),
             g = factor(rep(c("A", "B", "C"), each = 20)))
}

test_that("Holm adjustment excludes pairs with no shared risk set at event times", {
  d <- grouped_identity_pairs()
  ab <- droplevels(d[d$g != "C", ])
  weights <- c(logrank = 0, fh_rho0_5 = .5, fh_rho1 = 1)
  for (test in names(weights)) {
    fit <- grouped_identity_pw(d, test)
    tab <- fit$pairwiseTable$asDF
    ref <- survival::survdiff(survival::Surv(t, s == "1") ~ g, ab, rho = weights[[test]])
    expect_equal(sum(is.na(tab$value)), 2L)
    expect_equal(tab$value[tab$rowname == "B"], stats::pchisq(ref$chisq, 1, lower.tail = FALSE))
    expect_match(paste(fit$pairwiseSummary$content, collapse = " "), "could not be tested")
    expect_true(any(grepl("excluded", vapply(fit$pairwiseTable$notes, function(x) x$note, ""))))
  }
  # C still has no deaths, but now remains under observation during events.
  d$t[d$g == "C"] <- 30
  tab <- grouped_identity_pw(d)$pairwiseTable$asDF
  raw <- vapply(seq_len(nrow(tab)), function(i) {
    both <- droplevels(d[d$g %in% c(tab$rowname[i], tab$name[i]), ])
    fit <- survival::survdiff(survival::Surv(t, s == "1") ~ g, both)
    stats::pchisq(fit$chisq, 1, lower.tail = FALSE)
  }, numeric(1))
  expect_equal(tab$value, stats::p.adjust(raw, "holm"))
})

test_that("a singular pair leaves descriptive results intact", {
  d <- droplevels(grouped_identity_pairs()[1:40, ])
  d$t <- 12
  r <- grouped_identity_pw(d)
  expect_equal(r$medianTable$asDF$median, c(12, 12))
  expect_true(is.na(r$pairwiseTable$asDF$value[1]))
  expect_match(paste(r$pairwiseSummary$content, collapse = " "), "could not be tested")
})

test_that("group labels cannot collide with temporary names or lose a literal prefix", {
  d <- droplevels(grouped_identity_pairs()[1:40, ])
  levels(d$g) <- c("g=I", "I")
  r <- grouped_identity_pw(d)
  expect_equal(as.character(r$medianTable$asDF$factor), levels(d$g))
  expect_match(r$copyReadySentencesExplanation$content, "g=I group was 11.5", fixed = TRUE)
  levels(d$g) <- c("rowname", "B")
  tab <- grouped_identity_pw(d)$pairwiseTable$asDF
  expect_equal(tab$name, "rowname")
  expect_equal(tab$value, 0.03034133, tolerance = 1e-6)
})

grouped_identity_data <- function() {
  set.seed(10835)
  n <- 320
  g <- factor(sample(c("A", "B"), n, TRUE))
  age <- rnorm(n, 60, 8)
  stratum <- factor(sample(c("left", "right"), n, TRUE))
  time <- rexp(n, .025 * exp(.6 * (g == "B") + .16 * (age - 60) + 1.25 * (stratum == "left")))
  censor <- rexp(n, .012)
  data.frame("Time obs" = pmin(time, censor), "Death status" = as.integer(time <= censor),
             Group = g, age = age, strat = stratum, check.names = FALSE)
}

grouped_identity_fit <- function(d, column, ...) {
  do.call(grouped_identity_fn("survival"), list(
    data = d, elapsedtime = "Time obs", outcome = "Death status", outcomeLevel = "1",
    explanatory = "Group", dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    bootstrapValidation = TRUE, bootstrapValN = 50, seed = 42, showSummaries = TRUE,
    stratified_cox = TRUE, strata_variable = column, ...
  ))
}

test_that("stratified diagnostics do not silently fall back to unstratified models", {
  d <- grouped_identity_data()
  d$same <- factor("one")
  for (v in list(NULL, "same")) {
    r <- grouped_identity_fit(d, v, age_adjustment = TRUE, age_variable = "age",
                              age_time_scale = TRUE, calibration_curves = TRUE,
                              rcs_analysis = TRUE, rcs_variable = "age")
    for (id in c("bootstrapValidationTable", "coxTable", "ageAdjustedCoxTable",
                 "ageTimeScaleTable", "calibrationTable", "rcsTestTable")) {
      expect_true(any(names(r[[id]]$notes) %in% c("strata_required", "constant_strata")),
                  info = id)
    }
    expect_true(all(is.na(r$bootstrapValidationTable$asDF$corrected)))
    # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): known rows stay, their cells are blank
    expect_true(all(r$ageAdjustedCoxTable$asDF$hr_unadjusted %in% c("", NA)))
    expect_true(all(is.na(r$calibrationGroupTable$asDF[-1])))
    expect_null(r$rcsPlot$state)
  }
  d$strat[10:320] <- NA
  low <- grouped_identity_fit(d, "strat")$bootstrapValidationTable
  expect_true(all(is.na(low$asDF$corrected)))
  expect_match(low$notes$warning$note, "9 events")
})

test_that("stratum names preserve the cohort and bootstrap scope after cleaning", {
  d <- grouped_identity_data()
  strata <- survival::strata
  fit <- survival::coxph(survival::Surv(`Time obs`, `Death status`) ~ Group + strata(strat), d)
  ref <- grouped_identity_fit(d, "strat", age_adjustment = TRUE, age_variable = "age")
  hr <- sprintf("%.2f", unname(exp(stats::coef(fit))))
  expect_true(startsWith(ref$coxTable$asDF$HR_univariable[2], hr))
  expect_equal(ref$bootstrapValidationTable$asDF$apparent[1],
               round(unname(summary(fit)$concordance[1]), 4))
  for (v in c("group", "death_status", "time_obs", "source_row_index")) {
    dd <- d
    names(dd)[names(dd) == "strat"] <- v
    r <- grouped_identity_fit(dd, v, age_adjustment = TRUE, age_variable = "age")
    expect_equal(r$coxTable$asDF, ref$coxTable$asDF)
    expect_equal(r$ageAdjustedCoxTable$asDF, ref$ageAdjustedCoxTable$asDF)
    expect_equal(r$bootstrapValidationTable$asDF, ref$bootstrapValidationTable$asDF)
    expect_match(r$bootstrapValidationTable$notes$strata$note, v, fixed = TRUE)
  }
  expect_match(ref$bootstrapValidationTable$notes$model$note, "age adjustment")
  expect_match(ref$bootstrapValidationExplanation$content, "age adjustment")
})

test_that("a saved stratified bootstrap clears and recovers across invalid selections", {
  jsurv_local_engine()
  path <- tempfile()
  d <- grouped_identity_data()
  d$same <- factor("one")
  run <- function(column, load = TRUE) {
    options <- grouped_identity_fn("survivalOptions")$new(
      elapsedtime = "Time obs", outcome = "Death status", outcomeLevel = "1",
      explanatory = "Group", stratified_cox = TRUE, strata_variable = column,
      bootstrapValidation = TRUE, bootstrapValN = 50L, seed = 42, showSummaries = TRUE
    )
    jsurv_engine_options(options)
    model <- grouped_identity_fn("survivalClass")$new(
      options = options, data = d, analysisId = 2L, datasetId = "test"
    )
    model$.setStatePathSource(function() path)
    model$init()
    model$postInit()
    if (load) model$.load()
    model$run()
    model$.save()
    model$results
  }
  good <- run("strat", FALSE)
  bad <- run("same")
  expect_true(all(is.na(bad$bootstrapValidationTable$asDF$apparent)))
  expect_false("interpretation" %in% names(bad$bootstrapValidationTable$notes))
  expect_false(grepl("C-index", bad$bootstrapValidationExplanation$content))
  back <- run("strat")
  expect_equal(back$bootstrapValidationTable$asDF, good$bootstrapValidationTable$asDF)
  expect_false("constant_strata" %in% names(back$bootstrapValidationTable$notes))
  expect_equal(back$bootstrapValidationExplanation$content, good$bootstrapValidationExplanation$content)
})

test_that("age and spline sources cannot overwrite a different cleaned group column", {
  d <- grouped_identity_data()
  names(d)[names(d) == "age"] <- "group"
  strata <- survival::strata
  ref <- survival::coxph(
    survival::Surv(`Time obs`, `Death status`) ~ Group + group + strata(strat), d
  )
  for (role in c("age", "spline")) {
    age <- role == "age"
    r <- grouped_identity_fn("survival")(
      data = d, elapsedtime = "Time obs", outcome = "Death status", outcomeLevel = "1",
      explanatory = "Group", dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
      stratified_cox = TRUE, strata_variable = "strat", age_adjustment = age,
      age_variable = "group", rcs_analysis = !age, rcs_variable = "group",
      calibration_curves = TRUE
    )
    expect_equal(r$calibrationTable$asDF$value[4], unname(summary(ref)$concordance[1]))
    if (age) {
      tab <- r$ageAdjustedCoxTable$asDF
      expect_equal(tab$variable, c("Group", "group"))
      expect_equal(tab$levels[1], "B")
      expect_true(all(startsWith(tab$hr_age_adjusted, sprintf("%.2f", exp(stats::coef(ref))))))
    } else {
      expect_equal(r$rcsTestTable$asDF$loglik[1], ref$loglik[2])
      expect_equal(r$rcsPlot$state$var_name, "group")
    }
  }
})
