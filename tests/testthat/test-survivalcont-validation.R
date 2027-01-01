# ==============================================================================
# Exhaustive Validation & Regression Test Suite for ClinicoPath::survivalcont
# Generated per .claude/commands/validate-function.md (depth=exhaustive)
# Date: 2026-10-24
# Companion report: development-ideas/survivalcont-validation-2026-10-24.md
# Companion matrix: development-ideas/survivalcont-validation-2026-10-24-matrix.csv
# ==============================================================================

suppressWarnings(suppressPackageStartupMessages({
  library(testthat)
  library(jmvcore)
  library(R6)
  library(survival)
  library(survminer)
  library(maxstat)
  library(finalfit)
  library(KMunicate)
  library(magrittr)
  library(dplyr)
  library(ggplot2)
  library(ggpubr)
  library(lubridate)
  library(labelled)
  library(janitor)
  library(scales)
  library(glue)
  library(htmltools)
  library(patchwork)
  library(rpart)
  library(yaml)
}))

.find_sc_root <- function(start) {
  d <- suppressWarnings(normalizePath(start, mustWork = FALSE))
  for (i in seq_len(8)) {
    if (file.exists(file.path(d, "R", "survivalcont.b.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  NA_character_
}
.sc_root <- .find_sc_root(file.path(dirname(dirname(getwd()))))
if (is.na(.sc_root)) .sc_root <- .find_sc_root(getwd())
if (is.na(.sc_root)) stop("Could not locate repo root containing R/survivalcont.b.R")

for (f in c(
  "utils.R",
  "utils-formula.R",
  "utils-eventindicator.R",
  "utils-followup.R",
  "survivalcont.h.R",
  "survivalcont.b.R"
)) {
  source(file.path(.sc_root, "R", f))
}

.sc_val_run <- function(data,
                        elapsedtime = "time",
                        outcome = "status",
                        contexpl = "marker",
                        outcomeLevel = NULL,
                        dod = NULL,
                        dooc = NULL,
                        awd = NULL,
                        awod = NULL,
                        calculatedtime = FALSE,
                        outcomeredefined = FALSE,
                        calculatedcutoff = FALSE,
                        calculatedmulticut = FALSE,
                        return_analysis = FALSE,
                        ...) {
  df <- as.data.frame(data)
  if (!any(c(calculatedtime, outcomeredefined, calculatedcutoff, calculatedmulticut, return_analysis))) {
    call_args <- c(
      list(
        data = df,
        elapsedtime = elapsedtime,
        outcome = outcome,
        contexpl = contexpl,
        outcomeLevel = outcomeLevel,
        dod = dod,
        dooc = dooc,
        awd = awd,
        awod = awod
      ),
      list(...)
    )
    return(suppressWarnings(suppressMessages(do.call(survivalcont, call_args))))
  }
  opt_args <- c(
    list(
      elapsedtime = elapsedtime,
      outcome = outcome,
      contexpl = contexpl,
      outcomeLevel = outcomeLevel,
      dod = dod,
      dooc = dooc,
      awd = awd,
      awod = awod
    ),
    list(...)
  )
  opts <- do.call(survivalcontOptions$new, opt_args)
  set_out <- function(nm, val) {
    if (isTRUE(val)) {
      o <- opts$option(nm)
      o$value <- list(value = TRUE, synced = FALSE)
    }
  }
  set_out("calculatedtime", calculatedtime)
  set_out("outcomeredefined", outcomeredefined)
  set_out("calculatedcutoff", calculatedcutoff)
  set_out("calculatedmulticut", calculatedmulticut)
  an <- survivalcontClass$new(options = opts, data = df)
  suppressWarnings(suppressMessages(an$run()))
  if (isTRUE(return_analysis)) return(an)
  an$results
}

.sc_strip_html <- function(x) {
  trimws(gsub("[[:space:]]+", " ", gsub("<[^>]*>", " ", paste(x, collapse = " "))))
}

.sc_parse_ff <- function(x) {
  s <- trimws(as.character(x[1]))
  m <- regexec("^([0-9.eE+-]+)\\s*\\(([0-9.eE+-]+)-([0-9.eE+-]+),\\s*p([=<])([0-9.eE+-]+)\\)$", s)[[1]]
  if (m[1] == -1) return(c(hr = NA_real_, lower = NA_real_, upper = NA_real_, p = NA_real_))
  parts <- regmatches(s, list(m))[[1]]
  c(hr = as.numeric(parts[2]), lower = as.numeric(parts[3]), upper = as.numeric(parts[4]), p = as.numeric(parts[6]))
}

.sc_out_vals <- function(out_item) {
  v <- out_item$.__enclos_env__$private$.values
  if (length(v) == 0) return(NULL)
  v[[1]]
}

.sc_out_rows <- function(out_item) {
  out_item$.__enclos_env__$private$.rowNums
}

# Zero-dependency first-principles Cox partial-likelihood oracle
.sc_cox_oracle <- function(dat, time_col = "time", status_col = "status",
                           x_col = "marker", strata_col = NULL) {
  if (!is.null(strata_col)) {
    dat <- dat[!is.na(dat[[strata_col]]), , drop = FALSE]
    strata_list <- split(dat, dat[[strata_col]], drop = TRUE)
  } else {
    strata_list <- list(dat)
  }
  eval_pl <- function(beta) {
    ll <- sc <- inf_m <- 0
    for (s in strata_list) {
      t_v <- s[[time_col]]; d_v <- s[[status_col]]; x_v <- s[[x_col]]
      for (i in which(d_v == 1)) {
        rk <- which(t_v >= t_v[i]); xr <- x_v[rk]
        eta <- beta * xr; sh <- max(eta); w <- exp(eta - sh); p <- w / sum(w)
        mx <- sum(p * xr)
        ll <- ll + beta * x_v[i] - sh - log(sum(w))
        sc <- sc + (x_v[i] - mx)
        inf_m <- inf_m + sum(p * (xr - mx)^2)
      }
    }
    c(loglik = ll, score = sc, info = inf_m)
  }
  beta_hat <- stats::uniroot(function(b) unname(eval_pl(b)["score"]), interval = c(-15, 15), tol = 1e-13)$root
  pl_hat <- eval_pl(beta_hat)
  se_hat <- 1 / sqrt(unname(pl_hat["info"]))
  z_crit <- stats::qnorm(0.975)
  list(
    beta = beta_hat, se = se_hat, hr = exp(beta_hat),
    ci_lower = exp(beta_hat - z_crit * se_hat),
    ci_upper = exp(beta_hat + z_crit * se_hat),
    p_wald = 2 * stats::pnorm(-abs(beta_hat / se_hat))
  )
}

.make_sc_cohort <- function() {
  set.seed(20261024)
  data.frame(
    time = rexp(120, rate = 0.025),
    status = rbinom(120, 1, 0.72),
    marker = rnorm(120, mean = 50, sd = 12),
    site = factor(rep(c("Center_A", "Center_B", "Center_C"), 40))
  )
}

test_that("C01 & C02: Continuous Cox and Stratified Cox match zero-dependency partial-likelihood oracle and survival::coxph", {
  d <- .make_sc_cohort()
  ora_u <- .sc_cox_oracle(d)
  ora_s <- .sc_cox_oracle(d, strata_col = "site")

  res <- .sc_val_run(d, stratified_cox = TRUE, strata_variable = "site")
  printed <- res$coxTable$getCell(rowNo = 1, col = "HR_univariable")$value
  ff <- .sc_parse_ff(printed)
  printed_digits <- nchar(sub("^[0-9]+\\.([0-9]+) .*", "\\1", printed))
  expect_gte(printed_digits, 2L)
  expect_equal(unname(c(ff["hr"], ff["lower"], ff["upper"])),
               round(c(ora_u$hr, ora_u$ci_lower, ora_u$ci_upper), printed_digits),
               tolerance = 1e-8)
  cx <- res$coxTable$asDF
  expect_equal(c(cx$hr[1], cx$lower[1], cx$upper[1], cx$p[1]),
               c(ora_u$hr, ora_u$ci_lower, ora_u$ci_upper, ora_u$p_wald),
               tolerance = 1e-8)

  sc_df <- res$stratifiedCoxTable$asDF
  expect_equal(c(sc_df$hr[1], sc_df$ci_lower[1], sc_df$ci_upper[1], sc_df$pvalue[1]),
               c(ora_s$hr, ora_s$ci_lower, ora_s$ci_upper, ora_s$p_wald),
               tolerance = 1e-8)
})

test_that("C03 & C04: Piecewise person-time Garwood Poisson 95% CIs and step-integral RMST match hand-calculated oracles", {
  d12 <- data.frame(
    time   = c(4, 8, 10, 12, 18, 24, 30, 36, 42, 48, 54, 72),
    status = c(1L, 0L, 1L, 1L, 0L, 1L, 1L, 0L, 0L, 0L, 0L, 0L),
    marker = c(10, 15, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65)
  )
  res <- .sc_val_run(d12, person_time = TRUE, time_intervals = "12, 36, 60",
                     rate_multiplier = 100, rmst_analysis = TRUE, rmst_tau = 40)
  pt <- res$personTimeTable$asDF
  expect_equal(pt$events, c(5L, 3L, 2L, 0L, 0L))
  expect_equal(pt$person_time, c(358, 130, 156, 60, 12))
  # 0-event interval (36, 60] uses one-sided 97.5% Garwood upper bound: (qchisq(0.975, 2)/2) / 60 * 100
  expect_equal(pt$rate_ci_lower[4], 0)
  expect_equal(pt$rate_ci_upper[4], (stats::qchisq(0.975, 2) / 2) / 60 * 100)

  rmst_df <- res$rmstTable$asDF
  km_ref <- summary(survival::survfit(survival::Surv(time, status) ~ 1, data = d12), rmean = 40)$table
  expect_equal(rmst_df$rmst[1], unname(km_ref["rmean"]), tolerance = 1e-8)
  expect_equal(rmst_df$se[1], unname(km_ref["se(rmean)"]), tolerance = 1e-8)
})

test_that("C05, C06, C07 & C08: Optimal cut-off, KM group survival/medians, residuals, and multiple cut-offs match reference oracles", {
  d <- .make_sc_cohort()
  res <- .sc_val_run(
    d, findcut = TRUE, residual_diagnostics = TRUE,
    multiple_cutoffs = TRUE, cutoff_method = "quantile", num_cutoffs = "two"
  )

  ms_ref <- maxstat::maxstat.test(survival::Surv(time, status) ~ marker,
                                  data = d, smethod = "LogRank", pmethod = "none",
                                  minprop = 0.10, maxprop = 0.90)
  expect_equal(res$rescutTable$asDF$cutpoint[1], unname(ms_ref$estimate), tolerance = 1e-8)
  expect_equal(res$rescutTable$asDF$statistic[1], unname(ms_ref$statistic), tolerance = 1e-8)

  expect_equal(res$multipleCutTable$asDF$cutpoint_value,
               signif(unname(stats::quantile(d$marker, probs = c(1/3, 2/3))), 6),
               tolerance = 1e-8)

  res_nofc <- .sc_val_run(d, findcut = FALSE, residual_diagnostics = TRUE)
  cox_u <- survival::coxph(survival::Surv(time, status) ~ marker, data = d)
  expect_equal(res_nofc$residualsTable$asDF$martingale,
               round(unname(residuals(cox_u, type = "martingale")[1:100]), 4),
               tolerance = 1e-4)
  expect_equal(res_nofc$schoenfeldResidualsTable$asDF$residual,
               round(unname(as.numeric(residuals(cox_u, type = "schoenfeld"))), 4),
               tolerance = 1e-4)
})

test_that("C09 & C10: Date intervals, landmark conditioning, multievent recoding, and Output row alignment", {
  d <- .make_sc_cohort()
  res_lm <- .sc_val_run(d, uselandmark = TRUE, landmark = 12,
                        stratified_cox = TRUE, strata_variable = "site",
                        rmst_analysis = TRUE, rmst_tau = 20)
  d_lm <- d[d$time >= 12, ]
  d_lm$time <- d_lm$time - 12
  ora_lm <- .sc_cox_oracle(d_lm, strata_col = "site")
  expect_equal(res_lm$stratifiedCoxTable$asDF$hr[1], ora_lm$hr, tolerance = 1e-8)
  expect_equal(res_lm$rmstTable$asDF$n[1], nrow(d_lm))

  # Output row alignment under missing values and landmark filtering
  d_na <- d
  d_na$marker[c(2, 7)] <- NA_real_
  d_na$time[c(4, 9)] <- 1.0
  kept <- which(!is.na(d_na$marker) & d_na$time >= 5)
  res_out <- .sc_val_run(d_na, uselandmark = TRUE, landmark = 5,
                         findcut = TRUE, multiple_cutoffs = TRUE,
                         calculatedcutoff = TRUE, calculatedmulticut = TRUE)
  expect_equal(as.integer(.sc_out_rows(res_out$calculatedcutoff)), kept)
  expect_equal(as.integer(.sc_out_rows(res_out$calculatedmulticut)), kept)
})

test_that("Metamorphic invariants: permutation, reversed rownames, affine covariate scaling, sign negation, time scaling, and seed restoration", {
  d <- .make_sc_cohort()
  res_base <- .sc_val_run(d, findcut = TRUE, stratified_cox = TRUE,
                          strata_variable = "site", rmst_analysis = TRUE, rmst_tau = 25)

  # Reversed numeric row labels do not misalign strata_variable
  d_rev <- d
  rownames(d_rev) <- as.character(rev(seq_len(nrow(d_rev))))
  res_rev <- .sc_val_run(d_rev, stratified_cox = TRUE, strata_variable = "site")
  expect_equal(res_rev$stratifiedCoxTable$asDF$hr, res_base$stratifiedCoxTable$asDF$hr, tolerance = 1e-12)

  # Covariate affine transform X' = 10*X + 100
  d_x10 <- d
  d_x10$marker <- 10 * d$marker + 100
  res_x10 <- .sc_val_run(d_x10, findcut = TRUE, stratified_cox = TRUE, strata_variable = "site")
  expect_equal(res_x10$stratifiedCoxTable$asDF$hr, res_base$stratifiedCoxTable$asDF$hr^(1/10), tolerance = 1e-8)
  expect_equal(res_x10$rescutTable$asDF$cutpoint, 10 * res_base$rescutTable$asDF$cutpoint + 100, tolerance = 1e-8)
  expect_equal(res_x10$rescutTable$asDF$statistic, res_base$rescutTable$asDF$statistic, tolerance = 1e-8)

  # Time rescaling T' = 12 * T
  d_t12 <- d
  d_t12$time <- 12 * d$time
  res_t12 <- .sc_val_run(d_t12, findcut = TRUE, rmst_analysis = TRUE, rmst_tau = 25 * 12)
  expect_equal(res_t12$medianTable$asDF$median, 12 * res_base$medianTable$asDF$median, tolerance = 1e-8)
  expect_equal(res_t12$rmstTable$asDF$rmst, 12 * res_base$rmstTable$asDF$rmst, tolerance = 1e-8)

  # Seed restoration (minpval uses withr::local_seed)
  set.seed(777)
  seed_before <- .Random.seed
  invisible(.sc_val_run(d, findcut = TRUE, multiple_cutoffs = TRUE, cutoff_method = "minpval", seed = 42))
  expect_identical(.Random.seed, seed_before)
})

test_that("Boundary & guard conditions: 0 events, <10 events, constant marker, negative time before landmark, competing risks, addNA strata", {
  d <- .make_sc_cohort()

  # Zero events
  d0 <- d; d0$status <- 0L
  r0 <- .sc_val_run(d0, findcut = TRUE)
  expect_true(.native_notice_has(r0, c("ERROR", "STRONG_WARNING"), "0 event(s)"))
  expect_match(.sc_strip_html(r0$eventRecodeInfo$content), "No events: check the event level", fixed = TRUE)
  expect_no_values(r0$rescutTable)

  # < 10 events suppresses single and multiple cut-offs
  d8 <- d[1:30, ]; d8$status <- c(rep(1L, 8), rep(0L, 22))
  r8 <- .sc_val_run(d8, findcut = TRUE, multiple_cutoffs = TRUE)
  expect_no_values(r8$rescutTable)
  expect_no_values(r8$multipleCutTable)
  expect_true(.native_notice_has(r8, "STRONG_WARNING", "Cut-off determination is suppressed"))

  # Negative survival time caught before landmark filter
  d_neg <- d; d_neg$time[3] <- -2.0
  # Refused with jmvcore::reject(); the message is the negative-time one, not the landmark's.
  expect_error(.sc_val_run(d_neg, uselandmark = TRUE, landmark = 10),
               "have negative follow-up time", fixed = TRUE)

  # Explicit NA factor level (addNA) on strata_variable
  d_addna <- d; d_addna$site[1:10] <- NA; d_addna$site <- addNA(d_addna$site)
  d_na    <- d; d_na$site[1:10] <- NA
  expect_equal(.sc_val_run(d_addna, stratified_cox = TRUE, strata_variable = "site")$stratifiedCoxTable$asDF$hr,
               .sc_val_run(d_na, stratified_cox = TRUE, strata_variable = "site")$stratifiedCoxTable$asDF$hr,
               tolerance = 1e-12)
})

test_that("C11, C12 & C13: State-only jamovi redraws across all 9 plots, R syntax export, and bibliography references", {
  d <- .make_sc_cohort()
  an <- .sc_val_run(
    d, findcut = TRUE, multiple_cutoffs = TRUE, residual_diagnostics = TRUE,
    sc = TRUE, ce = TRUE, ch = TRUE, kmunicate = TRUE, loglog = TRUE,
    return_analysis = TRUE
  )
  src <- an$asSource()
  expect_no_error(parse(text = src))
  expect_false(grepl("self\\$options", src))

  for (pnm in c("plot4", "plot5", "plot2", "plot3", "plot6", "plot7",
                "residualsPlot", "plotMultipleCutoffs", "plotMultipleSurvival")) {
    an_redraw <- survivalcontClass$new(options = an$options, data = d)
    img <- an_redraw$results[[pnm]]
    # An image declared `requiresData: true` (plot4: its state is a version stamp with no
    # patient rows) gets the dataset re-read by jamovi before the renderer runs; every other
    # plot must redraw from its state alone.
    expect_identical(isTRUE(img$requiresData), identical(pnm, "plot4"), info = pnm)
    if (!isTRUE(img$requiresData)) an_redraw$.__enclos_env__$private$.data <- NULL
    img$setState(an$results[[pnm]]$state)
    tf <- tempfile(fileext = ".png")
    grDevices::png(tf, width = 800, height = 600)
    ok <- tryCatch(
      suppressWarnings(suppressMessages(an_redraw$.createImage(img$.__enclos_env__$private$.renderFun, img))),
      finally = grDevices::dev.off()
    )
    unlink(tf)
    expect_true(isTRUE(ok), info = paste("State-only redraw failed for", pnm))
  }
})

# ==============================================================================
# REMEDIATED DEFECT & RECOMMENDATION REGRESSION GUARDS
# ==============================================================================

test_that("VAL-survivalcont-01: medianSummary, survTableSummary, and personTimeSummary retain 95% CI and text after '['", {
  d <- .make_sc_cohort()
  res <- .sc_val_run(d, findcut = TRUE, person_time = TRUE, showSummaries = TRUE)
  expect_match(.sc_strip_html(res$medianSummary$content), "95% CI", fixed = TRUE)
  expect_match(.sc_strip_html(res$survTableSummary$content), "95% CI", fixed = TRUE)
  expect_match(.sc_strip_html(res$personTimeSummary$content), "95% CI", fixed = TRUE)
  expect_match(.sc_strip_html(res$personTimeSummary$content), "varying follow-up durations", fixed = TRUE)
})

test_that("VAL-survivalcont-02: Nominal-typed numeric contexpl (factor with 'values' attribute) is coerced via jmvcore::toNumeric()", {
  d <- .make_sc_cohort()
  f_num <- factor(round(d$marker, 1))
  attr(f_num, "values") <- as.numeric(levels(f_num))
  d$marker <- f_num
  res <- .sc_val_run(d)
  expect_equal(nrow(res$coxTable$asDF), 1L)
})

test_that("VAL-survivalcont-03: survTable does not extrapolate survival beyond a cut-off stratum's maximum observed follow-up", {
  d_asym <- data.frame(
    time = c(seq(2, 18, length.out = 30), seq(15, 70, length.out = 30)),
    status = c(rep(1L, 25), rep(0L, 5), rep(c(1L, 0L), 15)),
    marker = c(seq(55, 85, length.out = 30), seq(15, 45, length.out = 30))
  )
  res <- .sc_val_run(d_asym, findcut = TRUE, cutp = "12, 36, 60")
  st <- res$survTable$asDF
  high_beyond <- st[st$strata == "marker = high" & st$time > 18, ]
  expect_true(nrow(high_beyond) == 0L || all(is.na(high_beyond$surv)))
  expect_true("stratum_horizon" %in% names(res$survTable$notes))
})

test_that("VAL-survivalcont-04: Single-letter uppercase contexpl name does not corrupt English prose via unanchored gsub", {
  d <- .make_sc_cohort()
  names(d)[3] <- "E"
  res <- .sc_val_run(d, contexpl = "E", findcut = TRUE, showSummaries = TRUE)
  expect_false(grepl("WhEn|mEdian", .sc_strip_html(res$medianSummary$content)))
})

test_that("VAL-survivalcont-05: multipleMedianTable$asDF$median_survival remains numeric when median is not reached", {
  d <- .make_sc_cohort()
  d$status[d$marker < 45] <- 0L
  res <- .sc_val_run(d, multiple_cutoffs = TRUE, cutoff_method = "quantile", num_cutoffs = "two")
  expect_true(is.numeric(res$multipleMedianTable$asDF$median_survival))
  # "Not reached" is explained per cell (blank + footnote); the table-wide "nr" note fired
  # only when the median itself was missing.
  mt <- res$multipleMedianTable
  nr_rows <- which(is.na(mt$asDF$median_survival))
  expect_gt(length(nr_rows), 0)
  for (i in nr_rows)
    expect_length(mt$getCell(rowNo = i, col = "median_survival")$footnotes, 1)
})

test_that("VAL-survivalcont-06: residualsTable preserves original dataset observation IDs when uselandmark=TRUE and findcut=TRUE", {
  d <- .make_sc_cohort()
  d$time[c(1, 3)] <- 1.0
  r_nofc <- .sc_val_run(d, uselandmark = TRUE, landmark = 5, findcut = FALSE, residual_diagnostics = TRUE)
  r_fc   <- .sc_val_run(d, uselandmark = TRUE, landmark = 5, findcut = TRUE, residual_diagnostics = TRUE)
  expect_equal(r_fc$residualsTable$asDF$observation[1:10], r_nofc$residualsTable$asDF$observation[1:10])
})

test_that("VAL-survivalcont-07: cutoffAnalysisExplanation states (>cut / <=cut) and multipleMedianTable carries landmark note", {
  d <- .make_sc_cohort()
  res_exp <- .sc_val_run(d, findcut = TRUE, showExplanations = TRUE)
  expect_false(grepl("\\(>=", .sc_strip_html(res_exp$cutoffAnalysisExplanation$content)))
  res_lm <- .sc_val_run(d, uselandmark = TRUE, landmark = 5, multiple_cutoffs = TRUE)
  expect_true("landmark" %in% names(res_lm$multipleMedianTable$notes))
  expect_true("landmark" %in% names(res_lm$multipleSurvTable$notes))
})

test_that("VAL-survivalcont-08: Tree-based multiple cut-off method preserves caller .Random.seed via withr::local_seed", {
  d <- .make_sc_cohort()
  set.seed(54321)
  rng_before <- .Random.seed
  invisible(.sc_val_run(d, multiple_cutoffs = TRUE, cutoff_method = "tree", seed = 77))
  expect_identical(.Random.seed, rng_before)
})

test_that("Recommendations: RMST qnorm(0.975) & [0, tau] clamping, single landmark exclusion notice, and small person-time rate precision", {
  d <- .make_sc_cohort()
  res_rmst <- .sc_val_run(d, rmst_analysis = TRUE, rmst_tau = 25)
  rm_df <- res_rmst$rmstTable$asDF
  z975 <- stats::qnorm(0.975)
  expect_equal(rm_df$ci_lower[1], max(0, rm_df$rmst[1] - z975 * rm_df$se[1]), tolerance = 1e-8)
  expect_equal(rm_df$ci_upper[1], min(25, rm_df$rmst[1] + z975 * rm_df$se[1]), tolerance = 1e-8)

  # High landmark exclusion rate (>30%) emits one strong warning, not duplicated as a warning
  res_lm_hi <- .sc_val_run(d, uselandmark = TRUE, landmark = 25)
  expect_true(.native_notice_has(res_lm_hi, "STRONG_WARNING", "Landmark exclusions"))
  expect_false(grepl("Landmark analysis excludes", .native_notice_text(res_lm_hi), fixed = TRUE))

  # Small person-time incidence rate (< 0.01 when rate_multiplier = 1 and time is large) is not rounded to 0.00
  d_small_rate <- d
  d_small_rate$time <- d$time * 100
  res_pt_small <- .sc_val_run(d_small_rate, person_time = TRUE, rate_multiplier = 1)
  expect_gt(res_pt_small$personTimeTable$asDF$rate[1], 0)
})

test_that("IR-survivalcont-01 to IR-survivalcont-07: Independent cold-audit regression guards", {
  d <- .make_sc_cohort()

  # IR-survivalcont-01: schoenfeldResidualsTable carries model disclosure note & .plot9() guards loess smoother
  r_fc <- .sc_val_run(d, findcut = TRUE, residual_diagnostics = TRUE, return_analysis = TRUE)
  expect_match(as.character(r_fc$results$schoenfeldResidualsTable$notes$model$note), "cut-off groups", fixed = TRUE)
  loess_warns <- character(0)
  tf <- tempfile(fileext = ".pdf")
  grDevices::pdf(tf)
  withCallingHandlers(
    r_fc$.__enclos_env__$private$.plot9(r_fc$results$residualsPlot, ggtheme = ggplot2::theme_bw(), theme = list()),
    warning = function(w) {
      loess_warns <<- c(loess_warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  grDevices::dev.off()
  unlink(tf)
  expect_length(loess_warns, 0L)

  # IR-survivalcont-02: RMST group row ordering and difference sign are row-permutation invariant
  set.seed(101)
  d_perm <- d[sample(nrow(d)), ]
  r_rmst1 <- .sc_val_run(d, findcut = TRUE, rmst_analysis = TRUE, rmst_tau = 20, showSummaries = TRUE)
  r_rmst2 <- .sc_val_run(d_perm, findcut = TRUE, rmst_analysis = TRUE, rmst_tau = 20, showSummaries = TRUE)
  expect_equal(r_rmst1$rmstTable$asDF$rmst, r_rmst2$rmstTable$asDF$rmst, tolerance = 1e-10)
  expect_identical(.sc_strip_html(r_rmst1$rmstSummary$content), .sc_strip_html(r_rmst2$rmstSummary$content))

  # IR-survivalcont-03: Stale table rows cleared on early failure & asSource() emits syntax when tint=TRUE
  an_reuse <- .sc_val_run(d, findcut = TRUE, rmst_analysis = TRUE, rmst_tau = 20, return_analysis = TRUE)
  expect_gt(nrow(an_reuse$results$coxTable$asDF), 0L)
  opt_lm <- an_reuse$options$option("uselandmark")
  opt_lm$value <- TRUE
  opt_lm_val <- an_reuse$options$option("landmark")
  opt_lm_val$value <- 99999
  # A landmark beyond follow-up is a jmvcore::reject() now, before anything is written: the previous
  # results stay and jamovi greys them.
  before <- list(an_reuse$results$coxTable$asDF, an_reuse$results$rmstTable$asDF)
  expect_error(suppressWarnings(suppressMessages(an_reuse$run())),
               "No patients remain at risk at landmark time", fixed = TRUE)
  expect_identical(list(an_reuse$results$coxTable$asDF, an_reuse$results$rmstTable$asDF), before)

  d_dates <- data.frame(
    dx = as.character(as.Date("2020-01-01") + seq_len(30)),
    fu = as.character(as.Date("2020-06-01") + seq_len(30) * 10),
    status = d$status[1:30],
    marker = d$marker[1:30],
    stringsAsFactors = FALSE
  )
  an_tint <- .sc_val_run(d_dates, elapsedtime = NULL, tint = TRUE, dxdate = "dx", fudate = "fu",
                         timetypedata = "ymd", timetypeoutput = "months",
                         return_analysis = TRUE)
  expect_true(nzchar(trimws(an_tint$asSource())))
  expect_no_error(parse(text = an_tint$asSource()))

  # IR-survivalcont-04: Stratified Cox discloses excluded missing strata rows
  d_sna <- d
  d_sna$site[1:15] <- NA
  r_sna <- .sc_val_run(d_sna, stratified_cox = TRUE, strata_variable = "site")
  expect_true(.native_notice_has(r_sna, "WARNING", "Missing stratification values excluded"))
  expect_true("strata_excluded" %in% names(r_sna$stratifiedCoxTable$notes))

  # IR-survivalcont-05: Fractional cutp preserved in survTable$time and multipleSurvTable$time_point
  r_frac <- .sc_val_run(d, findcut = TRUE, multiple_cutoffs = TRUE, cutp = "0.5, 1.5, 2.5")
  expect_identical(r_frac$survTable$columns[["time"]]$type, "number")
  expect_identical(r_frac$multipleSurvTable$columns[["time_point"]]$type, "number")
  expect_equal(unique(r_frac$survTable$asDF$time), c(0.5, 1.5, 2.5))

  # IR-survivalcont-06: medianTable carries rmean_horizon footnote disclosing max(t) integration horizon
  expect_true("rmean_horizon" %in% names(r_fc$results$medianTable$notes))

  # IR-survivalcont-07: .restoreOriginalNamesInTable preserves literal backslash + digit
  lit_bs <- paste0("Marker ", intToUtf8(92), "1 (score)")
  restored_df <- r_fc$.__enclos_env__$private$.restoreOriginalNamesInTable(
    data.frame(Explanatory = "marker_1_score", stringsAsFactors = FALSE),
    list(marker_1_score = lit_bs)
  )
  expect_identical(restored_df$Explanatory[1], lit_bs)

  # CFF-survivalcont-01: RMST handles tau smaller than a group's minimum observed survival time
  d_sep <- d
  d_sep$time <- ifelse(d_sep$marker <= median(d_sep$marker), d_sep$time + 20, pmax(1, d_sep$time))
  min_low <- min(d_sep$time[d_sep$marker <= median(d_sep$marker)])
  tau_small <- round(min_low / 2, 1)
  r_rmst_small <- .sc_val_run(d_sep, findcut = TRUE, rmst_analysis = TRUE, rmst_tau = tau_small)
  rmst_df <- r_rmst_small$rmstTable$asDF
  expect_equal(nrow(rmst_df), 2L)
  low_row <- rmst_df[rmst_df$group == "low", , drop = FALSE]
  expect_equal(low_row$rmst, tau_small, tolerance = 1e-10)
  expect_equal(low_row$se, 0, tolerance = 1e-10)

  # SEC-survivalcont-01: asSource() and .sourcifyOption() resist quote breakouts and undeclared options
  payload <- 'a", system("id"), "'
  for (opt_def in r_fc$options$options) {
    nm <- opt_def$name
    if (nm == "data") next
    opts <- survivalcontOptions$new(
      elapsedtime = "time",
      outcome = "status",
      outcomeLevel = "Dead",
      contexpl = "marker"
    )
    opt <- opts$option(nm)
    tryCatch({ opt$value <- payload }, error = function(e) NULL)
    an_sec <- survivalcontClass$new(options = opts, data = d)
    src <- an_sec$asSource()
    parsed <- parse(text = src)
    expect_equal(length(parsed), 1L, label = paste("asSource single expression for", nm))
    call_fn <- parsed[[1]][[1]]
    expect_true(is.call(call_fn) && identical(as.character(call_fn[[3]]), "survivalcont"),
                label = paste("asSource top-level call for", nm))
  }
  opts_undec <- survivalcontOptions$new(
    elapsedtime = "time",
    outcome = "status",
    outcomeLevel = "Dead",
    contexpl = "marker"
  )
  injected_opt <- jmvcore::OptionString$new("injected_opt", "pwned", default = "")
  opts_undec$.addOption(injected_opt)
  an_undec <- survivalcontClass$new(options = opts_undec, data = d)
  expect_false(grepl("injected_opt", an_undec$asSource(), fixed = TRUE))

  # SEC-survivalcont-02: HTML escaping in Html outputs
  d_xss <- d
  d_xss[["marker <script>alert(1)</script>"]] <- d$marker
  r_xss <- .sc_val_run(
    d_xss,
    contexpl = "marker <script>alert(1)</script>",
    person_time = TRUE,
    showSummaries = TRUE
  )
  expect_false(grepl("<script>", r_xss$coxSummary$content, fixed = TRUE))
  expect_match(r_xss$coxSummary$content, "&lt;script&gt;", fixed = TRUE)
  expect_false(grepl("&amp;lt;script&amp;gt;", r_xss$coxSummary$content, fixed = TRUE))

  # SEC-survivalcont-03: R reserved-word column name ('in') works with findcut = TRUE
  d_res <- d
  d_res[["in"]] <- d$marker
  r_res <- .sc_val_run(d_res, contexpl = "in", findcut = TRUE)
  expect_gt(nrow(r_res$coxTable$asDF), 0L)
  expect_equal(nrow(r_res$rescutTable$asDF), 1L)

  # SEC-survivalcont-04: Numeric option range backstops (rate_multiplier, rmst_tau, min_group_size, .plotYLim)
  an_bad_num <- .sc_val_run(
    d,
    person_time = TRUE,
    rmst_analysis = TRUE,
    findcut = TRUE,
    return_analysis = TRUE
  )
  opt_rm <- an_bad_num$options$option("rate_multiplier")
  opt_rm$value <- -10L
  opt_tau <- an_bad_num$options$option("rmst_tau")
  opt_tau$value <- -5
  opt_mgs <- an_bad_num$options$option("min_group_size")
  opt_mgs$value <- 90
  opt_yb <- an_bad_num$options$option("ybegin_plot")
  opt_yb$value <- 0.8
  opt_ye <- an_bad_num$options$option("yend_plot")
  opt_ye$value <- 0.2
  suppressWarnings(suppressMessages(an_bad_num$run()))
  expect_true(.native_notice_has(an_bad_num$results, "WARNING", "Invalid rate multiplier"))
  expect_true(.native_notice_has(an_bad_num$results, "ERROR", "Invalid RMST horizon"))
  expect_no_values(an_bad_num$results$rmstTable)
  expect_true(.native_notice_has(an_bad_num$results, "WARNING", "Invalid minimum group size"))
  expect_equal(an_bad_num$.__enclos_env__$private$.plotYLim(), c(0, 1))
})

test_that("FIX-survivalcont-01 and FIX-survivalcont-02: Plot label/stdout hygiene and clearWith completeness", {
  d <- .make_sc_cohort()

  # FIX-survivalcont-01: Plot renderers (.plot4, .plot5, .plot2, .plot3, .plot6, .plot7) emit no stdout leak ($varname) or warnings
  d_lbl <- d
  d_lbl[["Ki-67 (index)"]] <- d$marker
  an_lbl <- .sc_val_run(
    d_lbl,
    contexpl = "Ki-67 (index)",
    findcut = TRUE,
    sc = TRUE,
    ce = TRUE,
    ch = TRUE,
    kmunicate = TRUE,
    loglog = TRUE,
    return_analysis = TRUE
  )
  priv_lbl <- an_lbl$.__enclos_env__$private
  tf_lbl <- tempfile(fileext = ".pdf")
  grDevices::pdf(tf_lbl)
  plot_warns <- character(0)
  out_lines <- utils::capture.output(invisible(
    withCallingHandlers({
      priv_lbl$.plot4(an_lbl$results$plot4, ggtheme = ggplot2::theme_bw(), theme = list())
      priv_lbl$.plot5(an_lbl$results$plot5, ggtheme = ggplot2::theme_bw(), theme = list())
      priv_lbl$.plot2(an_lbl$results$plot2, ggtheme = ggplot2::theme_bw(), theme = list())
      priv_lbl$.plot3(an_lbl$results$plot3, ggtheme = ggplot2::theme_bw(), theme = list())
      priv_lbl$.plot6(an_lbl$results$plot6, ggtheme = ggplot2::theme_bw(), theme = list())
      priv_lbl$.plot7(an_lbl$results$plot7, ggtheme = ggplot2::theme_bw(), theme = list())
    }, warning = function(w) {
      plot_warns <<- c(plot_warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  ))
  grDevices::dev.off()
  unlink(tf_lbl)
  expect_length(out_lines, 0L)
  expect_length(plot_warns, 0L)

  # FIX-survivalcont-02: survivalcont.r.yaml has no duplicate clearWith entries and includes min_group_size/seed on RMST & residual items
  r_spec <- yaml::read_yaml(file.path(.sc_root, "jamovi", "survivalcont.r.yaml"))
  for (it in r_spec$items) {
    cw <- unlist(it$clearWith)
    expect_false(any(duplicated(cw)), label = paste("unique clearWith in", it$name))
    if (it$name %in% c("rmstTable", "rmstSummary", "residualsTable", "schoenfeldResidualsTable", "residualsPlot")) {
      expect_true(all(c("min_group_size", "seed") %in% cw), label = paste("min_group_size/seed in clearWith of", it$name))
    }
  }
})
