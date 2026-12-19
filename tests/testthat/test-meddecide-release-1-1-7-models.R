# Portable regression tests for meddecide 1.1.7 pre-release fixes covering
# decisioncurve (DC-1..DC-6), lassologistic (LL-1..LL-4), and nogoldstandard (NGS-1..NGS-4).
# Level arguments are passed explicitly through do.call(): the wrapper reads a bare symbol
# passed to a variable option as a column name.

library(testthat)

m117_pkg <- function() {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) read.dcf(description, fields = "Package")[[1L]]
             else testthat::testing_package()
  if (length(package) != 1L || is.na(package) || !nzchar(trimws(package))) {
    stop("Cannot determine package under test", call. = FALSE)
  }
  package
}

m117_fn <- function(name) {
  get(name, envir = asNamespace(m117_pkg()), inherits = FALSE)
}

m117_ns <- function(name = NULL) asNamespace(m117_pkg())

m117_dc <- function(d, ...) {
  args <- list(data = d, outcome = "y", outcomePositive = "event", models = "r",
               decisionRuleVar = NULL, decisionRulePositive = NULL)
  extra <- list(...)
  for (nm in names(extra)) args[nm] <- list(extra[[nm]])
  suppressWarnings(do.call(m117_fn("decisioncurve"), args))
}

m117_ll <- function(d, ...) {
  skip_if_not_installed("glmnet")
  args <- list(data = d, outcome = "y", outcomeLevel = "event", explanatory = c("x1", "x2"))
  extra <- list(...)
  for (nm in names(extra)) args[nm] <- list(extra[[nm]])
  do.call(m117_fn("lassologistic"), args)
}

m117_ngs <- function(d, ...) {
  args <- list(
    data = d,
    test1 = "t1", test1Positive = "pos",
    test2 = "t2", test2Positive = "pos",
    test3 = NULL, test3Positive = NULL,
    test4 = NULL, test4Positive = NULL,
    test5 = NULL, test5Positive = NULL
  )
  if ("t3" %in% names(d)) { args$test3 <- "t3"; args$test3Positive <- "pos" }
  if ("t4" %in% names(d)) { args$test4 <- "t4"; args$test4Positive <- "pos" }
  if ("t5" %in% names(d)) { args$test5 <- "t5"; args$test5Positive <- "pos" }
  extra <- list(...)
  for (nm in names(extra)) args[nm] <- list(extra[[nm]])
  do.call(m117_fn("nogoldstandard"), args)
}

m117_notes <- function(tbl) {
  notes <- tbl$.__enclos_env__$private$.notes
  if (is.null(notes) || !length(notes)) return(character(0))
  vapply(notes, function(z) z$note, character(1))
}

m117_plain <- function(x) {
  txt <- gsub("&quot;", "\"", paste(x, collapse = " "), fixed = TRUE)
  gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", txt))
}

m117_dca_data <- function() {
  pkg <- environmentName(m117_ns("decisioncurve"))
  env <- new.env(parent = emptyenv())
  if (nzchar(pkg) && pkg %in% c("ClinicoPath", "meddecide")) {
    tryCatch(utils::data("dca_test_data", package = pkg, envir = env), error = function(e) NULL)
  }
  if (exists("dca_test_data", envir = env, inherits = FALSE)) {
    return(get("dca_test_data", envir = env, inherits = FALSE))
  }
  set.seed(2026)
  n <- 300
  p1 <- stats::runif(n, 0.02, 0.55)
  p2 <- pmin(0.95, pmax(0.01, p1 + stats::rnorm(n, 0, 0.05)))
  y <- factor(ifelse(stats::rbinom(n, 1, p2) == 1, "Yes", "No"), levels = c("No", "Yes"))
  data.frame(cardiac_event = y, basic_model = p1, enhanced_model = p2)
}

m117_render_dc <- function(res, d, plot_name, render_fn, ggtheme, theme, opts_args) {
  ns <- m117_ns("decisioncurve")
  opts <- do.call(ns$decisioncurveOptions$new, opts_args)
  an <- ns$decisioncurveClass$new(options = opts, data = d)
  an$results[[plot_name]]$setState(res[[plot_name]]$state)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  an$.__enclos_env__$private[[render_fn]](an$results[[plot_name]], ggtheme = ggtheme, theme = theme)
  p <- ggplot2::last_plot()
  ggplot2::ggplot_build(p)
}

# ==============================================================================
# decisioncurve (DC-1 .. DC-6)
# ==============================================================================

test_that("DC-1 & DC-2: CI ribbon fills match curve colours across palettes and Treat All label stays in viewport", {
  d <- m117_dca_data()
  d$ZebraModel <- d$enhanced_model
  opts_args <- list(
    outcome = "cardiac_event", outcomePositive = "Yes",
    models = c("basic_model", "ZebraModel"),
    decisionRuleVar = NULL, decisionRulePositive = NULL,
    confidenceIntervals = TRUE, bootReps = 100,
    showReferenceLinesLabels = TRUE
  )
  res <- do.call(m117_dc, c(list(d = d), opts_args))

  pal_cases <- list(
    list(name = "jmv", ggt = jmvcore::theme_default(16, "discrete", "jmv"), th = list(palette = "jmv")),
    list(name = "minimal", ggt = jmvcore::theme_min(16, "discrete", "minimal"), th = list(palette = "minimal")),
    list(name = "hadley", ggt = jmvcore::theme_hadley(16, "discrete", "hadley"), th = list(palette = "hadley"))
  )

  for (cs in pal_cases) {
    gb <- m117_render_dc(res, d, "dcaPlot", ".plotDCA", cs$ggt, cs$th, opts_args)
    line_cols <- unique(gb$data[[1]][, c("group", "colour")])
    rib_fills <- unique(gb$data[[2]][, c("group", "fill")])
    expect_identical(line_cols$colour, rib_fills$fill, info = paste("palette:", cs$name))

    yr <- gb$layout$panel_params[[1]]$y.range
    txt_layer <- gb$data[[length(gb$data)]]
    expect_true("Treat All" %in% txt_layer$label, info = cs$name)
    expect_true("Treat None" %in% txt_layer$label, info = cs$name)
    ta <- txt_layer[txt_layer$label == "Treat All", , drop = FALSE]
    tn <- txt_layer[txt_layer$label == "Treat None", , drop = FALSE]
    expect_gte(ta$y, yr[1], label = paste(cs$name, "Treat All y >= y_floor"))
    expect_lte(ta$y, yr[2], label = paste(cs$name, "Treat All y <= y_ceiling"))
    expect_gte(tn$y, yr[1], label = paste(cs$name, "Treat None y >= y_floor"))
    expect_lte(tn$y, yr[2], label = paste(cs$name, "Treat None y <= y_ceiling"))
  }
})

test_that("DC-3: data-only re-run clears stale benefitRangeTable 'none' and comparisonTable 'holm' notes", {
  ns <- m117_ns("decisioncurve")
  set.seed(117)
  n <- 120
  y <- factor(rep(c("none", "event"), c(80, 40)), levels = c("none", "event"))
  d_bad <- data.frame(y = y, m1 = rep(0.01, n), m2 = rep(0.02, n))
  d_good <- data.frame(
    y = y,
    m1 = c(stats::runif(80, 0.05, 0.35), stats::runif(40, 0.55, 0.90)),
    m2 = c(stats::runif(80, 0.05, 0.45), stats::runif(40, 0.45, 0.85))
  )

  # 1) benefitRangeTable 'none' clears when data changes from unbeneficial to beneficial
  opts_br <- ns$decisioncurveOptions$new(
    outcome = "y", outcomePositive = "event", models = "m1",
    decisionRuleVar = NULL, decisionRulePositive = NULL,
    showBenefitRange = TRUE, showTable = FALSE
  )
  an_br <- ns$decisioncurveClass$new(options = opts_br, data = d_bad)
  suppressWarnings(an_br$run())
  expect_true("none" %in% names(m117_notes(an_br$results$benefitRangeTable)))

  an_br$.__enclos_env__$private$.data <- d_good
  suppressWarnings(an_br$run())
  expect_false("none" %in% names(m117_notes(an_br$results$benefitRangeTable)))

  # 2) comparisonTable 'holm' clears when stale note is present and only 1 pair is compared
  opts_cmp <- ns$decisioncurveOptions$new(
    outcome = "y", outcomePositive = "event", models = c("m1", "m2"),
    decisionRuleVar = NULL, decisionRulePositive = NULL,
    compareModels = TRUE, bootReps = 100, showTable = FALSE
  )
  an_cmp <- ns$decisioncurveClass$new(options = opts_cmp, data = d_good)
  an_cmp$results$comparisonTable$setNote("holm", "stale holm note")
  suppressWarnings(an_cmp$run())
  expect_false("holm" %in% names(m117_notes(an_cmp$results$comparisonTable)))
})

test_that("DC-4: narrow low-threshold x-axis ticks do not collapse to duplicate percentages across all 4 plots", {
  set.seed(118)
  n <- 300
  p <- stats::runif(n, 0.001, 0.04)
  d <- data.frame(
    y = factor(ifelse(stats::rbinom(n, 1, p * 5) == 1, "event", "none"), levels = c("none", "event")),
    r = p
  )
  opts_args <- list(
    outcome = "y", outcomePositive = "event", models = "r",
    decisionRuleVar = NULL, decisionRulePositive = NULL,
    thresholdRange = "custom", thresholdMin = 0.005, thresholdMax = 0.02, thresholdStep = 0.001,
    showInterventionAvoided = TRUE, showRelativeUtility = TRUE, showStandardizedNetBenefit = TRUE
  )
  res <- do.call(m117_dc, c(list(d = d), opts_args))

  plots <- c(
    dcaPlot = ".plotDCA",
    interventionsAvoidedPlot = ".plotInterventionsAvoided",
    relativeUtilityPlot = ".plotRelativeUtility",
    standardizedNetBenefitPlot = ".plotStandardizedNetBenefit"
  )
  ggt <- jmvcore::theme_default(16, "discrete", "jmv")
  th <- list(palette = "jmv")
  for (nm in names(plots)) {
    gb <- m117_render_dc(res, d, nm, plots[[nm]], ggt, th, opts_args)
    labs <- gb$layout$panel_params[[1]]$x$get_labels()
    labs <- labs[!is.na(labs)]
    expect_gt(length(labs), 0L, label = nm)
    expect_true(all(grepl("%$", labs)), info = paste(nm, paste(labs, collapse = ",")))
    expect_equal(anyDuplicated(labs), 0L, info = paste(nm, paste(labs, collapse = ",")))
  }
})

test_that("DC-5: addNA() explicit NA factor levels on outcome and decisionRuleVar are excluded as missing", {
  set.seed(119)
  n <- 120
  p <- stats::runif(n, 0.05, 0.85)
  y <- factor(ifelse(stats::rbinom(n, 1, p) == 1, "event", "none"), levels = c("none", "event"))
  rule <- factor(ifelse(p >= 0.4, "treat", "watch"), levels = c("watch", "treat"))
  y[1:5] <- NA
  rule[6:10] <- NA
  d <- data.frame(y = addNA(y), r = p, rule = addNA(rule))

  res <- m117_dc(
    d,
    clinicalDecisionRule = TRUE,
    decisionRuleVar = "rule",
    decisionRulePositive = "treat"
  )
  expect_match(res$procedureNotes$content, "110 complete cases", fixed = TRUE)
  expect_match(m117_plain(.native_notice_text(res)), "10 of 120 rows", fixed = TRUE)
})

test_that("DC-6: thinning preserves rightmost threshold, active rule appears in procedureNotes and completion notice, American spelling", {
  ns <- m117_ns("decisioncurve")
  opts <- ns$decisioncurveOptions$new(outcome = "y", outcomePositive = "event", models = "r")
  an <- ns$decisioncurveClass$new(options = opts, data = data.frame())
  grid <- seq(0.05, 0.50, length.out = 105)
  pd <- do.call(rbind, lapply(paste0("m", 1:8), function(m) {
    data.frame(threshold = grid, net_benefit = 0.1, model = m, stringsAsFactors = FALSE)
  }))
  thinned <- an$.__enclos_env__$private$.optimizePlotDataForManyModels(pd, 8)
  for (m in paste0("m", 1:8)) {
    expect_equal(max(thinned$threshold[thinned$model == m]), 0.50, tolerance = 1e-12)
  }

  set.seed(120)
  n <- 120
  p <- stats::runif(n, 0.05, 0.85)
  d <- data.frame(
    y = factor(ifelse(stats::rbinom(n, 1, p) == 1, "event", "none"), levels = c("none", "event")),
    r = p,
    rule = factor(ifelse(p >= 0.4, "treat", "watch"), levels = c("watch", "treat"))
  )
  res <- m117_dc(
    d,
    clinicalDecisionRule = TRUE,
    decisionRuleVar = "rule",
    decisionRulePositive = "treat",
    decisionRuleLabel = "Triage Rule",
    thresholdRange = "custom", thresholdMin = 0.10, thresholdMax = 0.29, thresholdStep = 0.10
  )
  expect_match(res$procedureNotes$content, "Triage Rule", fixed = TRUE)
  expect_match(m117_plain(.native_notice_text(res)), 'clinical decision rule "Triage Rule"', fixed = TRUE)
  expect_match(m117_plain(.native_notice_text(res)), "are not analyzed", fixed = TRUE)
  expect_false(grepl("not analysed", m117_plain(.native_notice_text(res)), fixed = TRUE))
})

# ==============================================================================
# lassologistic (LL-1 .. LL-4)
# ==============================================================================

test_that("LL-1: Ridge scoring never promotes machine-negligible noise to +/-1 and labels 0 as None (0)", {
  skip_if_not_installed("glmnet")
  ns <- m117_ns("lassologistic")
  opts <- ns$lassologisticOptions$new()
  an <- ns$lassologisticClass$new(options = opts, data = data.frame())

  # Direct unit verification on .computePoints across all 3 methods
  coefs <- c(1.5, -0.8, 1e-18, -2e-18)
  for (m in c("beta10", "smallest", "maxscaled")) {
    pts <- an$.__enclos_env__$private$.computePoints(coefs, m, max_points = 10)
    expect_identical(as.integer(pts[3:4]), c(0L, 0L), info = paste("method:", m))
    expect_identical(attr(pts, "promoted")[3:4], c(FALSE, FALSE), info = paste("method:", m))
  }
  # All-noise vector (e.g. null Ridge at lambda.1se): all 0L, never scaled or promoted
  for (m in c("beta10", "smallest", "maxscaled")) {
    pts0 <- an$.__enclos_env__$private$.computePoints(c(4e-38, -3e-38, 1e-39), m, max_points = 10)
    expect_identical(as.integer(pts0), c(0L, 0L, 0L), info = paste("null ridge method:", m))
  }

  # Integration: unstandardized multi-scale Ridge produces 0 points + "None (0)" for tiny terms
  set.seed(11)
  n <- 150
  d <- data.frame(
    big = stats::rnorm(n, 2e4, 5e3),
    small = stats::rnorm(n, 1e-3, 3e-4),
    age = stats::rnorm(n, 60, 10),
    z = stats::rnorm(n)
  )
  yv <- stats::rbinom(n, 1, stats::plogis(1.5 * as.numeric(scale(d$big)) + 0.9 * as.numeric(scale(d$small))))
  d$y <- factor(ifelse(yv == 1, "event", "none"), levels = c("none", "event"))

  res <- suppressWarnings(m117_ll(
    d, explanatory = c("big", "small", "age", "z"),
    penalty = "ridge", standardize = FALSE,
    scoringSystem = TRUE, scoringMethod = "compare", coef_plot = TRUE
  ))
  st <- res$scoringTable$asDF
  small_row <- st[st$variable == "small", , drop = FALSE]
  expect_equal(nrow(small_row), 1L)
  expect_identical(as.integer(small_row$points), 0L)
  expect_identical(as.integer(small_row$points_beta10), 0L)
  expect_identical(as.integer(small_row$points_smallest), 0L)
  expect_identical(as.integer(small_row$points_maxscaled), 0L)
  expect_identical(small_row$direction, "None (0)")

  # .coefPlot labels zero / near-zero coefficients as "None (0)" instead of "Negative"
  an_p <- ns$lassologisticClass$new(options = opts, data = d)
  an_p$results$coef_plot$setState(list(
    var_names = c("tiny", "neg", "pos"),
    coef_values = c(-1e-18, -0.5, 0.8),
    standardized = TRUE,
    penalty = "Ridge (L2)"
  ))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_true(an_p$.__enclos_env__$private$.coefPlot(
    an_p$results$coef_plot,
    ggtheme = jmvcore::theme_default(16, "discrete", "jmv"),
    theme = list(palette = "jmv")
  ))
  p_coef <- ggplot2::last_plot()
  expect_identical(p_coef$data$direction[p_coef$data$variable == "tiny"], "None (0)")
  expect_identical(p_coef$data$direction[p_coef$data$variable == "neg"], "Negative")
  expect_identical(p_coef$data$direction[p_coef$data$variable == "pos"], "Positive")
})

test_that("LL-2: data-only re-run clears stale conditional table notes across lassologistic tables", {
  skip_if_not_installed("glmnet")
  ns <- m117_ns("lassologistic")
  set.seed(41)
  n <- 160
  x1 <- stats::rnorm(n)
  x2 <- stats::rnorm(n)
  y_sig <- factor(ifelse(stats::rbinom(n, 1, stats::plogis(1.4 * x1 - 1.0 * x2)) == 1, "event", "none"),
                  levels = c("none", "event"))
  y_null <- factor(ifelse(stats::rbinom(n, 1, 0.4) == 1, "event", "none"),
                   levels = c("none", "event"))
  d_sig <- data.frame(y = y_sig, x1 = x1, x2 = x2)
  d_null <- data.frame(y = y_null, x1 = stats::rnorm(n), x2 = stats::rnorm(n))

  opts <- ns$lassologisticOptions$new(
    outcome = "y", outcomeLevel = "event", explanatory = c("x1", "x2"),
    lambda = "lambda.1se", scoringSystem = TRUE, scoreLookupTable = TRUE,
    scoringMethod = "compare", showVariableImportance = TRUE, showModelComparison = TRUE,
    bootstrapValidation = TRUE, bootstrapN = 50
  )
  an <- ns$lassologisticClass$new(options = opts, data = d_null)
  suppressWarnings(an$run())

  # Seed stale conditional notes across all tables, then re-run on clean signal data
  an$results$performance$setNote("degenerate_note", "stale")
  an$results$performance$setNote("perfect_note", "stale")
  an$results$performance$setNote("overfit_warning", "stale")
  an$results$performance$setNote("precision_undefined", "stale")
  an$results$scoringTable$setNote("no_vars", "stale")
  an$results$scoringTable$setNote("manual_fallback", "stale")
  an$results$scoringTable$setNote("wide_scale", "stale")
  an$results$scoringPerformance$setNote("no_vars", "stale")
  an$results$scoringPerformance$setNote("score_degenerate", "stale")
  an$results$lookupTable$setNote("no_vars", "stale")
  an$results$lookupTable$setNote("score_degenerate", "stale")
  an$results$methodComparison$setNote("no_vars", "stale")
  an$results$validationTable$setNote("boot_n", "stale")
  an$results$validationTable$setNote("boot_few", "stale")
  an$results$validationTable$setNote("optimism_warning", "stale")
  an$results$validationTable$setNote("below_chance", "stale")
  an$results$variableImportance$setNote("truncated", "stale")
  an$results$modelComparison$setNote("refit_failed_sel", "stale")
  an$results$modelComparison$setNote("refit_failed_all", "stale")
  an$results$modelComparison$setNote("separation_note", "stale")

  an$.__enclos_env__$private$.data <- d_sig
  suppressWarnings(an$run())

  expect_false("degenerate_note" %in% names(m117_notes(an$results$performance)))
  expect_false("perfect_note" %in% names(m117_notes(an$results$performance)))
  expect_false("overfit_warning" %in% names(m117_notes(an$results$performance)))
  expect_false("precision_undefined" %in% names(m117_notes(an$results$performance)))
  expect_false("no_vars" %in% names(m117_notes(an$results$scoringTable)))
  expect_false("manual_fallback" %in% names(m117_notes(an$results$scoringTable)))
  expect_false("wide_scale" %in% names(m117_notes(an$results$scoringTable)))
  expect_false("no_vars" %in% names(m117_notes(an$results$scoringPerformance)))
  expect_false("score_degenerate" %in% names(m117_notes(an$results$scoringPerformance)))
  expect_false("no_vars" %in% names(m117_notes(an$results$lookupTable)))
  expect_false("score_degenerate" %in% names(m117_notes(an$results$lookupTable)))
  expect_false("no_vars" %in% names(m117_notes(an$results$methodComparison)))
  expect_false("boot_few" %in% names(m117_notes(an$results$validationTable)))
  expect_false("below_chance" %in% names(m117_notes(an$results$validationTable)))
  expect_false("truncated" %in% names(m117_notes(an$results$variableImportance)))
  expect_false("refit_failed_sel" %in% names(m117_notes(an$results$modelComparison)))
  expect_false("refit_failed_all" %in% names(m117_notes(an$results$modelComparison)))
  expect_false("separation_note" %in% names(m117_notes(an$results$modelComparison)))
})

test_that("LL-3: glmnet C++ convergence warnings are muffled cleanly during bootstrap validation", {
  skip_if_not_installed("glmnet")
  set.seed(121)
  n <- 50
  # Quasi-separated + collinear predictors that trigger glmnet C++ warnings on resamples
  x1 <- c(stats::rnorm(25, -2.5, 0.4), stats::rnorm(25, 2.5, 0.4))
  x2 <- x1 + stats::rnorm(n, 0, 1e-4)
  x3 <- stats::rnorm(n)
  d <- data.frame(
    y = factor(rep(c("none", "event"), each = 25), levels = c("none", "event")),
    x1 = x1, x2 = x2, x3 = x3
  )
  warns <- character(0)
  withCallingHandlers(
    m117_ll(
      d, explanatory = c("x1", "x2", "x3"),
      lambda = "lambda.min", nfolds = 5,
      bootstrapValidation = TRUE, bootstrapN = 50
    ),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(any(grepl("from glmnet C\\+\\+ code|Convergence for", warns)))
})

test_that("LL-4: manual cut on 2-valued numeric predictor is reported in manual_ignored and criterion_note does not contradict", {
  skip_if_not_installed("glmnet")
  set.seed(122)
  n <- 160
  bin_num <- stats::rbinom(n, 1, 0.5) * 10
  cont <- stats::rnorm(n, 50, 10)
  y <- factor(ifelse(stats::rbinom(n, 1, stats::plogis(-1 + 1.8 * (bin_num == 10) + 0.08 * (cont - 50))) == 1,
                     "event", "none"), levels = c("none", "event"))
  d <- data.frame(y = y, bin_num = bin_num, cont = cont)

  # Manual cut given ONLY for the 2-valued numeric predictor (none for cont)
  res <- suppressWarnings(m117_ll(
    d, explanatory = c("bin_num", "cont"), lambda = "lambda.min",
    scoringSystem = TRUE, scoreCutMethod = "manual", scoreCutPoints = "bin_num=5"
  ))
  notes <- m117_notes(res$scoringTable)
  expect_true("manual_ignored" %in% names(notes))
  expect_match(notes[["manual_ignored"]], "bin_num=5", fixed = TRUE)
  # No continuous predictor actually used a manual cut -> must NOT claim "the cut points you supplied"
  expect_false(grepl("the cut points you supplied", notes[["criterion_note"]], fixed = TRUE))
  expect_match(notes[["criterion_note"]], "sample median", fixed = TRUE)
})

# ==============================================================================
# nogoldstandard (NGS-1 .. NGS-4)
# ==============================================================================

test_that("NGS-1: bootstrap label-switching is detected and aligned in latent_class and bayesian", {
  skip_if_not_installed("poLCA")
  set.seed(123)
  n <- 400
  z <- stats::rbinom(n, 1, 0.35)
  mk <- function(p1, p0) {
    factor(ifelse(ifelse(z == 1, stats::rbinom(n, 1, p1), stats::rbinom(n, 1, p0)) == 1, "pos", "neg"),
           levels = c("neg", "pos"))
  }
  df_sw <- data.frame(
    t1 = mk(0.85, 0.15),
    t2 = mk(0.85, 0.15),
    t3 = mk(0.18, 0.82),
    t4 = mk(0.18, 0.82)
  )

  for (m in c("latent_class", "bayesian")) {
    r <- m117_ngs(df_sw, method = m, bootstrap = TRUE, nboot = 100, seed = 42)
    pv <- r$prevalence$asDF
    tm <- r$test_metrics$asDF
    # Tight, non-exploded CIs around the full-sample estimates (no bimodal 0.35/0.65 pooling)
    expect_lt(pv$ci_upper - pv$ci_lower, 0.25, label = paste(m, "prev CI width"))
    expect_lt(tm$sens_ci_upper[1] - tm$sens_ci_lower[1], 0.30, label = paste(m, "t1 sens CI width"))
    expect_gt(tm$sens_ci_lower[1], 0.50, label = paste(m, "t1 sens CI lower"))

    ntxt <- m117_plain(.native_notice_text(r))
    if (identical(m, "latent_class")) {
      expect_match(ntxt, "Bootstrap class labels aligned to full-sample profile", fixed = TRUE)
    } else {
      expect_match(ntxt, "Bootstrap class-label switching detected", fixed = TRUE)
    }
  }
})

test_that("NGS-2: bayesian with K = 4 and a constant 0/200 test leaves latent estimates blank with no prior-driven CI", {
  set.seed(124)
  n <- 200
  z <- stats::rbinom(n, 1, 0.35)
  mk <- function(se, sp) {
    factor(ifelse(ifelse(z == 1, stats::rbinom(n, 1, se), stats::rbinom(n, 1, 1 - sp)) == 1, "pos", "neg"),
           levels = c("neg", "pos"))
  }
  d <- data.frame(
    t1 = mk(0.85, 0.90),
    t2 = mk(0.80, 0.88),
    t3 = mk(0.82, 0.92),
    t4 = factor(rep("neg", n), levels = c("neg", "pos"))
  )

  r <- expect_no_warning(m117_ngs(d, method = "bayesian", bootstrap = TRUE, nboot = 100, seed = 7))
  expect_true(is.na(r$prevalence$asDF$estimate))
  expect_true(all(is.na(r$test_metrics$asDF$sensitivity)))
  expect_true(all(is.na(r$test_metrics$asDF$sens_ci_lower)))
  expect_true(all(is.na(r$test_metrics$asDF$sens_ci_upper)))
  ntxt <- m117_plain(.native_notice_text(r))
  expect_match(ntxt, "Constant test in latent model", fixed = TRUE)
  expect_match(ntxt, "Latent parameters not estimable", fixed = TRUE)
})

test_that("NGS-3: insufficient bootstrap notice fires when non-degenerate PPV has < 20 finite resamples", {
  # Build a 3-test dataset where t3 has 1 positive in 200 cases, then choose a seed/small
  # subsample or invoke .bootstrapAll directly with nboot = 25 so PPV has < 20 finite draws
  # while prevalence, sensitivity, and specificity all have 25 finite draws.
  ns <- m117_ns("nogoldstandard")
  set.seed(125)
  n <- 100
  d_bin <- data.frame(
    t1 = stats::rbinom(n, 1, 0.4),
    t2 = stats::rbinom(n, 1, 0.4),
    t3 = c(1, rep(0, n - 1))
  )
  d_fac <- as.data.frame(lapply(d_bin, function(v) factor(ifelse(v == 1, "pos", "neg"), c("neg", "pos"))))
  opts <- ns$nogoldstandardOptions$new(
    test1 = "t1", test1Positive = "pos",
    test2 = "t2", test2Positive = "pos",
    test3 = "t3", test3Positive = "pos",
    test4 = NULL, test4Positive = NULL,
    test5 = NULL, test5Positive = NULL,
    method = "composite", bootstrap = TRUE, nboot = 100, seed = 9
  )
  an <- ns$nogoldstandardClass$new(options = opts, data = d_fac)
  an$.__enclos_env__$private$.noticeList <- list()
  # With 1 positive out of 100, ~37% of resamples have 0 positives for t3 -> out of 25
  # resamples ~15 have finite PPV (< 20) while all 25 have finite prevalence/sens/spec.
  bc <- an$.__enclos_env__$private$.bootstrapAll(d_bin, method = "composite", nboot = 25L)
  pv3 <- an$.__enclos_env__$private$.calculatePPVNPV(bc$sensitivities[, 3], bc$specificities[, 3], bc$prevalence)
  expect_lt(sum(is.finite(pv3$ppv)), 20L)
  expect_equal(sum(is.finite(bc$prevalence)), 25L)
  expect_equal(sum(is.finite(bc$sensitivities[, 3])), 25L)
  expect_equal(sum(is.finite(bc$specificities[, 3])), 25L)
  notice_titles <- vapply(an$.__enclos_env__$private$.noticeList, function(x) x$title, character(1))
  expect_true("Insufficient bootstrap estimates" %in% notice_titles)
})

test_that("NGS-4: nogoldstandard.u.yaml enables alpha for bootstrap or rule methods, and bayesian BVR matches latent_class", {
  root <- normalizePath(file.path(testthat::test_path(), "..", ".."), mustWork = FALSE)
  u_path <- file.path(root, "jamovi", "nogoldstandard.u.yaml")
  if (file.exists(u_path) && requireNamespace("yaml", quietly = TRUE)) {
    u <- yaml::read_yaml(u_path)
    find_enable <- function(node, nm) {
      if (!is.list(node)) return(NULL)
      if (identical(node$name, nm)) return(node$enable)
      for (ch in c(node$children, if (is.null(names(node))) node)) {
        hit <- find_enable(ch, nm)
        if (!is.null(hit)) return(hit)
      }
      NULL
    }
    expect_identical(
      find_enable(u$children, "alpha"),
      "(bootstrap || method:composite || method:all_positive || method:any_positive)"
    )
  }

  skip_if_not_installed("poLCA")
  set.seed(301)
  n <- 1500
  dz <- stats::rbinom(n, 1, 0.3)
  t1 <- ifelse(dz == 1, stats::rbinom(n, 1, 0.8), stats::rbinom(n, 1, 0.1))
  t2i <- ifelse(dz == 1, stats::rbinom(n, 1, 0.8), stats::rbinom(n, 1, 0.1))
  t2 <- ifelse(stats::rbinom(n, 1, 0.7) == 1, t1, t2i)
  t3 <- ifelse(dz == 1, stats::rbinom(n, 1, 0.75), stats::rbinom(n, 1, 0.1))
  t4 <- ifelse(dz == 1, stats::rbinom(n, 1, 0.85), stats::rbinom(n, 1, 0.15))
  fac <- function(v) factor(v, levels = 0:1, labels = c("neg", "pos"))
  d <- data.frame(t1 = fac(t1), t2 = fac(t2), t3 = fac(t3), t4 = fac(t4))

  bvr_b <- m117_ngs(d, method = "bayesian")$conditional_dependence$asDF$bvr
  bvr_l <- m117_ngs(d, method = "latent_class")$conditional_dependence$asDF$bvr
  expect_equal(bvr_b, bvr_l, tolerance = 1e-4)
})
