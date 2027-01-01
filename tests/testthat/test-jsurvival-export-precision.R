.audit_export_ns <- function() {
  path <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(path)) read.dcf(path, fields = "Package")[1, 1] else
    testthat::testing_package()
  stopifnot(length(package) == 1L, !is.na(package), nzchar(package))
  asNamespace(package)
}

.audit_export_model <- function(key, d, args, output = NULL, translate = FALSE) {
  object <- function(suffix)
    get(paste0(key, suffix), .audit_export_ns(), inherits = FALSE)
  opt <- do.call(object("Options")$new, args)
  if (!is.null(output)) {
    toggle <- opt$option(output)
    toggle$.__enclos_env__$private$.value <- list(value = TRUE)
  }
  if (translate) {
    opt$.__enclos_env__$private$.translator <- list(translate = function(text, ...) {
      if (is.character(text) && length(text) == 1L && startsWith(text, "Number in dataframe = {ndata}"))
        return("COHORT {ndata}/{nmodel}/{nmissing} EVENTS {nevents}")
      text
    })
  }
  m <- object("Class")$new(options = opt, data = d)
  m$init()
  m$run()
  m$results
}

test_that("exports preserve filtered keys but never truncate fractional identifiers", {
  withr::local_seed(184)
  n <- 120
  d <- data.frame(start = rep("2020-01-01", n),
                  end = as.character(as.Date("2020-01-01") + sample(1:365, n, TRUE)),
                  x = rnorm(n), g = factor(rep(c("A", "B"), n/2)), s = rbinom(n, 1, .7))
  d$t <- as.numeric(as.Date(d$end) - as.Date(d$start))
  common <- list(outcome = "s", outcomeLevel = "1")
  times <- c(common, list(tint = TRUE, dxdate = "start", fudate = "end"))
  opts <- list(
    timeinterval = list(dx_date = "start", fu_date = "end", output_unit = "days"),
    datetimeconverter = list(datetime_var = "end", extract_year = TRUE),
    outcomeorganizer = common, singlearm = times,
    survival = c(times, list(explanatory = "g")),
    survivalcont = c(times, list(contexpl = "x")),
    multisurvival = c(common, list(elapsedtime = "t", explanatory = "g", contexpl = "x",
                                   calculateRiskScore = TRUE)),
    lassocox = c(common, list(elapsedtime = "t", explanatory = c("g", "x")))
  )
  outputs <- c("calculated_time", "year_out", "addOutcome", rep("calculatedtime", 3),
               "addRiskScore", "riskScore")
  for (i in seq_along(opts)) {
    run <- function(keys) {
      rownames(d) <- as.character(keys)
      result <- .audit_export_model(names(opts)[i], d, opts[[i]], outputs[i])
      result[[outputs[i]]]$.__enclos_env__$private
    }
    expected <- seq_len(n)
    filtered <- run(expected * 4L)
    custom <- run(expected + 1.25)
    expect_equal(filtered$.rowNums, expected * 4L, info = names(opts)[i])
    expect_equal(custom$.rowNums, expected, info = names(opts)[i])
    expect_equal(custom$.values, filtered$.values, info = names(opts)[i])
    if (names(opts)[i] == "outcomeorganizer")
      expect_equal(run(c("01", "1", 3:n))$.rowNums, expected)
  }
})

test_that("LASSO distinguishes unselected inputs from an empty filtered cohort", {
  d <- data.frame(t = 1:20, s = rep(0:1, 10), x = 20:1)
  blank <- .audit_export_model("lassocox", d, list())$todo$content
  expect_match(blank, "Welcome")
  expect_false(grepl("filter", blank, fixed = TRUE))
  empty <- .audit_export_model("lassocox", d[FALSE, ], list(
    elapsedtime = "t", outcome = "s", explanatory = "x"))
  expect_match(.native_notice_text(empty), "filter")
  expect_false(grepl("Welcome", empty$todo$content, fixed = TRUE))
})

test_that("LASSO code reproduces adjacent numeric event and censor levels", {
  withr::local_seed(23)
  d <- data.frame(x = rnorm(160), z = rnorm(160))
  d$t <- rexp(160, exp(d$x))
  d$s <- ifelse(seq_len(160) %% 3 == 0, 1 + .Machine$double.eps, 1)
  out <- .audit_export_model("lassocox", d, list(
    elapsedtime = "t", outcome = "s", outcomeLevel = "1", explanatory = c("x","z"),
    showRCode = TRUE, lambda = "lambda.min", nfolds = 5L), "riskScore")
  code <- sub("</code></pre>$", "", sub("^[^>]*><code>", "", out$rCode$content))
  code <- gsub("&lt;", "<", code, fixed = TRUE)
  code <- gsub("&gt;", ">", code, fixed = TRUE)
  code <- gsub("&amp;", "&", code, fixed = TRUE)
  refit <- new.env()
  refit$data <- d
  eval(parse(text = code), envir = refit)
  expect_equal(refit$lassocox_fit$risk_scores,
               out$riskScore$.__enclos_env__$private$.values[[1]], tolerance = 1e-10)

  # jmvReadWrite can return a jamovi binary 0/1 column as FALSE/TRUE.
  d$s <- as.integer(d$s == 1)
  binary <- .audit_export_model("lassocox", d, list(
    elapsedtime = "t", outcome = "s", outcomeLevel = "1", explanatory = c("x", "z"),
    showRCode = TRUE, lambda = "lambda.min", nfolds = 5L), "riskScore")
  replay <- sub("</code></pre>$", "", sub("^[^>]*><code>", "", binary$rCode$content))
  replay <- gsub("&lt;", "<", replay, fixed = TRUE)
  replay <- gsub("&gt;", ">", replay, fixed = TRUE)
  replay <- gsub("&amp;", "&", replay, fixed = TRUE)
  refit$data <- transform(d, s = as.logical(s))
  eval(parse(text = replay), envir = refit)
  expect_equal(refit$lassocox_fit$risk_scores,
               binary$riskScore$.__enclos_env__$private$.values[[1]], tolerance = 1e-10)
})

test_that("Cox summaries preserve small positive ratios, finite times and translated counts", {
  withr::local_seed(2027)
  x <- rnorm(160)
  evt <- rexp(160, .1 * exp(-.6 * x))
  ct <- rexp(160, .06)
  d <- data.frame(t = pmin(evt, ct), s = factor(as.integer(evt <= ct)), x = .05 * x,
                  g = factor(rep(c("A", "B"), 80)))
  args <- list(elapsedtime = "t", outcome = "s", outcomeLevel = "1", cutp = "Inf,12",
               showSummaries = TRUE)
  for (name in c("survival", "survivalcont")) {
    more <- if (name == "survival") list(explanatory = "g") else
      list(contexpl = "x", findcut = TRUE)
    r <- .audit_export_model(name, d, c(args, more), translate = TRUE)
    expect_equal(unique(as.numeric(r$survTable$asDF$time)), 12)
    all_events <- transform(d, s = factor(rep(1L, nrow(d))))
    inf <- .audit_export_model(name, all_events, c(args, more))
    expect_equal(unique(as.numeric(inf$survTable$asDF$time)), 12)
    expect_false(grepl("Inf month", inf$survTableSummary$content, fixed = TRUE))
    expect_match(r$tCoxtext2$content, "COHORT 160/160/0 EVENTS 89")
  }
  val <- r$coxTable$getCell(rowNo = 1, col = "HR_univariable")$value
  expected <- summary(survival::coxph(survival::Surv(t, s == "1") ~ x, d))$conf.int
  est <- strsplit(val, " ", fixed = TRUE)[[1]][1]
  expect_equal(as.numeric(est)/expected[1, 1], 1, tolerance = .005)
  expect_equal(unname(unlist(r$coxTable$asDF[1, c("hr", "lower", "upper")])), unname(expected[1, c(1, 3, 4)]))
  expect_match(r$coxSummary$content, paste("multiplied by", est), fixed = TRUE)
  expect_false(grepl("(0.0000-", val, fixed = TRUE))

  for (scale in c(1e7, .05)) {
    d$x <- x * scale
    stratified <- .audit_export_model("survivalcont", d, c(args, list(
      contexpl = "x", stratified_cox = TRUE, strata_variable = "g")))
    note <- stratified$stratifiedCoxTable$notes$precision$note
    text <- sub(".*hazard ratio is (.*); the table.*", "\\1", note)
    shown <- as.numeric(strsplit(gsub("[()]", "", text), " to | ")[[1]])
    strata <- survival::strata
    fit <- survival::coxph(survival::Surv(t, s == "1") ~ x + strata(g), data = d)
    target <- unname(summary(fit)$conf.int[1, c(1, 3, 4)])
    expect_true(shown[2] > 0 && shown[2] < shown[1] && shown[1] < shown[3])
    expect_equal(shown / target, rep(1, 3), tolerance = 1e-5)
  }
})

test_that("ordinary and penalized logistic tables show finite small ORs and CI limits", {
  withr::local_seed(261226)
  n <- 350
  x <- rnorm(n)
  age <- rnorm(n, 60, 10)
  z <- factor(sample(c("a","b","c"), n, TRUE))
  d <- data.frame(z, age, x = -.14 * x,
                  y = factor(rbinom(n, 1, plogis(.95*x - .3*(z == "b") + .01*(age-60)))))
  for (pen in c(FALSE, TRUE)) {
    fit <- if (pen) logistf::logistf(y ~ z + age + x, d) else
      stats::glm(y ~ z + age + x, d, family = stats::binomial())
    r <- .audit_export_model("oddsratio", d, list(
      outcome = "y", outcomeLevel = "1", outcomeNegativeLevel = "0",
      explanatory = c("z", "age", "x"), usePenalized = pen, combinedText = TRUE))
    shown <- tail(r$fittedTable$asDF, 1)
    expect_equal(shown$multi_or, exp(unname(coef(fit)["x"])), tolerance = 1e-6)
    expect_gt(shown$multi_lower, 0)
    cell <- shown$OR_multivariable
    expect_equal(as.numeric(sub(" .*", "", cell)) / exp(unname(coef(fit)["x"])), 1,
                 tolerance = .005)
    expect_false(grepl("(0.00-", cell, fixed = TRUE))
  }
})
