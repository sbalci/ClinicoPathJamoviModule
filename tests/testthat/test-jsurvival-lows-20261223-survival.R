# Regression tests for the LOW findings on `survival` in the 2026-12-22 jsurvival
# module audit (L-SV1 .. L-SV6). Each test fails on the pre-fix survival.b.R.

lsv_namespace <- function() {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  if (length(package) != 1L || is.na(package) || !nzchar(package)) {
    stop("The package under test could not be determined.")
  }
  if (package %in% loadedNamespaces()) return(asNamespace(package))
  loadNamespace(package)
}

lsv_fn <- function(name) get(name, envir = lsv_namespace(), inherits = FALSE)

lsv_html <- function(x) {
  gsub("\\s+", " ", gsub("<[^>]+>", " ", paste(x, collapse = " ")))
}

lsv_data <- function(n = 240, seed = 23) {
  set.seed(seed)
  grp <- factor(sample(c("A", "B", "C"), n, TRUE))
  age <- round(rnorm(n, 60, 10))
  rate <- 0.03 * exp(0.6 * (grp == "B") + 1.1 * (grp == "C") + 0.03 * (age - 60))
  t_event <- rexp(n, rate)
  t_cens <- runif(n, 5, 70)
  data.frame(
    time = round(pmin(t_event, t_cens), 2),
    status2 = factor(ifelse(t_event <= t_cens, "Dead", "Alive"), levels = c("Alive", "Dead")),
    grp = grp, age = age,
    site = factor(sample(c("S1", "S2"), n, TRUE))
  )
}

lsv_run <- function(d, ...) {
  lsv_fn("survival")(data = d, elapsedtime = "time", outcome = "status2",
                     outcomeLevel = "Dead", dod = NULL, dooc = NULL, awd = NULL,
                     awod = NULL, explanatory = "grp", ...)
}

test_that("L-SV1: a zero-event pair is described, never 'p-value of NA', and sentences are spaced", {
  set.seed(5)
  d <- data.frame(
    time = round(runif(60, 1, 60), 1),
    grp = factor(rep(c("A", "B", "C"), each = 20))
  )
  d$status2 <- factor(ifelse(d$grp == "A" & runif(60) < 0.7, "Dead", "Alive"),
                      levels = c("Alive", "Dead"))
  res <- lsv_run(d, pw = TRUE, showSummaries = TRUE)
  txt <- paste(res$pairwiseSummary$content, collapse = " ")
  expect_true(nzchar(txt))
  expect_false(grepl("NA", txt, fixed = TRUE))
  expect_match(txt, "neither group has any events", fixed = TRUE)
  expect_false(grepl("[0-9a-z]\\.The ", txt))          # was "...0.023.The survival..."
})

test_that("L-SV2: a non-estimable bootstrap calibration slope is not printed as NA", {
  cls <- lsv_fn("survivalClass")
  opts <- lsv_fn("survivalOptions")$new(elapsedtime = "time", outcome = "status2",
                                        outcomeLevel = "Dead", explanatory = "grp",
                                        showSummaries = TRUE, bootstrapValidation = TRUE)
  obj <- cls$new(options = opts, data = lsv_data())
  obj$.__enclos_env__$private$.populateBootstrapValidationExplanation(
    0.70, 0.68, 0.02, NA_real_, 50L, 120L)
  txt <- lsv_html(obj$results$bootstrapValidationExplanation$content)
  expect_false(grepl("Calibration slope: NA", txt, fixed = TRUE))
  expect_match(txt, "Calibration slope: not estimable", fixed = TRUE)
})

test_that("L-SV3: the export summary is rewritten when the export column is already filled", {
  cls <- lsv_fn("survivalClass")
  opts <- lsv_fn("survivalOptions")$new(elapsedtime = "time", outcome = "status2",
                                        outcomeLevel = "Dead", explanatory = "grp")
  # An Output option is not a wrapper argument; switch it on as the GUI does.
  out_opt <- opts$option("export_survival_data")
  out_opt$value <- list(value = TRUE)
  obj <- cls$new(options = opts, data = lsv_data())
  obj$run()
  expect_false(obj$results$export_survival_data$isNotFilled())
  expect_match(obj$results$survivalExportSummary$content, "Export Summary", fixed = TRUE)
  # A re-run whose option change is outside the column's clearWith keeps the
  # column filled; the summary (blanked by .resetRunOutputs) must come back.
  obj$run()
  expect_match(obj$results$survivalExportSummary$content, "Export Summary", fixed = TRUE)
})

test_that("L-SV4: calibration groups say Q1 is highest risk and count events up to time t", {
  d <- lsv_data()
  cal_t <- 24
  res <- lsv_run(d, calibration_curves = TRUE, calibration_timepoint = cal_t,
                 calibration_ngroups = 3)
  tab <- res$calibrationGroupTable$asDF
  expect_gt(nrow(tab), 0)
  expect_match(res$calibrationGroupTable$notes$groups$note, "Q1 has the lowest predicted survival",
               fixed = TRUE)
  # Oracle: every group's Events <= its number of events at or before t, and the
  # total equals the cohort's events by t (all groups have >= 5 rows here).
  expect_equal(sum(tab$events), sum(d$status2 == "Dead" & d$time <= cal_t))
  expect_lt(sum(tab$events), sum(d$status2 == "Dead"))
})

test_that("L-SV5: the cutpoint note says groups at 0% keep their rows", {
  d <- lsv_data()
  d$time[d$grp == "A"] <- pmin(d$time[d$grp == "A"], 20)   # A followed for 20 only
  res <- lsv_run(d, cutp = "12, 36")
  note <- paste(unlist(lapply(res$survTable$notes, function(n) n$note)), collapse = " ")
  expect_match(note, "unless its curve had already reached 0%", fixed = TRUE)
  expect_false(grepl("%s", note, fixed = TRUE))
})

test_that("L-SV6: PH global-test line and stratified metrics line are whole sentences", {
  d <- lsv_data()
  res <- lsv_run(d, ph_cox = TRUE)
  ph <- lsv_html(res$phInterpretation$content)
  expect_match(ph, "Global test p-value", fixed = TRUE)
  expect_true(grepl("no evidence of a violation", ph, fixed = TRUE) ||
                grepl("a value below 0.05 suggests a violation", ph, fixed = TRUE))

  res2 <- lsv_run(d, stratified_cox = TRUE, strata_variable = "site")
  txt <- lsv_html(res2$tCoxtext2$content)
  expect_match(txt, "Stratified by site: Number in dataframe = ", fixed = TRUE)
  expect_match(txt, "Likelihood ratio test = ", fixed = TRUE)
  expect_false(grepl(", ,", txt, fixed = TRUE))
})
