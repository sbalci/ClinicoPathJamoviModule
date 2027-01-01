# alluvial, benford, reportcat and psychopdaROC raise every error and warning as a native
# jmvcore::Notice (2026-12-19; their Html panels condensationWarning, dataWarning, dataWarnings,
# dotPlotMessage and metaAnalysisWarning are gone).
# A Notice inserted past the end of the results tree pads it with NULLs, and the next save fails
# with "attempt to apply non-function" (review guide section 13). This drives each analysis through
# the cycle a user produces - a clean input, each warning and error input, clean again - restoring
# every run from the previous run's saved results, and serializes the tree each time.

cpd_cycle <- function(scenarios) {
  complete <- RProtoBuf::P("jamovi.coms.AnalysisStatus")$ANALYSIS_COMPLETE
  pb <- NULL
  out <- list()
  for (nm in names(scenarios)) {
    a <- scenarios[[nm]]()
    a$init()
    if (!is.null(pb)) a$results$fromProtoBuf(pb, list(), list())
    a$run(noThrow = TRUE)
    pb <- a$results$asProtoBuf(incAsText = FALSE, status = complete, includeState = TRUE)
    shown <- Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), a$results$items)
    out[[nm]] <- list(
      nulls = sum(vapply(a$results$items, is.null, TRUE)),
      bytes = length(RProtoBuf::serialize(pb, NULL)),
      names = names(a$results$items),
      error = paste(a$results$.__enclos_env__$private$.error, collapse = " "),
      notices = unname(vapply(shown, function(n) as.character(n$content), "")))
  }
  out
}

expect_cycle_sound <- function(res) {
  for (nm in names(res)) {
    expect_identical(res[[nm]]$nulls, 0L, info = nm)
    expect_gt(res[[nm]]$bytes, 0L)
    expect_false(anyDuplicated(res[[nm]]$names) > 0L, info = nm)
  }
  # a restored clean run shows what the first clean run showed: nothing carried over
  expect_identical(res$clean_again$notices, res$clean$notices)
}

test_that("alluvial saves and restores through every condensation warning", {
  skip_if_not_installed("easyalluvial")
  local_jamovi_protobuf()
  set.seed(11)
  n <- 60
  d <- data.frame(a = factor(sample(c("x", "y"), n, TRUE)), b = factor(sample(c("p", "q", "r"), n, TRUE)),
                  g = factor(sample(c("lo", "hi"), n, TRUE)), cont = stats::rnorm(n), stringsAsFactors = FALSE)
  d$bad <- d$cont; d$bad[1:3] <- c(Inf, NaN, -Inf)
  d$gone <- factor(NA, levels = c("u", "v"))
  mk <- function(...) function() alluvialClass$new(
    options = alluvialOptions$new(vars = c("a", "b"), ...), data = d)
  res <- cpd_cycle(list(
    clean = mk(), with_panel = mk(condensationvar = "g"), continuous = mk(condensationvar = "cont"),
    nonfinite = mk(condensationvar = "bad"), no_rows = mk(condensationvar = "gone", excl = TRUE),
    clean_again = mk()))
  expect_cycle_sound(res)
  expect_match(paste(res$continuous$notices, collapse = " "), "appears continuous", fixed = TRUE)
  expect_match(paste(res$nonfinite$notices, collapse = " "), "non-finite numeric values", fixed = TRUE)
  expect_match(paste(res$no_rows$notices, collapse = " "), "No complete observations remain", fixed = TRUE)
  expect_false(any(grepl("condensation plot was drawn|No complete observations", res$clean_again$notices)))
  expect_false("condensationWarning" %in% res$clean$names)
})

test_that("benford saves and restores through every stop and warning", {
  skip_if_not_installed("benford.analysis")
  local_jamovi_protobuf()
  set.seed(12)
  d <- data.frame(ok = stats::rlnorm(400, 6, 2.5), few = c(stats::rlnorm(12, 6, 2), rep(NA, 388)),
                  neg = stats::rnorm(400, 0, 50), narrow = stats::runif(400, 20, 600))
  d$inf <- d$ok; d$inf[1:4] <- c(Inf, -Inf, NaN, Inf)
  mk <- function(var, data = d) function() benfordClass$new(
    options = benfordOptions$new(var = var), data = data)
  res <- cpd_cycle(list(
    clean = mk("ok"), too_few = mk("few"), nonpositive = mk("neg"), narrow = mk("narrow"),
    nonfinite = mk("inf"), zero_rows = mk("ok", d[0, ]), clean_again = mk("ok")))
  expect_cycle_sound(res)
  expect_match(res$too_few$error, "too few valid observations", fixed = TRUE)
  expect_match(res$nonpositive$error, "non-positive values present", fixed = TRUE)
  expect_match(paste(res$narrow$notices, collapse = " "), "less than two orders of magnitude", fixed = TRUE)
  expect_match(paste(res$nonfinite$notices, collapse = " "), "Non-finite values excluded", fixed = TRUE)
  expect_match(res$zero_rows$error, "no rows to analyze", fixed = TRUE)
  expect_false("dataWarning" %in% res$clean$names)
})

test_that("reportcat saves and restores through every data warning", {
  local_jamovi_protobuf()
  set.seed(13)
  n <- 80
  d <- data.frame(sex = factor(sample(c("F", "M"), n, TRUE)),
                  grade = factor(sample(c("1", "2", "3"), n, TRUE)),
                  empty = factor(rep(NA, n), levels = c("a", "b")),
                  blank = sample(c("yes", "no", "  ", ""), n, TRUE),
                  infl = factor(sample(c("1", "2", "Inf"), n, TRUE)), stringsAsFactors = FALSE)
  mk <- function(vars) function() reportcatClass$new(
    options = reportcatOptions$new(vars = vars), data = d)
  res <- cpd_cycle(list(
    clean = mk(c("sex", "grade")), excluded = mk(c("sex", "empty")), blank = mk(c("sex", "blank")),
    inf_level = mk(c("sex", "infl")), all_empty = mk("empty"), clean_again = mk(c("sex", "grade"))))
  expect_cycle_sound(res)
  expect_match(paste(res$excluded$notices, collapse = " "), "was empty or all-missing and was excluded", fixed = TRUE)
  expect_match(paste(res$blank$notices, collapse = " "), "Blank or whitespace-only strings", fixed = TRUE)
  expect_match(paste(res$inf_level$notices, collapse = " "), "Observed level 'Inf'", fixed = TRUE)
  expect_false("dataWarnings" %in% res$clean$names)
})

test_that("psychopdaROC saves and restores through its dot-plot note and meta-analysis warning", {
  skip_if_not_installed("pROC")
  local_jamovi_protobuf()
  set.seed(12)
  n <- 120
  cls <- factor(rep(c("Disease", "Healthy"), each = n / 2))
  d <- data.frame(m1 = stats::rnorm(n, ifelse(cls == "Disease", 1.2, 0)),
                  m2 = stats::rnorm(n, ifelse(cls == "Disease", 0.9, 0)),
                  m3 = stats::rnorm(n, ifelse(cls == "Disease", 0.6, 0)), status = cls,
                  site = factor(rep(c("A", "B", "C"), length.out = n)))
  mk <- function(vars = "m1", ...) function() psychopdaROCClass$new(
    options = psychopdaROCOptions$new(dependentVars = vars, classVar = "status",
      positiveClass = "Disease", negativeClass = "Healthy", ...), data = d)
  res <- suppressWarnings(suppressMessages(cpd_cycle(list(
    clean = mk(),
    combined_dots = mk(c("m1", "m2"), showDotPlot = TRUE, combinePlots = TRUE),
    pooled = mk(c("m1", "m2", "m3"), metaAnalysis = TRUE, forestPlot = TRUE),
    both = mk(c("m1", "m2", "m3"), metaAnalysis = TRUE, showDotPlot = TRUE, combinePlots = TRUE),
    cohorts = mk(c("m1", "m2"), subGroup = "site", metaAnalysis = TRUE, forestPlot = TRUE),
    clean_again = mk()))))
  expect_cycle_sound(res)
  expect_match(paste(res$combined_dots$notices, collapse = " "),
               "aren't available in combined plot mode", fixed = TRUE)
  expect_match(paste(res$pooled$notices, collapse = " "), "not independent studies", fixed = TRUE)
  expect_length(grep("combined plot mode|independent studies", res$both$notices), 2L)
  # pooling across the levels of a group variable is computed, not refused, and saves too
  expect_false(any(grepl("independent studies", res$cohorts$notices)))
  expect_gt(res$cohorts$bytes, res$clean$bytes)
  expect_false(any(grepl("combined plot mode|independent studies", res$clean_again$notices)))
  expect_false(any(c("dotPlotMessage", "metaAnalysisWarning") %in% res$clean$names))
})
