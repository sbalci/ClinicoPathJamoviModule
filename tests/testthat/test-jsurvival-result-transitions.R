jsurv_transition_model <- function(name, changes = list(), path = NULL, translate = FALSE) {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  package <- if (file.exists(description)) {
    read.dcf(description, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  stopifnot(length(package) == 1L, !is.na(package), nzchar(package))
  object <- function(suffix) get(paste0(name, suffix), asNamespace(package), inherits = FALSE)
  set.seed(815)
  n <- 132L
  d <- data.frame(
    t = sample(1:48, n, TRUE), x = rnorm(n),
    g = factor(sample(c("Alpha", "Beta"), n, TRUE)), s = factor(rbinom(n, 1, .65))
  )
  opts <- if (name == "oddsratio") {
    list(
      outcome = "s", outcomeLevel = "1", outcomeNegativeLevel = "0", explanatory = "x",
      diagnosticPredictor = "g", predictorLevel = "Alpha", predictorNegativeLevel = "Beta",
      showNomogram = TRUE
    )
  } else {
    c(list(
      outcome = "s", outcomeLevel = "1", elapsedtime = "t", cutp = "6, 12, 18",
      sc = TRUE, showSummaries = TRUE, showExplanations = TRUE
    ), switch(name, survival = list(explanatory = "g", loglog = TRUE),
              survivalcont = list(contexpl = "x", findcut = TRUE, residual_diagnostics = TRUE)))
  }
  opts[names(changes)] <- changes
  o <- do.call(object("Options")$new, opts)
  if (!is.null(path)) jsurv_engine_options(o)
  if (translate) {
    # Only generated labels should change. Never translate a user's group level.
    o$.__enclos_env__$private$.translator <- list(translate = function(text, ...) {
      if (identical(text, "{variable} is {level}")) return("{variable} = {level}")
      if (identical(text, "low")) return("LOW")
      if (identical(text, "high")) return("HIGH")
      if (identical(text, "95% CI")) return("INTERVAL")
      text
    })
  }
  m <- object("Class")$new(options = o, data = d, datasetId = "1", analysisId = 14L)
  if (!is.null(path)) m$.setStatePathSource(function() path)
  m$init()
  m$postInit()
  m
}

jsurv_transition_set <- function(model, name, value) {
  option <- model$options$option(name)
  option$value <- value
}

test_that("cleared selections erase clinical HTML across a saved rerun", {
  jsurv_local_engine()
  for (name in c("survival", "oddsratio", "survivalcont")) {
    panels <- switch(name,
      survival = c("clinicalInterpretationExplanation", "copyReadySentencesExplanation"),
      oddsratio = c("text", "text2", "diagnosticMetrics", "nomogram"),
      survivalcont = "residualDiagnosticsExplanation"
    )
    change <- if (name == "oddsratio") "outcomeNegativeLevel" else "outcome"
    path <- tempfile()
    initial <- jsurv_transition_model(name, path = path)
    initial$run()
    before <- jsurv_engine_results(initial)
    optional <- if (name == "oddsratio") c("diagnosticContingency", "plot_nomogram")
    for (key in optional) expect_true(before[[key]]$visible %in% c(0L, 2L))
    for (panel in panels) expect_gt(nchar(before[[panel]]$html$content), 50L)
    for (bad in list(NULL)) {   # a refused choice keeps the results: next test
      initial$.save()
      invalid <- jsurv_transition_model(name, stats::setNames(list(bad), change), path)
      expect_equal(invalid$options$compProtoBuf(initial$options$asProtoBuf()), change)
      invalid$.load()
      # Desktop can save an INITED response without ever calling .run().
      if (is.null(bad)) {
        preview <- jsurv_engine_results(invalid)
        for (key in optional) expect_true(preview[[key]]$visible %in% c(1L, 3L))
        for (panel in panels) {
          expect_identical(preview[[panel]]$html$content, "<div></div>", info = panel)
          expect_false(preview[[panel]]$stale, info = panel)
        }
      }
      invalid$run(noThrow = TRUE)
      after <- jsurv_engine_results(invalid)
      # A zero-row reply alone can leave the old cells in the desktop preview.
      for (key in optional) expect_true(after[[key]]$visible %in% c(1L, 3L))
      for (panel in panels) {
        expect_true(identical(after[[panel]]$html$content, "<div></div>"), info = panel)
        expect_true(after[[panel]]$visible %in% c(1L, 3L), info = panel)
      }
      invalid$.save()
      restored <- jsurv_transition_model(name, path = path)
      restored$.load()
      restored$run()
      again <- jsurv_engine_results(restored)
      for (key in optional) expect_true(again[[key]]$visible %in% c(0L, 2L))
      for (panel in panels) {
        expect_true(again[[panel]]$visible %in% c(0L, 2L), info = panel)
        expect_true(identical(again[[panel]]$html$content, before[[panel]]$html$content),
                    info = panel)
      }
    }
  }
})

test_that("a refused odds-ratio run keeps the saved results, and correcting the choice restores them", {
  jsurv_local_engine()
  panels <- c("text", "text2", "diagnosticMetrics", "nomogram")
  html <- function(results) vapply(panels, function(panel) results[[panel]]$html$content, "")
  path <- tempfile()
  initial <- jsurv_transition_model("oddsratio", path = path)
  initial$run()
  before <- jsurv_engine_results(initial)
  initial$.save()
  refused <- jsurv_transition_model("oddsratio", list(outcomeNegativeLevel = "1"), path)
  refused$.load()
  refused$run(noThrow = TRUE)
  expect_identical(refused$status, "error")
  after <- jsurv_engine_results(refused)
  for (key in c(panels, "diagnosticContingency", "plot_nomogram"))
    expect_true(after[[key]]$visible %in% c(0L, 2L), info = key)
  expect_identical(html(after), html(before))
  refused$.save()
  corrected <- jsurv_transition_model("oddsratio", path = path)
  corrected$.load()
  corrected$run()
  expect_identical(html(jsurv_engine_results(corrected)), html(before))
})

test_that("repeated survival runs drop obsolete notes, counts and images", {
  for (name in c("survival", "survivalcont", "singlearm")) {
    extra <- if (name != "singlearm") list(rmst_analysis = TRUE, rmst_tau = 12) else list()
    m <- jsurv_transition_model(name, extra)
    m$run()
    r <- m$results
    expect_equal(r$eventRecodeTable$asDF$n, c(70, 62, 0))
    if (name != "singlearm") {
      jsurv_transition_set(m, "landmark", 12)
      jsurv_transition_set(m, "uselandmark", TRUE)
      jsurv_transition_set(m, "rmst_tau", 120)
      m$run()
      expect_true("support" %in% names(r$rmstTable$notes))
      jsurv_transition_set(m, "uselandmark", FALSE)
      jsurv_transition_set(m, "rmst_tau", 12)
      m$run()
      expect_false("support" %in% names(r$rmstTable$notes))
      expect_false(any(c("landmark", "landmark_cohort") %in% names(r$medianTable$notes)))
    }
    jsurv_transition_set(m, "outcome", NULL)
    m$run()
    expect_true(all(is.na(r$eventRecodeTable$asDF$n)))
    expect_length(r$eventRecodeTable$notes, 0L)
    expect_identical(r$eventRecodeInfo$content, "<div></div>")
    for (image in Filter(function(x) inherits(x, "Image"), r$items))
      expect_true(is.null(image$state), info = image$name)
    jsurv_transition_set(m, "outcome", "s")
    m$run()
    expect_equal(r$eventRecodeTable$asDF$n, c(70, 62, 0))
  }
})

test_that("summary group labels use translated templates and only translate generated levels", {
  grouped <- jsurv_transition_model("survival", translate = TRUE)
  grouped$run()
  expect_true(any(grepl("g = Alpha", grouped$results$survTableSummary$content, fixed = TRUE)))
  expect_true(any(grepl("INTERVAL", grouped$results$survTableSummary$content, fixed = TRUE)))
  marker <- jsurv_transition_model("survivalcont", translate = TRUE)
  marker$run()
  for (panel in c("medianSummary", "survTableSummary")) {
    text <- marker$results[[panel]]$content
    expect_true(any(grepl("x = HIGH", text, fixed = TRUE)))
    expect_true(any(grepl("x = LOW", text, fixed = TRUE)))
    expect_true(any(grepl("INTERVAL", text, fixed = TRUE)))
  }
})

test_that("a refused odds-ratio run keeps the earlier model and diagnostic results", {
  m <- jsurv_transition_model("oddsratio")
  m$run()
  r <- m$results
  panels <- c("text", "text2", "diagnosticMetrics", "nomogram")
  before <- lapply(panels, function(panel) r[[panel]]$content)
  jsurv_transition_set(m, "outcomeNegativeLevel", "1")
  expect_error(m$run())
  for (panel in panels) expect_true(r[[panel]]$visible, info = panel)
  expect_identical(lapply(panels, function(panel) r[[panel]]$content), before)
  expect_false(is.null(r$plot$state))
  expect_false(is.null(r$plot_nomogram$state))
  jsurv_transition_set(m, "outcomeNegativeLevel", "0")
  jsurv_transition_set(m, "showNomogram", FALSE)
  m$run()
  expect_true(r$text2$visible)
  expect_false(r$diagnosticMetrics$visible)
  expect_false(r$nomogram$visible)
  jsurv_transition_set(m, "showNomogram", TRUE)
  m$run()
  for (panel in panels) {
    expect_true(r[[panel]]$visible)
    expect_gt(nchar(r[[panel]]$content), 50L)
  }
})
