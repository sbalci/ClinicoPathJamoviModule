# Regression tests for the LOW findings of the 2026-12-22 jsurvival module audit
# in oddsratio (L-OR1, L-OR2, I-OR1), lassocox (L-LC1) and outcomeorganizer (L-OO1).

lor_namespace <- function() {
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

lor_fn <- function(name) get(name, envir = lor_namespace(), inherits = FALSE)

lor_html <- function(res) {
  out <- character()
  walk <- function(x) {
    if (inherits(x, "Html") && is.character(x$content)) out <<- c(out, x$content)
    if (inherits(x, "Group")) for (it in x$items) walk(it)
  }
  for (it in res$items) walk(it)
  gsub("\\s+", " ", gsub("<[^>]+>", " ", paste(out, collapse = " ")))
}

lor_firth_data <- function() {
  set.seed(22)
  n <- 200
  df <- data.frame(x = rnorm(n), z = factor(sample(c("Neg", "Pos"), n, TRUE), levels = c("Neg", "Pos")))
  df$y <- factor(ifelse(runif(n) < plogis(-0.5 + 0.8 * df$x), "Dead", "Alive"), levels = c("Alive", "Dead"))
  df
}

test_that("L-OR1: the Firth forest plot drops a term whose lower limit is ~0 on the log axis", {
  skip_if_not_installed("logistf")
  ns <- lor_namespace()
  pm <- get("oddsratioClass", envir = ns, inherits = FALSE)$private_methods
  stub <- new.env(parent = ns)
  bind <- function(f) { environment(f) <- stub; f }
  stub$self <- list(options = list(translate = function(text, n = 1) text))   # for .()
  stub$private <- c(lapply(pm[c(".firthRows", ".originalNames", ".fmtP")], bind), list(
    # A lower limit of 1e-20 is finite and positive, and would stretch the axis to 1e-20.
    .firthEstimates = function(fit) data.frame(term = c("x", "zPos"), or = c(2, 0.5),
      lower = c(1.2, 1e-20), upper = c(3.5, 0.9), p = c(0.01, 0.04), stringsAsFactors = FALSE)))
  g <- bind(pm$.firthOrPlot)(lor_firth_data(), "y", c("x", "z"))
  expect_s3_class(g, "grob")
  labels <- unlist(lapply(g$grobs, function(x) if (inherits(x, "text")) x$label))
  expect_true(any(grepl("Extreme/non-plottable terms omitted: z", labels, fixed = TRUE)))
})

test_that("L-OR2: a failing Firth plot says it failed and why, not that the data have no finite OR", {
  skip_if_not_installed("logistf")
  testthat::local_mocked_bindings(
    arrangeGrob = function(...) stop("planted <grob> failure"), .package = "gridExtra")
  res <- lor_fn("oddsratio")(
    data = lor_firth_data(), explanatory = c("x", "z"), outcome = "y",
    outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
    predictorLevel = NULL, predictorNegativeLevel = NULL, usePenalized = TRUE)
  txt <- .native_notice_text(res)
  # a notice writes "<grob>" as "< grob>", so the client cannot read it as a tag
  expect_true(grepl("forest plot could not be drawn: planted < grob> failure", txt, fixed = TRUE))
  expect_false(grepl("no finite, printable odds ratios", txt, fixed = TRUE))
})

test_that("I-OR1: the model metrics and the Hosmer-Lemeshow text go through the translator", {
  ns <- lor_namespace()
  df <- lor_firth_data()
  opts <- get("oddsratioOptions", envir = ns, inherits = FALSE)$new(
    explanatory = c("x", "z"), outcome = "y", outcomeLevel = "Dead",
    outcomeNegativeLevel = "Alive")
  opts$.__enclos_env__$private$.translator <- list(
    translate = function(text, n = 1) paste0("[[", text, "]]"))
  a <- get("oddsratioClass", envir = ns, inherits = FALSE)$new(options = opts, data = df)
  a$init(); a$run()
  txt <- a$results$text2$content
  expect_true(grepl("[[Number in dataframe = 200, Number in model = 200", txt, fixed = TRUE))
  expect_true(grepl("H&amp;L = [[Chi-sq(", txt, fixed = TRUE) || grepl("H&L = [[Chi-sq(", txt, fixed = TRUE))
})

test_that("L-LC1: a discarded unclipped CV pass leaves no note, so a reused fit gives the same notes", {
  skip_if_not_installed("glmnet", minimum_version = "5.0")
  calls <- 0L
  real <- glmnet::cv.glmnet
  testthat::local_mocked_bindings(cv.glmnet = function(...) {
    calls <<- calls + 1L
    warning(sprintf("planted CV pass %d", calls), call. = FALSE)
    real(...)
  }, .package = "glmnet")
  set.seed(1)
  n <- 80
  d <- data.frame(a = rnorm(n), b = rnorm(n), c = rnorm(n))
  d$time <- exp(-3 * d$a + rnorm(n, 0, 0.05))   # near-perfect ordering: eta > 30, so clipped
  d$status <- factor(ifelse(runif(n) < 0.9, "Dead", "Alive"), levels = c("Alive", "Dead"))
  cache <- get(".lassocoxCvCache", envir = lor_namespace(), inherits = FALSE)
  rm(list = ls(cache, all.names = TRUE), envir = cache)
  run <- function(...) lor_fn("lassocox")(data = d, elapsedtime = "time", outcome = "status",
    outcomeLevel = "Dead", censorLevel = "Alive", explanatory = c("a", "b", "c"),
    lambda = "lambda.min", nfolds = 5, ...)
  first <- run()
  skip_if(calls < 2L, "this glmnet did not clip the lambda path")
  second <- run(showSummary = TRUE)
  expect_identical(cache$hits, 1L)
  notes <- function(r) regmatches(.native_notice_text(r), gregexpr("planted CV pass [0-9]+", .native_notice_text(r)))[[1]]
  expect_false("planted CV pass 1" %in% notes(first))   # the discarded pass
  expect_identical(notes(first), notes(second))
  expect_true(length(notes(first)) > 0)
})

test_that("L-OO1: TTP and composite coding rows state the counts after administrative censoring", {
  df <- data.frame(
    Vital = factor(c("Alive", "Dead", "Dead", "Alive", "Alive", "Dead", "Alive", "Dead"),
                   levels = c("Alive", "Dead")),
    Rec = factor(c("Yes", "No", "Yes", "Yes", "No", "No", "Yes", "Yes"), levels = c("No", "Yes")),
    FU = c(60, 24, 18, 50, 12, 40, 70, 8), Cut = 36)
  for (type in c("ttp", "pfs")) {
    res <- lor_fn("outcomeorganizer")(
      data = df, outcome = "Vital", outcomeLevel = "Dead", recurrence = "Rec",
      recurrenceLevel = "Yes", dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
      analysistype = type, followupTime = "FU",
      adminCensoring = TRUE, adminDate = "Cut", diagnostics = TRUE)
    rows <- res$diagnosticsTable$asDF$result
    row <- rows[startsWith(rows, paste0(toupper(type), ":"))]
    expect_length(row, 1L)
    expect_true(grepl("Final counts after all recoding steps:", row, fixed = TRUE), info = type)
  }
})
