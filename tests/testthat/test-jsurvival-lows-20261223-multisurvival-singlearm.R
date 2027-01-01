# Regression tests for the LOW findings of the 2026-12-22 jsurvival module audit
# (multisurvival L-MS2/L-MS3/L-MS4, singlearm L-SA1/L-SA2).

lms_namespace <- function() {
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

lms_fn <- function(name) get(name, envir = lms_namespace(), inherits = FALSE)

lms_html <- function(res) {
  out <- character()
  walk <- function(x) {
    if (inherits(x, "Html") && is.character(x$content)) out <<- c(out, x$content)
    if (inherits(x, "Notice") && x$visible) out <<- c(out, x$content)
    if (inherits(x, "Group")) for (it in x$items) walk(it)
  }
  for (it in res$items) walk(it)
  gsub("\\s+", " ", gsub("<[^>]+>", " ", paste(c(out, .native_notice_text(res)), collapse = " ")))
}

# Run an analysis with a pseudo-translation: each msgid in `map` is replaced by
# its value, every other string stays English.
lms_translated <- function(analysis, data, map, ...) {
  ns <- lms_namespace()
  opts <- get(paste0(analysis, "Options"), envir = ns, inherits = FALSE)$new(...)
  meta <- list(domain = "messages", lang = "xx", plural_forms = "nplurals=2; plural=(n != 1)")
  opts$.__enclos_env__$private$.translator <- getFromNamespace("Translator", "jmvcore")$new(
    list(domain = "messages", locale_data = list(messages = stats::setNames(
      c(list(meta), lapply(unname(map), list)), c("", names(map))))))
  a <- get(paste0(analysis, "Class"), envir = ns, inherits = FALSE)$new(options = opts, data = data)
  a$init(); a$run()
  a$results
}

lms_colon <- function() {
  skip_if_not_installed("survival")
  d <- survival::colon[survival::colon$etype == 2, ]
  d$time_m <- d$time / 30.4375
  d$status2 <- factor(ifelse(d$status == 1, "Dead", "Alive"))
  d$rx <- factor(d$rx)
  d
}

lms_ms_args <- list(elapsedtime = "time_m", outcome = "status2", outcomeLevel = "Dead",
                    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
                    explanatory = "rx", contexpl = "nodes")

test_that("L-MS2: the apparent C-index sentence points only to an output that is shown", {
  d <- lms_colon()
  run <- function(...) do.call(lms_fn("multisurvival"),
    c(list(data = d), lms_ms_args, list(calculateRiskScore = TRUE, ...)))
  off <- run(ci_optimism = FALSE)$riskScoreMetrics$content
  expect_false(grepl("validation table", off, fixed = TRUE))
  expect_match(off, "turn on 'Optimism-corrected C-index (bootstrap)'", fixed = TRUE)
  on <- run(ci_optimism = TRUE, ci_optimism_boot = 20)$riskScoreMetrics$content
  expect_match(on, "see the Optimism-Corrected Discrimination (Harrell's C-index) table", fixed = TRUE)
})

test_that("L-MS3: under a landmark the median follow-up is stated from the landmark", {
  d <- lms_colon()
  res <- do.call(lms_fn("multisurvival"),
    c(list(data = d), lms_ms_args, list(uselandmark = TRUE, landmark = 6)))
  txt <- lms_html(res)
  expect_match(txt, "median follow-up of [0-9.]+ months from the landmark")
  plain <- do.call(lms_fn("multisurvival"), c(list(data = d), lms_ms_args))
  expect_match(lms_html(plain), "median follow-up of [0-9.]+ months \\(reverse")
})

test_that("L-MS4: multisurvival row labels, metrics line and time unit are translatable", {
  d <- lms_colon()
  map <- c(
    "{variable}: {level} (vs {reference})" = "XX {variable} {level} REF {reference}",
    "months" = "XXmonths",
    "Number in dataframe = {ndata}, Number in model = {nmodel}, Missing = {nmissing}, Excluded by landmark = {nlandmark}, Number of events = {nevents}, Concordance = {concordance}, R-squared = {rsq} (max possible = {rsqmax}), Likelihood ratio test = {lrt} (df = {df}, {p})" =
      "XXMETRICS {ndata}/{nmodel}/{nmissing}/{nlandmark}/{nevents}/{concordance}/{rsq}/{rsqmax}/{lrt}/{df}/{p}")
  res <- do.call(lms_translated, c(list("multisurvival", d, map), lms_ms_args,
    list(uselandmark = TRUE, landmark = 6, ac = TRUE, adjexplanatory = "rx", ac_summary = TRUE)))
  vars <- res$adjustedCoxTable$asDF$Variable
  expect_true("XX rx Lev REF Obs" %in% vars)
  expect_false(any(grepl("(vs ", vars, fixed = TRUE)))
  t2 <- res$text2$content
  expect_match(t2, "XXMETRICS 929/887/18/24/417/", fixed = TRUE)
  expect_false(grepl("Number in dataframe", t2, fixed = TRUE))
  expect_match(t2, "Landmark analysis at 6 XXmonths.", fixed = TRUE)
})

test_that("L-MS4: the English metrics line is unchanged by the translation step", {
  d <- lms_colon()
  res <- do.call(lms_fn("multisurvival"),
    c(list(data = d), lms_ms_args, list(uselandmark = TRUE, landmark = 6)))
  expect_match(res$text2$content,
    "Number in dataframe = 929, Number in model = 887, Missing = 18, Excluded by landmark = 24, Number of events = 417, Concordance = 0.633 (SE = 0.014), R-squared = ",
    fixed = TRUE)
})

lms_sa_data <- function() {
  skip_if_not_installed("survival")
  d <- survival::lung
  d$time_m <- d$time / 30.4375
  d$time_m[1:3] <- NA
  d$status2 <- factor(ifelse(d$status == 2, "Dead", "Alive"))
  d
}

test_that("L-SA1: singlearm landmark sentences use the translated time unit", {
  d <- lms_sa_data()
  res <- lms_translated("singlearm", d, c(months = "XXmonths"),
    elapsedtime = "time_m", outcome = "status2", outcomeLevel = "Dead",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    timetypeoutput = "months", uselandmark = TRUE, landmark = 3)
  txt <- lms_html(res)
  expect_match(txt, "at or before 3 XXmonths", fixed = TRUE)
  expect_false(grepl("at or before 3 months", txt, fixed = TRUE))
})

test_that("L-SA2: singlearm counts are whole translatable sentences, no English plural suffix", {
  d <- lms_sa_data()
  args <- list(elapsedtime = "time_m", outcome = "status2", outcomeLevel = "Dead",
               dod = NULL, dooc = NULL, awd = NULL, awod = NULL)
  txt <- lms_html(do.call(lms_fn("singlearm"), c(list(data = d), args)))
  expect_match(txt, "Time variable contains 3 missing value(s).", fixed = TRUE)
  expect_match(txt, "Excluded 3 observation(s) with missing time or outcome values.", fixed = TRUE)
  map <- c("Time variable contains {n} missing value(s). These observations will be excluded from the analysis." =
             "XX {n} eksik")
  tr <- lms_html(do.call(lms_translated, c(list("singlearm", d, map), args)))
  expect_match(tr, "XX 3 eksik", fixed = TRUE)
})
