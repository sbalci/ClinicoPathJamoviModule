# Regression tests for the survivalcont LOW findings of the 2026-12-22 jsurvival
# module audit (L-SC1, L-SC3 to L-SC7).

lsc_namespace <- function() {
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

lsc_fn <- function(name) get(name, envir = lsc_namespace(), inherits = FALSE)

lsc_html <- function(res) {
  out <- character()
  walk <- function(x) {
    if (inherits(x, "Html") && is.character(x$content)) out <<- c(out, x$content)
    if (inherits(x, "Group")) for (it in x$items) walk(it)
  }
  for (it in res$items) walk(it)
  out <- c(out, .native_notice_text(res))
  gsub("\\s+", " ", gsub("<[^>]+>", " ", paste(out, collapse = " ")))
}

# A blanked cell ("") reads back from asDF as NA.
lsc_blank <- function(x) is.na(x) | x %in% ""

lsc_count <- function(text, pattern) lengths(regmatches(text, gregexpr(pattern, text, fixed = TRUE)))

lsc_veteran <- function() {
  d <- survival::veteran
  d$status2 <- factor(ifelse(d$status == 1, "Dead", "Alive"))
  d$karno <- as.numeric(d$karno)
  d
}

lsc_run <- function(data = lsc_veteran(), ...) lsc_fn("survivalcont")(
  data = data, elapsedtime = "time", outcome = "status2", outcomeLevel = "Dead",
  dod = NULL, dooc = NULL, awd = NULL, awod = NULL, contexpl = "karno",
  timetypeoutput = "days", findcut = TRUE, ...)

test_that("L-SC1: the multiple cut-off survival plot keeps no patient rows while it is hidden", {
  skip_if_not_installed("survival")
  off <- lsc_run(multiple_cutoffs = TRUE, sc = FALSE, residual_diagnostics = TRUE)
  expect_null(off$plotMultipleSurvival$state)            # was 137 patient rows
  expect_false(is.null(off$plotMultipleCutoffs$state))   # its histogram is visible
  expect_null(names(off$residualsPlot$state$martingale)) # row labels doubled the size
  on <- lsc_run(multiple_cutoffs = TRUE, sc = TRUE)
  expect_length(on$plotMultipleSurvival$state$time, nrow(survival::veteran))
})

test_that("L-SC3: survival limits at a 100% estimate are blank, not 100%-100%", {
  skip_if_not_installed("survival")
  d <- lsc_veteran()
  d$time <- d$time + 10                                  # no event before day 11
  res <- lsc_run(data = d, cutp = "5, 30", multiple_cutoffs = TRUE, cutoff_method = "quantile")
  st <- res$survTable$asDF
  at5 <- st$time == 5
  expect_true(all(st$surv[at5] == 1))
  expect_true(all(lsc_blank(st$lower[at5]) & lsc_blank(st$upper[at5])))
  expect_false(any(lsc_blank(st$lower[!at5])))           # ordinary limits are kept
  expect_match(res$survTable$notes$boundary_ci$note, "exactly 0% or 100%", fixed = TRUE)
  ms <- res$multipleSurvTable$asDF
  m5 <- ms$time_point == 5
  expect_true(all(lsc_blank(ms$surv_lower[m5]) & lsc_blank(ms$surv_upper[m5])))
  expect_false(is.null(res$multipleSurvTable$notes$boundary_ci))
  txt <- paste(res$survTableSummary$content, collapse = " ")
  expect_false(grepl("100%-100", txt, fixed = TRUE))
  expect_false(grepl(" .", txt, fixed = TRUE))
})

test_that("L-SC4: each small-sample condition is reported once", {
  skip_if_not_installed("survival")
  d <- lsc_veteran()
  set.seed(1)
  s <- d[sample(nrow(d), 18), ]
  s$karno <- rep(c(30, 40, 50, 60, 70), length.out = 18)
  txt <- lsc_html(lsc_run(data = s))
  expect_equal(lsc_count(txt, "Very Small Sample"), 1)
  expect_equal(lsc_count(txt, "Small Sample Size"), 0)       # n < 20 already said
  expect_equal(lsc_count(txt, "Very small sample size"), 0)  # was a third copy
  expect_equal(lsc_count(txt, "has only 5 unique values"), 1)
  expect_equal(lsc_count(txt, "Limited variability in continuous"), 0)
})

test_that("L-SC5: quantile cut-offs carry no multiplicity warning", {
  skip_if_not_installed("survival")
  res <- lsc_run(multiple_cutoffs = TRUE, cutoff_method = "quantile")
  notes <- res$multipleCutTable$notes
  expect_null(notes$multiplicity)
  expect_false(grepl("cut-point search", notes$logrank$note, fixed = TRUE))
  expect_match(notes$logrank$note, "quantiles of the marker", fixed = TRUE)
})

test_that("L-SC6: the person-time overall row names the landmark origin", {
  skip_if_not_installed("survival")
  lm <- lsc_run(person_time = TRUE, uselandmark = TRUE, landmark = 30)
  expect_equal(lm$personTimeTable$asDF$interval[1], "Overall (from landmark)")
  plain <- lsc_run(person_time = TRUE)
  expect_equal(plain$personTimeTable$asDF$interval[1], "Overall (0-max)")
})

test_that("L-SC7: the time unit and the landmark exclusion label are translated", {
  skip_if_not_installed("survival")
  ns <- lsc_namespace()
  opts <- get("survivalcontOptions", envir = ns, inherits = FALSE)$new(
    elapsedtime = "time", outcome = "status2", outcomeLevel = "Dead",
    contexpl = "karno", timetypeoutput = "days", findcut = TRUE,
    uselandmark = TRUE, landmark = 30)
  meta <- list(domain = "messages", lang = "xx", plural_forms = "nplurals=2; plural=(n != 1)")
  opts$.__enclos_env__$private$.translator <- getFromNamespace("Translator", "jmvcore")$new(
    list(domain = "messages", locale_data = list(messages = stats::setNames(
      list(meta, list("PSEUDO-days"), list("PSEUDO-excluded")),
      c("", "days", "Excluded by landmark")))))
  a <- get("survivalcontClass", envir = ns, inherits = FALSE)$new(options = opts, data = lsc_veteran())
  a$init(); a$run()
  expect_match(a$results$survTable$notes$landmark$note, "30 PSEUDO-days", fixed = TRUE)
  expect_match(a$results$tCoxtext2$content, "PSEUDO-excluded = ", fixed = TRUE)
  expect_false(grepl("Excluded by landmark", a$results$tCoxtext2$content, fixed = TRUE))
})
