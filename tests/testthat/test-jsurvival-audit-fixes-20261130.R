# Regression tests for the 2026-11-30 pre-library-submission statistical review of
# jsurvival. Each block failed on 1.1.6 and targets one confirmed defect.

af30_namespace <- function() {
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

af30_run <- function(name, data, args) {
  ns <- af30_namespace()
  options <- do.call(get(paste0(name, "Options"), ns, inherits = FALSE)$new, args)
  a <- get(paste0(name, "Class"), ns, inherits = FALSE)$new(options = options, data = data)
  a$init()
  a$run()
  a
}

af30_html <- function(a) {
  parts <- vapply(names(a$results), function(nm) {
    item <- a$results[[nm]]
    if (inherits(item, "Html") && is.character(item$content)) paste(item$content, collapse = " ") else ""
  }, character(1))
  paste(c(parts, .native_notice_text(a)), collapse = "\n")
}

af30_notes <- function(table) {
  paste(vapply(table$notes, function(n) n$note, character(1)), collapse = " | ")
}

af30_zero_event <- function() {
  set.seed(1)
  data.frame(t = c(rexp(20, 0.1), rexp(15, 0.1), runif(8, 1, 30)),
             s = c(rbinom(20, 1, 0.8), rbinom(15, 1, 0.8), rep(0, 8)),
             g = factor(rep(c("A", "B", "C"), c(20, 15, 8))))
}

# ---- Survival Analysis -------------------------------------------------------

test_that("survival blanks a zero-event group's divergent Cox HR and keeps it out of the narratives", {
  a <- af30_run("survival", af30_zero_event(), list(
    elapsedtime = "t", outcome = "s", outcomeLevel = "1", explanatory = "g",
    cutp = "5, 10", showSummaries = TRUE))
  cox <- a$results$coxTable$asDF
  expect_true(all(is.na(cox[3, c("hr", "lower", "upper", "p")])))                            # C: was 0.00 (0.00-Inf)
  expect_equal(round(unlist(cox[2, c("hr", "lower", "upper")], use.names = FALSE), 2), c(1.21, 0.57, 2.60))  # B: unchanged
  expect_match(af30_notes(a$results$coxTable), "Hazard ratio not estimable for C")
  # coxSummary is Preformatted; the two narratives are Html. The B rows prove they were written.
  text <- paste(c(a$results$coxSummary$content, af30_html(a)), collapse = "\n")
  expect_match(text, "the B group had an estimated hazard ratio")
  expect_no_match(text, "the C group had an estimated hazard ratio")
  expect_match(paste(a$results$copyReadySentencesExplanation$content, collapse = ""), "g: B vs A")
  expect_no_match(text, "g: C vs A")
})

test_that("survival blanks every contrast when the reference level has no events", {
  z <- af30_zero_event()
  z$g <- stats::relevel(z$g, "C")
  a <- af30_run("survival", z, list(
    elapsedtime = "t", outcome = "s", outcomeLevel = "1", explanatory = "g", cutp = "5, 10"))
  expect_identical(as.numeric(a$results$coxTable$asDF$hr[-1]), c(NA_real_, NA_real_))
  expect_match(af30_notes(a$results$coxTable), "not estimable for A, B")
})

test_that("survival leaves an estimable Cox HR unchanged", {
  a <- af30_run("survival", survival::lung, list(
    elapsedtime = "time", outcome = "status", outcomeLevel = "2", explanatory = "sex",
    timetypeoutput = "days"))
  expect_equal(round(unlist(a$results$coxTable$asDF[2, c("hr", "lower", "upper")], use.names = FALSE), 2), c(0.59, 0.42, 0.82))
  expect_no_match(af30_notes(a$results$coxTable), "not estimable")
})

test_that("survival says the default 12, 36, 60 are read in the selected unit, not rescaled", {
  a <- af30_run("survival", survival::lung, list(
    elapsedtime = "time", outcome = "status", outcomeLevel = "2", explanatory = "sex",
    timetypeoutput = "days"))
  expect_match(af30_notes(a$results$survTable), "for 1, 3 and 5 years enter 365, 1095, 1825")
  expect_no_match(af30_notes(a$results$medianTable), "scales cutpoints")
})

test_that("survival median summary reports an estimated lower limit with a missing upper one", {
  col <- subset(survival::colon, etype == 2)
  col$time_m <- col$time / 30.4375
  a <- af30_run("survival", col, list(
    elapsedtime = "time_m", outcome = "status", outcomeLevel = "1", explanatory = "rx"))
  txt <- paste(a$results$medianSummary$content, collapse = " ")
  expect_match(txt, "When rx is Lev, median survival is 70.7 [49.6 - not reached, 95% CI] months.", fixed = TRUE)
  # The median is where the KM curve reaches 50%, not where half the subjects had the event.
  expect_no_match(txt, "50% of subjects have experienced the event", fixed = TRUE)
  expect_match(txt, "first time at which estimated event-free probability is 50% or lower", fixed = TRUE)
})

test_that("survival discloses rows dropped for a missing explanatory value", {
  l2 <- survival::lung
  l2$ph.ecog[1:10] <- NA           # lung already has one missing ph.ecog
  l2$ph.ecog <- factor(l2$ph.ecog)
  a <- af30_run("survival", l2, list(
    elapsedtime = "time", outcome = "status", outcomeLevel = "2", explanatory = "ph.ecog",
    timetypeoutput = "days"))
  expect_match(af30_html(a), "11 row(s) were excluded before analysis: 0 with missing time and 11 with a missing explanatory value", fixed = TRUE)
})

# ---- Continuous Survival -----------------------------------------------------

test_that("survivalcont counts landmark exclusions separately from missing data", {
  df <- stats::na.omit(survival::lung[, c("time", "status", "age")])
  df$tm <- df$time / 30.4375
  a <- af30_run("survivalcont", df, list(
    elapsedtime = "tm", contexpl = "age", outcome = "status", outcomeLevel = "2",
    uselandmark = TRUE, landmark = 6))
  txt <- a$results$tCoxtext2$content
  expect_match(txt, "Missing = 0, Excluded by landmark = 72", fixed = TRUE)
})

test_that("survivalcont reports a defined 0% survival when every group is exhausted", {
  set.seed(2)
  x <- runif(100)
  t <- rexp(100, ifelse(x > 0.5, 1 / 5, 1 / 10))
  d2 <- data.frame(tm = t, ev = 1L, mk = x)
  a <- af30_run("survivalcont", d2, list(
    elapsedtime = "tm", contexpl = "mk", outcome = "ev", outcomeLevel = "1", findcut = TRUE,
    cutp = sprintf("%g, %g", 10, ceiling(max(t)) + 5)))
  s <- a$results$survTable$asDF
  expect_equal(sum(s$time == ceiling(max(t)) + 5), 2L)
  expect_equal(s$surv[s$time == ceiling(max(t)) + 5], c(0, 0))
})

test_that("survivalcont names tied quantile cut-offs as ties, not as small groups", {
  df <- stats::na.omit(survival::lung[, c("time", "status", "age")])
  set.seed(1)
  df$z <- ifelse(runif(nrow(df)) < .45, 0, round(rexp(nrow(df), .1), 1))
  a <- af30_run("survivalcont", df, list(
    elapsedtime = "time", contexpl = "z", outcome = "status", outcomeLevel = "2",
    timetypeoutput = "days", multiple_cutoffs = TRUE, cutoff_method = "quantile",
    num_cutoffs = "four", min_group_size = 5, cutp = "365"))
  html <- af30_html(a)
  expect_match(html, "1 of the 4 requested cut-off(s) coincided with another cut-off", fixed = TRUE)
  expect_no_match(html, "produced a group smaller than", fixed = TRUE)
})

test_that("survivalcont median summary drops the incorrect median definition", {
  df <- stats::na.omit(survival::lung[, c("time", "status", "age")])
  a <- af30_run("survivalcont", df, list(
    elapsedtime = "time", contexpl = "age", outcome = "status", outcomeLevel = "2",
    timetypeoutput = "days", findcut = TRUE))
  txt <- paste(a$results$medianSummary$content, collapse = " ")
  expect_true(nzchar(txt))
  expect_no_match(txt, "50% of subjects", fixed = TRUE)
})

# ---- Single Arm Survival -----------------------------------------------------

test_that("singlearm calls the mean of observed times what it is, not follow-up", {
  a <- af30_run("singlearm", survival::lung, list(
    elapsedtime = "time", outcome = "status", outcomeLevel = "2", person_time = TRUE,
    timetypeoutput = "days"))
  txt <- a$results$personTimeSummary$content
  expect_match(txt, "mean observed time (to event or censoring) of 305.23 days", fixed = TRUE)
  expect_no_match(txt, "average follow-up duration", fixed = TRUE)
})

# ---- Multivariable Survival --------------------------------------------------

test_that("multisurvival summaries count only variables outside interactions, consistently", {
  co <- survival::colon[survival::colon$etype == 2, ]
  co <- co[stats::complete.cases(co[, c("time", "status", "rx", "age", "nodes")]), ]
  co$sexf <- factor(ifelse(co$sex == 1, "Male", "Female"), levels = c("Male", "Female"))
  co$tm <- co$time / 30.4375
  a <- af30_run("multisurvival", co, list(
    elapsedtime = "tm", outcome = "status", outcomeLevel = "1",
    explanatory = c("rx", "sexf"), contexpl = c("age", "nodes"),
    interactions = list(c("rx", "sexf")), showNomogram = TRUE, cutp = "12, 36",
    showSummaries = TRUE))
  # rx and sexf are in an interaction; of age (p = 0.22) and nodes (p < 0.001) one is significant.
  clinical <- a$results$text$content
  natural <- a$results$multivariableCoxSummary$content
  for (txt in list(clinical, natural)) {
    expect_match(txt, "1 out of 2 factors showed statistically significant", fixed = TRUE)
    expect_match(txt, "Variables in an interaction are not counted in this summary", fixed = TRUE)
  }
  expect_match(a$results$nomogramSummary$content, "Apparent (in-sample) discrimination", fixed = TRUE)
})

# ---- Outcome Organizer -------------------------------------------------------

test_that("outcomeorganizer composite endpoint does not call every Alive patient censored", {
  df <- data.frame(
    rec = factor(c("Yes", "No", "Yes", "No", "No", "Yes", "Yes", "No", "Yes", "No")),
    dead = factor(c("Dead", "Dead", "Alive", "Alive", "Dead", "Alive", "Dead", "Alive", "Alive", "Alive")))
  a <- af30_run("outcomeorganizer", df, list(
    outcome = "dead", outcomeLevel = "Dead", analysistype = "pfs",
    recurrence = "rec", recurrenceLevel = "Yes"))
  tab <- a$results$eventRecodeTable$asDF
  expect_equal(as.character(tab$levels[tab$category == "Censored"]),
               "\"Alive\" (only without recurrence/progression)")
  expect_equal(as.integer(tab$n[tab$category == "Censored"]), 3L)
})
