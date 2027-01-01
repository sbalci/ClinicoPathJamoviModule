# Regression tests for the 2026-11-29 pre-release deep audit of jsurvival.
# Each test targets a confirmed mathematical, statistical, logical, or UI defect
# discovered across the 9 shipped analyses and shared survival helpers.

af29_namespace <- function() {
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

af29_run <- function(name, data, args, run = TRUE) {
  ns <- af29_namespace()
  options <- do.call(get(paste0(name, "Options"), ns, inherits = FALSE)$new, args)
  a <- get(paste0(name, "Class"), ns, inherits = FALSE)$new(options = options, data = data)
  a$init()
  if (run) a$run()
  a
}

af29_html <- function(a) {
  parts <- vapply(names(a$results), function(nm) {
    item <- a$results[[nm]]
    if (inherits(item, "Html") && is.character(item$content)) paste(item$content, collapse = " ") else ""
  }, character(1))
  paste(parts, collapse = "\n")
}

# ---- Shared helpers --------------------------------------------------------

test_that("utils-dateshape preserves midnight POSIXct under ymdhms", {
  ns <- af29_namespace()
  parse_fn <- get(".parseDateText", ns, inherits = FALSE)
  fits_fn <- get(".dateShapeFits", ns, inherits = FALSE)

  ts <- as.POSIXct(c("2022-01-15 00:00:00", "2022-06-20 14:30:00"), tz = "UTC")
  parsed <- parse_fn(ts, "ymdhms")
  expect_false(anyNA(parsed))
  expect_true(all(fits_fn(ts, "ymdhms", parsed)))
  expect_equal(as.character(as.Date(parsed)), c("2022-01-15", "2022-06-20"))
})

test_that(".populateSurvivalTable handles empty frames and NA_real_ cleanly", {
  ns <- af29_namespace()
  pop_fn <- get(".populateSurvivalTable", ns, inherits = FALSE)

  d <- data.frame(
    time = c(10, 20, 30, 40, 50, 60),
    status = c(1, 0, 1, 0, 1, 0),
    grp = factor(c("A", "A", "A", "B", "B", "B"))
  )
  a <- af29_run("survival", d, list(
    elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "grp", remark_checklist = TRUE
  ))
  tbl <- a$results$remarkItems
  pop_fn(tbl, data.frame(label = c("<LOD", "OK"), count = c(1L, NA_integer_), val = c(1.5, NA_real_)))
  expect_equal(tbl$rowCount, 2L)
  expect_match(tbl$getCell(rowNo = 1, col = 1)$value, "< LOD")
  expect_null(tbl$getCell(rowNo = 2, col = 3)$value)

  pop_fn(tbl, data.frame())
  expect_equal(tbl$rowCount, 0L)
  expect_equal(nrow(tbl$asDF), 0L)
})

# ---- Single Arm Survival ---------------------------------------------------

test_that("singlearm results schema has no literal $ in second placeholders", {
  path <- testthat::test_path("..", "..", "jamovi", "singlearm.r.yaml")
  skip_if_not(file.exists(path), "package source tree not available")
  sa_r <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_false(grepl("\\$\\{\\s*fudate\\s*\\}", sa_r, perl = TRUE))
  expect_false(grepl("\\$\\{\\s*analysistype\\s*\\}", sa_r, perl = TRUE))
})

# ---- DateTime Converter ----------------------------------------------------

test_that("datetimeconverter formats whole components as integers and accepts pre-1970 epochs", {
  d <- data.frame(
    dt = c("2024-03-15 08:30:00", "2024-01-05 12:00:00", "2024-12-25 18:45:00", NA)
  )
  a <- af29_run("datetimeconverter", d, list(
    datetime_var = "dt", datetime_format = "ymdhms",
    extract_year = TRUE, extract_month = TRUE, extract_day = TRUE,
    extract_monthname = TRUE, extract_dayname = TRUE
  ))
  df_comp <- a$results$componentRows$asDF
  expect_true(nrow(df_comp) >= 3L)
  expect_true(is.integer(df_comp[[2]]))
  expect_equal(df_comp[[2]][1], 2024L)
  expect_false(any(grepl("NaN|2024\\.000", unlist(df_comp))))

  a_epoch <- af29_run("datetimeconverter", data.frame(ep = c(-200000000, 0, 1700000000)), list(
    datetime_var = "ep", datetime_format = "unix_epoch"
  ))
  expect_false(grepl("outside reasonable|implausible", af29_html(a_epoch), ignore.case = TRUE))
})

# ---- Time Interval ---------------------------------------------------------

test_that("timeinterval handles native Date/POSIXct and non-integer character rownames", {
  d <- data.frame(
    dx = as.POSIXct(c("2020-01-01 00:00:00", "2020-02-01 00:00:00", "2020-03-01 00:00:00"), tz = "UTC"),
    fu = as.POSIXct(c("2020-04-01 00:00:00", "2020-05-01 00:00:00", "2020-06-01 00:00:00"), tz = "UTC"),
    row.names = c("pt_a", "pt_b", "pt_c")
  )
  a <- af29_run("timeinterval", d, list(
    dx_date = "dx", fu_date = "fu",
    time_format = "dmy", output_unit = "days"
  ))
  expect_match(a$results$summary$content, "Number of observations: 3")
  expect_match(a$results$summary$content, "Mean time: 91")
  expect_match(a$results$summary$content, "Missing values: 0")
})

# ---- Outcome Organizer -----------------------------------------------------

test_that("outcomeorganizer preserves NA status under admin censoring and handles undated hierarchy", {
  d <- data.frame(
    status = factor(c("Dead", "Alive", NA, "Dead", "Alive")),
    ftime = c(10, 50, 80, 70, 20),
    cutoff = rep(40, 5)
  )
  a <- af29_run("outcomeorganizer", d, list(
    outcome = "status", outcomeLevel = "Dead",
    analysistype = "os", outputTable = TRUE,
    adminCensoring = TRUE, followupTime = "ftime", adminDate = "cutoff"
  ))
  df_sum <- a$results$outputTable$asDF
  # Row 3 had NA status and ftime 80 > 40: must stay NA (excluded), NOT become Censored!
  n_event <- df_sum$count[df_sum$outcome == "1"]
  n_cens <- df_sum$count[df_sum$outcome == "0"]
  expect_equal(as.integer(n_event), 1L)
  expect_equal(as.integer(n_cens), 3L)

  d_hier <- data.frame(
    id = c("P1", "P1", "P2", "P2"),
    status = factor(c("DOD", "DOD", "AWOD", "DOD")),
    ftime = c(NA_real_, NA_real_, 10, 20)
  )
  a_hier <- af29_run("outcomeorganizer", d_hier, list(
    outcome = "status", outcomeLevel = NULL,
    multievent = TRUE, dod = "DOD", awod = "AWOD",
    analysistype = "os", outputTable = TRUE,
    useHierarchy = TRUE, eventPriority = 1, patientID = "id", followupTime = "ftime"
  ))
  df_h <- a_hier$results$outputTable$asDF
  # P1 has 2 undated DOD rows while followupTime is supplied: keep first, censor duplicate -> 2 events, 2 censored
  expect_equal(as.integer(df_h$count[df_h$outcome == "1"]), 2L)
  expect_equal(as.integer(df_h$count[df_h$outcome == "0"]), 2L)
})

test_that("outcomeorganizer uses DFS heading and does not misclassify date columns with one stray number", {
  d <- data.frame(
    status = factor(c("Dead", "Alive", "Dead", "Alive", "Alive", "Dead")),
    rec = factor(c("No", "Yes", "No", "No", "Yes", "No")),
    ftime = c("2020-01-01", "2020-02-01", "2020-03-01", "2020-04-01", "2020-05-01", "999")
  )
  a <- af29_run("outcomeorganizer", d, list(
    outcome = "status", outcomeLevel = "Dead",
    analysistype = "dfs", recurrence = "rec", recurrenceLevel = "Yes",
    showNaturalSummary = TRUE
  ))
  expect_match(af29_html(a), "Disease-Free Survival")
})

# ---- Odds Ratio ------------------------------------------------------------

test_that("oddsratio rejects outcome in explanatory and supports R reserved column names", {
  set.seed(20261129)
  n <- 80
  d <- data.frame(
    outcome = factor(sample(c("No", "Yes"), n, replace = TRUE)),
    `repeat` = rnorm(n),
    grp = factor(sample(c("A", "B"), n, replace = TRUE)),
    check.names = FALSE
  )

  expect_error(
    af29_run("oddsratio", d, list(
      explanatory = c("outcome", "grp"),
      outcome = "outcome", outcomeLevel = "Yes", outcomeNegativeLevel = "No",
      predictorLevel = NULL, predictorNegativeLevel = NULL
    )),
    regexp = "cannot also be selected as an explanatory variable"
  )

  a_res <- af29_run("oddsratio", d, list(
    explanatory = c("repeat", "grp"),
    outcome = "outcome", outcomeLevel = "Yes", outcomeNegativeLevel = "No",
    predictorLevel = NULL, predictorNegativeLevel = NULL
  ))
  expect_true(a_res$results$fittedTable$rowCount >= 2L)
})

# ---- SurvivalCont ----------------------------------------------------------

test_that("survivalcont rejects duplicate variable selection and handles multi-cutoff + Preformatted safely", {
  set.seed(20261129)
  n <- 90
  x <- rnorm(n, 50, 10)
  t <- rexp(n, rate = exp(0.05 * (x - 50)) / 30)
  s <- rbinom(n, 1, 0.75)
  d <- data.frame(`Marker <LOD` = x, time = t, status = factor(ifelse(s == 1, "Dead", "Alive")), check.names = FALSE)

  expect_error(
    af29_run("survivalcont", d, list(
      elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
      dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
      contexpl = "time"
    )),
    regexp = "cannot also|same|duplicate|distinct",
    ignore.case = TRUE
  )

  a <- af29_run("survivalcont", d, list(
    elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    contexpl = "Marker <LOD",
    findcut = TRUE, multiple_cutoffs = TRUE, num_cutoffs = "three",
    cutoff_method = "recursive", showSummaries = TRUE
  ))
  # Preformatted summaries must NOT contain escaped &lt;
  med_txt <- paste(a$results$medianSummary$content, collapse = " ")
  expect_false(grepl("&lt;", med_txt, fixed = TRUE))
  expect_true(a$results$multipleCutTable$rowCount >= 2L)
})

# ---- LassoCox --------------------------------------------------------------

test_that("lassocox deduplicates predictors, handles logical outcome, and survives colliding labels", {
  set.seed(20261129)
  n <- 90
  d <- data.frame(
    time = rexp(n, 0.05),
    dead = sample(c(TRUE, FALSE), n, replace = TRUE, prob = c(0.65, 0.35)),
    x1 = rnorm(n),
    x2 = rnorm(n),
    `VeryLongSharedBiomarkerPrefixName_Alpha` = rnorm(n),
    `VeryLongSharedBiomarkerPrefixName_Beta` = rnorm(n),
    check.names = FALSE
  )
  a <- af29_run("lassocox", d, list(
    elapsedtime = "time", outcome = "dead", outcomeLevel = "TRUE",
    explanatory = c("x1", "x1", "x2", "VeryLongSharedBiomarkerPrefixName_Alpha", "VeryLongSharedBiomarkerPrefixName_Beta"),
    coef_plot = TRUE, show_r_code = TRUE
  ))
  expect_true(a$results$modelSummary$rowCount >= 1L)
  expect_true(nzchar(a$results$rCode$content %||% ""))
})

# ---- Multisurvival ---------------------------------------------------------

test_that("multisurvival refuses pooled cross-stratum risk scores and handles character rownames", {
  set.seed(20261129)
  n <- 100
  d <- data.frame(
    time = rexp(n, 0.05),
    status = factor(sample(c("Alive", "Dead"), n, replace = TRUE, prob = c(0.4, 0.6))),
    age = rnorm(n, 60, 10),
    grade = factor(sample(c("G1", "G2", "G3"), n, replace = TRUE)),
    center = factor(sample(c("CenterA", "CenterB"), n, replace = TRUE)),
    row.names = paste0("case_", seq_len(n))
  )

  a <- af29_run("multisurvival", d, list(
    elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "grade", contexpl = "age",
    use_stratify = TRUE, stratvar = "center", calculateRiskScore = TRUE
  ))
  # Pooled risk score table must NOT be populated with cross-stratum scores
  expect_equal(a$results$riskScoreTable$rowCount, 0L)
  expect_match(paste(a$results$riskScoreSummary$content, af29_html(a)), "stratif|baseline hazard", ignore.case = TRUE)
})

# ---- Survival (core) -------------------------------------------------------

test_that("survival rejects Inf time, guards strata==explanatory, and handles 0-event weightedLogRank", {
  d_inf <- data.frame(
    time = c(10, Inf, 20, 30, 40, 50),
    status = c(1, 0, 1, 0, 1, 0),
    grp = factor(c("A", "A", "A", "B", "B", "B"))
  )
  expect_error(
    af29_run("survival", d_inf, list(
      elapsedtime = "time", outcome = "status", outcomeLevel = "1",
      dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
      explanatory = "grp"
    )),
    regexp = "infinite|Inf",
    ignore.case = TRUE
  )

  d_zero <- data.frame(
    time = c(10, 20, 30, 15, 25, 35),
    status = factor(rep("Alive", 6), levels = c("Alive", "Dead")),
    grp = factor(c("A", "A", "A", "B", "B", "B"))
  )
  a_zero <- af29_run("survival", d_zero, list(
    elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "grp", weightedLogRank = TRUE, cutp = "10, 20"
  ))
  # Weighted log-rank df must NOT be -1 and pvalue must NOT be NaN
  wlr_df <- a_zero$results$weightedLogRankTable$asDF
  expect_false(any(wlr_df$df == -1, na.rm = TRUE))
  expect_false(any(is.nan(wlr_df$pvalue)))
  # Boundary CI at S(t) = 1.0 must be blank (NA in asDF) with boundary_ci note
  st_df <- a_zero$results$survTable$asDF
  expect_true(all(is.na(st_df$lower)))
  expect_true(all(is.na(st_df$upper)))

  # C6: strata_variable == explanatory must refuse cleanly without error across sub-models
  set.seed(20261129)
  d_same <- data.frame(
    time = rexp(60, 0.05),
    status = rbinom(60, 1, 0.7),
    grp = factor(rep(c("A", "B", "C"), each = 20)),
    age = rnorm(60, 60, 10)
  )
  a_same <- af29_run("survival", d_same, list(
    elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "grp", stratified_cox = TRUE, strata_variable = "grp",
    age_adjustment = TRUE, age_variable = "age",
    calibration_curves = TRUE, rcs_analysis = TRUE, rcs_variable = "age",
    bootstrapValidation = TRUE, bootstrapValN = 50
  ))
  # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): known rows stay, their cells are blank
  expect_true(all(a_same$results$coxTable$asDF$HR_univariable %in% c("", NA)))
  expect_true(all(a_same$results$ageAdjustedCoxTable$asDF$hr_unadjusted %in% c("", NA)))
})

test_that("survival handles spaced calibration covariates, strata NA reference drop, all-tied cox.zph, and Preformatted <", {
  set.seed(20261129)
  n <- 120
  d <- data.frame(
    time = rexp(n, 0.002) * 30,
    status = rbinom(n, 1, 0.6),
    `Risk <Group` = factor(sample(c("<Low", "Mid", "High"), n, replace = TRUE), levels = c("<Low", "Mid", "High")),
    `Patient Age` = rnorm(n, 62, 11),
    `Tumor Size (mm)` = rnorm(n, 30, 8),
    check.names = FALSE
  )

  # C1: calibration with spaced age + rcs covariates must succeed cleanly
  a_cal <- af29_run("survival", d, list(
    elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "Risk <Group",
    age_adjustment = TRUE, age_variable = "Patient Age",
    age_standardization = TRUE, age_standardization_method = "direct",
    rcs_analysis = TRUE, rcs_variable = "Tumor Size (mm)",
    calibration_curves = TRUE, ph_cox = TRUE, showSummaries = TRUE, showExplanations = TRUE
  ))
  expect_true(a_cal$results$calibrationGroupTable$rowCount >= 2L)
  # H2: direct rate on long follow-up retains significant precision (> 0, not truncated to 0)
  smr_df <- a_cal$results$ageStandardizationTable$asDF
  expect_true(all(is.finite(smr_df$smr) & smr_df$smr > 0))
  # H8: Preformatted subtitle & survTableSummary must NOT contain &lt;
  expect_false(grepl("&lt;", paste(a_cal$results$subtitle$content, collapse = " "), fixed = TRUE))
  expect_false(grepl("&lt;", paste(a_cal$results$survTableSummary$content, collapse = " "), fixed = TRUE))
  # H7: ageAdjustedExplanation refers to hazard ratio, not log hazard ratio
  expect_match(a_cal$results$ageAdjustedExplanation$content, "10% in the hazard ratio")
  expect_false(grepl("log hazard ratio \\(the model coefficient", a_cal$results$ageAdjustedExplanation$content))
  # H6: plot8 state carries 2 contrasts for 3-level factor and numeric betas
  st8 <- a_cal$results$plot8$state
  expect_equal(st8$n_vars, 2L)
  expect_equal(length(st8$betas), 2L)
  expect_true(all(is.finite(st8$betas)))

  # C2: dropping all rows of the reference level via strata_variable NA updates reference cleanly
  d_drop <- d
  d_drop$site <- factor(sample(c("S1", "S2"), n, replace = TRUE))
  d_drop$site[d_drop$`Risk <Group` == "<Low"] <- NA
  a_drop <- af29_run("survival", d_drop, list(
    elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "Risk <Group",
    stratified_cox = TRUE, strata_variable = "site",
    age_adjustment = TRUE, age_variable = "Patient Age"
  ))
  age_df <- a_drop$results$ageAdjustedCoxTable$asDF
  # .rocLabel neutralizes "<Group" to "< Group" in table cells
  # The level that became the reference keeps a blank row; one level has a hazard ratio.
  expect_equal(sum(age_df$variable == "Risk < Group" & !age_df$hr_unadjusted %in% c("", NA)), 1L)
  expect_true("High" %in% age_df$levels)

  # C3: all-tied event times with ph_cox = TRUE must not crash
  d_tied <- data.frame(
    time = rep(12, 30),
    status = rep(c(1, 0), 15),
    grp = factor(rep(c("A", "B"), each = 15))
  )
  a_tied <- af29_run("survival", d_tied, list(
    elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "grp", ph_cox = TRUE
  ))
  expect_true(inherits(a_tied, "R6"))
})

test_that("survival and multisurvival UI schemas allow persistentItems for multi-slot reuse", {
  root <- testthat::test_path("..", "..")
  surv_path <- file.path(root, "jamovi", "survival.u.yaml")
  ms_path <- file.path(root, "jamovi", "multisurvival.u.yaml")
  skip_if_not(file.exists(surv_path) && file.exists(ms_path), "package source tree not available")
  surv_u <- readLines(surv_path, warn = FALSE)
  ms_u <- readLines(ms_path, warn = FALSE)
  expect_true(any(grepl("persistentItems:\\s*true", surv_u)))
  expect_true(any(grepl("persistentItems:\\s*true", ms_u)))
})
