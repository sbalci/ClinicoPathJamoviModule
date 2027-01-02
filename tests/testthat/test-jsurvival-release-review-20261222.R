# Regression tests for the 2026-12-22 jsurvival 1.2.0 pre-release review.
# Each block reproduces a defect found by running the analyses against
# independent oracles (survival, cmprsk, logistf, glmnet, hand calculation).

rr22_namespace <- function() {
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

rr22_fn <- function(name) get(name, envir = rr22_namespace(), inherits = FALSE)

rr22_html <- function(res) {
  out <- character()
  walk <- function(x) {
    if (inherits(x, "Html") && is.character(x$content)) out <<- c(out, x$content)
    if (inherits(x, "Group")) for (it in x$items) walk(it)
  }
  for (it in res$items) walk(it)
  gsub("\\s+", " ", gsub("<[^>]+>", " ", paste(out, collapse = " ")))
}

rr22_values <- function(output) unlist(output$.__enclos_env__$private$.values)

test_that("Firth forest plot is drawn and no false 'no finite odds ratios' warning appears", {
  set.seed(22)
  n <- 300
  df <- data.frame(
    Grade = factor(sample(c("G1", "G2", "G3"), n, TRUE)),
    Age = round(rnorm(n, 60, 10)),
    Sex = factor(sample(c("F", "M"), n, TRUE))
  )
  lp <- -1 + 0.8 * (df$Grade == "G2") + 1.6 * (df$Grade == "G3") + 0.02 * (df$Age - 60)
  df$Status <- factor(ifelse(runif(n) < plogis(lp), "Dead", "Alive"), levels = c("Alive", "Dead"))
  res <- rr22_fn("oddsratio")(
    data = df, explanatory = c("Grade", "Age", "Sex"), outcome = "Status",
    outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
    predictorLevel = NULL, predictorNegativeLevel = NULL, usePenalized = TRUE)
  expect_false(grepl("no finite, printable odds ratios", rr22_html(res), fixed = TRUE))
  expect_false(is.null(res$plot$state))
})

test_that("an Excel serial and a text date for the same day give the same instant", {
  dc <- rr22_fn("datetimeconverter")
  serial <- dc(data = data.frame(s = c(44197, 44287)), datetime_var = "s",
               datetime_format = "excel_serial", timezone = "Europe/Istanbul")
  text <- dc(data = data.frame(e = c("2021-01-01", "2021-04-01"), stringsAsFactors = FALSE),
             datetime_var = "e", datetime_format = "ymd", timezone = "Europe/Istanbul")
  ns <- rr22_values(serial$corrected_datetime_numeric)
  ne <- rr22_values(text$corrected_datetime_numeric)
  expect_equal(unname(ns), unname(ne))                # was 3 hours apart
  expect_equal(unname(ns[1]), 1609448400)             # 2021-01-01 00:00 Istanbul
})

test_that("multisurvival keeps the outcome-recode table when the Cox model is withheld", {
  skip_if_not_installed("survival")
  d <- survival::pbc[1:312, ]
  d$st <- factor(c("censored", "transplant", "dead")[d$status + 1])
  d$time_m <- d$time / 30.4375
  d$bili <- as.numeric(d$bili)
  d$albumin <- as.numeric(d$albumin)
  d$grp <- factor(ifelse(d$status == 0 & seq_len(nrow(d)) %% 40 == 0, "rare", "common"),
                  levels = c("common", "rare"))
  res <- rr22_fn("multisurvival")(
    data = d, elapsedtime = "time_m", outcome = "st", outcomeLevel = NULL,
    multievent = TRUE, analysistype = "overall", dod = "dead", dooc = "transplant",
    awd = "censored", awod = NULL, contexpl = c("bili", "albumin"), explanatory = "grp")
  recode <- res$eventRecodeTable$asDF
  expect_gt(nrow(recode), 0)
  expect_false(all(is.na(unlist(recode[, vapply(recode, is.numeric, logical(1)), drop = FALSE]))))
})

test_that("multisurvival names the index of prediction accuracy and never says 'not reached months'", {
  skip_if_not_installed("survival")
  skip_if_not_installed("riskRegression")
  d <- subset(survival::colon, etype == 2)
  d$status2 <- factor(ifelse(d$status == 1, "Dead", "Alive"))
  d$time_m <- d$time / 30.4375
  d$nodes <- as.numeric(d$nodes)
  res <- rr22_fn("multisurvival")(
    data = d, elapsedtime = "time_m", outcome = "status2", outcomeLevel = "Dead",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "rx", contexpl = "nodes",
    ac = TRUE, adjexplanatory = "rx", ac_method = "average", ac_summary = TRUE,
    show_survmetrics = TRUE)
  metrics <- res$survMetricsTable$asDF
  brier <- metrics$interpretation[grepl("Brier", metrics$metric)]
  expect_true(length(brier) > 0)
  expect_true(all(grepl("Index of prediction accuracy", brier) | grepl("no reference", brier)))
  expect_false(any(grepl("%+", brier, fixed = TRUE)))
  expect_false(grepl("not reached months", rr22_html(res), fixed = TRUE))
})

test_that("survivalcont does not suggest competing risks for a high event rate", {
  skip_if_not_installed("survival")
  d <- survival::veteran
  d$status2 <- factor(ifelse(d$status == 1, "Dead", "Alive"))
  d$karno <- as.numeric(d$karno)
  res <- rr22_fn("survivalcont")(
    data = d, elapsedtime = "time", outcome = "status2", outcomeLevel = "Dead",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL, contexpl = "karno",
    timetypeoutput = "days", cutp = "30, 90, 180")
  txt <- rr22_html(res)
  expect_false(grepl("Consider competing risks", txt, fixed = TRUE))
})

test_that("survival time-point sentences use one decimal for every percentage", {
  skip_if_not_installed("survival")
  d <- survival::lung
  d$status2 <- factor(ifelse(d$status == 2, "Dead", "Alive"))
  d$sex <- factor(d$sex, labels = c("M", "F"))
  d$time_m <- d$time / 30.4375
  res <- rr22_fn("survival")(
    data = d, elapsedtime = "time_m", outcome = "status2", outcomeLevel = "Dead",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL, explanatory = "sex",
    cutp = "12, 30", showSummaries = TRUE)
  txt <- paste(res$survTableSummary$content, collapse = " ")
  expect_true(nzchar(txt))
  pct <- regmatches(txt, gregexpr("[0-9]+(\\.[0-9]+)?%", txt))[[1]]
  pct <- pct[pct != "95%"]                            # the "95% CI" label
  expect_true(length(pct) > 0)
  expect_true(all(grepl("^[0-9]+\\.[0-9]%$", pct)))
})

test_that("an Excel serial time in a daylight-saving gap is left empty with the gap notice", {
  res <- rr22_fn("datetimeconverter")(
    data = data.frame(s = c(45361 + 2.5 / 24, 45361, 45362)), datetime_var = "s",
    datetime_format = "excel_serial", timezone = "America/New_York")
  char <- rr22_values(res$corrected_datetime_char)
  expect_true(is.na(char[1]))                         # 2024-03-10 02:30 does not exist in New York
  expect_equal(unname(char[2:3]), c("2024-03-10 00:00:00", "2024-03-11 00:00:00"))
  txt <- paste(rr22_html(res), .native_notice_text(res))
  expect_true(grepl("does not exist in the", txt, fixed = TRUE))
  expect_false(grepl("always use UTC regardless", txt, fixed = TRUE))
})

test_that("survival qualifies the model metrics when a hazard ratio is not estimable", {
  skip_if_not_installed("survival")
  d <- survival::lung
  d$time_m <- d$time / 30.4375
  d$ev <- factor(d$status)
  d$grp <- factor(ifelse(d$sex == 1, "M", "F"), levels = c("M", "F", "Z"))
  z <- d[1:8, ]
  z$grp <- factor("Z", levels = levels(d$grp))
  z$ev <- factor(1, levels = levels(d$ev))            # level Z: zero events
  z$time_m <- seq(2, 16, by = 2)
  res <- rr22_fn("survival")(
    data = rbind(d, z), elapsedtime = "time_m", outcome = "ev", outcomeLevel = "2",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL, explanatory = "grp")
  txt <- paste(res$tCoxtext2$content, collapse = " ")
  expect_true(grepl("Likelihood ratio test", txt, fixed = TRUE))
  expect_true(grepl("hazard ratio for Z could not be estimated", txt, fixed = TRUE))
})

test_that("multisurvival nomogram interaction axes use the user's variable names", {
  skip_if_not_installed("rms")
  d <- survival::lung
  d$status2 <- factor(ifelse(d$status == 2, "Dead", "Alive"))
  d$time_m <- d$time / 30.4375
  d$sexf <- factor(ifelse(d$sex == 1, "Male", "Female"), levels = c("Male", "Female"))
  res <- rr22_fn("multisurvival")(
    data = d, elapsedtime = "time_m", outcome = "status2", outcomeLevel = "Dead",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "sexf", contexpl = c("age", "ph.karno"),
    interactions = list(c("sexf", "ph.karno")), showNomogram = TRUE, cutp = "6,12")
  vars <- unique(as.character(res$nomogramPoints$asDF$variable))
  expect_true(any(grepl("(ph.karno=", vars, fixed = TRUE)))
  expect_false(any(grepl("ph_karno", vars, fixed = TRUE)))
})

test_that("outcomeorganizer states the counts after administrative censoring", {
  lv <- c("Alive w/o disease", "Alive w disease", "Dead of disease", "Dead other")
  df <- data.frame(
    `Vital Status` = factor(lv[c(1, 2, 3, 4, NA, 3, 1, 4, 2, 1)], levels = lv),
    FU = c(60, 24, 18, 30, 12, 40, 50, 8, 20, 70), Cut = 36, check.names = FALSE)
  res <- rr22_fn("outcomeorganizer")(
    data = df, outcome = "Vital Status", outcomeLevel = NULL, recurrenceLevel = NULL,
    multievent = TRUE, dod = "Dead of disease", dooc = "Dead other",
    awd = "Alive w disease", awod = "Alive w/o disease", analysistype = "compete",
    followupTime = "FU", adminCensoring = TRUE, adminDate = "Cut", diagnostics = TRUE)
  diag <- res$diagnosticsTable$asDF
  coding <- diag$result[diag$check == "Multievent coding"]
  expect_true(grepl("2 event(s), 5 censored", coding, fixed = TRUE))   # as coded
  expect_true(grepl("recoding steps: 1 event(s), 6 censored, 2 competing", coding, fixed = TRUE))
  recode <- res$eventRecodeTable
  expect_equal(as.numeric(recode$asDF$n[1:2]), c(1, 6))
  expect_true(grepl("Censored includes 1 record(s)", recode$notes$moved_to_censored$note, fixed = TRUE))
})

test_that("ISO timestamps with Z or an offset are flagged as instants", {
  res <- rr22_fn("datetimeconverter")(
    data = data.frame(d = c("2021-01-15T10:30:00Z", "2021-06-15T23:30:00+02:00"), stringsAsFactors = FALSE),
    datetime_var = "d", datetime_format = "auto", timezone = "Europe/Istanbul")
  char <- rr22_values(res$corrected_datetime_char)
  expect_equal(unname(char), c("2021-01-15 13:30:00", "2021-06-16 00:30:00"))
  txt <- rr22_html(res)
  expect_true(grepl("2 value(s) carry a UTC marker (Z) or a UTC offset", txt, fixed = TRUE))
  plain <- rr22_fn("datetimeconverter")(
    data = data.frame(d = c("2021-01-15 10:30:00", "2021-06-15 23:30:00"), stringsAsFactors = FALSE),
    datetime_var = "d", datetime_format = "auto", timezone = "Europe/Istanbul")
  expect_false(grepl("UTC marker", rr22_html(plain), fixed = TRUE))
})

test_that("outcomeorganizer translates the estimand in the Diagnostics coding row", {
  ns <- rr22_namespace()
  lv <- c("Alive w/o disease", "Alive w disease", "Dead of disease", "Dead other")
  df <- data.frame(`Vital Status` = factor(lv[c(1, 2, 3, 4, 3, 1)], levels = lv),
                   check.names = FALSE)
  opts <- get("outcomeorganizerOptions", envir = ns, inherits = FALSE)$new(
    outcome = "Vital Status", multievent = TRUE, dod = "Dead of disease",
    dooc = "Dead other", awd = "Alive w disease", awod = "Alive w/o disease",
    analysistype = "compete", diagnostics = TRUE)
  meta <- list(domain = "messages", lang = "xx", plural_forms = "nplurals=2; plural=(n != 1)")
  opts$.__enclos_env__$private$.translator <- getFromNamespace("Translator", "jmvcore")$new(
    list(domain = "messages", locale_data = list(messages = stats::setNames(
      list(meta, list("PSEUDO-estimand")), c("", "competing risks")))))
  a <- get("outcomeorganizerClass", envir = ns, inherits = FALSE)$new(options = opts, data = df)
  a$init(); a$run()
  coding <- a$results$diagnosticsTable$asDF$result[1]
  expect_true(startsWith(coding, "PSEUDO-estimand: "))   # was the English key
})

test_that("timeinterval treats Unix epoch input as settled dates, not an ambiguous format", {
  start <- as.numeric(as.POSIXct("2020-01-01", tz = "UTC")) + (0:39) * 86400 * 7
  d <- data.frame(dx = start, fu = start + 86400 * (100 + (0:39) * 5))
  res <- rr22_fn("timeinterval")(data = d, dx_date = "dx", fu_date = "fu",
                                 output_unit = "days", show_summary = TRUE)
  txt <- paste(rr22_html(res), .native_notice_text(res))
  expect_match(txt, "read as Unix epoch seconds", fixed = TRUE)
  expect_false(grepl("Clinical Summary withheld", txt, fixed = TRUE))
  expect_false(grepl("order of their day, month and year is unproven", txt, fixed = TRUE))
})

test_that("survivalcont reads the factory time points as typed and notes how to get years", {
  skip_if_not_installed("survival")
  d <- survival::veteran
  d$status2 <- factor(ifelse(d$status == 1, "Dead", "Alive"))
  d$karno <- as.numeric(d$karno)
  run <- function(...) rr22_fn("survivalcont")(
    data = d, elapsedtime = "time", outcome = "status2", outcomeLevel = "Dead",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL, contexpl = "karno",
    timetypeoutput = "days", findcut = TRUE, ...)
  res <- run(cutp = "12, 36, 60")
  tbl <- res$survTable
  expect_setequal(unique(as.numeric(tbl$asDF$time)), c(12, 36, 60))
  expect_match(tbl$notes$unit_default$note, "365, 1095, 1825", fixed = TRUE)
  own <- run(cutp = "30, 90")$survTable
  expect_null(own$notes$unit_default)
  expect_setequal(unique(as.numeric(own$asDF$time)), c(30, 90))
})

test_that("multisurvival fits the HR table from the hierarchical model when only a 3-way interaction is entered", {
  d <- survival::lung
  d <- d[complete.cases(d[, c("time", "status", "sex", "ph.ecog", "age")]), ]
  d$status2 <- factor(ifelse(d$status == 2, "Dead", "Alive"))
  d$sexf <- factor(ifelse(d$sex == 1, "Male", "Female"), levels = c("Male", "Female"))
  d$ecog <- factor(ifelse(d$ph.ecog >= 1, "ECOG1+", "ECOG0"))
  res <- rr22_fn("multisurvival")(
    data = d, elapsedtime = "time", outcome = "status2", outcomeLevel = "Dead",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = c("sexf", "ecog"), contexpl = "age",
    interactions = list(c("sexf", "ecog", "age")))
  tab <- res$fittedTable$asDF
  terms <- as.character(tab$variable)
  for (tm in c("ecog: ECOG1+ * age", "sexf: Female * age", "sexf: Female * ecog: ECOG1+"))
    expect_true(tm %in% terms, info = tm)
  # The main-effect HR is the one from the hierarchical Cox fit (sexf * ecog * age).
  fit <- survival::coxph(survival::Surv(time, status2 == "Dead") ~ sexf * ecog * age, data = d)
  expect_equal(tab$multi_hr[which(tab$level == "ECOG1+")], exp(coef(fit)[["ecogECOG1+"]]))
})

test_that("multisurvival nomogram keeps rms scale axes when another column cleans to their names", {
  skip_if_not_installed("rms")
  d <- survival::lung
  d$status2 <- factor(ifelse(d$status == 2, "Dead", "Alive"))
  d$LP <- d$time / 30.4375                   # the time column, not a predictor; cleans to "lp"
  res <- rr22_fn("multisurvival")(
    data = d, elapsedtime = "LP", outcome = "status2", outcomeLevel = "Dead",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    contexpl = c("age", "ph.karno"), showNomogram = TRUE, cutp = "6,12")
  expect_setequal(unique(as.character(res$nomogramPoints$asDF$variable)), c("age", "ph.karno"))
  # rms's linear-predictor axis is not renamed after the time column.
  expect_false("LP" %in% as.character(res$nomogramRisk$asDF$axis))
})
