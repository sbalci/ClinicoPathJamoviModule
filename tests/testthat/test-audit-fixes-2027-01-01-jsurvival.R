# Regression tests for 2027-01-01 independent audit fixes in jsurvival.

.audit_pkg_name <- function() {
  if (file.exists("DESCRIPTION")) {
    d <- read.dcf("DESCRIPTION")
    return(unname(d[1, "Package"]))
  }
  if (file.exists(file.path("..", "..", "DESCRIPTION"))) {
    d <- read.dcf(file.path("..", "..", "DESCRIPTION"))
    return(unname(d[1, "Package"]))
  }
  pkg <- testthat::testing_package()
  if (!nzchar(pkg)) stop("Cannot determine package name for audit regression test.")
  pkg
}

.audit_fn <- function(name) {
  get(name, envir = asNamespace(.audit_pkg_name()), inherits = FALSE)
}

test_that("singlearm personTimeTable keeps pre-laid-out intervals aligned", {
  sa <- .audit_fn("singlearm")
  set.seed(1)
  df40 <- data.frame(time = c(40, round(runif(79, 1, 39), 1)),
                     status = factor(sample(c("Alive", "Dead"), 80, TRUE)))
  pt40 <- sa(data = df40, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
             dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
             person_time = TRUE, time_intervals = "12, 36, 60")$personTimeTable$asDF
  expect_equal(pt40$interval, c("Overall (0-max)", "0-12", "12-36", "36-60", "60+"))
  expect_true(is.finite(pt40$person_time[4]))
  expect_true(is.na(pt40$person_time[5]))

  df10 <- data.frame(time = c(10, round(runif(79, 1, 9.9), 1)),
                     status = factor(sample(c("Alive", "Dead"), 80, TRUE)))
  pt10 <- sa(data = df10, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
             dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
             person_time = TRUE, time_intervals = "12, 36, 60")$personTimeTable$asDF
  expect_equal(pt10$interval[2], "0-12")
  expect_equal(pt10$person_time[2], sum(df10$time), tolerance = 1e-6)
  expect_true(all(is.na(pt10$person_time[3:5])))
})

test_that("multisurvival personTimeTable fills 0-12 when follow-up <= 12", {
  ms <- .audit_fn("multisurvival")
  set.seed(1)
  df10 <- data.frame(time = c(10, round(runif(79, 1, 9.9), 1)),
                     status = factor(sample(c("Alive", "Dead"), 80, TRUE)),
                     group = factor(sample(c("A", "B"), 80, TRUE)),
                     marker = rnorm(80, 50, 10))
  pt10 <- ms(data = df10, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
             dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
             explanatory = "group", contexpl = "marker",
             person_time = TRUE, time_intervals = "12, 36, 60")$personTimeTable$asDF
  row012 <- pt10[grepl("^0-1[02]", pt10$interval), , drop = FALSE]
  expect_equal(nrow(row012), 1L)
  expect_equal(row012$person_time[1], round(sum(df10$time), 2), tolerance = 1e-2)
})

test_that("survival and survivalcont medianTable rmean matches common horizon", {
  sv <- .audit_fn("survival")
  set.seed(42); n <- 150
  df <- data.frame(
    time = round(rexp(n, 0.02), 1) + 0.5,
    status = factor(sample(c("Alive", "Dead"), n, TRUE, c(0.45, 0.55))),
    grp = factor(sample(c("LongFU", "ShortFU"), n, TRUE))
  )
  df$time[df$grp == "ShortFU"] <- pmin(df$time[df$grp == "ShortFU"], 12)
  df$status[df$grp == "ShortFU" & df$time == 12] <- "Alive"
  df$time[df$grp == "LongFU"] <- pmin(df$time[df$grp == "LongFU"], 150)
  r <- sv(data = df, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
          dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
          explanatory = "grp", rmst_analysis = TRUE, rmst_tau = 0)
  med <- r$medianTable$asDF
  rmst <- r$rmstTable$asDF
  expect_true(all(med$rmean <= 12.01))
  expect_equal(med$rmean[med$factor == "ShortFU"], rmst$rmst[rmst$group == "ShortFU"], tolerance = 1e-6)
  expect_equal(med$rmean[med$factor == "LongFU"], rmst$rmst[rmst$group == "LongFU"], tolerance = 1e-6)
})

test_that("survival suppresses competing-risk export warning when export is off and discloses unstratified pairwise", {
  sv <- .audit_fn("survival")
  set.seed(123)
  df <- data.frame(time = round(rexp(80, 0.04), 1) + 0.5,
                   grade = factor(sample(c("G1", "G2"), 80, TRUE)),
                   strata = factor(sample(c("S1", "S2"), 80, TRUE)),
                   outcome = factor(sample(c("DOD", "DOOC", "AWOD"), 80, TRUE)))
  r_cr <- sv(data = df, elapsedtime = "time", outcome = "outcome", outcomeLevel = NULL,
             multievent = TRUE, dod = "DOD", dooc = "DOOC", awd = NULL, awod = "AWOD",
             analysistype = "compete", explanatory = "grade")
  notices <- paste(vapply(
    Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), r_cr$items),
    function(it) it$content, character(1)), collapse = " ")
  expect_false(grepl("Survival data export skipped", notices, fixed = TRUE))

  df_st <- data.frame(time = round(rexp(80, 0.04), 1) + 0.5,
                      grade = factor(sample(c("G1", "G2", "G3"), 80, TRUE)),
                      strata = factor(sample(c("S1", "S2"), 80, TRUE)),
                      status = factor(sample(c("Alive", "Dead"), 80, TRUE)))
  r_st <- sv(data = df_st, elapsedtime = "time", outcome = "status", outcomeLevel = "Dead",
             dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
             explanatory = "grade", stratified_cox = TRUE, strata_variable = "strata", pw = TRUE)
  expect_true("unstratified" %in% names(r_st$pairwiseTable$notes))
})

test_that("outcomeorganizer warns on TTP vital NA and handles 5th level cleanly", {
  oo <- .audit_fn("outcomeorganizer")
  df_ttp <- data.frame(
    vital = factor(c("Dead", "Alive", NA, "Dead", "Alive", "Dead", "Alive", "Dead")),
    prog  = factor(c("Yes", "No", "No", "Yes", "Yes", "No", "No", "Yes"))
  )
  r_ttp <- oo(data = df_ttp, outcome = "vital", outcomeLevel = "Dead",
              analysistype = "ttp", multievent = FALSE,
              dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
              recurrence = "prog", recurrenceLevel = "Yes", outputTable = TRUE)
  notices <- paste(vapply(
    Filter(function(it) inherits(it, "Notice") && isTRUE(it$visible), r_ttp$items),
    function(it) it$content, character(1)), collapse = " ")
  expect_match(notices, "TTP ignores missing or unassigned vital status", fixed = TRUE)

  df5 <- data.frame(vital = factor(c("DOD", "DOOC", "AWD", "AWOD", "Lost")))
  err <- tryCatch(
    oo(data = df5, outcome = "vital", analysistype = "os", multievent = TRUE,
       dod = "DOD", dooc = "DOOC", awd = "AWD", awod = "AWOD",
       outcomeLevel = NULL, recurrenceLevel = NULL),
    error = function(e) conditionMessage(e)
  )
  expect_match(err, "All four event categories are already assigned", fixed = TRUE)
  expect_false(grepl("one of: \\.", err))
})
