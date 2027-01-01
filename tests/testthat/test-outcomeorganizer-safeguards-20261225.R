# Run the same public-wrapper checks in the umbrella and the standalone package.
oo25_package <- function() {
  description <- testthat::test_path("..", "..", "DESCRIPTION")
  if (file.exists(description)) read.dcf(description, fields = "Package")[1, 1]
  else testthat::testing_package()
}

oo25_data <- function() {
  data.frame(
    status = factor(c("DOOC", "DOD", "AWD", "DOD", "DOOC", "AWD", "AWOD", "DOD")),
    id = c(1, 1, 1, 2:6), time = c(2, 8, 1, 1, 1, 2, 3, 12), cut = 6
  )
}

oo25_options <- function(priority = 1L, admin = TRUE, hierarchy = TRUE) {
  list(outcome = "status", outcomeLevel = NULL, recurrenceLevel = NULL,
       analysistype = "compete", multievent = TRUE, dod = "DOD", dooc = "DOOC",
       awd = "AWD", awod = "AWOD", patientID = "id", useHierarchy = hierarchy,
       eventPriority = priority, followupTime = "time", adminCensoring = admin,
       adminDate = "cut", outputTable = TRUE, diagnostics = TRUE, visualization = TRUE,
       showNaturalSummary = TRUE)
}

oo25_run <- function(data, ...) {
  run <- getExportedValue(oo25_package(), "outcomeorganizer")
  do.call(run, c(list(data = data), oo25_options(...)))
}

oo25_values <- function(output) output$.__enclos_env__$private$.values[[1L]]

test_that("a different death time for each cause withholds all affected patient rows", {
  for (priority in 1:2) {
    for (order in list(1:8, c(2, 1, 3:8))) {
      data <- oo25_data()[order, ]
      rownames(data) <- as.character(seq(11, 18))
      for (cut in c(1, 2, 6, 8, 10)) {
        data$cut <- cut
        r <- oo25_run(data, priority)
        expected <- c(rep(NA_character_, 3), "Event", "Competing", rep("Censored", 3))
        expect_equal(as.character(oo25_values(r$addOutcome)), expected)
        expect_equal(oo25_values(r$addAdminTime), c(rep(NA_real_, 3), pmin(data$time[4:8], cut)))
        expect_equal(r$outputTable$asDF$count, c(3, 1, 1))
        expect_match(.native_notice_of(r, "STRONG_WARNING"), "Conflicting causes of death", fixed = TRUE)
        expect_match(.native_notice_of(r, "STRONG_WARNING"), "11, 12, 13", fixed = TRUE)
        expect_match(r$diagnosticsTable$asDF$result[1], "1 competing, 3 missing", fixed = TRUE)
        expect_false(grepl("left untouched", .native_notice_of(r, "WARNING"), fixed = TRUE))
      }
      r <- oo25_run(data, priority, admin = FALSE)
      expect_true(all(is.na(oo25_values(r$addOutcome)[1:3])))
      expect_equal(r$outputTable$asDF$count, c(2, 2, 1))
    }
  }
})

test_that("conflicts leaving no usable outcomes cannot produce a zero-event estimate", {
  data <- oo25_data()
  data$id[] <- 1
  expect_error(oo25_run(data), "Conflicting causes of death.*Check patient IDs")
  data$status[4:8] <- NA
  data$id[4:8] <- 2:6
  expect_error(oo25_run(data, priority = 2), "Conflicting causes of death.*Check patient IDs")
})

test_that("ties keep the chosen cause, repeated priority records keep their earliest event", {
  for (priority in 1:2) {
    data <- oo25_data()
    data$time[1:2] <- 2
    data$id[4:5] <- 2
    data$status[4:5] <- if (priority == 1L) "DOD" else "DOOC"
    data$time[4:5] <- c(4, 1)
    data$id[7:8] <- NA
    data$status[7:8] <- c("DOOC", "DOD")
    data$time[7:8] <- c(1, 2)
    for (order in list(1:8, c(2, 1, 3:8))) {
      r <- oo25_run(data[order, ], priority, admin = FALSE)
      expected <- rep("Censored", 8)
      expected[c(3 - priority, 5)] <- if (priority == 1L) "Event" else "Competing"
      expected[7:8] <- c("Competing", "Event")
      expect_equal(as.character(oo25_values(r$addOutcome)), expected[order])
      expect_false(any(grepl("Conflicting causes of death", .native_notice_of(r, "STRONG_WARNING"))))
    }
  }
})

test_that("nonfinite follow-up and cut-offs fail before export while NA stays missing", {
  for (bad in c(Inf, -Inf, NaN)) {
    data <- oo25_data()
    data$time[4] <- bad
    expect_error(oo25_run(data, hierarchy = FALSE), "Follow-up Time must be finite")
    expect_error(oo25_run(data, admin = FALSE), "Follow-up Time must be finite")
    data <- oo25_data()
    data$cut[4] <- bad
    expect_error(oo25_run(data, hierarchy = FALSE), "Administrative Censoring Time must be finite")
    expect_no_error(oo25_run(data, admin = FALSE, hierarchy = FALSE))
  }
  data <- oo25_data()
  data$time[4] <- NA_real_
  data$cut[5] <- NA_real_
  r <- oo25_run(data, hierarchy = FALSE)
  expect_equal(oo25_values(r$addAdminTime)[4:5], c(NA_real_, 1))
  expect_equal(as.character(oo25_values(r$addOutcome)[4:5]), c("Event", "Competing"))
})

test_that("the diagnostic labels pass through the active translator", {
  lookup <- function(name) get(name, envir = asNamespace(oo25_package()), inherits = FALSE)
  messages <- list("Multievent coding" = list("mapped-coding"),
                   "Hierarchy" = list("mapped-hierarchy"),
                   "Admin censoring" = list("mapped-cutoff"))
  translator <- getFromNamespace("Translator", "jmvcore")$new(
    list(locale_data = list(messages = messages)))
  options <- do.call(lookup("outcomeorganizerOptions")$new, oo25_options())
  options$.__enclos_env__$private$.translator <- translator
  analysis <- lookup("outcomeorganizerClass")$new(options = options, data = oo25_data())
  analysis$init()
  analysis$run()
  expect_equal(as.character(analysis$results$diagnosticsTable$asDF$check),
               c("mapped-coding", "mapped-hierarchy", "mapped-cutoff"))
})

test_that("a display change preserves a synchronized recoded column's title and values", {
  jsurv_local_engine()
  lookup <- function(name) get(name, envir = asNamespace(oo25_package()), inherits = FALSE)
  for (type in c("os", "compete")) {
    saved <- NULL
    expected <- if (type == "os") "overall survival" else "competing risks"
    for (diagnostics in c(TRUE, FALSE, TRUE)) {
      args <- oo25_options(admin = FALSE, hierarchy = FALSE)
      args$analysistype <- type
      args$diagnostics <- diagnostics
      options <- do.call(lookup("outcomeorganizerOptions")$new, args)
      output <- options$option("addOutcome")
      output$value <- list(value = TRUE, synced = if (is.null(saved)) list() else list("1"))
      model <- lookup("outcomeorganizerClass")$new(
        options = options, data = oo25_data(), datasetId = "1", analysisId = 2L
      )
      model$init()
      if (!is.null(saved)) {
        model$results$addOutcome$fromProtoBuf(saved, "diagnostics", character())
      }
      model$postInit()
      model$run()
      item <- jsurv_engine_results(model)$addOutcome
      column <- item$outputs$outputs[[1L]]
      expect_identical(column$title, sprintf("Recoded Outcome (%s)", expected))
      expect_false(column$stale)
      # Only the initial run sends data. Subsequent responses still send a title.
      expect_identical(column$incData, is.null(saved))
      saved <- item
    }
  }
})
