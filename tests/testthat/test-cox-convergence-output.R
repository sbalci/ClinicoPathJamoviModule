.reliableCoxAnalysis <- function(name, data, ...) {
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) read.dcf(description, "Package")[1, 1]
        else testthat::testing_package()
    fun <- getExportedValue(package, name)
    suppressWarnings(fun(
        data = data, elapsedtime = "time", outcome = "event", outcomeLevel = "1",
        dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
        contexpl = "marker", showSummaries = TRUE, ...
    ))
}

test_that("an ordered event sequence cannot produce a copy-ready continuous Cox estimate", {
    # Each next event is at the smallest remaining marker. Increasingly
    # negative coefficients increase the partial likelihood without a finite maximum.
    d <- data.frame(time = 1:60, event = 1L, marker = 1:60)
    expect_warning(survival::coxph(survival::Surv(time, event) ~ marker, d),
                   "did not converge|coefficient may be infinite")
    r <- .reliableCoxAnalysis("survivalcont", d, residual_diagnostics = TRUE)
    # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE (same class): known rows stay, their cells are blank
    expect_true(all(r$coxTable$asDF$HR_univariable %in% c("", NA)))
    expect_equal(r$residualsTable$rowCount, 0L)
    expect_match(r$strongWarnings$content, "Cox model did not converge")
    expect_false(grepl("is multiplied by", r$coxSummary$content, fixed = TRUE))
})

test_that("a nonconvergent multivariable model cannot imply a null association", {
    d <- data.frame(time = 1:60, event = 1L, marker = 1:60)
    r <- .reliableCoxAnalysis("multisurvival", d, show_survmetrics = TRUE)
    expect_length(shown_values(r$fittedTable, c("column1", "column2")), 0)
    expect_length(shown_values(r$survMetricsTable, "metric"), 0)
    expect_match(r$strongWarnings$content, "estimates are withheld")
    expect_false(grepl("No statistically significant associations",
                       r$multivariableCoxSummary$content, fixed = TRUE))
})

test_that("ordinary Cox fits retain their estimates", {
    d <- data.frame(time = survival::lung$time, event = survival::lung$status == 2,
                    marker = survival::lung$age)
    d$event <- as.integer(d$event)
    reference <- exp(stats::coef(survival::coxph(survival::Surv(time, event) ~ marker, d)))
    continuous <- .reliableCoxAnalysis("survivalcont", d)
    multivariable <- .reliableCoxAnalysis("multisurvival", d)
    parse_hr <- function(x) as.numeric(sub(" .*", "", x))
    expect_equal(parse_hr(continuous$coxTable$asDF$HR_univariable), unname(round(reference, 3)))
    expect_equal(parse_hr(multivariable$fittedTable$asDF$column5), unname(round(reference, 2)))
})

test_that("Cox outputs clear after a failed refit and return after recovery", {
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) read.dcf(description, "Package")[1, 1]
        else testthat::testing_package()
    ns <- asNamespace(package)
    stable <- data.frame(time = survival::lung$time, event = as.integer(survival::lung$status == 2),
                         marker = survival::lung$age)
    unstable <- data.frame(time = 1:60, event = 1L, marker = 1:60)
    options <- get("multisurvivalOptions", ns, inherits = FALSE)$new(
        elapsedtime = "time", outcome = "event", outcomeLevel = "1", contexpl = "marker",
        show_survmetrics = TRUE, calculateRiskScore = TRUE, hr = TRUE, ph_cox = TRUE)
    analysis <- get("multisurvivalClass", ns, inherits = FALSE)$new(options = options, data = stable)
    capture_values <- function() analysis$results$addRiskScore$.__enclos_env__$private$.values[[1]]
    suppressWarnings(analysis$run())
    expect_gt(length(shown_values(analysis$results$survMetricsTable, "metric")), 0)
    expect_false(is.null(analysis$results$plot$state))
    expect_true(any(is.finite(capture_values())))

    analysis$.__enclos_env__$private$.data <- unstable
    suppressWarnings(analysis$run())
    expect_length(shown_values(analysis$results$survMetricsTable, "metric"), 0)
    expect_null(analysis$results$plot$state)
    expect_true(all(is.na(capture_values())))

    analysis$.__enclos_env__$private$.data <- stable
    suppressWarnings(analysis$run())
    expect_gt(length(shown_values(analysis$results$survMetricsTable, "metric")), 0)
    expect_false(is.null(analysis$results$plot$state))
    expect_true(any(is.finite(capture_values())))
})
