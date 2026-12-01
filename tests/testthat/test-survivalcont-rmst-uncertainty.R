test_that("RMST shows the full horizon with blank uncertainty before any event", {
    set.seed(22)
    cohort <- data.frame(
        time = c(runif(40, 10, 30), runif(40, 2, 6)),
        event = c(rep(0L, 40), rbinom(40, 1, .8)),
        marker = seq_len(80)
    )
    fit <- survivalcont(
        data = cohort, elapsedtime = "time", outcome = "event", outcomeLevel = "1",
        dod = NULL, dooc = NULL, awd = NULL, awod = NULL, contexpl = "marker",
        findcut = TRUE, rmst_analysis = TRUE, rmst_tau = 1, showSummaries = TRUE
    )
    displayed <- fit$rmstTable$asDF
    expect_equal(displayed$rmst, c(1, 1))
    expect_equal(displayed$tau, c(1, 1))
    expect_true(all(is.na(displayed[c("se", "ci_lower", "ci_upper")])))
    expect_match(fit$rmstSummary$content, "Difference in RMST")
    expect_match(fit$rmstSummary$content, "confidence interval is unavailable")
    expect_false(grepl("95% CI: 0 to 0", fit$rmstSummary$content, fixed = TRUE))
})

test_that("RMST retains Greenwood uncertainty when events precede the horizon", {
    cohort <- data.frame(
        time = c(1, 2, 2, 3, 4, 5),
        event = c(1, 1, 0, 0, 1, 0),
        marker = c(5, 3, 4, 2, 6, 1)
    )
    fit <- survivalcont(
        data = cohort, elapsedtime = "time", outcome = "event", outcomeLevel = "1",
        dod = NULL, dooc = NULL, awd = NULL, awod = NULL, contexpl = "marker",
        rmst_analysis = TRUE, rmst_tau = 4
    )
    displayed <- fit$rmstTable$asDF
    km <- survival::survfit(survival::Surv(time, event) ~ 1, data = cohort)
    reference <- summary(km, rmean = 4)$table
    expect_equal(displayed$rmst, 19 / 6)
    expect_equal(displayed$se, unname(reference["se(rmean)"]))
    expect_lt(displayed$ci_lower, displayed$rmst)
    expect_gt(displayed$ci_upper, displayed$rmst)
})
