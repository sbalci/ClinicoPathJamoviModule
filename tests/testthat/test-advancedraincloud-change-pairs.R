test_that("advanced raincloud pairs the same subjects regardless of input column names", {
    data <- data.frame(
        visit = factor(rep(c("Baseline", "Week 4", "Week 12"), 2L),
                       levels = c("Baseline", "Week 4", "Week 12")),
        score = c(10, 13, 20, 20, 22, 15),
        subject = rep(c("A", "B"), each = 3L)
    )
    for (id_name in c("subject", "followup_group", "followup_value", "baseline_value", ".time_index")) {
        names(data)[3L] <- id_name
        result <- do.call(advancedraincloud, list(
            data = data, x_var = "visit", y_var = "score", id_var = id_name,
            show_change_scores = TRUE, baseline_group = "Baseline", responder_threshold = 50
        ))
        expect_equal(result$changeSummaryTable$asDF$n, 2)
        expect_equal(result$changeSummaryTable$asDF$mean, mean(c(20 - 10, 15 - 20)))
        expect_equal(result$responseTable$asDF$n, c(1L, 1L, 1L, 0L))
        expect_match(result$changeSummaryTable$notes$followup$note, "Week 12 (n = 2)", fixed = TRUE)
    }
})

test_that("advanced raincloud excludes exact zero from response percentages", {
    for (unit_scale in c(1, 1e-18)) {
        data <- data.frame(
            visit = factor(rep(c("Baseline", "Follow-up"), 4L)),
            score = c(1, 2, 1, 1.2, 0, 1, 1, 1) * unit_scale,
            subject = rep(letters[1:4], each = 2L)
        )
        for (use_log in c(FALSE, TRUE)) {
            result <- suppressMessages(advancedraincloud(
                data, x_var = "visit", y_var = "score", id_var = "subject",
                show_change_scores = TRUE, baseline_group = "Baseline",
                responder_threshold = 50, log_transform = use_log
            ))
            cases <- result$responseTable$asDF
            expect_equal(cases$n, c(1L, 3L, 0L, 1L))
            expect_equal(cases$denominator, c(3L, 4L, 4L, 4L))
            expect_equal(cases$percent[1], 1 / 3)
            changes <- c(1, 0.2, 1, 0) * unit_scale
            summary <- result$changeSummaryTable$asDF
            expect_equal(unname(as.numeric(summary[c("mean", "median", "sd")])) / unit_scale,
                         c(mean(changes), stats::median(changes), stats::sd(changes)) / unit_scale,
                         tolerance = 1e-12)
        }
    }
})
