# Regression tests for the 2026-11-28 jjstatsplot module audit (advancedraincloud).
arc_txt <- function(h) gsub("\\s+", " ", gsub("<[^>]*>", " ", h))

test_that("change scores and responders use the measurement scale under log transform", {
    set.seed(2)
    long <- data.frame(id = factor(rep(1:20, 3)),
                       time = factor(rep(c("Pre", "Mid", "Post"), each = 20), levels = c("Pre", "Mid", "Post")))
    base <- rlnorm(20, log(50), 0.4)
    long$val <- c(base, base * runif(20, 0.6, 1.1), base * runif(20, 0.4, 1.2))
    pre <- long$val[long$time == "Pre"]; post <- long$val[long$time == "Post"]
    n_resp <- sum(100 * (post - pre) / pre <= -30)
    args <- list(data = long, y_var = "val", x_var = "time", id_var = "id",
                 show_change_scores = TRUE, baseline_group = "Pre", responder_threshold = -30)
    off <- arc_txt(do.call(advancedraincloud, c(args, log_transform = FALSE))$change_analysis$content)
    on  <- arc_txt(do.call(advancedraincloud, c(args, log_transform = TRUE))$change_analysis$content)
    expect_match(off, sprintf("%d / 20 evaluable", n_resp), fixed = TRUE)
    expect_match(on,  sprintf("%d / 20 evaluable", n_resp), fixed = TRUE)
    expect_match(on, sprintf("Mean change: %.3f", round(mean(post - pre), 3)), fixed = TRUE)
})

test_that("a group with one observation draws the fallback plot instead of crashing", {
    for (lev in list(c("A", "B", "B", "B", "B", "B"), c("B", "B", "A", "C", "C", "C", "B"))) {
        d <- data.frame(y = seq_along(lev) + 0.5, g = factor(lev, levels = unique(lev)))
        res <- advancedraincloud(data = d, y_var = "y", x_var = "g")
        f <- tempfile(fileext = ".png"); grDevices::png(f)
        expect_no_error(print(res$plot))
        grDevices::dev.off()
    }
})

test_that("statistics panels say Fill groups are pooled across X", {
    set.seed(4)
    df <- data.frame(score = rnorm(60), visit = factor(rep(c("V1", "V2", "V3"), 20)),
                     arm = factor(rep(c("Drug", "Placebo"), each = 30)))
    res <- advancedraincloud(data = df, y_var = "score", x_var = "visit", fill_var = "arm",
                             show_statistics = TRUE, show_comparisons = TRUE, show_effect_size = TRUE)
    for (it in c("statistics", "comparisons", "effect_sizes"))
        expect_match(arc_txt(res[[it]]$content), "levels of 'arm', pooled across all levels of 'visit'", fixed = TRUE)
    res0 <- advancedraincloud(data = df, y_var = "score", x_var = "visit", show_comparisons = TRUE)
    expect_false(grepl("pooled across", arc_txt(res0$comparisons$content), fixed = TRUE))
})

test_that("an empty notes panel is cleared with non-empty markup", {
    df <- data.frame(y = c(rnorm(10), rnorm(10, 1)), g = factor(rep(c("A", "B"), each = 10)))
    res <- advancedraincloud(data = df, y_var = "y", x_var = "g")
    expect_true(nzchar(res$analysisNotes$content))
})
