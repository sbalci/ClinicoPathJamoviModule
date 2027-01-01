library(testthat)

# An empty "Predictor Positive Level" must make the diagnostic metrics WAIT for the
# user's choice. The positive level used to be guessed (keyword match on
# "Positive"/"Yes"/"High"/..., else the second factor level), and a wrong guess
# silently swaps sensitivity with 1 - specificity. With `allowNone: true` the jamovi
# client now sends NULL for an empty box, so NULL is the path a GUI user takes.

strip <- function(x) gsub("[[:space:]]+", " ", gsub("<[^>]*>", " ", paste(as.character(x), collapse = " ")))
diag_txt <- function(res) strip(res$diagnosticMetrics$content)
notice_txt <- function(res, type = NULL) {
    shown <- .native_notices(res)
    if (!is.null(type)) shown <- shown[.native_notice_types(res) %in% type]
    strip(vapply(shown, function(n) n$content, character(1)))
}
info_txt <- function(res) notice_txt(res, "INFO")
# The estimates of the diagnostic table as shown: "" where nothing was computed.
diag_est <- function(res) vapply(c("sensitivity", "specificity", "positive_lr", "negative_lr"),
    function(key) as.character(res$diagnosticTable$getCell(rowKey = key, col = "est")$value), character(1))
no_metrics <- rep("", 4L)
quietly <- function(expr) {
    f <- tempfile(); sink(f); on.exit(sink(), add = TRUE); suppressWarnings(force(expr))
}

or_df <- function(n = 240, seed = 11) {
    set.seed(seed)
    d <- data.frame(grade = factor(sample(c("Low", "High"), n, TRUE)),
                    age = round(rnorm(n, 60, 10), 1))
    lp <- -1 + 0.9 * (d$grade == "High") + 0.02 * (d$age - 60)
    d$dead <- factor(ifelse(rbinom(n, 1, plogis(lp)) == 1, "Dead", "Alive"),
                     levels = c("Alive", "Dead"))
    d
}
level_counts <- function(x) {
    tb <- table(x)
    paste(sprintf("%s (n = %d)", names(tb), as.integer(tb)), collapse = ", ")
}

test_that("an empty predictor positive or negative level leaves the diagnostic metrics waiting; the model still runs", {
    d <- or_df()
    counts <- level_counts(d$grade)
    expect_identical(counts, "High (n = 123), Low (n = 117)")

    for (empty in list(NULL, NA_character_, "", c("High", "Low"))) {
        res <- quietly(oddsratio(data = d, explanatory = c("grade", "age"), outcome = "dead",
                                 outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
                                 diagnosticPredictor = "grade",
                                 predictorLevel = empty, predictorNegativeLevel = "Low",
                                 showNomogram = TRUE))
        label <- paste("predictorLevel =", deparse(empty))

        dtxt <- diag_txt(res)
        expect_match(dtxt, "waiting", fixed = TRUE, label = label)
        expect_match(dtxt, "Predictor Positive Level", fixed = TRUE, label = label)
        expect_match(dtxt, "Predictor Negative Level", fixed = TRUE, label = label)
        expect_match(dtxt, counts, fixed = TRUE, label = label)
        # No metric is computed from a guessed level.
        expect_identical(unname(diag_est(res)), no_metrics, label = label)
        expect_false(grepl("automatically detected", dtxt, fixed = TRUE), label = label)

        # INFO notice, not an error or a warning.
        itxt <- info_txt(res)
        expect_match(itxt, "Predictor Positive Level", fixed = TRUE, label = label)
        expect_match(itxt, "Predictor Negative Level", fixed = TRUE, label = label)
        expect_match(itxt, "'grade'", fixed = TRUE, label = label)
        expect_match(itxt, counts, fixed = TRUE, label = label)
        expect_false(grepl("Predictor Positive Level",
                           notice_txt(res, c("ERROR", "STRONG_WARNING", "WARNING")), fixed = TRUE))

        # The logistic model, odds ratios and nomogram are unaffected.
        expect_true(any(is.finite(res$fittedTable$asDF$multi_or)), label = label)
        expect_match(itxt, "Odds ratio analysis completed", fixed = TRUE)
        expect_false(is.null(res$plot_nomogram$state), label = label)

        # Also verify when predictorNegativeLevel is empty while predictorLevel is set
        res_neg <- quietly(oddsratio(data = d, explanatory = c("grade", "age"), outcome = "dead",
                                     outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
                                     diagnosticPredictor = "grade",
                                     predictorLevel = "High", predictorNegativeLevel = empty,
                                     showNomogram = TRUE))
        expect_match(diag_txt(res_neg), "waiting", fixed = TRUE)
        expect_identical(unname(diag_est(res_neg)), no_metrics)
    }
})

test_that("with no Diagnostic Predictor chosen, the message says where the level list lives", {
    # predictorLevel is a LevelSelector bound to the Diagnostic Predictor box, so
    # when the first explanatory variable is used by default the GUI cannot offer
    # its levels until that variable is placed in the box.
    d <- or_df()
    res <- quietly(oddsratio(data = d, explanatory = "grade", outcome = "dead",
                             outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
                             predictorLevel = NULL, predictorNegativeLevel = NULL,
                             showNomogram = TRUE))
    dtxt <- diag_txt(res)
    expect_match(dtxt, "waiting", fixed = TRUE)
    expect_match(dtxt, level_counts(d$grade), fixed = TRUE)
    expect_match(dtxt, "Diagnostic Predictor", fixed = TRUE)
    expect_identical(unname(diag_est(res)), no_metrics)
})

test_that("a chosen predictor positive and negative level pair gives the epiR::epi.tests() metrics", {
    skip_if_not_installed("epiR")
    d <- or_df()
    for (pos in c("High", "Low")) {
        neg <- setdiff(c("High", "Low"), pos)
        res <- quietly(oddsratio(data = d, explanatory = "grade", outcome = "dead",
                                 outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
                                 diagnosticPredictor = "grade",
                                 predictorLevel = pos, predictorNegativeLevel = neg,
                                 showNomogram = TRUE))
        tb <- table(factor(d$grade, levels = c(pos, neg)),
                    factor(d$dead, levels = c("Dead", "Alive")))
        det <- as.data.frame(epiR::epi.tests(
            matrix(as.vector(t(tb)), nrow = 2, byrow = TRUE))$detail)
        ref <- function(s) as.numeric(det[det$statistic == s, c("est", "lower", "upper")][1, ])
        se <- ref("se"); sp <- ref("sp"); lp <- ref("lr.pos"); ln <- ref("lr.neg")

        txt <- diag_txt(res)
        shown <- res$diagnosticTable$asDF
        expect_equal(shown$est,   c(se[1], sp[1], lp[1], ln[1]), tolerance = 1e-6)
        expect_equal(shown$lower, c(se[2], sp[2], lp[2], ln[2]), tolerance = 1e-6)
        expect_equal(shown$upper, c(se[3], sp[3], lp[3], ln[3]), tolerance = 1e-6)
        expect_match(txt, "is treated as a positive test result as specified", fixed = TRUE)
        expect_false(grepl("waiting", txt, fixed = TRUE))
    }
})

test_that("a predictor level that is not a level of the predictor or equals the opposite level keeps its error message", {
    d <- or_df()
    res <- quietly(oddsratio(data = d, explanatory = "grade", outcome = "dead",
                             outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
                             diagnosticPredictor = "grade",
                             predictorLevel = "Medium", predictorNegativeLevel = "Low",
                             showNomogram = TRUE))
    msg <- "The selected positive predictor level 'Medium' is not present among paired complete observations. Available levels: High, Low."
    table_note <- function(x) strip(vapply(x$diagnosticTable$notes, function(n) n$note, character(1)))
    expect_match(table_note(res), msg, fixed = TRUE)
    expect_match(notice_txt(res, "WARNING"), msg, fixed = TRUE)
    expect_identical(unname(diag_est(res)), no_metrics)
    expect_false(grepl("waiting", paste(diag_txt(res), table_note(res), notice_txt(res)), fixed = TRUE))

    res_neg <- quietly(oddsratio(data = d, explanatory = "grade", outcome = "dead",
                                 outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
                                 diagnosticPredictor = "grade",
                                 predictorLevel = "High", predictorNegativeLevel = "Medium",
                                 showNomogram = TRUE))
    msg_neg <- "The selected negative predictor level 'Medium' is not present among paired complete observations. Available levels: High, Low."
    expect_match(table_note(res_neg), msg_neg, fixed = TRUE)
    expect_match(notice_txt(res_neg, "WARNING"), msg_neg, fixed = TRUE)

    res_same <- quietly(oddsratio(data = d, explanatory = "grade", outcome = "dead",
                                  outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
                                  diagnosticPredictor = "grade",
                                  predictorLevel = "High", predictorNegativeLevel = "High",
                                  showNomogram = TRUE))
    msg_same <- "Predictor positive and negative levels for 'grade' must be different (both set to 'High')."
    expect_match(table_note(res_same), msg_same, fixed = TRUE)
    expect_match(notice_txt(res_same, "WARNING"), msg_same, fixed = TRUE)
})

test_that("multi-level outcome and multi-level diagnostic predictor exclude unselected levels with a warning rather than pooling", {
    d <- or_df()
    # Add 20 rows with a 3rd outcome level "Lost" and a 3rd predictor level "Intermediate"
    d_extra <- data.frame(
        grade = factor(c(as.character(d$grade), rep("Intermediate", 15), rep("High", 20)),
                       levels = c("Low", "Intermediate", "High")),
        age = c(d$age, rep(60, 35)),
        dead = factor(c(as.character(d$dead), rep("Alive", 15), rep("Lost", 20)),
                      levels = c("Alive", "Dead", "Lost"))
    )

    res <- quietly(oddsratio(
        data = d_extra, explanatory = c("grade", "age"), outcome = "dead",
        outcomeLevel = "Dead", outcomeNegativeLevel = "Alive",
        diagnosticPredictor = "grade",
        predictorLevel = "High", predictorNegativeLevel = "Low",
        showNomogram = TRUE
    ))
    warn_txt <- notice_txt(res, "WARNING")
    # 20 "Lost" outcome rows excluded with warning
    expect_match(warn_txt, "Excluded 20 observation(s) with unselected outcome level(s) (Lost)", fixed = TRUE)
    # 15 "Intermediate" predictor rows excluded from 2x2 diagnostic table with warning
    expect_match(warn_txt, "Excluded 15 observation(s) with unselected predictor level(s) (Intermediate)", fixed = TRUE)
    # Diagnostic 2x2 table has only the original 240 rows (High vs Low on Dead vs Alive)
    expect_match(diag_txt(res), "Based on 240 observations", fixed = TRUE)
})
