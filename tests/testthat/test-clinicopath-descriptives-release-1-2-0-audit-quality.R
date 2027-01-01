# Source tree: the local DESCRIPTION. R CMD check runs the installed tests, which have none.
.rel_pkg <- local({
    d <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(d)) as.character(read.dcf(d, "Package")[1L]) else testthat::testing_package()
})
stopifnot(is.character(.rel_pkg), length(.rel_pkg) == 1L, nzchar(.rel_pkg))
.rel_get <- function(name) get(name, envir = asNamespace(.rel_pkg), inherits = FALSE)

# Regression tests for the 2026-12-21 module audit, group "quality":
# checkdata, dataquality, summarydata, reportcat.

.q_strip <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", paste(as.character(x), collapse = " ")))
.q_notices <- function(r) {
    txt <- character()
    for (i in r$items) if (inherits(i, "Notice")) txt <- c(txt, as.character(i$content))
    paste(txt, collapse = " | ")
}
# Run an analysis whose checkpoint callback asks for a restart on call `at`.
.q_restart_run <- function(name, options, data, at = 1L) {
    a <- .rel_get(paste0(name, "Class"))$new(options = options, data = data)
    calls <- 0L
    a$.__enclos_env__$private$.checkpointCB <- function(...) {
        calls <<- calls + 1L
        if (calls >= at) "restart" else NULL
    }
    a$init()
    err <- tryCatch({ a$.__enclos_env__$private$.run(); NULL }, error = function(e) e)
    list(error = err, calls = calls)
}

# ---------------------------------------------------------------- checkdata

test_that("checkdata: a degenerate IQR rule is not a capable method (0/1 indicator, 8% events)", {
    x <- c(rep(0, 92), rep(1, 8))
    r <- .rel_get("checkdata")(data = data.frame(x = x), var = "x")
    out <- r$outliers$asDF
    # Oracle: |z| of a 1 is (1 - mean) / sd > 3, so only the Z-score can flag it.
    z1 <- (1 - mean(x)) / stats::sd(x)
    expect_gt(z1, 3)
    expect_equal(nrow(out), 8L)
    expect_false(any(out$iqrFlag == "Yes"))
    expect_false(any(grepl("of 2 methods", out$severity, fixed = TRUE)))
    expect_true(all(grepl("1 of 1 capable method", out$severity, fixed = TRUE)))
    # Informative-only flags are not scored: no outlier deduction.
    expect_match(r$qualityText$content, "Outliers: +- 0 / 30 pts")
})

test_that("checkdata: with no flag, the single capable method is named as the Z-score", {
    r <- .rel_get("checkdata")(data = data.frame(x = c(rep(0, 80), rep(1, 20))), var = "x")
    txt <- .q_strip(r$noOutliers$content)
    expect_match(txt, "the Z-score", fixed = TRUE)
    expect_no_match(txt, "unreachable at n<=10", fixed = TRUE)
})

test_that("checkdata: the MAD row says it is scaled by 1.4826", {
    x <- c(1, 2, 3, 4, 100, 5, 6)
    r <- .rel_get("checkdata")(data = data.frame(x = x), var = "x", showDistribution = TRUE)
    d <- r$distribution$asDF
    mad_row <- d[d$metric == "MAD (Median Abs. Deviation)", ]
    expect_equal(mad_row$value, 1.4826 * stats::median(abs(x - stats::median(x))), tolerance = 1e-4)
    expect_match(mad_row$interpretation, "scaled by 1.4826", fixed = TRUE)
})

test_that("checkdata: a grade-A skewed variable is not called suitable for standard analysis", {
    set.seed(4)
    x <- exp(stats::rnorm(200, 0, 1.2))
    r <- .rel_get("checkdata")(data = data.frame(x = x), var = "x", showOutliers = FALSE, showSummary = TRUE)
    m3 <- mean((x - mean(x))^3); m2 <- mean((x - mean(x))^2)
    expect_gt(m3 / m2^1.5, 1)
    expect_match(r$qualityText$content, "Grade A", fixed = TRUE)
    expect_no_match(r$qualityText$content, "Data appears suitable for planned analyses", fixed = TRUE)
    s <- .q_strip(r$naturalSummary$content)
    expect_no_match(s, "suitable for standard statistical analysis", fixed = TRUE)
    expect_no_match(s, "Proceed with standard analysis protocols", fixed = TRUE)
    expect_match(s, "highly skewed distribution", fixed = TRUE)
})

test_that("checkdata: a clean 9-value variable is lowered by sample size, not told to clean its data", {
    r <- .rel_get("checkdata")(data = data.frame(x = c(3.1, 4.2, 5.0, 4.4, 3.9, 4.8, 5.1, 4.0, 4.6)),
                               var = "x", showSummary = TRUE)
    qt <- r$qualityText$content
    expect_match(qt, "Grade C", fixed = TRUE)
    expect_no_match(qt, "consider cleaning", fixed = TRUE)
    expect_match(qt, "Only 9 complete values are available", fixed = TRUE)
    expect_match(.q_strip(r$naturalSummary$content), "lowered by the small number of complete values (9)", fixed = TRUE)
})

test_that("checkdata: a 90/10 binary factor is not told to check flagged values", {
    r <- .rel_get("checkdata")(data = data.frame(g = factor(rep(c("a", "b"), c(90, 10)))), var = "g",
                               showSummary = TRUE)
    s <- .q_strip(r$naturalSummary$content)
    expect_no_match(s, "check the flagged values", fixed = TRUE)
})

test_that("checkdata: Mean and Median labels say what their trigger measures", {
    # 0/1 with 60% ones: mean 0.6, median 1, |mean - median| / SD = 0.81, g1 = -0.41
    r <- .rel_get("checkdata")(data = data.frame(x = rep(c(0, 1), c(40, 60))), var = "x", showDistribution = TRUE)
    d <- r$distribution$asDF
    expect_no_match(d$interpretation[d$metric == "Median"], "skewed", fixed = TRUE)
    expect_match(d$interpretation[d$metric == "Skewness"], "Approximately symmetric", fixed = TRUE)
    r2 <- .rel_get("checkdata")(data = data.frame(x = c(100, 101, 99, 100, 102, 98)), var = "x", showDistribution = TRUE)
    d2 <- r2$distribution$asDF
    expect_no_match(d2$interpretation[d2$metric == "Mean"], "Stable central value", fixed = TRUE)
})

test_that("checkdata: pattern and rule labels are translated, not derived from internal keys", {
    o <- .rel_get("checkdataOptions")$new(var = "Age", showPatterns = TRUE, clinicalValidation = TRUE)
    # A translator that marks the two labels under test and passes the rest.
    tr <- list(translate = function(s, n = 1) ifelse(s %in% c("Clinical Validation: Negative Age", "1 plausibility check failed: age rule"), paste0("<<", s, ">>"), s))
    o$.__enclos_env__$private$.translator <- tr
    a <- .rel_get("checkdataClass")$new(options = o, data = data.frame(Age = c(-3, 20:40)))
    a$init(); a$run()
    pats <- a$results$patterns$asDF$pattern
    expect_true(any(grepl("<<Clinical Validation: Negative Age>>", pats, fixed = TRUE)))
    expect_match(a$results$qualityText$content, "<<1 plausibility check failed: age rule>>", fixed = TRUE)
})

test_that("checkdata: the transform note does not mention a bound that is never reported", {
    r <- .rel_get("checkdata")(data = data.frame(x = exp(seq(0, 4, length.out = 40))), var = "x",
                               outlierTransform = "log")
    notes <- vapply(r$outlierMethodSummary$notes, function(n) as.character(n$note), "")
    expect_true(any(grepl("log transformation", notes, fixed = TRUE)))
    expect_false(any(grepl("reported bound", notes, fixed = TRUE)))
})

test_that("checkdata: the frequency table title says when only the 20 most frequent categories are listed", {
    set.seed(2)
    g <- factor(paste0("c", sample(1:30, 300, TRUE)))
    r <- .rel_get("checkdata")(data = data.frame(g = g), var = "g", showDuplicates = TRUE)
    expect_equal(nrow(r$duplicates$asDF), 20L)
    expect_match(r$duplicates$title, "20 most frequent", fixed = TRUE)
})

test_that("checkdata: About and Patterns no longer claim a missingness-mechanism assessment", {
    set.seed(3)
    x <- stats::rnorm(60); x[sample(60, 12)] <- NA
    r <- .rel_get("checkdata")(data = data.frame(x = x), var = "x", showPatterns = TRUE, showAbout = TRUE)
    expect_no_match(.q_strip(r$aboutAnalysis$content), "heuristic assessment of potential mechanisms", fixed = TRUE)
    expect_false(any(r$patterns$asDF$pattern == "Missing Data: Random"))
})

test_that("checkdata: duplicate values of a decimal column are not printed in scientific notation", {
    r <- .rel_get("checkdata")(data = data.frame(x = c(100000, 100000, 200000, 200000, 150000.5, 1)),
                               var = "x", showDuplicates = TRUE)
    v <- r$duplicates$asDF$value
    expect_setequal(v, c("100000", "200000"))
})

# needs compiled yaml: the scratch build overlays only .b.R; this reads the
# results definition, which gains the bulmer1979 reference.
test_that("checkdata: the reference list includes the source the Distribution note cites", {
    f <- testthat::test_path("..", "..", "jamovi", "checkdata.r.yaml")
    skip_if_not(file.exists(f))
    refs <- yaml::read_yaml(f)$refs
    expect_true("bulmer1979" %in% refs)
})

# -------------------------------------------------------------- dataquality

test_that("dataquality: the summary table defines its row count and denominators", {
    r <- .rel_get("dataquality")(data = data.frame(a = c(1, 2, NA, NA, 5, 6, 7, 8, 9, 10)), vars = "a")
    expect_equal(r$qualitySummary$asDF$n, 10L)
    notes <- vapply(r$qualitySummary$notes, function(n) as.character(n$note), "")
    expect_true(any(grepl("counts every row, including those with a missing value", notes, fixed = TRUE)))
})

test_that("dataquality: with Recommended Actions off, the summary does not point at them", {
    d <- data.frame(a = c(1:5, NA, NA, NA, NA, NA), b = 1:10)
    r <- .rel_get("dataquality")(data = d, vars = c("a", "b"), showSummary = TRUE, showRecommendations = FALSE)
    s <- .q_strip(r$summary$content)
    expect_match(s, "flags raised", fixed = TRUE)
    expect_no_match(s, "see Recommended Actions below", fixed = TRUE)
})

test_that("dataquality: the zero-IQR note keeps a bracketed column name whole", {
    d <- data.frame(x = c(rep(0, 15), 1, 2, 3), y = 1:18)
    names(d)[1] <- "Mitoses [per HPF]"
    r <- do.call(.rel_get("dataquality"), list(data = d, vars = c("Mitoses [per HPF]", "y")))
    notes <- vapply(r$qualitySummary$notes, function(n) as.character(n$note), "")
    iz <- notes[grepl("Zero-IQR", notes, fixed = TRUE)]
    expect_length(iz, 1L)
    expect_match(iz, "Mitoses (per HPF)", fixed = TRUE)
    expect_match(iz, "outlier cells are blank", fixed = TRUE)
})

test_that("dataquality: the sample-size bullet is whole sentences", {
    r <- .rel_get("dataquality")(data = data.frame(a = 1:18), vars = "a", showSummary = TRUE)
    s <- .q_strip(r$summary$content)
    expect_match(s, "The data have 18 rows. This is a very small effective sample", fixed = TRUE)
})

test_that("dataquality: storage-type counts do not claim the variables are ready for analysis", {
    skip_if_not_installed("visdat")
    r <- .rel_get("dataquality")(data = data.frame(a = c(1:9, 1000), g = factor(rep(c("x", "y"), 5))),
                                 vars = c("a", "g"), plot_data_types = TRUE)
    counts <- r$visualCounts$asDF
    expect_equal(counts$count[counts$measure == "Numeric variables"], 1)
    s <- paste(.q_strip(r$text$content), paste(unlist(counts), collapse = " "))
    expect_no_match(s, "ready for analysis", fixed = TRUE)
    expect_no_match(s, "categorical analysis ready", fixed = TRUE)
})

# --------------------------------------------------------------- reportcat

test_that("reportcat: a checkpoint restart inside the per-variable summaries escapes with its code", {
    lv <- sprintf("L%03d", 1:150)
    o <- .rel_get("reportcatOptions")$new(vars = "g")
    res <- .q_restart_run("reportcat", o, data.frame(g = factor(lv, levels = lv)))
    expect_s3_class(res$error, "error")
    expect_identical(res$error$code, "restart")
})

test_that("reportcat: an identifier-like variable lists 100 levels and says how many were left out", {
    lv <- sprintf("ID%03d", 1:150)
    r <- .rel_get("reportcat")(data = data.frame(id = factor(lv, levels = lv)), vars = "id", showSummaries = TRUE)
    expect_equal(nrow(r$frequencies$asDF), 100L)
    notes <- vapply(r$frequencies$notes, function(n) as.character(n$note), "")
    expect_true(any(grepl("id: only the first 100 of 150 categories are listed.", notes, fixed = TRUE)))
    expect_match(.q_strip(r$text$content), "50 further categories are not listed.", fixed = TRUE)
    # The level count still reports all observed levels.
    expect_match(.q_strip(r$text$content), "150 levels", fixed = TRUE)
})

test_that("reportcat: weighted data are not described as one independent case per row", {
    d <- data.frame(g = factor(c("a", "b", "a")))
    attr(d, "jmv-weights") <- c(1, 2, 3)
    r <- .rel_get("reportcat")(data = d, vars = "g", showAssumptions = TRUE, showInterpretation = TRUE)
    a <- .q_strip(r$assumptions$content)
    expect_true(nzchar(trimws(.q_strip(r$clinicalSummary$content))))
    expect_match(a, "counted by its weight", fixed = TRUE)
    expect_no_match(a, "counted as one independent case", fixed = TRUE)
    expect_no_match(.q_strip(r$clinicalSummary$content), "summaries are suitable for baseline", fixed = TRUE)
})

test_that("reportcat: decimal-coded dose levels are not called continuous", {
    r <- .rel_get("reportcat")(data = data.frame(dose = factor(rep(c("0.5", "1", "2"), 20))), vars = "dose")
    expect_false("continuousDecimals" %in% names(r))
    # A measurement with mostly distinct decimal values still raises it.
    r2 <- .rel_get("reportcat")(data = data.frame(Age = c(45.2, 62.7, 51.0, 73.4)), vars = "Age")
    expect_true("continuousDecimals" %in% names(r2))
})

# ------------------------------------------------------------- summarydata

test_that("summarydata: a Nominal-typed whole-number column is summarised from its recorded values", {
    f <- factor(c(10, 20, 30, 40, 50))
    attr(f, "values") <- as.integer(levels(f))
    r <- .rel_get("summarydata")(data = data.frame(x = f), vars = "x")
    st <- r$statistics$asDF
    expect_equal(st$n, 5L)
    expect_equal(st$mean, mean(c(10, 20, 30, 40, 50)))
    # A plain factor (no recorded values) is still refused.
    expect_error(.rel_get("summarydata")(data = data.frame(x = factor(c("a", "b", "c"))), vars = "x"),
                 "numeric")
})

test_that("summarydata: a sentinel value does not produce thousands of histogram bars", {
    set.seed(1)
    x <- c(stats::rnorm(500, 1, 0.15), 999)
    # the warning does not depend on the styled table
    plain <- .q_notices(.rel_get("summarydata")(data = data.frame(creat = x), vars = "creat"))
    expect_match(plain, "creat has values far from the bulk", fixed = TRUE)
    expect_match(plain, "sentinel codes such as 999", fixed = TRUE)
    r <- .rel_get("summarydata")(data = data.frame(creat = x), vars = "creat", styledTable = TRUE)
    h <- as.character(r$text1$content)
    expect_match(h, "<table", fixed = TRUE)
    bars <- (max(x) - min(x)) / (2 * stats::IQR(x) / length(x)^(1 / 3))
    expect_gt(bars, 200)
    expect_lt(nchar(h), 100000)
    n <- .q_notices(r)
    expect_match(n, "creat has values far from the bulk", fixed = TRUE)
    expect_match(n, "sentinel codes such as 999", fixed = TRUE)
})

test_that("summarydata: the variable that forces the plain table is named", {
    d <- data.frame(good = seq(1, 30), sparse = c(5, rep(NA, 29)))
    r <- .rel_get("summarydata")(data = d, vars = c("good", "sparse"), styledTable = TRUE)
    expect_match(.q_notices(r), "sparse has only one observed value", fixed = TRUE)
})

test_that("summarydata: rewritten axis labels lose the stretched textLength", {
    r <- .rel_get("summarydata")(data = data.frame(x = c(0.1, 0.2, 0.25, 0.3)), vars = "x", styledTable = TRUE)
    h <- as.character(r$text1$content)
    labels <- regmatches(h, gregexpr("<text[^>]*>[^<]*</text>", h))[[1]]
    expect_length(labels, 2L)
    expect_false(any(grepl("textLength", labels, fixed = TRUE)))
})

test_that("summarydata: a checkpoint restart is not swallowed by the visual-summary handler", {
    o <- .rel_get("summarydataOptions")$new(vars = "x", styledTable = TRUE)
    # Call 1 is the per-variable summary, call 2 sits inside the gt tryCatch.
    res <- .q_restart_run("summarydata", o, data.frame(x = c(1, 2, 3, 5, 8)), at = 2L)
    expect_s3_class(res$error, "error")
    expect_identical(res$error$code, "restart")
    res1 <- .q_restart_run("summarydata", o, data.frame(x = c(1, 2, 3, 5, 8)), at = 1L)
    expect_identical(res1$error$code, "restart")
})

test_that("summarydata: the visual table has translated headers and no thousands separator", {
    o <- .rel_get("summarydataOptions")$new(vars = "x", styledTable = TRUE)
    tr <- list(translate = function(s, n = 1) ifelse(s %in% c("Plot Overview", "Column"), paste0("<<", s, ">>"), s))
    o$.__enclos_env__$private$.translator <- tr
    a <- .rel_get("summarydataClass")$new(options = o, data = data.frame(x = c(1200, 1300, 1500, 1800)))
    a$init(); a$run()
    h <- as.character(a$results$text1$content)
    expect_match(h, "&lt;&lt;Plot Overview&gt;&gt;|<<Plot Overview>>")
    expect_no_match(h, "rows x", fixed = TRUE)
    expect_no_match(h, "1,450", fixed = TRUE)
    expect_match(h, "1450.0", fixed = TRUE)
})

test_that("summarydata: the inline plots draw in the theme text colour, not fixed black", {
    r <- .rel_get("summarydata")(data = data.frame(x = c(1, 2, 3, 5, 8, 13)), vars = "x", styledTable = TRUE)
    h <- as.character(r$text1$content)
    expect_no_match(h, "stroke: #000000", fixed = TRUE)
    labels <- regmatches(h, gregexpr("<text[^>]*>", h))[[1]]
    expect_true(length(labels) > 0L && all(grepl("fill: currentColor", labels, fixed = TRUE)))
})

test_that("summarydata: one missing value is singular, and a constant column is not called tied", {
    r <- .rel_get("summarydata")(data = data.frame(x = c(1, NA, 3, 4)), vars = "x")
    n <- .q_notices(r)
    expect_match(n, "has 1 missing value among 4 records", fixed = TRUE)
    expect_no_match(n, "1 missing values", fixed = TRUE)
    r2 <- .rel_get("summarydata")(data = data.frame(x = rep(5, 8)), vars = "x", outliers = TRUE)
    expect_no_match(.q_notices(r2), "Heavily tied", fixed = TRUE)
    expect_match(.q_strip(r2$outlierReport$content), "All observed values are identical", fixed = TRUE)
})
