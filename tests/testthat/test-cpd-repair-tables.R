# Use the package belonging to this source or installed check tree.
.cpd_table_api <- local({
    desc <- testthat::test_path("..", "..", "DESCRIPTION")
    pkg <- if (file.exists(desc)) read.dcf(desc, "Package")[1L] else testthat::testing_package()
    stopifnot(is.character(pkg), length(pkg) == 1L, nzchar(pkg))
    function(name) get(name, envir = asNamespace(pkg), inherits = FALSE)
})

.cpd_table_text <- function(x) trimws(gsub("\\s+", " ", gsub("<[^>]*>", " ", as.character(x))))

test_that("Chi-square counts and the same dataset frequency are applied once", {
    d <- data.frame(row = factor(c("I", "II", "I", "II")),
                    col = factor(c("A", "A", "B", "B")), freq = c(32L, 18L, 23L, 27L))
    expected <- stats::chisq.test(matrix(d$freq, 2), correct = FALSE)
    run <- .cpd_table_api("chisqposttest")
    check <- function(r) {
        expect_equal(sum(chisq_wide(r$contingencyTable, "observed")), 100)
        expect_equal(r$chisqTable$asDF$p, expected$p.value, tolerance = 1e-12)
    }
    check(run(d, "row", "col", "freq"))
    attr(d, "jmv-weights") <- as.numeric(d$freq)
    check(run(d, "row", "col"))
    check(run(d, "row", "col", "freq"))
    attr(d, "jmv-weights-name") <- "freq"
    check(run(d, "row", "col", "freq"))
    d$other <- d$freq
    attr(d, "jmv-weights-name") <- "other"
    expect_error(run(d, "row", "col", "freq"), "weight")
    attr(d, "jmv-weights-name") <- NULL
    attr(d, "jmv-weights") <- d$freq + 1L
    expect_error(run(d, "row", "col", "freq"), "weight")
    attr(d, "jmv-weights-name") <- "freq"
    expect_error(run(d, "row", "col", "freq"), "weight")

    attr(d, "jmv-weights") <- d$freq
    opt <- .cpd_table_api("chisqposttestOptions")$new(rows = "row", cols = "col",
                                                       counts = "freq", plot = TRUE)
    a <- .cpd_table_api("chisqposttestClass")$new(options = opt, data = d)
    a$run()
    check(a$results)
    other <- d
    attr(other, "jmv-weights-name") <- "other"
    a$.__enclos_env__$private$.data <- other
    before <- a$results$plot$state
    expect_false(is.null(before))
    expect_error(a$run(), "weight")
    check(a$results)
    expect_identical(a$results$plot$state, before)
    a$.__enclos_env__$private$.data <- d
    a$run()
    check(a$results)
})

test_that("Detailed p-values preserve the decision near alpha", {
    run <- function(tab) .cpd_table_api("chisqposttest")(as.data.frame(as.table(tab)), "Var1", "Var2", "Freq")
    tab <- rbind(c(61, 30), c(142, 40))
    p <- stats::chisq.test(tab, correct = FALSE)$p.value
    expect_lt(p, .05)
    expect_equal(round(p, 4), .05)
    # number columns, unrounded: jamovi rounds the display only
    expect_equal(run(tab)$chisqTable$asDF$p[1], p, tolerance = 1e-12)
    raw <- run(rbind(tab, c(30, 150)))$posthocTable$asDF
    expect_equal(raw$p[1], p, tolerance = 1e-12)
    tab2 <- rbind(c(31, 65), c(106, 121), c(30, 150))
    padj <- 3 * stats::chisq.test(tab2[1:2, ], correct = FALSE)$p.value
    expect_lt(padj, .05)
    expect_equal(round(padj, 4), .05)
    expect_equal(run(tab2)$posthocTable$asDF$padj[1], padj, tolerance = 1e-12)
})

test_that("Pairwise notes disappear when a new overall test does not justify pairs", {
    d <- expand.grid(grade = letters[1:3], site = LETTERS[1:3])
    d$n <- c(20, 20, 10, 0, 0, 10, 0, 0, 10)
    opt <- .cpd_table_api("chisqposttestOptions")$new(rows = "grade", cols = "site", counts = "n")
    a <- .cpd_table_api("chisqposttestClass")$new(options = opt, data = d)
    a$run()
    expect_false(is.null(a$results$posthocTable$notes$homogeneous))
    d$n[] <- 10
    a$.__enclos_env__$private$.data <- d
    a$run()
    expect_equal(a$results$posthocTable$rowCount, 0)
    expect_null(a$results$posthocTable$notes$homogeneous)
})

test_that("Publication-ready Cross Tables distinguishes literal and missing categories", {
    d <- data.frame(y = factor(rep(c("B", "(Missing)", NA, "(Missing)", "A"), 8)),
                    arm = factor(rep(c("A", "B"), each = 20)))
    r <- .cpd_table_api("crosstable")(d, "y", "arm", sty = "gtsummary", styledTable = TRUE)
    txt <- .cpd_table_text(r$tablestyle3$content)
    cells <- function(level) unlist(r$gtsummaryTable$asDF[r$gtsummaryTable$asDF$levels %in% level, c("total", "g1", "g2")],
                                    use.names = FALSE)
    expect_match(cells("(Missing)")[1], "16/32", fixed = TRUE)
    expect_identical(cells("Missing (NA)"), c("8", "4", "4"))
    expect_match(txt, "(Missing) 16/32", fixed = TRUE)
    expect_match(txt, "Missing (NA) 8 4 4", fixed = TRUE)
    levels(d$y)[levels(d$y) == "B"] <- "Missing (NA)"
    r <- .cpd_table_api("crosstable")(d, "y", "arm", sty = "gtsummary", styledTable = TRUE)
    txt <- .cpd_table_text(r$tablestyle3$content)
    expect_match(cells("Missing (NA)")[1], "8/32", fixed = TRUE)
    expect_match(txt, "Missing (NA) 8/32", fixed = TRUE)
    expect_false(grepl("Missing (NA) 8 4 4", txt, fixed = TRUE))
})

test_that("SD, centered moments and Shapiro-Wilk preserve a representable shift", {
    x <- rep(2 * (0:4), 3)
    d <- data.frame(x = x, high = 1e16 + x, low = x - 1e16)
    expect_identical(d$high - 1e16, x)
    r <- .cpd_table_api("summarydata")(d, c("x", "high", "low"), distr = TRUE,
                                         report_sentences = TRUE, summary_text = TRUE)
    expect_equal(r$statistics$asDF$sd, rep(stats::sd(x), 3), tolerance = 1e-12)
    centered <- x - mean(x)
    kurt <- mean(centered^4) / mean(centered^2)^2
    p <- stats::shapiro.test(x)$p.value
    shape <- r$distribution$asDF
    expect_equal(shape$p, rep(p, 3), tolerance = 1e-9)
    expect_equal(shape$skewness, rep(0, 3), tolerance = 1e-9)
    expect_equal(shape$kurtosis, rep(kurt, 3), tolerance = 1e-9)
    for (label in c(sprintf("Shapiro-Wilk p-value = %.3f", p),
                    sprintf("skewness = 0.00; kurtosis = %.2f", kurt)))
        expect_length(gregexpr(label, as.character(r$text$content), fixed = TRUE)[[1]], 3)
    # Opposite signs can overflow a direct subtraction while SD remains finite.
    a <- .cpd_table_api("summarydataClass")$new(
        options = .cpd_table_api("summarydataOptions")$new(vars = "x"), data = d)
    safe_sd <- a$.__enclos_env__$private$.safeSd
    expect_equal(safe_sd(c(-1e308, 1e308, 0)) / 1e308, 1, tolerance = 1e-12)
    expect_equal(safe_sd(x * 1e-200) / 1e-200, stats::sd(x), tolerance = 1e-12)
})

test_that("Categorical summaries distinguish positive-weight support from incomplete source rows", {
    d <- data.frame(group = factor(c("A","B","B",NA)))
    attr(d, "jmv-weights") <- c(1, 0, 0, 0)
    r <- .cpd_table_api("reportcat")(d, "group", showInterpretation = TRUE, showReportSentences = TRUE)
    # the table says it without any panel
    notes <- paste(vapply(r$frequencies$notes, function(n) n$note, ""), collapse = " ")
    expect_match(notes, "positive weight", fixed = TRUE)
    expect_match(notes, "missing value in a selected variable: 1.", fixed = TRUE)
    clinical <- .cpd_table_text(r$clinicalSummary$content)
    report <- .cpd_table_text(r$reportSentences$content)
    expect_match(clinical, "positive weight", fixed = TRUE)
    expect_match(clinical, "1 of 4", fixed = TRUE)
    expect_false(grepl("Wilson", clinical, fixed = TRUE))
    expect_false(grepl("all observed cases", report, fixed = TRUE))
    expect_match(report, "positive weight", fixed = TRUE)
    expect_equal(sum(r$frequencies$asDF$rows), 1)
    expect_equal(sum(r$frequencies$asDF$weight), 1)
})

test_that("Table One distinguishes input rows from expanded frequencies and exclusions", {
    d <- data.frame(group = factor(c("A", "B", "A", "B")), stage = factor(c(1, 2, NA, 1)))
    attr(d, "jmv-weights") <- c(32L, 18L, 23L, 27L)
    for (exclude in c(FALSE, TRUE)) {
        r <- .cpd_table_api("tableone")(d, c("group","stage"), sty = "t4", excl = exclude,
                                         showSummary = TRUE, showReportSentence = TRUE)
        for (panel in list(r$summary, r$reportSentence)) {
            text <- .cpd_table_text(panel$content)
            expect_match(text, "4 source rows", fixed = TRUE)
            expect_match(text, "100", fixed = TRUE)
            expect_match(text, "frequenc")
            expect_false(grepl("Original dataset: 100|Counts refer to rows", text))
        }
        expect_equal(r$frequencyTable$asDF$n[r$frequencyTable$asDF$level == "Total"],
                     rep(if (exclude) 77 else 100, 2))
    }
})

test_that("Reusing a weighted analysis preserves cell frequencies after dropping zero weights", {
    d <- data.frame(row = factor(c("A", "A", "B", "B")),
                    col = factor(c("C", "D", "C", "D")), freq = c(0L, 3L, 4L, 5L))
    attr(d, "jmv-weights") <- d$freq
    attr(d, "jmv-weights-name") <- "freq"
    for (initial in list("freq", NULL)) {
        opt <- .cpd_table_api("chisqposttestOptions")$new(rows = "row", cols = "col",
                                                        counts = initial)
        a <- .cpd_table_api("chisqposttestClass")$new(options = opt, data = d)
        a$init()
        # Change the selection between explicit initialization and the first run.
        first <- if (is.null(initial)) "freq" else NULL
        for (name in list(first, NULL, NULL, "freq", NULL, "freq")) {
            selection <- opt$option("counts")
            selection$value <- name
            a$run()
            expect_equal(as.vector(t(chisq_wide(a$results$contingencyTable, "observed"))), d$freq)
        }
    }
    opt <- .cpd_table_api("tableoneOptions")$new(vars = "row", sty = "t4")
    a <- .cpd_table_api("tableoneClass")$new(options = opt, data = d)
    a$init()
    for (i in seq_len(3L)) {
        a$run()
        expect_equal(a$results$frequencyTable$asDF$n, c(3, 9, 12))
    }
})

test_that("Weighted selection preserves shape checks and ignores unselected columns", {
    run <- .cpd_table_api("tableone")
    d <- data.frame(group = factor(c("A", "B", "A", "B")))
    attr(d, "jmv-weights") <- c(0L, 3L, 4L, 5L)
    for (shape in list(matrix(1:8, 4), matrix(1:4, 4), array(1:8, c(4, 1, 2)),
                       as.list(1:4))) {
        d$shape <- shape
        expect_error(run(d, c("shape", "group"), sty = "t4"),
                     "Unsupported non-scalar columns: shape")
        expect_equal(run(d, "group", sty = "t4")$frequencyTable$asDF$n, c(4, 8, 12))
    }
})

test_that("SD display keeps small representable differences under a large shift", {
    x <- rep(2^-10 * (0:4), 3)
    d <- data.frame(small = x, offset = 1e12 + x)
    expect_identical(d$offset - 1e12, x)
    r <- .cpd_table_api("summarydata")(d, names(d), report_sentences = TRUE, summary_text = TRUE,
                                         styledTable = TRUE)
    expect_equal(r$statistics$asDF$sd, rep(stats::sd(x), 2), tolerance = 1e-12)
    for (item in list(r$text, r$text1, r$reportSentences)) {
        occurrences <- gregexpr("0.0014", .cpd_table_text(item$content), fixed = TRUE)[[1]]
        expect_length(occurrences, 2L)
    }
})
