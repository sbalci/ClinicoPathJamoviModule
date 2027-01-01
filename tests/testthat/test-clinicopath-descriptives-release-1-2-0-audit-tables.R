# Module audit 2026-12-21, round 3 repairs: crosstable, tableone, chisqposttest.
# One block per finding; each asserts what the user sees against a base-R oracle.

# Source tree: the local DESCRIPTION. R CMD check runs the installed tests, which have none.
.rel_pkg <- local({
    d <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(d)) as.character(read.dcf(d, "Package")[1L]) else testthat::testing_package()
})
stopifnot(is.character(.rel_pkg), length(.rel_pkg) == 1L, nzchar(.rel_pkg))
.rel_get <- function(name) get(name, envir = asNamespace(.rel_pkg), inherits = FALSE)

.r3_quiet <- function(expr) suppressWarnings(suppressMessages(expr))
.r3_notices <- function(r) {
    items <- Filter(function(i) inherits(i, "Notice") && isTRUE(i$visible), r$items)
    paste(vapply(items, function(i) as.character(i$content), character(1)), collapse = "\n")
}
.r3_text <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", paste(as.character(x), collapse = " ")))
.r3_ct <- function(...) .r3_quiet(.rel_get("crosstable")(...))
.r3_t1 <- function(...) .r3_quiet(.rel_get("tableone")(...))
.r3_cq <- function(...) .r3_quiet(.rel_get("chisqposttest")(...))

# ---------------------------------------------------------------- crosstable

test_that("crosstable 1/3: messages name the styles and controls by their panel titles", {
    d <- data.frame(g = factor(rep(c("A", "B"), 10)), v = factor(c(rep("x", 17), "y", "y", "z")))
    r <- .r3_ct(data = d, vars = "v", group = "g", sty = "nejm", pcat = "fisher")
    txt <- .r3_notices(r)
    expect_match(txt, "Choose the Publication-ready style", fixed = TRUE)
    expect_match(txt, "Chi-square vs Fisher's exact test", fixed = TRUE)
    expect_false(grepl("gtsummary|arsenal|finalfit", txt))
    expect_false(grepl("Test for categorical variables", txt, fixed = TRUE))
    r2 <- .r3_ct(data = d, vars = "v", group = "g", sty = "arsenal")
    expect_match(r2$notes$content, "using the Comprehensive comparison style", fixed = TRUE)
})

test_that("crosstable 4: an r x c table meeting Cochran's rule is not called unreliable", {
    tab <- matrix(c(30, 30, 30, 30, 30, 30, 30, 30, 30, 5, 6, 4), 4, byrow = TRUE)
    d <- as.data.frame(as.table(tab))
    d <- d[rep(seq_len(nrow(d)), d$Freq), 1:2]
    names(d) <- c("v", "g")
    e <- suppressWarnings(stats::chisq.test(table(d$v, d$g))$expected)
    # oracle: one cell of twelve below 5, none below 1 - Cochran's condition holds
    expect_equal(sum(e < 5), 1L)
    expect_true(all(e >= 1) && mean(e < 5) <= 0.2)
    r <- .r3_ct(data = d, vars = "v", group = "g", sty = "arsenal", showSummary = TRUE)
    expect_false(grepl("Low expected counts", .r3_notices(r), fixed = TRUE))
    expect_false(grepl("unreliable", .r3_text(r$summary$content), fixed = TRUE))
    # a 2x2 with one expected count below 5 is still flagged
    d2 <- data.frame(g = factor(rep(c("A", "B"), each = 10)),
                     v = factor(c(rep("y", 9), "n", rep("y", 6), rep("n", 4))))
    expect_match(.r3_notices(.r3_ct(data = d2, vars = "v", group = "g", sty = "arsenal")),
                 "Low expected counts", fixed = TRUE)
})

test_that("crosstable 5: the coded-category note no longer offers to keep codes continuous", {
    d <- data.frame(g = factor(rep(c("A", "B"), 20)), grade = rep(1:3, length.out = 40))
    r <- .r3_ct(data = d, vars = "grade", group = "g")
    expect_false(grepl("leave them Continuous", r$notes$content, fixed = TRUE))
    expect_match(r$notes$content, "even when their measure type is Continuous", fixed = TRUE)
})

test_that("crosstable 6: the Clinical summary method note admits the variance check it runs", {
    d <- data.frame(g = factor(rep(c("A", "B"), 20)), x = seq_len(40))
    r <- .r3_ct(data = d, vars = "x", group = "g", sty = "finalfit")
    note <- r$finalfitTable$notes$method$note
    expect_false(grepl("not checked here", note, fixed = TRUE))
    expect_match(note, "more than twice that of another", fixed = TRUE)
})

test_that("crosstable 7/13: one adjustment panel, and q-values are not called larger than p", {
    set.seed(5)
    d <- data.frame(g = factor(rep(c("A", "B"), 20)), x = rnorm(40), y = rnorm(40))
    r <- .r3_ct(data = d, vars = c("x", "y"), group = "g", p_adjust = "BH")
    expect_true(r$qvalueExplanation$visible)
    expect_false("testInformation" %in% names(r$items))
    expect_false(grepl("Q-values are larger than raw p-values", r$qvalueExplanation$content, fixed = TRUE))
    expect_match(r$qvalueExplanation$content, "greater than or equal to raw p-values", fixed = TRUE)
})

test_that("crosstable 9: no complete row is reported as such, with the working remedy", {
    d <- data.frame(g = factor(rep(c("A", "B"), 10)), a = c(rep(NA, 10), 1:10), b = c(1:10, rep(NA, 10)))
    expect_equal(sum(stats::complete.cases(d)), 0L)
    txt <- conditionMessage(expect_error(
        .r3_ct(data = d, vars = c("a", "b"), group = "g", excl = TRUE)))
    expect_match(txt, "No complete rows", fixed = TRUE)
    expect_match(txt, "Switch off Missing-value exclusion", fixed = TRUE)
    expect_false(grepl("no non-missing values", txt, fixed = TRUE))
})

test_that("crosstable 10/11: the summary names multiplicity and reads in the singular", {
    d <- data.frame(g = factor(rep(c("A", "B"), each = 20)),
                    x = c(1:20, 31:50), y = rep(c(1, 2, 3, 4), 10))
    p_x <- stats::anova(stats::lm(d$x ~ d$g))[["Pr(>F)"]][1]
    expect_lt(p_x, 0.05)
    two <- .r3_text(.r3_ct(data = d, vars = c("x", "y"), group = "g", sty = "arsenal", showSummary = TRUE)$summary$content)
    expect_match(two, "These 2 p-values are not adjusted for multiple testing", fixed = TRUE)
    one <- .r3_text(.r3_ct(data = d, vars = "x", group = "g", sty = "arsenal", showSummary = TRUE)$summary$content)
    expect_match(one, "the one variable tested differed between the groups", fixed = TRUE)
    expect_false(grepl("1 of 1 variables", one, fixed = TRUE))
    holm <- .r3_text(.r3_ct(data = d, vars = c("x", "y"), group = "g", p_adjust = "holm", showSummary = TRUE)$summary$content)
    expect_match(holm, "at an adjusted p-value below 0.05", fixed = TRUE)
    expect_false(grepl("at Adjusted p-value", holm, fixed = TRUE))
})

test_that("crosstable 12: a group named Total or Overall does not share the all-rows header", {
    set.seed(1)
    d <- data.frame(x = rnorm(40), g = factor(rep(c("Total", "B"), 20)))
    titles <- vapply(.r3_ct(data = d, vars = "x", group = "g", sty = "finalfit")$finalfitTable$columns,
                     function(col) col$title, character(1))
    expect_equal(sum(titles == "Total"), 1L)
    expect_true("Overall" %in% titles)
    d$g <- factor(rep(c("Overall", "B"), 20))
    r <- .r3_ct(data = d, vars = "x", group = "g", sty = "gtsummary", styledTable = TRUE)
    titles <- vapply(r$gtsummaryTable$columns, function(col) col$title, character(1))
    expect_equal(sum(titles == "Overall"), 1L)
    expect_identical(titles[["total"]], "All groups")
    h <- as.character(r$tablestyle3$content)
    heads <- .r3_text(regmatches(h, gregexpr("<th[^>]*>.*?</th>", h))[[1]])
    expect_match(heads, "All groups", fixed = TRUE)
    expect_equal(lengths(regmatches(heads, gregexpr("Overall", heads))), 1L)
})

test_that("crosstable 14: percentages keep their decimal", {
    set.seed(1)
    d <- data.frame(g = factor(rep(c("A", "B"), each = 20)), x = c(rep(NA, 10), 1:30), y = rnorm(40))
    expect_equal(100 * 10 / 40, 25)
    expect_match(.r3_notices(.r3_ct(data = d, vars = c("x", "y"), group = "g", excl = TRUE)),
                 "10 of 40 rows (25.0%)", fixed = TRUE)
})

test_that("crosstable 15: an untestable row in the NEJM style has a blank, not NA, statistic", {
    set.seed(1)
    d <- data.frame(g = factor(rep(c("A", "B"), each = 15)), x = rnorm(30), one = factor("only"),
                    arm = factor(c(rep(c("p", "q"), length.out = 15), rep(NA, 15))))
    r <- .r3_ct(data = d, vars = c("x", "one", "arm"), group = "g", sty = "nejm", styledTable = TRUE)
    for (v in c("one", "arm")) {
        row <- match(v, r$tangramTable$asDF$label)
        for (col in c("statistic", "p"))
            expect_identical(r$tangramTable$getCell(rowNo = row, col = col)$value, "", info = paste(v, col))
    }
    expect_identical(as.character(r$tangramTable$asDF$levels[match("one", r$tangramTable$asDF$label)]), "only")
    h <- as.character(r$tablestyle4$content)
    expect_match(h, "one : only", fixed = TRUE)
    expect_false(grepl('<td class="(odd|even)">NA</td>', h))
})

test_that("crosstable 16: a variable named label works in the Clinical summary style", {
    d <- data.frame(g = factor(rep(c("A", "B"), each = 20)), label = factor(rep(c("u", "v"), 20)))
    r <- do.call(.r3_ct, list(data = d, vars = "label", group = "g", sty = "finalfit"))
    expect_false(grepl("Table generation failed", .r3_notices(r), fixed = TRUE))
    df <- r$finalfitTable$asDF
    expect_true("label" %in% df$label)
    expect_equal(sum(df$levels %in% c("u", "v")), 2L)
})

test_that("crosstable 18: an empty (filtered) dataset is not called incomplete", {
    d <- data.frame(g = factor(c("A", "B")), x = c(1, 2))[0, ]
    txt <- conditionMessage(expect_error(.r3_ct(data = d, vars = "x", group = "g")))
    expect_match(txt, "no rows to analyze", fixed = TRUE)
    expect_false(grepl("no complete rows", txt, fixed = TRUE))
})

# ---------------------------------------------------------------- tableone

test_that("tableone 1: a small median keeps the decimals its quartiles need", {
    vaf <- c(0.001, 0.001, 0.002, 0.003, 0.004, 0.004, 0.005, 0.02, 0.03, 0.05, 0.08, 0.1)
    q <- stats::quantile(vaf, c(0.25, 0.5, 0.75), type = 7, names = FALSE)
    # oracle: the spread (IQR) is above 0.005, but two decimals would print the median as 0.00
    expect_gt(q[3] - q[1], 0.005)
    expect_equal(round(q[2], 2), 0)
    overall <- function(table) as.character(table$asDF$overall[table$asDF$variable %in% "vaf"])
    r <- .r3_t1(data = data.frame(vaf = vaf), vars = "vaf", sty = "t1", nonnormal = TRUE, styledTable = TRUE)
    expect_false(grepl("^0[.]00 ", overall(r$standardTable)))
    expect_match(overall(r$standardTable), formatC(q[2], format = "f", digits = 4), fixed = TRUE)
    t1 <- r$tablestyle1$content
    expect_false(grepl("0.00 [0.00", t1, fixed = TRUE))
    expect_match(t1, formatC(q[2], format = "f", digits = 4), fixed = TRUE)
    r <- .r3_t1(data = data.frame(vaf = vaf), vars = "vaf", sty = "t2", styledTable = TRUE)
    expect_match(overall(r$publicationTable), "^0[.]00[1-9]")
    t2 <- .r3_text(r$tablestyle2$content)
    expect_match(t2, "vaf", fixed = TRUE)
    expect_false(grepl("0.00 (0.00", t2, fixed = TRUE))
})

test_that("tableone 2/3: dropped variables and a failed frequency table are native notices", {
    d <- data.frame(Age = 1:20, NeverMeasured = NA_real_, Gone = NA_character_)
    r <- .r3_t1(data = d, vars = c("Age", "NeverMeasured", "Gone"))
    txt <- .r3_notices(r)
    expect_match(txt, "Not included: NeverMeasured; Gone. Every value of these variables is missing", fixed = TRUE)
    expect_false(isTRUE(r$todo$visible))
    skip_if_not_installed("janitor")
    original <- janitor::adorn_totals
    testthat::local_mocked_bindings(
        adorn_totals = function(dat, ...) {
            if ("A" %in% dat[[1]]) stop("totals unavailable")
            original(dat, ...)
        },
        .package = "janitor"
    )
    d2 <- data.frame(Group = factor(c("A", "A", "B")), Site = factor(c("X", "Y", "X")))
    expect_error(.r3_t1(data = d2, vars = "Group", sty = "t4"), "totals unavailable")
    r2 <- .r3_t1(data = d2, vars = c("Group", "Site"), sty = "t4", showSummary = TRUE)
    expect_identical(unique(r2$frequencyTable$asDF$variable), "Site")
    expect_match(.r3_notices(r2), "Some frequency tables could not be produced", fixed = TRUE)
})

test_that("tableone 3: threshold warnings are banners, not a Warnings list in the panel", {
    r <- .r3_t1(data = data.frame(x = 1:9), vars = "x", showDataQuality = TRUE)
    expect_match(r$assumptions$content, "beyond the warnings at the top", fixed = TRUE)
    expect_match(.r3_notices(r), "Very small final sample size (N = 9)", fixed = TRUE)
    expect_false(grepl("Very small final sample", r$assumptions$content, fixed = TRUE))
    expect_false(grepl("Data Quality & Assumptions", r$assumptions$content, fixed = TRUE))
})

test_that("tableone 4/11/12: summary wording points up, states the denominator, counts what is shown", {
    d <- data.frame(a = c(NA, 2:20), b = c(1:19, NA), c = NA_real_)
    s <- .r3_text(.r3_t1(data = d, vars = c("a", "b", "c"), showSummary = TRUE)$summary$content)
    expect_false(grepl("Consider enabling missing-value exclusion", s, fixed = TRUE))
    expect_match(s, "Denominators can differ by variable", fixed = TRUE)
    expect_match(s, "20 cases with 2 summarized variables", fixed = TRUE)
    s2 <- .r3_text(.r3_t1(data = d, vars = c("a", "b"), excl = TRUE, showSummary = TRUE,
                          showReportSentence = TRUE)$summary$content)
    expect_match(s2, "The table above shows statistics for the 18 complete cases", fixed = TRUE)
    rs <- .r3_text(.r3_t1(data = d, vars = c("a", "b"), excl = TRUE, showReportSentence = TRUE)$reportSentence$content)
    expect_match(rs, "(of 20 cases in the data)", fixed = TRUE)
    expect_false(grepl("screened", rs, fixed = TRUE))
})

test_that("tableone 5: data-quality advice names the styles by their titles", {
    a <- .r3_t1(data = data.frame(score = rep(1:5, 8)), vars = "score", nonnormal = TRUE,
                showDataQuality = TRUE)$assumptions$content
    expect_match(a, "Standard medical format style reports numeric measurements as median (Q1, Q3)", fixed = TRUE)
    expect_false(grepl("tableone median option|Arsenal reports|gtsummary may", a))
})

test_that("tableone 7: a restart inside the frequency-table loop is not reported as a janitor error", {
    skip_if_not_installed("janitor")
    opts <- .rel_get("tableoneOptions")$new(vars = c("A", "B"), sty = "t4")
    a <- .rel_get("tableoneClass")$new(options = opts, data = data.frame(A = factor(c("x", "y")), B = factor(c("u", "v"))))
    priv <- a$.__enclos_env__$private
    .r3_quiet(a$init())
    # Only the per-variable checkpoint (flush = FALSE) restarts; the flushing ones
    # need RProtoBuf, which the test library lacks.
    unlockBinding(".checkpoint", priv)
    priv$.checkpoint <- function(flush = TRUE)
        if (!flush) stop(jmvcore::createError("restarting", "restart"))
    err <- tryCatch({ .r3_quiet(priv$.run()); NULL }, error = function(e) e)
    expect_s3_class(err, "error")
    expect_identical(err$code, "restart")
})

test_that("tableone 8: the Comprehensive style prints the spread of an INR to two decimals", {
    inr <- c(0.95, 1.0, 1.02, 1.05, 1.1, 1.12, 1.2, 1.25, 1.3, 1.31, 1.02, 1.08)
    oracle <- sprintf("%.2f (%.2f)", mean(inr), stats::sd(inr))
    r <- .r3_t1(data = data.frame(inr = inr), vars = "inr", sty = "t3", styledTable = TRUE)
    expect_true(oracle %in% r$comprehensiveTable$asDF$overall)
    h <- .r3_text(r$tablestyle3$content)
    expect_match(h, oracle, fixed = TRUE)
})

test_that("tableone 9: a long label does not push the Missing column into a second block", {
    d <- data.frame(x = factor(rep(c("Present", "Absent"), 25)))
    names(d) <- "Lymphovascular invasion status at primary resection specimen (central pathology review)"
    r <- .r3_t1(data = d, vars = names(d), sty = "t1", styledTable = TRUE)
    expect_equal(r$standardTable$asDF$missing[r$standardTable$asDF$variable %in% names(d)], 0)
    lines <- strsplit(r$tablestyle1$content, "\n")[[1]]
    header <- lines[grepl("Overall", lines)]
    expect_length(header, 1L)
    expect_match(header, "Missing", fixed = TRUE)
})

test_that("tableone 10: an empty (filtered) dataset is not told to load a dataset", {
    txt <- conditionMessage(expect_error(.r3_t1(data = data.frame(x = numeric(0)), vars = "x")))
    expect_match(txt, "If a row filter is active", fixed = TRUE)
    expect_false(grepl("Please load a dataset", txt, fixed = TRUE))
})

# ---------------------------------------------------------------- chisqposttest

.r3_cq_data <- function() data.frame(
    g = rep(c("A", "B", "C"), each = 100),
    o = c(rep(c("y", "n"), c(90, 10)), rep(c("y", "n"), c(50, 50)), rep(c("y", "n"), c(10, 90))))

test_that("chisqposttest 2: the per-comparison level is printed in fixed notation", {
    r <- .r3_cq(data = .r3_cq_data(), rows = "g", cols = "o", sig = 0.001, showEducational = TRUE)
    tx <- .r3_text(r$multipleTestingInfo$content)
    expect_match(tx, base::format(signif(0.001 / 3, 3), scientific = FALSE), fixed = TRUE)
    expect_false(grepl("[0-9]e-0[0-9]", tx))
})

test_that("chisqposttest 4: an exact overall test is not flagged for small n in the Assumptions panel", {
    d <- data.frame(g = rep(c("A", "B"), each = 8), o = c(rep("y", 7), "n", rep("y", 2), rep("n", 6)))
    r <- .r3_cq(data = d, rows = "g", cols = "o", testSelection = "fisher", showAssumptionsCheck = TRUE)
    expect_equal(nrow(d), 16L)
    expect_false(grepl("Small sample size", .r3_text(r$assumptionsCheck$content), fixed = TRUE))
})

test_that("chisqposttest 5/12: large counts are whole numbers, and the comparisons are named", {
    d <- data.frame(g = factor(c("a", "a", "b", "b")), o = factor(c("x", "y", "x", "y")),
                    n = c(100000, 20000, 30000, 50000))
    r <- .r3_cq(data = d, rows = "g", cols = "o", counts = "n")
    expect_identical(chisq_wide(r$contingencyTable, "observed")["a", "x"], 100000L)
    r2 <- .r3_cq(data = .r3_cq_data(), rows = "g", cols = "o")
    expect_true(any(grepl("A vs B", unlist(lapply(r2$posthocTable$asDF, as.character)), fixed = TRUE)))
})

test_that("chisqposttest 6: a bracketed level does not cut the homogeneous-pair note", {
    d <- data.frame(g = rep(c("A [x]", "B [y]", "C"), each = 20),
                    o = c(rep("pos", 40), rep(c("pos", "neg"), each = 10)))
    r <- .r3_cq(data = d, rows = "g", cols = "o")
    notes <- vapply(r$posthocTable$notes, function(n) n$note, character(1))
    hom <- notes[grepl("No test was computed", notes, fixed = TRUE)]
    expect_length(hom, 1L)
    expect_match(hom, "A (x) vs B (y)", fixed = TRUE)
    expect_match(hom, "multiple-testing adjustment", fixed = TRUE)
})

test_that("chisqposttest 7: a large seed is printed as an integer", {
    r <- .r3_cq(data = .r3_cq_data(), rows = "g", cols = "o", phiCI = TRUE, seed = 100000)
    notes <- vapply(r$posthocTable$notes, function(n) n$note, character(1))
    expect_true(any(grepl("Random seed: 100000", notes, fixed = TRUE)))
    expect_false(any(grepl("1e+05", notes, fixed = TRUE)))
})

test_that("chisqposttest 9: a restart escapes a pairwise evaluation; a failed pair is reported", {
    opts <- .rel_get("chisqposttestOptions")$new(rows = "g", cols = "o")
    a <- .rel_get("chisqposttestClass")$new(options = opts, data = .r3_cq_data())
    .r3_quiet(a$init())
    priv <- a$.__enclos_env__$private
    sub <- matrix(c(3, 1, 1, 3), 2, dimnames = list(c("A", "B"), c("y", "n")))
    unlockBinding(".fisherPvalue", priv)
    priv$.fisherPvalue <- function(...) stop(jmvcore::createError("restarting", "restart"))
    err <- tryCatch(priv$.evaluatePairwiseSubtable(sub, "A vs B", "row_comparison", "g", "fisher", 3L),
                    error = function(e) e)
    expect_s3_class(err, "error")
    expect_identical(err$code, "restart")
    priv$.fisherPvalue <- function(...) stop("workspace exhausted")
    expect_null(priv$.evaluatePairwiseSubtable(sub, "A vs B", "row_comparison", "g", "fisher", 3L))
    lost <- Filter(function(n) grepl("could not be computed", n$content, fixed = TRUE), priv$.noticeList)
    expect_length(lost, 1L)
    expect_match(lost[[1]]$content, "A vs B", fixed = TRUE)
})

test_that("chisqposttest 10: guidance sentences hold whatever the overall test showed", {
    d <- data.frame(g = rep(c("A", "B"), each = 30), o = rep(c("y", "n"), 30))
    r <- .r3_cq(data = d, rows = "g", cols = "o", showResiduals = TRUE, showEducational = TRUE)
    g <- .r3_text(r$residualsGuidance$content)
    expect_match(g, "depart most from what independence predicts", fixed = TRUE)
    expect_false(grepl("drive the overall significant association", g, fixed = TRUE))
    expect_false(grepl("cutoff \u00b1[0-9]+\\.[0-9]{2}\\)", g))
    r3 <- .r3_cq(data = .r3_cq_data(), rows = "g", cols = "o", testSelection = "fisher")
    notes <- paste(vapply(r3$posthocTable$notes, function(n) n$note, character(1)), collapse = " ")
    expect_match(notes, "which is the overall test reported above", fixed = TRUE)
})

test_that("chisqposttest 11: the detailed comparison panel does not repeat the table's numbers", {
    r <- .r3_cq(data = .r3_cq_data(), rows = "g", cols = "o", showDetailedTables = TRUE)
    h <- .r3_text(r$detailedComparisons$content)
    expect_match(h, "Method:", fixed = TRUE)
    expect_false(grepl("adjusted p", h, fixed = TRUE))
    expect_false(grepl("Effect size (Phi/V)", h, fixed = TRUE))
})
