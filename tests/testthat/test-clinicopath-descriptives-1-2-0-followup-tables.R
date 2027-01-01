# Release 1.2.0 follow-up repairs: crosstable, tableone, chisqposttest.
# One test per defect; every oracle is computed here with base R.

# Source tree: the local DESCRIPTION. R CMD check runs the installed tests, which have none.
.rel_pkg <- local({
    d <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(d)) as.character(read.dcf(d, "Package")[1L]) else testthat::testing_package()
})
stopifnot(is.character(.rel_pkg), length(.rel_pkg) == 1L, nzchar(.rel_pkg))
.rel_get <- function(name) get(name, envir = asNamespace(.rel_pkg), inherits = FALSE)

.fu_text <- function(html) {
    x <- gsub("<[^>]+>", " ", paste(as.character(html), collapse = " "))
    x <- gsub("&nbsp;", " ", x, fixed = TRUE)
    trimws(gsub("\\s+", " ", x))
}

# Rows of an HTML table as character vectors of trimmed cell text.
.fu_rows <- function(html) {
    html <- gsub("[\r\n]+", " ", paste(as.character(html), collapse = " "))
    rows <- regmatches(html, gregexpr("<tr[^>]*>.*?</tr>", html, perl = TRUE))[[1]]
    lapply(rows, function(row) {
        cells <- regmatches(row, gregexpr("<t[dh][^>]*>.*?</t[dh]>", row, perl = TRUE))[[1]]
        vapply(cells, .fu_text, character(1), USE.NAMES = FALSE)
    })
}

# The first row whose first cell is `label`, or the row after it when `below`.
.fu_row <- function(rows, label, below = FALSE) {
    i <- which(vapply(rows, function(r) length(r) > 0L && identical(r[1], label), logical(1)))[1]
    rows[[i + below]]
}

.fu_notices <- function(res) {
    out <- character()
    for (item in res$.__enclos_env__$private$.items)
        if (inherits(item, "Notice")) out <- c(out, item$content)
    out
}

.fu_note <- function(table, key) {
    note <- table$notes[[key]]
    if (is.null(note)) "" else note$note
}

# Two arms; an ordinary measurement (age), a 2x2 and a 2x3 factor, a whole-number
# code (grade), a four-valued measurement (dose) and a 1e-4-scale marker.
.fu_trial <- function() {
    set.seed(42)
    n <- 120
    data.frame(
        arm    = factor(rep(c("A", "B"), each = n / 2)),
        age    = round(rnorm(n, 60, 10), 1),
        sex    = factor(sample(c("F", "M"), n, TRUE)),
        stage  = factor(sample(c("I", "II", "III"), n, TRUE)),
        grade  = sample(1:3, n, TRUE),
        dose   = sample(c(0.25, 0.5, 0.75, 1.25), n, TRUE),
        marker = rnorm(n, 2e-4, 5e-5))
}

test_that("crosstable finalfit: each p-value carries the name of the test that produced it", {
    d <- .fu_trial()
    res <- .rel_get("crosstable")(data = d, vars = c("age", "sex", "stage"), group = "arm",
                                  sty = "finalfit")
    table <- res$finalfitTable
    df <- table$asDF
    cell <- function(label) table$getCell(rowNo = which(df$label %in% label), "p")
    expect_identical(cell("age")$footnotes,
                     "One-way ANOVA, which for two groups is the pooled-variance t-test")
    expect_equal(cell("age")$value,
                 stats::t.test(age ~ arm, data = d, var.equal = TRUE)$p.value, tolerance = 1e-10)
    expect_identical(cell("sex")$footnotes,
                     "Pearson's chi-square test with Yates' continuity correction")
    expect_equal(cell("sex")$value,
                 stats::chisq.test(table(d$sex, d$arm), correct = TRUE)$p.value, tolerance = 1e-10)
    expect_identical(cell("stage")$footnotes, "Pearson's chi-square test")
    expect_equal(cell("stage")$value,
                 stats::chisq.test(table(d$stage, d$arm))$p.value, tolerance = 1e-10)

    res <- .rel_get("crosstable")(data = d, vars = c("age", "sex"), group = "arm",
                                  sty = "finalfit", cont = "median", pcat = "fisher")
    table <- res$finalfitTable
    df <- table$asDF
    expect_identical(cell("age")$footnotes, "Kruskal-Wallis test")
    expect_equal(cell("age")$value, stats::kruskal.test(age ~ arm, data = d)$p.value,
                 tolerance = 1e-10)
    expect_identical(cell("sex")$footnotes, "Fisher's exact test")
    expect_equal(cell("sex")$value, stats::fisher.test(table(d$sex, d$arm))$p.value,
                 tolerance = 1e-10)
})

test_that("crosstable: a measurement with few distinct non-integer values stays continuous in every style", {
    d <- .fu_trial()
    expect_identical(length(unique(d$dose)), 4L)
    a <- d$dose[d$arm == "A"]
    aov_p <- stats::anova(stats::lm(dose ~ arm, data = d))[["Pr(>F)"]][1]
    grade_p <- stats::chisq.test(table(d$grade, d$arm))$p.value

    # finalfit: mean (SD) and ANOVA for the dose; the grade codes stay categories.
    res <- .rel_get("crosstable")(data = d, vars = c("dose", "grade"), group = "arm",
                                  sty = "finalfit", showSMD = TRUE)
    df <- res$finalfitTable$asDF
    dose_row <- which(df$label %in% "dose")
    expect_identical(as.character(df$levels[dose_row]), "Mean (SD)")
    expect_identical(as.character(df$g1[dose_row]), sprintf("%.1f (%.1f)", mean(a), stats::sd(a)))
    expect_equal(df$p[dose_row], aov_p, tolerance = 1e-10)
    grade_row <- which(df$label %in% "grade")
    expect_identical(as.character(df$levels[grade_row]), "1")
    expect_equal(df$p[grade_row], grade_p, tolerance = 1e-10)
    smd <- res$smdTable$asDF
    expect_identical(as.character(smd$vtype[smd$variable == "dose"]), "continuous")
    expect_identical(as.character(smd$vtype[smd$variable == "grade"]), "continuous (numeric codes)")

    # gtsummary: mean (SD) and the rank test for the dose; the grade codes stay categories.
    res <- .rel_get("crosstable")(data = d, vars = c("dose", "grade"), group = "arm",
                                  sty = "gtsummary", styledTable = TRUE)
    df <- res$gtsummaryTable$asDF
    dose_row <- which(df$label %in% "dose")
    grade_row <- which(df$label %in% "grade")
    expect_identical(res$gtsummaryTable$getColumn("g1")$title, "A")
    expect_identical(as.character(df$levels[dose_row]), "Mean (SD)")
    expect_identical(as.character(df$g1[dose_row]), sprintf("%.2f (%.2f)", mean(a), stats::sd(a)))
    expect_equal(df$p[dose_row], stats::wilcox.test(dose ~ arm, data = d, exact = FALSE)$p.value, tolerance = 1e-10)
    expect_identical(as.character(df$levels[grade_row]), "1")
    expect_equal(df$p[grade_row], grade_p, tolerance = 1e-10)
    expect_false("0.25" %in% df$levels)
    # the styled version reads the same
    rows <- .fu_rows(res$tablestyle3$content)
    header <- rows[[1]]
    dose_cells <- .fu_row(rows, "dose")
    expect_identical(dose_cells[grep("^A", header)], sprintf("%.2f (%.2f)", mean(a), stats::sd(a)))
    expect_identical(dose_cells[length(dose_cells)],
                     sprintf("%.3f", stats::wilcox.test(dose ~ arm, data = d, exact = FALSE)$p.value))
    grade_cells <- .fu_row(rows, "grade")
    expect_identical(grade_cells[length(grade_cells)], sprintf("%.3f", grade_p))
    expect_false(any(vapply(rows, function(r) identical(r[1], "0.25"), logical(1))))
})

test_that("crosstable arsenal: a small-scale variable is not printed as 0.0 (0.0)", {
    d <- .fu_trial()
    a <- d$arm == "A"
    res <- .rel_get("crosstable")(data = d, vars = c("age", "marker"), group = "arm",
                                  sty = "arsenal", styledTable = TRUE)
    df <- res$arsenalTable$asDF
    expect_identical(res$arsenalTable$getColumn("g1")$title, "A")
    expect_identical(as.character(df$levels[df$label %in% c("age", "marker")]), rep("Mean (SD)", 2))
    expect_identical(as.character(df$g1[df$label %in% "age"]), sprintf("%.1f (%.1f)", mean(d$age[a]), stats::sd(d$age[a])))
    expect_identical(as.character(df$g1[df$label %in% "marker"]),
                     sprintf("%.6f (%.6f)", mean(d$marker[a]), stats::sd(d$marker[a])))
    expect_equal(df$p[df$label %in% "marker"], stats::anova(stats::lm(marker ~ arm, data = d))[["Pr(>F)"]][1], tolerance = 1e-10)
    rows <- .fu_rows(res$tablestyle1$content)
    age_cells <- .fu_row(rows, "age", below = TRUE)
    marker_cells <- .fu_row(rows, "marker", below = TRUE)
    expect_identical(age_cells[1], "Mean (SD)")
    expect_identical(age_cells[2], sprintf("%.1f (%.1f)", mean(d$age[a]), stats::sd(d$age[a])))
    expect_identical(marker_cells[2],
                     sprintf("%.6f (%.6f)", mean(d$marker[a]), stats::sd(d$marker[a])))
    # Naming the test in the term leaves the test itself unchanged.
    p <- stats::anova(stats::lm(marker ~ arm, data = d))[["Pr(>F)"]][1]
    expect_match(.fu_row(rows, "marker")[5], sprintf("%.3f", p), fixed = TRUE)

    res <- .rel_get("crosstable")(data = d, vars = c("age", "marker"), group = "arm",
                                  sty = "arsenal", cont = "median", styledTable = TRUE)
    df <- res$arsenalTable$asDF
    expect_identical(as.character(df$levels[df$label %in% c("age", "marker")]), rep("Median", 2))
    expect_identical(as.character(df$g1[df$label %in% "marker"]), sprintf("%.6f", stats::median(d$marker[a])))
    expect_identical(as.character(df$g1[df$label %in% "age"]), sprintf("%.1f", stats::median(d$age[a])))
    expect_equal(df$p[df$label %in% "marker"], stats::kruskal.test(marker ~ arm, data = d)$p.value, tolerance = 1e-10)
    rows <- .fu_rows(res$tablestyle1$content)
    expect_identical(.fu_row(rows, "marker", below = TRUE)[2],
                     sprintf("%.6f", stats::median(d$marker[a])))
    expect_identical(.fu_row(rows, "age", below = TRUE)[2],
                     sprintf("%.1f", stats::median(d$age[a])))
    p <- stats::kruskal.test(marker ~ arm, data = d)$p.value
    expect_match(.fu_row(rows, "marker")[5], sprintf("%.3f", p), fixed = TRUE)
})

test_that("crosstable gtsummary: a small-scale variable is not printed as 0.00 (0.00)", {
    d <- .fu_trial()
    a <- d$arm == "A"
    res <- .rel_get("crosstable")(data = d, vars = c("age", "marker"), group = "arm",
                                  sty = "gtsummary", styledTable = TRUE)
    df <- res$gtsummaryTable$asDF
    expect_identical(res$gtsummaryTable$getColumn("g1")$title, "A")
    expect_identical(as.character(df$g1[df$label %in% "age"]), sprintf("%.2f (%.2f)", mean(d$age[a]), stats::sd(d$age[a])))
    expect_identical(as.character(df$g1[df$label %in% "marker"]),
                     sprintf("%.6f (%.6f)", mean(d$marker[a]), stats::sd(d$marker[a])))
    rows <- .fu_rows(res$tablestyle3$content)
    col <- grep("^A", rows[[1]])
    expect_identical(.fu_row(rows, "age")[col],
                     sprintf("%.2f (%.2f)", mean(d$age[a]), stats::sd(d$age[a])))
    expect_identical(.fu_row(rows, "marker")[col],
                     sprintf("%.6f (%.6f)", mean(d$marker[a]), stats::sd(d$marker[a])))
})

test_that("crosstable finalfit: a note names the variables too small for its one decimal", {
    d <- .fu_trial()
    a <- d$arm == "A"
    res <- .rel_get("crosstable")(data = d, vars = c("age", "marker"), group = "arm",
                                  sty = "finalfit")
    df <- res$finalfitTable$asDF
    # Oracle: at one decimal the marker's mean and SD both round to zero.
    expect_identical(sprintf("%.1f (%.1f)", mean(d$marker[a]), stats::sd(d$marker[a])), "0.0 (0.0)")
    expect_identical(as.character(df$g1[df$label %in% "marker"]), "0.0 (0.0)")
    note <- .fu_note(res$finalfitTable, "precision")
    expect_match(note, "too coarse for marker:", fixed = TRUE)
    expect_false(grepl("age", note, fixed = TRUE))

    res <- .rel_get("crosstable")(data = d, vars = "age", group = "arm", sty = "finalfit")
    expect_identical(.fu_note(res$finalfitTable, "precision"), "")
})

test_that("crosstable NEJM, Lancet and Hmisc: the legend says what the F statistic of a continuous row is", {
    d <- .fu_trial()
    d$age[d$arm == "B"] <- d$age[d$arm == "B"] + 4
    rank_f <- stats::anova(stats::lm(rank(age) ~ arm, data = d))[["F value"]][1]
    kw <- stats::kruskal.test(age ~ arm, data = d)$statistic
    expect_false(identical(sprintf("%.2f", rank_f), sprintf("%.2f", kw)))
    for (sty in c("nejm", "lancet", "hmisc")) {
        res <- do.call(.rel_get("crosstable"),
                       list(data = d, vars = c("age", "sex"), group = "arm", sty = sty, styledTable = TRUE))
        df <- res$tangramTable$asDF
        expect_equal(df$statistic[df$label %in% "age"], rank_f, tolerance = 1e-10, info = sty)
        note <- .fu_note(res$tangramTable, "tests")
        expect_match(note, "one-way analysis of variance on the ranks", fixed = TRUE, info = sty)
        expect_match(note, "Pearson's chi-square test without continuity correction", fixed = TRUE, info = sty)
        text <- .fu_text(res$tablestyle4$content)
        # The table prints the rank-ANOVA F, not the Wilcoxon or Kruskal-Wallis statistic.
        expect_match(text, sprintf("=%.2f, P=", rank_f), fixed = TRUE, info = sty)
        expect_match(text, "one-way analysis of variance on the ranks", fixed = TRUE, info = sty)
        expect_match(text, "Pearson's chi-square test without continuity correction",
                     fixed = TRUE, info = sty)
    }
})

test_that("crosstable: the layout engine takes no unused formula argument", {
    tangram <- .rel_get("crosstableClass")$private_methods$.tableTangram
    expect_identical(names(formals(tangram)), c("mydata", "myvars", "mygroup", "name_mapping"))
})

# A 3 x 3 table in which rows A and B both fall entirely in column x.
.fu_homogeneous <- function() {
    data.frame(g = factor(rep(c("A", "B", "C"), c(20, 20, 30))),
               y = factor(c(rep("x", 40), rep(c("x", "y", "z"), 10))))
}

test_that("chisqposttest: a pair with identical distributions is explained, not shown as a bare test", {
    d <- .fu_homogeneous()
    counts <- table(d$g, d$y)
    expect_identical(unname(counts["A", ]), unname(counts["B", ]))
    res <- .rel_get("chisqposttest")(data = d, rows = "g", cols = "y", posthoc = "bonferroni")
    df <- res$posthocTable$asDF
    same <- which(df$comparison == "A vs B")
    expect_equal(df$p[same], 1)
    note <- .fu_note(res$posthocTable, "homogeneous")
    expect_match(note, "No test was computed for A vs B; y vs z:", fixed = TRUE)
    expect_match(note, "still counts in the multiple-testing adjustment", fixed = TRUE)
    # It does count: a real pair is adjusted for all six comparisons.
    real <- which(df$comparison == "A vs C")
    raw <- stats::fisher.test(counts[c("A", "C"), ])$p.value
    expect_equal(df$p[real], raw, tolerance = 1e-10)
    expect_equal(df$padj[real], min(1, 6 * raw), tolerance = 1e-10)

    # No such pair, no note.
    set.seed(5)
    plain <- data.frame(g = factor(sample(c("A", "B", "C"), 150, TRUE)))
    plain$y <- factor(ifelse(plain$g == "A", sample(c("x", "y", "z"), 150, TRUE, c(0.7, 0.2, 0.1)),
                             sample(c("x", "y", "z"), 150, TRUE, c(0.2, 0.3, 0.5))))
    expect_lt(stats::chisq.test(table(plain$g, plain$y))$p.value, 0.05)
    res <- .rel_get("chisqposttest")(data = plain, rows = "g", cols = "y", posthoc = "bonferroni")
    expect_gt(nrow(res$posthocTable$asDF), 0L)
    expect_identical(.fu_note(res$posthocTable, "homogeneous"), "")
})

test_that("chisqposttest counts mode: the missing-value notice counts observations, not table rows", {
    agg <- expand.grid(g = c("A", "B", "C"), y = c("x", "y", "z"))
    agg$n <- c(30, 12, 20, 15, 25, 18, 10, 22, NA)
    kept <- sum(agg$n, na.rm = TRUE)
    res <- .rel_get("chisqposttest")(data = agg, rows = "g", cols = "y", counts = "n")
    notice <- grep("missing value", .fu_notices(res), value = TRUE)
    expect_length(notice, 1L)
    expect_match(notice, "1 of 9 rows of the frequency data (11.1%)", fixed = TRUE)
    expect_match(notice, sprintf("describes the %d observations counted in the remaining 8 rows", kept),
                 fixed = TRUE)
    expect_equal(sum(chisq_wide(res$contingencyTable, "observed")), kept)

    # Raw rows are observations, and are still called rows.
    raw <- agg[rep(1:8, agg$n[1:8]), c("g", "y")]
    raw$y[1] <- NA
    res <- .rel_get("chisqposttest")(data = raw, rows = "g", cols = "y")
    notice <- grep("missing value", .fu_notices(res), value = TRUE)
    expect_match(notice, sprintf("1 of %d rows (", kept), fixed = TRUE)
    expect_match(notice, sprintf("describes the remaining %d rows", kept - 1L), fixed = TRUE)
})

test_that("chisqposttest: observed counts are whole-number cells, with no decimals to print", {
    d <- .fu_homogeneous()
    counts <- table(d$g, d$y)
    res <- .rel_get("chisqposttest")(data = d, rows = "g", cols = "y", posthoc = "bonferroni",
                                     showDetailedTables = TRUE)
    observed <- chisq_wide(res$contingencyTable, "observed")
    # jamovi prints an integer cell as it is and formats a double cell ("56.0").
    expect_true(is.integer(observed))
    expect_identical(as.vector(observed), as.vector(unclass(counts)))
    pair <- res$pairwiseCells
    counted <- grep("^([0-9]+|total)\\[observed\\]$", names(pair$columns), value = TRUE)
    for (key in pair$rowKeys[1:3]) for (col in counted)
        expect_true(is.integer(pair$getCell(rowKey = key, col)$value), info = paste(key, col))
    expect_identical(pair$getCell(rowKey = pair$rowKeys[[1]], "total[observed]")$value, 20L)
    expect_identical(pair$getCell(rowKey = pair$rowKeys[[3]], "total[observed]")$value, 40L)
})

test_that("chisqposttest and tableone: the welcome text does not name a module the user may not have", {
    d <- .fu_homogeneous()
    welcome <- .fu_text(.rel_get("chisqposttest")(data = d)$todo$content)
    expect_match(welcome, "Welcome to Chi-Square Post-Hoc Tests", fixed = TRUE)
    expect_false(grepl("Clinico", welcome, fixed = TRUE))
    welcome <- .fu_text(.rel_get("tableone")(data = d)$todo$content)
    expect_match(welcome, "Welcome to the Table One Generator", fixed = TRUE)
    expect_false(grepl("Clinico", welcome, fixed = TRUE))
})

test_that("crosstable NEJM: the grouping variable is not captioned as the dependent variable, and the heading is not repeated", {
    d <- .fu_trial()
    res <- .rel_get("crosstable")(data = d, vars = c("age", "sex"), group = "arm", sty = "nejm",
                                  styledTable = TRUE)
    expect_gt(res$tangramTable$rowCount, 2)
    for (col in res$tangramTable$columns) expect_no_match(paste(col$title, col$superTitle), "Dependent", fixed = TRUE)
    html <- paste(res$tablestyle4$content, collapse = " ")
    expect_true(grepl("<table", html, fixed = TRUE))
    expect_false(grepl("Dependent", html, fixed = TRUE))
    expect_false(grepl("class=\"caption\"", html, fixed = TRUE))
    # The item above the table repeated the table's own title, "Cross Table - arm".
    expect_false("subtitle" %in% res$itemNames)
})

test_that("crosstable: one variable or one ignored setting is written in the singular, several in the plural", {
    d <- .fu_trial()
    one <- .rel_get("crosstable")(data = d, vars = "age", group = "arm", sty = "nejm",
                                  cont = "median", showSummary = TRUE)
    two <- .rel_get("crosstable")(data = d, vars = c("age", "sex"), group = "arm", sty = "nejm",
                                  cont = "median", pcat = "fisher", showSummary = TRUE)
    expect_match(.fu_text(one$notes$content),
                 "1 variable compared across the levels of arm using the NEJM style.", fixed = TRUE)
    expect_match(.fu_text(two$notes$content),
                 "2 variables compared across the levels of arm using the NEJM style.", fixed = TRUE)
    expect_match(.fu_text(one$summary$content),
                 "Cross table of 120 rows comparing 1 variable (age) across arm", fixed = TRUE)
    expect_match(.fu_text(two$summary$content),
                 "Cross table of 120 rows comparing 2 variables (age, sex) across arm", fixed = TRUE)
    ignored <- function(res) grep("does not apply", .fu_notices(res), value = TRUE)
    expect_match(ignored(one), paste("does not apply the following setting, so the table below is",
                                     "unchanged by it: Mean vs median."), fixed = TRUE)
    expect_match(ignored(two), paste("does not apply the following settings, so the table below is",
                                     "unchanged by them: Chi-square vs Fisher's exact test;",
                                     "Mean vs median."), fixed = TRUE)
})

test_that("chisqposttest: one cell or one significant pair is written in the singular, several in the plural", {
    # Row r1 expects 9, 7 and 4 here (one cell under 5), and 2.5, 1.6 and 0.9 in the
    # second table (three of six under 5, one under 1).
    mild <- data.frame(g = factor(rep(c("r1", "r2"), c(20, 80))),
                       y = factor(c(rep(c("a", "b", "c"), c(9, 7, 4)), rep(c("a", "b", "c"), c(36, 28, 16)))))
    expected <- outer(table(mild$g), table(mild$y)) / nrow(mild)
    expect_identical(sum(expected < 5), 1L)
    res <- .rel_get("chisqposttest")(data = mild, rows = "g", cols = "y", showAssumptionsCheck = TRUE)
    expect_match(.fu_text(res$assumptionsCheck$content), "Note: 1 cell has an expected count", fixed = TRUE)

    sparse <- data.frame(g = factor(rep(c("r1", "r2"), c(5, 45))),
                         y = factor(c("a", "a", "b", "b", "c", rep(c("a", "b", "c"), c(23, 14, 8)))))
    expected <- outer(table(sparse$g), table(sparse$y)) / nrow(sparse)
    expect_identical(c(sum(expected < 5), sum(expected < 1)), c(3L, 1L))
    res <- .rel_get("chisqposttest")(data = sparse, rows = "g", cols = "y")
    expect_match(grep("usual 20% limit", .fu_notices(res), value = TRUE),
                 "3 of 6 cells (50%) have an expected count below 5, above the usual 20% limit, and 1 cell is below 1.",
                 fixed = TRUE)
    # Row r1 expects 2.4, 0.96 and 0.64 here: two cells under 1.
    sparse <- data.frame(g = factor(rep(c("r1", "r2"), c(4, 46))),
                         y = factor(c("a", "a", "b", "c", rep(c("a", "b", "c"), c(28, 11, 7)))))
    expected <- outer(table(sparse$g), table(sparse$y)) / nrow(sparse)
    expect_identical(c(sum(expected < 5), sum(expected < 1)), c(3L, 2L))
    res <- .rel_get("chisqposttest")(data = sparse, rows = "g", cols = "y")
    expect_match(grep("usual 20% limit", .fu_notices(res), value = TRUE),
                 "limit, and 2 cells are below 1.", fixed = TRUE)

    # 21/39, 30/30 and 39/21 of 60: only the first against the last survives Bonferroni.
    pairs <- data.frame(g = factor(rep(c("A", "B", "C"), each = 60)),
                        y = factor(c(rep(c("n", "p"), c(21, 39)), rep(c("n", "p"), c(30, 30)),
                                     rep(c("n", "p"), c(39, 21)))))
    p <- vapply(list(c("A", "B"), c("A", "C"), c("B", "C")), function(k) {
        sub <- droplevels(pairs[pairs$g %in% k, ])
        stats::chisq.test(table(sub$g, sub$y), correct = FALSE)$p.value
    }, numeric(1))
    expect_identical(sum(p * 3 < 0.05), 1L)
    res <- .rel_get("chisqposttest")(data = pairs, rows = "g", cols = "y", posthoc = "bonferroni",
                                     showClinicalSummary = TRUE)
    expect_match(.fu_text(res$clinicalSummary$content),
                 "revealed 1 significant pairwise difference out of 3 comparisons after Bonferroni correction.",
                 fixed = TRUE)
    pairs$y[pairs$g == "B"] <- rep(c("n", "p"), c(21, 39))
    res <- .rel_get("chisqposttest")(data = pairs, rows = "g", cols = "y", posthoc = "bonferroni",
                                     showClinicalSummary = TRUE)
    expect_match(.fu_text(res$clinicalSummary$content),
                 "revealed 2 significant pairwise differences out of 3 comparisons after Bonferroni correction.",
                 fixed = TRUE)
})

test_that("tableone: the summary writes 'Categorical: 1' and one percentage precision throughout", {
    set.seed(11)
    d <- data.frame(age = round(rnorm(150, 60, 10)), sex = factor(sample(c("F", "M"), 150, TRUE)))
    d$age[1:27] <- NA
    res <- .rel_get("tableone")(data = d, vars = c("age", "sex"), excl = TRUE, showSummary = TRUE)
    summary <- .fu_text(res$summary$content)
    expect_match(summary, "Variable types: Categorical: 1; Numeric: 1", fixed = TRUE)
    pct <- sprintf("%.1f%%", 100 * 27 / 150)
    expect_match(summary, sprintf("27 cases (%s) excluded", pct), fixed = TRUE)
    notices <- vapply(Filter(function(i) inherits(i, "Notice"), res$items), function(n) as.character(n$content), "")
    expect_match(paste(notices, collapse = " "),
                 sprintf("Notable case loss: %s (27/150) cases excluded; 123 retained.", pct), fixed = TRUE)
})
