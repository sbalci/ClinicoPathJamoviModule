# Release 1.2.0 repairs: crosstable, tableone, chisqposttest.
# One test per defect; every oracle is computed here with base R.

# Source tree: the local DESCRIPTION. R CMD check runs the installed tests, which have none.
.rel_pkg <- local({
    d <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(d)) as.character(read.dcf(d, "Package")[1L]) else testthat::testing_package()
})
stopifnot(is.character(.rel_pkg), length(.rel_pkg) == 1L, nzchar(.rel_pkg))
.rel_get <- function(name) get(name, envir = asNamespace(.rel_pkg), inherits = FALSE)

.rel_text <- function(html) {
    x <- gsub("<[^>]+>", " ", paste(as.character(html), collapse = " "))
    x <- gsub("&nbsp;", " ", x, fixed = TRUE)
    x <- gsub("&lt;", "<", x, fixed = TRUE)
    trimws(gsub("\\s+", " ", x))
}

# Rows of an HTML table as character vectors of trimmed cell text.
.rel_rows <- function(html) {
    html <- gsub("[\r\n]+", " ", paste(as.character(html), collapse = " "))
    rows <- regmatches(html, gregexpr("<tr[^>]*>.*?</tr>", html, perl = TRUE))[[1]]
    lapply(rows, function(row) {
        cells <- regmatches(row, gregexpr("<t[dh][^>]*>.*?</t[dh]>", row, perl = TRUE))[[1]]
        vapply(cells, .rel_text, character(1), USE.NAMES = FALSE)
    })
}

# A native table as rows of cell text: the column titles, then the cells of each row.
.rel_native <- function(table) {
    cols <- Filter(function(col) isTRUE(col$visible), table$columns)
    cells <- lapply(cols, function(col) vapply(col$cells, function(cell)
        if (is.numeric(cell$value)) sprintf("%.3f", cell$value) else paste(cell$value), character(1)))
    titles <- vapply(cols, function(col) col$title, character(1), USE.NAMES = FALSE)
    c(list(titles), lapply(seq_len(table$rowCount), function(i) vapply(cells, `[[`, character(1), i, USE.NAMES = FALSE)))
}

.rel_note <- function(table, key) paste(table$notes[[key]]$note)

.rel_cell <- function(table, key, col) table$getCell(rowKey = key, col)$value

# Total (n = 38) vs Subtotal (n = 32) resection: the group named "Total" is
# older, so its statistics cannot be mistaken for the whole cohort's.
.rel_resection <- function() {
    set.seed(3)
    d <- data.frame(
        resection = factor(sample(c("Subtotal", "Total"), 70, TRUE)),
        age = round(rnorm(70, 62, 9)),
        lvi = factor(sample(c("Absent", "Present"), 70, TRUE)))
    d$age[d$resection == "Total"] <- d$age[d$resection == "Total"] + 8
    d
}

test_that("crosstable arsenal: a group level named Total shows that group, not the whole cohort", {
    d <- .rel_resection()
    is_total <- d$resection == "Total"
    n_total <- sum(is_total)
    own <- sprintf("%.1f (%.1f)", mean(d$age[is_total]), sd(d$age[is_total]))
    cohort <- sprintf("%.1f (%.1f)", mean(d$age), sd(d$age))
    expect_false(identical(own, cohort))
    k <- sum(d$lvi[is_total] == "Absent")
    own_lvi <- sprintf("%d (%.1f%%)", k, 100 * k / n_total)

    res <- .rel_get("crosstable")(data = d, vars = c("age", "lvi"), group = "resection",
                                  sty = "arsenal", styledTable = TRUE)
    rows <- .rel_native(res$arsenalTable)
    row <- function(level) rows[[which(vapply(rows, function(r) identical(r[2], level), logical(1)))]]
    col <- which(rows[[1]] == "Total")
    expect_length(col, 1L)
    all_col <- which(rows[[1]] == "Overall")
    expect_length(all_col, 1L)
    expect_identical(row("Mean (SD)")[c(col, all_col)], c(own, cohort))
    expect_identical(row("Absent")[col], own_lvi)
    expect_identical(rows[[2]][c(1, col, all_col)], c("N", n_total, nrow(d)))

    # the styled version, which prints the sizes in its headings
    rows <- .rel_rows(res$tablestyle1$content)
    header <- rows[[1]]
    col <- which(header == sprintf("Total (N=%d)", n_total))
    expect_length(col, 1L)
    mean_row <- rows[[which(vapply(rows, function(r) identical(r[1], "Mean (SD)"), logical(1)))]]
    absent_row <- rows[[which(vapply(rows, function(r) identical(r[1], "Absent"), logical(1)))]]
    expect_identical(mean_row[col], own)
    expect_identical(absent_row[col], own_lvi)
    # The all-groups column is still there, under a name of its own.
    all_col <- which(header == sprintf("Overall (N=%d)", nrow(d)))
    expect_length(all_col, 1L)
    expect_identical(mean_row[all_col], cohort)
})

test_that("crosstable arsenal: the all-groups column never shares its name with a group level", {
    # The column is "Total" unless a level is called Total, then "Overall", and
    # "All groups" when both names are taken. A level called Overall on its own
    # leaves "Total" free, so nothing is renamed.
    set.seed(5)
    header <- function(lv) {
        d <- data.frame(g = factor(sample(lv, 150, TRUE), levels = lv), age = round(rnorm(150, 60, 10)))
        res <- .rel_get("crosstable")(data = d, vars = "age", group = "g", sty = "arsenal", styledTable = TRUE)
        native <- .rel_native(res$arsenalTable)
        rows <- .rel_rows(res$tablestyle1$content)
        mean_row <- rows[[which(vapply(rows, function(r) identical(r[1], "Mean (SD)"), logical(1)))]]
        cohort <- sprintf("%.1f (%.1f)", mean(d$age), sd(d$age))
        list(header = rows[[1]], d = d, all_col = which(mean_row == cohort), native = native,
             native_all = which(native[[3]] == cohort))
    }
    expect_all_groups <- function(h, label) {
        groups <- sprintf("%s (N=%d)", levels(h$d$g), as.integer(table(h$d$g)))
        expect_identical(h$header[-1], c(groups, sprintf("%s (N=%d)", label, nrow(h$d)), "p value"))
        # the renamed column still holds the whole cohort
        expect_identical(h$all_col, length(groups) + 2L)
        expect_identical(h$native[[1]][-(1:2)], c(levels(h$d$g), label, "p"))
        expect_identical(h$native[[2]][-c(1:2, length(h$native[[2]]))], as.character(c(table(h$d$g), nrow(h$d))))
        expect_identical(h$native_all, length(groups) + 3L)
    }
    expect_all_groups(header(c("Subtotal", "Partial")), "Total")
    expect_all_groups(header(c("Overall", "Partial")), "Total")
    expect_all_groups(header(c("Total", "Partial")), "Overall")
    expect_all_groups(header(c("Total", "Overall", "Partial")), "All groups")
})

test_that("crosstable finalfit: a group level named Total builds the table with that group's values", {
    d <- .rel_resection()
    is_total <- d$resection == "Total"
    own <- sprintf("%.1f (%.1f)", mean(d$age[is_total]), sd(d$age[is_total]))
    k <- sum(d$lvi[is_total] == "Absent")
    own_lvi <- sprintf("%d (%.1f)", k, 100 * k / sum(is_total))

    res <- .rel_get("crosstable")(data = d, vars = c("age", "lvi"), group = "resection",
                                  sty = "finalfit")
    table <- res$finalfitTable
    df <- table$asDF
    expect_gt(nrow(df), 0L)
    titles <- vapply(table$columns, function(col) col$title, character(1))
    group_cols <- grep("^g[0-9]+$", names(titles), value = TRUE)
    total_col <- group_cols[titles[group_cols] == "Total"]
    expect_length(total_col, 1L)
    expect_identical(as.character(df[[total_col]][df$levels %in% "Mean (SD)"]), own)
    expect_identical(as.character(df[[total_col]][df$levels %in% "Absent"]), own_lvi)
    expect_identical(as.character(df$total[df$levels %in% "Mean (SD)"]),
                     sprintf("%.1f (%.1f)", mean(d$age), sd(d$age)))
})

test_that("crosstable arsenal and finalfit: other reserved group labels keep each group's values", {
    set.seed(4)
    d <- data.frame(
        grp = factor(sample(c("label", "p", "levels", "lvi"), 120, TRUE)),
        age = rnorm(120, 60, 8),
        lvi = factor(sample(c("Absent", "Present"), 120, TRUE)))
    d$age <- d$age + 6 * as.integer(d$grp)
    own <- vapply(levels(d$grp), function(lv)
        sprintf("%.1f (%.1f)", mean(d$age[d$grp == lv]), sd(d$age[d$grp == lv])), character(1))
    expect_identical(anyDuplicated(own), 0L)

    ars <- .rel_get("crosstable")(data = d, vars = c("age", "lvi"), group = "grp", sty = "arsenal",
                                  styledTable = TRUE)
    rows <- .rel_native(ars$arsenalTable)
    mean_row <- rows[[which(vapply(rows, function(r) identical(r[2], "Mean (SD)"), logical(1)))]]
    for (lv in levels(d$grp)) {
        col <- 2L + which(rows[[1]][-(1:2)] == lv)
        col <- col[col <= 2L + nlevels(d$grp)]                    # the p-value column is called p too
        expect_length(col, 1L)
        expect_identical(mean_row[col], own[[lv]], info = lv)
        expect_identical(rows[[2]][col], as.character(sum(d$grp == lv)), info = lv)
    }
    rows <- .rel_rows(ars$tablestyle1$content)
    header <- rows[[1]]
    mean_row <- rows[[which(vapply(rows, function(r) identical(r[1], "Mean (SD)"), logical(1)))]]
    for (lv in levels(d$grp)) {
        col <- which(header == sprintf("%s (N=%d)", lv, sum(d$grp == lv)))
        expect_length(col, 1L)
        expect_identical(mean_row[col], own[[lv]], info = lv)
    }

    fin <- .rel_get("crosstable")(data = d, vars = c("age", "lvi"), group = "grp", sty = "finalfit")
    table <- fin$finalfitTable
    df <- table$asDF
    expect_gt(nrow(df), 0L)
    titles <- vapply(table$columns, function(col) col$title, character(1))
    for (lv in levels(d$grp)) {
        col <- grep("^g[0-9]+$", names(titles), value = TRUE)
        col <- col[titles[col] == lv]
        expect_length(col, 1L)
        expect_identical(as.character(df[[col]][df$levels %in% "Mean (SD)"]), own[[lv]], info = lv)
    }
})

test_that("crosstable NEJM, Lancet and Hmisc: proportions are not rounded to one decimal", {
    d <- data.frame(
        arm = factor(rep(c("A", "B"), c(33, 37))),
        age = c(seq(41, 73), seq(38, 74)),
        lvi = factor(c(rep(c("Absent", "Present"), c(25, 8)), rep(c("Absent", "Present"), c(24, 13)))))
    # 8/33 = 0.242 and 13/37 = 0.351 were both printed as 0.2 and 0.4.
    for (sty in c("nejm", "lancet", "hmisc")) {
        res <- .rel_get("crosstable")(data = d, vars = c("age", "lvi"), group = "arm", sty = sty,
                                      styledTable = TRUE)
        rows <- .rel_native(res$tangramTable)
        row <- function(label) rows[[which(vapply(rows, function(r) identical(r[1], label), logical(1)))]]
        text <- gsub("\\s", "", .rel_text(res$tablestyle4$content))
        for (lv in c("A", "B")) {
            n <- sum(d$arm == lv)
            k <- sum(d$lvi[d$arm == lv] == "Present")
            expect_true(grepl(paste0(sprintf("%.3f", k / n), k, "/", n), text, fixed = TRUE),
                        info = paste(sty, lv))
            expect_identical(row("lvi")[c(2, which(rows[[1]] == lv))], c("Present", sprintf("%.3f (%d/%d)", k / n, k, n)),
                             info = paste(sty, lv))
            # Continuous rows keep one decimal (Hmisc type-8 quartiles).
            q <- stats::quantile(d$age[d$arm == lv], c(0.25, 0.5, 0.75), type = 8)
            expect_identical(row("age")[c(2, which(rows[[1]] == lv))],
                             c("Q1 / median / Q3", paste(sprintf("%.1f", q), collapse = " / ")), info = paste(sty, lv))
            expect_true(grepl(paste(sprintf("%.1f", q), collapse = ""), text, fixed = TRUE),
                        info = paste(sty, lv))
        }
    }
})

test_that("crosstable NEJM, Lancet and Hmisc: the table says what its cells contain", {
    d <- data.frame(
        arm = factor(rep(c("A", "B"), c(33, 37))),
        age = c(seq(41, 73), seq(38, 74)),
        lvi = factor(c(rep(c("Absent", "Present"), c(25, 8)), rep(c("Absent", "Present"), c(24, 13)))))
    res <- .rel_get("crosstable")(data = d, vars = c("age", "lvi"), group = "arm", sty = "nejm",
                                  styledTable = TRUE)
    for (text in c(.rel_note(res$tangramTable, "cells"), .rel_text(res$tablestyle4$content))) {
        expect_match(text, "lower quartile, the median and the upper quartile", fixed = TRUE)
        expect_match(text, "count over the number of non-missing observations in that group", fixed = TRUE)
    }
})

test_that("crosstable SMD: a categorical variable has no signed SMD, only its size", {
    d <- data.frame(
        arm = factor(rep(c("Control", "Treatment"), each = 50)),
        lvi = factor(c(rep(c("Absent", "Present"), c(20, 30)), rep(c("Absent", "Present"), c(30, 20)))),
        age = c(seq(40, 89), seq(45, 94)))
    # LVI Present is MORE frequent in Control (60% vs 40%), yet the binary
    # formula on the first level ("Absent") gave -0.408.
    p1 <- 0.4; p2 <- 0.6
    size <- abs(p1 - p2) / sqrt((p1 * (1 - p1) + p2 * (1 - p2)) / 2)
    a1 <- d$age[d$arm == "Control"]; a2 <- d$age[d$arm == "Treatment"]
    cont <- (mean(a1) - mean(a2)) / sqrt((var(a1) + var(a2)) / 2)

    res <- .rel_get("crosstable")(data = d, vars = c("lvi", "age"), group = "arm", showSMD = TRUE)
    table <- res$smdTable
    expect_identical(.rel_cell(table, "lvi", "smd"), "")
    expect_equal(.rel_cell(table, "lvi", "absSMD"), size, tolerance = 1e-10)
    expect_equal(.rel_cell(table, "age", "smd"), cont, tolerance = 1e-10)
    expect_lt(cont, 0)
    notes <- vapply(table$notes, function(n) n$note, character(1))
    expect_true(any(grepl("categorical SMD has no direction", notes, fixed = TRUE)))
})

test_that("crosstable SMD: with three or more groups the cells are empty, not missing", {
    d <- data.frame(
        arm = factor(rep(c("A", "B", "C"), each = 20)),
        age = seq(31, 90),
        lvi = factor(rep(c("Absent", "Present", "Present"), 20)))
    res <- .rel_get("crosstable")(data = d, vars = c("age", "lvi"), group = "arm", showSMD = TRUE)
    table <- res$smdTable
    notes <- vapply(table$notes, function(n) n$note, character(1))
    expect_true(any(grepl("cells are left empty", notes, fixed = TRUE)))
    for (key in c("age", "lvi"))
        for (col in c("vtype", "smd", "absSMD", "balance"))
            expect_identical(.rel_cell(table, key, col), "", info = paste(key, col))
})

test_that("crosstable summary: a p-value just under 0.05 is not printed as 0.050", {
    counts <- matrix(c(20, 24, 34, 18), 2)
    p <- stats::chisq.test(counts, correct = FALSE)$p.value
    expect_lt(p, 0.05)
    expect_identical(sprintf("%.3f", p), "0.050")
    d <- data.frame(
        v = factor(rep(c("A", "B", "A", "B"), as.vector(counts))),
        g = factor(rep(c("g1", "g2"), colSums(counts))))
    res <- .rel_get("crosstable")(data = d, vars = "v", group = "g", showSummary = TRUE)
    text <- .rel_text(res$summary$content)
    expect_match(text, "the one variable tested differed", fixed = TRUE)
    expect_false(grepl("p = 0.050)", text, fixed = TRUE))
    expect_match(text, sprintf("p = %.4f)", p), fixed = TRUE)

    # the formatter itself, at the values where rounding could cross 0.05
    fmt <- .rel_get("crosstableClass")$private_methods$.formatP
    expect_identical(fmt(c(0.0499996, 0.04996, 0.05, 0.0004, NA, 1)),
                     c("< 0.05", "= 0.04996", "= 0.050", "< 0.001", "n/a", "= 1.000"))
})

test_that("crosstable summary: only the tests that were run are named", {
    d <- data.frame(
        arm = factor(rep(c("A", "B"), each = 40)),
        lvi = factor(rep(c("Absent", "Present", "Present", "Absent"), c(25, 15, 22, 18))),
        age = c(seq(40, 79), seq(42, 81)))
    cat_only <- .rel_text(.rel_get("crosstable")(
        data = d, vars = "lvi", group = "arm", sty = "arsenal", showSummary = TRUE)$summary$content)
    expect_match(cat_only, "Categorical variables were compared with", fixed = TRUE)
    expect_false(grepl("ANOVA", cat_only, fixed = TRUE))
    expect_false(grepl("ontinuous variables", cat_only, fixed = TRUE))
    cont_only <- .rel_text(.rel_get("crosstable")(
        data = d, vars = "age", group = "arm", sty = "arsenal", showSummary = TRUE)$summary$content)
    expect_match(cont_only, "Continuous variables were compared with one-way ANOVA", fixed = TRUE)
    expect_false(grepl("chi-square", cont_only, fixed = TRUE))
})

test_that("crosstable finalfit: the median row is labelled Q1 to Q3, which is what it shows", {
    d <- data.frame(
        arm = factor(rep(c("A", "B"), each = 40)),
        size = c(seq(1.1, 8.9, length.out = 40), seq(2.3, 12.7, length.out = 40)))
    res <- .rel_get("crosstable")(data = d, vars = "size", group = "arm", sty = "finalfit",
                                  cont = "median")
    df <- res$finalfitTable$asDF
    expect_true("Median (Q1 to Q3)" %in% df$levels)
    expect_false("Median (IQR)" %in% df$levels)
    q <- stats::quantile(d$size[d$arm == "A"], c(0.5, 0.25, 0.75))
    expect_identical(as.character(df$g1[df$levels %in% "Median (Q1 to Q3)"]),
                     sprintf("%.1f (%.1f to %.1f)", q[1], q[2], q[3]))
})

.rel_expand <- function(counts) {
    d <- as.data.frame(as.table(counts))
    d <- d[rep(seq_len(nrow(d)), d$Freq), 1:2]
    names(d) <- c("r", "c")
    d
}

test_that("chisqposttest: a significant test is not flagged as an assumption problem for low power", {
    counts <- matrix(c(20, 10, 5, 8, 15, 12, 4, 9, 22), 3, byrow = TRUE,
                     dimnames = list(c("G1", "G2", "G3"), c("Neg", "Weak", "Strong")))
    test <- stats::chisq.test(counts, correct = FALSE)
    expect_lt(test$p.value, 0.05)
    expect_true(all(test$expected >= 5))
    power <- stats::pchisq(stats::qchisq(0.95, 4), 4, ncp = sum(counts) * 0.3^2, lower.tail = FALSE)
    expect_lt(power, 0.8)

    res <- .rel_get("chisqposttest")(data = .rel_expand(counts), rows = "r", cols = "c",
                                     showAssumptionsCheck = TRUE)
    text <- .rel_text(res$assumptionsCheck$content)
    expect_match(text, "Assumptions check: All conditions met", fixed = TRUE)
    expect_false(grepl("underpowered", text, fixed = TRUE))
    expect_false(grepl("Issues identified", text, fixed = TRUE))

    # A non-significant result keeps the remark, as a recommendation only.
    flat <- matrix(c(12, 11, 12, 11, 12, 12, 12, 12, 11), 3, byrow = TRUE,
                   dimnames = list(c("G1", "G2", "G3"), c("Neg", "Weak", "Strong")))
    expect_gt(stats::chisq.test(flat, correct = FALSE)$p.value, 0.05)
    flat_power <- stats::pchisq(stats::qchisq(0.95, 4), 4, ncp = sum(flat) * 0.3^2, lower.tail = FALSE)
    res <- .rel_get("chisqposttest")(data = .rel_expand(flat), rows = "r", cols = "c",
                                     showAssumptionsCheck = TRUE)
    text <- .rel_text(res$assumptionsCheck$content)
    expect_match(text, sprintf("Power = %.1f%%", 100 * flat_power), fixed = TRUE)
    expect_match(text, "Recommendations", fixed = TRUE)
    expect_false(grepl("Issues identified", text, fixed = TRUE))
})

test_that("chisqposttest: the Methods sentence mentions Fisher only when a pairwise test used it", {
    counts <- matrix(c(20, 10, 5, 8, 15, 12, 4, 9, 22), 3, byrow = TRUE,
                     dimnames = list(c("G1", "G2", "G3"), c("Neg", "Weak", "Strong")))
    # Oracle: no pairwise sub-table has an expected count below 5.
    smallest <- min(
        vapply(utils::combn(3, 2, simplify = FALSE), function(i)
            min(stats::chisq.test(counts[i, ], correct = FALSE)$expected), numeric(1)),
        vapply(utils::combn(3, 2, simplify = FALSE), function(i)
            min(stats::chisq.test(counts[, i], correct = FALSE)$expected), numeric(1)))
    expect_gte(smallest, 5)
    res <- .rel_get("chisqposttest")(data = .rel_expand(counts), rows = "r", cols = "c",
                                     copyReadySentences = TRUE)
    text <- .rel_text(res$reportSentences$content)
    expect_match(text, "6 pairwise sub-table comparisons were evaluated using uncorrected Pearson chi-square tests with",
                 fixed = TRUE)
    expect_false(grepl("automatic Fisher", text, fixed = TRUE))
})

test_that("chisqposttest: a table with more than 500 pairs says why no pairwise test was run", {
    d <- data.frame(
        r = factor(rep(sprintf("L%02d", 1:40), each = 30)),
        c = factor(rep(c("a", "b", "c"), 400)))
    d$c[d$r %in% sprintf("L%02d", 1:10)] <- "a"
    expect_lt(stats::chisq.test(table(d$r, d$c))$p.value, 0.05)
    expect_gt(choose(40, 2) + choose(3, 2), 500)
    res <- .rel_get("chisqposttest")(data = d, rows = "r", cols = "c")
    # The reason is a native notice, not an amber box in the Multiple Testing panel.
    text <- paste(unlist(lapply(res$.__enclos_env__$private$.items, function(item)
        if (inherits(item, "Notice") && isTRUE(item$visible)) item$content)), collapse = " ")
    expect_match(text, "would need more than 500", fixed = TRUE)
    expect_false(grepl("insufficient data in subtables", text, fixed = TRUE))
    summary <- NULL
    for (item in res$.__enclos_env__$private$.items)
        if (inherits(item, "Notice") && grepl("Analysis summary", item$content, fixed = TRUE))
            summary <- item$content
    expect_match(summary, "no pairwise comparisons (more than 500 would be needed)", fixed = TRUE)
    expect_false(grepl("for this table shape", summary, fixed = TRUE))
})

.rel_small_scale <- function() {
    set.seed(11)
    data.frame(age = round(rnorm(60, 60, 10)), marker = rnorm(60, 2e-4, 5e-5))
}

test_that("tableone arsenal style: a small-scale variable does not force its decimals on the others", {
    d <- .rel_small_scale()
    res <- .rel_get("tableone")(data = d, vars = c("age", "marker"), sty = "t3", styledTable = TRUE)
    rows <- .rel_native(res$comprehensiveTable)
    shown <- vapply(Filter(function(r) identical(r[2], "Mean (SD)"), rows), `[[`, character(1), which(rows[[1]] == "Overall"))
    expect_identical(shown, c(sprintf("%.2f (%.2f)", mean(d$age), sd(d$age)),
                              sprintf("%.6f (%.6f)", mean(d$marker), sd(d$marker))))
    text <- .rel_text(res$tablestyle3$content)
    expect_match(text, sprintf("%.2f (%.2f)", mean(d$age), sd(d$age)), fixed = TRUE)
    expect_false(grepl(sprintf("%.6f", mean(d$age)), text, fixed = TRUE))
    expect_match(text, sprintf("%.6f (%.6f)", mean(d$marker), sd(d$marker)), fixed = TRUE)
})

test_that("tableone gtsummary style: small-scale quartiles keep more than one significant figure", {
    d <- .rel_small_scale()
    q <- unname(stats::quantile(d$marker, c(0.5, 0.25, 0.75), type = 2))
    shown <- sprintf("%.6f", floor(q * 1e6 + 0.5) / 1e6)
    expect_false(identical(shown[2], shown[3]))
    expect_identical(sprintf("%.4f", q[2]), sprintf("%.4f", q[3]))
    res <- .rel_get("tableone")(data = d, vars = c("age", "marker"), sty = "t2", styledTable = TRUE)
    rows <- .rel_native(res$publicationTable)
    marker <- Filter(function(r) identical(r[1], "marker"), rows)[[1]]
    expect_identical(marker[which(rows[[1]] == "Overall")], sprintf("%s (%s, %s)", shown[1], shown[2], shown[3]))
    text <- .rel_text(res$tablestyle2$content)
    expect_match(text, sprintf("%s (%s, %s)", shown[1], shown[2], shown[3]), fixed = TRUE)
})
