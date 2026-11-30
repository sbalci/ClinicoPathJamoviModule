# Pre-release 1.1.8 regression tests for psychopdaROC (review group B, findings B-1..B-9).
# Portable between ClinicoPath and meddecide.

.r118roc_pkg <- function() {
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    package <- if (file.exists(description)) read.dcf(description, fields = "Package")[[1L]]
               else testthat::testing_package()
    if (length(package) != 1L || is.na(package) || !nzchar(trimws(package))) {
        stop("Cannot determine package under test", call. = FALSE)
    }
    package
}

.r118roc_run <- function(d, vars = "x", ...) {
    fun <- get("psychopdaROC", envir = asNamespace(.r118roc_pkg()), inherits = FALSE)
    args <- utils::modifyList(list(data = d, dependentVars = vars, classVar = "y",
        positiveClass = "D", negativeClass = "H", plotROC = FALSE, run = TRUE),
        list(...), keep.null = TRUE)
    suppressMessages(suppressWarnings(do.call(fun, args)))
}

.r118roc_notes <- function(table) paste(vapply(table$notes, function(n) n$note, ""), collapse = " | ")

.r118roc_data <- function(seed = 3, n0 = 60, n1 = 40, digits = 2) {
    set.seed(seed)
    data.frame(y = factor(c(rep("H", n0), rep("D", n1)), levels = c("H", "D")),
        x = round(c(rnorm(n0, 0, 1), rnorm(n1, 1, 1)), digits))
}

# Double NA cells travel as numbers and jamovi prints "NaN".
.r118roc_nan_cells <- function(table) {
    hits <- character(0)
    if (!isTRUE(table$visible) || table$rowCount == 0) return(hits)
    for (col in table$columns) {
        if (!isTRUE(col$visible)) next
        for (i in seq_len(table$rowCount)) {
            v <- table$getCell(rowNo = i, col$name)$value
            if (is.double(v) && length(v) == 1L && is.na(v)) hits <- c(hits, paste(col$name, i))
        }
    }
    hits
}

test_that("B-1 LOESS cutpoint method runs cutpointr's LOESS search", {
    # jamovi installs Imports only, and cutpointr merely Suggests fANCOVA.
    description <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(description)) {
        imports <- read.dcf(description, fields = "Imports")[[1L]]
        expect_true("fANCOVA" %in% sub("[ (].*$", "", trimws(strsplit(imports, ",")[[1]])))
    }
    skip_if_not_installed("fANCOVA")
    skip_if_not_installed("cutpointr")
    d <- .r118roc_data()
    r <- .r118roc_run(d, method = "maximize_loess_metric")
    t <- r$resultsTable$get("x")$asDF
    cp <- cutpointr::cutpointr(x = d$x, class = d$y, pos_class = "D", neg_class = "H",
        direction = ">=", method = cutpointr::maximize_loess_metric, metric = cutpointr::youden,
        tol_metric = 1e-6, break_ties = mean, silent = TRUE)
    expect_equal(t$cutpoint, unlist(cp$optimal_cutpoint)[1], tolerance = 1e-8)
    expect_true(is.finite(t$metricValue))
    expect_false(grepl("built-in Youden", .r118roc_notes(r$resultsTable$get("x")), fixed = TRUE))
})

test_that("B-2 Bootstrap iterations sets the resamples of the bootstrapped cutpoint", {
    skip_if_not_installed("cutpointr")
    skip_if_not_installed("withr")
    d <- .r118roc_data()
    r <- .r118roc_run(d, method = "maximize_boot_metric", boot_runs = 100, seed = 99)
    oracle <- function(bc) withr::with_seed(99, cutpointr::cutpointr(x = d$x, class = d$y,
        pos_class = "D", neg_class = "H", direction = ">=",
        method = cutpointr::maximize_boot_metric, metric = cutpointr::youden,
        tol_metric = 1e-6, break_ties = mean, boot_cut = bc, silent = TRUE))
    cut100 <- unlist(oracle(100)$optimal_cutpoint)[1]
    cut50 <- unlist(oracle(50)$optimal_cutpoint)[1]
    expect_false(isTRUE(all.equal(cut100, cut50)))   # the fixture distinguishes the two
    expect_equal(r$resultsTable$get("x")$asDF$cutpoint, cut100, tolerance = 1e-8)
    expect_match(r$procedureNotes$content, "Bootstrap resamples averaged for the cutpoint: 100", fixed = TRUE)
})

test_that("B-3 the chi-squared metric never selects a reversed cut-point", {
    d <- .r118roc_data(seed = 21, digits = 1)
    rev <- .r118roc_run(d, direction = "<=", metric = "p_chisquared")$resultsTable$get("x")$asDF
    expect_true(all(rev$youden >= 0))          # was one row with Youden -0.34
    fwd <- .r118roc_run(d, metric = "p_chisquared")$resultsTable$get("x")$asDF
    yy <- d$y == "D"
    cuts <- sort(unique(d$x))
    x2 <- vapply(cuts, function(k) {
        p <- d$x >= k
        tab <- c(sum(p & yy), sum(p & !yy), sum(!p & !yy), sum(!p & yy))
        den <- (tab[1] + tab[2]) * (tab[1] + tab[4]) * (tab[3] + tab[2]) * (tab[3] + tab[4])
        if (den == 0) 0 else sign(tab[1] * tab[3] - tab[2] * tab[4]) *
            length(yy) * (tab[1] * tab[3] - tab[2] * tab[4])^2 / den
    }, numeric(1))
    expect_equal(fwd$cutpoint, mean(cuts[abs(x2 - max(x2)) <= 1e-6]))
    expect_equal(fwd$metricValue, max(x2), tolerance = 1e-8)
})

test_that("B-4 the tolerance note appears only for methods that use the tolerance", {
    d <- .r118roc_data()
    for (m in c("oc_youden_kernel", "oc_cost_ratio", "oc_manual")) {
        r <- .r118roc_run(d, method = m, tol_metric = 0.05, specifyCutScore = "0.5")
        expect_false(grepl("Metric tolerance is", .r118roc_notes(r$resultsTable$get("x")), fixed = TRUE))
    }
    r <- .r118roc_run(d, tol_metric = 0.05)
    expect_match(.r118roc_notes(r$resultsTable$get("x")), "Metric tolerance is 0.05", fixed = TRUE)
})

test_that("B-5 undefined cells are blank, not NaN; Brier is hidden when no marker is a probability", {
    d <- .r118roc_data(seed = 31, n0 = 40, n1 = 20, digits = 1)
    d$z <- round(d$x + rnorm(nrow(d)), 1)
    r <- .r118roc_run(d, c("x", "z"), allObserved = TRUE, showThresholdTable = TRUE,
        compareClassifiers = TRUE, partialAUC = TRUE, direction = "<=")
    for (tab in list(r$resultsTable$get("x"), r$thresholdTable, r$rocComparisonTable, r$partialAUCTable))
        expect_identical(.r118roc_nan_cells(tab), character(0))
    rt <- r$resultsTable$get("x")$asDF
    expect_true(anyNA(c(rt$ppv, rt$npv)))   # a 0/0 predictive value, still read back as NA
    r2 <- .r118roc_run(d, c("x", "z"), compareClassifiers = TRUE)
    expect_false(r2$rocComparisonTable$getColumn("brier")$visible)
    expect_match(.r118roc_notes(r2$rocComparisonTable), "Brier score is not shown", fixed = TRUE)
    d$p <- stats::plogis(d$x)
    r3 <- .r118roc_run(d, c("p"), compareClassifiers = TRUE)
    yy <- as.numeric(d$y == "D")
    expect_true(r3$rocComparisonTable$getColumn("brier")$visible)
    expect_equal(r3$rocComparisonTable$asDF$brier, mean((d$p - yy)^2), tolerance = 1e-10)
    d2 <- d; d2$x[d2$y == "D"] <- d2$x[d2$y == "D"] + 10
    r4 <- .r118roc_run(d2, "x", powerAnalysis = TRUE)
    expect_identical(.r118roc_nan_cells(r4$powerAnalysisTable), character(0))
    expect_match(.r118roc_notes(r4$powerAnalysisTable), "Power is blank", fixed = TRUE)
})

test_that("B-6 the threshold table lists only finite cut-offs", {
    d <- .r118roc_data(seed = 8, n0 = 50, n1 = 30, digits = 0)
    for (dir in c(">=", "<=")) {
        tt <- .r118roc_run(d, showThresholdTable = TRUE, direction = dir)$thresholdTable$asDF
        expect_true(all(is.finite(tt$threshold)))
        expect_setequal(tt$threshold, unique(d$x))   # every observed value, nothing else
    }
})

test_that("B-7 Basic guidance uses the same six AUC bands as the table", {
    r <- .r118roc_run(.r118roc_data(), showExplanations = TRUE, clinicalMode = "basic")
    expect_match(r$procedureNotes$content,
        "0.6 to 0.7 poor, 0.5 to 0.6 minimal, and below 0.5 below chance", fixed = TRUE)
})

test_that("B-8 the power column is titled Power at Current N", {
    ryaml <- testthat::test_path("..", "..", "jamovi", "psychopdaROC.r.yaml")
    skip_if_not(file.exists(ryaml), "source tree only")
    txt <- readLines(ryaml, warn = FALSE)
    at <- grep("- name: observed_power", txt, fixed = TRUE)
    expect_length(at, 1L)
    expect_match(txt[at + 1L], "title: Power at Current N", fixed = TRUE)
})

test_that("B-9 cost-ratio ties follow Tie Breaking Method and are disclosed", {
    set.seed(7)
    d <- data.frame(y = factor(c(rep("H", 70), rep("D", 30)), levels = c("D", "H")),
        x = round(c(rnorm(70, 50, 10), rnorm(30, 40, 10)), 0))
    yy <- d$y == "D"; prev <- mean(yy)
    cuts <- sort(unique(d$x))
    score <- vapply(cuts, function(k) {
        p <- d$x <= k
        mean(p[yy]) * prev - 1 * mean(p[!yy]) * (1 - prev)
    }, numeric(1))
    tied <- cuts[abs(score - max(score)) <= 1e-9]
    expect_gt(length(tied), 1L)                       # the fixture has a tie
    rm <- .r118roc_run(d, direction = "<=", method = "oc_cost_ratio", costratioFP = 1)$resultsTable$get("x")
    expect_equal(rm$asDF$cutpoint, mean(tied))
    p <- d$x <= mean(tied)
    expect_equal(rm$asDF$sensitivity, mean(p[yy]))
    expect_match(.r118roc_notes(rm), "Several cut-points tie for the best value of the selected cutpoint method", fixed = TRUE)
    rmed <- .r118roc_run(d, direction = "<=", method = "oc_cost_ratio", costratioFP = 1,
        break_ties = "median")$resultsTable$get("x")$asDF
    expect_equal(rmed$cutpoint, stats::median(tied))
    rall <- .r118roc_run(d, direction = "<=", method = "oc_cost_ratio", costratioFP = 1,
        break_ties = "c")$resultsTable$get("x")$asDF
    expect_setequal(rall$cutpoint, tied)
})

test_that("DeLong with a subgroup compares the markers within each level (pROC::roc.test oracle)", {
    skip_if_not_installed("pROC")
    set.seed(21)
    n <- 240
    y <- factor(ifelse(runif(n) < 0.4, "D", "H"), levels = c("H", "D"))
    g <- factor(sample(c("Site A", "Site (B)"), n, TRUE), levels = c("Site A", "Site (B)"))
    x1 <- rnorm(n, ifelse(y == "D", 1.2, 0)); x2 <- rnorm(n, ifelse(y == "D", 0.5, 0))
    x2[c(3, 17)] <- NA
    d <- data.frame(y, g, x1, x2)
    r <- .r118roc_run(d, vars = c("x1", "x2"), delongTest = TRUE, subGroup = "g")
    tab <- r$delongComparisonTable
    df <- tab$asDF
    expect_equal(nrow(df), 2L)
    for (lv in levels(g)) {
        s <- d[d$g == lv & stats::complete.cases(d), ]
        o <- pROC::roc.test(pROC::roc(s$y, s$x1, levels = c("H", "D"), direction = "<", quiet = TRUE),
                            pROC::roc(s$y, s$x2, levels = c("H", "D"), direction = "<", quiet = TRUE),
                            method = "delong", paired = TRUE)
        row <- df[startsWith(df$comparison, paste0(lv, ": ")), ]
        expect_equal(nrow(row), 1L)
        expect_equal(abs(row$auc_diff), abs(unname(diff(o$estimate))), tolerance = 1e-8)
        expect_equal(row$p, o$p.value, tolerance = 1e-6)
    }
    notes <- .r118roc_notes(tab)
    expect_match(notes, "within each level of g", fixed = TRUE)
    expect_match(notes, "within each subgroup level", fixed = TRUE)
    expect_match(notes, "2 row(s) with a missing value", fixed = TRUE)
})

test_that("DeLong skips a level left with one class by listwise deletion instead of stopping", {
    # Each marker alone has 2 positives in level B (so the per-marker ROC tables run), but their
    # missing values do not overlap, so no positive in B has both markers: DeLong cannot pair them.
    set.seed(22)
    d <- data.frame(y = factor(c(rep("H", 40), rep("D", 30), rep("H", 12), rep("D", 4)), levels = c("H", "D")),
                    g = factor(c(rep("A", 70), rep("B", 16))))
    d$x1 <- rnorm(nrow(d), ifelse(d$y == "D", 1, 0)); d$x2 <- rnorm(nrow(d), ifelse(d$y == "D", 0.6, 0))
    posB <- which(d$g == "B" & d$y == "D")
    d$x1[posB[1:2]] <- NA; d$x2[posB[3:4]] <- NA
    r <- .r118roc_run(d, vars = c("x1", "x2"), delongTest = TRUE, subGroup = "g")
    df <- r$delongComparisonTable$asDF
    expect_equal(nrow(df), 1L)
    expect_true(startsWith(df$comparison, "A: "))
    expect_match(.r118roc_notes(r$delongComparisonTable), "Not tested in B (0 positive, 12 negative)", fixed = TRUE)
})

test_that("DeLong without a subgroup is unchanged: one family, no subgroup note", {
    skip_if_not_installed("pROC")
    d <- .r118roc_data(seed = 23)
    d$x2 <- d$x + rnorm(nrow(d), 0, 1)
    r <- .r118roc_run(d, vars = c("x", "x2"), delongTest = TRUE)
    df <- r$delongComparisonTable$asDF
    o <- pROC::roc.test(pROC::roc(d$y, d$x, levels = c("H", "D"), direction = "<", quiet = TRUE),
                        pROC::roc(d$y, d$x2, levels = c("H", "D"), direction = "<", quiet = TRUE),
                        method = "delong", paired = TRUE)
    expect_equal(nrow(df), 1L)
    expect_equal(df$p, o$p.value, tolerance = 1e-6)
    expect_false(grepl(":", df$comparison, fixed = TRUE) && grepl("^[^:]+: ", df$comparison))
    expect_false(grepl("within each level", .r118roc_notes(r$delongComparisonTable), fixed = TRUE))
})

test_that("notes name subgroup items as 'marker (level)' and the below-0.5 sentence agrees in number", {
    set.seed(31)
    n <- 200
    y <- factor(ifelse(runif(n) < 0.4, "D", "H"), levels = c("H", "D"))
    d <- data.frame(y, g = factor(sample(c("Male", "Female"), n, TRUE)),
                    a = rnorm(n, ifelse(y == "D", -1, 0)), b = rnorm(n, ifelse(y == "D", -0.8, 0)),
                    c = rnorm(n, ifelse(y == "D", 1, 0)))
    r <- .r118roc_run(d, vars = c("a", "b", "c"), delongTest = TRUE, subGroup = "g")
    prose <- character()
    walk <- function(e) {
        if (inherits(e, "Table")) prose <<- c(prose, vapply(e$notes, function(n) n$note, ""))
        if (inherits(e, "Html") || inherits(e, "Preformatted")) prose <<- c(prose, paste(e$content, collapse = ""))
        if (inherits(e, "Group") || inherits(e, "Array")) for (k in e$items) walk(k)
    }
    walk(r)
    expect_false(any(grepl(":::", prose, fixed = TRUE)))
    dl <- .r118roc_notes(r$delongComparisonTable)
    expect_match(dl, "a (Male)", fixed = TRUE)
    expect_match(dl, "have AUCs below 0.5", fixed = TRUE)
    expect_match(.r118roc_notes(r$aucSummaryTable), "a (Female): ", fixed = TRUE)

    r1 <- .r118roc_run(d, vars = c("a", "c"), delongTest = TRUE)
    dl1 <- .r118roc_notes(r1$delongComparisonTable)
    expect_match(dl1, "a has an AUC below 0.5", fixed = TRUE)
})
