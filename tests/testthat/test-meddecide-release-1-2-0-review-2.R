# Regression tests for the second meddecide 1.2.0 pre-release review (2026-12-23).

local_meddecide_pkg <- local({
    desc_path <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(desc_path)) {
        read.dcf(desc_path, fields = "Package")[1, 1]
    } else {
        pkg <- testthat::testing_package()
        if (!nzchar(pkg)) stop("Cannot determine package under test.")
        pkg
    }
})

md_call <- function(fn, ...) {
    f <- get(fn, envir = asNamespace(local_meddecide_pkg), inherits = FALSE)
    do.call(f, list(...))
}

test_that("psychopdaROC names a subgroup without enough cases instead of failing on groupName", {
    set.seed(1)
    d <- data.frame(m = rnorm(90), site = rep(c("S1", "S2", "S3"), each = 30))
    d$y <- ifelse(runif(90) + d$m / 3 > .5, "dis", "ok")
    run <- function(y3) {
        d$y[d$site == "S3"] <- y3
        md_call("psychopdaROC", data = d, dependentVars = "m", classVar = "y", positiveClass = "dis",
                negativeClass = "ok", subGroup = "site", refVar = NULL, run = TRUE)
    }
    expect_error(run("ok"), "Subgroup S3 has no case of the positive class")
    expect_error(run("dis"), "Subgroup S3 has 0 case(s) of the negative class", fixed = TRUE)
    expect_error(run(c("dis", rep("ok", 29))), "Subgroup S3 has 1 case(s) of the positive class", fixed = TRUE)
})

test_that("psychopdaROC blanks an infinite Youden-reference cutoff and says why", {
    set.seed(1)
    d <- data.frame(y = rep(c("dis", "ok"), each = 40))
    d$m <- -2 * (d$y == "dis") + rnorm(80)
    r <- md_call("psychopdaROC", data = d, dependentVars = "m", classVar = "y", positiveClass = "dis",
                 negativeClass = "ok", subGroup = NULL, refVar = NULL, bootstrapCI = TRUE,
                 bootstrapReps = 100, run = TRUE)
    tab <- r$bootstrapCITable
    expect_identical(tab$getCell(rowNo = 2, col = "parameter")$value, "threshold")
    for (i in 2:4) expect_identical(tab$getCell(rowNo = i, col = "estimate")$value, "")
    expect_true(is.finite(tab$getCell(rowNo = 1, col = "estimate")$value))
    expect_match(tab$notes[["no_finite_cut"]]$note, "no finite cutoff")
})

md_compare <- function(A, B, pos = "pos", neg = "neg", g = rep(c("D", "H"), c(40, 60)), ...) {
    d <- data.frame(g = g, A = A, B = B, st = rep(c("a", "b"), c(89, 11)))
    md_call("decisioncompare", data = d, gold = "g", goldPositive = "D", goldNegative = "H",
            test1 = "A", test1Positive = pos, test1Negative = neg,
            test2 = "B", test2Positive = pos, test2Negative = neg,
            test3Positive = NULL, test3Negative = NULL, ...)
}
md_A <- rep(c("pos", "neg", "pos", "neg"), c(36, 4, 6, 54))
md_B <- rep(c("pos", "neg", "pos", "neg"), c(30, 10, 3, 57))

test_that("decisioncompare warns when a positive level is reversed, and only then", {
    bad <- md_compare(md_A, md_B, pos = "neg", neg = "pos")
    expect_true(.native_notice_has(bad, type = "STRONG_WARNING", pattern = "A classifies worse than chance"))
    # Agresti-Caffo: p1 = 5/42, p0 = 55/62
    p1 <- 5 / 42; p0 <- 55 / 62
    h <- qnorm(.975) * sqrt(p1 * (1 - p1) / 42 + p0 * (1 - p0) / 62)
    expect_true(.native_notice_has(bad, pattern = sprintf("95%% CI %.3f to %.3f", p1 - p0 - h, p1 - p0 + h)))
    expect_false(.native_notice_has(md_compare(md_A, md_B), pattern = "worse than chance"))
    # J = -0.05: within sampling variation, so no serious warning, but no "high sensitivity" label
    weak <- md_compare(rep(c("pos", "neg", "pos", "neg"), c(36, 4, 57, 3)), md_B)
    expect_false(.native_notice_has(weak, pattern = "worse than chance"))
    expect_true(any(grepl("add up to less than 100%", weak$comparisonTable$getCell(rowKey = "test_1_interp", col = "test")$footnotes, fixed = TRUE)))
})

test_that("decisioncompare discloses a corrected likelihood ratio and blanks one-class predictive values", {
    r <- md_compare(rep(c("pos", "neg"), c(36, 64)), md_B, showDescriptiveReport = TRUE, stratify = "st")
    html <- paste(unlist(lapply(r$items, function(x) if (inherits(x, "Html")) x$content)), collapse = " ")
    expect_match(html, "is infinite in the observed counts", fixed = TRUE)
    s <- r$stratifiedTable
    expect_identical(s$getCell(rowNo = 3, col = "stratum")$value, "b")
    expect_identical(s$getCell(rowNo = 3, col = "NPV")$value, "")
    expect_equal(s$getCell(rowNo = 3, col = "Spec")$value, 1)
})

test_that("enhancedROC reports the number of risk groups when ties prevent the Hosmer-Lemeshow test", {
    set.seed(3)
    d <- data.frame(y = rep(c("dis", "ok"), c(40, 160)))
    d$m <- 0
    i <- sample(200, 24)
    d$m[i] <- seq_len(24) / 2
    r <- md_call("enhancedROC", data = d, outcome = "y", positiveClass = "dis", predictors = "m",
                 calibrationAnalysis = TRUE, hosmerLemeshow = TRUE, validationNegative = NULL)
    expect_true(.native_notice_has(r, pattern = "risk group(s) for the Hosmer-Lemeshow test"))
    expect_false(.native_notice_has(r, pattern = "distinct values, too few"))
})

test_that("decisioncurve accepts a constant rule whose positive level is declared but absent", {
    set.seed(1)
    d <- data.frame(y = factor(rep(0:1, c(60, 40))), m = runif(100), z = 0)
    d$rule <- factor(rep("No", 100), levels = c("Treat", "No", "Unknown"))
    run <- function(v, p) md_call("decisioncurve", data = d, outcome = "y", outcomePositive = "1", models = "m",
                                  clinicalDecisionRule = TRUE, decisionRuleVar = v, decisionRulePositive = p)
    expect_true(.native_notice_has(run("rule", "Treat"), pattern = "treat-none line"))
    e <- tryCatch(run("z", "1"), error = conditionMessage)
    expect_match(e, "Available levels: 0.", fixed = TRUE)
})

test_that("kappa planners recognise percentages and offer enrichment only for a rare finding", {
    fixed <- function(...) md_call("kappaSizeFixedN", outcome = "2", alpha = .05, ...)
    power <- function(...) md_call("kappaSizePower", outcome = "2", alpha = .05, power = .8, ...)
    for (p in c("20%, 80%", "20, 80")) {
        expect_error(fixed(kappa0 = .6, props = p, raters = "2", n = 100), "fractions, not percentages")
        expect_error(power(kappa0 = .4, kappa1 = .6, props = p, raters = "2"), "fractions, not percentages")
    }
    expect_error(fixed(kappa0 = .6, props = "0,20 0,80", raters = "2", n = 100), "decimal comma")
    even <- c(.native_notice_text(fixed(kappa0 = .9, props = "0.5", raters = "2", n = 30)),
              .native_notice_text(power(kappa0 = .4, kappa1 = .8, props = "0.5", raters = "4")))
    expect_match(even, "Sparse categories")
    expect_false(any(grepl("enriching", even)))
    expect_match(.native_notice_text(fixed(kappa0 = .4, props = "0.05", raters = "6", n = 100)), "enriching")
})

md_agree <- function(d, ...) suppressWarnings(md_call("agreement", data = d, vars = names(d), ...))
md_note <- function(tab) paste(vapply(tab$notes, function(n) n$note, ""), collapse = " ")
md_cell <- function(tab, col, row = 1) tab$getCell(rowNo = row, col = col)$value
md_blank <- function(x) identical(x, "") || is.null(x) || (length(x) == 1 && is.na(x))

test_that("kappa has no interval when one rater used a single category", {
    L <- c("Neg", "Pos")
    d <- data.frame(A = factor(c(rep("Neg", 10), rep("Pos", 3)), L), B = factor(rep("Neg", 13), L))
    # vcd returns an ASE of about 1e-8 here; the interval was printed as 0.000 to 0.000.
    d$C <- d$A
    d$C[1] <- "Pos"
    tab <- md_agree(d, allPairsKappa = TRUE)$allPairsKappaTable
    k <- vapply(1:3, function(i) as.numeric(md_cell(tab, "kappa", i)), 0)
    lo <- lapply(1:3, function(i) md_cell(tab, "ci_lower", i))
    expect_identical(sum(abs(k) < 1e-9), 2L)
    for (i in which(abs(k) < 1e-9)) expect_true(md_blank(lo[[i]]))
    expect_true(is.finite(lo[[which(abs(k) >= 1e-9)]]))
})

test_that("the ICC(2,k) interval is the stepped-up ICC(2,1) interval", {
    # Shrout & Fleiss (1979), 6 targets by 4 judges.
    d <- data.frame(J1 = c(9, 6, 8, 7, 10, 6), J2 = c(2, 1, 4, 1, 5, 2),
                    J3 = c(5, 3, 6, 2, 6, 4), J4 = c(8, 2, 8, 6, 9, 7))
    one <- md_agree(d, icc = TRUE, iccType = "icc21")$iccGroup$iccTable
    avg <- md_agree(d, icc = TRUE, iccType = "icc2k")$iccGroup$iccTable
    sb <- function(x) 4 * x / (1 + 3 * x)
    expect_equal(md_cell(avg, "icc_value"), 0.6201, tolerance = 1e-3)
    expect_equal(md_cell(avg, "ci_lower"), sb(md_cell(one, "ci_lower")), tolerance = 1e-8)
    expect_equal(md_cell(avg, "ci_upper"), sb(md_cell(one, "ci_upper")), tolerance = 1e-8)
    expect_equal(c(md_cell(avg, "ci_lower"), md_cell(avg, "ci_upper")), c(0.0711, 0.9272), tolerance = 1e-3)
})

test_that("a strongly negative average ICC is reported, not clamped to -1", {
    set.seed(5)
    x <- rnorm(60, 50, 15)
    d <- data.frame(a = x + rnorm(60, 0, 5), b = 100 - x + rnorm(60, 0, 5))
    tab <- md_agree(d, icc = TRUE, iccType = "icc3k")$iccGroup$iccTable
    ms <- summary(stats::aov(y ~ s + r, data.frame(y = c(d$a, d$b), s = factor(rep(1:60, 2)),
                                                   r = factor(rep(1:2, each = 60)))))[[1]][["Mean Sq"]]
    expect_lt(1 - ms[3] / ms[1], -1)
    expect_equal(md_cell(tab, "icc_value"), 1 - ms[3] / ms[1], tolerance = 1e-8)
    expect_lt(md_cell(tab, "ci_lower"), md_cell(tab, "icc_value"))
    expect_match(md_note(tab), "scale is reversed")
    expect_no_match(md_note(tab), "clamped|999")
})

test_that("perfect agreement leaves bootstrap and boundary intervals blank", {
    g <- factor(rep(c("G1", "G2", "G3"), 10), ordered = TRUE)
    r <- md_agree(data.frame(A = g, B = g), kripp = TRUE, bootstrap = TRUE, robinsonA = TRUE,
                  perPathologist = TRUE, finn = TRUE, finnLevels = 3, nBoot = 200)
    for (tab in list(r$krippTableGroup$krippTable, r$lightKappaTableGroup$robinsonATable,
                     r$gradingGroup$boundaryTable)) {
        expect_identical(md_cell(tab, "ci_lower"), "")
        expect_identical(md_cell(tab, "ci_upper"), "")
        expect_match(md_note(tab), "left blank")
    }
    finn <- r$lightKappaTableGroup$finnTable
    expect_identical(md_cell(finn, "f_statistic"), "")
    expect_identical(md_cell(finn, "p"), "")
    expect_match(md_note(finn), "no residual variance")
})

test_that("ratings that all fall in one category give plain messages", {
    f <- factor(rep("Neg", 20), c("Neg", "Pos"))
    r <- md_agree(data.frame(A = f, B = f, C = f), lightKappa = TRUE, iota = TRUE)
    light <- r$items[["agreement_lightKappaTable"]]$content
    expect_match(light, "every rating is the same category")
    expect_no_match(light, "object 'dis'", fixed = TRUE)
    expect_no_match(md_note(r$maxwellREGroup$iotaTable), "Iota = NaN", fixed = TRUE)
    pabak <- md_agree(data.frame(A = f, B = f), pabak = TRUE)$gwetGroup$pabakTable
    expect_match(md_note(pabak), "only one of them occurs")
    expect_no_match(md_note(pabak), "would give")
})

test_that("a single rater pair is not described as consistent agreement among pairs", {
    d <- data.frame(a = 1:12, b = c(12:3, 1, 2))
    r <- md_agree(d, meanSpearman = TRUE, meanPearson = TRUE)
    for (tab in list(r$lightKappaTableGroup$meanSpearmanTable, r$iccGroup$meanPearsonTable)) {
        expect_match(md_note(tab), "one rater pair")
        expect_no_match(md_note(tab), "consistent agreement|among rater pairs")
    }
})

# jamovi parses cells and titles as HTML: "<LOD" opens a tag, so the label showed blank.
md_open_tags <- function(item, path = item$name) {
    raw <- item$title
    kids <- if (inherits(item, "Group") || inherits(item, "Array")) item$items else list()
    if (inherits(item, "Table")) for (col in item$columns)
        raw <- c(raw, col$title, col$superTitle, unlist(lapply(col$cells, function(cell) cell$value)))
    hit <- any(grepl("<[A-Za-z/!?]", raw))
    c(if (hit) path, unlist(lapply(kids, function(k) md_open_tags(k, paste0(path, "/", k$name)))))
}

test_that("labels containing '<' stay visible in agreement tables and titles", {
    set.seed(4)
    truth <- sample(1:3, 40, TRUE)
    rate <- function(keep) factor(c("<LOD", "Low", "High")[ifelse(runif(40) < keep, truth, sample(1:3, 40, TRUE))],
                                  c("<LOD", "Low", "High"), ordered = TRUE)
    d <- data.frame(rate(.8), rate(.7), rate(.75), rep(c("<A site", "B site"), 20), stringsAsFactors = TRUE)
    names(d) <- c("<A reader", "R2", "R3", "<Site")
    agree <- function(...) suppressWarnings(md_call("agreement", data = d, ...))
    three <- agree(vars = names(d)[1:3], sft = TRUE, allPairsKappa = TRUE, showLevelInfo = TRUE,
                   perPathologist = TRUE, specificAgreement = TRUE, pairwiseKappa = TRUE,
                   referenceRater = "<A reader")
    two <- agree(vars = names(d)[1:2], sft = TRUE, confusionMatrix = TRUE,
                 subgroupVariable = "<Site", agreementBySubgroup = TRUE)
    expect_null(md_open_tags(three))
    expect_null(md_open_tags(two))
    cont <- two$contingencyTableGroup$contingencyTable
    expect_identical(cont$getColumn("rater1")$title, "< A reader")
    expect_identical(cont$getColumn("c1")$title, "< LOD")
    expect_identical(cont$getCell(rowNo = 1, col = "rater1")$value, "< LOD")
})

test_that("test and marker names containing '<' stay visible in decisioncompare and psychopdaROC", {
    set.seed(6)
    y <- rep(c("dis", "ok"), each = 40)
    call <- function(p) ifelse(runif(80) < p, y, rev(y))
    d <- data.frame(y, ifelse(call(.85) == "dis", "pos", "neg"), ifelse(call(.7) == "dis", "pos", "neg"),
                    (y == "dis") + rnorm(80), stringsAsFactors = TRUE)
    names(d) <- c("y", "<A test", "B test", "<A marker")
    cmp <- md_call("decisioncompare", data = d, gold = "y", goldPositive = "dis", goldNegative = "ok",
                   test1 = "<A test", test1Positive = "pos", test1Negative = "neg",
                   test2 = "B test", test2Positive = "pos", test2Negative = "neg",
                   test3 = NULL, test3Positive = NULL, test3Negative = NULL, statComp = TRUE)
    expect_null(md_open_tags(cmp))
    expect_identical(cmp$comparisonTable$getCell(rowNo = 1, col = "test")$value, "< A test")
    roc <- md_call("psychopdaROC", data = d, dependentVars = "<A marker", classVar = "y",
                   positiveClass = "dis", negativeClass = "ok", subGroup = NULL, refVar = NULL,
                   sensSpecTable = TRUE, combinePlots = FALSE, showDotPlot = TRUE,
                   precisionRecallCurve = TRUE, run = TRUE)
    expect_null(md_open_tags(roc))
    expect_identical(roc$resultsTable$get(key = "<A marker")$title, "< A marker")
})

test_that("the label pass keeps cell footnotes and allowed text", {
    ns <- asNamespace(local_meddecide_pkg)
    tab <- jmvcore::Table$new(options = jmvcore::Options$new(), name = "t", columns = list(
        list(name = "a", title = "<LOD", type = "text"), list(name = "b", title = "p < 0.05", type = "text")))
    tab$addRow(rowKey = 1, values = list(a = "<LOD", b = "<1%"))
    tab$addFootnote(rowNo = 1, "a", "kept")
    get(".safeResultLabels", envir = ns, inherits = FALSE)(tab)
    expect_identical(tab$getCell(rowNo = 1, "a")$value, "< LOD")
    expect_identical(tab$getCell(rowNo = 1, "a")$footnotes, "kept")
    expect_identical(tab$getCell(rowNo = 1, "b")$value, "<1%")
    expect_identical(tab$getColumn("a")$title, "< LOD")
    expect_identical(tab$getColumn("b")$title, "p < 0.05")
})
