# Source tree: the local DESCRIPTION. R CMD check runs the installed tests, which have none.
.rel_pkg <- local({
    d <- testthat::test_path("..", "..", "DESCRIPTION")
    if (file.exists(d)) as.character(read.dcf(d, "Package")[1L]) else testthat::testing_package()
})
stopifnot(is.character(.rel_pkg), length(.rel_pkg) == 1L, nzchar(.rel_pkg))
.rel_get <- function(name) get(name, envir = asNamespace(.rel_pkg), inherits = FALSE)

# Regression cover for the plots group of the 2026-12-21 module audit
# (agepyramid, alluvial, vartree, venn). Each block fails on the build before the fix.

library(testthat)

`%||%` <- function(a, b) if (is.null(a)) b else a

.r3_notices <- function(results) {
    out <- character(0)
    for (i in results$items)
        if (inherits(i, "Notice")) out <- c(out, as.character(i$content))
    paste(out, collapse = "\n")
}
.r3_run <- function(name, data, ...) {
    a <- .rel_get(paste0(name, "Class"))$new(
        options = .rel_get(paste0(name, "Options"))$new(...), data = data)
    a$init()
    a$run()
    a
}
.r3_priv <- function(a) a$.__enclos_env__$private
.r3_svg_text <- function(x) {
    s <- as.character(x)
    paste(gsub("<[^>]*>", "", regmatches(s, gregexpr("<text[^>]*>[^<]*</text>", s))[[1]]),
          collapse = " | ")
}
.r3_vt <- function(...) {
    do.call(.rel_get("vartree"), c(list(...), list(
        percvarLevel = NULL, pruneLevel1 = NULL, pruneLevel2 = NULL,
        followLevel1 = NULL, followLevel2 = NULL)))
}
.r3_venn_nv <- list(var3 = NULL, var3true = NULL, var4 = NULL, var4true = NULL,
                    var5 = NULL, var5true = NULL, var6 = NULL, var6true = NULL,
                    var7 = NULL, var7true = NULL)
.r3_venn <- function(...) do.call(.rel_get("venn"), c(list(...), .r3_venn_nv))
.r3_yaml <- function(file) {
    skip_if_not_installed("yaml")
    f <- testthat::test_path("..", "..", "jamovi", file)
    skip_if_not(file.exists(f), "jamovi/ sources are not part of an installed package")
    yaml::read_yaml(f)
}

# ---- agepyramid ------------------------------------------------------------

test_that("agepyramid: a single-gender summary does not say both columns sum to 100%", {
    d <- data.frame(a = c(30, 41, 52, 63), s = factor(c("F", "F", "F", "F")))
    r <- .rel_get("agepyramid")(data = d, age = "a", gender = "s", female = "F", male = NULL,
                                showSummary = TRUE, showExplanations = TRUE)
    summ <- as.character(r$summary$content)
    expl <- as.character(r$explanations$content)
    expect_true(nzchar(summ))
    expect_false(grepl("each sum to 100%", summ, fixed = TRUE))
    expect_match(summ, "the Female column sums to 100%", fixed = TRUE)
    expect_false(grepl("both sides sum to 100%", expl, fixed = TRUE))
    # the absent side really is 0 in every row
    expect_true(all(r$pyramidTable$asDF$Male == 0))
})

test_that("agepyramid: a custom colour with surrounding spaces is drawn trimmed", {
    a <- .r3_run("agepyramid", data.frame(a = c(30, 41, 52, 63), s = factor(c("F", "M", "F", "M"))),
                 age = "a", gender = "s", female = "F", male = "M",
                 color_palette = "custom", female_color = " #FF0000", male_color = "blue ")
    cols <- .r3_priv(a)$.resolvePaletteColors("custom", list())
    expect_identical(unname(cols), c("#FF0000", "blue"))
})

test_that("agepyramid: ages above 120 in different bands are not said to share the top band", {
    d <- data.frame(a = c(30, 34, 41, 47, 52, 58, 130, 999),
                    s = factor(rep(c("F", "M"), 4)))
    r <- .rel_get("agepyramid")(data = d, age = "a", gender = "s", female = "F", male = "M",
                                age_groups = "custom", bin_width = 5)
    txt <- .r3_notices(r)
    expect_match(txt, "above 120 years: 2", fixed = TRUE)
    expect_false(grepl("counted in the highest age band", txt, fixed = TRUE))
    expect_match(txt, "counted in the age band that contains its value", fixed = TRUE)
    # control: one open-ended preset band still holds both
    r2 <- .rel_get("agepyramid")(data = d, age = "a", gender = "s", female = "F", male = "M",
                                 age_groups = "pediatric")
    expect_match(.r3_notices(r2), "counted in the highest age band", fixed = TRUE)
})

test_that("agepyramid: notices quote the Data Summary row label verbatim", {
    d <- data.frame(a = c(-3, 30, 41, 52, 63, 70), s = factor(c("F", "F", "M", "F", "M", "M")))
    r <- .rel_get("agepyramid")(data = d, age = "a", gender = "s", female = "F", male = "M")
    lbl <- "Excluded: unusable ages (non-numeric, negative or infinite)"
    expect_true(lbl %in% r$dataInfo$asDF$metric)
    expect_match(.r3_notices(r), paste0("lists it under '", lbl, "'"), fixed = TRUE)
})

test_that("agepyramid: whole counts reach the table as integers", {
    r <- .rel_get("agepyramid")(data = data.frame(a = c(30, 41, 52), s = factor(c("F", "F", "F"))),
                                age = "a", gender = "s", female = "F", male = NULL)
    tbl <- r$pyramidTable
    for (k in c("Female", "Male"))
        expect_type(tbl$getCell(rowNo = 1, col = k)$value, "integer")
})

test_that("agepyramid: a deliberate single-gender cohort gets an INFO, not a check-your-levels warning", {
    r <- .rel_get("agepyramid")(data = data.frame(a = c(30, 41, 52), s = factor(c("F", "F", "F"))),
                                age = "a", gender = "s", female = "F", male = NULL)
    txt <- .r3_notices(r)
    expect_match(txt, "as set up for a single-gender cohort", fixed = TRUE)
    expect_false(grepl("If the data do contain both groups", txt, fixed = TRUE))
})

# ---- alluvial --------------------------------------------------------------

test_that("alluvial: a Nominal integer weight column is used with its recorded values", {
    d <- data.frame(a = factor(c("x", "x", "y", "y")), b = factor(c("p", "q", "p", "q")))
    d$w <- structure(factor(c(3, 5, 2, 4)), values = c(2L, 3L, 4L, 5L))
    r <- .rel_get("alluvial")(data = d, vars = c("a", "b"), weight = "w",
                              engine = "ggalluvial", showFlowTable = TRUE)
    ft <- r$flowTable$asDF
    expect_equal(nrow(ft), 4L)
    # recorded values 3 + 5 + 2 + 4, never the level codes 2 + 4 + 1 + 3
    expect_equal(sum(ft$w), 14)
    expect_false(grepl("must be numeric", .r3_notices(r), fixed = TRUE))
})

test_that("alluvial: round weight totals are printed in fixed notation", {
    a <- .r3_run("alluvial", data.frame(a = factor(c("x", "y")), b = factor(c("p", "q"))),
                 vars = c("a", "b"))
    f <- .r3_priv(a)$.formatWeightValue
    expect_identical(f(c(100000, 2e6, 1.25, 0.0000123, 0)),
                     c("100000", "2000000", "1.2", "0.0000123", "0"))
})

test_that("alluvial: GG Alluvial does not claim it would bin numeric variables", {
    d <- data.frame(a = c(1, 2, 1, 2, 1), b = factor(c("p", "q", "p", "q", "q")))
    txt <- .r3_notices(.rel_get("alluvial")(data = d, vars = c("a", "b"), engine = "ggalluvial"))
    expect_match(txt, "drawn with their own recorded values as categories", fixed = TRUE)
    expect_false(grepl("cut it into equal-width bins", txt, fixed = TRUE))
    txt2 <- .r3_notices(.rel_get("alluvial")(data = d, vars = c("a", "b"), engine = "easyalluvial"))
    expect_match(txt2, "cut it into equal-width bins", fixed = TRUE)
})

test_that("alluvial: the count axis title is the translatable 'Count'", {
    a <- .r3_run("alluvial", data.frame(a = factor(c("x", "y", "x")), b = factor(c("p", "q", "q"))),
                 vars = c("a", "b"), engine = "ggalluvial")
    st <- a$results$plot$state
    p <- .r3_priv(a)$.createGgalluvialPlot(data = st$data, vars = st$vars, fill_var = st$fill_var,
                                          weight_var = st$weight_var, count_var = st$count_var)
    expect_identical(as.character(p$labels$y), "Count")
})

test_that("alluvial: ignored options are named by the labels the panel shows", {
    d <- data.frame(a = factor(c("x", "y", "x")), b = factor(c("p", "q", "q")), w = c(1, 2, 3))
    txt <- .r3_notices(.rel_get("alluvial")(data = d, vars = c("a", "b"), weight = "w",
                                            engine = "easyalluvial"))
    expect_match(txt, "Weight Variable (Optional)", fixed = TRUE)
})

test_that("alluvial: the condensation panel says paths, as the rest of the analysis does", {
    d <- data.frame(a = factor(c("x", "y", "x", "y")), b = factor(c("p", "q", "q", "p")),
                    c = factor(c("u", "u", "v", "v")))
    a <- .r3_run("alluvial", d, vars = c("a", "b", "c"), condensationvar = "a")
    keys <- levels(a$results$plot2$state$cond_data$key)
    expect_identical(keys, c("Number of distinct paths", "Distinct paths per 100 rows"))
})

test_that("alluvial: Plot orientation overriding Flow direction is said", {
    d <- data.frame(a = factor(c("x", "y", "x")), b = factor(c("p", "q", "q")))
    txt <- .r3_notices(.rel_get("alluvial")(data = d, vars = c("a", "b"), orient = "horr"))
    expect_match(txt, "drawn from top to bottom although 'Flow direction' shows Left to Right",
                 fixed = TRUE)
})

test_that("alluvial: Easy Alluvial keeps one row per path in the saved plot state", {
    set.seed(11)
    d <- data.frame(a = factor(sample(c("x", "y"), 200, TRUE)),
                    b = factor(sample(c("p", "q", "r"), 200, TRUE)))
    a <- .r3_run("alluvial", d, vars = c("a", "b"), engine = "easyalluvial")
    st <- a$results$plot$state
    n_paths <- nrow(unique(d))
    expect_equal(nrow(st$data), n_paths)
    expect_equal(sum(st$data[[st$count_var]]), 200L)
    # the expansion rebuilds exactly the original path counts
    expanded <- st$data[rep(seq_len(nrow(st$data)), st$data[[st$count_var]]), c("a", "b")]
    expect_equal(as.vector(table(expanded$a, expanded$b)), as.vector(table(d$a, d$b)))
})

# ---- vartree ---------------------------------------------------------------

test_that("vartree: a root title equal to a level keeps the overall summary on the root", {
    d <- data.frame(g = factor(c("A", "A", "B", "B")), x = c(1, 2, 10, 20))
    txt <- .r3_svg_text(.r3_vt(data = d, vars = "g", summaryvar = "x",
                               summarylocation = "allnodes", mytitle = "A")$text1$content)
    # overall mean 8.25 on the root, group A's 1.5 on node A
    expect_match(txt, "mean=8.2", fixed = TRUE)
    expect_match(txt, "A, 2 | x | mean=1.5", fixed = TRUE)
})

test_that("vartree: a node whose children are all pruned carries the leaf summary", {
    d <- data.frame(a = factor(rep(c("A", "B"), c(8, 20))),
                    b = factor(c(rep(c("x", "y"), each = 4), rep(c("x", "y"), each = 10))),
                    v = 1:28)
    txt <- .r3_svg_text(.r3_vt(data = d, vars = c("a", "b"), summaryvar = "v",
                               summarylocation = "leafonly", useprunesmaller = TRUE,
                               prunesmaller = 5)$text1$content)
    expect_match(txt, "A, 8 | v | mean=4.5", fixed = TRUE)
})

test_that("vartree: with counts off the root title and N are separated", {
    txt <- .r3_svg_text(.r3_vt(data = data.frame(a = factor(c("x", "y", "y"))), vars = "a",
                               showcount = FALSE, pct = FALSE, sline = TRUE,
                               mytitle = "Cohort")$text1$content)
    expect_match(txt, "Cohort, 3", fixed = TRUE)
    expect_false(grepl("Cohort3", txt, fixed = TRUE))
})

test_that("vartree: the legend shows no percentages while Percentages is off", {
    txt <- .r3_svg_text(.r3_vt(data = data.frame(a = factor(c("x", "y", "y"))), vars = "a",
                               legend = TRUE, pct = FALSE, pctdigits = 2)$text1$content)
    expect_false(grepl("%", txt, fixed = TRUE))
})

test_that("vartree: hidden-node counts are called branches", {
    d <- data.frame(a = factor(c(rep("A", 20), rep("B", 3))),
                    b = factor(c(rep(c("x", "y"), 10), "x", "y", "x")))
    r <- .r3_vt(data = d, vars = c("a", "b"), useprunesmaller = TRUE, prunesmaller = 5,
                showInterpretation = TRUE)
    expect_match(.r3_notices(r), "Branches not shown: 1; cases they hold: 3", fixed = TRUE)
    expect_match(as.character(r$reportSentence$content), "1 branch holding fewer than 5 cases",
                 fixed = TRUE)
})

test_that("vartree: glossary and interpretation state the valid-percentage denominator", {
    d <- data.frame(a = factor(c("x", "y", NA, "x", "y", "y")))
    r <- .r3_vt(data = d, vars = "a", pct = TRUE, vp = TRUE, showInterpretation = TRUE)
    html <- as.character(r$interpretation$content)
    expect_match(html, "leaving out cases with a missing value on the splitting variable",
                 fixed = TRUE)
    expect_match(html, "left out of that count and appear in a missing-value node", fixed = TRUE)
})

test_that("vartree: option-gated items stay hidden while no variable is selected", {
    r <- .r3_vt(data = data.frame(a = factor("x")), vars = NULL, showInterpretation = TRUE,
                pattern = TRUE, ptable = TRUE)
    for (n in c("text2", "reportSentence", "interpretation"))
        expect_false(r[[n]]$visible, info = n)
})

test_that("vartree: the synthetic pattern layer has a translated heading", {
    d <- data.frame(a = factor(c("x", "y")), b = factor(c("p", "q")))
    txt <- .r3_svg_text(.r3_vt(data = d, vars = c("a", "b"), pattern = TRUE,
                               varnames = TRUE)$text1$content)
    expect_match(txt, "^Pattern \\|")
})

test_that("vartree: a tree above vtree's node limit gets a message the user can act on", {
    set.seed(1)
    d <- data.frame(a = factor(sample(letters[1:11], 3000, TRUE)),
                    b = factor(sample(letters[1:11], 3000, TRUE)),
                    c = factor(sample(letters[1:11], 3000, TRUE)))
    err <- tryCatch({ .r3_vt(data = d, vars = c("a", "b", "c")); "" },
                    error = function(e) conditionMessage(e))
    expect_match(err, "more than 1000 nodes", fixed = TRUE)
    expect_false(grepl("maxNodes", err, fixed = TRUE))
})

# ---- venn ------------------------------------------------------------------

test_that("venn: the annotated UpSet matrix is not titled Intersection Size", {
    set.seed(2)
    d <- data.frame(A = factor(sample(c("y", "n"), 60, TRUE)), B = factor(sample(c("y", "n"), 60, TRUE)))
    a <- .r3_run("venn", d, var1 = "A", var1true = "y", var2 = "B", var2true = "y",
                 show_complexUpset = TRUE, var3 = NULL, var3true = NULL, var4 = NULL,
                 var4true = NULL, var5 = NULL, var5true = NULL, var6 = NULL, var6true = NULL,
                 var7 = NULL, var7true = NULL)
    st <- a$results$plotComplexUpset$state
    pr <- .r3_priv(a)
    p <- suppressWarnings(pr$.plotComplexUpsetHelper(pr$.membershipRows(st), labels = st$labels,
                                                     pattern_counts = st$counts))
    grob_text <- function(g) {
        out <- if (is.character(g$label)) g$label else character(0)
        for (k in c(if (!is.null(g$children)) as.list(g$children), g$grobs))
            out <- c(out, grob_text(k))
        out
    }
    grDevices::pdf(NULL)
    suppressWarnings(print(p))
    g <- grid::grid.grab()
    grDevices::dev.off()
    tx <- grob_text(g)
    expect_true("Intersection size" %in% tx)
    expect_false("Intersection Size" %in% tx)
})

test_that("venn: the classic UpSet plot says it leaves out all-negative cases", {
    d <- data.frame(A = factor(c("y", "n", "n", "y", "n")), B = factor(c("n", "n", "y", "y", "n")))
    txt <- .r3_notices(.r3_venn(data = d, var1 = "A", var1true = "y", var2 = "B", var2true = "y",
                                show_upsetR = TRUE))
    expect_match(txt, "2 of the 5 analyzed cases are negative for every selected variable",
                 fixed = TRUE)
    expect_match(txt, "its bars add up to 3 cases", fixed = TRUE)
})

test_that("venn: the minimum-size notice mentions bar percentages only when they are drawn", {
    d <- data.frame(A = factor(c(rep("y", 10), rep("n", 10), "y")),
                    B = factor(c(rep("y", 10), rep("n", 10), "n")))
    args <- list(data = d, var1 = "A", var1true = "y", var2 = "B", var2true = "y",
                 show_complexUpset = TRUE, minSize = 2)
    off <- .r3_notices(do.call(.r3_venn, c(args, showAnnotations = FALSE)))
    on <- .r3_notices(do.call(.r3_venn, c(args, showAnnotations = TRUE)))
    expect_match(off, "is not drawn in the annotated UpSet plot below", fixed = TRUE)
    expect_false(grepl("do not add up to 100%", off, fixed = TRUE))
    expect_match(on, "do not add up to 100%", fixed = TRUE)
})

test_that("venn: a variable name starting with < is not read as a tag in table cells", {
    d <- setNames(data.frame(factor(c("y", "n", "y", "n", "y", "n")),
                             factor(c("y", "y", "n", "n", "y", "n"))), c("<LOD a", "b"))
    r <- .r3_venn(data = d, var1 = "<LOD a", var1true = "y", var2 = "b", var2true = "y")
    expect_true("< LOD a" %in% r$summary$asDF$variable)
})

test_that("venn: the membership table renders at most 100 case rows", {
    set.seed(3)
    d <- data.frame(A = factor(sample(c("y", "n"), 150, TRUE)), B = factor(sample(c("y", "n"), 150, TRUE)))
    r <- .r3_venn(data = d, var1 = "A", var1true = "y", var2 = "B", var2true = "y",
                  showMembershipTable = TRUE)
    expect_equal(r$membershipTable$rowCount, 100L)
    expect_match(r$membershipTable$notes$truncated$note, "first 100 of 150 cases", fixed = TRUE)
})

test_that("venn: a jamovi restart escapes the membership table writer", {
    d <- data.frame(A = factor(c("y", "n")), B = factor(c("n", "y")))
    a <- .rel_get("vennClass")$new(
        options = do.call(.rel_get("vennOptions")$new,
                          c(list(var1 = "A", var1true = "y", var2 = "B", var2true = "y"), .r3_venn_nv)),
        data = d)
    p <- .r3_priv(a)
    calls <- 0L
    p$.checkpointCB <- function(results) { calls <<- calls + 1L; "restart" }
    fake_table <- list(addRow = function(...) invisible(NULL))
    rows <- data.frame(x = seq_len(100))
    err <- tryCatch(p$.populateTableSafely(fake_table, rows, list(x = "x")),
                    error = function(e) e)
    expect_s3_class(err, "error")
    expect_identical(err$code, "restart")
    expect_identical(calls, 1L)
})

test_that("venn: notices name the plots by their checkbox titles", {
    d <- data.frame(A = factor(c("y", "n", "y", "n")), B = factor(c("y", "y", "n", "n")))
    txt <- .r3_notices(.r3_venn(data = d, var1 = "A", var1true = "y", var2 = "B", var2true = "y",
                                show_ggvenn = FALSE))
    expect_match(txt, "Defaulting to the Classic Venn Diagram", fixed = TRUE)
    expect_false(grepl("ggvenn", txt, fixed = TRUE))
})

# needs compiled yaml: reads the jamovi/ sources; the sibling is regenerated from them.
test_that("venn: yaml labels, bindings and references match what the analysis does", {
    a <- .r3_yaml("venn.a.yaml")
    titles <- vapply(a$options, function(o) as.character(o$title %||% ""), character(1))
    names(titles) <- vapply(a$options, function(o) o$name, character(1))
    expect_identical(unname(titles[c("edgeAlpha", "fillAlpha")]), c("Edge opacity", "Fill opacity"))
    expect_identical(unname(titles["membershipGroups"]), "Membership groups")

    r <- .r3_yaml("venn.r.yaml")
    expect_identical(unlist(r$refs), "ClinicoPathJamoviModule")

    u <- .r3_yaml("venn.u.yaml")
    ctrls <- list()
    walk <- function(x) {
        if (is.list(x)) {
            if (!is.null(x$name) && !is.null(x$type)) ctrls[[x$name]] <<- x
            for (k in x) walk(k)
        }
    }
    walk(u$children)
    styling <- c("shapeType", "regionLabels", "labelGeometry", "labelPrecisionDigits",
                 "setNameSize", "labelSize", "edgeSize", "edgeColor", "edgeLineType",
                 "edgeAlpha", "fillAlpha", "showSetLabels", "setLabelColor",
                 "fillColorMapping", "colorPalette")
    for (nm in styling)
        expect_match(ctrls[[nm]]$enable %||% "", "show_ggVennDiagram", fixed = TRUE, info = nm)
    for (nm in c("aboutAnalysis", "clinicalSummary", "reportSentences", "assumptions"))
        expect_identical(ctrls[[nm]]$enable, "(!explanatory)", info = nm)
})
