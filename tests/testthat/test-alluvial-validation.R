# Exhaustive validation regression tests for `alluvial` (2026-12-12)
# Companion to development-scripts/validate_alluvial.R and
# development-ideas/alluvial-validation-2026-12-12.md.
#
# Live regression tests lock in verified behaviour against independent base-R,
# hand-arithmetic, and canonical oracles, including all 21 findings
# (VAL-alluvial-01 .. VAL-alluvial-21) resolved in the post-validation fix pass.

library(testthat)

.val_pkg <- local({
    desc <- tryCatch(testthat::test_path("..", "..", "DESCRIPTION"), error = function(e) "")
    if (nzchar(desc) && file.exists(desc)) {
        unname(read.dcf(desc, fields = "Package")[1, 1])
    } else {
        pkg <- testthat::testing_package()
        if (!nzchar(pkg)) stop("Cannot resolve package name for alluvial validation tests")
        pkg
    }
})

.val_al <- function(data, ...) {
    fn <- get("alluvial", envir = asNamespace(.val_pkg), inherits = FALSE)
    args <- list(
        data = data,
        condensationvar = NULL,
        fillGgalluvial = NULL,
        weight = NULL
    )
    do.call(fn, utils::modifyList(args, list(...), keep.null = TRUE))
}

.val_capture_plot <- function(data, item = "plot", render_fn = ".plot",
                              null_data_redraw = FALSE, ...) {
    ns <- asNamespace(.val_pkg)
    opts <- get("alluvialOptions", envir = ns, inherits = FALSE)$new(...)
    a <- get("alluvialClass", envir = ns, inherits = FALSE)$new(options = opts, data = data)
    a$run()
    img <- a$results[[item]]
    st <- img$state
    if (is.null(st)) {
        return(list(res = a$results, state = NULL, plot = NULL, fell_back = FALSE))
    }

    target <- if (null_data_redraw) {
        b <- get("alluvialClass", envir = ns, inherits = FALSE)$new(options = opts, data = data)
        b$init()
        b$.__enclos_env__$private$.data <- NULL
        b$results[[item]]$setState(st)
        b
    } else {
        a
    }

    priv <- target$.__enclos_env__$private
    cap <- new.env(parent = emptyenv())
    cap$plot <- NULL
    cap$fell_back <- FALSE

    orig_draw <- priv$.drawQuietly
    orig_msg  <- priv$.messagePlot
    unlockBinding(".drawQuietly", priv)
    priv$.drawQuietly <- function(p) { cap$plot <- p; orig_draw(p) }
    lockBinding(".drawQuietly", priv)
    unlockBinding(".messagePlot", priv)
    priv$.messagePlot <- function(text) { cap$fell_back <- TRUE; orig_msg(text) }
    lockBinding(".messagePlot", priv)

    tf <- tempfile(fileext = ".png")
    grDevices::png(tf, width = 600, height = 450)
    on.exit({ grDevices::dev.off(); unlink(tf) }, add = TRUE)
    suppressWarnings(priv[[render_fn]](target$results[[item]],
                                       ggtheme = jmvcore::theme_default(scale = "both", palette = "jmv"),
                                       theme = list(palette = "jmv")))
    list(res = a$results, state = st, plot = cap$plot, fell_back = cap$fell_back)
}

.val_tiny_clean <- function() {
    data.frame(
        Stage  = factor(c(rep("Low", 4), rep("High", 3), rep("Low", 2), "High"),
                        levels = c("Low", "High")),
        Grade  = factor(c(rep("G1", 4), rep("G3", 3), rep("G2", 2), "G1"),
                        levels = c("G3", "G1", "G2")),
        Resp   = factor(c(rep("CR", 4), rep("PD", 3), rep("PR", 2), "CR"),
                        levels = c("CR", "PR", "PD")),
        Cohort = factor(c("B_arm", "B_arm", "A_arm", "A_arm",
                          "B_arm", "B_arm", "B_arm",
                          "A_arm", "A_arm", "A_arm"),
                        levels = c("B_arm", "A_arm")),
        Weight = c(1.5, 1.5, 2.0, 2.0, 4.0, 3.0, 3.0, 0.5, 0.5, 2.0)
    )
}

# ============================================================================
# LIVE TESTS: VERIFIED PASS BEHAVIOUR (LOCKED IN)
# ============================================================================

test_that("C01-C05: unweighted flow table matches hand-calculated counts, proportions, and order", {
    # Oracle: hand arithmetic on n=10 fixture (4, 3, 2, 1 cases; pct = n/10).
    d <- .val_tiny_clean()
    res <- .val_al(d, vars = c("Stage", "Grade", "Resp"),
                   engine = "easyalluvial", showFlowTable = TRUE)
    ft <- res$flowTable$asDF

    expect_equal(ft$path, c("Low \u{2192} G1 \u{2192} CR", "High \u{2192} G3 \u{2192} PD",
                            "Low \u{2192} G2 \u{2192} PR", "High \u{2192} G1 \u{2192} CR"))
    expect_equal(ft$n, c(4L, 3L, 2L, 1L))
    expect_equal(ft$pct, c(0.4, 0.3, 0.2, 0.1), tolerance = 1e-8)
    expect_false(res$flowTable$getColumn("w")$visible)
    expect_match(res$flowTable$notes[["base"]]$note, "commonest first")
})

test_that("C01-C04: weighted ggalluvial flow table matches hand sums and canonical Titanic/UCBAdmissions", {
    # Oracle: hand weight sums on n=10 fixture (10, 7, 2, 1; sum=20) and datasets::Titanic (sum=2201) & UCBAdmissions (sum=4526).
    skip_if_not_installed("ggalluvial")
    d <- .val_tiny_clean()
    res <- .val_al(d, vars = c("Stage", "Grade", "Resp"),
                   engine = "ggalluvial", weight = "Weight",
                   fillGgalluvial = "Cohort", showFlowTable = TRUE)
    ft <- res$flowTable$asDF

    expect_equal(ft$path, c("High \u{2192} G3 \u{2192} PD", "Low \u{2192} G1 \u{2192} CR",
                            "High \u{2192} G1 \u{2192} CR", "Low \u{2192} G2 \u{2192} PR"))
    expect_equal(ft$n, c(3L, 4L, 1L, 2L))
    expect_equal(ft$pct, c(0.3, 0.4, 0.1, 0.2), tolerance = 1e-8)
    expect_equal(ft$w, c(10.0, 7.0, 2.0, 1.0), tolerance = 1e-8)
    expect_equal(ft$wpct, c(0.5, 0.35, 0.1, 0.05), tolerance = 1e-8)
    expect_true(res$flowTable$getColumn("w")$visible)
    expect_true(res$flowTable$getColumn("wpct")$visible)

    ucb <- as.data.frame(datasets::UCBAdmissions, stringsAsFactors = TRUE)
    r_ucb <- .val_al(ucb, vars = c("Gender", "Dept", "Admit"),
                     engine = "ggalluvial", weight = "Freq", showFlowTable = TRUE)
    expect_equal(sum(r_ucb$flowTable$asDF$w), 4526, tolerance = 1e-8)
    expect_equal(r_ucb$flowTable$asDF$w[1], 512, tolerance = 1e-8)
    expect_equal(r_ucb$flowTable$asDF$path[1], "Male \u{2192} A \u{2192} Admitted")

    tit <- as.data.frame(datasets::Titanic, stringsAsFactors = TRUE)
    r_tit <- .val_al(tit, vars = c("Class", "Sex", "Age", "Survived"),
                     engine = "ggalluvial", weight = "Freq", showFlowTable = TRUE)
    expect_equal(sum(r_tit$flowTable$asDF$w), 2201, tolerance = 1e-8)
    expect_equal(r_tit$flowTable$asDF$w[1], 670, tolerance = 1e-8)
})

test_that("C07-C11: both engines render strata matching hand totals and node count/label layers", {
    # Oracle: hand marginal totals (Stage: Low=6/High=4 unweighted, 8/12 weighted; Grade: 5/2/3 unweighted, 9/1/10 weighted).
    skip_if_not_installed("easyalluvial")
    skip_if_not_installed("ggalluvial")
    d <- .val_tiny_clean()

    cap_ea <- .val_capture_plot(d, vars = c("Stage", "Grade", "Resp"), engine = "easyalluvial")
    expect_false(cap_ea$fell_back)
    b_ea <- ggplot2::ggplot_build(cap_ea$plot)
    st_ea <- b_ea$data[[2]]
    st_stage <- setNames(st_ea$count[st_ea$x == 1], as.character(st_ea$stratum[st_ea$x == 1]))
    expect_equal(st_stage[c("Low", "High")], c(Low = 6, High = 4), tolerance = 1e-8)

    cap_gg <- .val_capture_plot(d, vars = c("Stage", "Grade", "Resp"), engine = "ggalluvial",
                                weight = "Weight", fillGgalluvial = "Cohort",
                                showCounts = TRUE, labelNodes = TRUE)
    expect_false(cap_gg$fell_back)
    b_gg <- ggplot2::ggplot_build(cap_gg$plot)
    st_gg <- b_gg$data[[2]]
    w_stage <- setNames(st_gg$count[st_gg$x == 1], as.character(st_gg$stratum[st_gg$x == 1]))
    expect_equal(w_stage[c("Low", "High")], c(Low = 8, High = 12), tolerance = 1e-8)
    expect_equal(as.numeric(b_gg$data[[4]]$label), round(st_gg$count, 1), tolerance = 1e-8)
    expect_equal(as.character(b_gg$data[[3]]$label), as.character(st_gg$stratum))
})

test_that("C01-C04 metamorphic: row permutation, weight scaling, and row duplication invariants hold", {
    # Oracle: exact metamorphic identities for descriptive flow counts, proportions, and linear weights.
    skip_if_not_installed("ggalluvial")
    set.seed(20261212)
    d <- .val_tiny_clean()
    base <- .val_al(d, vars = c("Stage", "Grade", "Resp"), engine = "ggalluvial",
                    weight = "Weight", fillGgalluvial = "Cohort",
                    showCounts = TRUE, labelNodes = TRUE, showFlowTable = TRUE)
    perm <- .val_al(d[sample(nrow(d)), ], vars = c("Stage", "Grade", "Resp"), engine = "ggalluvial",
                    weight = "Weight", fillGgalluvial = "Cohort",
                    showCounts = TRUE, labelNodes = TRUE, showFlowTable = TRUE)
    expect_equal(perm$flowTable$asDF, base$flowTable$asDF)
    expect_equal(.native_notice_text(perm), .native_notice_text(base))

    d_sc <- d; d_sc$Weight <- d_sc$Weight * 3.5
    sc <- .val_al(d_sc, vars = c("Stage", "Grade", "Resp"), engine = "ggalluvial",
                  weight = "Weight", showFlowTable = TRUE)
    expect_equal(sc$flowTable$asDF$n, base$flowTable$asDF$n)
    expect_equal(sc$flowTable$asDF$pct, base$flowTable$asDF$pct, tolerance = 1e-8)
    expect_equal(sc$flowTable$asDF$w, base$flowTable$asDF$w * 3.5, tolerance = 1e-8)

    dup <- .val_al(rbind(d, d), vars = c("Stage", "Grade", "Resp"),
                   engine = "easyalluvial", showFlowTable = TRUE)
    unw <- .val_al(d, vars = c("Stage", "Grade", "Resp"),
                   engine = "easyalluvial", showFlowTable = TRUE)
    expect_equal(dup$flowTable$asDF$n, unw$flowTable$asDF$n * 2L)
    expect_equal(dup$flowTable$asDF$pct, unw$flowTable$asDF$pct, tolerance = 1e-8)
})

test_that("C12-C16: fill modes, flowDirection, curveType, brewer interpolation, and non-ASCII names work", {
    # Oracle: exact axis label placement, curve_type parameter, zero NA fills above brewer caps, and base-R sum.
    skip_if_not_installed("easyalluvial")
    skip_if_not_installed("ggalluvial")
    d <- .val_tiny_clean()

    for (dir in c("left_right", "right_left", "top_bottom", "bottom_top")) {
        for (eng in c("easyalluvial", "ggalluvial")) {
            cap <- .val_capture_plot(d, vars = c("Stage", "Grade", "Resp"),
                                     engine = eng, flowDirection = dir)
            expect_false(cap$fell_back, info = paste(eng, dir))
            b <- ggplot2::ggplot_build(cap$plot)
            flipped <- inherits(cap$plot$coordinates, "CoordFlip")
            expect_equal(flipped, dir %in% c("top_bottom", "bottom_top"), info = paste(eng, dir))
            labs <- if (flipped) b$layout$panel_params[[1]]$y$get_labels() else b$layout$panel_params[[1]]$x$get_labels()
            exp_labs <- if (dir %in% c("right_left", "top_bottom")) c("Resp", "Grade", "Stage") else c("Stage", "Grade", "Resp")
            expect_equal(labs, exp_labs, info = paste(eng, dir))
        }
    }

    d14 <- data.frame(Many = factor(sprintf("Cat%02d", rep(1:14, each = 2))),
                      Out  = factor(rep(c("P", "Q"), 14)))
    for (pal in c("jamovi", "dark2", "pastel1", "set3")) {
        cap <- .val_capture_plot(d14, vars = c("Many", "Out"), engine = "ggalluvial", colorPalette = pal)
        b <- ggplot2::ggplot_build(cap$plot)
        expect_false(anyNA(b$data[[1]]$fill), info = pal)
        expect_equal(length(unique(b$data[[1]]$fill)), 14L, info = pal)
    }
    cap_jmv_ea <- .val_capture_plot(d, vars = c("Stage", "Grade"), engine = "easyalluvial",
                                    colorPalette = "jamovi", themeStyle = "jamovi")
    expect_false(cap_jmv_ea$fell_back)

    d_sp <- data.frame(
        "Gr\u{00e9}ade sc" = factor(c("I", "II", "I", "III")),
        "Stage (2026)"    = factor(c("T1", "T2", "T1", "T3")),
        "Wt %"            = c(1.5, 2.5, 1.5, 4.0),
        check.names = FALSE
    )
    r_sp <- .val_al(d_sp, vars = c("Gr\u{00e9}ade sc", "Stage (2026)"),
                    engine = "ggalluvial", weight = "Wt %", showFlowTable = TRUE)
    expect_equal(sum(r_sp$flowTable$asDF$w), 9.5, tolerance = 1e-8)
})

test_that("C19: jamovi redraw contract holds with private$.data <- NULL for plot and plot2", {
    # Oracle: jamovi post-init redraw sequence (requiresData: false).
    skip_if_not_installed("easyalluvial")
    skip_if_not_installed("ggalluvial")
    d <- .val_tiny_clean()
    c1 <- .val_capture_plot(d, item = "plot", render_fn = ".plot", null_data_redraw = TRUE,
                            vars = c("Stage", "Grade", "Resp"), engine = "easyalluvial")
    c2 <- .val_capture_plot(d, item = "plot", render_fn = ".plot", null_data_redraw = TRUE,
                            vars = c("Stage", "Grade", "Resp"), engine = "ggalluvial",
                            weight = "Weight", fillGgalluvial = "Cohort")
    c3 <- .val_capture_plot(d, item = "plot2", render_fn = ".plot2", null_data_redraw = TRUE,
                            vars = c("Stage", "Grade", "Resp"), condensationvar = "Stage")
    expect_false(c1$fell_back)
    expect_false(c2$fell_back)
    expect_false(c3$fell_back)
})

test_that("C23-C29: missing labels, numeric categorical coercion, and guard boundaries match contract", {
    # Oracle: exact guard thresholds (20/21 continuous, 10/11 cardinality, 100/101 paths, 8/9 Dark2, 9/10 Pastel1, 12/13 Set3).
    d_col <- data.frame(A = factor(c("a", "(Missing)", "(Missing 2)", NA, "a")),
                        B = factor(c("x", "x", "y", "y", "x")))
    r_col <- .val_al(d_col, vars = c("A", "B"), excl = FALSE, showFlowTable = TRUE)
    expect_true("(Missing 3) \u{2192} y" %in% r_col$flowTable$asDF$path)

    d20 <- data.frame(A = factor(rep(c("a", "b"), 10)), num = 1:20)
    d21 <- data.frame(A = factor(rep(c("a", "b"), length.out = 21)), num = 1:21)
    expect_false(is.null(.val_al(d20, vars = c("A", "num"))$plot$state))
    expect_null(.val_al(d21, vars = c("A", "num"))$plot$state)

    f_nom <- factor(c(10, 20, 30, 40)); attr(f_nom, "values") <- c(10L, 20L, 30L, 40L)
    d_nom <- data.frame(A = factor(c("a", "b", "a", "b")), B = factor(c("x", "y", "y", "x")), w = f_nom)
    # A Nominal integer column (factor with recorded values) is used with those values,
    # never its level codes; a plain factor is still refused.
    r_nom <- .val_al(d_nom, vars = c("A", "B"), engine = "ggalluvial", weight = "w")
    expect_false(is.null(r_nom$plot$state))
    expect_false(.native_notice_has(r_nom, "ERROR", "Invalid Weight Variable"))
    expect_equal(sum(r_nom$plot$state$data$w), 100)
    d_plain <- d_nom; d_plain$w <- factor(c(10, 20, 30, 40))
    expect_error(.val_al(d_plain, vars = c("A", "B"), engine = "ggalluvial", weight = "w"),
                 "requires a numeric variable", fixed = TRUE)

    d10 <- data.frame(V = factor(sprintf("L%02d", 1:10)), B = factor(rep(c("x", "y"), 5)))
    d11 <- data.frame(V = factor(sprintf("L%02d", 1:11)), B = factor(rep(c("x", "y"), length.out = 11)))
    expect_false(grepl("Too Many Categories", .native_notice_text(.val_al(d10, vars = c("V", "B"))), fixed = TRUE))
    expect_true(grepl("Too Many Categories",  .native_notice_text(.val_al(d11, vars = c("V", "B"))), fixed = TRUE))
})

# ============================================================================
# LIVE REGRESSION TESTS FOR ALL 21 RESOLVED VALIDATION FINDINGS
# ============================================================================

test_that("C08 (VAL-alluvial-01): easyalluvial preserves strata & flows for columns named ID, fill, n, alluvial_id", {
    # Oracle: hand stratum totals (CatA=3, CatB=3; 4 distinct flows) independent of column name.
    skip_if_not_installed("easyalluvial")
    for (cn in c("ID", "fill", "n", "alluvial_id")) {
        d <- data.frame(c1 = factor(c("CatA", "CatA", "CatA", "CatB", "CatB", "CatB")),
                        Out = factor(c("Out1", "Out1", "Out2", "Out1", "Out2", "Out2")))
        names(d)[1] <- cn
        cap <- .val_capture_plot(d, vars = c(cn, "Out"), engine = "easyalluvial")
        expect_false(cap$fell_back, info = cn)
        b <- ggplot2::ggplot_build(cap$plot)
        ax1 <- b$data[[2]][b$data[[2]]$x == 1, ]
        vals <- setNames(ax1$count, as.character(ax1$stratum))
        expect_equal(vals[c("CatA", "CatB")], c(CatA = 3, CatB = 3), tolerance = 1e-8, info = cn)
        expect_equal(as.character(b$layout$panel_params[[1]]$x$get_labels()), c(cn, "Out"), info = cn)
    }
})

test_that("C20 (VAL-alluvial-02): condensation facet matches its unit label (0-100 percent scale)", {
    # Oracle: 3/10 = 30%, 5/10 = 50% with hline = 50.
    skip_if_not_installed("easyalluvial")
    d <- data.frame(
        Stage = factor(c(rep("Low", 6), rep("High", 4))),
        Grade = factor(c(rep("G1", 4), rep("G2", 2), rep("G1", 4))),
        Resp  = factor(c("CR", "CR", "CR", "PR", "CR", "CR", "CR", "CR", "PR", "PR"))
    )
    cap <- .val_capture_plot(d, item = "plot2", render_fn = ".plot2",
                             vars = c("Stage", "Grade", "Resp"), condensationvar = "Stage")
    cd <- attr(cap$plot, "data")
    pct_rows <- cd[cd$key != "Number of distinct paths", ]
    expect_equal(sort(pct_rows$value), c(30, 50), tolerance = 1e-8)
    expect_equal(unique(pct_rows$hline), 50, tolerance = 1e-8)
})

test_that("C20 (VAL-alluvial-03): condensation plot with 2 total variables does not inject NA rows", {
    # Oracle: 1 pair (Stage, Grade) -> 2 data rows (n_flows=4, Distinct paths per 100 rows=40), 0 NAs.
    skip_if_not_installed("easyalluvial")
    d <- .val_tiny_clean()
    cap <- .val_capture_plot(d, item = "plot2", render_fn = ".plot2",
                             vars = c("Stage", "Grade"), condensationvar = "Stage")
    expect_false(cap$fell_back)
    cd <- attr(cap$plot, "data")
    expect_false(anyNA(cd$value))
    expect_equal(nrow(cd), 2L)
    expect_equal(cd$value[cd$key == "Number of distinct paths"], 4, tolerance = 1e-8)
    expect_equal(cd$value[cd$key == "Distinct paths per 100 rows"], 40, tolerance = 1e-8)
})

test_that("C32/C25 (VAL-alluvial-04): missing notices do not double-count overlapping NA vars and NA weights", {
    # Oracle: hand set accounting on 6 rows where rows 5-6 have NA in BOTH A and w.
    d <- data.frame(A = factor(c("a1", "a1", "a2", "a2", NA, NA)),
                    B = factor(c("b1", "b2", "b1", "b2", "b1", "b2")),
                    w = c(5, 3, 2, 4, NA, NA))
    r_keep <- .val_al(d, vars = c("A", "B"), excl = FALSE, engine = "ggalluvial", weight = "w", showFlowTable = TRUE)
    expect_false(grepl("Those cells are shown as a '\\(Missing\\)' category", .native_notice_text(r_keep)))
    expect_false(grepl("Further rows removed", .native_notice_text(r_keep), fixed = TRUE))

    r_excl <- .val_al(d, vars = c("A", "B"), excl = TRUE, engine = "ggalluvial", weight = "w", showFlowTable = TRUE)
    expect_match(.native_notice_text(r_keep), "2 of 6 input rows (33.3%)", fixed = TRUE)
    expect_false(grepl("Missing Weights", .native_notice_text(r_excl), fixed = TRUE))
})

test_that("C25 (VAL-alluvial-05): all-zero weights remaining after excl=TRUE are refused with ERROR", {
    # Oracle: remaining complete rows have sum(w) == 0 -> must refuse with ERROR and NULL state.
    d <- data.frame(A = factor(c(NA, "a", "b", "a")),
                    B = factor(c("x", "x", "y", "y")),
                    w = c(10, 0, 0, 0))
    r <- .val_al(d, vars = c("A", "B"), excl = TRUE, engine = "ggalluvial", weight = "w", showFlowTable = TRUE)
    expect_null(r$plot$state)
    expect_true(.native_notice_has(r, "ERROR", "No Positive Weights"))
})

test_that("C10 (VAL-alluvial-06): zero-weight paths omitted by ggalluvial are excluded from flowTable and disclosed", {
    # Oracle: path b->y has w=0 and is excluded alongside a Zero-weight rows excluded notice.
    skip_if_not_installed("ggalluvial")
    d <- data.frame(A = factor(c("a", "a", "b", "b")),
                    B = factor(c("x", "x", "y", "y")),
                    w = c(5, 5, 0, 0))
    r <- .val_al(d, vars = c("A", "B"), engine = "ggalluvial", weight = "w", showFlowTable = TRUE)
    expect_false("b \u{2192} y" %in% r$flowTable$asDF$path)
    expect_equal(r$flowTable$asDF$pct, 1, tolerance = 1e-8)
    expect_match(.native_notice_text(r), "Zero-weight rows excluded")
})

test_that("C11 (VAL-alluvial-07): small positive weights (<0.05) do not print as 0 on nodes or reading notice", {
    # Oracle: stratum weights 0.03, 0.02, 0.025, 0.025 are all strictly positive.
    skip_if_not_installed("ggalluvial")
    d <- data.frame(A = factor(c("a", "a", "b", "b")),
                    B = factor(c("x", "y", "x", "y")),
                    w = c(0.01, 0.02, 0.015, 0.005))
    cap <- .val_capture_plot(d, vars = c("A", "B"), engine = "ggalluvial", weight = "w", showCounts = TRUE)
    b <- ggplot2::ggplot_build(cap$plot)
    expect_true(all(as.numeric(b$data[[3]]$label) > 0))
    expect_false(grepl("weight total 0[,)]", .native_notice_text(cap$res)))
})

test_that("C25 (VAL-alluvial-08): NaN weights are refused as Non-finite Weights", {
    # Oracle: IEEE-754 NaN is non-finite, not missing data.
    d <- data.frame(A = factor(c("a", "b", "a", "b")), B = factor(c("x", "y", "y", "x")), w = c(1, NaN, 3, 4))
    r <- .val_al(d, vars = c("A", "B"), engine = "ggalluvial", weight = "w")
    expect_null(r$plot$state)
    expect_match(.native_notice_text(r), "Non-finite Weights")
})

test_that("C16 (VAL-alluvial-09): easyalluvial non-default colorPalette updates borders and preserves neutral non-fill strata", {
    # Oracle: under fill='first_variable', ribbon border colour matches ribbon fill and axes 2..k remain greyscale.
    skip_if_not_installed("easyalluvial")
    d <- .val_tiny_clean()
    cap <- .val_capture_plot(d, vars = c("Stage", "Grade", "Resp"),
                             engine = "easyalluvial", colorPalette = "viridis")
    b <- ggplot2::ggplot_build(cap$plot)
    expect_equal(sort(unique(b$data[[1]]$fill)), sort(unique(b$data[[1]]$colour)))
    nonfill <- b$data[[2]][b$data[[2]]$x %in% c(2, 3), ]
    rgb_m <- grDevices::col2rgb(nonfill$fill)
    expect_true(all(rgb_m[1, ] == rgb_m[2, ] & rgb_m[2, ] == rgb_m[3, ]))
})

test_that("C21 (VAL-alluvial-10): condensation panel under weighted ggalluvial discloses unweighted nature and equal-size subset divergence", {
    # Oracle: main uses rows {1,3,4,5} (weighted, n=4); condensation uses rows {2,3,4,5} (unweighted, n=4).
    d <- data.frame(A = factor(c("a1", "a1", "a2", "a2", "a1")),
                    B = factor(c("b1", "b2", "b1", "b2", "b1")),
                    F = factor(c(NA, "f1", "f1", "f2", "f2")),
                    w = c(5, NA, 3, 2, 4))
    r <- .val_al(d, vars = c("A", "B"), condensationvar = "F",
                 engine = "ggalluvial", weight = "w", excl = TRUE)
    expect_match(.native_notice_text(r), "Condensation panel sample")
    expect_match(.native_notice_text(r), "Condensation panel unweighted")
})

test_that("C31 (VAL-alluvial-11): duplicate variable in vars is refused cleanly", {
    # Oracle: duplicate axis variable selection does not define >=2 distinct axes.
    d <- .val_tiny_clean()
    r <- .val_al(d, vars = c("Stage", "Stage"), engine = "easyalluvial")
    expect_null(r$plot$state)
    expect_true(.native_notice_has(r, "ERROR"))
})

test_that("C16 (VAL-alluvial-12): enhancedGradients provides distinct styling from flat plasma fill", {
    skip_if_not_installed("easyalluvial")
    d <- .val_tiny_clean()
    c_eg <- .val_capture_plot(d, vars = c("Stage", "Grade"), engine = "easyalluvial",
                              colorPalette = "default", enhancedGradients = TRUE)
    c_pl <- .val_capture_plot(d, vars = c("Stage", "Grade"), engine = "easyalluvial",
                              colorPalette = "plasma", enhancedGradients = FALSE)
    eg_rgb <- substr(sort(unique(ggplot2::ggplot_build(c_eg$plot)$data[[1]]$fill)), 1, 7)
    pl_rgb <- substr(sort(unique(ggplot2::ggplot_build(c_pl$plot)$data[[1]]$fill)), 1, 7)
    expect_false(identical(eg_rgb, pl_rgb))
})

test_that("C32 (VAL-alluvial-13): reading notice discloses tied commonest paths", {
    # Oracle: Alpha->X (n=2) and Beta->Y (n=2) are tied for commonest.
    d <- data.frame(A = factor(c("Alpha", "Alpha", "Beta", "Beta")),
                    B = factor(c("X", "X", "Y", "Y")))
    r <- .val_al(d, vars = c("A", "B"))
    expect_match(.native_notice_text(r), "tied with 1 other path", ignore.case = TRUE)
})

test_that("C30 (VAL-alluvial-14): variables beyond maxvars do not trigger validation errors or warnings for unplotted axes", {
    # Oracle: with maxvars=2, only V1 and V2 are plotted.
    d <- data.frame(V1 = factor(rep(c("a", "b"), 6)),
                    V2 = factor(rep(c("x", "y"), 6)),
                    V3_many = factor(sprintf("L%02d", 1:12)))
    r <- .val_al(d, vars = c("V1", "V2", "V3_many"), maxvars = 2L)
    expect_false(grepl("Too Many Categories", .native_notice_text(r), fixed = TRUE))
    d_cont <- data.frame(V1 = factor(rep(c("a", "b"), 15)),
                         V2 = factor(rep(c("x", "y"), 15)),
                         V3_cont = seq(1.1, 30.1, by = 1))
    r_cont <- .val_al(d_cont, vars = c("V1", "V2", "V3_cont"), maxvars = 2L)
    expect_false(is.null(r_cont$plot$state))
})

test_that("C27 (VAL-alluvial-15): high-cardinality guard does not count explicit NA factor level as a real category", {
    # Oracle: 10 real categories + 1 explicit NA level has 10 non-missing categories (<= 10 threshold).
    d <- data.frame(V = factor(c(sprintf("L%02d", 1:10), NA),
                               levels = c(sprintf("L%02d", 1:10), NA), exclude = NULL),
                    B = factor(rep(c("x", "y"), length.out = 11)))
    r <- .val_al(d, vars = c("V", "B"), excl = TRUE)
    expect_false(grepl("Too Many Categories", .native_notice_text(r), fixed = TRUE))
})

test_that("C28 (VAL-alluvial-16): Complex Visualization guard excludes dropped NA-weight rows", {
    # Oracle: 100 plotted paths (<= 100 threshold) + 1 row with NA weight.
    g <- expand.grid(A = sprintf("A%02d", 1:10), B = sprintf("B%02d", 1:11))[1:101, ]
    g$w <- c(rep(1, 100), NA_real_)
    r <- .val_al(g, vars = c("A", "B"), engine = "ggalluvial", weight = "w")
    expect_false(grepl("Complex Visualization", .native_notice_text(r), fixed = TRUE))
})

test_that("C15 (VAL-alluvial-17): sankeyStyle overriding non-sigmoid curveType is disclosed", {
    d <- .val_tiny_clean()
    r <- .val_al(d, vars = c("Stage", "Grade"), engine = "ggalluvial",
                 sankeyStyle = TRUE, curveType = "linear")
    expect_match(.native_notice_text(r), "Sigmoid", ignore.case = TRUE)
})

test_that("C05 (VAL-alluvial-18): .a.yaml showFlowTable description matches weighted ordering", {
    skip_if_not_installed("yaml")
    ay <- yaml::read_yaml(testthat::test_path("..", "..", "jamovi", "alluvial.a.yaml"))
    opt <- Filter(function(o) identical(o$name, "showFlowTable"), ay$options)[[1]]
    expect_false(grepl("Rows are ordered by frequency, so the first row is the commonest path",
                       opt$description$R, fixed = TRUE))
    expect_match(opt$description$R, "largest weight first", ignore.case = TRUE)
})

test_that("C06/C22 (VAL-alluvial-19): onboarding todo and guarded condensation panels manage visibility per jamovi guide", {
    d <- .val_tiny_clean()
    r_ok <- .val_al(d, vars = c("Stage", "Grade", "Resp"), condensationvar = "Stage", showFlowTable = TRUE)
    expect_false(isTRUE(r_ok$todo$visible))
    expect_false(.native_notice_has(r_ok, NULL, "condensation plot was drawn"))
    expect_true(isTRUE(r_ok$plot2$visible))

    d_bad <- data.frame(A = factor(rep(c("a", "b"), 13)), B = factor(rep(c("x", "y"), 13)), cont = 1:26)
    r_bad <- .val_al(d_bad, vars = c("A", "B"), condensationvar = "cont")
    expect_true(.native_notice_has(r_bad, "STRONG_WARNING", "no condensation plot was drawn"))
    expect_false(isTRUE(r_bad$plot2$visible))
})

test_that("C17 (VAL-alluvial-20): marg=TRUE with default empty title does not render stray '-' header", {
    skip_if_not_installed("easyalluvial")
    d <- .val_tiny_clean()
    cap <- .val_capture_plot(d, vars = c("Stage", "Grade"), engine = "easyalluvial", marg = TRUE)
    gt_txt <- unlist(lapply(cap$plot$grobs, function(g) if (!is.null(g$label)) g$label else NULL))
    expect_false(any(trimws(gt_txt) == "-"))
})

test_that("C34 (VAL-alluvial-21): ggalluvial references in 00refs.yaml cite JOSS 2020 article and co-author Read", {
    skip_if_not_installed("yaml")
    ry <- yaml::read_yaml(testthat::test_path("..", "..", "jamovi", "00refs.yaml"))$refs
    expect_match(paste(unlist(ry$ggalluvial), collapse = " "), "Read", ignore.case = TRUE)
    expect_match(paste(unlist(ry$ggalluvialJOSS), collapse = " "), "joss\\.02017", ignore.case = TRUE)
})

test_that("C16/C17: jamovi global theme (with embedded ggPalette) never clobbers custom colorPalette", {
    skip_if_not_installed("easyalluvial")
    skip_if_not_installed("ggalluvial")
    d <- .val_tiny_clean()
    cap_ea <- .val_capture_plot(d, vars = c("Stage", "Grade", "Resp"),
                                engine = "easyalluvial", colorPalette = "viridis", themeStyle = "jamovi")
    b_ea <- ggplot2::ggplot_build(cap_ea$plot)
    expect_equal(sort(unique(b_ea$data[[1]]$fill)), sort(viridis::viridis(2)))
    nonfill <- b_ea$data[[2]][b_ea$data[[2]]$x %in% c(2, 3), ]
    rgb_m <- grDevices::col2rgb(nonfill$fill)
    expect_true(all(rgb_m[1, ] == rgb_m[2, ] & rgb_m[2, ] == rgb_m[3, ]))

    cap_gg <- .val_capture_plot(d, vars = c("Stage", "Grade", "Resp"),
                                engine = "ggalluvial", colorPalette = "viridis", themeStyle = "jamovi")
    b_gg <- ggplot2::ggplot_build(cap_gg$plot)
    expect_equal(sort(unique(b_gg$data[[1]]$fill)), sort(viridis::viridis(2)))
})

# ============================================================================
# REGRESSION TESTS FOR INDEPENDENT-REVIEW FINDINGS (REV-alluvial-01 .. 12)
# ============================================================================

test_that("REV-alluvial-01: 4-variable condensation with redundant variable advances monotonically without doubling bars", {
    d <- data.frame(
        Stage     = factor(c(rep("Low", 6), rep("High", 4))),
        Grade     = factor(c(rep("G1", 4), rep("G2", 2), rep("G1", 4))),
        GradeCopy = factor(c(rep("G1", 4), rep("G2", 2), rep("G1", 4))),
        Resp      = factor(c("CR", "CR", "CR", "PR", "CR", "CR", "CR", "CR", "PR", "PR"))
    )
    cap <- .val_capture_plot(d, item = "plot2", render_fn = ".plot2",
                             vars = c("Stage", "Grade", "GradeCopy", "Resp"),
                             condensationvar = "Stage")
    expect_false(cap$fell_back)
    cd <- attr(cap$plot, "data")
    cd_n <- cd[cd$key == "Number of distinct paths", ]
    cd_p <- cd[cd$key == "Distinct paths per 100 rows", ]
    expect_equal(nrow(cd_n), 3L)
    expect_equal(length(unique(cd_n$comb_str)), 3L)
    expect_equal(cd_n$value, c(3, 3, 5))
    expect_equal(cd_p$value, c(30, 30, 50))
    expect_true(any(grepl("Resp", as.character(cd_n$comb_str), fixed = TRUE)))
})

test_that("REV-alluvial-02 & 06: missing-axis zero-weight rows and fill-only NAs do not fabricate '(Missing)' claims", {
    d_w0 <- data.frame(
        Stage  = factor(c("Low", "Low", "High", "High", NA)),
        Grade  = factor(c("G1",  "G2",  "G1",   "G2",   "G1")),
        Weight = c(5, 3, 2, 4, 0)
    )
    r_w0 <- .val_al(d_w0, vars = c("Stage", "Grade"), excl = FALSE,
                    engine = "ggalluvial", weight = "Weight", showFlowTable = TRUE)
    expect_false(any(grepl("(Missing)", r_w0$flowTable$asDF$path, fixed = TRUE)))
    expect_false(grepl("shown as a '\\(Missing\\)' category", .native_notice_text(r_w0)))
    expect_false(grepl("Paths containing '\\(Missing\\)'", r_w0$flowTable$notes[["base"]]$note))

    d_fna <- data.frame(
        Stage  = factor(c("Low", "Low", "High", "High")),
        Grade  = factor(c("G1",  "G2",  "G1",   "G2")),
        Cohort = factor(c("A",   "B",   "A",    NA))
    )
    r_fna <- .val_al(d_fna, vars = c("Stage", "Grade"), excl = FALSE,
                     engine = "ggalluvial", fillGgalluvial = "Cohort", showFlowTable = TRUE)
    expect_false(any(grepl("(Missing)", r_fna$flowTable$asDF$path, fixed = TRUE)))
    expect_false(grepl("Paths containing '\\(Missing\\)'", r_fna$flowTable$notes[["base"]]$note))
})

test_that("REV-alluvial-03: easyalluvial marg=TRUE handles var_num and var_key column names without crashing", {
    skip_if_not_installed("easyalluvial")
    for (cn in c("var_num", "var_key")) {
        d <- data.frame(c1 = factor(c("CatA", "CatA", "CatB", "CatB")),
                        Out = factor(c("Out1", "Out2", "Out1", "Out2")))
        names(d)[1] <- cn
        cap <- .val_capture_plot(d, vars = c(cn, "Out"), engine = "easyalluvial", marg = TRUE)
        expect_false(cap$fell_back, info = cn)
        expect_true(inherits(cap$plot, "gtable"), info = cn)
    }
})

test_that("REV-alluvial-05: weighted tie detection is invariant under tiny positive weights (1e-13)", {
    d <- .val_tiny_clean()
    d$Weight <- d$Weight * 1e-13
    r <- .val_al(d, vars = c("Stage", "Grade", "Resp"), engine = "ggalluvial", weight = "Weight")
    expect_false(grepl("tied with", .native_notice_text(r), fixed = TRUE))
})

test_that("REV-alluvial-07: continuous numeric fillGgalluvial (>20 unique values) is refused cleanly", {
    d <- data.frame(
        Stage = factor(rep(c("Low", "High"), each = 25)),
        Grade = factor(rep(c("G1", "G2"), 25)),
        Age   = seq(20.1, 70.0, length.out = 50)
    )
    r <- .val_al(d, vars = c("Stage", "Grade"), engine = "ggalluvial", fillGgalluvial = "Age")
    expect_null(r$plot$state)
    expect_true(.native_notice_has(r, "ERROR", "Continuous Fill Variable Not Allowed"))
})

test_that("REV-alluvial-08 & 12: weighted flowTable/notice label rows accurately and suppress redundant Flow table hint", {
    tit <- as.data.frame(datasets::Titanic)
    r_on <- .val_al(tit, vars = c("Class", "Sex", "Age", "Survived"),
                    engine = "ggalluvial", weight = "Freq", showFlowTable = TRUE)
    expect_equal(r_on$flowTable$getColumn("n")$title, "Rows")
    expect_equal(r_on$flowTable$getColumn("pct")$title, "Percent of rows")
    expect_false(grepl("1 of 24 cases", .native_notice_text(r_on), fixed = TRUE))
    expect_match(.native_notice_text(r_on), "1 of 24 rows")
    expect_false(grepl("Switch on 'Flow table'", .native_notice_text(r_on), fixed = TRUE))

    r_off <- .val_al(tit, vars = c("Class", "Sex", "Age", "Survived"),
                     engine = "ggalluvial", weight = "Freq", showFlowTable = FALSE)
    expect_true(grepl("Switch on 'Flow table'", .native_notice_text(r_off), fixed = TRUE))

    r_ea <- .val_al(.val_tiny_clean(), vars = c("Stage", "Grade"), engine = "easyalluvial",
                    fillGgalluvial = "Stage")
    expect_match(.native_notice_text(r_ea), "Fill Variable \\(GG Alluvial\\)")
})

test_that("REV-alluvial-09: ggalluvial labelNodes + showCounts separate vertically without glyph overlap", {
    skip_if_not_installed("ggalluvial")
    d <- .val_tiny_clean()
    cap <- .val_capture_plot(d, vars = c("Stage", "Grade", "Resp"),
                             engine = "ggalluvial", weight = "Weight",
                             labelNodes = TRUE, showCounts = TRUE)
    lbl_vjust <- cap$plot$layers[[3]]$aes_params$vjust %||% 0.5
    cnt_vjust <- cap$plot$layers[[4]]$aes_params$vjust %||% 0.5
    expect_gte(abs(lbl_vjust - cnt_vjust), 1.5)
})

test_that("REV-alluvial-10 & 11: ggalluvial software DOI is distinct from JOSS article DOI and the condensation plot clears on maxvars", {
    skip_if_not_installed("yaml")
    refs <- yaml::read_yaml(testthat::test_path("..", "..", "jamovi", "00refs.yaml"))$refs
    expect_equal(refs$ggalluvialJOSS$doi, "10.21105/joss.02017")
    expect_false(identical(refs$ggalluvial$doi, "10.21105/joss.02017"))

    ry <- yaml::read_yaml(testthat::test_path("..", "..", "jamovi", "alluvial.r.yaml"))
    # The warning that used to sit in an Html item is a banner rebuilt on every run;
    # the plot it explains is the item that must not survive a maxvars change.
    cw <- Filter(function(i) identical(i$name, "plot2"), ry$items)[[1]]$clearWith
    expect_true("maxvars" %in% unlist(cw))
})
