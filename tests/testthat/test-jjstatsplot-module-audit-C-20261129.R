# Focused source-method regressions: no load_all(), raster allocation, or statistical engine.
.audit_c_root <- function() {
    root <- Sys.getenv("JJ_C_AUDIT_SOURCE_ROOT", unset = testthat::test_path("..", ".."))
    if (!file.exists(file.path(root, "R", "raincloud.b.R")))
        testthat::skip("These regressions require the package's source backends.")
    normalizePath(root)
}

.audit_c_method <- function(expr, name) {
    if (is.call(expr) && identical(expr[[1L]], as.name("list"))) {
        args <- as.list(expr)[-1L]
        if (name %in% names(args)) return(args[[name]])
    }
    if (is.call(expr) && identical(expr[[1L]], as.name("function"))) return(NULL)
    if (is.call(expr) || is.expression(expr) || is.pairlist(expr)) {
        for (part in as.list(expr)) {
            if (is.symbol(part) || is.null(part)) next
            found <- .audit_c_method(part, name)
            if (!is.null(found)) return(found)
        }
    }
    NULL
}

.audit_c_env <- function(name, options = list(), methods = character()) {
    testthat::skip_if_not_installed("jmvcore")
    testthat::skip_if_not_installed("dplyr")
    env <- new.env(parent = globalenv())
    env$self <- new.env(parent = emptyenv())
    env$self$options <- options
    env$private <- new.env(parent = emptyenv())
    env$private$.noticeList <- list()
    env$private$.addNotice <- function(type, title, content) {
        env$private$.noticeList[[length(env$private$.noticeList) + 1L]] <-
            list(type = type, title = title, content = as.character(content))
    }
    env$private$.checkpoint <- function(...) invisible(NULL)
    env$`.` <- function(x) x
    env$.fmt <- function(x, ...) {
        args <- list(...)
        for (nm in names(args))
            x <- gsub(paste0("{", nm, "}"), as.character(args[[nm]]), x, fixed = TRUE)
        x
    }
    env$`%>%` <- magrittr::`%>%`
    source_dir <- file.path(.audit_c_root(), "R")
    sys.source(file.path(source_dir, "utils-ggstatsplot.R"), envir = env)
    env$.parsed <- parse(file.path(source_dir, paste0(name, ".b.R")))
    # Bind optional new helpers as well, so each fixture exercises the unchanged original too.
    helpers <- c(".metricName", ".metricVec", ".countColumn", ".countVec",
                 ".normalizeFactorNA", ".logScaleAllowed", ".clearComparisonNotices")
    for (method in unique(c(helpers, methods))) {
        expr <- .audit_c_method(env$.parsed, method)
        if (!is.null(expr)) env$private[[method]] <- eval(expr, envir = env)
    }
    env
}

.audit_c_seg <- function(x = "x", fill = "seg", facet = NULL, count = FALSE,
                         exclude = TRUE, sort = "none") {
    .audit_c_env("jjsegmentedtotalbar", list(x_var = x, fill_var = fill, facet_var = facet,
        exclude_missing = exclude, sort_categories = sort, y_is_count = count),
        c(".prepFactor", ".optionOr", ".applySorting", ".validateClinicalData", ".processData"))
}

test_that("C-01 segmented role names cannot replace metrics or category labels", {
    for (role in c("x", "fill", "facet")) {
        for (reserved in c("..value", "..count", "..row_id", "..tot_cnt")) {
            cols <- c(x = "x", fill = "seg", facet = "panel")
            cols[[role]] <- reserved
            env <- .audit_c_seg(cols[["x"]], cols[["fill"]], cols[["facet"]])
            data <- data.frame(qty = c(1, 2, 3, 4))
            data[[cols[["x"]]]] <- factor(c("A", "A", "B", "B"))
            data[[cols[["fill"]]]] <- factor(c("no", "yes", "no", "yes"))
            data[[cols[["facet"]]]] <- factor(rep("P", 4))
            error <- tryCatch({
                env$private$.processData(data, cols[["x"]], "qty", cols[["fill"]], cols[["facet"]])
                NULL
            }, error = identity)
            expect_false(inherits(error, "error"), info = paste(role, reserved))
            if (inherits(error, "error")) next
            out <- env$private$.composition_data
            expect_setequal(out$category, c("A [P]", "B [P]"))
            expect_setequal(out$segment, c("no", "yes"))
            expect_equal(sum(out$count), 10, info = paste(role, reserved))
            ordered <- out[order(out$category, out$segment), ]
            expect_equal(ordered$count, c(1, 2, 3, 4))
            expect_equal(ordered$percentage, 100 * c(1 / 3, 2 / 3, 3 / 7, 4 / 7))
            expect_setequal(as.character(env$private$.processed_data[[cols[[role]]]]),
                            switch(role, x = c("A", "B"), fill = c("no", "yes"), facet = "P"))
        }
    }
})

test_that("C-01 waffle retains a grouping or facet column named count", {
    for (role in c("group", "facet")) {
        groups <- if (role == "group") "count" else "g"
        facet <- if (role == "facet") "count" else NULL
        env <- .audit_c_env("jwaffle", list(groups = groups, facet = facet), ".aggregateData")
        data <- data.frame(unused = 1:4)
        data[[groups]] <- factor(c("A", "A", "B", "B"))
        if (!is.null(facet)) data[[facet]] <- factor(rep("P", 4))
        out <- env$private$.aggregateData(data, groups, facet)
        expect_setequal(as.character(out[[groups]]), c("A", "B"))
        if (!is.null(facet)) expect_identical(as.character(out[[facet]]), c("P", "P"))
        counts <- if (is.function(env$private$.countVec)) env$private$.countVec(out) else out$count
        expect_equal(as.numeric(counts), c(2, 2))
    }
})

test_that("C-01 segmented sorting preserves normal and reserved-name quantities", {
    for (x in c("x", "..tot", "..value")) {
        for (sort in c("total", "largest_segment", "alpha")) {
            env <- .audit_c_seg(x = x, sort = sort)
            data <- data.frame(qty = 1:4, seg = factor(c("no", "yes", "no", "yes")))
            data[[x]] <- factor(c("A", "A", "B", "B"))
            error <- tryCatch({ env$private$.processData(data, x, "qty", "seg", NULL); NULL },
                              error = identity)
            expect_false(inherits(error, "error"), info = paste(x, sort))
            if (inherits(error, "error")) next
            expect_identical(levels(env$private$.processed_data[[x]]),
                             if (sort == "total") c("B", "A") else c("A", "B"))
            out <- env$private$.composition_data
            expect_equal(out$count[order(out$category, out$segment)], c(1, 2, 3, 4))
        }
    }
})

# library-audit 2026-12-05 jjstatsplot [HIGH] DONE: .generate_statistics() returns unrounded numeric summary data frame for the native Table
test_that("C-01 raincloud preserves reserved selected names and summary inputs", {
    for (dep in c(".row_id", ".row_id_", ".is_outlier", "n", "mean", "sd")) {
        env <- .audit_c_env("raincloud", list(dep_var = dep, group_var = "g",
            facet_var = NULL, color_var = NULL, show_outliers = TRUE, outlier_method = "iqr"),
            c(".prepare_data", ".detect_outliers", ".generate_statistics"))
        data <- data.frame(g = factor(c("A", "A", "B", "B")))
        data[[dep]] <- c(1, 2, 10, 20)
        env$self$data <- data
        out <- env$private$.prepare_data()
        expect_equal(out$stats_data[[dep]], data[[dep]], info = dep)
        expect_equal(out$plot_data[[dep]], data[[dep]], info = dep)
        stats_df <- env$private$.generate_statistics(data, dep, "g")
        expect_equal(stats_df$mean, c(1.5, 15), info = dep)
    }
    env <- .audit_c_env("raincloud", methods = ".generate_statistics")
    for (group in c("n", "mean", "sd", "min_val", "max_val")) {
        data <- data.frame(y = c(1, 2, 10, 20))
        data[[group]] <- factor(c("A", "A", "B", "B"))
        stats_df <- env$private$.generate_statistics(data, "y", group)
        expect_identical(as.character(stats_df$.group), c("A", "B"), info = group)
        expect_equal(stats_df$mean, c(1.5, 15), info = group)
    }
})

.audit_c_factor <- function() {
    x <- factor(c("B", NA, "NA", "A"), levels = c("B", NA, "NA", "A", "unused"),
                exclude = NULL, ordered = TRUE)
    attr(x, "label") <- "Category label"
    attr(x, "labels") <- c(Beta = "B", literal = "NA", Alpha = "A")
    attr(x, "values") <- c(2, 99, 3, 1, 4)
    class(x) <- c("audit_labelled_factor", class(x))
    x
}

test_that("C-02 segmented missing-factor codes are normalized before exclusions", {
    data <- data.frame(qty = 1:4, seg = factor(rep(c("no", "yes"), 2)))
    data$x <- .audit_c_factor()
    original <- data
    for (exclude in c(TRUE, FALSE)) {
        env <- .audit_c_seg(exclude = exclude)
        env$private$.processData(data, "x", "qty", "seg", NULL)
        expect_identical(env$private$.n_rows_analysed, if (exclude) 3L else 4L)
        expect_true("NA" %in% as.character(env$private$.processed_data$x))
        expect_false(anyNA(as.character(env$private$.processed_data$x)))
    }
    env <- .audit_c_seg()
    normalized <- env$private$.prepFactor(data$x)
    expect_true(is.ordered(normalized))
    expect_identical(class(normalized), class(data$x))
    expect_identical(as.character(normalized), c("B", NA_character_, "NA", "A"))
    expect_identical(levels(normalized), c("B", "NA", "A"))
    expect_identical(attr(normalized, "label"), attr(data$x, "label"))
    expect_identical(attr(normalized, "labels"), attr(data$x, "labels"))
    expect_identical(attr(normalized, "values"), c(2, 3, 1))
    included <- env$private$.prepFactor(data$x, exclude_missing = FALSE)
    expect_true(is.ordered(included))
    expect_identical(class(included), class(data$x))
    expect_identical(levels(included), c("B", "NA", "A", "(Missing)"))
    expect_identical(attr(included, "label"), attr(data$x, "label"))
    expect_identical(attr(included, "labels"), attr(data$x, "labels"))
    expect_identical(attr(included, "values"), c(2, 3, 1, NA_real_))
    expect_identical(data, original)
})

.audit_c_sp_info <- function() list(dep_var = "y", group_var = "g", grvar = NULL,
    dep_type = "factor", group_type = "factor", plot_type = "independent_factor_factor",
    distribution = "p", alluvsty = "t1")

test_that("C-02 automatic plot excludes genuine missing factor codes without losing metadata", {
    env <- .audit_c_env("statsplot2", list(subjectID = NULL, excl = TRUE,
        sampleLarge = FALSE, sampleThreshold = 10000L, sampleSize = 5000L, seed = 42L),
        c(".prepareDataForPlot", ".pearsonDisplay"))
    env$self$data <- data.frame(g = factor(c("G1", "G1", "G2", "G2")))
    env$self$data$y <- .audit_c_factor()
    original <- env$self$data
    out <- env$private$.prepareDataForPlot(.audit_c_sp_info())
    expect_equal(nrow(out$data), 3L)
    expect_equal(out$dropped, 1L)
    expect_identical(as.character(out$data$y), c("B", "NA", "A"))
    expect_true(is.ordered(out$data$y))
    expect_identical(class(out$data$y), class(original$y))
    expect_identical(levels(out$data$y), c("B", "NA", "A", "unused"))
    expect_identical(attr(out$data$y, "label"), attr(original$y, "label"))
    expect_identical(attr(out$data$y, "labels"), attr(original$y, "labels"))
    expect_identical(attr(out$data$y, "values"), c(2, 3, 1, 4))
    expect_identical(env$self$data, original)
    env$self$options$excl <- FALSE
    retained <- env$private$.prepareDataForPlot(.audit_c_sp_info())
    expect_equal(nrow(retained$data), 4L)
    expect_true(is.na(retained$data$y[2]))
})

test_that("C-03 sample-size notices use source rows for measurements and case frequencies for counts", {
    data <- data.frame(x = factor(rep(c("A", "B"), each = 50)),
        seg = factor(rep(c("no", "yes"), 50)), qty = rep(0.01, 100))
    env <- .audit_c_seg()
    env$private$.processData(data, "x", "qty", "seg", NULL)
    expect_false("Small Sample Size" %in% vapply(env$private$.noticeList, `[[`, "", "title"))
    env <- .audit_c_seg()
    env$private$.processData(data[1:2, ], "x", "qty", "seg", NULL)
    expect_true("Small Sample Size" %in% vapply(env$private$.noticeList, `[[`, "", "title"))
    env <- .audit_c_seg(count = TRUE)
    data$qty <- rep(1, 100)
    env$private$.processData(data, "x", "qty", "seg", NULL)
    expect_false("Small Sample Size" %in% vapply(env$private$.noticeList, `[[`, "", "title"))
    for (scale in c(1, 1e5)) {
        env <- .audit_c_seg()
        rare <- data.frame(x = factor(rep("A", 50)), seg = factor(c("rare", rep("common", 49))),
                           qty = scale * c(0.0001, rep(0.01, 49)))
        env$private$.processData(rare, "x", "qty", "seg", NULL)
        tiny <- Filter(function(n) n$title == "Tiny Segments", env$private$.noticeList)
        expect_length(tiny, 1L)
        if (length(tiny)) expect_match(tiny[[1]]$content, "source observations", fixed = TRUE)
    }
})

.audit_c_sink <- function() {
    env <- new.env(parent = emptyenv())
    env$content <- ""
    env$setContent <- function(value) env$content <- value
    env$setState <- env$setVisible <- env$setNote <- function(...) invisible(NULL)
    env
}

test_that("C-04 raincloud log guidance follows the plotted cohort", {
    opts <- list(dep_var = "y", group_var = "g", facet_var = "f", color_var = NULL,
        show_outliers = FALSE, show_statistics = FALSE, normality_test = FALSE,
        comparison_test = FALSE, log_transform = TRUE)
    env <- .audit_c_env("raincloud", opts, c(".prepare_data", ".clearTable", ".run",
        ".listedGroups", ".groupPairs", ".layoutGroupRows", ".layoutRows"))
    env$requireNamespace <- function(...) TRUE  # Package availability is outside this fixture.
    env$private$.generate_interpretation_guide <- function(...) "guide"
    outputs <- c("todo", "interpretation", "plot", "statistics", "normality", "pairwise",
                 "comparison", "comparisonReport", "outliers")
    env$self$results <- setNames(lapply(outputs, function(...) .audit_c_sink()), outputs)
    env$self$data <- data.frame(y = c(1, 2, 3, -1), g = factor(c("A", "A", "B", "B")),
        f = factor(c("site", "site", "site", NA)))
    env$.renderNativeNotices <- function(self, notices, ...) env$shown <- vapply(notices, function(n) n$content, "")
    env$private$.run()
    # a notice: the guide is behind a checkbox
    expect_match(env$shown, "Y-axis uses a log10 scale", fixed = TRUE, all = FALSE)
    expect_false(any(grepl("log scale was skipped", env$shown, fixed = TRUE)))
    env$self$data$f[4] <- "site"
    env$private$.run()
    expect_identical(env$self$results$interpretation$content, "guide")
    # library-audit 2026-12-29 jjstatsplot [MEDIUM] DONE: said in a notice, not in the interpretation panel
    expect_match(env$shown, "log scale was skipped", fixed = TRUE, all = FALSE)
    expect_false(any(grepl("log10", env$shown, fixed = TRUE)))
})

test_that("C-05 segmented fatal configured inputs reject before normal completion", {
    for (qty in list(c(1, -1, 2, 3), c(NA, Inf, NA, Inf), c(1.1, 2, 3, 4))) {
        env <- .audit_c_seg(count = TRUE)
        data <- data.frame(x = factor(c("A", "A", "B", "B")),
            seg = factor(c("no", "yes", "no", "yes")), qty = qty)
        expect_error(env$private$.processData(data, "x", "qty", "seg", NULL),
                     "non-negative|No valid data|whole numbers")
    }
})

test_that("C-05 automatic configured comparisons reject before plot generation", {
    for (case in c("one group", "constant outcome")) {
        opts <- list(showExplanations = FALSE, showSummary = FALSE, seed = 42)
        env <- .audit_c_env("statsplot2", opts, c(".run", ".validatePlotData", ".noticeMissingPackages",
                                                  ".countUsedRows", ".requireVariation"))
        data <- data.frame(y = factor(c("no", "yes", "no", "yes")),
            g = factor(c("A", "A", "B", "B")))
        if (case == "one group") data$g <- factor(rep("A", 4))
        else data$y <- factor(rep("yes", 4))
        env$self$data <- data
        env$self$results <- setNames(lapply(c("summary", "ExplanationMessage", "todo"),
                                          function(...) .audit_c_sink()),
                                    c("summary", "ExplanationMessage", "todo"))
        env$private$.renderNotices <- env$private$.invalidateCache <- function() invisible(NULL)
        env$private$.detectAnalysisType <- .audit_c_sp_info
        env$private$.getMissingPackages <- function() character()
        env$private$.prepareDataForPlot <- function(...) list(data = data, dep = "y", group = "g")
        env$private$.checkAssumptions <- function(...) invisible(NULL)
        env$private$.plotTypeLabel <- function(...) "bar chart"
        env$private$.generatePlot <- function(...) stop("RENDER_REACHED")
        error <- tryCatch({ env$private$.run(); NULL }, error = identity)
        expect_true(inherits(error, "error"), info = case)
        expect_match(conditionMessage(error), "single level|single value", info = case)
    }
})

test_that("C-06 sourced real classes omit undeclared options and preserve quoted syntax", {
    testthat::skip_if_not_installed("jmvcore")
    for (name in c("lollipop", "raincloud")) {
        env <- new.env(parent = globalenv())
        env$`.` <- function(x) x
        sys.source(file.path(.audit_c_root(), "R", paste0(name, ".h.R")), envir = env)
        sys.source(file.path(.audit_c_root(), "R", paste0(name, ".b.R")), envir = env)
        opts <- if (name == "lollipop") env$lollipopOptions$new(dep = 'y "quoted"', group = "g",
            title = 'a "quoted" title\\path', highlight = NULL) else
            env$raincloudOptions$new(dep_var = 'y "quoted"', group_var = "g",
                plot_title = 'a "quoted" title\\path')
        data <- data.frame(g = factor(c("A", "A", "B", "B")))
        data[['y "quoted"']] <- 1:4
        analysis <- env[[paste0(name, "Class")]]$new(options = opts, data = data)
        opts$.addOption(jmvcore::OptionString$new("audit_extra_option", "benign marker"))
        source <- analysis$asSource()
        expect_false(grepl("audit_extra_option", source, fixed = TRUE), info = name)
        parsed <- tryCatch(parse(text = source), error = identity)  # Parse only; never execute.
        expect_false(inherits(parsed, "error"), info = name)
        if (inherits(parsed, "error")) next
        expr <- parsed[[1]]
        args <- as.list(expr)[-1L]
        expect_identical(args[[if (name == "lollipop") "dep" else "dep_var"]], 'y "quoted"')
        expect_identical(args[[if (name == "lollipop") "title" else "plot_title"]],
                         'a "quoted" title\\path')
        if (name == "lollipop") {
            expect_true("highlight" %in% names(args))
            expect_null(args$highlight)
        }
    }
})

test_that("C-07 within-subject wording states the paired-difference assumption", {
    text <- paste(readLines(file.path(.audit_c_root(), "jamovi", "jjwithinstats.a.yaml")), collapse = "\n")
    expect_false(grepl("No Distribution Assumptions|No distribution assumptions", text))
    expect_match(text, "symmetric paired differences", ignore.case = TRUE)
})
