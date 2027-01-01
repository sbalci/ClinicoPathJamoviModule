# Source-method regressions for the 2026-11-29 module audit. No package load_all().
.audit_a_root <- function() {
  explicit <- getOption("jjstatsplot.audit_a_source_root")
  candidates <- if (!is.null(explicit)) explicit else testthat::test_path("..", "..")
  for (path in candidates) {
    if (file.exists(file.path(path, "R", "jjarcdiagram.b.R")))
      return(normalizePath(path, mustWork = TRUE))
  }
  if (!is.null(explicit)) stop("Configured audit source root does not contain the analysis")
  NULL
}

.audit_a_walk <- function(x, visit) {
  if (!is.call(x) && !is.expression(x)) return(invisible(NULL))
  visit(x)
  for (i in seq_along(x)) {
    if (!is.symbol(x[[i]])) .audit_a_walk(x[[i]], visit)
  }
  invisible(NULL)
}

.audit_a_methods <- function(analysis) {
  root <- .audit_a_root()
  if (is.null(root)) {
    package <- testthat::testing_package()
    if (is.null(package) || length(package) != 1L || is.na(package) || !nzchar(package))
      stop("Cannot resolve the package under test")
    return(get(paste0(analysis, "Class"), envir = asNamespace(package),
               inherits = FALSE)$private_methods)
  }
  result <- NULL
  .audit_a_walk(parse(file.path(root, "R", paste0(analysis, ".b.R"))), function(x) {
    if (is.call(x) && "private" %in% names(x)) {
      entries <- as.list(x[["private"]])[-1L]
      result <<- entries[vapply(entries, function(y)
        is.call(y) && identical(y[[1L]], as.name("function")), logical(1))]
    }
  })
  if (is.null(result)) stop("Cannot find private methods for ", analysis)
  result
}

.audit_a_method <- function(analysis, method, env) {
  x <- .audit_a_methods(analysis)[[method]]
  if (is.function(x)) { environment(x) <- env; x } else eval(x, env)
}

.audit_a_util <- function(name) {
  root <- .audit_a_root()
  if (!is.null(root)) {
    e <- new.env(parent = baseenv())
    sys.source(file.path(root, "R", "utils-ggstatsplot.R"), envir = e)
    return(e[[name]])
  }
  getFromNamespace(name, testthat::testing_package())
}

.audit_a_catches <- function(analysis, method, helper) {
  fun <- .audit_a_methods(analysis)[[method]]
  code <- if (is.function(fun)) body(fun) else fun[[3L]]
  catches <- list()
  .audit_a_walk(code, function(x) {
    if (is.call(x) && identical(x[[1L]], as.name("tryCatch")) && "error" %in% names(x) &&
        grepl(paste0("private\\$", helper), paste(deparse(x[[2L]]), collapse = " "), fixed = FALSE))
      catches[[length(catches) + 1L]] <<- x
  })
  catches
}

testthat::test_that("A1 positive weighted betweenness is invariant to measurement units", {
  testthat::skip_if_not_installed("igraph")
  env <- new.env(parent = globalenv())
  f <- .audit_a_method("jjarcdiagram", ".exactWeightedBetweenness", env)
  g <- igraph::graph_from_edgelist(matrix(c("A", "B", "B", "C", "A", "C", "C", "D"),
                                         ncol = 2L, byrow = TRUE), directed = FALSE)
  lengths <- c(1e-15, 1e-15, 3e-15, 1e-24)
  # Unique paths: B lies on A-C/A-D; C lies on A-D/B-D; A and D on none.
  expected <- c(A = 0, B = 2, C = 2, D = 0)
  for (unit in c(1e-80, 1, 1e15, 1e80))
    testthat::expect_equal(f(g, lengths * unit), expected, tolerance = 1e-12,
                           info = paste("length multiplier", unit))
  diamond <- igraph::graph_from_edgelist(matrix(c("A", "B", "B", "D", "A", "C", "C", "D"),
                                               ncol = 2L, byrow = TRUE), directed = FALSE)
  for (unit in c(1e-40, 1, 1e40))
    testthat::expect_equal(f(diamond, rep(unit, 4)), c(A = .5, B = .5, D = .5, C = .5))
  disconnected <- igraph::graph_from_edgelist(matrix(
    c("A", "B", "B", "C", "A", "C", "C", "D", "E", "F"), ncol = 2L, byrow = TRUE),
    directed = FALSE)
  testthat::expect_equal(f(disconnected, c(lengths, 1e100)), c(expected, E = 0, F = 0))
})

testthat::test_that("A2 unavailable pairs remain missing at the actual plot boundary", {
  df <- data.frame(A = c(1, 2, 4, NA, NA, NA), B = c(NA, NA, NA, 2, 5, 4),
                   C = c(2, 1, 5, 3, 6, 2))
  opts <- list(myvars = names(df), typestatistics = "parametric", conflevel = .95,
               partial = FALSE, padjustmethod = "none", matrixtype = "full",
               ggcorrplot.args = list(method = "square", outline.color = "black", pch.cex = 14),
               colors = c("orange", "white", "green"), k = 2L, siglevel = .05)
  env <- new.env(parent = globalenv())
  env$self <- list(data = df, options = list(originaltheme = FALSE))
  env$private <- new.env(parent = emptyenv())
  env$private$.corr_cache <- list()
  env$private$.winsor_collapsed <- character()
  env$private$.effective_partial <- FALSE
  env$. <- identity
  env$.extractThemeOnly <- .audit_a_util(".extractThemeOnly")
  for (nm in c(".computeCorrelations", ".resolveName", ".methodName", ".padjustLabel"))
    env$private[[nm]] <- .audit_a_method("jjcorrmat", nm, env)
  res <- env$private$.computeCorrelations(df, opts)
  ab <- res[res$var1 == "A" & res$var2 == "B", ]
  testthat::expect_true(is.na(ab$r) && is.na(ab$p) && ab$n == 0L)
  env$capture_plot <- function(...) {
    env$captured <- list(...)
    ggcorrplot::ggcorrplot(...)
  }
  f <- .audit_a_method("jjcorrmat", ".buildCorrPlot", env)
  rewrite <- function(x) {
    if (!is.call(x)) return(x)
    if (is.call(x[[1L]]) && identical(x[[1L]][[1L]], as.name("::"))) {
      pkg <- as.character(x[[1L]][[2L]])
      if (pkg == "ggcorrplot") x[[1L]] <- as.name("capture_plot")
    }
    for (i in seq_along(x)[-1L]) if (!is.symbol(x[[i]])) x[i] <- list(rewrite(x[[i]]))
    x
  }
  body(f) <- rewrite(body(f))
  plot <- f(df, opts, ggtheme = list())
  testthat::expect_s3_class(plot, "ggplot")
  testthat::expect_identical(env$captured$digits, Inf)
  testthat::expect_identical(rownames(env$captured$corr), names(df))
  testthat::expect_true(is.na(env$captured$corr["A", "B"]))
  testthat::expect_true(is.na(env$captured$p.mat["A", "B"]))
  testthat::expect_equal(env$captured$corr["A", "C"], stats::cor(df$A, df$C, use = "complete.obs"))
  testthat::expect_equal(env$captured$corr["B", "C"], stats::cor(df$B, df$C, use = "complete.obs"))
  testthat::expect_equal(diag(env$captured$corr), setNames(rep(1, 3), names(df)))
})

testthat::test_that("A3 exact checkpoint handlers preserve one-shot restart conditions", {
  specs <- list(c("advancedraincloud", ".plotSource", ".prepare_analysis_data"),
                c("jjbarstats", ".createBarPlot", ".checkpoint"),
                c("jjbarstats", ".plot", ".getCachedData"),
                c("jjbarstats", ".plot2", ".getCachedData"),
                c("jjbarstats", ".plotBalloon", ".getCachedData"))
  restart <- structure(list(message = "one shot", call = NULL, code = "restart"),
                       class = c("simpleError", "error", "condition"))
  for (spec in specs) {
    catches <- .audit_a_catches(spec[1], spec[2], spec[3])
    testthat::expect_length(catches, 1L)
    env <- new.env(parent = baseenv())
    env$. <- function(x, ...) x
    env$.fmt <- function(x, ...) do.call(jmvcore::format, c(list(x), list(...)))
    env$self <- list(options = list(group = "g"))
    env$data <- data.frame(g = c("a", "b"))
    env$dep_var <- "x"; env$grouped <- FALSE; env$progress_label <- "main"
    env$private <- new.env(parent = baseenv())
    calls <- 0L
    one_shot <- function(...) { calls <<- calls + 1L; if (calls == 1L) stop(restart); TRUE }
    env$one_shot <- one_shot
    actual <- catches[[1L]]
    actual[[2L]] <- quote(one_shot())
    escaped <- tryCatch(eval(actual, env), error = identity)
    testthat::expect_identical(escaped, restart, info = paste(spec, collapse = ":"))
    testthat::expect_identical(calls, 1L)
    testthat::expect_true(one_shot())
    handler <- eval(catches[[1L]][["error"]], env)
    ordinary <- simpleError("ordinary calculation failed")
    handled <- tryCatch(handler(ordinary), error = identity)
    if (spec[1] == "advancedraincloud") testthat::expect_null(handled)
    else testthat::expect_true(inherits(handled, "error"))
    if (inherits(handled, "error")) {
      testthat::expect_false(identical(handled, restart))
      testthat::expect_match(conditionMessage(handled), "ordinary calculation failed", fixed = TRUE)
    }
  }
})

testthat::test_that("A4 methods describe completed inference rather than requested switches", {
  env <- new.env(parent = globalenv()); env$private <- new.env(parent = emptyenv())
  env$. <- identity
  # The template formal is dot-prefixed like the real .fmt(.format_string, ...): with a plain `text`
  # formal, a `{t}` placeholder passed as `t = ...` partially matched it (release review 2026-12-06).
  env$.fmt <- function(.text, ...) {
    values <- list(...)
    for (name in names(values)) .text <- gsub(paste0("{", name, "}"), as.character(values[[name]]), .text, fixed = TRUE)
    .text
  }
  env$self <- list(options = list(id_var = "id"))
  env$private$.hasRepeatedSubjects <- .audit_a_method("advancedraincloud", ".hasRepeatedSubjects", env)
  f <- .audit_a_method("advancedraincloud", ".generate_methods_text", env)
  opts <- list(log_transform = FALSE, outlier_method = "none", show_comparisons = TRUE,
               show_effect_size = TRUE, effect_size_type = "cohens_d", x_var = "g", fill_var = NULL)
  env$private$.comparison_results <- NULL
  env$private$.effect_size_summary <- list(n = 0L, n_ci = 0L)
  # Exercise the original helper's actual output too, before it accepted data.
  render <- function(data) {
    if ("data" %in% names(formals(f))) f(opts, data) else f(opts)
  }
  repeated <- data.frame(y = 1:6, g = factor(rep(c("a", "b"), each = 3)), id = rep(1:3, 2))
  html <- render(repeated)
  testthat::expect_match(html, "repeat", ignore.case = TRUE)
  testthat::expect_false(grepl("comparisons were evaluated|effect sizes were calculated", html))
  single <- transform(repeated, g = factor("a"), id = 1:6)
  html <- render(single)
  testthat::expect_match(html, "fewer than two", ignore.case = TRUE)
  independent <- transform(repeated, id = 1:6)
  env$private$.comparison_results <- list(method = "Wilcoxon rank-sum test", p_value = .1)
  env$private$.effect_size_summary <- list(n = 1L, n_ci = 1L)
  html <- render(independent)
  testthat::expect_match(html, "Wilcoxon rank-sum")
  testthat::expect_match(html, "Cohen's d", fixed = TRUE)
  testthat::expect_match(html, "95% confidence intervals", fixed = TRUE)
  env$private$.effect_size_summary <- list(n = 1L, n_ci = 0L)
  testthat::expect_false(grepl("with large-sample normal 95% confidence intervals", render(independent), fixed = TRUE))
})

testthat::test_that("A5 native numeric tables preserve calculations and clear across reruns", {
  testthat::skip_if_not_installed("jmvcore")
  testthat::skip_if_not_installed("dplyr")
  root <- .audit_a_root()
  table_names <- c("summaryTable", "comparisonTable", "effectSizeTable",
                   "changeSummaryTable", "responseTable", "missingDataTable")
  env <- new.env(parent = globalenv())
  env$. <- identity
  # The template formal is dot-prefixed like the real .fmt(.format_string, ...): with a plain `text`
  # formal, a `{t}` placeholder passed as `t = ...` partially matched it (release review 2026-12-06).
  env$.fmt <- function(.text, ...) {
    values <- list(...)
    for (name in names(values)) .text <- gsub(paste0("{", name, "}"), as.character(values[[name]]), .text, fixed = TRUE)
    .text
  }
  env$.data <- rlang::.data
  # module audit 2026-12-07 [LOW]: the lifted methods now call the top-level .safeCellText()
  # (R/utils-ggstatsplot.R). load_all() puts it on the search path; an installed package does not,
  # so the stub carries a copy with the same formal.
  env$.safeCellText <- function(x) gsub("<(?=[A-Za-z/!?])", "< ", as.character(x), perl = TRUE)
  # module audit 2026-12-21 [LOW]: the comparison labels now go through .pasteT() (R/utils.R);
  # for these brace-free labels it is the same single substitution as the .fmt() stub.
  env$.pasteT <- env$.fmt
  env$private <- new.env(parent = emptyenv())
  env$self <- new.env(parent = emptyenv())
  env$self$options <- list(y_var = "y", x_var = "g", fill_var = NULL, id_var = "id",
                           cov_var = NULL, log_transform = FALSE)
  methods <- .audit_a_methods("advancedraincloud")
  required <- c(".fixedNativeRows", ".initNativeTables", ".resetNativeTable", ".writeNativeRows")
  testthat::expect_true(all(required %in% names(methods)))
  if (!all(required %in% names(methods))) {
    # Original-code evidence: execute its actual statistics helper and inspect
    # the computed result, rather than failing only because new methods are absent.
    for (name in c(".generate_statistics", ".build_html_table", ".poolingNote"))
      env$private[[name]] <- .audit_a_method("advancedraincloud", name, env)
    df <- data.frame(y = c(1, 2, 4, 3, 6, 8), g = factor(rep(c("a", "b"), each = 3)))
    original_html <- env$private$.generate_statistics(df, "y", "g", NULL)
    testthat::expect_false(grepl("<table", original_html, fixed = TRUE))
    return(invisible(NULL))
  }
  if (!is.null(root)) {
    definitions <- parse(file.path(root, "R", "utils.R"))
    utility <- Filter(function(x) is.call(x) && length(x) >= 3L &&
        identical(x[[2L]], as.name(".deleteTableRows")), as.list(definitions))[[1L]]
    eval(utility, env)
    spec <- yaml::read_yaml(file.path(root, "jamovi", "advancedraincloud.r.yaml"))
    specs <- Filter(function(x) x$name %in% table_names, spec$items)
    testthat::expect_length(specs, 6L)
    env$self$results <- setNames(lapply(specs, function(x)
      jmvcore::Table$new(name = x$name, title = x$title, rows = 0, columns = x$columns)),
      vapply(specs, `[[`, character(1), "name"))
    for (spec in specs) {
      numeric_columns <- Filter(function(x) x$name %in% c("n", "mean", "median", "sd", "min", "max",
          "statistic", "df", "p_value", "effect_size", "ci_lower", "ci_upper", "denominator", "percent"), spec$columns)
      testthat::expect_true(all(vapply(numeric_columns, function(x) x$type %in% c("number", "integer"), logical(1))))
    }
  } else {
    package <- testthat::testing_package()
    env$.deleteTableRows <- get(".deleteTableRows", envir = asNamespace(package), inherits = FALSE)
    options <- get("advancedraincloudOptions", envir = asNamespace(package), inherits = FALSE)$new()
    results <- get("advancedraincloudResults", envir = asNamespace(package), inherits = FALSE)$new(options)
    env$self$results <- setNames(lapply(table_names, function(x) results[[x]]), table_names)
  }
  for (name in c(required, ".generate_statistics", ".generate_comparisons", ".generate_effect_sizes",
                 ".calculate_effect_size", ".interpret_effect_size", ".generate_change_analysis",
                 ".generate_missing_data_info", ".hasRepeatedSubjects", ".poolingNote", ".format_p_value",
                 # release review 2026-12-06: the fixed rows carry an arm label when the tables split by arm
                 ".armVar",
                 # library-audit 2026-12-29 (rows laid out in .init()): levels, pairs and the footnotes of blank rows
                 ".groupLevels", ".effectPairs", ".footnoteRows", ".footnoteArms",
                 # library-audit 2026-12-29: refused change analyses are notices; .run() was split into helpers
                 ".changeNotComputed", ".resetRunState", ".clearResults", ".welcomeHtml"))
    env$private[[name]] <- .audit_a_method("advancedraincloud", name, env)
  env$private$.constants <- list(MAX_GROUPS_FOR_PAIRWISE = 10L, CONFIDENCE_LEVEL = .95)
  env$private$.n_nonfinite <- 0L; env$private$.n_outliers_removed <- 0L
  env$private$.checkpoint_with_progress <- function(...) NULL
  # library-audit 2026-12-05 jjstatsplot [MEDIUM] DONE: advancedraincloud .renderAnalysisNotes() emits native jmvcore::Notice
  noted <- character()
  env$private$.addAnalysisNote <- function(msg, ...) noted <<- c(noted, msg)
  env$private$.renderAnalysisNotes <- function(...) NULL
  env$.renderNativeNotices <- function(...) NULL  # not visible from here in an installed package
  env$.jjPValueNearCutoff <- .audit_a_util(".jjPValueNearCutoff")
  env$.safeCellText <- .audit_a_util(".safeCellText")
  env$.safeNoteText <- .audit_a_util(".safeNoteText")
  env$private$.initNativeTables()
  testthat::expect_equal(env$self$results$comparisonTable$rowCount, 1L)
  testthat::expect_equal(env$self$results$changeSummaryTable$rowCount, 1L)
  testthat::expect_equal(env$self$results$responseTable$rowCount, 4L)
  df <- data.frame(y = c(1, 2, 4, 3, 6, 8), g = factor(rep(c("a<b", "c&d"), each = 3)), id = 1:6)
  summary_html <- env$private$.generate_statistics(df, "y", "g", NULL)
  summary <- env$self$results$summaryTable$asDF
  testthat::expect_equal(summary$mean, c(mean(df$y[1:3]), mean(df$y[4:6])), tolerance = 1e-10)
  # module audit 2026-12-07 [LOW] (C3): "a<b" opened a <b> tag in the client, so the cell is "a< b".
  testthat::expect_identical(as.character(summary$group), c("a< b", "c&d"))
  testthat::expect_true(is.numeric(summary$mean))
  comparisons <- env$private$.generate_comparisons(df, "y", "g", NULL)
  testthat::expect_equal(env$self$results$comparisonTable$asDF$p_value,
                         stats::wilcox.test(df$y[1:3], df$y[4:6])$p.value)
  effect_html <- env$private$.generate_effect_sizes(df, "y", "g", "cohens_d")
  effect <- env$self$results$effectSizeTable$asDF
  independent <- env$private$.calculate_effect_size(df$y[1:3], df$y[4:6], "cohens_d")
  testthat::expect_equal(effect$effect_size, independent$effect_size)
  testthat::expect_equal(effect$ci_lower, independent$ci_lower)
  testthat::expect_identical(env$private$.effect_size_summary$n, 1L)
  # Actual helper calls on a reused set of real jmvcore tables: no duplicate rows.
  invisible(env$private$.generate_statistics(df, "y", "g", NULL))
  invisible(env$private$.generate_effect_sizes(df, "y", "g", "cohens_d"))
  testthat::expect_equal(env$self$results$summaryTable$rowCount, 2L)
  testthat::expect_equal(env$self$results$effectSizeTable$rowCount, 1L)
  single <- transform(df, g = factor("a"))
  invisible(env$private$.generate_comparisons(single, "y", "g", NULL))
  invisible(env$private$.generate_effect_sizes(single, "y", "g", "cohens_d"))
  testthat::expect_true(is.na(env$self$results$comparisonTable$asDF$p_value))
  testthat::expect_equal(env$self$results$effectSizeTable$rowCount, 0L)
  invisible(env$private$.generate_comparisons(df, "y", "g", NULL))
  testthat::expect_equal(env$self$results$comparisonTable$asDF$p_value, comparisons$stats$p_value)
  paired <- data.frame(id = rep(1:3, 2), g = factor(rep(c("base", "follow"), each = 3)),
                       y = c(0, 10, 10, 2, 12, 8))
  change <- env$private$.generate_change_analysis(paired, "y", "g", "id", "base", 10)
  change_table <- env$self$results$changeSummaryTable$asDF
  response <- env$self$results$responseTable$asDF
  testthat::expect_equal(change_table$mean, mean(c(2, 2, -2)))
  testthat::expect_equal(response$n, c(1, 2, 1, 0))
  testthat::expect_equal(response$denominator, c(2, 3, 3, 3))
  testthat::expect_equal(response$percent, c(1 / 2, 2 / 3, 1 / 3, 0))
  # audit 2026-12-21 LOW: the condition is a notice only; no duplicate console message().
  testthat::expect_no_message(
    invalid <- env$private$.generate_change_analysis(paired, "y", "g", "id", "absent", 10))
  testthat::expect_match(noted, "was not found in the complete data", fixed = TRUE, all = FALSE)
  testthat::expect_identical(invalid$html, "<div></div>")
  testthat::expect_true(all(is.na(env$self$results$responseTable$asDF$n)))
  testthat::expect_true(is.na(env$self$results$changeSummaryTable$asDF$mean))
  missing <- df; missing$y[1] <- NA
  missing_html <- env$private$.generate_missing_data_info(missing, df[-1, ], c("y", "g", "id"))
  testthat::expect_equal(env$self$results$missingDataTable$asDF$n, c(1, 0, 0))
  # The real .run() early-input branch must clear all numeric output before returning.
  panels <- c("statistics", "comparisons", "interpretation", "effect_sizes",
              "change_analysis", "clinical_report", "methods_text")
  cleared <- new.env(parent = emptyenv())
  output <- function(key) {
    force(key)
    list(setContent = function(x) cleared[[key]] <- x)
  }
  for (key in c("analysisNotes", "todo", panels))
    env$self$results[[key]] <- output(key)
  env$self$results$plot <- list(setState = function(x) force(x))
  env$self$options$x_var <- NULL
  run <- .audit_a_method("advancedraincloud", ".run", env)
  invisible(run())
  for (key in panels)
    testthat::expect_identical(cleared[[key]], "<div></div>", info = key)
  testthat::expect_equal(env$self$results$summaryTable$rowCount, 0L)
  testthat::expect_equal(env$self$results$effectSizeTable$rowCount, 0L)
  testthat::expect_true(all(is.na(env$self$results$responseTable$asDF$n)))
  testthat::expect_true(all(is.na(env$self$results$missingDataTable$asDF$n)))
  env$self$options$x_var <- "g"
  env$private$.initNativeTables()
  invisible(env$private$.generate_statistics(df, "y", "g", NULL))
  testthat::expect_equal(env$self$results$summaryTable$rowCount, 2L)
  for (html in list(summary_html, comparisons$html, effect_html, change$html, missing_html))
    testthat::expect_false(grepl("<table", html, fixed = TRUE))
})

testthat::test_that("A6 configured invalid arc inputs raise framework errors", {
  testthat::skip_if_not_installed("jmvcore")
  env <- new.env(parent = globalenv()); env$. <- identity
  env$private <- new.env(parent = emptyenv())
  env$private$.addNotice <- function(...) invisible(NULL)
  env$private$.checkpoint <- function(...) invisible(NULL)
  env$private$.escapeVar <- make.names
  env$self <- new.env(parent = emptyenv())
  env$self$options <- list(source = "s", target = "t", weight = "w", group = NULL,
                           directed = FALSE, aggregateEdges = TRUE, weightMode = "distance")
  for (phase in c(".readEdgeRows", ".buildEdges", ".combineDuplicates", ".noteLostEdges",
                  ".checkNetworkSize", ".assignNodeGroups", ".buildGraph", ".noteNetworkShape"))
    env$private[[phase]] <- .audit_a_method("jjarcdiagram", phase, env)
  prepare <- .audit_a_method("jjarcdiagram", ".prepareNetworkData", env)
  fixtures <- list(empty = data.frame(s = character(), t = character(), w = numeric()),
                   absent = data.frame(z = 1), missing = data.frame(s = NA, t = "b", w = 1),
                   infinite = data.frame(s = "a", t = "b", w = Inf),
                   negative = data.frame(s = "a", t = "b", w = -1),
                   loops = data.frame(s = "a", t = "a", w = 1),
                   zero_distance = data.frame(s = "a", t = "b", w = 0))
  for (name in names(fixtures)) {
    env$self$data <- fixtures[[name]]
    got <- tryCatch(prepare(), error = identity)
    testthat::expect_true(inherits(got, "error"), info = name)
    if (inherits(got, "error")) testthat::expect_true(nzchar(conditionMessage(got)), info = name)
  }
})

testthat::test_that("A7 endpoint help identifies automatic report adjustment and raw plots", {
  root <- .audit_a_root(); testthat::skip_if(is.null(root), "Source YAML unavailable")
  spec <- yaml::read_yaml(file.path(root, "jamovi", "jjbetweenstats.a.yaml"))
  opt <- Filter(function(x) identical(x$name, "multiEndpointCorrection"), spec$options)[[1L]]
  for (text in opt$description) {
    testthat::expect_match(text, "copy-ready report", ignore.case = TRUE)
    testthat::expect_match(text, "plot", ignore.case = TRUE)
    testthat::expect_false(grepl("does NOT automatically|NOT applied automatically", text))
  }
})

testthat::test_that("A8 hull guide is opt-in and computes only when requested", {
  root <- .audit_a_root(); testthat::skip_if(is.null(root), "Source YAML unavailable")
  a <- yaml::read_yaml(file.path(root, "jamovi", "hullplot.a.yaml"))
  r <- yaml::read_yaml(file.path(root, "jamovi", "hullplot.r.yaml"))
  opt <- Filter(function(x) identical(x$name, "show_interpretation"), a$options)
  testthat::expect_length(opt, 1L)
  if (length(opt)) testthat::expect_identical(opt[[1L]]$default, FALSE)
  result <- Filter(function(x) identical(x$name, "interpretation"), r$items)[[1L]]
  testthat::expect_identical(result$visible, "(show_interpretation)")
  testthat::expect_true("show_interpretation" %in% result$clearWith)
  code <- .audit_a_methods("hullplot")$.run[[3L]]
  blocks <- Filter(function(x) is.call(x) && grepl("generate_interpretation_guide", paste(deparse(x), collapse = " ")),
                   as.list(code)[-1L])
  testthat::expect_length(blocks, 1L)
  env <- new.env(parent = baseenv()); calls <- 0L
  env$private <- list(.generate_interpretation_guide = function(...) { calls <<- calls + 1L; "guide" })
  env$plot_data <- data.frame(); env$x_var <- "x"; env$y_var <- "y"; env$group_var <- "g"
  env$self <- list(options = list(show_interpretation = FALSE),
                   results = list(interpretation = list(setContent = function(x) force(x))))
  eval(blocks[[1L]], env); testthat::expect_identical(calls, 0L)
  env$self$options$show_interpretation <- TRUE
  eval(blocks[[1L]], env); testthat::expect_identical(calls, 1L)
})
