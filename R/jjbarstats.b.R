#' @title Bar Charts
#'
#' @importFrom R6 R6Class
#' @importFrom jmvcore .
#' @importFrom digest digest
#' @importFrom purrr map imap
#' @importFrom rlang sym
#' @importFrom glue glue
#'
#' @return An \code{R6} class generator object for the \code{jjbarstatsClass} backend; used internally by the jamovi analysis wrapper and not called directly.

jjbarstatsClass <- if (requireNamespace("jmvcore"))
    R6::R6Class(
        "jjbarstatsClass",
        inherit = jjbarstatsBase,
        private = list(
        # Single read path for options. Presets used to override some of them here;
        # they now set the controls in the GUI (jamovi/js/jjbarstats.events.js).
        .option = function(option) self$options$option(option)$value,

            # Cache variables for performance
            .cached_data = NULL,
            .data_hash = NULL,
            .validation_passed = FALSE,

            # library-audit 2026-12-05 jjstatsplot [MEDIUM] DONE: emit notices via shared native jmvcore::Notice helper (guide §13)
            .noticeList = list(),
            .gofWarnings = NULL,
            .checking = FALSE,   # TRUE while .run() validates: a refused run must not show its warnings

            .addNotice = function(type, title, content) {
                private$.noticeList[[length(private$.noticeList) + 1]] <- list(
                    type = type,
                    title = title,
                    content = content
                )
                if (!private$.checking) private$.renderNotices()
            },

            .renderNotices = function() {
                if (length(private$.noticeList) > 0) {
                    keys <- vapply(private$.noticeList, function(n) {
                        paste(n$type, n$title, n$content, sep = "\n")
                    }, character(1))
                    private$.noticeList <- private$.noticeList[!duplicated(keys)]
                }
                .renderNativeNotices(self, private$.noticeList)
            },

            # init ----

            .init = function() {
                # Bound every requested raster dimension, including stacked dependent variables.
                bounded_dimension <- function(value, fallback) {
                    value <- suppressWarnings(as.numeric(value))
                    if (length(value) != 1L || !is.finite(value) || value <= 0)
                        return(fallback)
                    min(value, 4096)
                }
                set_size <- function(image, width, height) {
                    image$setSize(bounded_dimension(width, 650),
                                  bounded_dimension(height, 450))
                }

                deplen <- length(self$options$dep)

                # Improved height calculation to prevent compressed plots
                # Add extra spacing when combining multiple plots vertically
                if (deplen > 1) {
                    # Add 15% extra height per plot for better spacing
                    total_height <- deplen * 450 * 1.15
                } else {
                    total_height <- 450
                }

                set_size(self$results$plot, 650, total_height)

                if (!is.null(self$options$grvar)) {

                    mydata <- self$data

                    grvar <-  self$options$grvar

                    num_levels <- .jjPanelCount(mydata[[grvar]])

                    # For grouped analysis, calculate width based on layout
                    ncol_estimate <- ceiling(sqrt(num_levels))
                    grouped_width <- ncol_estimate * 650

                    # Height calculation for grouped plots with multiple dependent variables
                    if (deplen > 1) {
                        grouped_height <- deplen * 450 * 1.15
                    } else {
                        # For single dep var, height based on number of grouping levels
                        nrow_estimate <- ceiling(num_levels / ncol_estimate)
                        grouped_height <- nrow_estimate * 450
                    }

                    set_size(self$results$plot2, grouped_width, grouped_height)

                }

            },

            # Helper Methods ----

            .validateVariables = function() {
                dep_vars <- self$options$dep
                group_var <- self$options$group
                
                # Check if variables exist
                all_vars <- c(dep_vars, group_var)
                if (!is.null(self$options$grvar)) {
                    all_vars <- c(all_vars, self$options$grvar)
                }
                if (!is.null(self$options$counts)) {
                    all_vars <- c(all_vars, self$options$counts)
                }
                
                missing_vars <- all_vars[!all_vars %in% names(self$data)]
                if (length(missing_vars) > 0) {
                    jmvcore::reject(.("Variables not found in data: {vars}"),
                                    vars = paste(missing_vars, collapse = ", "))
                }

                # Reject duplicate variable selections across roles (dep/group/grvar/counts)
                # so ggbarstats does not crash with "Names must be unique".
                if (!is.null(group_var) && group_var %in% dep_vars) {
                    jmvcore::reject(.("Variable '{var}' cannot be selected as both Outcome Variable and Group Variable."),
                                    var = group_var)
                }
                if (!is.null(self$options$grvar) && self$options$grvar %in% c(dep_vars, group_var)) {
                    jmvcore::reject(.("Subgroup variable '{var}' must differ from the Outcome and Group variables."),
                                    var = self$options$grvar)
                }
                if (!is.null(self$options$counts) && self$options$counts %in% c(dep_vars, group_var, self$options$grvar)) {
                    jmvcore::reject(.("Counts variable '{var}' must differ from the Outcome, Group, and Subgroup variables."),
                                    var = self$options$counts)
                }
                
                # Check that variables are appropriate for bar charts (categorical)
                # Exclude counts variable from categorical check
                vars_to_check <- setdiff(all_vars, self$options$counts)
                for (var in vars_to_check) {
                    if (!is.null(var)) {
                        var_class <- class(self$data[[var]])
                        if (!any(c("factor", "character", "logical") %in% var_class)) {
                            # Try to convert numeric to factor if it has few unique values
                            if (is.numeric(self$data[[var]])) {
                                unique_vals <- length(unique(self$data[[var]][!is.na(self$data[[var]])]))
                                if (unique_vals > 10) {
                                    jmvcore::reject(.("Variable '{var}' appears to be continuous ({n} unique values). Bar charts are for categorical data. Consider converting to groups first."),
                                                    var = var, n = unique_vals)
                                }
                            }
                        }
                    }
                }
                
                # Validate counts variable if provided
                if (!is.null(self$options$counts)) {
                    # Checkpoint before expensive validation
                    private$.checkpoint(flush = FALSE)
                    counts_var <- self$options$counts
                    if (!is.numeric(self$data[[counts_var]])) {
                        jmvcore::reject(.("Counts variable '{var}' must be numeric."),
                                        var = counts_var)
                    }
                    if (any(self$data[[counts_var]] < 0, na.rm = TRUE)) {
                        jmvcore::reject(.("Counts variable '{var}' contains negative values."),
                                        var = counts_var)
                    }
                    count_values <- self$data[[counts_var]]
                    count_values <- count_values[!is.na(count_values)]
                    if (any(!is.finite(count_values)) || any(count_values != floor(count_values)))
                        jmvcore::reject(.("Frequency counts must be finite whole numbers."))
                    # A zero total is not a small sample, it is no sample. Without
                    # this the summary panel announced "Sample Size: 0 observations"
                    # next to "Statistical Method: Chi-square test of independence"
                    # and still drew a chart.
                    if (sum(self$data[[counts_var]], na.rm = TRUE) <= 0) {
                        jmvcore::reject(.("Counts variable '{var}' sums to zero - there are no observations to analyze."),
                                        var = counts_var)
                    }
                    if (sum(count_values) > 1e7) {
                        jmvcore::reject(
                            .("Total frequency count exceeds the maximum supported for plot expansion (10,000,000). Verify that the counts variable contains frequency weights.")
                        )
                    }
                }
                
                # Enhanced validation for statistical tests
                private$.validateStatisticalRequirements(dep_vars, group_var, self$data, drop_unused = FALSE)
                
                return(TRUE)
            },

            .validateStatisticalRequirements = function(dep_vars, group_var, data = self$data, drop_unused = TRUE) {
                is_paired <- isTRUE(private$.option("paired")) &&
                    !identical(private$.option("typestatistics"), "bayes")

                # For paired 2x2 McNemar data, a zero row or zero column (e.g. all subjects
                # Negative at baseline and half converting at follow-up) is valid as long as
                # the union of category levels across dep and group has 2 levels.
                if (is_paired && !is.null(group_var) && group_var %in% names(data)) {
                    for (dep_var in dep_vars) {
                        if (!is.null(dep_var) && dep_var %in% names(data)) {
                            private$.checkpoint(flush = FALSE)
                            obs_dep <- names(if (drop_unused) private$.getWeightedGroupCounts(data, dep_var) else table(data[[dep_var]], useNA = "no"))
                            obs_grp <- names(if (drop_unused) private$.getWeightedGroupCounts(data, group_var) else table(data[[group_var]], useNA = "no"))
                            lv_union <- unique(c(obs_dep, obs_grp))
                            if (length(lv_union) < 2L) {
                                jmvcore::reject(.("Paired variable '{var}' and '{grp}' have fewer than 2 distinct categories in total."),
                                                var = dep_var, grp = group_var)
                            }
                        }
                    }
                    return(invisible(NULL))
                }

                # WEIGHTED GROUP SIZES: Use weighted counts, not row counts
                if (!is.null(group_var) && group_var %in% names(data)) {
                    # Checkpoint before table calculation
                    private$.checkpoint(flush = FALSE)

                    # Get weighted group sizes
                    group_sizes <- if (drop_unused) {
                        private$.getWeightedGroupCounts(data, group_var)
                    } else {
                        table(data[[group_var]], useNA = "no")
                    }

                    # NOTE: User-facing data-quality warnings (small groups, zero cells,
                    # low expected counts) are emitted via private$.emitDataQualityNotices()
                    # from .run() so they render in the jamovi GUI and are not hidden behind
                    # the validation cache. Here we keep only the hard-stop validity check.
                    if (length(group_sizes) < 2) {
                        jmvcore::reject(.("Grouping variable must have at least 2 categories for comparison."))
                    }
                }

                # Check dependent variables have sufficient variation
                for (dep_var in dep_vars) {
                    if (!is.null(dep_var) && dep_var %in% names(data)) {
                        # Checkpoint before each table calculation in loop
                        private$.checkpoint(flush = FALSE)

                        dep_levels_count <- if (drop_unused) {
                            length(private$.getWeightedGroupCounts(data, dep_var))
                        } else {
                            length(table(data[[dep_var]], useNA = "no"))
                        }

                        if (dep_levels_count < 2) {
                            jmvcore::reject(.("Variable '{var}' has insufficient variation (only {n} level). Need at least 2 categories."),
                                            var = dep_var, n = dep_levels_count)
                        }
                    }
                }
            },

            .getCachedData = function() {
                # Create hash of current data AND ACTUAL DATA VALUES + options state
                # CRITICAL FIX: Include data content hash to prevent stale cache returns
                relevant_cols <- unique(c(
                    self$options$dep,
                    self$options$group,
                    self$options$grvar,
                    self$options$counts
                ))
                relevant_cols <- relevant_cols[!sapply(relevant_cols, is.null)]
                relevant_cols <- relevant_cols[relevant_cols %in% names(self$data)]

                # Hash ACTUAL DATA VALUES in relevant columns
                data_content_hash <- if (length(relevant_cols) > 0) {
                    digest::digest(self$data[, relevant_cols, drop = FALSE], algo = "md5")
                } else {
                    NULL
                }

                current_hash <- digest::digest(list(
                    data_dim = dim(self$data),
                    data_names = names(self$data),
                    data_content = data_content_hash,  #  CRITICAL: Include actual data
                    options = list(
                        dep = self$options$dep,
                        group = self$options$group,
                        grvar = self$options$grvar,
                        counts = self$options$counts,
                        paired = private$.option("paired"),
                        # .prepareData() and the validation branch on Bayes vs frequentist
                        # when paired is on, so the cached data is valid for one mode only.
                        typestatistics = private$.option("typestatistics"),
                        label = self$options$label
                    )
                ), algo = "md5")
                
                # Return cached data if hash matches and validation passed
                if (!is.null(private$.cached_data) && 
                    !is.null(private$.data_hash) &&
                    private$.data_hash == current_hash && 
                    private$.validation_passed) {
                    return(private$.cached_data)
                }
                
                # Checkpoint before expensive validation and data preparation
                private$.checkpoint(flush = FALSE)
                # Validate and prepare fresh data
                private$.validateVariables()
                private$.cached_data <- private$.prepareData()
                private$.data_hash <- current_hash
                private$.validation_passed <- TRUE
                
                return(private$.cached_data)
            },

            .selectTheme = function(ggtheme) {
                if (self$options$originaltheme) {
                    return(ggstatsplot::theme_ggstatsplot())
                } else {
                    return(.extractThemeOnly(ggtheme))
                }
            },

            .methodDescription = function(data) {
                if (isFALSE(private$.option("resultssubtitle")))
                    return(if (private$.ratioUsed())
                        .("Within-group goodness-of-fit tests only")
                    else .("Descriptive statistics"))
                # Bayes first: statsExpressions ignores `paired` for type = "bayes".
                if (identical(private$.option("typestatistics"), "bayes"))
                    return(.("Bayesian contingency table analysis"))
                # statsExpressions calls stats::mcnemar.test(correct = FALSE): say so, because
                # base R's default is the continuity-corrected statistic and the two differ.
                if (isTRUE(private$.option("paired")))
                    return(.("McNemar's test (chi-squared without continuity correction)"))
                methods <- vapply(self$options$dep, function(dv) {
                    if (isTRUE(private$.option("resultssubtitle")) &&
                        !is.null(private$.exactSubtitle(data, dv)))
                        .("Fisher's exact test for sparse 2-by-2 tables")
                    else .("Pearson's chi-squared test")
                }, character(1))
                desc <- paste(unique(methods), collapse = "; ")
                # release 1.2.1: split panels swap in Fisher's exact test on their own sparse 2x2.
                if (!is.null(self$options$grvar))
                    desc <- .fmt(.("{desc}; each split panel uses Pearson's chi-squared test, or Fisher's exact test when its own 2-by-2 table is sparse"), desc = desc)
                desc
            },

            .generateAboutContent = function() {
                about_content <- paste0(
                    "<div style='padding: 15px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid #007bff; margin: 10px 0; color: inherit;'>",
                    "<h4 style='color: #007bff; margin-top: 0;'> ", .("About Bar Chart Analysis"), "</h4>",
                    "<p><strong>", .("Purpose:"), "</strong> ", .("Compare the distribution of categorical variables across groups using statistical testing."), "</p>",
                    "<p><strong>", .("When to Use:"), "</strong></p>",
                    "<ul>",
                    "<li><strong>", .("Diagnostic Tests:"), "</strong> ", .("Compare test results (positive/negative) across patient groups"), "</li>",
                    "<li><strong>", .("Treatment Response:"), "</strong> ", .("Analyze response rates across different treatments"), "</li>",
                    "<li><strong>", .("Biomarker Expression:"), "</strong> ", .("Compare expression levels (low/medium/high) by clinical factors"), "</li>",
                    "<li><strong>", .("Risk Factor Analysis:"), "</strong> ", .("Examine how risk factors relate to outcomes"), "</li>",
                    "</ul>",
                    "<p><strong>", .("Output Includes:"), "</strong></p>",
                    "<ul>",
                    "<li>", .("Visual bar chart with statistical annotations"), "</li>",
                    "<li>", .("Chi-square or appropriate statistical test results"), "</li>",
                    "<li>", .("Effect size measures and confidence intervals"), "</li>",
                    "<li>", .("Optional proportion tests within each group (unadjusted p-values above the bars)"), "</li>",
                    "</ul>",
                    "</div>"
                )
                
                self$results$about$setContent(about_content)
            },

            .generateSummary = function(analysis_data) {
                if (is.null(self$options$dep) || is.null(self$options$group)) {
                    return()
                }

                # WEIGHTED COUNTS: Use effective sample size, not row count
                n_total <- private$.getEffectiveSampleSize(analysis_data)

                # Get weighted group counts
                group_counts <- private$.getWeightedGroupCounts(analysis_data, self$options$group)
                n_groups <- length(group_counts)

                dep_vars <- htmltools::htmlEscape(paste(self$options$dep, collapse = ", "))

                test_method <- private$.methodDescription(analysis_data)

                summary_content <- paste0(
                    "<div style='padding: 15px; background-color: rgba(33, 159, 33, 0.1); border-left: 4px solid #28a745; margin: 10px 0; color: inherit;'>",
                    "<h4 style='color: #28a745; margin-top: 0;'> ", .("Analysis Summary"), "</h4>",
                    "<p><strong>", .("Variables Analyzed:"), "</strong> ",
                    .fmt(.("{dep} by {group}"), dep = dep_vars, group = htmltools::htmlEscape(self$options$group)), "</p>",
                    "<p><strong>", .("Sample Size:"), "</strong> ",
                    .fmt(.("{nTotal} observations across {nGroups} groups"), nTotal = n_total, nGroups = n_groups), "</p>",
                    "<p><strong>", .("Statistical Method:"), "</strong> ", test_method, "</p>",
                    if (isTRUE(private$.option("proportiontest")) &&
                        !identical(private$.option("typestatistics"), "bayes"))
                        paste0("<p><strong>", .("Proportion Tests:"), "</strong> ", .("Within-group goodness-of-fit tests compare the category counts in each group with the expected proportions. The p-values above the bars are unadjusted."), "</p>")
                    else "",
                    if (!is.null(self$options$grvar)) paste0(
                        "<p><strong>", .("Subgroup Analysis:"), "</strong> ",
                        .fmt(.("Results stratified by {grvar}"), grvar = htmltools::htmlEscape(self$options$grvar)), "</p>"
                    ) else "",
                    # module audit 2026-12-07 [LOW]: a Bayesian interval is a credible interval.
                    "<p><strong>", if (identical(private$.option("typestatistics"), "bayes"))
                        .("Credible Level:") else .("Confidence Level:"),
                    "</strong> ", (self$options$conflevel * 100), "%</p>",
                    "</div>"
                )
                
                self$results$summary$setContent(summary_content)
            },

            # Pure decision helper for the "Expected proportions" box. Returns the
            # vector actually handed to the plot plus the notice explaining any
            # departure from what the user typed, so .run() can render it.
            #
            # A malformed entry used to be swallowed: the notice was raised inside
            # .createBarPlot (i.e. during .plot(), where notices are discarded), and
            # a length mismatch was never checked at all - "0.5,0.5" against a
            # three-level outcome ran a proportion test on proportions the user
            # never specified, with nothing on screen to say so.
            .ratioUsed = function() {
                isTRUE(private$.option("proportiontest")) &&
                    !identical(self$options$typestatistics, "bayes")
            },

            .computeRatioDecision = function(data, dep_var) {
                none <- list(ratio = NULL, notice = NULL)
                raw <- self$options$ratio
                if (is.null(raw) || !nzchar(trimws(raw)))
                    return(none)
                # module audit 2026-12-21 [MEDIUM]: only the proportion tests read the ratio
                # (ggbarstats drops them for Bayes), yet the notice said it had been matched.
                if (!private$.ratioUsed()) {
                    msg <- if (identical(self$options$typestatistics, "bayes"))
                        .("Expected proportions are used only by the proportion tests, which a Bayesian analysis does not run, so they were ignored.")
                    else
                        .("Expected proportions are used only by the proportion tests, which are switched off, so they were ignored.")
                    return(list(ratio = NULL, notice = list("INFO", .("Expected proportions not used"), msg)))
                }

                warn <- function(msg) {
                    list(ratio = NULL,
                         notice = list("WARNING", .("Expected proportions ignored"),
                                       paste0(msg, " ", .("Equal proportions were used instead."))))
                }

                vals <- suppressWarnings(as.numeric(trimws(strsplit(raw, ",")[[1]])))

                if (any(!is.finite(vals)))
                    return(warn(sprintf(
                        .("'%s' is not a list of finite numbers; expected comma-separated values such as '0.5,0.5'."),
                        raw)))
                if (any(vals <= 0))
                    return(warn(sprintf(.("'%s' contains a zero or negative proportion."), raw)))

                # Must line up with the outcome's categories, not the groups.
                n_lvl <- if (!is.null(dep_var) && dep_var %in% names(data))
                    length(unique(stats::na.omit(data[[dep_var]]))) else NA_integer_
                if (!is.na(n_lvl) && length(vals) != n_lvl)
                    return(warn(if (length(vals) == 1L) {
                        sprintf(.("1 proportion given for '%s', which has %d categories."), dep_var, n_lvl)
                    } else {
                        sprintf(.("%d proportions given for '%s', which has %d categories."), length(vals), dep_var, n_lvl)
                    }))

                # The proportions are matched to the categories by LEVEL ORDER, which
                # the user cannot see from the chart (a text variable is alphabetical:
                # High/Low/Mid). Name the pairing so a mis-ordered entry is visible.
                lv <- levels(droplevels(as.factor(data[[dep_var]])))
                mapping <- function(v) sprintf(.("Matched to the categories of '%s' in level order: %s."),
                    dep_var, paste(sprintf("%s = %s", lv, signif(v, 7L)), collapse = ", "))
                total <- sum(vals)
                norm <- vals / total
                if (!is.finite(total) || any(norm <= 0))
                    return(warn(.("The values could not be normalized to positive proportions.")))

                if (abs(total - 1) > sqrt(.Machine$double.eps)) {
                    return(list(ratio = norm,
                                notice = list("INFO", .("Expected proportions rescaled"),
                                    sprintf(.("'%s' sums to %s, so it was rescaled to sum to 1. %s"),
                                            raw, format(total, digits = 7), mapping(norm)))))
                }
                list(ratio = norm, notice = list("INFO", .("Expected proportions"), mapping(norm)))
            },

            # "p = < 0.001" reads badly - the operator belongs to the number.
            .fmtP = function(p, html = TRUE) {
                if (!is.finite(p)) return("p = NA")
                if (p < 0.001) paste0("p ", if (html) "&lt;" else "<", " 0.001")
                else paste0("p = ", .jjPValueNearCutoff(p, 0.05, 3L) %||%
                                        formatC(p, format = "f", digits = 3))
            },

            # release 1.2.1 [MEDIUM]: a p that rounds onto 0.05 at the chosen digits (0.0455 -> "0.05")
            # keeps enough decimals to show which side of the threshold it is on. Rewrites the
            # `italic(p) == "<x>"` (or Fisher's `italic("p")["Fisher"] == "<x>"`) element of a subtitle.
            .nearCutoffExpr = function(expr, p, digits) {
                near <- .jjPValueNearCutoff(p, 0.05, as.integer(digits))
                if (is.null(near) || !is.call(expr)) return(expr)
                for (i in seq_along(expr)) {
                    el <- expr[[i]]
                    if (is.call(el) && identical(el[[1]], as.name("==")) && is.character(el[[3]]) &&
                        grepl('^italic\\("?p"?\\)', paste(deparse(el[[2]]), collapse = ""))) {
                        expr[[i]][[3]] <- near
                        break
                    }
                }
                expr
            },

            # Same for a ggbarstats plot: the subtitle (from subtitle_df) and the per-bar
            # proportion-test labels (layers carrying `.p.label`).
            .nearCutoffPlot = function(plot, digits) {
                sub_df <- .jjGetPlotStat(plot, "subtitle_df")
                if (is.data.frame(sub_df) && nrow(sub_df) == 1L && "p.value" %in% names(sub_df) &&
                    !is.null(plot$labels$subtitle)) {
                    patched <- private$.nearCutoffExpr(plot$labels$subtitle, sub_df$p.value, digits)
                    if (!identical(patched, plot$labels$subtitle))
                        plot <- plot + ggplot2::labs(subtitle = patched)
                }
                for (i in seq_along(plot$layers)) {
                    ld <- plot$layers[[i]]$data
                    if (!is.data.frame(ld) || !all(c(".p.label", "p.value") %in% names(ld))) next
                    near <- vapply(ld$p.value, function(p)
                        .jjPValueNearCutoff(p, 0.05, as.integer(digits)) %||% NA_character_, character(1))
                    if (all(is.na(near))) next
                    lab <- as.character(ld$.p.label)
                    lab[!is.na(near)] <- sprintf("list(~italic(p)=='%s')", near[!is.na(near)])
                    ld$.p.label <- lab
                    plot$layers[[i]]$data <- ld
                }
                plot
            },

            # Build a replacement subtitle carrying Fisher's exact test.
            #
            # ggbarstats has no exact-test option, so on a sparse 2x2 the subtitle
            # showed an uncorrected Pearson chi-squared that is not valid at those
            # expected counts - and the assumptions panel had to tell the reader to
            # disregard the number printed on the figure. A chart that contradicts
            # its own caption travels badly: it gets pasted into a slide deck
            # without the panel. So compute the exact test and put it ON the plot.
            # (Ported from R/jjpiestats.b.R, where this was first done.)
            #
            # Returns a plotmath expression in ggstatsplot's own idiom, or NULL when
            # the exact test does not apply - not 2x2, adequate expected counts,
            # paired data (McNemar is already correct) or a Bayesian analysis.
            .exactSubtitle = function(data, dep_var) {
                # release review 2026-12-06 [LOW]: the test and its subtitle live in the shared
                # fisherExactSubtitle() (R/utils-ggstatsplot.R), also used by jjpiestats and statsplot2.
                fx <- private$.fisherResult(data, dep_var)
                if (is.null(fx)) return(NULL)
                # fisherExactSubtitle() prints p with max(3, digits) decimals.
                private$.nearCutoffExpr(fx$expression, fx$data$p.value,
                                        max(3L, as.integer(self$options$digits %||% 2L)))
            },

            # The whole fisherExactSubtitle() result (expression, data row, compared levels),
            # or NULL. Same gates as .exactSubtitle(). module audit 2026-12-07 [LOW]: the
            # interpretation guide needs $levels to say which odds the OR compares.
            .fisherResult = function(data, dep_var) {
                group_var <- self$options$group
                if (is.null(group_var) || !nzchar(group_var) || is.null(dep_var))
                    return(NULL)
                if (isTRUE(private$.option("paired")) ||
                    identical(private$.option("typestatistics"), "bayes"))
                    return(NULL)
                tryCatch({
                    tb <- private$.getWeightedTable(data, dep_var, group_var)
                    fisherExactSubtitle(tb, conf.level = self$options$conflevel %||% 0.95,
                                        digits = max(0L, as.integer(self$options$digits %||% 2L)))
                }, error = function(e) NULL)
            },

            # Pure decision helper: determines whether the Fisher's exact correction
            # applies for a single dependent variable's 2\u00d72 table. NO rendering
            # side-effects, so it can be called per-variable from .createBarPlot without
            # clobbering the all-variables assumptions panel.
            .computeFisherDecision = function(data, dep_var) {
                result <- list(
                    use_fisher = FALSE, fisher_reason = NULL,
                    assumption_violated = FALSE, is_2x2 = FALSE,
                    low_count_cells = 0L, total_cells = 0L, pct_low = 0
                )
                if (is.null(self$options$group) || is.null(dep_var))
                    return(result)
                if (!(self$options$group %in% names(data)) || !(dep_var %in% names(data)))
                    return(result)

                cross_table <- private$.getWeightedTable(data, dep_var, self$options$group)
                expected_counts <- tryCatch(
                    suppressWarnings(chisq.test(cross_table)$expected),
                    error = function(e) e)
                if (inherits(expected_counts, "error")) {
                    # The check did not run: NA, never "satisfied". The caller says so.
                    result$assumption_violated <- NA
                    result$check_error <- conditionMessage(expected_counts)
                    return(result)
                }

                if (any(expected_counts < 5)) {
                    result$assumption_violated <- TRUE
                    result$low_count_cells <- sum(expected_counts < 5)
                    result$total_cells <- length(expected_counts)
                    result$pct_low <- round(100 * result$low_count_cells / result$total_cells, 1)
                    result$is_2x2 <- (result$total_cells == 4 && all(dim(cross_table) == c(2, 2)))
                    if (result$is_2x2) {
                        # Flags a 2x2 whose chi-squared is unreliable. It does NOT
                        # switch the test - ggbarstats has no exact-test option, so
                        # the caller reports the Fisher p-value alongside the plot
                        # instead of claiming a substitution that never happened.
                        result$use_fisher <- TRUE
                        result$fisher_reason <- sprintf(
                            .("Chi-squared is unreliable on this 2\u00d72 table: %d of 4 cells (%.1f%%) have expected counts < 5."),
                            result$low_count_cells, result$pct_low
                        )
                    }
                }
                result
            },

            # Render the statistical-assumptions panel for ALL dependent variables.
            # Rendering-only: the Fisher decision consumed by the plot lives in
            # .computeFisherDecision(), so multi-dep analyses no longer overwrite the
            # panel with the last processed variable.
            .checkStatisticalAssumptions = function(analysis_data) {
                if (is.null(self$options$dep) || is.null(self$options$group)) {
                    self$results$assumptions$setContent("")
                    return(invisible(NULL))
                }

                warnings <- private$.gofWarnings
                recommendations <- character()

                # Check group sizes for chi-square validity across every dependent variable.
                # Not for paired data: McNemar uses only the discordant pairs, has no
                # expected-count rule, and Fisher's exact test assumes independent samples.
                # Not for Bayesian analysis: the Dirichlet-multinomial Bayes factor does not
                # rely on asymptotic chi-square expected-count approximations.
                if (self$options$group %in% names(analysis_data) &&
                    !isTRUE(private$.option("paired")) &&
                    !identical(private$.option("typestatistics"), "bayes")) {
                    show_omnibus <- isTRUE(private$.option("resultssubtitle"))
                    for (dep_var_check in self$options$dep) {
                        if (!(dep_var_check %in% names(analysis_data)))
                            next
                        fc <- private$.computeFisherDecision(analysis_data, dep_var_check)
                        if (isTRUE(fc$assumption_violated)) {
                            warnings <- c(warnings, paste0(
                                " <strong>",
                                .fmt(.("Chi-square Assumption Violated ({var}):"), var = htmltools::htmlEscape(dep_var_check)),
                                "</strong> ",
                                .fmt(.("{low} of {total} cells ({pct}%) have expected counts < 5."),
                                     low = fc$low_count_cells, total = fc$total_cells, pct = fc$pct_low)
                            ))
                            if (show_omnibus && isTRUE(fc$is_2x2)) {
                                # NOT "using Fisher's exact test". ggbarstats has no
                                # exact-test option: measured on a 2x2 with minimum
                                # expected count 1.5, type="parametric" and
                                # type="nonparametric" both return the SAME uncorrected
                                # Pearson chi2(1)=3.20, p=0.07, while fisher.test() on
                                # that table gives p=0.118. The old text told the
                                # clinician an exact test had been substituted when the
                                # subtitle still showed an invalid chi-squared - and one
                                # that falls on the other side of 0.05. Give them the
                                # real number instead of a false reassurance.
                                fisher_p <- tryCatch(
                                    stats::fisher.test(
                                        private$.getWeightedTable(analysis_data,
                                                                  dep_var_check,
                                                                  self$options$group)
                                    )$p.value,
                                    error = function(e) NA_real_)
                                recommendations <- c(recommendations, paste0(
                                    # Keep this in step with the figure. When the
                                    # subtitle was replaced with the exact test,
                                    # telling the reader to disregard it would
                                    # recreate the contradiction being fixed.
                                    if (!is.null(private$.exactSubtitle(analysis_data, dep_var_check)))
                                        paste0(
                                            " <strong>", .("Exact test used:"), "</strong> ",
                                            .("a chi-squared is unreliable at these expected counts, so the chart subtitle reports Fisher's exact test instead."))
                                    else paste0(
                                        " <strong>", .("Use Fisher's exact test:"), "</strong> ",
                                        if (is.finite(fisher_p))
                                            sprintf(.("an uncorrected Pearson chi-squared is unreliable at these expected counts. Fisher's exact test on this table gives <strong>%s</strong>; quote that value (or enable 'Statistical results in subtitle' to display it on the chart)."),
                                                    private$.fmtP(fisher_p))
                                        else
                                            .("an uncorrected Pearson chi-squared is unreliable at these expected counts. Fisher's exact test could not be computed for this table."))))
                            } else if (show_omnibus) {
                                # For non-2\u00d72 tables, warn but don't auto-switch
                                recommendations <- c(recommendations, paste0(
                                    " <strong>", .("Recommendation:"), "</strong> ",
                                    .("Consider combining categories or using an exact test. This chart substitutes Fisher's exact test automatically only for 2\u00d72 tables.")
                                ))
                            }
                        }

                        # Check split-by (grvar) strata for sparse expected counts
                        if (!is.null(self$options$grvar) && self$options$grvar %in% names(analysis_data)) {
                            strata <- split(analysis_data, analysis_data[[self$options$grvar]], drop = TRUE)
                            sparse_strata <- names(Filter(function(st_df) {
                                observed <- private$.splitAssociationData(st_df, dep_var_check)
                                nlevels(observed[[dep_var_check]]) >= 2L &&
                                    nlevels(observed[[self$options$group]]) >= 2L &&
                                    isTRUE(private$.computeFisherDecision(observed, dep_var_check)$assumption_violated)
                            }, strata))
                            if (length(sparse_strata) > 0) {
                                warnings <- c(warnings, paste0(
                                    " <strong>",
                                    sprintf(.("Subgroup Chi-square Assumption Violated (%s by %s):"),
                                            htmltools::htmlEscape(dep_var_check),
                                            htmltools::htmlEscape(self$options$grvar)),
                                    "</strong> ",
                                    sprintf(.("Subgroup(s) %s have expected cell counts < 5."),
                                            htmltools::htmlEscape(paste(sparse_strata, collapse = ", "))),
                                    if (show_omnibus)
                                        paste0(" ", .("A split panel whose own table is a sparse 2-by-2 reports Fisher's exact test; any other sparse panel reports an uncorrected Pearson chi-squared p-value that is unreliable."))
                                ))
                            }
                        }
                    }
                }

                # Check for paired data appropriateness
                if (isTRUE(private$.option("paired")) &&
                    !identical(private$.option("typestatistics"), "bayes")) {
                    warnings <- c(warnings, paste0(
                        " <strong>", .("Paired Analysis:"), "</strong> ",
                        .("McNemar's test assumes matched pairs (e.g., before/after, case/control matching) and uses only the discordant pairs. It is the asymptotic test without continuity correction, which Fagerland et al. (2013) recommend when a type I error rate slightly above the nominal level (at most 5.37% at 5%) is acceptable; they advise against the exact binomial and continuity-corrected versions in any situation, as both are overly conservative. Few discordant pairs limit its power; the notice panel says when that applies.")
                    ))
                }

                # Generate assumptions content
                assumptions_content <- paste0(
                    "<div style='padding: 15px; background-color: rgba(255, 202, 33, 0.23); border-left: 4px solid #ffc107; margin: 10px 0; color: inherit;'>",
                    "<h4 style='margin-top: 0;'> ", .("Statistical Assumptions & Warnings"), "</h4>",

                    "<p><strong>", .("General Assumptions:"), "</strong></p>",
                    "<ul>",
                    "<li>", .("Variables are categorical or ordinal"), "</li>",
                    # Paired observations are dependent by design, and McNemar and Bayes
                    # have no chi-squared expected-count rule.
                    if (identical(private$.option("typestatistics"), "bayes"))
                        paste0("<li>", .("Observations follow a multinomial/Dirichlet contingency table sampling model"), "</li>")
                    else if (isTRUE(private$.option("paired")))
                        paste0("<li>", .("Paired observations (matched subjects); the pairs are independent of one another"), "</li>")
                    else
                        paste0("<li>", .("Observations are independent"), "</li><li>", .("Expected cell counts \u2265 5 for chi-square validity"), "</li>"),
                    "</ul>",

                    if (length(warnings) > 0) paste0(
                        "<p><strong>", .("Detected Issues:"), "</strong></p>",
                        "<ul><li>", paste(warnings, collapse = "</li><li>"), "</li></ul>"
                    ) else "",

                    if (length(recommendations) > 0) paste0(
                        "<p><strong>", .("Recommendations:"), "</strong></p>",
                        "<ul><li>", paste(recommendations, collapse = "</li><li>"), "</li></ul>"
                    ) else "",

                    "</div>"
                )

                self$results$assumptions$setContent(assumptions_content)
                invisible(NULL)
            },

            .generateInterpretationGuide = function(analysis_data) {
                if (private$.ratioUsed() && !isTRUE(private$.option("resultssubtitle"))) {
                    text <- paste0(
                        "<p>", .("Each p-value above a bar compares the counts in that group with the expected proportions. No between-group test is displayed. Even groups with identical compositions can each differ from their expected proportions."), "</p>",
                        "<p>", .("The p-values are unadjusted. Account for the number of groups, outcomes and split panels when interpreting several tests."), "</p>",
                        if (length(private$.gofWarnings))
                            paste0("<p>", paste(private$.gofWarnings, collapse = " "), "</p>") else "",
                        if (identical(self$options$clinicalpreset, "diagnostic"))
                            paste0("<p>", .("This analysis does not compute sensitivity, specificity or predictive values."), "</p>") else ""
                    )
                    self$results$interpretation$setContent(text)
                    return(invisible(NULL))
                }
                # Cohen's cut-offs (0.1 / 0.3 / 0.5) are for df* = 1. For an r x c table
                # they divide by sqrt(min(r, c) - 1), and the subtitle's V is the
                # bias-corrected one. Compute per outcome so a 3x3 is not read on a 2x2 scale.
                dfstar <- vapply(self$options$dep, function(dv) {
                    tb <- tryCatch(private$.getWeightedTable(analysis_data, dv, self$options$group),
                                   error = function(e) NULL)
                    if (is.null(tb)) return(NA_real_)
                    max(1, min(dim(tb)) - 1)
                }, numeric(1))
                dfstar <- dfstar[!is.na(dfstar)]
                v_line <- if (length(dfstar) == 0 || all(dfstar == 1))
                    paste0("<li><strong>", .("Cram\u00e9r's V (bias-corrected):"), "</strong> ", .("0.1 (small), 0.3 (medium), 0.5 (large)"), "</li>")
                else paste0(vapply(sort(unique(dfstar)), function(k) {
                    paste0(
                        "<li><strong>",
                        sprintf(.("Cram\u00e9r's V (bias-corrected), %s:"),
                                htmltools::htmlEscape(paste(names(dfstar)[dfstar == k], collapse = ", "))),
                        "</strong> ",
                        sprintf(.("%.2f (small), %.2f (medium), %.2f (large); Cohen's cut-offs divided by the square root of min(rows, columns) - 1 = %d"),
                                0.1 / sqrt(k), 0.3 / sqrt(k), 0.5 / sqrt(k), as.integer(k)),
                        "</li>"
                    )
                }, character(1)), collapse = "")

                # There is no results table in jjbarstats.r.yaml: Cramer's V and its
                # confidence interval exist only inside the ggstatsplot subtitle, and
                # `resultssubtitle` is FALSE by default - so the pointer must be
                # conditional, read through the same .option() the plot uses.
                # release 1.2.1 [LOW]: a sparse 2x2 subtitle carries Fisher's exact test and an odds
                # ratio, not Cramer's V - say so instead of pointing at a V that is not there.
                fisher_deps <- Filter(function(dv) !is.null(private$.fisherResult(analysis_data, dv)),
                                      self$options$dep)
                effect_pointer <- if (isTRUE(private$.option("resultssubtitle")) && length(fisher_deps) > 0)
                    paste(.("Cram\u00e9r's V measures how strong the association is on a scale from 0 (none) to 1 (perfect), and its confidence interval shows how loosely this sample pins that value down."),
                          sprintf(.("For %s the table is a sparse 2-by-2, so the plot subtitle reports Fisher's exact test with an odds ratio instead of Cram\u00e9r's V."),
                                  htmltools::htmlEscape(paste(fisher_deps, collapse = ", "))))
                else if (isTRUE(private$.option("resultssubtitle")))
                    .("Cram\u00e9r's V, reported with the test in the plot subtitle, measures how strong the association is on a scale from 0 (none) to 1 (perfect), and its confidence interval shows how loosely this sample pins that value down.")
                else
                    .("Cram\u00e9r's V measures how strong the association is on a scale from 0 (none) to 1 (perfect), and its confidence interval shows how loosely this sample pins that value down; switch on 'Statistical results in subtitle' to display them.")

                is_bayes <- identical(private$.option("typestatistics"), "bayes")
                is_paired_mcnemar <- isTRUE(private$.option("paired")) && !is_bayes

                # module audit 2026-12-07 [LOW] (C6): an odds ratio is shown only when the subtitle
                # carries Fisher's exact test (sparse 2x2). Name the estimator and the levels it
                # compares; "> 1 positive association" has no direction for a nominal outcome.
                or_lines <- paste0(vapply(self$options$dep, function(dv) {
                    lv <- private$.fisherResult(analysis_data, dv)$levels
                    if (is.null(lv)) return("")
                    esc <- function(x) htmltools::htmlEscape(x)
                    paste0("<li><strong>",
                           .fmt(.("Odds ratio for {dep} (Fisher's exact test, conditional maximum-likelihood estimate):"),
                                dep = esc(dv)),
                           "</strong> ",
                           .fmt(.("the odds of '{row1}' (rather than '{row2}') in '{col1}' relative to '{col2}'. Above 1, '{row1}' is more frequent in '{col1}'; below 1, it is less frequent."),
                                row1 = esc(lv$row[1]), row2 = esc(lv$row[2]),
                                col1 = esc(lv$col[1]), col2 = esc(lv$col[2])),
                           "</li>")
                }, character(1)), collapse = "")

                # Effect-size guide tailored to actual test: Cohen's g for McNemar,
                # Bayes factor landmarks for Bayesian, Cramer's V for chi-squared.
                effect_section <- if (is_bayes) {
                    paste0(
                        "<p><strong>", .("Bayes Factor Interpretation (log<sub>e</sub> BF<sub>01</sub>):"), "</strong></p>",
                        "<ul>",
                        "<li><strong>", .("log<sub>e</sub>(BF<sub>01</sub>) &lt; -1.10 (BF<sub>10</sub> &gt; 3):"), "</strong> ", .("Moderate evidence for an association (&lt; -2.30 strong; &lt; -3.40 very strong)"), "</li>",
                        "<li><strong>", .("-1.10 to +1.10:"), "</strong> ", .("Anecdotal (inconclusive) evidence"), "</li>",
                        "<li><strong>", .("log<sub>e</sub>(BF<sub>01</sub>) &gt; +1.10 (BF<sub>01</sub> &gt; 3):"), "</strong> ", .("Moderate evidence in favor of independence (null hypothesis)"), "</li>",
                        "</ul>"
                    )
                } else if (is_paired_mcnemar) {
                    paste0(
                        "<p><strong>", .("Effect Size Interpretation (Cohen's g for McNemar's test):"), "</strong></p>",
                        "<ul>",
                        "<li><strong>", .("Cohen's g:"), "</strong> ", .("0.05 (small), 0.15 (medium), 0.25 (large) departure from 0.50 among discordant pairs"), "</li>",
                        "</ul>"
                    )
                } else {
                    paste0(
                        "<p><strong>", .("Effect Size Interpretation:"), "</strong></p>",
                        "<ul>",
                        v_line,
                        or_lines,
                        "</ul>"
                    )
                }

                sig_section <- if (length(private$.gofWarnings)) {
                    paste0("<p>", paste(private$.gofWarnings, collapse = " "), "</p>",
                           "<p>", .("Within-group tests compare the category counts with the expected proportions. They cannot establish whether the distributions differ between groups."), "</p>")
                } else if (is_bayes) {
                    paste0(
                        "<p><strong>", .("Bayesian Evidence:"), "</strong></p>",
                        "<ul>",
                        # release 1.2.1 [LOW]: only point at the subtitle when it is drawn.
                        "<li>", if (isTRUE(private$.option("resultssubtitle")))
                            .("The subtitle reports log<sub>e</sub>(BF<sub>01</sub>), where negative values support an association and positive values support independence, together with the posterior effect-size credible interval.")
                        else
                            .("Switch on 'Statistical results in subtitle' to display log<sub>e</sub>(BF<sub>01</sub>), where negative values support an association and positive values support independence, together with the posterior effect-size credible interval."), "</li>",
                        # release review 2026-12-06 [LOW]: name the sampling plan the Bayes factor assumes
                        # (statsExpressions' contingency_table() default: indepMulti, fixed rows = outcome).
                        "<li>", .("The Bayes factor treats the total of each outcome category as fixed (independent multinomial sampling, the plotting package's default). If the study design fixed the group sizes instead, the Bayes factor would be somewhat different."), "</li>",
                        "</ul>"
                    )
                } else {
                    paste0(
                        "<p><strong>", .("Statistical Significance:"), "</strong></p>",
                        "<ul>",
                        "<li><strong>", .("p &lt; 0.05:"), "</strong> ", .("Significant association between variables"), "</li>",
                        paste0("<li><strong>", .("p \u2265 0.05:"), "</strong> ",
                               .("No significant association was detected. This is an absence of evidence for an association, not evidence that the variables are independent - an association of small or moderate size may simply be undetectable at this sample size."),
                               " ", effect_pointer, "</li>"),
                        "<li>", .("When several tables are tested, use adjusted p-values: the chance of at least one false positive rises with the number of comparisons."), "</li>",
                        "</ul>"
                    )
                }

                interpretation_content <- paste0(
                    "<div style='padding: 15px; background-color: rgba(33, 163, 188, 0.21); border-left: 4px solid #17a2b8; margin: 10px 0; color: inherit;'>",
                    "<h4 style='margin-top: 0;'> ", .("How to Interpret Results"), "</h4>",
                    if (private$.ratioUsed() && !length(private$.gofWarnings))
                        paste0("<p>", .("Each p-value above a bar compares counts in that group with the expected proportions. Only the separate subtitle addresses the comparison between measurements or groups."), "</p>") else "",
                    sig_section,
                    effect_section,
                    
                    "<p><strong>", .("Clinical Context:"), "</strong></p>",
                    switch(self$options$clinicalpreset %||% "custom",
                        "diagnostic" = paste0(
                            "<ul>",
                            # release review 2026-12-06 [LOW]: this preset used to define Sensitivity and
                            # Specificity, which this analysis never computes. Say what it does show.
                            "<li><strong>", .("Association, not accuracy:"), "</strong> ", .("This chart tests whether the outcome is associated with the grouping. It does not compute sensitivity, specificity or predictive values; use a diagnostic test accuracy analysis for those."), "</li>",
                            "<li><strong>", .("Clinical Significance:"), "</strong> ", .("Consider both statistical significance and clinical utility"), "</li>",
                            "</ul>"
                        ),
                        "treatment" = paste0(
                            "<ul>",
                            "<li><strong>", .("Response Rates:"), "</strong> ", .("Compare proportions of responders across treatments"), "</li>",
                            "<li><strong>", .("Proportion Tests:"), "</strong> ", .("Within each treatment, test whether the outcome split departs from the expected proportions"), "</li>",
                            "<li><strong>", .("Clinical Impact:"), "</strong> ", .("Consider magnitude of difference and number needed to treat"), "</li>",
                            "</ul>"
                        ),
                        "biomarker" = paste0(
                            "<ul>",
                            "<li><strong>", .("Expression Patterns:"), "</strong> ", .("Compare distribution across clinical groups"), "</li>",
                            "<li><strong>", .("Prognostic Value:"), "</strong> ", .("Association with outcomes is a starting point only; prognostic or predictive value has to be established in an independent cohort"), "</li>",
                            "<li><strong>", .("Validation:"), "</strong> ", .("Consider external validation and clinical correlation"), "</li>",
                            "</ul>"
                        ),
                        paste0(
                            "<ul>",
                            "<li><strong>", .("Association Strength:"), "</strong> ", .("Look at both statistical significance and effect size"), "</li>",
                            "<li><strong>", .("Clinical Relevance:"), "</strong> ", .("Consider biological plausibility and clinical impact"), "</li>",
                            "<li><strong>", .("Further Analysis:"), "</strong> ", .("May guide stratification or subgroup analyses"), "</li>",
                            "</ul>"
                        )
                    ),
                    "</div>"
                )
                
                self$results$interpretation$setContent(interpretation_content)
            },

            .generateCopyReadyReport = function(analysis_data) {
                if (is.null(self$options$dep) || is.null(self$options$group)) {
                    return()
                }

                # WEIGHTED COUNTS: Use effective sample size
                n_total <- private$.getEffectiveSampleSize(analysis_data)

                # Get weighted group counts
                group_counts <- private$.getWeightedGroupCounts(analysis_data, self$options$group)
                n_groups <- length(group_counts)

                dep_vars <- htmltools::htmlEscape(paste(self$options$dep, collapse = " and "))

                ci_pct <- round(100 * (self$options$conflevel %||% 0.95), 1)
                show_omnibus <- isTRUE(private$.option("resultssubtitle"))
                is_bayes <- identical(private$.option("typestatistics"), "bayes")
                is_paired_mcnemar <- isTRUE(private$.option("paired")) && !is_bayes
                show_proportion <- isTRUE(private$.option("proportiontest")) && !is_bayes
                any_fisher <- show_omnibus && !is_bayes && !is_paired_mcnemar &&
                    any(vapply(self$options$dep, function(dv) {
                        !is.null(private$.exactSubtitle(analysis_data, dv))
                    }, logical(1)))
                results_prompt <- if (!show_omnibus && show_proportion) {
                    paste0("<p>", .("[Enter the within-group goodness-of-fit results shown on the charts.]"), "</p>")
                } else if (!show_omnibus) {
                    paste0("<p>", .("[Enter the observed counts and proportions from the charts.]"), "</p>")
                } else if (is_bayes) {
                    paste0("<p>[", sprintf(.("Insert specific results here: log<sub>e</sub>(BF<sub>01</sub>), posterior Cram\u00e9r's V with %s%% credible interval"), ci_pct), "]</p>")
                } else if (is_paired_mcnemar) {
                    paste0("<p>[", sprintf(.("Insert specific results here: McNemar's \u03c7\u00b2, p-value, Cohen's g with %s%% CI"), ci_pct), "]</p>")
                } else if (any_fisher) {
                    paste0("<p>[", sprintf(.("Insert specific results here: Fisher's exact p-value, conditional maximum-likelihood odds ratio with %s%% CI"), ci_pct), "]</p>")
                } else {
                    paste0("<p>[", sprintf(.("Insert specific results here: test statistic, p-value, Cram\u00e9r's V with %s%% CI"), ci_pct), "]</p>")
                }
                results_template <- if (!show_omnibus) {
                    ""
                } else if (is_bayes) {
                    .fmt(
                        .("\"Bayesian contingency analysis provided {strength} evidence {direction} between {var1} and {var2} (log<sub>e</sub>(BF<sub>01</sub>) = {bf}, posterior Cram\u00e9r's V = {v}, {ci}% credible interval {bounds}).\""),
                        strength = paste0("[", .("anecdotal / moderate / strong"), "]"),
                        direction = paste0("[", .("for an association / for independence"), "]"),
                        var1 = paste0("[", .("variable 1"), "]"),
                        var2 = paste0("[", .("variable 2"), "]"),
                        bf = paste0("[", .("value"), "]"),
                        v = paste0("[", .("value"), "]"),
                        ci = ci_pct,
                        bounds = paste0("[", .("lower, upper"), "]")
                    )
                } else if (is_paired_mcnemar) {
                    .fmt(
                        .("\"McNemar's test indicated {sig} statistically significant change between {m1} and {m2} (\u03c7\u00b2(1) = {stat}, p = {p}, Cohen's g = {g}, {ci}% CI {bounds}).\""),
                        sig = paste0("[", .("a / no"), "]"),
                        m1 = paste0("[", .("measurement 1"), "]"),
                        m2 = paste0("[", .("measurement 2"), "]"),
                        stat = paste0("[", .("value"), "]"),
                        p = paste0("[", .("value"), "]"),
                        g = paste0("[", .("value"), "]"),
                        ci = ci_pct,
                        bounds = paste0("[", .("lower, upper"), "]")
                    )
                } else if (any_fisher) {
                    .fmt(
                        .("\"Fisher's exact test indicated {sig} statistically significant association between {var1} and {var2} (p<sub>Fisher</sub> = {p}, conditional maximum-likelihood odds ratio = {or}, {ci}% CI {bounds}).\""),
                        sig = paste0("[", .("a / no"), "]"),
                        var1 = paste0("[", .("variable 1"), "]"),
                        var2 = paste0("[", .("variable 2"), "]"),
                        p = paste0("[", .("value"), "]"),
                        or = paste0("[", .("value"), "]"),
                        ci = ci_pct,
                        bounds = paste0("[", .("lower, upper"), "]")
                    )
                } else {
                    .fmt(
                        .("\"There was {sig} statistically significant association between {var1} and {var2} (\u03c7\u00b2 = {stat}, p = {p}, Cram\u00e9r's V = {v}, {ci}% CI {bounds}).\""),
                        sig = paste0("[", .("a / no"), "]"),
                        var1 = paste0("[", .("variable 1"), "]"),
                        var2 = paste0("[", .("variable 2"), "]"),
                        stat = paste0("[", .("value"), "]"),
                        p = paste0("[", .("value"), "]"),
                        v = paste0("[", .("value"), "]"),
                        ci = ci_pct,
                        bounds = paste0("[", .("lower, upper"), "]")
                    )
                }

                methods_s1 <- if (show_omnibus) {
                    .fmt(
                        .("Bar chart analysis was performed to examine the association between {dep} and {group} using {method}."),
                        dep = dep_vars,
                        group = htmltools::htmlEscape(self$options$group),
                        method = private$.methodDescription(analysis_data)
                    )
                } else {
                    .fmt(.("Bar charts summarized {dep} across {group} using descriptive statistics."),
                         dep = dep_vars, group = htmltools::htmlEscape(self$options$group))
                }
                methods_prop <- if (show_proportion) {
                    paste0(" ", .("Within-group goodness-of-fit tests were displayed with unadjusted p-values."))
                } else ""
                methods_ci <- if (!show_omnibus) {
                    ""
                } else if (is_bayes) {
                    .fmt(.("The credible level was {ci}%."), ci = ci_pct)
                } else {
                    .fmt(.("The confidence level was {ci}%."), ci = ci_pct)
                }
                methods_n <- .fmt(
                    .("Analysis included {nTotal} observations across {nGroups} groups."),
                    nTotal = n_total, nGroups = n_groups
                )

                # Generate template report
                report_template <- paste0(
                    "<div style='padding: 15px; background-color: rgba(138, 155, 172, 0.06); border: 1px solid #dee2e6; margin: 10px 0; color: inherit;'>",
                    "<h4 style='margin-top: 0;'> ", .("Copy-Ready Report Template"), "</h4>",

                    "<div style='background-color: rgba(255, 255, 255, 0.06); padding: 15px; border: 1px dashed #6c757d; margin: 10px 0; color: inherit;'>",
                    "<h5>", .("Methods:"), "</h5>",
                    "<p>", methods_s1, methods_prop, " ", methods_ci, " ", methods_n, "</p>",
                    
                    "<h5>", .("Results:"), "</h5>",
                    if (length(private$.gofWarnings))
                        paste0("<p>", paste(private$.gofWarnings, collapse = " "), "</p>") else "",
                    results_prompt,
                    # The example used to assert a significant association
                    # unconditionally - wrong whenever the result was null.
                    if (show_omnibus) paste0("<p>",
                        .("Template (state the direction only if the result supports a difference):"),
                        " ", results_template, "</p>") else "",
                    
                    "<h5>", .("Conclusion:"), "</h5>",
                    "<p>[", .("Interpret findings in clinical context, considering both statistical significance and clinical relevance"), "]</p>",
                    "</div>",
                    
                    "</div>"
                )
                
                self$results$report$setContent(report_template)
            },

            # Helper function to get effective sample size (weighted or unweighted)
            .getEffectiveSampleSize = function(data) {
                if (!is.null(self$options$counts) && self$options$counts %in% names(data)) {
                    # Weighted data: sum of counts
                    return(sum(data[[self$options$counts]], na.rm = TRUE))
                } else {
                    # Unweighted data: number of rows
                    return(nrow(data))
                }
            },

            # Align factor levels of dep and group for paired 2x2 McNemar analysis when
            # both variables share the same two category labels.
            .alignPairedLevels = function(data, dep_var, group_var) {
                if (is.null(dep_var) || is.null(group_var) ||
                    !(dep_var %in% names(data)) || !(group_var %in% names(data))) {
                    return(data)
                }
                x <- data[[dep_var]]
                y <- data[[group_var]]
                lvls_x <- if (is.factor(x)) levels(droplevels(x)) else sort(unique(as.character(stats::na.omit(x))))
                lvls_y <- if (is.factor(y)) levels(droplevels(y)) else sort(unique(as.character(stats::na.omit(y))))
                lv_union <- unique(c(lvls_x, lvls_y))
                if (length(lv_union) == 2L) {
                    data[[dep_var]] <- factor(as.character(x), levels = lv_union)
                    data[[group_var]] <- factor(as.character(y), levels = lv_union)
                }
                data
            },

            # Helper function to create weighted contingency table
            .getWeightedTable = function(data, var1, var2) {
                if (isTRUE(private$.option("paired"))) {
                    data <- private$.alignPairedLevels(data, var1, var2)
                }
                if (!is.null(self$options$counts) && self$options$counts %in% names(data)) {
                    # Weighted contingency table using xtabs
                    formula_str <- paste0(jmvcore::composeTerm(self$options$counts),
                                          " ~ ", jmvcore::composeTerm(var1),
                                          " + ", jmvcore::composeTerm(var2))
                    weighted_table <- xtabs(jmvcore::asFormula(formula_str), data = data)
                    return(weighted_table)
                } else {
                    # Unweighted: regular table
                    return(table(data[[var1]], data[[var2]]))
                }
            },

            .splitAssociationData = function(data, dep_var, paired = FALSE) {
                counts_var <- self$options$counts
                group_var <- self$options$group
                if (!is.null(counts_var))
                    data <- data[data[[counts_var]] > 0, , drop = FALSE]
                if (paired)
                    return(private$.alignPairedLevels(data, dep_var, group_var))

                for (variable in c(dep_var, group_var))
                    data[[variable]] <- droplevels(as.factor(data[[variable]]))
                data
            },

            # Helper function to get weighted group counts
            .getWeightedGroupCounts = function(data, group_var) {
                if (!is.null(self$options$counts) && self$options$counts %in% names(data)) {
                    # Weighted: aggregate by group
                    counts_var <- self$options$counts
                    agg_data <- aggregate(data[[counts_var]],
                                         by = list(group = data[[group_var]]),
                                         FUN = sum, na.rm = TRUE)
                    group_counts <- setNames(agg_data$x, agg_data$group)
                    return(group_counts[group_counts > 0])
                } else {
                    # Unweighted: simple table of observed (non-empty) categories
                    tb <- table(droplevels(as.factor(data[[group_var]])), useNA = "no")
                    return(tb[tb > 0])
                }
            },

            # Emit user-facing data-quality notices (small groups, zero cells, low
            # expected counts). Called unconditionally from .run() so they render in the
            # jamovi GUI and are recomputed every run rather than hidden behind the
            # validation cache.
            .emitDataQualityNotices = function(data) {
                group_var <- self$options$group
                if (is.null(group_var) || !(group_var %in% names(data)))
                    return(invisible(NULL))

                for (dep_var in self$options$dep) {
                    if (is.null(dep_var) || !(dep_var %in% names(data)))
                        next
                    cross_table <- private$.getWeightedTable(data, dep_var, group_var)
                    # Not for paired data: an empty discordant cell is a result, and a
                    # paired 2x2 cannot be collapsed.
                    if (!isTRUE(private$.option("paired")) && any(cross_table == 0)) {
                        private$.addNotice("WARNING", .("Zero-Count Cells"), sprintf(
                            .("Variable '%s' vs '%s': some cells have zero counts. Consider collapsing categories."),
                            dep_var, group_var
                        ))
                    }
                    # Expected counts matter for the chi-squared only: McNemar works on
                    # discordant pairs and the Bayesian analysis has no such assumption.
                    if (isTRUE(private$.option("paired")) ||
                        identical(private$.option("typestatistics"), "bayes"))
                        next
                    fc <- private$.computeFisherDecision(data, dep_var)
                    if (is.na(fc$assumption_violated)) {
                        private$.addNotice("WARNING", .("Expected-count check not run"),
                            .fmt(.("The expected-count check for '{dep}' by '{group}' could not run, so the chi-squared p-value was not checked for sparse cells: {msg}"),
                                 dep = dep_var, group = group_var, msg = fc$check_error))
                    } else if (isTRUE(fc$assumption_violated)) {
                        if (isTRUE(fc$is_2x2) && isTRUE(private$.option("resultssubtitle"))) {
                            # One notice for a sparse 2x2, in step with the figure: the main
                            # chart's subtitle is swapped to Fisher's exact test when a subtitle
                            # is requested (split panels are checked separately below).
                            fisher_p <- tryCatch(stats::fisher.test(cross_table)$p.value,
                                                 error = function(e) NA_real_)
                            swapped <- !is.null(private$.exactSubtitle(data, dep_var))
                            private$.addNotice("STRONG_WARNING", .("Chi-squared assumption violated"), paste0(
                                fc$fisher_reason, " ",
                                if (swapped)
                                    .("The chart subtitle therefore reports Fisher's exact test instead of the chi-squared.")
                                else if (is.finite(fisher_p))
                                    sprintf(.("Fisher's exact test on this table gives %s; quote that value, not a chi-squared."),
                                            private$.fmtP(fisher_p, html = FALSE))
                                else
                                    .("Fisher's exact test could not be computed for this table.")))
                        } else {
                            private$.addNotice("WARNING", .("Low Expected Counts"), sprintf(
                                .("Variable '%s' vs '%s': %d of %d cells (%.1f%%) have expected counts below 5, so the chi-squared p-value is unreliable. Consider collapsing categories."),
                                dep_var, group_var, fc$low_count_cells, fc$total_cells, fc$pct_low))
                        }
                    }

                    # Also check split-by (grvar) subgroups for low expected counts
                    if (!is.null(self$options$grvar) && self$options$grvar %in% names(data)) {
                        strata <- split(data, data[[self$options$grvar]], drop = TRUE)
                        sparse_strata <- names(Filter(function(st_df) {
                            observed <- private$.splitAssociationData(st_df, dep_var)
                            nlevels(observed[[dep_var]]) >= 2L &&
                                nlevels(observed[[group_var]]) >= 2L &&
                                isTRUE(private$.computeFisherDecision(observed, dep_var)$assumption_violated) &&
                                # release 1.2.1: a sparse 2x2 panel now carries Fisher's exact test.
                                is.null(private$.exactSubtitle(observed, dep_var))
                        }, strata))
                        if (length(sparse_strata) > 0 && isTRUE(private$.option("resultssubtitle"))) {
                            private$.addNotice("WARNING", .("Subgroup Low Expected Counts"), sprintf(
                                .("Variable '%s' vs '%s' stratified by '%s': subgroup(s) %s have expected cell counts below 5. Split-by panels report uncorrected Pearson chi-squared p-values that are unreliable in sparse strata."),
                                dep_var, group_var, self$options$grvar, paste(sparse_strata, collapse = ", ")
                            ))
                        }
                    }
                }
                invisible(NULL)
            },

            # Resolve whether a paired (McNemar) analysis is valid BEFORE the summary
            # narrative is generated. An invalid paired design stops analysis.
            .resolvePairedOverride = function(data) {
                if (!isTRUE(private$.option("paired")))
                    return(invisible(NULL))

                for (dep_var in self$options$dep) {
                    if (is.null(dep_var))
                        next
                    if (identical(private$.option("typestatistics"), "bayes")) {
                        # statsExpressions ignores `paired` for type = "bayes", so do not
                        # block Bayesian runs with McNemar 2x2 / n >= 10 restrictions.
                        private$.addNotice("WARNING", .("Pairing not used by the Bayesian analysis"), sprintf(
                            .("The Bayesian contingency analysis has no paired version: for '%s' the chart shows a Bayes factor for independence of the two variables, not a test of change between the paired measurements. Choose the frequentist type of statistic for McNemar's test."),
                            dep_var))
                        next
                    }
                    paired_valid <- private$.validatePairedData(data, dep_var)
                    if (!paired_valid$valid) {
                        jmvcore::reject(paired_valid$message)
                    } else {
                        # release 1.2.1 [LOW]: a reminder for valid data, not a warning.
                        private$.addNotice("INFO", .("Paired Data Assumption"), paired_valid$message)
                        # How much information the discordant pairs carry, not a validity
                        # cut-off: Fagerland et al. (2013) recommend the asymptotic test
                        # ggbarstats shows and advise against the exact binomial in any
                        # situation. With m pairs the statistic is at most m, so its
                        # smallest p is P(chi2(1) > m): m <= 3 cannot reach 0.05.
                        m <- paired_valid$discordant
                        if (stats::pchisq(m, df = 1, lower.tail = FALSE) >= 0.05)
                            private$.addNotice("WARNING", .("Too few discordant pairs to reach p < 0.05"),
                                if (m == 1) {
                                    sprintf(
                                        .("Only 1 discordant pair (%d vs %d) for '%s': McNemar's test cannot reach p < 0.05 whatever their split, so its non-significant result says nothing about whether the proportions changed."),
                                        paired_valid$b, paired_valid$c, dep_var)
                                } else {
                                    sprintf(
                                        .("Only %d discordant pairs (%d vs %d) for '%s': McNemar's test cannot reach p < 0.05 whatever their split, so its non-significant result says nothing about whether the proportions changed."),
                                        m, paired_valid$b, paired_valid$c, dep_var)
                                })
                        else if (m < 10)
                            private$.addNotice("INFO", .("Few discordant pairs"), sprintf(
                                .("Only %d discordant pairs (%d vs %d) for '%s', so McNemar's test has little power here; a non-significant result does not show that the proportions are the same."),
                                m, paired_valid$b, paired_valid$c, dep_var))

                        # Check split-by (grvar) strata for paired validity / discordant counts
                        if (isTRUE(private$.option("resultssubtitle")) &&
                            !is.null(self$options$grvar) && self$options$grvar %in% names(data)) {
                            strata <- split(data, data[[self$options$grvar]], drop = TRUE)
                            checks <- lapply(strata, function(st_df) {
                                observed <- private$.splitAssociationData(st_df, dep_var, paired = TRUE)
                                private$.validatePairedData(observed, dep_var)
                            })
                            invalid <- Filter(function(check) !isTRUE(check$valid), checks)
                            if (length(invalid) > 0L) {
                                details <- vapply(names(invalid), function(panel) {
                                    paste0(htmltools::htmlEscape(panel), ": ", invalid[[panel]]$message)
                                }, character(1))
                                private$.addNotice("WARNING", .("McNemar test omitted in split panels"),
                                    .fmt(.("Outcome '{outcome}'. {details}"),
                                         outcome = htmltools::htmlEscape(dep_var),
                                         details = paste(details, collapse = " ")))
                            }
                            problem_strata <- names(Filter(function(check) {
                                isTRUE(check$valid) && check$discordant < 10
                            }, checks))
                            if (length(problem_strata) > 0) {
                                private$.addNotice("WARNING", .("Subgroup Paired Data Limitation"), sprintf(
                                    .("Variable '%s' vs '%s' stratified by '%s': subgroup(s) %s have fewer than 10 discordant pairs, limiting McNemar test power in those split-by panels."),
                                    dep_var, self$options$group, self$options$grvar, paste(problem_strata, collapse = ", ")
                                ))
                            }
                        }
                    }
                }
                invisible(NULL)
            },

            .prepareData = function() {
                mydata <- self$data

                # ggstatsplot drops rows with a missing value in any analyzed variable
                # itself; doing it here keeps every reported count equal to what is
                # tested. The number of dropped rows is reported as a notice from .run().
                private$.checkpoint(flush = FALSE)
                relevant_vars <- unique(c(self$options$dep, self$options$group,
                                          self$options$grvar, self$options$counts))
                relevant_vars <- relevant_vars[!vapply(relevant_vars, is.null, logical(1))]
                relevant_vars <- relevant_vars[relevant_vars %in% names(mydata)]

                cat_vars <- setdiff(relevant_vars, self$options$counts)
                for (v in cat_vars) {
                    if (is.factor(mydata[[v]]) && any(is.na(levels(mydata[[v]])))) {
                        lvls <- levels(mydata[[v]])
                        mydata[[v]] <- factor(as.character(mydata[[v]]),
                                              levels = lvls[!is.na(lvls)],
                                              ordered = is.ordered(mydata[[v]]))
                    }
                }

                mydata <- mydata[complete.cases(mydata[relevant_vars]), , drop = FALSE]
                n_na_dropped <- nrow(self$data) - nrow(mydata)

                # A literal empty level is a distinct category. Keep its rows and
                # give it a unique label for split-list indexing and panel titles.
                split_var <- self$options$grvar
                if (!is.null(split_var) && any(as.character(mydata[[split_var]]) == "")) {
                    values <- as.factor(mydata[[split_var]])
                    labels <- levels(values)
                    labels[labels == ""] <- utils::tail(
                        make.unique(c(labels, .("(Blank)")), sep = " "), 1L)
                    levels(values) <- labels
                    mydata[[split_var]] <- values
                }

                if (nrow(mydata) == 0) {
                    jmvcore::reject(.("No complete data rows available: every row has a missing value in at least one selected variable."))
                }

                if (!is.null(self$options$counts) && self$options$counts %in% names(mydata)) {
                    if (sum(mydata[[self$options$counts]], na.rm = TRUE) <= 0) {
                        jmvcore::reject(.("Counts variable '{var}' sums to zero - there are no observations to analyze."),
                                        var = self$options$counts)
                    }
                }

                is_paired_freq <- isTRUE(private$.option("paired")) &&
                    !identical(private$.option("typestatistics"), "bayes")
                if (is_paired_freq && !is.null(self$options$counts) && self$options$counts %in% names(mydata) &&
                    !is.null(self$options$group) && self$options$group %in% names(mydata) &&
                    length(self$options$dep) == 1L && self$options$dep %in% names(mydata)) {
                    wt_p <- mydata[[self$options$counts]]
                    d_v <- self$options$dep
                    g_v <- self$options$group
                    active_dep <- names(which(tapply(wt_p, as.character(mydata[[d_v]]), sum, na.rm = TRUE) > 0))
                    active_grp <- names(which(tapply(wt_p, as.character(mydata[[g_v]]), sum, na.rm = TRUE) > 0))
                    active_all <- union(active_dep, active_grp)
                    mydata <- mydata[as.character(mydata[[d_v]]) %in% active_all &
                                     as.character(mydata[[g_v]]) %in% active_all, , drop = FALSE]
                    if (is.factor(mydata[[d_v]])) mydata[[d_v]] <- droplevels(mydata[[d_v]])
                    if (is.factor(mydata[[g_v]])) mydata[[g_v]] <- droplevels(mydata[[g_v]])
                }
                for (v in cat_vars) {
                    if (!is_paired_freq && !is.null(self$options$counts) && self$options$counts %in% names(mydata)) {
                        wt_sums <- tapply(mydata[[self$options$counts]], mydata[[v]], sum, na.rm = TRUE)
                        pos_lvls <- names(wt_sums[!is.na(wt_sums) & wt_sums > 0])
                        mydata <- mydata[as.character(mydata[[v]]) %in% pos_lvls, , drop = FALSE]
                    }
                    if (!is_paired_freq && is.factor(mydata[[v]])) {
                        mydata[[v]] <- droplevels(mydata[[v]])
                    }
                }

                private$.validateStatisticalRequirements(self$options$dep, self$options$group, mydata)
                attr(mydata, "n_na_dropped") <- n_na_dropped

                return(mydata)
            },

            # CRITICAL SAFETY METHOD: Validate data is appropriate for paired/McNemar test
            .validatePairedData = function(data, dep_var) {
                # McNemar's test requires:
                # 1. A 2\u00d72 contingency table
                # 2. Paired/matched observations

                if (is.null(self$options$group) || is.null(dep_var)) {
                    return(list(
                        valid = FALSE,
                        message = .("Paired analysis requires both dependent variable and grouping variable.")
                    ))
                }

                # Check if it's a 2\u00d72 table (with aligned levels when categories match)
                cross_table <- private$.getWeightedTable(data, dep_var, self$options$group)

                if (!all(dim(cross_table) == c(2, 2))) {
                    return(list(
                        valid = FALSE,
                        message = sprintf(
                            .("McNemar test requires a 2\u00d72 table. Your data has %d\u00d7%d levels. Use an analysis for paired categorical outcomes with these categories."),
                            nrow(cross_table), ncol(cross_table)
                        )
                    ))
                }

                # The diagonal is "same answer twice" only when rows and columns carry the
                # same two labels in the same order. With different labels (e.g. No/Yes
                # against Positive/Negative) the pairing is positional, so concordant
                # pairs can be counted as discordant and McNemar's p is silently wrong.
                # jjpiestats already refuses this; do the same here.
                if (!setequal(rownames(cross_table), colnames(cross_table))) {
                    return(list(
                        valid = FALSE,
                        message = sprintf(
                            .("McNemar's test needs both paired variables coded with the same two categories, so that the table diagonal holds the pairs with the same result on both occasions. Found '%s' (%s) and '%s' (%s). Recode one variable so both use the same labels."),
                            dep_var, paste(rownames(cross_table), collapse = "/"),
                            self$options$group, paste(colnames(cross_table), collapse = "/")
                        )
                    ))
                }

                # McNemar's statistic uses only the discordant pairs (off-diagonal cells).
                discordant <- cross_table[1, 2] + cross_table[2, 1]
                if (discordant == 0) {
                    return(list(
                        valid = FALSE,
                        message = .("No discordant pairs: every pair has the same outcome under both conditions, so McNemar's test cannot be computed. Report the agreement instead.")
                    ))
                }

                # Fagerland et al. (2013) evaluated McNemar's tests on 10 to 100 pairs, so
                # below 10 there is no evidence the test keeps its error rate. Do not
                # suggest the exact binomial test: they advise against it in any situation.
                total_n <- sum(cross_table)
                if (total_n < 10) {
                    return(list(
                        valid = FALSE,
                        message = sprintf(
                            .("Only %d paired observations are available. McNemar's test is not run for fewer than 10 pairs: the evidence that it keeps its error rate (Fagerland et al. 2013) starts at 10 pairs, and with fewer it has almost no power. Collect more data; do not replace a paired analysis with an independent-samples Fisher test."),
                            total_n
                        )
                    ))
                }

                # WARNING: We cannot validate actual pairing structure without a subject ID
                # This is a limitation - user must ensure data is properly paired
                return(list(
                    valid = TRUE,
                    discordant = discordant,
                    b = cross_table[1, 2], c = cross_table[2, 1],
                    message = .("Data structure compatible with McNemar test. Ensure observations are actually paired (e.g., before/after, matched cases/controls). If data is independent, disable paired option.")
                ))
            },

            .callGGBarStats = function(args_list, dep_var) {
                grp_var <- self$options$group
                cnt_var <- self$options$counts
                cols <- c(dep_var, grp_var, if (!is.null(cnt_var) && nzchar(cnt_var)) cnt_var)
                al <- .aliasReservedCols(args_list$data, cols)
                args_list$data <- al$data
                x_nm <- al$map[[dep_var]]
                y_nm <- al$map[[grp_var]]
                args_list$x <- rlang::sym(x_nm)
                args_list$y <- rlang::sym(y_nm)
                if (!identical(x_nm, dep_var) && is.null(args_list$legend.title)) {
                    args_list$legend.title <- dep_var
                }
                if (!identical(y_nm, grp_var) && is.null(args_list$xlab)) {
                    args_list$xlab <- grp_var
                }
                if (!is.null(cnt_var) && nzchar(cnt_var) && cnt_var %in% names(al$map)) {
                    args_list$counts <- rlang::sym(al$map[[cnt_var]])
                }
                private$.nearCutoffPlot(do.call(ggstatsplot::ggbarstats, args_list),
                                        args_list$digits %||% 2L)
            },

            .createGroupedBarPlot = function(args, dep_var) {
                group_var <- self$options$group
                paired <- isTRUE(args$paired) && !identical(args$type, "bayes")
                outcome_levels <- levels(droplevels(as.factor(args$data[[dep_var]])))
                strata <- split(args$data, args$data[[self$options$grvar]], drop = TRUE)
                plots <- lapply(names(strata), function(panel) {
                    private$.checkpoint()
                    observed <- private$.splitAssociationData(strata[[panel]], dep_var, paired)
                    if (nrow(observed) == 0L)
                        return(NULL)
                    panel_args <- args
                    panel_args$data <- observed
                    panel_args$title <- panel
                    can_test <- if (paired) {
                        isTRUE(private$.validatePairedData(observed, dep_var)$valid)
                    } else {
                        nlevels(as.factor(observed[[dep_var]])) >= 2L &&
                            nlevels(as.factor(observed[[group_var]])) >= 2L
                    }
                    # release 1.2.1 [MEDIUM]: a sparse 2x2 panel showed the uncorrected Pearson
                    # chi-squared (p = 0.01 where Fisher gives 0.027). Swap in Fisher's exact test
                    # per panel, as the main chart and jjpiestats' split panels already do.
                    exact_sub <- if (isTRUE(args$results.subtitle) && can_test)
                        private$.exactSubtitle(observed, dep_var) else NULL
                    panel_args$results.subtitle <- isTRUE(args$results.subtitle) && can_test &&
                        (is.null(exact_sub) || isTRUE(args$bf.message))
                    with_exact <- function(plot) {
                        if (is.null(exact_sub)) plot else plot + ggplot2::labs(subtitle = exact_sub)
                    }

                    if (all(outcome_levels %in% levels(observed[[dep_var]])))
                        return(with_exact(private$.callGGBarStats(panel_args, dep_var)))

                    # Whole-analysis levels keep colors consistent and define the scope
                    # of both default and supplied goodness-of-fit nulls. They must not
                    # add zero-marginal categories to the association test.
                    display_args <- panel_args
                    display_args$data[[dep_var]] <- factor(observed[[dep_var]], levels = outcome_levels)
                    display_args$results.subtitle <- FALSE
                    plot <- private$.callGGBarStats(display_args, dep_var)
                    if (panel_args$results.subtitle) {
                        panel_args["ratio"] <- list(NULL)
                        panel_args$proportion.test <- FALSE
                        omnibus <- private$.callGGBarStats(panel_args, dep_var)
                        plot <- plot + ggplot2::labs(subtitle = omnibus$labels$subtitle,
                                                    caption = omnibus$labels$caption)
                        for (field in c("subtitle_df", "caption_df", "mpc_df")) {
                            val <- .jjGetPlotStat(omnibus, field)
                            if (!is.null(val)) .jjSetPlotStat(plot, field, val)
                        }
                    }
                    with_exact(plot)
                })
                ggstatsplot::combine_plots(plotlist = Filter(Negate(is.null), plots))
            },

            .createBarPlot = function(data, dep_var, ggtheme, grouped = FALSE, progress_label = NULL) {
                # Progress indicator
                if (!is.null(progress_label)) {
                    private$.checkpoint()
                }

                if (isTRUE(private$.option("paired"))) {
                    data <- private$.alignPairedLevels(data, dep_var, self$options$group)
                }

                # Data-quality notices (sparse 2x2, low expected counts, zero cells) are
                # raised once per run in .emitDataQualityNotices(), not here at render time.

                # WEIGHTED DATA HANDLING:
                # ggstatsplot::ggbarstats supports a 'counts' parameter for aggregated data.
                # When counts is specified, ggstatsplot will properly weight the statistical tests.
                # We pass the counts column directly to ggbarstats (see base_args below).
                #
                # IMPORTANT: Our summary statistics (.generateSummary, .checkStatisticalAssumptions,
                # .generateCopyReadyReport) now use weighted counts via helper functions to ensure
                # reported sample sizes match what ggstatsplot analyzes.

                # Expected proportions. The decision is computed by a pure helper so
                # .run() can render the accompanying notice - a notice raised here
                # would be written during .plot() and silently discarded.
                ratio_vec <- private$.computeRatioDecision(data, dep_var)$ratio

                # Swap in Fisher's exact test when the chi-squared on the subtitle
                # would be invalid. Split panels test their own table in .createGroupedBarPlot().
                want_subtitle <- if (!is.null(private$.option("resultssubtitle")))
                    private$.option("resultssubtitle") else TRUE
                exact_sub <- if (!grouped && isTRUE(want_subtitle))
                    private$.exactSubtitle(data, dep_var) else NULL

                # Resolve palette with capacity check so dep with >8 levels never crashes
                # RColorBrewer::Dark2 / Set2 (max 8) or Paired (max 12).
                n_cats <- length(unique(as.character(stats::na.omit(data[[dep_var]]))))
                req_pal <- self$options$palette %||% "Dark2"
                pal_cap <- switch(req_pal, Dark2 = 8L, Set2 = 8L, Paired = 12L, gdoc = 24L, 8L)
                resolved_pal <- if (n_cats <= pal_cap) {
                    if (identical(req_pal, "gdoc")) "ggthemes::gdoc" else paste0("RColorBrewer::", req_pal)
                } else if (n_cats <= 20L) {
                    "ggthemes::Tableau_20"
                } else {
                    "Polychrome::palette36"
                }

                # Base arguments for ggstatsplot functions with performance optimizations
                base_args <- list(
                    data = data,
                    x = rlang::sym(dep_var),
                    y = rlang::sym(self$options$group),
                    counts = if (!is.null(self$options$counts)) rlang::sym(self$options$counts) else NULL,
                    type = private$.option("typestatistics"),
                    paired = if (!is.null(private$.option("paired"))) private$.option("paired") else FALSE,
                    results.subtitle = want_subtitle && (is.null(exact_sub) || isTRUE(self$options$bfmessage)),
                    label = if (!is.null(self$options$label)) self$options$label else "percentage",
                    digits = if (!is.null(self$options$digits)) self$options$digits else 2L,
                    digits.perc = if (!is.null(self$options$digitsperc)) self$options$digitsperc else 0L,
                    proportion.test = if (!is.null(private$.option("proportiontest"))) private$.option("proportiontest") else TRUE,
                    bf.message = if (!is.null(self$options$bfmessage)) self$options$bfmessage else FALSE,
                    conf.level = if (!is.null(self$options$conflevel)) self$options$conflevel else 0.95,
                    ratio = ratio_vec,
                    # ggstatsplot >= 1.0.0 wants "package::palette"; a bare name is ignored
                    # with a warning and silently falls back to ggthemes::gdoc.
                    palette = resolved_pal
                    # NOTE: 'messages' was removed from ggbarstats/grouped_ggbarstats in
                    # recent ggstatsplot; it is no longer forwarded (was previously absorbed
                    # by ... and had no effect).
                )
                
                # Enhanced error handling with context preservation
                tryCatch({
                    if (grouped) {
                        base_args$ggtheme <- private$.selectTheme(ggtheme)
                        return(private$.createGroupedBarPlot(base_args, dep_var))
                    } else {
                        # Standard bar chart
                        # Checkpoint before expensive ggbarstats call
                        private$.checkpoint()
                        plot <- private$.callGGBarStats(base_args, dep_var)
                        if (!is.null(exact_sub))
                            plot <- plot + ggplot2::labs(subtitle = exact_sub)
                        return(plot + private$.selectTheme(ggtheme))
                    }
                }, error = function(e) {
                    # Preserve original error context with enhanced information
                    if (identical(e$code, "restart")) stop(e)
                    original_error <- conditionMessage(e)
                    context_info <- .fmt(
                        .("Variable: {var}, Groups: {groups}, N: {n}"),
                        var = dep_var,
                        groups = length(unique(data[[self$options$group]])),
                        n = nrow(data))
                    if (grouped)
                        context_info <- paste0(context_info, ", ",
                                               .fmt(.("Split by: {split}"), split = self$options$grvar))

                    jmvcore::reject(.fmt(.("Bar chart creation failed for {var}. Context: {context}. Original error: {error}"),
                              var = dep_var,
                              context = context_info,
                              error = original_error))
                })
            },

            .createMultiplePlots = function(data, dep_vars, ggtheme, grouped = FALSE) {
                # Progress indicator for multiple plots
                private$.checkpoint()
                
                # More memory-efficient symbol creation
                dep_symbols <- purrr::map(dep_vars, ~ rlang::sym(.x))
                
                # Create plots with progress tracking
                plotlist <- purrr::imap(dep_symbols, ~ {
                    progress_label <- paste0("plot ", .y, "/", length(dep_symbols), " (", dep_vars[.y], ")")
                    private$.createBarPlot(
                        data = data, 
                        dep_var = dep_vars[.y], 
                        ggtheme = ggtheme, 
                        grouped = grouped,
                        progress_label = progress_label
                    )
                })
                
                # Checkpoint before expensive plot combination
                private$.checkpoint()
                # Combine plots with improved spacing
                return(ggstatsplot::combine_plots(
                    plotlist = plotlist,
                    plotgrid.args = list(
                        ncol = 1,
                        heights = rep(1, length(plotlist))
                    ),
                    annotation.args = list(
                        tag_levels = "A"
                    )
                ))
            }

            ,
            .clearAnalysisText = function() {
                # HTML clients skip an empty string. Send an explicit empty element.
                for (id in c("summary", "assumptions", "interpretation", "report", "todo"))
                    self$results[[id]]$setContent("<div></div>")
            },

            # run ----
            .run = function() {
                private$.gofWarnings <- NULL
                # Reset per-run state so notices do not accumulate across successive
                # runs / plot resizes.
                private$.noticeList <- list()
                configured <- !is.null(self$options$dep) && !is.null(self$options$group)

                # library-audit 2026-12-29 meddecide [MEDIUM] DONE: every reject() comes before the first
                #   write, so a refused run leaves the previous results for jamovi to grey (guide section 5).
                if (configured) {
                    private$.checking <- TRUE
                    # Basic data check
                    if (nrow(self$data) == 0) {
                        jmvcore::reject(.("Dataset is empty. Please ensure your data contains observations."))
                    }

                    # Checkpoint before data validation and preparation
                    private$.checkpoint(flush = FALSE)
                    # Use cached data validation and preparation
                    start_time <- Sys.time()
                    prepared_data <- private$.getCachedData()
                    prep_time <- round(difftime(Sys.time(), start_time, units = "secs"), 2)

                    # Emit data-quality notices (visible in the GUI) and resolve the
                    # paired override BEFORE the summary narrative is generated so the
                    # reported test matches what the plot will actually run.
                    private$.emitDataQualityNotices(prepared_data)
                    private$.resolvePairedOverride(prepared_data)
                }
                private$.checking <- FALSE

                private$.clearAnalysisText()
                private$.renderNotices()

                # Always generate About content
                private$.generateAboutContent()

                # Initial Message ----
                if (!configured) {

                    todo <- paste0(
                        "<div style='padding: 15px; background-color: rgba(33, 144, 255, 0.11); border-left: 4px solid #0066cc; margin: 10px 0; color: inherit;'>",
                        "<h4 style='color: #0066cc; margin-top: 0;'> ", .("Getting Started"), "</h4>",
                        "<p><strong>", .("Step 1:"), "</strong> ", .("Select your <strong>Outcome Variable</strong> (what you want to analyze)"), "</p>",
                        "<p><strong>", .("Step 2:"), "</strong> ", .("Choose a <strong>Group Variable</strong> (what you want to compare)"), "</p>",
                        "<p><strong>", .("Step 3:"), "</strong> ", .("Pick a <strong>Clinical Analysis Preset</strong> for scenario-specific interpretation:"), "</p>",
                        "<ul style='margin-left: 20px;'>",
                        "<li> <strong>", .("Diagnostic Test:"), "</strong> ", .("Association between a test result and a reference outcome (sensitivity and specificity are not computed here)"), "</li>",
                        "<li> <strong>", .("Treatment Response:"), "</strong> ", .("Compare response rates across treatments"), "</li>",
                        "<li> <strong>", .("Biomarker Expression:"), "</strong> ", .("Analyze expression patterns"), "</li>",
                        "<li> <strong>", .("Risk Factor Analysis:"), "</strong> ", .("Examine risk factor relationships"), "</li>",
                        "</ul>",
                        "<p><strong>", .("Step 4:"), "</strong> ", .("Review results and clinical interpretations"), "</p>",
                        "<hr>",
                        "<p><small> <strong>", .("Documentation:"), "</strong> <a href='https://www.indrapatil.com/ggstatsplot/reference/ggbarstats.html' target='_blank'>ggbarstats</a> | ",
                        "<a href='https://www.indrapatil.com/ggstatsplot/reference/grouped_ggbarstats.html' target='_blank'>grouped_ggbarstats</a></small></p>",
                        "</div>"
                    )

                    self$results$todo$setContent(todo)
                    return()

                } else {
                    tryCatch({
                        n_na_attr <- attr(prepared_data, "n_na_dropped")
                        n_dropped <- if (!is.null(n_na_attr)) as.integer(n_na_attr) else (nrow(self$data) - nrow(prepared_data))
                        n_effective <- private$.getEffectiveSampleSize(prepared_data)

                        # Checkpoint before performance calculations
                        private$.checkpoint(flush = FALSE)
                        # Performance warnings
                        perf_warning <- ""
                        if (private$.option("typestatistics") == "bayes") {
                            perf_warning <- paste0(perf_warning,
                                "<br> <b>", .("Performance Note:"), "</b> ",
                                .("Bayesian analysis is computationally intensive."), "<br>")
                        }
                        
                        # Additional info about analysis settings
                        analysis_info <- ""
                        if (isTRUE(private$.option("paired")) &&
                            !identical(private$.option("typestatistics"), "bayes")) {
                            analysis_info <- paste0(analysis_info, "<br>\u2022 ", .("Using paired/repeated measures design (McNemar's test)"))
                        }
                        if (!is.null(self$options$counts)) {
                            analysis_info <- paste0(analysis_info, "<br>\u2022 ",
                                .fmt(.("Using counts variable: {var}"), var = htmltools::htmlEscape(self$options$counts)))
                        }
                        if (!is.null(self$options$ratio) && nchar(trimws(self$options$ratio)) > 0 &&
                            private$.ratioUsed()) {
                            analysis_info <- paste0(analysis_info, "<br>\u2022 ",
                                .fmt(.("Expected proportions: {ratio}"), ratio = htmltools::htmlEscape(self$options$ratio)))
                        }
                        if (self$options$label != "percentage") {
                            analysis_info <- paste0(analysis_info, "<br>\u2022 ",
                                # module audit 2026-12-07 [LOW] (C8): show the option label, not its code.
                                .fmt(.("Label display: {label}"), label = switch(self$options$label,
                                    counts = .("Counts"), both = .("Both"), self$options$label)))
                        }

                        dep_esc <- htmltools::htmlEscape(paste(self$options$dep, collapse = ", "))
                        grp_esc <- htmltools::htmlEscape(self$options$group)
                        header_line <- if (!is.null(self$options$grvar)) {
                            .fmt(.("Bar chart analysis comparing {dep} by {group}, grouped by {grvar}."),
                                 dep = dep_esc, group = grp_esc,
                                 grvar = htmltools::htmlEscape(self$options$grvar))
                        } else {
                            .fmt(.("Bar chart analysis comparing {dep} by {group}."),
                                 dep = dep_esc, group = grp_esc)
                        }
                        prep_line <- if (n_dropped > 0) {
                            .fmt(.("Data prepared: {nEffective} observations ({nDropped} rows with missing values excluded)."),
                                 nEffective = n_effective, nDropped = n_dropped)
                        } else {
                            .fmt(.("Data prepared: {nEffective} observations."),
                                 nEffective = n_effective)
                        }
                        time_line <- if (prep_time > 0.1) {
                            paste0("<br>", .fmt(.("Preparation time: {time} seconds."), time = prep_time), "<br>")
                        } else ""

                        todo <- paste0(
                            "<br>", header_line, "<br>\n",
                            "<br>", prep_line, "<br>\n",
                            analysis_info, "\n",
                            perf_warning, "\n",
                            time_line, "\n",
                            "<hr>"
                        )
                        
                        self$results$todo$setContent(todo)

                        # Rows lost to missing values were only ever message()d, which
                        # jamovi does not show; say it where the reader is.
                        if (n_dropped > 0)
                            private$.addNotice("INFO", .("Rows with missing values excluded"), sprintf(
                                .("%d of %d rows had a missing value in a selected variable and were excluded; %d rows were analyzed."),
                                n_dropped, nrow(self$data), nrow(prepared_data)))

                        if (!is.null(self$options$grvar) &&
                            anyNA(self$data[[self$options$grvar]])) {
                            private$.addNotice("INFO", .("Pooled and split samples"), .fmt(
                                .("The pooled bar chart uses {n} observations. Rows with a missing Subgroup Analysis value are excluded from both pooled and split bars."),
                                n = n_effective))
                        }

                        # Multiplicity. ggbarstats' per-group proportion tests are never
                        # adjusted (p.adjust.method is forwarded into contingency_table(),
                        # whose `...` ignores it), and several outcomes/strata are several tests.
                        n_grp <- length(private$.getWeightedGroupCounts(prepared_data, self$options$group))
                        n_dep <- length(self$options$dep)
                        n_grvar <- if (!is.null(self$options$grvar) && self$options$grvar %in% names(prepared_data)) {
                            max(1L, length(unique(stats::na.omit(as.character(prepared_data[[self$options$grvar]])))))
                        } else {
                            1L
                        }
                        if (isTRUE(private$.option("proportiontest")) &&
                            !identical(private$.option("typestatistics"), "bayes") &&
                            n_grp > 1L) {
                            # The pooled chart remains visible after splitting. ggbarstats
                            # omits the tests in panels with only one observed group.
                            pooled <- n_grp * n_dep
                            by_panel <- 0L
                            split_var <- self$options$grvar
                            if (!is.null(split_var) && split_var %in% names(prepared_data)) {
                                present <- prepared_data
                                if (!is.null(self$options$counts))
                                    present <- present[present[[self$options$counts]] > 0, , drop = FALSE]
                                groups <- split(present[[self$options$group]], present[[split_var]], drop = TRUE)
                                sizes <- vapply(groups, function(x) length(unique(x)), integer(1))
                                by_panel <- sum(sizes[sizes > 1L]) * n_dep
                            }
                            prop_msg <- if (by_panel > 0L) {
                                sprintf(.("The bars show %d separate goodness-of-fit tests (%d pooled and %d across split panels). The p-values are unadjusted. Include both sets in the multiplicity adjustment if interpreting them together."),
                                        pooled + by_panel, pooled, by_panel)
                            } else {
                                sprintf(.("The bars show %d separate goodness-of-fit tests across groups and outcomes. The p-values are unadjusted for multiple testing."),
                                        pooled)
                            }
                            private$.addNotice("INFO", .("Proportion tests are unadjusted"), prop_msg)
                        }
                        if (isTRUE(private$.option("resultssubtitle")) && n_dep > 1)
                            private$.addNotice("INFO", .("Several outcomes tested"), sprintf(
                                .("%d outcome variables were selected for '%s'. Any omnibus tests shown are unadjusted for multiplicity across outcomes."),
                                n_dep, self$options$group))
                        if (isTRUE(private$.option("resultssubtitle")) && n_grvar > 1)
                            private$.addNotice("INFO", .("Multiplicity across subgroup panels"), sprintf(
                                .("The subgroup analysis has %d panels for '%s'. Any omnibus tests shown are unadjusted for multiplicity across panels."),
                                n_grvar, self$options$grvar))
                        if (isTRUE(self$options$addGGPubrBalloon) && n_dep > 1)
                            private$.addNotice("INFO", .("Balloon Plot Single Variable"), sprintf(
                                .("Balloon plot created for first variable only (%s). Multiple dependent variables not supported for balloon plots."),
                                self$options$dep[1]))

                        # Say so when the typed proportions were rescaled or dropped.
                        # Deduplicated: the same entry is checked once per dependent
                        # variable but the message is usually identical.
                        seen_ratio_msgs <- character()
                        for (dv in self$options$dep) {
                            decision <- private$.computeRatioDecision(prepared_data, dv)
                            if (private$.ratioUsed()) {
                                sparse <- .jjSparseGof(prepared_data, dv, self$options$group,
                                    self$options$grvar, self$options$counts, decision$ratio,
                                    within = TRUE)
                                if (!is.null(sparse)) {
                                    private$.gofWarnings <- c(private$.gofWarnings, sparse)
                                    private$.addNotice("STRONG_WARNING",
                                        .("Sparse goodness-of-fit expectations"), sparse)
                                }
                            }
                            n <- decision$notice
                            if (!is.null(n) && !(n[[3]] %in% seen_ratio_msgs)) {
                                seen_ratio_msgs <- c(seen_ratio_msgs, n[[3]])
                                private$.addNotice(n[[1]], n[[2]], n[[3]])
                            }
                        }

                        # Generate clinical interpretation panels.
                        # Each panel's visibility is governed by its own toggle in .r.yaml
                        # (showSummary / showAssumptions / showInterpretation); generate the
                        # content whenever that toggle is on so a visible panel is never left
                        # blank. showexplanations acts as a master switch enabling all panels.
                        if (isTRUE(self$options$showexplanations) || isTRUE(self$options$showSummary))
                            private$.generateSummary(prepared_data)
                        else
                            self$results$summary$setContent("")
                        if (isTRUE(self$options$showexplanations) || isTRUE(self$options$showAssumptions))
                            private$.checkStatisticalAssumptions(prepared_data)
                        else
                            self$results$assumptions$setContent("")
                        if (isTRUE(self$options$showexplanations) || isTRUE(self$options$showInterpretation))
                            private$.generateInterpretationGuide(prepared_data)
                        else
                            self$results$interpretation$setContent("")
                        if (isTRUE(self$options$showexplanations))
                            private$.generateCopyReadyReport(prepared_data)
                        else
                            self$results$report$setContent("")

                        # The preset does not identify the disease or positive category.
                        # Report only the observed category imbalance.
                        if (self$options$clinicalpreset == "diagnostic" &&
                            !is.null(self$options$dep) &&
                            length(self$options$dep) > 0) {

                            # Check binary outcomes using weighted counts where supplied.
                            tryCatch({
                                for (dv in self$options$dep) {
                                    dep_table <- private$.getWeightedGroupCounts(prepared_data, dv)

                                    if (length(dep_table) == 2 && sum(dep_table) > 0) {
                                        rare <- which.min(dep_table)
                                        total <- sum(dep_table)
                                        fraction <- dep_table[[rare]] / total
                                        if (fraction < 0.05) {
                                            private$.addNotice("STRONG_WARNING", .("Rare outcome category"), sprintf(
                                                .("'%s' in '%s': %s of %s observations (%.1f%%). This describes the analyzed sample. Estimating disease prevalence requires a defined reference standard and an appropriate study sample."),
                                                names(dep_table)[rare], dv, dep_table[[rare]], total,
                                                fraction * 100
                                            ))
                                        }
                                    }
                                }
                            }, error = function(e) {
                                # module audit 2026-12-07 [LOW]: say the check did not run.
                                private$.addNotice("WARNING", .("Rare-category check not run"),
                                    .fmt(.("The check for a rare outcome category could not be completed: {msg}"),
                                         msg = conditionMessage(e)))
                            })
                        }

                    }, error = function(e) {
                        # Reset cache on error and let jmvcore::reject() / jamovi present the error once
                        private$.cached_data <- NULL
                        private$.validation_passed <- FALSE
                        stop(e)
                    })
                    
                    # Add checkpoint for user feedback
                    private$.checkpoint()
                }
            }

            ,
            .seedUsedOnPlot = function(data, grouped = FALSE) {
                # ggbarstats samples (Bayesian subtitle, Bayes-factor caption) only inside its
                # results.subtitle branch; with the subtitle off nothing on the plot is random.
                # NULL counts as on, matching want_subtitle in .createBarPlot().
                if (isFALSE(private$.option("resultssubtitle")))
                    return(FALSE)
                type <- private$.option("typestatistics")
                if (statsSeedMatters(type, "contingency"))
                    return(TRUE)
                if (!captionSeedMatters(type, "contingency", 2L, self$options$bfmessage))
                    return(FALSE)
                if (isTRUE(private$.option("paired")))
                    return(FALSE)
                TRUE
            }

            ,
            .plot = function(image, ggtheme, theme, ...) {
                # The Bayesian contingency test samples its posterior, and a frequentist
                # run with the Bayes factor message draws one too: seed them and name it.
                withr::local_seed(self$options$seed)

                # Validation ----
                if (is.null(self$options$dep) || is.null(self$options$group))
                    return(FALSE)

                # Checkpoint before data retrieval
                private$.checkpoint(flush = FALSE)
                # Use cached data for performance
                tryCatch({
                    mydata <- private$.getCachedData()
                }, error = function(e) {
                    if (identical(e$code, "restart")) stop(e)
                    jmvcore::reject(.("Plot preparation failed: {err}"), err = conditionMessage(e))
                })

                dep <- self$options$dep

                # Single vs Multiple dependent variables using shared logic
                if (length(dep) == 1) {
                    plot <- private$.createBarPlot(
                        data = mydata, 
                        dep_var = dep, 
                        ggtheme = ggtheme, 
                        grouped = FALSE,
                        progress_label = "main plot"
                    )
                } else {
                    plot <- private$.createMultiplePlots(
                        data = mydata, 
                        dep_vars = dep, 
                        ggtheme = ggtheme, 
                        grouped = FALSE
                    )
                }

                if (private$.seedUsedOnPlot(mydata, grouped = FALSE))
                    plot <- addSeedCaption(plot, self, self$options$seed)

                # Print Plot ----
                print(plot)
                TRUE
            }


            ,

            .plot2 = function(image, ggtheme, theme, ...) {
                # The Bayesian contingency test samples its posterior, and a frequentist
                # run with the Bayes factor message draws one too: seed them and name it.
                withr::local_seed(self$options$seed)

                # Validation ----
                if (is.null(self$options$dep) || is.null(self$options$group) || is.null(self$options$grvar))
                    return(FALSE)

                # Checkpoint before data retrieval
                private$.checkpoint(flush = FALSE)
                # Use cached data for performance  
                tryCatch({
                    mydata <- private$.getCachedData()
                }, error = function(e) {
                    if (identical(e$code, "restart")) stop(e)
                    jmvcore::reject(.("Grouped plot preparation failed: {err}"), err = conditionMessage(e))
                })

                dep <- self$options$dep

                # Single vs Multiple dependent variables using shared logic (grouped)
                if (length(dep) == 1) {
                    plot2 <- private$.createBarPlot(
                        data = mydata, 
                        dep_var = dep, 
                        ggtheme = ggtheme, 
                        grouped = TRUE,
                        progress_label = "grouped plot"
                    )
                } else {
                    plot2 <- private$.createMultiplePlots(
                        data = mydata, 
                        dep_vars = dep, 
                        ggtheme = ggtheme, 
                        grouped = TRUE
                    )
                }

                if (private$.seedUsedOnPlot(mydata, grouped = TRUE))
                    plot2 <- addSeedCaption(plot2, self, self$options$seed)

                # Print Plot ----
                print(plot2)
                TRUE
            }

            ,
            .plotBalloon = function(image, ...) {
                if (!self$options$addGGPubrBalloon)
                    return(FALSE)

                if (is.null(self$options$dep) || is.null(self$options$group))
                    return(FALSE)

                # Use validated/cached data so the balloon plot respects the same
                # excl / NA-handling and validation applied to the main plots.
                tryCatch({
                    mydata <- private$.getCachedData()
                }, error = function(e) {
                    if (identical(e$code, "restart")) stop(e)
                    jmvcore::reject(.("Balloon plot preparation failed: {err}"), err = conditionMessage(e))
                })
                dep <- self$options$dep
                group <- self$options$group

                # Balloon plot only works with a single dependent variable; the
                # accompanying INFO notice is emitted in .run().
                if (length(dep) > 1) {
                    dep <- dep[1]
                }

                if (isTRUE(private$.option("paired"))) {
                    mydata <- private$.alignPairedLevels(mydata, dep, group)
                }

                grvar <- self$options$grvar
                has_grvar <- !is.null(grvar) && grvar %in% names(mydata)

                # Create contingency table (stratified by grvar when provided)
                if (has_grvar) {
                    if (!is.null(self$options$counts) && self$options$counts %in% names(mydata)) {
                        formula_str <- paste0(jmvcore::composeTerm(self$options$counts),
                                              " ~ ", jmvcore::composeTerm(dep),
                                              " + ", jmvcore::composeTerm(group),
                                              " + ", jmvcore::composeTerm(grvar))
                        cont_table <- xtabs(jmvcore::asFormula(formula_str), data = mydata)
                    } else {
                        cont_table <- table(mydata[[dep]], mydata[[group]], mydata[[grvar]])
                    }
                    cont_df <- as.data.frame(cont_table)
                    names(cont_df) <- c("Row", "Column", "Subgroup", "Freq")
                    plot <- ggpubr::ggballoonplot(
                        cont_df,
                        x = "Column",
                        y = "Row",
                        size = "Freq",
                        fill = "Freq",
                        facet.by = "Subgroup",
                        ggtheme = ggpubr::theme_pubr()
                    )
                } else {
                    if (!is.null(self$options$counts) && self$options$counts %in% names(mydata)) {
                        formula_str <- paste0(jmvcore::composeTerm(self$options$counts),
                                              " ~ ", jmvcore::composeTerm(dep),
                                              " + ", jmvcore::composeTerm(group))
                        cont_table <- xtabs(jmvcore::asFormula(formula_str), data = mydata)
                    } else {
                        cont_table <- table(mydata[[dep]], mydata[[group]])
                    }
                    cont_df <- as.data.frame(cont_table)
                    names(cont_df) <- c("Row", "Column", "Freq")
                    plot <- ggpubr::ggballoonplot(
                        cont_df,
                        x = "Column",
                        y = "Row",
                        size = "Freq",
                        fill = "Freq",
                        ggtheme = ggpubr::theme_pubr()
                    )
                }

                # Add gradient color based on palette
                if (self$options$ggpubrBalloonPalette == "jco") {
                    plot <- plot + ggplot2::scale_fill_gradient(low = "#FFFFFF", high = "#0073C2FF")
                } else if (self$options$ggpubrBalloonPalette == "lancet") {
                    plot <- plot + ggplot2::scale_fill_gradient(low = "#FFFFFF", high = "#00468BFF")
                } else {
                    plot <- plot + ggplot2::scale_fill_gradient(low = "#FFFFFF", high = "#999999")
                }

                print(plot)
                TRUE
            }

        ), # End of private list
        public = list(
            #' @description
            #' Generate R source code for Bar Chart Statistics analysis
            #' @return Character string with R syntax for reproducible analysis
            asSource = function() {
                dep <- self$options$dep
                group <- self$options$group

                if (is.null(dep) || is.null(group))
                    return("")

                # Build the argument list in option-declaration order.
                #
                # Every variable-name option (single OptionVariable or multi-variable
                # OptionVariables) is emitted as a deparse()'d string literal. deparse()
                # produces valid, fully-escaped R for names containing spaces, quotes or
                # backslashes (e.g. `Tumor Grade`); jmvcore's default sourcify would emit
                # some of these as bare, unquoted symbols and yield invalid syntax.
                # Detecting the option by CLASS (not by name) means any variable option
                # added later is escaped automatically.
                #
                # Variables are NOT re-emitted through private$.asArgs() - doing so
                # previously duplicated them in the generated syntax (the "double
                # variables" bug). All non-variable options keep jmvcore's per-option
                # sourcify so formatting stays consistent with jamovi.
                args <- character(0)
                for (option in private$.options$options) {
                    if (option$name == "data")
                        next
                    if (inherits(option, "OptionVariable") || inherits(option, "OptionVariables")) {
                        val <- option$value
                        if (!is.null(val) && length(val) > 0)
                            args <- c(args, paste0(option$name, " = ",
                                                   paste0(deparse(val), collapse = "")))
                    } else if (inherits(option, "OptionString")) {
                        val <- option$value
                        if (!is.null(val) && nzchar(val) && !identical(val, option$default))
                            args <- c(args, paste0(option$name, " = ",
                                                   paste0(deparse(val), collapse = "")))
                    } else {
                        as <- private$.sourcifyOption(option)
                        if (!identical(as, ""))
                            args <- c(args, as)
                    }
                }

                # Get package name dynamically
                pkg_name <- utils::packageName()
                if (is.null(pkg_name)) pkg_name <- "ClinicoPath"  # fallback

                # Build complete function call
                paste0(pkg_name, "::jjbarstats(\n    data = data,\n    ",
                       paste(args, collapse = ",\n    "), ")")
            }
        ) # End of public list
    )
