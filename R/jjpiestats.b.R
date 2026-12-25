#' @title Pie Charts
#' @importFrom R6 R6Class
#' @importFrom jmvcore .
#' @importFrom digest digest
#' @importFrom rlang sym
#' @importFrom glue glue
#'
#' @return An \code{R6} class generator object for the \code{jjpiestatsClass} backend; used internally by the jamovi analysis wrapper and not called directly.

jjpiestatsClass <- if (requireNamespace('jmvcore')) R6::R6Class(
    "jjpiestatsClass",
    inherit = jjpiestatsBase,
    private = list(

        # Cache for processed data and options to avoid redundant computation
        .processedData = NULL,
        .data_hash = NULL,
        .validation_passed = FALSE,
        .plotTheme = NULL,
        .droppedInfo = NULL,

        # library-audit 2026-12-05 jjstatsplot [MEDIUM] DONE: emit notices via shared native jmvcore::Notice helper (guide §13)
        .noticeList = list(),
        .gofWarning = NULL,

        .addNotice = function(type, title, content) {
            # De-duplicate: render functions may re-run without .run() (e.g. on a
            # plot resize), which would otherwise append the same notice again.
            already <- vapply(private$.noticeList, function(n) {
                identical(n$type, type) &&
                    identical(n$title, title) &&
                    identical(n$content, content)
            }, logical(1))
            if (!any(already)) {
                private$.noticeList[[length(private$.noticeList) + 1]] <- list(
                    type = type,
                    title = title,
                    content = content
                )
            }
            # Render immediately so early-return validation aborts still display the notice
            private$.renderNotices()
        },

        .renderNotices = function() {
            .renderNativeNotices(self, private$.noticeList)
        },

        # init ----

        .init = function() {

            self$results$plot1$setSize(650, 450)
            if (isTRUE(self$options$paired)) {
                self$results$plot1$setVisible(FALSE)
            }

            self$results$plot2$setSize(650, 450)


            if (!is.null(self$options$grvar) && nzchar(self$options$grvar)) {
                if (is.null(self$options$group) || !nzchar(self$options$group)) {
                    if (!is.null(self$options$dep) && nzchar(self$options$dep)) {
                        self$results$plot4$setTitle(
                            .fmt(.("{dep} by {split}"), dep = self$options$dep, split = self$options$grvar)
                        )
                    }
                }
            }

            if (!is.null(self$options$grvar) && nzchar(self$options$grvar)) {

                mydata <- self$data
                grvar <- self$options$grvar

                if (!is.null(mydata) && grvar %in% names(mydata)) {
                    # Count panels with observations and bound the grouped raster canvas.
                    num_levels <- .jjPanelCount(mydata[[grvar]])
                    group <- self$options$group

                    if (!is.null(group) && nzchar(group) && group %in% names(mydata)) {
                        num_levels_group <- .jjPanelCount(mydata[[group]])
                        grouped_width <- min((num_levels + num_levels_group) * 600, 4096)
                        self$results$plot4$setSize(grouped_width, 450)
                    } else {
                        self$results$plot4$setSize(min(num_levels * 600, 4096), 450)
                    }
                }

            }

        },

        # Clinical Enhancement Methods ----
        
        .effectiveOptionsList = function() {
            # Build a derived options list without mutating self$options
            valid_types <- c("parametric", "nonparametric", "robust", "bayes")
            typestatistics <- if (isTRUE(self$options$typestatistics %in% valid_types)) {
                self$options$typestatistics
            } else {
                "parametric"
            }

            valid_labels <- c("percentage", "counts", "both")
            label <- if (isTRUE(self$options$label %in% valid_labels)) {
                self$options$label
            } else {
                "percentage"
            }

            valid_presets <- c("custom", "diagnostic", "treatment", "biomarker")
            clinicalpreset <- if (isTRUE(self$options$clinicalpreset %in% valid_presets)) {
                self$options$clinicalpreset
            } else {
                "custom"
            }

            valid_palettes <- c("jco", "npg", "lancet")
            ggpubrDonutPalette <- if (isTRUE(self$options$ggpubrDonutPalette %in% valid_palettes)) {
                self$options$ggpubrDonutPalette
            } else {
                "jco"
            }

            digits <- suppressWarnings(as.integer(self$options$digits))
            if (length(digits) != 1L || is.na(digits) || digits < 0L || digits > 5L) {
                digits <- 2L
            }

            # Slice-label decimals, separate from the statistics' digits (as in jjbarstats).
            digitsperc <- suppressWarnings(as.integer(self$options$digitsperc))
            if (length(digitsperc) != 1L || is.na(digitsperc) || digitsperc < 0L || digitsperc > 2L) {
                digitsperc <- 0L
            }

            conflevel <- suppressWarnings(as.numeric(self$options$conflevel))
            if (length(conflevel) != 1L || is.na(conflevel) || conflevel < 0.50 || conflevel > 0.99) {
                conflevel <- 0.95
            }

            opts <- list(
                dep = self$options$dep,
                group = self$options$group,
                grvar = self$options$grvar,
                typestatistics = typestatistics,
                counts = self$options$counts,
                ratio_info = private$.parseRatio(self$options$ratio),
                paired = isTRUE(self$options$paired),
                label = label,
                digits = digits,
                digitsperc = digitsperc,
                conflevel = conflevel,
                proportiontest = isTRUE(self$options$proportiontest),
                bfmessage = isTRUE(self$options$bfmessage),
                messages = isTRUE(self$options$messages),
                resultssubtitle = isTRUE(self$options$resultssubtitle),
                originaltheme = isTRUE(self$options$originaltheme),
                clinicalpreset = clinicalpreset,
                ggpubrDonutPalette = ggpubrDonutPalette
            )

            # A clinical preset no longer overrides options here. It used to, so
            # unticking "Statistical results" or choosing Bayes under a preset changed
            # nothing and the panel disagreed with what ran. jjpiestats.events.js now
            # writes the preset's values into the controls, as jjbarstats does, and the
            # user can change any of them afterwards.

            # Retain the NULL element for an empty or invalid ratio.
            opts["ratio"] <- list(opts$ratio_info$ratio)

            opts
        },
        
        .getPlotTheme = function(ggtheme = NULL) {
            # Hash-based invalidation - without this, toggling `originaltheme`
            # between .run() invocations on the same R6 instance returns a stale theme.
            current_originaltheme <- isTRUE(self$options$originaltheme)
            if (!current_originaltheme && !is.null(ggtheme)) {
                if (is.list(ggtheme) && !inherits(ggtheme, "theme")) {
                    th_only <- Filter(function(el) inherits(el, "theme"), ggtheme)
                    if (length(th_only) > 0L) {
                        return(th_only[[1L]])
                    }
                }
                return(ggtheme)
            }
            if (is.null(private$.plotTheme) ||
                !identical(attr(private$.plotTheme, "originaltheme"), current_originaltheme)) {
                private$.plotTheme <- if (!current_originaltheme) {
                    ggplot2::theme_bw()
                } else {
                    ggstatsplot::theme_ggstatsplot()
                }
                attr(private$.plotTheme, "originaltheme") <- current_originaltheme
            }
            private$.plotTheme
        },
        
        .generateClinicalPanels = function(prepared_data = NULL) {
            show_expl <- isTRUE(self$options$showexplanations)
            panel_data <- prepared_data %||% self$data
            has_dep <- !is.null(self$options$dep) && length(self$options$dep) == 1L &&
                nzchar(self$options$dep)
            placeholder <- glue::glue(
                "<p><em>{msg}</em></p><hr>",
                msg = .('Select a dependent (outcome) variable to populate this panel.')
            )
            populate <- function(name, enabled, content) {
                self$results[[name]]$setContent(if (isTRUE(enabled)) content() else "")
            }
            populate("about", show_expl || isTRUE(self$options$showAbout),
                     function() private$.generateAboutContent())
            populate("summary", show_expl || isTRUE(self$options$showSummary),
                     function() if (has_dep) private$.generateSummaryContent(prepared_data) else placeholder)
            populate("interpretation", show_expl || isTRUE(self$options$showInterpretation),
                     function() if (has_dep) private$.generateInterpretationContent(panel_data) else placeholder)
            populate("assumptions", show_expl || isTRUE(self$options$showAssumptions),
                     function() if (has_dep) private$.generateAssumptionsContent(panel_data) else placeholder)
            populate("report", has_dep && (show_expl || isTRUE(self$options$showReport)),
                     function() private$.generateReportContent(panel_data))
        },

        .generateAboutContent = function() {
            preset_info <- switch(private$.effectiveOptionsList()$clinicalpreset,
                # module audit 2026-12-07 [LOW] (C1): agree with the Interpretation panel - this
                # analysis shows proportions and an association test, not diagnostic accuracy.
                "diagnostic" = .('This analysis is configured for diagnostic test evaluation: it tests whether the index test result (Dependent Variable) is associated with the reference standard (Grouping Variable) and shows the outcome proportions within each group, with no confidence intervals. It does not compute sensitivity, specificity or predictive values; use a diagnostic test accuracy analysis for those.'),
                "treatment" = .('This analysis is optimized for treatment response comparison across multiple treatment groups.'), 
                "biomarker" = .('This analysis is configured for biomarker distribution analysis across groups, displaying both counts and percentages with contingency table association testing.'),
                .('This analysis uses custom settings for pie chart generation with statistical testing.')
            )
            
            glue::glue(
                "<h3>{title}</h3>
                <p><strong>{what}:</strong> {description}</p>
                <p><strong>{when}:</strong> {usage}</p>
                <p><strong>{preset_label}:</strong> {preset_info}</p>
                <p><strong>{output_label}:</strong> {outputs}</p>
                <hr>",
                title = .('Pie Chart Analysis'),
                what = .('What this analysis does'),
                description = .('Generates pie charts with statistical analysis to compare categorical variables across groups. Performs chi-square tests, Fisher\'s exact tests, or other appropriate statistical tests based on your data.'),
                when = .('When to use'),
                usage = .('Use when you want to visualize proportions of categorical outcomes and test for significant differences between groups. Ideal for diagnostic test results, treatment responses, or biomarker categories.'),
                preset_label = .('Current configuration'),
                output_label = .('What you\'ll get'),
                outputs = .('Pie charts with the statistical test, its effect size and confidence interval in the subtitle when requested. Optional Split By panels for stratified designs.')
            )
        },
        
        # Per-group p-values are independent of the omnibus subtitle switch.
        .groupGof = function(opts) {
            !is.null(opts$group) && nzchar(opts$group) && isTRUE(opts$proportiontest) &&
                !identical(opts$typestatistics, "bayes")
        },

        .noDiscordance = function(opts, data) {
            private$.isMcNemar() && !is.null(data) &&
                isTRUE(private$.pairedDiscordant(data, opts$dep, opts$group, opts$counts) == 0)
        },

        .testName = function(opts, data = NULL) {
            if (!isTRUE(opts$resultssubtitle)) {
                if (private$.groupGof(opts))
                    return(.("Within-group goodness-of-fit tests against expected proportions (unadjusted p-values)"))
                return(.("Descriptive statistics (no test shown)"))
            }
            if (private$.noDiscordance(opts, data))
                return(.("Paired comparison unavailable because there were no discordant pairs."))
            if (identical(opts$typestatistics, "bayes")) return(.("Bayesian contingency table analysis"))
            if (private$.isMcNemar()) return(.("McNemar's test without continuity correction"))
            if (!is.null(opts$group) && nzchar(opts$group)) {
                if (!is.null(data) && isTRUE(opts$resultssubtitle) &&
                    !is.null(private$.exactSubtitle(data, opts$dep, opts$group,
                                                    opts$counts, opts$conflevel, opts$digits))) {
                    return(.("Fisher's exact test (sparse 2\u00d72 table)"))
                }
                return(.("Pearson's chi-squared test of independence"))
            }
            .("Pearson's chi-squared goodness-of-fit test")
        },

        # audit 2026-12-21 [LOW]: with a grouping variable, the overall pie (plot1) still
        # carries a goodness-of-fit test of the outcome. Name that test and its null, or
        # NULL when plot1 shows no test.
        .overallGofSentence = function(opts, data) {
            has_group <- !is.null(opts$group) && nzchar(opts$group)
            if (!has_group || !isTRUE(opts$resultssubtitle) || isTRUE(opts$paired) || is.null(opts$dep))
                return(NULL)
            method <- if (identical(opts$typestatistics, "bayes"))
                .('a Bayesian goodness-of-fit proportion analysis')
            else .("Pearson's chi-squared goodness-of-fit test")
            outcome <- htmltools::htmlEscape(opts$dep)
            if (!is.null(private$.applyRatioLengthGuard(opts$ratio, data, opts$dep)))
                .fmt(.("The overall pie chart of {outcome} also tests its categories against the expected proportions entered ({ratio}), using {method}."),
                     outcome = outcome, ratio = htmltools::htmlEscape(self$options$ratio), method = method)
            else
                .fmt(.("The overall pie chart of {outcome} also tests its categories against equal proportions, using {method}."),
                     outcome = outcome, method = method)
        },

        # library-audit 2026-12-05 jjstatsplot [LOW] DONE: use whole-sentence .() templates with {} placeholders via .fmt()
        .generateSummaryContent = function(data = NULL) {
            # Basic summary based on current selections
            dep_info <- if (!is.null(self$options$dep)) {
                .fmt(.("Analyzing variable: {var}"), var = htmltools::htmlEscape(self$options$dep))
            } else { .("No outcome variable selected") }

            group_info <- if (!is.null(self$options$group) && self$options$group != "") {
                .fmt(.("Comparing across groups: {var}"), var = htmltools::htmlEscape(self$options$group))
            } else { .("No grouping variable - single pie chart") }
            
            opts <- private$.effectiveOptionsList()
            method_info <- .fmt(.("Statistical method: {method}"), method = private$.testName(opts, data))
            
            df <- data %||% self$data
            cv <- opts$counts
            has_cv <- !is.null(cv) && nzchar(cv) && cv %in% names(df) && is.numeric(df[[cv]])
            sample_info <- if (!is.null(data)) {
                n_eff <- if (has_cv) sum(df[[cv]], na.rm = TRUE) else nrow(df)
                if (has_cv) {
                    .fmt(
                        .("Sample size: {n} weighted observations (from {rows} tabulated rows)"),
                        n = n_eff,
                        rows = nrow(df)
                    )
                } else {
                    .fmt(.("Sample size: {n} complete observations"), n = n_eff)
                }
            } else {
                .fmt(
                    .("Sample size: {rows} input rows (before exclusions; frequencies may differ)"),
                    rows = nrow(self$data)
                )
            }

            gof <- private$.overallGofSentence(opts, df)
            if (isTRUE(opts$resultssubtitle) && private$.groupGof(opts))
                gof <- trimws(paste(gof %||% "",
                    .("Within-group goodness-of-fit tests compare each group's counts with the expected proportions. Their p-values are unadjusted.")))
            gof_info <- if (is.null(gof)) "" else paste0("<p>\u2022 ", gof, "</p>")

            glue::glue(
                "<h4>{summary_title}</h4>
                <p>\u2022 {dep_info}</p>
                <p>\u2022 {group_info}</p>
                <p>\u2022 {method_info}</p>
                {gof_info}
                <p>\u2022 {sample_info}</p>
                <hr>",
                summary_title = .('Analysis Configuration')
            )
        },
        
        .generateAssumptionsContent = function(data = NULL) {
            df <- data %||% self$data
            opts <- private$.effectiveOptionsList()
            if (private$.isMcNemar()) {
                return(paste0("<p>",
                    if (!is.null(private$.gofWarning)) paste0(private$.gofWarning, " ") else "",
                    .('McNemar analysis requires paired categorical observations with matching category coding. Pairs must be independent of one another. An independent-samples Fisher test is not a replacement.'),
                    " ",
                    .('With discordant pairs, the plotting package computes the McNemar chi-square without a continuity correction. This differs from the base R default.'),
                    " ",
                    .('This asymptotic test uses only the discordant pairs. Fagerland et al. (2013) recommend it when a type I error rate slightly above the nominal level (at most 5.37% at 5%) is acceptable, and advise against the exact binomial and continuity-corrected versions in any situation, as both are overly conservative. Few discordant pairs limit its power.'),
                    "</p>"))
            }
            if (identical(opts$typestatistics, "bayes"))
                return(paste0("<p>", .("Bayesian contingency analysis assumes independent observations and valid case frequencies. Interpret the Bayes factor with its prior; Pearson expected-count diagnostics do not determine Bayesian validity."), "</p>"))
            warnings_list <- private$.gofWarning

            # Check for small sample sizes
            if (!is.null(self$options$group) && self$options$group %in% names(df)) {
                check_error <- tryCatch({
                    # CRITICAL FIX #4: Use weighted contingency table if counts variable present
                    counts_var <- self$options$counts
                    if (!is.null(counts_var) && counts_var != "" && counts_var %in% names(df)) {
                        sub_df <- df[!is.na(df[[counts_var]]) & df[[counts_var]] > 0, , drop = FALSE]
                        sub_df[[self$options$dep]] <- droplevels(as.factor(sub_df[[self$options$dep]]))
                        sub_df[[self$options$group]] <- droplevels(as.factor(sub_df[[self$options$group]]))
                        # Weighted contingency table using xtabs
                        formula_str <- paste0(jmvcore::composeTerm(counts_var),
                                              " ~ ", jmvcore::composeTerm(self$options$dep),
                                              " + ", jmvcore::composeTerm(self$options$group))
                        contingency_table <- xtabs(jmvcore::asFormula(formula_str), data = sub_df)
                    } else {
                        # Unweighted contingency table
                        contingency_table <- table(
                            droplevels(as.factor(df[[self$options$dep]])),
                            droplevels(as.factor(df[[self$options$group]]))
                        )
                    }
                    expected_counts <- suppressWarnings(chisq.test(contingency_table)$expected)
                    
                    if (any(expected_counts < 5)) {
                        # Do NOT tell the user to pick "nonparametric" to obtain a
                        # Fisher test - that option returns the identical Pearson
                        # chi-square (measured: chi2(1) = 4.47, p = 0.03 for
                        # parametric, nonparametric and robust alike, while
                        # fisher.test() on that table gives p = 0.0511, i.e. the
                        # other side of 0.05). Compute the exact test here and hand
                        # over the real number.
                        n_low <- sum(expected_counts < 5)

                        # Whether the chart subtitle was replaced with the exact
                        # test depends on the same conditions .exactSubtitle()
                        # checks. Keep this text in step with what is actually on
                        # the figure - a panel that contradicts the chart is the
                        # defect this whole fix is about.
                        swapped <- isTRUE(opts$resultssubtitle) && !is.null(private$.exactSubtitle(
                            df, self$options$dep, self$options$group,
                            self$options$counts, opts$conflevel, opts$digits))

                        # fisher.test() enumerates tables and can hang on a large
                        # sparse one; cap it and say so rather than freeze jamovi.
                        fisher_p <- if (isTRUE(opts$resultssubtitle) && !swapped &&
                                       prod(dim(contingency_table)) <= 30)
                            tryCatch(stats::fisher.test(contingency_table)$p.value,
                                     error = function(e) NA_real_)
                        else NA_real_

                        warnings_list <- c(warnings_list, paste0(
                            "",
                            sprintf(.('Chi-square is unreliable here: %d of %d expected cell counts are below 5.'),
                                    n_low, length(expected_counts)),
                            " ",
                            if (swapped)
                                .('The chart subtitle therefore reports Fisher\'s exact test instead of the chi-square.')
                            else if (!isTRUE(opts$resultssubtitle))
                                .('Consider collapsing sparse categories.')
                            else if (is.finite(fisher_p))
                                sprintf(.('The chart subtitle still reports an uncorrected Pearson chi-square - no statistic option changes that, as the plotting package offers no exact test. Fisher\'s exact test on this table gives <b>%s</b>; quote that value, not the subtitle.'),
                                        private$.fmtP(fisher_p))
                            else
                                .('The chart subtitle still reports an uncorrected Pearson chi-square. An exact test was not computed for a table of this size; consider collapsing sparse categories.')))
                    }
                    
                    if (any(contingency_table < 2)) {
                        warnings_list <- c(warnings_list,
                            paste("", .('Some categories have very few observations. Consider combining categories or collecting more data.'))
                        )
                    }

                    grvar <- self$options$grvar
                    if (!is.null(grvar) && nzchar(grvar) && grvar %in% names(df)) {
                        sparse_strata <- character()
                        for (lv in levels(droplevels(as.factor(df[[grvar]])))) {
                            sub_g <- df[!is.na(df[[grvar]]) & df[[grvar]] == lv, , drop = FALSE]
                            if (nrow(sub_g) == 0) next
                            tb_g <- if (!is.null(counts_var) && counts_var != "" && counts_var %in% names(sub_g)) {
                                sub_g <- sub_g[!is.na(sub_g[[counts_var]]) & sub_g[[counts_var]] > 0, , drop = FALSE]
                                sub_g[[self$options$dep]] <- droplevels(as.factor(sub_g[[self$options$dep]]))
                                sub_g[[self$options$group]] <- droplevels(as.factor(sub_g[[self$options$group]]))
                                f_g <- paste0(jmvcore::composeTerm(counts_var), " ~ ",
                                              jmvcore::composeTerm(self$options$dep), " + ",
                                              jmvcore::composeTerm(self$options$group))
                                stats::xtabs(jmvcore::asFormula(f_g), data = sub_g)
                            } else {
                                table(droplevels(as.factor(sub_g[[self$options$dep]])),
                                      droplevels(as.factor(sub_g[[self$options$group]])))
                            }
                            if (nrow(tb_g) >= 2L && ncol(tb_g) >= 2L) {
                                exp_g <- suppressWarnings(stats::chisq.test(tb_g)$expected)
                                if (any(exp_g < 5)) {
                                    sparse_strata <- c(sparse_strata, lv)
                                }
                            }
                        }
                        if (length(sparse_strata) > 0) {
                            warnings_list <- c(warnings_list,
                                paste0(sprintf(.('In Split By (%s), expected cell counts are below 5 in: %s.'),
                                        htmltools::htmlEscape(grvar),
                                        htmltools::htmlEscape(paste(sparse_strata, collapse = ", "))),
                                    if (isTRUE(opts$resultssubtitle))
                                        paste0(" ", .('Check the notices panel for exact p-values per stratum.')))
                            )
                        }
                    }
                    NULL
                }, error = function(e) conditionMessage(e))
                # audit 2026-12-21 [LOW]: a failed check is reported, never read as "no issue".
                if (!is.null(check_error))
                    warnings_list <- c(warnings_list,
                        .fmt(.("The expected-count check could not run, so sparse cells were not checked: {msg}"),
                             msg = htmltools::htmlEscape(check_error)))
            }
            
            # General assumptions
            assumptions <- c(
                paste("", .('Data should be categorical (factors or characters)')),
                paste("", .('Observations should be independent')),
                paste("", .('For statistical tests: adequate sample size in each category'))
            )
            
            warnings_section <- if (length(warnings_list) > 0) {
                paste0("<h5>", .('Warnings'), "</h5>\n<ul>\n",
                      paste0("<li>", warnings_list, "</li>", collapse = "\n"),
                      "\n</ul>\n")
            } else {
                paste0("<p> ", .('No issue was detected by these limited checks; study design and independence still require verification.'), "</p>\n")
            }
            
            glue::glue(
                "<h4>{assumptions_title}</h4>
                <h5>{general_title}</h5>
                <ul>
                {paste0('<li>', assumptions, '</li>', collapse = '\n')}
                </ul>
                {warnings_section}
                <hr>",
                assumptions_title = .('Statistical Assumptions & Warnings'),
                general_title = .('General Requirements')
            )
        },
        
        .generateInterpretationContent = function(data = NULL) {
            # Paired runs show McNemar's test, whatever the frequentist type: the
            # chi-square, expected-count and Fisher guidance below does not apply.
            opts <- private$.effectiveOptionsList()
            df <- data %||% self$data
            subtitle_on <- isTRUE(opts$resultssubtitle)
            no_pairs <- subtitle_on && private$.noDiscordance(opts, df)
            if (no_pairs || (!subtitle_on && private$.groupGof(opts))) {
                return(paste0("<p>",
                    if (no_pairs)
                        .("There were no discordant pairs. Report observed agreement and the paired counts. McNemar's test is undefined.")
                    else .("Statistical subtitles are disabled."),
                    if (private$.groupGof(opts)) paste0(" ",
                        .("Within-group goodness-of-fit tests compare each group's counts with the expected proportions. The p-values are unadjusted. No between-group test is displayed.")) else "",
                    if (!is.null(private$.gofWarning)) paste0(" ", private$.gofWarning) else "",
                    if (identical(opts$clinicalpreset, "diagnostic")) paste0(" ",
                        .("This analysis does not compute sensitivity, specificity or predictive values.")) else "",
                    "</p>"))
            }
            # module audit 2026-12-07 [LOW] (C1, C6): on a sparse 2x2 the chart subtitle carries
            # Fisher's exact test (same condition as .testName()), and the Assumptions panel then
            # prints no separate p-value. Describe that test and the odds its OR compares.
            fisher_res <- if (!private$.isMcNemar() && subtitle_on &&
                              !is.null(opts$group) && nzchar(opts$group))
                private$.fisherResult(df, opts$dep, opts$group, opts$counts, opts$conflevel, opts$digits)
            else NULL
            fisher_guidance <- if (!is.null(fisher_res)) {
                lv <- fisher_res$levels
                fisher_p_text <- .('Expected cell counts are below 5 in this 2\u00d72 table, so the chart subtitle reports the p-value of Fisher\'s exact test instead of the chi-square.')
                if (is.null(lv)) fisher_p_text
                else paste(fisher_p_text, .fmt(
                    .('The odds ratio in the subtitle (OR, conditional maximum-likelihood estimate) is the odds of \'{row1}\' (rather than \'{row2}\') in \'{col1}\' relative to \'{col2}\'. Above 1, \'{row1}\' is more frequent in \'{col1}\'; below 1, it is less frequent.'),
                    row1 = htmltools::htmlEscape(lv$row[1]), row2 = htmltools::htmlEscape(lv$row[2]),
                    col1 = htmltools::htmlEscape(lv$col[1]), col2 = htmltools::htmlEscape(lv$col[2])))
            } else NULL
            one_way <- is.null(opts$group) || !nzchar(opts$group)
            one_way_freq <- one_way && !identical(opts$typestatistics, "bayes")
            method_guidance <- if (one_way_freq)
                .("Pearson's goodness-of-fit test compares the observed category counts with the expected proportions. The expected counts equal the sample size times those proportions.")
            else if (private$.isMcNemar())
                .('McNemar\'s test compares the pairs that changed in one direction with those that changed in the other. p < 0.05 indicates that the proportion differs between the paired measurements. The expected-count rule does not apply, and no exact p-value replaces the result on the chart.')
            else if (!is.null(fisher_guidance)) fisher_guidance
            else switch(opts$typestatistics,
                "parametric" = .("The chi-square test of association compares the outcome distributions across groups. A within-group test of proportions answers a different question."),
                # For a contingency table, ggstatsplot computes the SAME Pearson
                # chi-square for parametric, nonparametric and robust - it offers no
                # exact test. Telling the user these buttons change the method sent
                # them to a "Fisher's exact test" that never ran.
                "nonparametric" = .('For contingency tables this option computes the same Pearson chi-square as Parametric. The Assumptions panel describes when sparse expected counts make that approximation unreliable.'),
                "robust" = .('For contingency tables this option computes the same Pearson chi-square as Parametric. Robust estimation applies to continuous outcomes, not to counts.'),
                # release review 2026-12-06 [LOW]: for a two-way chart, name the sampling plan the Bayes
                # factor assumes (statsExpressions' contingency_table() default: indepMulti, fixed rows = outcome).
                # module audit 2026-12-07 [LOW]: trimws() drops the trailing space left when there is no group.
                "bayes" = trimws(paste(.('A Bayesian subtitle gives log_e(BF01), the natural logarithm of the Bayes factor in favor of the null hypothesis (BF01 = 1 / BF10). Negative values favor the alternative hypothesis of a difference (e.g., log_e(BF01) < -1.10 corresponds to BF10 > 3, moderate evidence for a difference; < -2.30 corresponds to BF10 > 10, strong evidence), whereas positive values > 1.10 (BF01 > 3) favor the null hypothesis of no difference.'),
                    if (!is.null(opts$group) && nzchar(opts$group))
                        .("The Bayes factor treats the total of each outcome category as fixed (independent multinomial sampling, the plotting package's default). If the study design fixed the group sizes instead, the Bayes factor would be somewhat different.")
                    else "")),
                .('Statistical analysis will be performed based on your data characteristics.')
            )
            if (subtitle_on && private$.groupGof(opts)) {
                method_guidance <- paste(method_guidance,
                    .("The separate p-values for each group compare that group's counts with expected proportions. They do not test for differences across groups."))
            } else if (!subtitle_on) {
                method_guidance <- .fmt(.("Statistical subtitles are disabled. {guide}"), guide = method_guidance)
            }

            clinical_context <- if (one_way) {
                .("Report the counts, proportions and sampling setting. A one-variable distribution cannot establish an effect of treatment or diagnostic accuracy.")
            } else if (!is.null(private$.gofWarning)) {
                .("Describe counts and proportions within groups. A within-group departure from expected proportions does not establish a difference between groups.")
            } else switch(opts$clinicalpreset,
                # release review 2026-12-06 [LOW]: this preset used to explain sensitivity and
                # specificity, which this analysis never computes. Say what it does show.
                "diagnostic" = .('For diagnostic tests: the pie charts show the outcome proportions within each group, and the test asks whether outcome and group are associated. This analysis does not compute sensitivity, specificity or predictive values; use a diagnostic test accuracy analysis for those.'),
                "treatment" = .('For treatment response: Look for significant differences between treatment arms. Example: 45% response in Treatment A vs 25% in Treatment B with 100 patients per arm (p = 0.003, bias-corrected Cram\u00e9r\'s V = 0.20, as the subtitle shows) lies between the small (0.10) and medium (0.30) landmarks for a 2 x 2 table. Whether a difference of this magnitude matters for patients is a judgement about the outcome, not a property of the statistic; on the count scale the same contrast is an absolute risk difference of 20 percentage points, i.e. a number needed to treat of 1/0.20 = 5.'),
                "biomarker" = .('For biomarker analysis: Examine distribution patterns across patient groups. Example: High biomarker expression in 65% of responders vs 30% in non-responders (p < 0.001, OR = 4.3, 95% CI 2.1 to 8.7) describes an association between expression and response in this sample. A cross-sectional association does not establish predictive value; that requires evaluation in an independent cohort.'),
                .('Interpret results in the context of your specific research question and clinical setting. Focus on effect sizes alongside hypothesis-test statistics for clinical significance assessment.')
            )

            # Effect size interpretation guide matched to the active test family.
            has_group <- !is.null(self$options$group) && nzchar(self$options$group)
            effect_size_guide <- if (!is.null(fisher_guidance)) {
                ""
            } else if (identical(opts$typestatistics, "bayes")) {
                paste0(
                    "<p><strong>", .('Evidence Strength Interpretation (Bayes Factor, log_e(BF01)):'), "</strong></p>",
                    "<ul>",
                    "<li>", .('log_e(BF01) < -2.30 (BF10 > 10): Strong evidence against the null hypothesis'), "</li>",
                    "<li>", .('-2.30 to -1.10 (BF10 3 to 10): Moderate evidence against the null hypothesis'), "</li>",
                    "<li>", .('-1.10 to +1.10 (BF01 1/3 to 3): Anecdotal / inconclusive evidence'), "</li>",
                    "<li>", .('log_e(BF01) > +1.10 (BF01 > 3): Moderate or stronger evidence favoring the null hypothesis'), "</li>",
                    "</ul>"
                )
            } else if (private$.isMcNemar()) {
                paste0(
                    "<p><strong>", .('Effect Size Interpretation (Paired McNemar - Cohen\'s g):'), "</strong></p>",
                    "<ul>",
                    "<li>", .('Small effect: g = 0.05 (55% vs 45% discordant split)'), "</li>",
                    "<li>", .('Medium effect: g = 0.15 (65% vs 35% discordant split)'), "</li>",
                    "<li>", .('Large effect: g = 0.25 (75% vs 25% discordant split)'), "</li>",
                    "</ul>",
                    "<p><em>", .('Cohen\'s g measures how far the discordant pair proportion departs from 0.50 (range 0 to 0.50).'), "</em></p>"
                )
            } else if (!has_group) {
                paste0(
                    "<p><strong>", .('Effect Size Interpretation (One-Way Goodness-of-Fit - Pearson\'s C):'), "</strong> ",
                    .('For a single-variable pie chart, an enabled statistical subtitle gives Pearson\'s contingency coefficient (Pearson\'s C), which measures departure from expected proportions on a scale from 0 (exact match to expected proportions) toward 1 (larger departure).'),
                    "</p>"
                )
            } else {
                # Cohen's 0.10 / 0.30 / 0.50 hold for df* = 1. An r x c table divides them
                # by sqrt(min(r, c) - 1), so a 3 x 3 is not read on the 2 x 2 scale.
                dfstar <- 1
                if (!is.null(df) && all(c(self$options$dep, self$options$group) %in% names(df))) {
                    d_v <- df
                    cv <- opts$counts
                    if (!is.null(cv) && nzchar(cv) && cv %in% names(d_v) && is.numeric(d_v[[cv]])) {
                        d_v <- d_v[!is.na(d_v[[cv]]) & d_v[[cv]] > 0, , drop = FALSE]
                    }
                    d_v <- d_v[c(self$options$dep, self$options$group)]
                    d_v <- d_v[stats::complete.cases(d_v), , drop = FALSE]
                    dfstar <- max(1, min(length(unique(d_v[[1]])), length(unique(d_v[[2]]))) - 1)
                }
                v_cut <- c(0.1, 0.3, 0.5) / sqrt(dfstar)
                v_scale_note <- if (dfstar > 1)
                    paste0("<p>", .fmt(.('These landmarks are Cohen\'s 0.10 / 0.30 / 0.50 divided by the square root of min(rows, columns) - 1 = {k}, the scale for this table.'),
                                       k = dfstar), "</p>")
                else ""
                paste0(
                    "<p><strong>", .('Effect Size Interpretation (Cram\u00e9r\'s V):'), "</strong></p>",
                    "<ul>",
                    "<li>", .fmt(.('Small effect: V = {v} (subtle association, may require large samples to detect)'), v = sprintf("%.2f", v_cut[1])), "</li>",
                    "<li>", .fmt(.('Medium effect: V = {v} (noticeable association)'), v = sprintf("%.2f", v_cut[2])), "</li>",
                    "<li>", .fmt(.('Large effect: V = {v} (strong association)'), v = sprintf("%.2f", v_cut[3])), "</li>",
                    "</ul>",
                    v_scale_note,
                    "<p><em>", .('A Pearson association subtitle gives the bias-corrected Cram\u00e9r\'s V (Bergsma 2013), which is smaller than the classical statistic these landmarks describe - especially in small samples and larger tables. Treat the thresholds as approximate and consider the confidence interval alongside V.'), "</em></p>"
                )
            }

            # release 1.2.1 [LOW]: the one-way (no grouping variable) Bayesian subtitle shows the
            # Bayes factor and the prior concentration only - there is no credible interval to read.
            general_guidance <- if (one_way_freq) {
                .("Each slice represents its share of the sample. A departure from the expected proportions describes the distribution of this outcome.")
            } else if (identical(opts$typestatistics, "bayes") &&
                                    (is.null(opts$group) || !nzchar(opts$group))) {
                .('Pie charts show proportions visually - larger slices represent higher frequencies. In this one-variable Bayesian analysis the subtitle reports the Bayes factor and the prior concentration only, with no credible interval; unlike a p-value, a Bayes factor can quantify relative evidence for either the null or the alternative hypothesis.')
            } else if (identical(opts$typestatistics, "bayes")) {
                .('Pie charts show proportions visually - larger slices represent higher frequencies. In Bayesian analysis, interpret the Bayes factor together with the posterior credible interval and the assumed prior; unlike a p-value, a Bayes factor can quantify relative evidence for either the null or the alternative hypothesis.')
            } else {
                .('Pie charts show proportions visually - larger slices represent higher frequencies. A significance test reports how compatible the observed data are with the hypothesis of no group difference: a small p-value means data this extreme would be unusual if there were no difference. It is not the probability that the difference is due to chance, nor the probability that the null hypothesis is true, and a large p-value does not establish that the groups are the same. Report both the p-value and the effect size with its confidence interval for complete interpretation.')
            }

            if (!is.null(private$.gofWarning) && !one_way && !subtitle_on)
                general_guidance <- .("The group labels refer to separate tests of composition. No overall test of association is displayed.")
            if (!is.null(private$.gofWarning))
                general_guidance <- paste(private$.gofWarning, general_guidance)
            glue::glue(
                "<h4>{interpretation_title}</h4>
                <p><strong>{method_title}:</strong> {method_guidance}</p>
                <p><strong>{clinical_title}:</strong> {clinical_context}</p>
                {effect_size_guide}
                <p><strong>{general_title}:</strong> {general_guidance}</p>
                <hr>",
                interpretation_title = .('How to Interpret Your Results'),
                method_title = .('Statistical Method'),
                clinical_title = .('Clinical Context'),
                general_title = .('General Guidance')
            )
        },
        
        .generateReportContent = function(data = NULL) {
            df <- data %||% self$data
            # This sentence is offered as Methods text to paste into a manuscript,
            # so it must name the test that actually ran. It did not: measured on a
            # 2x2 with a low expected count, ggpiestats returns the SAME
            # uncorrected Pearson chi2(1) = 4.47, p = 0.03 for type = "parametric",
            # "nonparametric" AND "robust" - only "bayes" differs. Naming
            # "Fisher's exact test" therefore published a test that was never run,
            # and on that table Fisher gives p = 0.0511 - the other side of 0.05
            # from the number shown. statsExpressions::contingency_table() routes
            # every frequentist type to chi-square; there is no exact-test option.
            opts <- private$.effectiveOptionsList()
            has_group <- !is.null(opts$group) && nzchar(opts$group)
            is_bayes <- identical(opts$typestatistics, "bayes")
            paired_plot <- !private$.isMcNemar() ||
                (has_group && isTRUE(private$.validatePairedData(df, opts$dep, opts$group)$valid))
            no_discordance <- isTRUE(opts$resultssubtitle) && private$.noDiscordance(opts, df)
            show_omnibus <- isTRUE(opts$resultssubtitle) && paired_plot && !no_discordance &&
                (has_group || !isTRUE(opts$paired))
            show_proportion <- private$.groupGof(opts) && paired_plot
            # Bayes first: statsExpressions ignores `paired` for type = "bayes".
            method_name <- if (!show_omnibus || !has_group)
                NULL
            else if (is_bayes)
                .('a Bayesian contingency table analysis')
            else if (isTRUE(opts$paired))
                # statsExpressions runs mcnemar.test(correct = FALSE) while base R
                # defaults to correct = TRUE, so an unqualified "McNemar's test" does
                # not reproduce in base R. Name the correction.
                .("McNemar's test without continuity correction")
            else if (!is.null(private$.exactSubtitle(df, opts$dep, opts$group,
                                                    opts$counts, opts$conflevel, opts$digits)))
                .("Fisher's exact test for the sparse two-way chart")
            else .("Pearson's chi-squared test")
            # library-audit 2026-09-16 jjstatsplot [LOW] DONE: whole-sentence .fmt() template, no spliced semicolon fragment
            if (show_omnibus && has_group && !is.null(opts$grvar) &&
                !isTRUE(opts$paired) && !is_bayes)
                method_name <- .fmt(
                    .("{method}; split-panel subtitles use Fisher's exact test for sparse unpaired 2 \u00d7 2 tables and Pearson's chi-squared test otherwise"),
                    method = method_name
                )

            
            # Interpolate the {outcome}/{groups}/{method} placeholders with glue.
            # (paste() only honors sep/collapse, so named args were previously
            # treated as positional values and the placeholders never filled.)
            sample_description <- if (has_group && show_omnibus) {
                glue::glue(.('We compared {outcome} distributions across {groups} using {method}.'),
                     outcome = htmltools::htmlEscape(self$options$dep),
                     groups = htmltools::htmlEscape(self$options$group),
                     method = method_name)
            } else if (has_group) {
                glue::glue(.('We compared {outcome} distributions across {groups} using descriptive statistics.'),
                     outcome = htmltools::htmlEscape(self$options$dep),
                     groups = htmltools::htmlEscape(self$options$group))
            } else if (show_omnibus) {
                one_way_method <- if (is_bayes)
                    .('a Bayesian goodness-of-fit proportion analysis')
                else
                    .("Pearson's chi-squared goodness-of-fit test")
                glue::glue(.('We analyzed the distribution of {outcome} using {method}.'),
                     outcome = htmltools::htmlEscape(self$options$dep),
                     method = one_way_method)
            } else {
                glue::glue(.('We analyzed the distribution of {outcome} using descriptive statistics.'),
                     outcome = htmltools::htmlEscape(self$options$dep))
            }

            if (no_discordance)
                sample_description <- paste(sample_description,
                    .("There were no discordant pairs, so McNemar's test was unavailable."))
            gof <- private$.overallGofSentence(opts, df)
            if (!is.null(gof))
                sample_description <- paste(sample_description, gof)
            if (show_proportion) {
                sample_description <- paste(sample_description,
                    .("Within-group goodness-of-fit tests were displayed with unadjusted p-values."))
            }
            if (!is.null(private$.gofWarning))
                sample_description <- paste(sample_description, private$.gofWarning)
            results_placeholder <- if (no_discordance) {
                .("[Report observed agreement and the paired counts.]")
            } else if (!is.null(private$.gofWarning) && !has_group) {
                .("[Report observed and expected counts. Explain the sparse expectations and any separately performed exact analysis.]")
            } else if (show_omnibus) {
                .('[Enter the test statistic, effect estimate, confidence interval and p-value or Bayes factor from the relevant chart.]')
            } else if (show_proportion) {
                .('[Enter the within-group goodness-of-fit results shown on the charts.]')
            } else {
                .('[Enter the observed counts and proportions from the charts.]')
            }

            glue::glue(
                "<h4>{report_title}</h4>
                <div style='background-color: rgba(138, 155, 172, 0.06); padding: 15px; border: 1px solid #dee2e6; border-radius: 5px; color: inherit;'>
                <p><strong>{methods_title}:</strong></p>
                <p>{sample_description} {additional_details}</p>
                <p><strong>{results_title}:</strong></p>
                <p>{results_placeholder}</p>
                </div>
                <p><small>{note}</small></p>
                <hr>",
                report_title = .('Copy-Ready Report Template'),
                methods_title = .('Methods'),
                results_title = .('Results'),
                additional_details = if (show_omnibus || show_proportion)
                    .('All analyses were performed using jamovi statistical software. Specify your prespecified significance threshold when reporting frequentist tests.')
                else .('All analyses were performed using jamovi statistical software.'),
                results_placeholder = results_placeholder,
                note = .('Copy the text above and modify as needed for your manuscript or report.')
            )
        },
        
        # Helper Methods for Validation ----

        .normalizeFactorCol = function(col) {
            if (inherits(col, "haven_labelled") && requireNamespace("haven", quietly = TRUE)) {
                col <- haven::as_factor(col)
            }
            if (is.factor(col) && anyNA(levels(col))) {
                factor_levels <- levels(col)
                values <- attr(col, "values", exact = TRUE)
                # levels<- removes a true NA level and recodes its rows as missing.
                levels(col) <- factor_levels
                if (length(values) == length(factor_levels))
                    attr(col, "values") <- values[!is.na(factor_levels)]
            }
            col
        },
        
        .validateVariables = function() {
            dep <- self$options$dep
            group <- self$options$group
            grvar <- self$options$grvar
            
            # Check if required variables exist
            all_vars <- c(dep, group, grvar)
            if (is.null(all_vars)) all_vars <- character(0)
            all_vars <- all_vars[!is.na(all_vars) & nzchar(all_vars)]
            
            missing_vars <- all_vars[!all_vars %in% names(self$data)]
            if (length(missing_vars) > 0) {
                jmvcore::reject(.('Variables not found in data: {vars}'),
                                vars = paste(missing_vars, collapse = ', '))
            }

            if (!is.null(group) && identical(dep, group)) {
                jmvcore::reject(.('Select different outcome and grouping variables.'))
            }
            counts_var <- self$options$counts
            if (!is.null(counts_var) && nzchar(counts_var) &&
                counts_var %in% c(dep, group, grvar)) {
                jmvcore::reject(.('Select a counts variable different from the outcome, grouping, and split-by variables.'))
            }

            # Validate that variables are appropriate for pie charts (categorical)
            for (var in all_vars) {
                if (!is.null(var) && var != "") {
                    var_class <- class(self$data[[var]])
                    if (!any(c("factor", "character", "logical") %in% var_class)) {
                        # Try to convert numeric to factor if it has few unique values
                        if (is.numeric(self$data[[var]])) {
                            unique_vals <- length(unique(self$data[[var]][!is.na(self$data[[var]])]))
                            if (unique_vals > 10) {
                                jmvcore::reject(
                                    .('Variable "{var}" appears to be continuous ({count} unique values). Pie charts are for categorical data. Consider converting to groups first.'),
                                    var = var, count = unique_vals
                                )
                            }
                        }
                    }
                }
            }
            
            # CRITICAL FIX #2: Validate counts variable before statistical requirements
            counts_var <- self$options$counts
            if (!is.null(counts_var) && counts_var != "") {
                counts_validation <- private$.validateCounts(self$data, counts_var)
                if (!counts_validation$valid) {
                    jmvcore::reject(counts_validation$message)
                }
            }

            # Enhanced validation for statistical tests
            private$.validateStatisticalRequirements(dep, group)

            return(TRUE)
        },
        
        .validateStatisticalRequirements = function(dep, group, data = NULL) {
            df <- if (!is.null(data)) data else self$data
            if (!is.null(dep) && dep != "" && dep %in% names(df)) {
                df[[dep]] <- private$.normalizeFactorCol(df[[dep]])
            }
            if (!is.null(group) && group != "" && group %in% names(df)) {
                df[[group]] <- private$.normalizeFactorCol(df[[group]])
            }
            counts_var <- self$options$counts
            has_valid_counts <- !is.null(counts_var) && counts_var != "" &&
                counts_var %in% names(df) && is.numeric(df[[counts_var]])
            if (has_valid_counts && !private$.isMcNemar()) {
                df <- df[!is.na(df[[counts_var]]) & df[[counts_var]] > 0, , drop = FALSE]
            }

            total_obs <- if (has_valid_counts) {
                sum(df[[counts_var]], na.rm = TRUE)
            } else if (!is.null(dep) && dep != "" && dep %in% names(df)) {
                sum(!is.na(df[[dep]]))
            } else {
                nrow(df)
            }
            if (total_obs < 3) {
                jmvcore::reject(
                    .('Insufficient observations ({count}) for pie chart analysis. At least 3 complete observations are required.'),
                    count = total_obs
                )
            }

            # For paired McNemar analysis, a valid 2x2 table can have a zero row or
            # zero column (e.g., all subjects Pos at T1, split Pos/Neg at T2), so
            # validate the union of observed levels rather than each margin alone.
            if (private$.isMcNemar() &&
                !is.null(dep) && dep != "" && dep %in% names(df) &&
                !is.null(group) && group != "" && group %in% names(df)) {
                df_pair <- df
                if (has_valid_counts) {
                    wt <- ifelse(is.na(df_pair[[counts_var]]), 0, df_pair[[counts_var]])
                    df_pair <- df_pair[wt > 0, , drop = FALSE]
                }
                df_pair <- df_pair[!is.na(df_pair[[dep]]) & !is.na(df_pair[[group]]), , drop = FALSE]
                lev_dep <- levels(droplevels(as.factor(df_pair[[dep]])))
                lev_grp <- levels(droplevels(as.factor(df_pair[[group]])))
                if (length(union(lev_dep, lev_grp)) < 2L) {
                    jmvcore::reject(
                        .('Paired variables "{dep}" and "{grp}" have fewer than 2 distinct categories combined.'),
                        dep = dep, grp = group
                    )
                }
                return()
            }

            # Check minimum group sizes for statistical tests when group variable is present
            if (!is.null(group) && group != "" && group %in% names(df)) {
                group_sizes <- table(droplevels(as.factor(df[[group]])), useNA = "no")

                if (length(group_sizes) < 2) {
                    jmvcore::reject(.('Grouping variable must have at least 2 categories for comparison.'))
                }
            }

            # Check dependent variable has sufficient variation
            if (!is.null(dep) && dep != "" && dep %in% names(df)) {
                dep_levels <- table(droplevels(as.factor(df[[dep]])), useNA = "no")
                if (length(dep_levels) < 2) {
                    jmvcore::reject(
                        .('Variable "{var}" has insufficient variation (only {count} level). Need at least 2 categories for meaningful pie chart.'),
                        var = dep, count = length(dep_levels)
                    )
                }
            }
        },

        .validateCounts = function(data, counts_var) {
            # CRITICAL FIX #2: Validate counts variable for aggregated data

            # Check if variable exists
            if (!counts_var %in% names(data)) {
                return(list(
                    valid = FALSE,
                    message = sprintf(
                        .('Counts variable "%s" not found in data. Available variables: %s'),
                        counts_var,
                        paste(names(data), collapse = ", ")
                    )
                ))
            }

            # Check if variable is numeric
            if (!is.numeric(data[[counts_var]])) {
                return(list(
                    valid = FALSE,
                    message = sprintf(
                        .('Counts variable "%s" must be numeric. Found type: %s. The counts variable should contain frequency counts for aggregated/tabulated data.'),
                        counts_var,
                        class(data[[counts_var]])[1]
                    )
                ))
            }

            # Check for negative values
            if (any(data[[counts_var]] < 0, na.rm = TRUE)) {
                neg_count <- sum(data[[counts_var]] < 0, na.rm = TRUE)
                return(list(
                    valid = FALSE,
                    message = sprintf(
                        .('Counts variable "%s" contains %d negative values. Frequency counts must be non-negative (>= 0).'),
                        counts_var,
                        neg_count
                    )
                ))
            }

            # Check if all values are NA
            if (all(is.na(data[[counts_var]]))) {
                return(list(
                    valid = FALSE,
                    message = sprintf(
                        .('Counts variable "%s" contains only missing values (NA). Cannot compute statistics with no valid counts.'),
                        counts_var
                    )
                ))
            }

            non_na_counts <- data[[counts_var]][!is.na(data[[counts_var]])]
            if (any(!is.finite(non_na_counts))) {
                return(list(
                    valid = FALSE,
                    message = sprintf(
                        .('Counts variable "%s" contains non-finite values (Inf/NaN). Frequency counts must be finite whole numbers.'),
                        counts_var
                    )
                ))
            }

            if (any(abs(non_na_counts - round(non_na_counts)) > 1e-7)) {
                frac_count <- sum(abs(non_na_counts - round(non_na_counts)) > 1e-7)
                return(list(
                    valid = FALSE,
                    message = sprintf(
                        .('Counts variable "%s" contains %d non-integer (fractional) value(s). Frequency counts must be whole numbers.'),
                        counts_var,
                        frac_count
                    )
                ))
            }

            # Check if total count is zero after removing NAs
            total_count <- sum(data[[counts_var]], na.rm = TRUE)
            if (total_count == 0) {
                return(list(
                    valid = FALSE,
                    message = sprintf(
                        .('Counts variable "%s" sums to zero. Need at least one observation with positive count.'),
                        counts_var
                    )
                ))
            }

            # All validations passed
            return(list(valid = TRUE, message = .('Counts variable validated successfully.')))
        },

        # The chart shows McNemar only for a paired, non-Bayesian run:
        # statsExpressions ignores `paired` for type = "bayes".
        .isMcNemar = function() {
            opts <- private$.effectiveOptionsList()
            isTRUE(opts$paired) && !identical(opts$typestatistics, "bayes")
        },

        # McNemar's test uses only the DISCORDANT pairs b and c, so what it can show
        # depends on b + c, not on the table total. The chart keeps the plotting
        # package's asymptotic test without continuity correction
        # (mcnemar.test(correct = FALSE)). Fagerland, Lydersen & Laake (BMC Med Res
        # Methodol 2013;13:91) recommend it where a type I error rate slightly above
        # the nominal level is acceptable (at most 5.37% at 5% over 10 to 100 pairs),
        # and "do not recommend use of the McNemar exact conditional test nor the
        # asymptotic test with CC in any situation". So there is no b + c cut-off;
        # the run notices say how much information b + c carries.
        #
        # Returns the number of discordant pairs b + c of a 2x2 table, or NULL (no
        # grouping variable, or not 2x2).
        .pairedDiscordant = function(data, dep_var, group_var, counts_var = NULL) {
            if (is.null(group_var) || !nzchar(group_var))
                return(NULL)
            tryCatch({
                has_cv <- !is.null(counts_var) && nzchar(counts_var) && counts_var %in% names(data) &&
                    is.numeric(data[[counts_var]])
                if (has_cv) {
                    wt <- ifelse(is.na(data[[counts_var]]), 0, data[[counts_var]])
                    active_dep <- names(which(tapply(wt, as.character(data[[dep_var]]), sum) > 0))
                    active_grp <- names(which(tapply(wt, as.character(data[[group_var]]), sum) > 0))
                    active_all <- union(active_dep, active_grp)
                    data <- data[as.character(data[[dep_var]]) %in% active_all &
                                 as.character(data[[group_var]]) %in% active_all, , drop = FALSE]
                }
                lev_dep <- levels(droplevels(as.factor(data[[dep_var]])))
                lev_grp <- levels(droplevels(as.factor(data[[group_var]])))
                all_lev <- union(lev_dep, lev_grp)
                if (length(all_lev) != 2L)
                    return(NULL)
                data[[dep_var]] <- factor(data[[dep_var]], levels = all_lev)
                data[[group_var]] <- factor(data[[group_var]], levels = all_lev)
                if (has_cv) {
                    formula_str <- paste0(jmvcore::composeTerm(counts_var), " ~ ",
                                          jmvcore::composeTerm(dep_var), " + ",
                                          jmvcore::composeTerm(group_var))
                    tb <- xtabs(jmvcore::asFormula(formula_str), data = data)
                } else {
                    tb <- table(data[[dep_var]], data[[group_var]])
                }
                if (!identical(dim(tb), c(2L, 2L)))
                    return(NULL)

                tb[1L, 2L] + tb[2L, 1L]
            }, error = function(e) NULL)
        },

        # "p = < 0.001" reads badly; the operator belongs to the number. Returns a
        # ready-to-embed string, e.g. "p = 0.051" or "p < 0.001". `html` picks the
        # entity form for the HTML panels (a bare "<" is fine in HTML5 text when
        # followed by a space, but the entity is unambiguous).
        .fmtP = function(p, html = TRUE) {
            if (!is.finite(p)) return("p = NA")
            # module audit 2026-12-07 [LOW]: same p digits as fisherExactSubtitle() on the chart.
            d <- max(3L, as.integer(private$.effectiveOptionsList()$digits %||% 2L))
            if (p < 10^(-d)) paste0("p ", if (html) "&lt;" else "<", " ",
                                    formatC(10^(-d), format = "f", digits = d))
            else paste0("p = ", .jjPValueNearCutoff(p, 0.05, d) %||% formatC(p, format = "f", digits = d))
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

        # Same for a ggpiestats plot: the subtitle (from subtitle_df) and the per-bar
        # proportion-test labels (layers carrying `.p.label`).
        .nearCutoffPlot = function(plot, digits) {
            sub_df <- plot$plot_env$subtitle_df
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
                # ggpiestats draws .label, including chi-square and N. Keep both
                # versions synchronized without replacing the rest of the expression.
                if (".label" %in% names(ld)) {
                    mapped <- as.character(ld$.label)
                    for (j in which(!is.na(near)))
                        mapped[j] <- sub("italic[(]p[)]=='[^']*'",
                                         sprintf("italic(p)=='%s'", near[j]), mapped[j])
                    ld$.label <- mapped
                }
                plot$layers[[i]]$data <- ld
            }
            plot
        },

        # Build a replacement subtitle carrying Fisher's exact test.
        #
        # ggstatsplot has no exact-test option, so on a sparse 2x2 the chart
        # subtitle showed an uncorrected Pearson chi-square that is not valid at
        # those expected counts - and the Assumptions panel had to tell the reader
        # to ignore the number printed on the figure. A figure that contradicts its
        # own caption travels badly: the chart gets pasted into a slide deck without
        # the panel. So compute the exact test here and put it ON the plot.
        #
        # Returns a plotmath expression in ggstatsplot's own idiom, or NULL when
        # the exact test does not apply (not 2x2, adequate expected counts, paired
        # data or a Bayesian analysis). Paired data keep the plotting package's
        # McNemar test (see .pairedDiscordant); Fisher assumes independent samples.
        .exactSubtitle = function(data, dep_var, group_var, counts_var = NULL,
                                  conf_level = 0.95, digits = 2L) {
            fx <- private$.fisherResult(data, dep_var, group_var, counts_var, conf_level, digits)
            if (is.null(fx)) return(NULL)
            # fisherExactSubtitle() prints p with max(3, digits) decimals.
            private$.nearCutoffExpr(fx$expression, fx$data$p.value,
                                    max(3L, as.integer(digits %||% 2L)))
        },

        # The whole fisherExactSubtitle() result (expression, data row, compared levels) or
        # NULL, under the gates .exactSubtitle() documents. module audit 2026-12-07 [LOW]:
        # the Interpretation panel names the levels the odds ratio compares.
        .fisherResult = function(data, dep_var, group_var, counts_var = NULL,
                                 conf_level = 0.95, digits = 2L) {
            if (is.null(group_var) || !nzchar(group_var))
                return(NULL)
            opts <- private$.effectiveOptionsList()
            if (identical(opts$typestatistics, "bayes") || isTRUE(opts$paired))
                return(NULL)

            tryCatch({
                if (!is.null(counts_var) && nzchar(counts_var) && counts_var %in% names(data)) {
                    sub_df <- data[!is.na(data[[counts_var]]) & data[[counts_var]] > 0, , drop = FALSE]
                    sub_df[[dep_var]] <- droplevels(as.factor(sub_df[[dep_var]]))
                    sub_df[[group_var]] <- droplevels(as.factor(sub_df[[group_var]]))
                    formula_str <- paste0(jmvcore::composeTerm(counts_var), " ~ ",
                                          jmvcore::composeTerm(dep_var), " + ",
                                          jmvcore::composeTerm(group_var))
                    tb <- xtabs(jmvcore::asFormula(formula_str), data = sub_df)
                } else {
                    tb <- table(
                        droplevels(as.factor(data[[dep_var]])),
                        droplevels(as.factor(data[[group_var]]))
                    )
                }
                # release review 2026-12-06 [LOW]: the test and its subtitle live in the shared
                # fisherExactSubtitle() (R/utils-ggstatsplot.R), also used by jjbarstats and statsplot2.
                fisherExactSubtitle(tb, conf.level = conf_level %||% 0.95,
                                    digits = max(0L, as.integer(digits %||% 2L)))
            }, error = function(e) NULL)
        },

        .validatePairedData = function(data, dep_var, group_var) {
            # CRITICAL FIX #3: Validate paired data for McNemar test
            # McNemar test requires exactly 2x2 contingency table

            if (is.null(group_var) || group_var == "") {
                return(list(
                    valid = FALSE,
                    message = .('McNemar test requires a grouping variable (e.g., Pre vs Post, Treatment A vs B). No grouping variable specified.')
                ))
            }

            counts_var <- self$options$counts
            has_cv <- !is.null(counts_var) && counts_var != "" && counts_var %in% names(data) &&
                is.numeric(data[[counts_var]])
            if (has_cv) {
                wt <- ifelse(is.na(data[[counts_var]]), 0, data[[counts_var]])
                active_dep <- names(which(tapply(wt, as.character(data[[dep_var]]), sum) > 0))
                active_grp <- names(which(tapply(wt, as.character(data[[group_var]]), sum) > 0))
                active_all <- union(active_dep, active_grp)
                data <- data[as.character(data[[dep_var]]) %in% active_all &
                             as.character(data[[group_var]]) %in% active_all, , drop = FALSE]
            }

            lev_dep <- levels(droplevels(as.factor(data[[dep_var]])))
            lev_grp <- levels(droplevels(as.factor(data[[group_var]])))
            all_lev <- union(lev_dep, lev_grp)
            if (length(lev_dep) == 2L && length(lev_grp) == 2L && !setequal(lev_dep, lev_grp)) {
                return(list(
                    valid = FALSE,
                    message = sprintf(
                        .('McNemar\'s test requires wide-format paired data where both variables share the same two category labels (e.g., both coded Pos/Neg). Found %s (%s) vs %s (%s).'),
                        dep_var, paste(lev_dep, collapse = "/"),
                        group_var, paste(lev_grp, collapse = "/")
                    )
                ))
            }
            if (length(all_lev) == 2L) {
                data[[dep_var]] <- factor(data[[dep_var]], levels = all_lev)
                data[[group_var]] <- factor(data[[group_var]], levels = all_lev)
            } else {
                data[[dep_var]] <- droplevels(as.factor(data[[dep_var]]))
                data[[group_var]] <- droplevels(as.factor(data[[group_var]]))
            }

            # Create contingency table (use weighted if counts variable present)
            if (has_cv) {
                # Weighted contingency table
                formula_str <- paste0(jmvcore::composeTerm(counts_var),
                                      " ~ ", jmvcore::composeTerm(dep_var),
                                      " + ", jmvcore::composeTerm(group_var))
                cross_table <- xtabs(jmvcore::asFormula(formula_str), data = data)
            } else {
                # Unweighted contingency table
                cross_table <- table(data[[dep_var]], data[[group_var]])
            }

            # Check if table is exactly 2x2
            if (!all(dim(cross_table) == c(2, 2))) {
                return(list(
                    valid = FALSE,
                    message = sprintf(
                        .('McNemar test requires a 2\u00d72 contingency table. Your data has %d\u00d7%d levels (%s: %d levels, %s: %d levels). For paired outcomes with more than two categories, use an appropriate test of marginal homogeneity. Do not substitute an independent-samples test or dichotomize solely to obtain this test.'),
                        nrow(cross_table), ncol(cross_table),
                        dep_var, nrow(cross_table),
                        group_var, ncol(cross_table)
                    )
                ))
            }

            # Fagerland et al. (2013) evaluated McNemar's tests on 10 to 100 pairs, so
            # below 10 there is no evidence the test keeps its error rate. Do not
            # suggest the exact binomial test (they advise against it in any
            # situation) or Fisher's exact test (it assumes independent samples).
            # A zero row or column is no obstacle: the test uses only b and c.
            total_n <- sum(cross_table)
            if (total_n < 10) {
                return(list(
                    valid = FALSE,
                    message = sprintf(
                        .('McNemar\'s test is not shown for fewer than 10 paired observations; your data has %d. The evidence that the test keeps its error rate (Fagerland et al. 2013) starts at 10 pairs, and with fewer it has almost no power. Collect more data. Fisher\'s exact test is not an alternative: it assumes independent samples, not paired ones.'),
                        total_n
                    )
                ))
            }

            # All validations passed
            return(list(
                valid = TRUE,
                message = sprintf(
                    .('Data structure validated for McNemar test: 2\u00d72 table with %d paired observations.'),
                    total_n
                )
            ))
        },

        .getCachedData = function() {
            # CRITICAL FIX #1: Include actual data content in hash (not just dimensions/names)
            # CRITICAL FIX: Defensive check for dep variable
            if (is.null(self$options$dep) || length(self$options$dep) == 0 ||
                (length(self$options$dep) == 1 && self$options$dep == "")) {
                jmvcore::reject(.('Dependent variable is required but not properly set'))
            }

            opts <- private$.effectiveOptionsList()

            # Build list of relevant columns for hash
            relevant_cols <- c(opts$dep)
            if (!is.null(opts$group) && length(opts$group) > 0 && opts$group != "") {
                relevant_cols <- c(relevant_cols, opts$group)
            }
            if (!is.null(opts$grvar) && length(opts$grvar) > 0 && opts$grvar != "") {
                relevant_cols <- c(relevant_cols, opts$grvar)
            }
            if (!is.null(opts$counts) && length(opts$counts) > 0 && opts$counts != "") {
                relevant_cols <- c(relevant_cols, opts$counts)
            }

            # Filter to columns that actually exist
            relevant_cols <- relevant_cols[relevant_cols %in% names(self$data)]

            # Additional safety check
            if (length(relevant_cols) == 0) {
                jmvcore::reject(.('No valid analysis variables found in dataset. Please check variable names.'))
            }

            # Hash actual data content (not just structure)
            data_content_hash <- if (length(relevant_cols) > 0) {
                digest::digest(
                    self$data[, relevant_cols, drop = FALSE],
                    algo = "md5"
                )
            } else {
                digest::digest(dim(self$data), algo = "md5")
            }

            # Create hash of current data and options state
            current_hash <- digest::digest(list(
                data_dim = dim(self$data),
                data_names = names(self$data),
                data_content = data_content_hash,  #  NOW INCLUDES ACTUAL DATA VALUES
                options = opts
            ), algo = "md5")

            # Return cached data if hash matches and validation passed
            if (!is.null(private$.processedData) &&
                !is.null(private$.data_hash) &&
                private$.data_hash == current_hash &&
                private$.validation_passed) {
                return(private$.processedData)
            }

            # Validate and prepare fresh data
            # Checkpoint before validation (statistical requirements checking)
            private$.checkpoint(flush = FALSE)
            private$.validateVariables()
            private$.processedData <- private$.prepareData()
            private$.data_hash <- current_hash
            private$.validation_passed <- TRUE

            return(private$.processedData)
        },

        # Optimized data preparation with caching
        .prepareData = function(force_refresh = FALSE) {
            # CRITICAL FIX: Defensive check for dep variable
            if (is.null(self$options$dep) || length(self$options$dep) == 0 ||
                (length(self$options$dep) == 1 && self$options$dep == "")) {
                jmvcore::reject(.('Dependent variable is required but not properly set'))
            }

            # No progress message in `todo` here: this also runs from the plot
            # renderers (cache miss), where it overwrote the status set by .run().

            mydata <- self$data

            # Normalize explicit NA factor levels (from addNA / factor(exclude = NULL))
            # and haven_labelled vectors before complete.cases() so missing values are
            # excluded rather than treated as an active category level.
            for (v in c(self$options$dep, self$options$group, self$options$grvar)) {
                if (!is.null(v) && length(v) == 1L && nzchar(v) && v %in% names(mydata)) {
                    mydata[[v]] <- private$.normalizeFactorCol(mydata[[v]])
                }
            }

            # Selective NA omission - only remove rows with NAs in unsplit analysis variables
            # (grvar NAs are omitted only when rendering split-by panels in .plot4 / .emitRunNotices)
            relevant_cols <- c(self$options$dep)
            if (!is.null(self$options$group) && length(self$options$group) > 0 && self$options$group != "") {
                relevant_cols <- c(relevant_cols, self$options$group)
            }
            if (!is.null(self$options$counts) && length(self$options$counts) > 0 && self$options$counts != "") {
                relevant_cols <- c(relevant_cols, self$options$counts)
            }

            # Safety check
            if (length(relevant_cols) == 0) {
                jmvcore::reject(.('No valid analysis variables specified'))
            }

            # Remove rows with NAs only in relevant columns
            n_before <- nrow(mydata)
            private$.checkpoint()
            # Keep data as data.frame even when only one relevant column is present
            mydata <- mydata[complete.cases(mydata[relevant_cols]), , drop = FALSE]
            n_after <- nrow(mydata)

            # Record dropped rows so .emitRunNotices() can surface them without
            # being overwritten when .run() writes the ready status into todo.
            private$.droppedInfo <- if (n_before > n_after) {
                list(
                    n_dropped = n_before - n_after,
                    n_before  = n_before,
                    vars      = relevant_cols
                )
            } else {
                NULL
            }

            counts_var <- self$options$counts
            has_counts <- !is.null(counts_var) && length(counts_var) > 0 &&
                counts_var != "" && counts_var %in% names(mydata) &&
                is.numeric(mydata[[counts_var]])

            if (has_counts) {
                rounded_counts <- round(mydata[[counts_var]])
                # ggpiestats expands the frequencies into rows, as ggbarstats does.
                if (sum(rounded_counts) > 1e7) {
                    jmvcore::reject(
                        .("Total frequency count exceeds the maximum supported for plot expansion (10,000,000). Verify that the counts variable contains frequency weights.")
                    )
                }
                mydata[[counts_var]] <- as.integer(rounded_counts)
                if (!private$.isMcNemar()) {
                    mydata <- mydata[mydata[[counts_var]] > 0L, , drop = FALSE]
                } else if (!is.null(self$options$group) && nzchar(self$options$group) &&
                           self$options$group %in% names(mydata)) {
                    wt <- mydata[[counts_var]]
                    active_dep <- names(which(tapply(wt, as.character(mydata[[self$options$dep]]), sum) > 0))
                    active_grp <- names(which(tapply(wt, as.character(mydata[[self$options$group]]), sum) > 0))
                    active_all <- union(active_dep, active_grp)
                    mydata <- mydata[as.character(mydata[[self$options$dep]]) %in% active_all &
                                     as.character(mydata[[self$options$group]]) %in% active_all, , drop = FALSE]
                }
            }

            total_obs <- if (has_counts) sum(mydata[[counts_var]], na.rm = TRUE) else nrow(mydata)
            if (nrow(mydata) == 0 || total_obs < 3) {
                jmvcore::reject(.('No complete data rows available after handling missing values. Please check your data for the selected variables.'))
            }

            dep_col <- self$options$dep
            grp_col <- self$options$group
            if (isTRUE(self$options$paired) && !is.null(grp_col) && length(grp_col) > 0 &&
                grp_col != "" && grp_col %in% names(mydata)) {
                lev_dep <- levels(droplevels(as.factor(mydata[[dep_col]])))
                lev_grp <- levels(droplevels(as.factor(mydata[[grp_col]])))
                all_lev <- union(lev_dep, lev_grp)
                if (length(all_lev) == 2L) {
                    mydata[[dep_col]] <- factor(mydata[[dep_col]], levels = all_lev)
                    mydata[[grp_col]] <- factor(mydata[[grp_col]], levels = all_lev)
                } else {
                    mydata[[dep_col]] <- droplevels(as.factor(mydata[[dep_col]]))
                    mydata[[grp_col]] <- droplevels(as.factor(mydata[[grp_col]]))
                }
            } else {
                mydata[[dep_col]] <- droplevels(as.factor(mydata[[dep_col]]))
                if (!is.null(grp_col) && length(grp_col) > 0 && grp_col != "" && grp_col %in% names(mydata)) {
                    mydata[[grp_col]] <- droplevels(as.factor(mydata[[grp_col]]))
                }
            }

            # Re-validate after complete-case NA filtering so collapsed single-level outcomes are caught.
            private$.validateStatisticalRequirements(dep_col, grp_col, data = mydata)

            return(mydata)
        },

        # Return the probabilities and any validation or rescaling notice.
        .parseRatio = function(ratio_string) {
            if (is.null(ratio_string) || !nzchar(trimws(ratio_string))) return(list())

            ratios <- suppressWarnings(as.numeric(trimws(strsplit(ratio_string, ",")[[1]])))
            if (any(!is.finite(ratios)))
                return(list(error = sprintf(
                    .("'%s' is not a list of numbers in the expected format. Enter finite, comma-separated values such as '0.5,0.5'."),
                    ratio_string)))
            if (any(ratios <= 0))
                return(list(error = sprintf(.("'%s' contains a zero or negative proportion."), ratio_string)))

            # Any positive total is rescaled to sum to 1, as jjbarstats does ("1,1,2").
            total <- sum(ratios)
            if (!is.finite(total))
                return(list(error = sprintf(
                    .("'%s' is not a list of numbers in the expected format. Enter finite, comma-separated values such as '0.5,0.5'."),
                    ratio_string)))

            list(ratio = ratios / total,
                 total = total,
                 rescaled = abs(total - 1) > sqrt(.Machine$double.eps))
        },

        # Guard: expected proportions (ratio) must have one value per outcome
        # level. .parseRatio only validates numeric / sums-to-1 / positivity, not
        # length, so a mismatched vector (e.g. "0.5,0.5" for a 3-level outcome)
        # would otherwise be passed straight to ggpiestats(ratio=...) and error
        # inside the statsExpressions goodness-of-fit test. On mismatch, fall back
        # to NULL (equal theoretical proportions); .emitRunNotices() reports why
        # during .run() so plot renderers stay free of notice side effects.
        .applyRatioLengthGuard = function(ratio, data, dep) {
            if (is.null(ratio) || is.null(dep) || is.null(data[[dep]])) return(ratio)
            n_lev <- nlevels(droplevels(as.factor(data[[dep]])))
            if (length(ratio) != n_lev) {
                return(NULL)
            }
            ratio
        },

        # Optimized options preparation with caching
        .prepareOptions = function() {
            # Deliberately NOT cached. The previous `.processedOptions` cache had no
            # invalidation key (unlike .getCachedData(), which hashes data+options),
            # so once populated it returned the FIRST run's options for the life of
            # the R6 instance. jamovi reuses one instance across option changes - see
            # the note in .getPlotTheme() - so every renderer reading through here
            # silently ignored every later option change. Measured: after switching
            # to 5 digits and a Bayesian test, this still reported 2 and "parametric".
            # .effectiveOptionsList() is cheap and always current, so the cache bought
            # nothing and cost correctness.

            # No progress message in `todo`: every plot renderer calls this, and the
            # write replaced the status set by .run() (seen after Bayesian renders).

            # Defensive validation: ensure dep is not zero-length
            if (is.null(self$options$dep) || length(self$options$dep) == 0 || (length(self$options$dep) == 1 && self$options$dep == "")) {
                jmvcore::reject(.('Dependent variable is not properly set'))
            }
            
            # Build effective options (includes preset and parsed ratio)
            private$.effectiveOptionsList()
        },

        .selectPalette = function(data, dep) {
            n_slices <- if (!is.null(dep) && dep %in% names(data)) {
                nlevels(droplevels(as.factor(data[[dep]])))
            } else 0L
            if (n_slices <= 8L) "RColorBrewer::Dark2"
            else if (n_slices <= 20L) "ggthemes::Tableau_20"
            else if (n_slices <= 36L) "Polychrome::palette36"
            else "palettesForR::Named"
        }



        # run ----
        ,
        # Every user-facing notice that depends on the data is raised from here,
        # called near the end of .run(). The plot functions cannot do it: notices
        # written during .plot() are discarded because jamovi has already composed
        # the results panel by then. That is why malformed "Expected proportions"
        # produced no message at all - the guard ran, in the wrong lifecycle phase.
        .emitRunNotices = function(prepared_data) {
            opts  <- private$.effectiveOptionsList()
            dep   <- opts$dep
            group <- opts$group

            ratio_info <- opts$ratio_info
            # The proportions feed only the goodness-of-fit subtitle and the per-group
            # proportion tests (not run by a Bayesian analysis).
            ratio_used <- (isTRUE(opts$resultssubtitle) && !isTRUE(opts$paired)) ||
                private$.groupGof(opts)
            if (length(ratio_info) > 0L && !ratio_used) {
                private$.addNotice("INFO", .('Expected proportions not used'),
                    .('Expected proportions are used only by the goodness-of-fit test in the subtitle and by the proportion tests, and neither is shown, so they were ignored.'))
            } else if (!is.null(ratio_info$error)) {
                private$.addNotice("WARNING", .('Expected proportions ignored'),
                    paste0(ratio_info$error, " ", .('Equal theoretical proportions were used instead.')))
            } else if (!is.null(opts$ratio) && !is.null(dep) && !is.null(prepared_data[[dep]])) {
                vals <- opts$ratio
                lv <- levels(droplevels(as.factor(prepared_data[[dep]])))
                if (length(vals) != length(lv)) {
                    private$.addNotice(
                        "WARNING",
                        .('Expected proportions ignored'),
                        sprintf(
                            .('You supplied %d expected proportion(s), but the outcome variable has %d level(s). The number of expected proportions must match the number of outcome categories. Falling back to equal theoretical proportions.'),
                            length(vals), length(lv)
                        )
                    )
                } else {
                    # Character data is mapped in alphabetical order after factor conversion.
                    mapping <- sprintf(.('Matched to the categories of \'%s\' in level order: %s.'),
                                       dep, paste(sprintf("%s = %s", lv, signif(vals, 7L)), collapse = ", "))
                    if (isTRUE(ratio_info$rescaled))
                        private$.addNotice("INFO", .('Expected proportions rescaled'),
                            sprintf(.("'%s' sums to %s, so it was rescaled to sum to 1. %s"),
                                    self$options$ratio, format(ratio_info$total, digits = 7), mapping))
                    else
                        private$.addNotice("INFO", .('Expected proportions'), mapping)
                }
            }

            # "Nonparametric" and "Robust" in the Type of Statistic list imply a
            # different test, but for counts the plotting package runs exactly the
            # same frequentist test as "Parametric". Say which test ran, always.
            if (opts$typestatistics %in% c("nonparametric", "robust") && isTRUE(opts$resultssubtitle)) {
                type_title <- if (identical(opts$typestatistics, "robust")) .('Robust') else .('Nonparametric')
                private$.addNotice("INFO", .('Same test as Parametric'),
                    sprintf(.('For counts, the \'%s\' choice does not change the test: the chart reports %s, exactly as with \'Parametric\'.'),
                            type_title, private$.testName(opts, prepared_data)))
            }

            # A pie chart encodes proportion as angle, which readers compare poorly
            # once the slices get thin; the existing guard only rejects a SINGLE
            # level, so a 90-level variable rendered 90 unreadable slivers without
            # comment. Warn rather than block - the numbers are still correct, and
            # the composition table remains usable.
            if (!is.null(dep) && dep %in% names(prepared_data)) {
                n_slices <- nlevels(droplevels(as.factor(prepared_data[[dep]])))
                if (n_slices > 7)
                    private$.addNotice("WARNING", .('Too many slices to read'),
                        sprintf(.('\'%s\' has %d categories, so the chart has %d slices. Pie charts become hard to read beyond about seven; consider collapsing rare categories, or use a bar chart, which compares lengths rather than angles.'),
                                dep, n_slices, n_slices))
            }

            # Sparse r x c (!= 2x2) two-way tables cannot be auto-swapped by .exactSubtitle()
            # (which only replaces 2x2 tables where OR is defined). Emit a visible warning
            # notice when expected counts < 5 in a larger contingency table.
            if (!is.null(group) && nzchar(group) && group %in% names(prepared_data) &&
                !identical(dep, group) && !isTRUE(opts$paired) &&
                !identical(opts$typestatistics, "bayes")) {
                tryCatch({
                    cv <- opts$counts
                    tb <- if (!is.null(cv) && nzchar(cv) && cv %in% names(prepared_data)) {
                        f <- paste(jmvcore::composeTerm(cv), "~", jmvcore::composeTerm(dep),
                                   "+", jmvcore::composeTerm(group))
                        stats::xtabs(jmvcore::asFormula(f), data = prepared_data)
                    } else {
                        table(droplevels(as.factor(prepared_data[[dep]])),
                              droplevels(as.factor(prepared_data[[group]])))
                    }
                    if (nrow(tb) >= 2L && ncol(tb) >= 2L && !identical(dim(tb), c(2L, 2L))) {
                        exp_counts <- suppressWarnings(stats::chisq.test(tb)$expected)
                        if (any(exp_counts < 5)) {
                            n_low <- sum(exp_counts < 5)
                            n_tot <- length(exp_counts)
                            fp <- if (isTRUE(opts$resultssubtitle) && prod(dim(tb)) <= 30) {
                                tryCatch(stats::fisher.test(tb)$p.value, error = function(e) NA_real_)
                            } else NA_real_
                            private$.addNotice("WARNING", .('Low expected cell counts in contingency table'),
                                paste(sprintf(
                                    if (isTRUE(opts$resultssubtitle))
                                        .('%d of %d expected cell counts are below 5 in the %d\u00d7%d contingency table, so the Pearson chi-square shown on the chart subtitle may be unreliable.')
                                    else
                                        .('%d of %d expected cell counts are below 5 in the %d\u00d7%d contingency table (statistical subtitles are disabled).'),
                                    n_low, n_tot, nrow(tb), ncol(tb)),
                                    if (is.finite(fp)) sprintf(.('Fisher\'s exact test on this table gives %s.'), private$.fmtP(fp, html = FALSE))
                                    else .('Consider collapsing sparse categories.')
                                ))
                        }
                    }
                }, error = function(e) NULL)
            }

            grvar <- opts$grvar
            if (!is.null(grvar) && grvar %in% names(prepared_data) &&
                !is.null(group) && nzchar(group) && isTRUE(opts$proportiontest) &&
                !identical(opts$typestatistics, "bayes") &&
                !is.null(private$.applyRatioLengthGuard(opts$ratio, prepared_data, dep))) {
                shown <- !is.na(prepared_data[[grvar]])
                outcomes <- split(prepared_data[[dep]][shown], prepared_data[[grvar]][shown], drop = TRUE)
                absent <- vapply(outcomes, function(x) {
                    nlevels(droplevels(x)) < length(opts$ratio)
                }, logical(1L))
                if (any(absent))
                    private$.addNotice("WARNING", .("Within-group proportion tests omitted"),
                        sprintf(.("Split By panels without all outcome categories omit the within-group tests for the supplied proportions. Affected panels: %s."),
                                paste(names(outcomes)[absent], collapse = ", ")))
            }

            # Only 2x2 panels can show an exact result on the chart itself.
            if (!is.null(grvar) && !is.null(group) && nzchar(grvar) && nzchar(group) &&
                grvar %in% names(prepared_data) && !isTRUE(opts$paired) &&
                !identical(opts$typestatistics, "bayes")) {

                show_omnibus <- isTRUE(opts$resultssubtitle)
                lines_2x2 <- character()
                lines_large <- character()
                for (lv in levels(droplevels(as.factor(prepared_data[[grvar]])))) {
                    sub_df <- prepared_data[!is.na(prepared_data[[grvar]]) &
                                            prepared_data[[grvar]] == lv, , drop = FALSE]
                    r <- tryCatch({
                        cv <- opts$counts
                        tb <- if (!is.null(cv) && nzchar(cv)) {
                            sub_df[[dep]] <- droplevels(as.factor(sub_df[[dep]]))
                            sub_df[[group]] <- droplevels(as.factor(sub_df[[group]]))
                            f <- paste(jmvcore::composeTerm(cv), "~", jmvcore::composeTerm(dep),
                                       "+", jmvcore::composeTerm(group))
                            stats::xtabs(jmvcore::asFormula(f), data = sub_df)
                        } else table(droplevels(as.factor(sub_df[[dep]])),
                                     droplevels(as.factor(sub_df[[group]])))
                        if (nrow(tb) < 2L || ncol(tb) < 2L) NULL
                        else if (!any(suppressWarnings(chisq.test(tb)$expected) < 5)) NULL
                        else {
                            fp <- if (show_omnibus && prod(dim(tb)) <= 30) {
                                tryCatch(stats::fisher.test(tb)$p.value, error = function(e) NA_real_)
                            } else NA_real_
                            txt <- if (is.finite(fp))
                                sprintf("%s: %s", lv, private$.fmtP(fp, html = FALSE))
                            else
                                sprintf(.("%s: sparse contingency table (expected cell counts < 5)"), lv)
                            list(is_2x2 = identical(dim(tb), c(2L, 2L)), text = txt)
                        }
                    }, error = function(e) NULL)
                    if (!is.null(r)) {
                        if (isTRUE(r$is_2x2)) lines_2x2 <- c(lines_2x2, r$text)
                        else lines_large <- c(lines_large, r$text)
                    }
                }

                if (length(lines_2x2) && show_omnibus)
                    private$.addNotice("INFO", .("Fisher's exact test used in sparse 2x2 Split By panels"),
                        paste0(sprintf(.('In %d sparse 2x2 Split By panel(s) (expected cell counts < 5), the chart subtitle displays Fisher\'s exact test instead of Pearson\'s chi-squared test:'),
                                       length(lines_2x2)),
                               " ", paste(lines_2x2, collapse = "; "), "."))
                if (length(lines_large) && show_omnibus)
                    private$.addNotice("WARNING", .('Split By panels: use these exact p-values'),
                        paste0(sprintf(.('In %d larger Split By panel(s) the expected cell counts are below 5, so the chi-square test on the chart is unreliable there. Fisher\'s exact test gives:'),
                                       length(lines_large)),
                               " ", paste(lines_large, collapse = "; "), "."))
                else if ((length(lines_2x2) || length(lines_large)) && !show_omnibus) {
                    all_lines <- c(lines_2x2, lines_large)
                    private$.addNotice("WARNING", .('Low expected cell counts in Split By panels'),
                        paste0(paste(all_lines, collapse = "; "), "."))
                }
            }

            # paired disables the single-variable chart; say so where it is seen.
            if (isTRUE(self$options$paired))
                private$.addNotice("WARNING", .('Single-variable pie chart not shown'),
                    .('The paired/repeated-measures option requires a two-way (grouped) comparison, so the single-variable pie chart cannot be drawn. Disable the "Paired" option to display this chart, or read the paired result from the grouped charts.'))

            # .validatePairedData ran only inside .plot2/.plot4, i.e. during
            # .plot(), so a paired request on a table that is not 2x2 drew
            # nothing and said nothing. Raise its verdict here as well.
            if (isTRUE(self$options$paired)) {
                if (!private$.isMcNemar()) {
                    private$.addNotice("WARNING", .('Pairing not used by the Bayesian analysis'),
                        .('The Bayesian contingency analysis has no paired version: the chart shows a Bayes factor for independence of the two variables, not a test of change between the paired measurements. Choose a type of statistic other than Bayes for McNemar\'s test.'))
                } else {
                    v <- private$.validatePairedData(prepared_data, dep, group)
                    m <- private$.pairedDiscordant(prepared_data, dep, group, self$options$counts)
                    if (!v$valid) {
                        private$.addNotice("WARNING", .('Paired analysis not shown'), v$message)
                    } else if (!is.null(m)) {
                        # How much information the discordant pairs carry, not a validity
                        # cut-off. With m pairs the asymptotic statistic is at most m, so
                        # its smallest p is P(chi2(1) > m): m <= 3 cannot reach 0.05.
                        if (m == 0)
                            private$.addNotice("WARNING", .('No discordant pairs'),
                                .('Every pair falls in the same category on both measurements, so McNemar\'s test has no information: p is 1 by convention and no test result is shown on the chart.'))
                        else if (stats::pchisq(m, df = 1, lower.tail = FALSE) >= 0.05)
                            private$.addNotice("WARNING", .('Too few discordant pairs to reach p < 0.05'),
                                if (m == 1)
                                    .('Only 1 discordant pair: McNemar\'s test cannot reach p < 0.05, so its non-significant result says nothing about whether the proportions changed.')
                                else
                                    sprintf(.('Only %d discordant pairs: with so few, McNemar\'s test cannot reach p < 0.05 whatever their split, so its non-significant result says nothing about whether the proportions changed.'), m))
                        else if (m < 10)
                            private$.addNotice("INFO", .('Few discordant pairs'),
                                sprintf(.('Only %d discordant pairs, so McNemar\'s test has little power here; a non-significant result does not show that the proportions are the same.'), m))
                    }
                }

                if (!is.null(grvar) && nzchar(grvar) && grvar %in% names(prepared_data) &&
                    !is.null(group) && nzchar(group) && private$.isMcNemar()) {
                    split_pair_notes <- character()
                    for (lv in levels(droplevels(as.factor(prepared_data[[grvar]])))) {
                        sub_df <- prepared_data[!is.na(prepared_data[[grvar]]) &
                                                prepared_data[[grvar]] == lv, , drop = FALSE]
                        if (nrow(sub_df) == 0) next
                        v_sub <- private$.validatePairedData(sub_df, dep, group)
                        m_sub <- private$.pairedDiscordant(sub_df, dep, group, self$options$counts)
                        if (!v_sub$valid) {
                            split_pair_notes <- c(split_pair_notes, sprintf("%s: %s", lv, v_sub$message))
                        } else if (!is.null(m_sub)) {
                            if (m_sub == 0) {
                                split_pair_notes <- c(split_pair_notes,
                                    sprintf(.("%s: No discordant pairs (no test result shown)."), lv))
                            } else if (stats::pchisq(m_sub, df = 1, lower.tail = FALSE) >= 0.05) {
                                split_pair_notes <- c(split_pair_notes,
                                    sprintf(.("%s: Only %d discordant pair(s) (cannot reach p < 0.05)."), lv, m_sub))
                            } else if (m_sub < 10) {
                                split_pair_notes <- c(split_pair_notes,
                                    sprintf(.("%s: Only %d discordant pairs (low power)."), lv, m_sub))
                            }
                        }
                    }
                    if (length(split_pair_notes) > 0) {
                        private$.addNotice("WARNING", .('Split By paired panels'),
                            paste(split_pair_notes, collapse = " "))
                    }
                }
            }

            if (!is.null(grvar) && nzchar(grvar) &&
                grvar %in% c(dep, if (!is.null(group) && nzchar(group)) group)) {
                private$.addNotice("STRONG_WARNING", .('Split variable duplicates another role'),
                    sprintf(.('\'%s\' is selected as Split By as well as the outcome or grouping variable, so split panels cannot be drawn. Choose a distinct Split By variable.'),
                            grvar))
            } else if (!is.null(grvar) && nzchar(grvar) && grvar %in% names(prepared_data)) {
                n_gr_na <- sum(is.na(prepared_data[[grvar]]))
                if (n_gr_na > 0L) {
                    freq <- if (!is.null(opts$counts) && nzchar(opts$counts))
                        prepared_data[[opts$counts]] else rep(1, nrow(prepared_data))
                    private$.addNotice("INFO", .("Pooled and split samples"), .fmt(
                        .("The pooled pie chart uses {total} observations, including those missing Split By. The split panels use {used} observations with a known split value."),
                        total = sum(freq), used = sum(freq[!is.na(prepared_data[[grvar]])])))
                    private$.addNotice("INFO", .('Missing values in Split By excluded from split panels'),
                        sprintf(.('%d row(s) had missing values in Split By (\'%s\') and were excluded from the split-panel chart.'),
                                n_gr_na, grvar))
                }
                if (isTRUE(self$options$addGGPubrDonut)) {
                    private$.addNotice("INFO", .('Donut chart not split'),
                        sprintf(.('The supplementary donut chart displays the overall distribution and is not split by \'%s\'.'),
                                grvar))
                }
            }

            # Rows excluded for missing values. Previously written into `todo`
            # by .prepareData() and immediately overwritten by .run()'s status
            # message, so the exclusion was never seen.
            di <- private$.droppedInfo
            if (!is.null(di) && isTRUE(di$n_dropped > 0)) {
                private$.addNotice("INFO", .('Missing values excluded'),
                    sprintf(.('%d of %d rows (%.1f%%) were excluded because of missing values in the analysis variables: %s.'),
                            as.integer(di$n_dropped), as.integer(di$n_before),
                            100 * di$n_dropped / di$n_before,
                            paste(di$vars, collapse = ", ")))
            }

            if (isTRUE(self$options$messages)) {
                opts <- private$.effectiveOptionsList()
                private$.addNotice("INFO", .("Analysis settings"),
                    .fmt(.("Effective statistical method: {method}. Paired: {paired}. Confidence level: {ci}%."),
                         method = private$.testName(opts, prepared_data),
                         paired = if (isTRUE(opts$paired)) .("Yes") else .("No"),
                         ci = sprintf("%.1f", 100 * opts$conflevel)))
            }
            private$.renderNotices()
        },

        .run = function() {

            private$.gofWarning <- NULL
            # Reset notices at the top of every run so stale messages from a
            # previous state (e.g. a paired-validation failure the user has since
            # fixed) are cleared; .emitRunNotices() re-populates and re-renders
            # near the end of the run.
            private$.noticeList <- list()
            private$.renderNotices()

            # Initial Message ----
            # CRITICAL FIX: Check for zero-length character vectors
            if ( is.null(self$options$dep) ||
                 length(self$options$dep) == 0 ||
                 (length(self$options$dep) == 1 && self$options$dep == "") ) {

                private$.generateClinicalPanels()

                # Welcome panel (self$results$todo) ----
                todo <- glue::glue(
                "<br>{welcome}
                <br><br>
                {description}
                <br><br>
                {documentation}
                <br>
                {citation}
                <br><hr>",
                welcome = .('Welcome to jjstatsplot'),
                description = .('This tool will help you generate Pie Charts with statistical analysis.'),
                documentation = .('This function uses ggplot2 and ggstatsplot packages. See documentations <a href = \'https://www.indrapatil.com/ggstatsplot/reference/ggpiestats.html\' target=\'_blank\'>ggpiestats</a> and <a href = \'https://www.indrapatil.com/ggstatsplot/reference/grouped_ggpiestats.html\' target=\'_blank\'>grouped_ggpiestats</a>.'),
                citation = .('Please cite jamovi and the packages as given below.')
                )

                self$results$todo$setContent(todo)
                return()

            } else {
                
                # Enhanced data validation with better error messages and caching
                tryCatch({
                    # Basic data check
                    if (nrow(self$data) == 0) {
                        jmvcore::reject(.('Dataset is empty. Please ensure your data contains observations.'))
                    }
                    
            # Use cached data validation and preparation
            start_time <- Sys.time()
            # Checkpoint before data validation and preparation
            private$.checkpoint()
            prepared_data <- private$.getCachedData()
            prep_time <- round(difftime(Sys.time(), start_time, units = "secs"), 2)

            opts <- private$.effectiveOptionsList()
            if (!identical(opts$typestatistics, "bayes")) {
                eligible <- if (private$.isMcNemar()) function(d) {
                    isTRUE(private$.validatePairedData(d, opts$dep, opts$group)$valid)
                } else NULL
                private$.gofWarning <- .jjSparseGof(prepared_data, opts$dep, opts$group,
                    opts$grvar, opts$counts,
                    private$.applyRatioLengthGuard(opts$ratio, prepared_data, opts$dep),
                    overall = opts$resultssubtitle && !opts$paired,
                    within = opts$proportiontest, pie = TRUE, valid_panel = eligible)
                if (!is.null(private$.gofWarning))
                    private$.addNotice("STRONG_WARNING", .("Sparse goodness-of-fit expectations"),
                                       private$.gofWarning)
            }

            # Refresh clinical panels with the validated, prepared dataset so
            # Assumptions and Copy-Ready Report agree with the plotted data.
            private$.generateClinicalPanels(prepared_data)
                    
                    # Performance warnings
                    eff_opts <- private$.effectiveOptionsList()
                    perf_warning <- ""
                    if (identical(eff_opts$typestatistics, "bayes")) {
                        perf_warning <- paste0("<br> <b>", .('Performance Note:'), "</b> ", .('Bayesian analysis is computationally intensive.'), "<br>")
                    }

                    # Status message: whole translated sentences (audit 2026-12-21 [LOW]).
                    dep_h <- htmltools::htmlEscape(self$options$dep)
                    has_group <- !is.null(self$options$group) && self$options$group != ""
                    has_split <- !is.null(self$options$grvar) && self$options$grvar != ""
                    group_h <- if (has_group) htmltools::htmlEscape(self$options$group) else ""
                    split_h <- if (has_split) htmltools::htmlEscape(self$options$grvar) else ""
                    ready_line <- if (has_group && has_split) {
                        .fmt(.('Pie chart analysis ready for {dep}, grouped by {group} and split by {split}.'),
                             dep = dep_h, group = group_h, split = split_h)
                    } else if (has_group) {
                        .fmt(.('Pie chart analysis ready for {dep}, grouped by {group}.'), dep = dep_h, group = group_h)
                    } else if (has_split) {
                        .fmt(.('Pie chart analysis ready for {dep}, split by {split}.'), dep = dep_h, split = split_h)
                    } else {
                        .fmt(.('Pie chart analysis ready for {dep}.'), dep = dep_h)
                    }

                    obs_count <- if (!is.null(self$options$counts) && nzchar(self$options$counts) &&
                                     self$options$counts %in% names(prepared_data) &&
                                     is.numeric(prepared_data[[self$options$counts]])) {
                        sum(prepared_data[[self$options$counts]], na.rm = TRUE)
                    } else {
                        nrow(prepared_data)
                    }

                    todo <- paste0(
                        "<br>", ready_line, "<br>",
                        "<br>", .fmt(.("Data prepared: {nEffective} observations."), nEffective = obs_count), "<br>",
                        "<br>", .fmt(.("Statistical method: {method}."),
                                     method = private$.testName(eff_opts, prepared_data)), "<br>",
                        perf_warning,
                        if (prep_time > 0.1)
                            paste0("<br>", .fmt(.("Preparation time: {time} seconds."), time = prep_time), "<br>")
                        else "",
                        "<hr>")

                    self$results$todo$setContent(todo)

                    # Emit the data-dependent notices HERE, in .run(). They were
                    # previously raised from .plot1/.plot2/.plot4, i.e. during
                    # .plot(), where jamovi has already composed the results panel
                    # and discards them - so every ratio complaint was invisible.
                    private$.emitRunNotices(prepared_data)

                }, error = function(e) {
                    # Reset cache on error, then let jamovi present the
                    # jmvcore::reject() message once. Writing a second HTML
                    # error card into `todo` duplicated it (notices guide 13.6).
                    private$.processedData <- NULL
                    private$.validation_passed <- FALSE
                    private$.droppedInfo <- NULL
                    if (identical(e$code, "restart")) stop(e)
                    for (name in c("todo", "summary", "assumptions", "interpretation", "report"))
                        self$results[[name]]$setContent("<div></div>")
                    stop(e)
                })
                
                # Add checkpoint for user feedback
                private$.checkpoint()
            }
        }


        # the plot1 function ----


        ,
        .plot1 = function(image, ggtheme, theme, ...) {

            # The Bayesian contingency test samples its posterior, and a frequentist run with
            # the Bayes factor message draws one too: seed them and name the seed.
            withr::local_seed(self$options$seed)

            # Validation ----
            # CRITICAL FIX: Check for zero-length character vectors
            if ( is.null(self$options$dep) ||
                 length(self$options$dep) == 0 ||
                 (length(self$options$dep) == 1 && self$options$dep == "") )
                return()

            # Use cached data for performance with error handling
            tryCatch({
                mydata <- private$.getCachedData()
            }, error = function(e) {
                if (identical(e$code, "restart")) stop(e)
                jmvcore::reject(.("Data preparation failed in plot1: {err}"), err = conditionMessage(e))
            })

            tryCatch({
                options_data <- private$.prepareOptions()
            }, error = function(e) {
                jmvcore::reject(.("Options preparation failed in plot1: {err}"), err = conditionMessage(e))
            })

            dep <- options_data$dep


            # ggpiestats ----
            # https://www.indrapatil.com/ggstatsplot/reference/ggpiestats.html



            # Get counts variable if specified
            counts_var <- if (!is.null(options_data$counts) && options_data$counts != "") {
                options_data$counts
            } else {
                NULL
            }
            # ggpiestats tidy-selects `counts`; passing a character variable by
            # name triggers tidyselect's "external vector" deprecation warning.
            counts_sym <- if (!is.null(counts_var)) rlang::sym(counts_var) else NULL

            # plot1 has no grouping variable (y = NULL), so paired does not apply.
            # r.yaml hides plot1 when paired is on, and .emitRunNotices() explains
            # why; a notice raised here (during .plot()) would be discarded.
            if (options_data$paired)
                return()

            # Guard: expected proportions must match the number of outcome levels.
            # Keep the result in a LOCAL (as .plot2/.plot4 do). Assigning NULL back
            # into options_data would delete the element, and a later `$ratio` read
            # would then partial-match a sibling key instead of returning NULL.
            ratio_vec <- private$.applyRatioLengthGuard(options_data[["ratio"]], mydata, dep)

            # Checkpoint before expensive statistical computation
            private$.checkpoint()

            al1 <- .aliasReservedCols(mydata, c(dep, if (!is.null(counts_var)) counts_var))
            x1_col <- al1$map[[dep]]
            c1_sym <- if (!is.null(counts_var) && counts_var %in% names(al1$map)) rlang::sym(al1$map[[counts_var]]) else NULL

            plot1 <-
                ggstatsplot::ggpiestats(
                    data = al1$data,
                    x = !!rlang::sym(x1_col),
                    y = NULL,
                    counts = !!c1_sym,
                    ratio = ratio_vec,
                    paired = FALSE,  # Always FALSE for single variable
                    type = options_data$typestatistics,
                    label = options_data$label,
                    label.args = list(alpha = 1, fill = "white"),
                    bf.message = options_data$bfmessage,
                    title = NULL,
                    subtitle = NULL,
                    caption = NULL,
                    conf.level = options_data$conflevel,
                    legend.title = if (!identical(x1_col, dep)) dep else NULL,
                    digits = options_data$digits,
                    digits.perc = options_data$digitsperc,
                    proportion.test = options_data$proportiontest,
                    ggtheme = private$.getPlotTheme(ggtheme),
                    palette = private$.selectPalette(mydata, dep),
                    ggplot.component = NULL,
                    results.subtitle = options_data$resultssubtitle
                    )
            plot1 <- private$.nearCutoffPlot(plot1, options_data$digits)

            if (isTRUE(options_data$resultssubtitle) &&
                (statsSeedMatters(options_data$typestatistics, "contingency") ||
                 captionSeedMatters(options_data$typestatistics, "contingency", 2L, options_data$bfmessage)))
                plot1 <- addSeedCaption(plot1, self, self$options$seed)

            # Print Plot1 ----

            print(plot1)
            TRUE

        },


        # the plot2 function ----


        .plot2 = function(image, ggtheme, theme, ...) {

            # The Bayesian contingency test samples its posterior, and a frequentist run with
            # the Bayes factor message draws one too: seed them and name the seed.
            withr::local_seed(self$options$seed)

            # Validation ----
            # CRITICAL FIX: Check for zero-length character vectors
            if ( is.null(self$options$dep) || length(self$options$dep) == 0 ||
                 (length(self$options$dep) == 1 && self$options$dep == "") ||
                 is.null(self$options$group) || length(self$options$group) == 0 ||
                 (length(self$options$group) == 1 && self$options$group == "") )
                return()

            # Use cached data for performance with error handling
            tryCatch({
                mydata <- private$.getCachedData()
                options_data <- private$.prepareOptions()
            }, error = function(e) {
                if (identical(e$code, "restart")) stop(e)
                jmvcore::reject(.("Plot preparation failed: {err}"), err = conditionMessage(e))
            })
            
            dep <- options_data$dep
            group <- options_data$group

            # ggpiestats ----
            # https://www.indrapatil.com/ggstatsplot/reference/ggpiestats.html

            # Get counts variable if specified
            counts_var <- if (!is.null(options_data$counts) && options_data$counts != "") {
                options_data$counts
            } else {
                NULL
            }
            counts_sym <- if (!is.null(counts_var)) rlang::sym(counts_var) else NULL

            # Guard: expected proportions must match the number of outcome levels
            ratio_vec <- private$.applyRatioLengthGuard(options_data$ratio, mydata, dep)

            # Invalid paired data (frequentist McNemar): draw nothing. The reason is
            # reported by .emitRunNotices() during .run(). Bayesian runs ignore `paired`.
            if (private$.isMcNemar()) {
                validation <- private$.validatePairedData(mydata, dep, group)
                if (!validation$valid)
                    return()
            }

            # The old "auto-switch to Fisher's exact" rewrote the user's chosen type
            # to "nonparametric" on a sparse 2x2. It bought nothing: measured,
            # ggpiestats returns the identical uncorrected Pearson chi2(1) = 4.47,
            # p = 0.03 for parametric, nonparametric and robust alike, because
            # statsExpressions routes every frequentist type to chi-square. So the
            # switch silently changed what the user asked for, returned the same
            # number, and led the report to label it "Fisher's exact test" - a test
            # that never ran. The exact p-value is now given in the Assumptions panel.
            override_type <- options_data$typestatistics

            # Checkpoint before expensive statistical computation
            private$.checkpoint()

            # Flush before the slow Bayesian computation. Do not write to `todo`
            # here: this runs during .plot(), where jamovi discards the update, and
            # under the R wrapper it overwrote the status written by .run(), which
            # already carries the Bayesian performance note.
            if (override_type == "bayes") {
                private$.checkpoint(flush = TRUE)
            }

            # If the chi-square on the subtitle would be invalid, swap in Fisher's
            # exact test rather than printing a number the Assumptions panel then
            # has to disown.
            exact_sub <- if (isTRUE(options_data$resultssubtitle))
                private$.exactSubtitle(mydata, dep, group, counts_var,
                                       options_data$conflevel, options_data$digits) else NULL

            al2 <- .aliasReservedCols(mydata, c(dep, group, if (!is.null(counts_var)) counts_var))
            x2_col <- al2$map[[dep]]
            y2_col <- al2$map[[group]]
            c2_sym <- if (!is.null(counts_var) && counts_var %in% names(al2$map)) rlang::sym(al2$map[[counts_var]]) else NULL

            plot2 <-
                ggstatsplot::ggpiestats(
                    data = al2$data,
                    x = !!rlang::sym(x2_col),
                    y = !!rlang::sym(y2_col),
                    counts = !!c2_sym,
                    ratio = ratio_vec,  # Use enhanced parsed ratio
                    paired = options_data$paired,
                    type = override_type,  # Use potentially overridden type
                    label = options_data$label,
                    label.args = list(alpha = 1, fill = "white"),
                    bf.message = options_data$bfmessage,
                    title = NULL,
                    subtitle = NULL,
                    caption = NULL,
                    conf.level = options_data$conflevel,
                    legend.title = if (!identical(x2_col, dep)) dep else NULL,
                    digits = options_data$digits,
                    digits.perc = options_data$digitsperc,
                    proportion.test = options_data$proportiontest,
                    ggtheme = private$.getPlotTheme(ggtheme),
                    palette = private$.selectPalette(mydata, dep),
                    ggplot.component = NULL,
                    results.subtitle = options_data$resultssubtitle && (is.null(exact_sub) || isTRUE(options_data$bfmessage))
                )

            plot2 <- private$.nearCutoffPlot(plot2, options_data$digits)
            if (!is.null(exact_sub))
                plot2 <- plot2 + ggplot2::labs(subtitle = exact_sub)


            if (isTRUE(options_data$resultssubtitle) &&
                (statsSeedMatters(options_data$typestatistics, "contingency") ||
                 (!isTRUE(options_data$paired) &&
                  captionSeedMatters(options_data$typestatistics, "contingency", 2L, options_data$bfmessage))))
                plot2 <- addSeedCaption(plot2, self, self$options$seed)

            # Print Plot2 ----
            print(plot2)
            TRUE
        },


        # the plot4 function ----




        .plot4 = function(image, ggtheme, theme, ...) {

            # The Bayesian contingency test samples its posterior, and a frequentist run with
            # the Bayes factor message draws one too: seed them and name the seed.
            withr::local_seed(self$options$seed)

            # Validation ----
            # CRITICAL FIX: Check for zero-length character vectors
            if ( is.null(self$options$dep) || length(self$options$dep) == 0 ||
                 (length(self$options$dep) == 1 && self$options$dep == "") ||
                 is.null(self$options$grvar) || length(self$options$grvar) == 0 ||
                 (length(self$options$grvar) == 1 && self$options$grvar == "") )
                return()

            # Use cached data for performance with error handling
            tryCatch({
                mydata <- private$.getCachedData()
                options_data <- private$.prepareOptions()
            }, error = function(e) {
                if (identical(e$code, "restart")) stop(e)
                jmvcore::reject(.("Grouped plot preparation failed: {err}"), err = conditionMessage(e))
            })
            
            dep <- options_data$dep
            group <- options_data$group
            grvar <- options_data$grvar
            has_group <- !is.null(group) && length(group) > 0 && nzchar(group)

            if (grvar %in% c(dep, if (has_group) group))
                return()

            if (!grvar %in% names(mydata))
                return()
            # Establish the intended null using the full analysis outcome levels
            # before removing cases with no split value.
            outcome_levels <- levels(mydata[[dep]])
            panel_palette <- private$.selectPalette(mydata, dep)
            full_ratio <- private$.applyRatioLengthGuard(options_data$ratio, mydata, dep)
            if (!has_group && is.null(full_ratio) && isTRUE(options_data$resultssubtitle)) {
                n_categories <- nlevels(mydata[[dep]])
                if (n_categories > 1L)
                    full_ratio <- rep.int(1 / n_categories, n_categories)
            }
            mydata <- mydata[!is.na(mydata[[grvar]]), , drop = FALSE]
            if (nrow(mydata) == 0)
                return()

            if ( !is.null(grvar) ) {

                selected_theme <- private$.getPlotTheme(ggtheme)

                counts_var <- if (!is.null(options_data$counts) && options_data$counts != "") {
                    options_data$counts
                } else {
                    NULL
                }
                counts_sym <- if (!is.null(counts_var)) rlang::sym(counts_var) else NULL

                # Invalid paired data (frequentist McNemar): draw nothing. .emitRunNotices() reports why.
                if (private$.isMcNemar()) {
                    if (!has_group) return()
                    validation <- private$.validatePairedData(mydata, dep, group)
                    if (!validation$valid)
                        return()
                }

                override_type <- options_data$typestatistics

                # Checkpoint before expensive grouped statistical computation
                private$.checkpoint()

                # Flush before the slow Bayesian computation (no `todo` write
                # during .plot(); see .plot2).
                if (override_type == "bayes") {
                    private$.checkpoint(flush = TRUE)
                }

                gr_levels <- levels(droplevels(as.factor(mydata[[grvar]])))
                plist <- list()
                for (lv in gr_levels) {
                    sub_df <- mydata[mydata[[grvar]] == lv, , drop = FALSE]
                    if (nrow(sub_df) == 0) next
                    if (private$.isMcNemar() && has_group) {
                        v_sub <- private$.validatePairedData(sub_df, dep, group)
                        if (!v_sub$valid) next
                        lev_d <- levels(droplevels(as.factor(sub_df[[dep]])))
                        lev_g <- levels(droplevels(as.factor(sub_df[[group]])))
                        shared_lev <- union(lev_d, lev_g)
                        sub_df[[dep]] <- factor(sub_df[[dep]], levels = shared_lev)
                        sub_df[[group]] <- factor(sub_df[[group]], levels = shared_lev)
                    } else if (has_group) {
                        sub_df[[dep]] <- droplevels(as.factor(sub_df[[dep]]))
                        sub_df[[group]] <- droplevels(as.factor(sub_df[[group]]))
                    }
                    if (nlevels(sub_df[[dep]]) < 1L) next
                    # Preserve the pooled level order for colors and equal-proportion
                    # tests. Omit incompatible custom tests as disclosed in .emitRunNotices.
                    # Association tests instead need the observed, nonempty margins.
                    ratio_sub <- if (has_group)
                        private$.applyRatioLengthGuard(full_ratio, sub_df, dep)
                    else full_ratio
                    proportion_test <- options_data$proportiontest &&
                        (is.null(full_ratio) || !is.null(ratio_sub))
                    exact_sub <- if (has_group && isTRUE(options_data$resultssubtitle))
                        private$.exactSubtitle(sub_df, dep, group, counts_var,
                                               options_data$conflevel, options_data$digits) else NULL
                    al4 <- .aliasReservedCols(sub_df, c(dep, if (has_group) group, if (!is.null(counts_var)) counts_var))
                    x4_col <- al4$map[[dep]]
                    y4_col <- if (has_group) al4$map[[group]] else NULL
                    c4_sym <- if (!is.null(counts_var) && counts_var %in% names(al4$map)) rlang::sym(al4$map[[counts_var]]) else NULL
                    lt4 <- if (!identical(x4_col, dep)) dep else NULL
                    p_sub <- if (has_group) {
                        draw_panel <- function(panel_data, subtitle, gof, ratio) ggstatsplot::ggpiestats(
                            data = panel_data,
                            x = !!rlang::sym(x4_col),
                            y = !!rlang::sym(y4_col),
                            counts = !!c4_sym,
                            type = override_type,
                            ratio = ratio,
                            paired = options_data$paired,
                            label = options_data$label,
                            digits = options_data$digits,
                            digits.perc = options_data$digitsperc,
                            conf.level = options_data$conflevel,
                            legend.title = lt4,
                            proportion.test = gof,
                            bf.message = options_data$bfmessage,
                            results.subtitle = subtitle,
                            title = paste0(grvar, ": ", lv),
                            ggtheme = selected_theme,
                            palette = panel_palette
                        )
                        can_test <- private$.isMcNemar() ||
                            (nlevels(sub_df[[dep]]) >= 2L && nlevels(sub_df[[group]]) >= 2L)
                        show_test <- options_data$resultssubtitle && can_test &&
                            (is.null(exact_sub) || isTRUE(options_data$bfmessage))
                        missing_levels <- !private$.isMcNemar() &&
                            !identical(levels(sub_df[[dep]]), outcome_levels)
                        display <- al4$data
                        if (missing_levels)
                            display[[x4_col]] <- factor(display[[x4_col]], levels = outcome_levels)
                        p_tmp <- draw_panel(display, show_test && !missing_levels,
                                            proportion_test, ratio_sub)
                        if (missing_levels && show_test) {
                            omnibus <- draw_panel(al4$data, TRUE, FALSE, NULL)
                            p_tmp <- p_tmp + ggplot2::labs(subtitle = omnibus$labels$subtitle,
                                                          caption = omnibus$labels$caption)
                            # Keep extract_stats() in agreement with the displayed subtitle.
                            for (field in c("subtitle_df", "caption_df", "mpc_df")) {
                                if (exists(field, envir = omnibus$plot_env, inherits = FALSE))
                                    assign(field, get(field, envir = omnibus$plot_env, inherits = FALSE),
                                           envir = p_tmp$plot_env)
                            }
                        }
                        if (!is.null(full_ratio) && is.null(ratio_sub)) {
                            # ggpiestats computes a hidden equal-null test even when
                            # disabled. Do not export it as a test of the custom null.
                            assign("onesample_df", NULL, envir = p_tmp$plot_env)
                        }
                        p_tmp <- private$.nearCutoffPlot(p_tmp, options_data$digits)
                        if (!is.null(exact_sub)) p_tmp <- p_tmp + ggplot2::labs(subtitle = exact_sub)
                        p_tmp
                    } else {
                        private$.nearCutoffPlot(ggstatsplot::ggpiestats(
                            data = al4$data,
                            x = !!rlang::sym(x4_col),
                            y = NULL,
                            counts = !!c4_sym,
                            type = override_type,
                            ratio = ratio_sub,
                            paired = FALSE,
                            label = options_data$label,
                            digits = options_data$digits,
                            digits.perc = options_data$digitsperc,
                            conf.level = options_data$conflevel,
                            legend.title = lt4,
                            proportion.test = options_data$proportiontest,
                            bf.message = options_data$bfmessage,
                            results.subtitle = options_data$resultssubtitle,
                            title = paste0(grvar, ": ", lv),
                            ggtheme = selected_theme,
                            palette = panel_palette
                        ), options_data$digits)
                    }
                    plist[[length(plist) + 1L]] <- p_sub
                }
                if (length(plist) == 0L) return()
                plot4 <- ggstatsplot::combine_plots(plotlist = plist)
            }


            if (isTRUE(options_data$resultssubtitle) &&
                (statsSeedMatters(options_data$typestatistics, "contingency") ||
                 (!isTRUE(options_data$paired) &&
                  captionSeedMatters(options_data$typestatistics, "contingency", 2L, options_data$bfmessage))))
                plot4 <- addSeedCaption(plot4, self, self$options$seed)

            # Print Plot4 ----
            print(plot4)
            TRUE
        },

        .plotDonut = function(image, ggtheme, theme, ...) {

            if (!self$options$addGGPubrDonut) return()
            # CRITICAL FIX: Check for zero-length character vectors
            if (is.null(self$options$dep) || length(self$options$dep) == 0 ||
                (length(self$options$dep) == 1 && self$options$dep == "")) return()

            # Use cached data
            tryCatch({
                mydata <- private$.getCachedData()
                options_data <- private$.prepareOptions()
            }, error = function(e) {
                if (identical(e$code, "restart")) stop(e)
                jmvcore::reject(.("Donut plot preparation failed: {err}"), err = conditionMessage(e))
            })
            
            dep <- options_data$dep
            group <- options_data$group
            if (private$.isMcNemar()) {
                validation <- private$.validatePairedData(mydata, dep, group)
                if (!validation$valid) {
                    return()
                }
            }
            
            # ggpubr parses aesthetic strings as expressions. Copy selected columns
            # into a fresh fixed-name frame before any aggregation or ggpubr call.
            # Original variable names remain display labels only.
            plot_data <- data.frame(.category = as.factor(mydata[[dep]]))
            has_group <- !is.null(group) && nzchar(group)
            if (has_group) plot_data$.group <- as.factor(mydata[[group]])
            has_counts <- !is.null(options_data$counts) && nzchar(options_data$counts)
            plot_data$.count <- if (has_counts) mydata[[options_data$counts]] else 1
            aggregation <- if (has_group) ".count ~ .category + .group" else ".count ~ .category"
            agg_table <- stats::xtabs(jmvcore::asFormula(aggregation), data = plot_data)
            plot_data <- as.data.frame(agg_table, responseName = ".count")
            plot_data <- plot_data[plot_data$.count > 0, , drop = FALSE]
            plot_data$.category <- droplevels(plot_data$.category)

            n_cats <- max(1L, nlevels(plot_data$.category))
            donut_pal <- ggpubr::get_palette(options_data$ggpubrDonutPalette, n_cats)

            plot <- ggpubr::ggdonutchart(
                plot_data,
                x = ".count",
                label = ".category",
                fill = ".category",
                color = "white",
                palette = donut_pal,
                lab.pos = "in",
                lab.font = "white"
            ) + ggplot2::labs(fill = dep)

            # Normalize each facet to a full circle and preserve within-group
            # label positions when the group totals differ.
            if (has_group) {
                df <- plot$data
                df$.category <- factor(df$.category, levels = levels(plot_data$.category))
                df <- df[order(df$.group, -as.integer(df$.category)), , drop = FALSE]
                grp_totals <- tapply(df$.count, df$.group, sum)
                if (length(unique(grp_totals[!is.na(grp_totals)])) > 1L)
                    df$.count <- 100 * df$.count / as.numeric(grp_totals[as.character(df$.group)])
                df$.lab.ypos. <- stats::ave(df$.count, df$.group,
                                           FUN = function(v) cumsum(v) - 0.5 * v)
                plot$data <- df
                plot$layers[[1]]$data <- df
                plot <- plot + ggplot2::facet_wrap(jmvcore::asFormula("~ .group"))
            }

            print(plot)
            TRUE
        },

        .sourcifyOption = function(option) {
            if (!option$name %in% setdiff(names(formals(jjpiestats)), "data"))
                return("")
            val <- option$value
            if (is.null(val) || is.list(val) || length(val) == 0)
                return("")
            if (identical(val, option$default))
                return("")
            if (is.character(val)) {
                if (all(!nzchar(val)))
                    return("")
                escaped <- encodeString(val, quote = '"')
                val_str <- if (length(escaped) == 1L) {
                    escaped
                } else {
                    paste0("c(", paste(escaped, collapse = ", "), ")")
                }
                return(paste0(option$name, " = ", val_str))
            }
            super$.sourcifyOption(option)
        }

    ), # End of private list
    public = list(
        #' @description
        #' Generate R source code for Pie Chart Statistics analysis
        #' @return Character string with R syntax for reproducible analysis
        asSource = function() {
            # Build the argument list in option-declaration order via
            # private$.sourcifyOption(), which filters against declared formals,
            # suppresses list values, and escapes all character values (including
            # variable names) with encodeString(..., quote = '"').
            args <- character(0)
            for (option in private$.options$options) {
                if (option$name == 'data')
                    next
                as <- private$.sourcifyOption(option)
                if (!identical(as, ''))
                    args <- c(args, as)
            }

            # Get package name dynamically
            pkg_name <- utils::packageName()
            if (is.null(pkg_name)) pkg_name <- "ClinicoPath"  # fallback

            # Build complete function call
            paste0(pkg_name, '::jjpiestats(\n    data = data',
                   if (length(args)) paste0(',\n    ', paste(args, collapse = ',\n    ')) else '',
                   ')')
        }
    ) # End of public list
)
