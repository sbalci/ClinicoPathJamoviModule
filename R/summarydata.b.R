#' @title Summary of Continuous Variables with Distribution Diagnostics
#' @return Numerical statistics, visual summaries and optional distribution diagnostics.
#'
#' @importFrom R6 R6Class
#' @import jmvcore
#' @importFrom gt gt tab_header fmt_number cols_label md cells_column_labels cell_text tab_style opt_stylize tab_options
#' @importFrom gtExtras gt_plt_summary
#' @importFrom htmltools HTML
#' @importFrom moments kurtosis skewness
#' @importFrom svglite svglite
#' @importFrom ggplot2 aes ggplot
#' @importFrom rlang .data
#' @noRd
NULL

summarydataClass <- if (requireNamespace("jmvcore")) R6::R6Class("summarydataClass",
    inherit = summarydataBase,
    public = list(
        init = function(noThrow = FALSE) {
            if (identical(self$status, "none"))
                private$.data <- .descriptivesInput(private$.data, self$options)
            super$init(noThrow = noThrow)
        }
    ),
    private = list(

        # Escape character values (including OptionVariables column names) and drop
        # undeclared option names or list payloads when exporting R syntax, so
        # crafted CSV headers or saved .omv options cannot inject R arguments.
        .sourcifyOption = function(option) {
            if (option$name == "data")
                return("data = data")
            if (!option$name %in% names(formals(summarydata)))
                return("")
            value <- option$value
            if (is.list(value) || is.environment(value))
                return("")
            if (identical(value, option$default))
                return("")
            if (is.character(value)) {
                if (length(value) == 0L || anyNA(value))
                    return("")
                encoded <- encodeString(value, quote = '"')
                rhs <- if (length(encoded) == 1L) encoded else paste0("c(", paste(encoded, collapse = ", "), ")")
                return(paste0(option$name, " = ", rhs))
            }
            super$.sourcifyOption(option)
        },

        # Per-run cache of Shapiro-Wilk results keyed by variable name
        .shapiroCache = NULL,

        # Keep native notices deduplicated within each run.
        .noticeList = list(),
        .checking = FALSE,   # TRUE while .run() validates: a refused run must not show its warnings

        .addNotice = function(type, title, content) {
            duplicate <- vapply(private$.noticeList, function(notice) {
                identical(notice$type, type) &&
                    identical(notice$title, title) &&
                    identical(notice$content, content)
            }, logical(1))
            if (any(duplicate))
                return()

            private$.noticeList[[length(private$.noticeList) + 1]] <- list(
                type = type, title = title, content = content)
            # Render immediately so an early-return path still shows the notice.
            if (!private$.checking) private$.renderNotices()
        },

        .renderNotices = function() {
            .renderNativeNotices(self, private$.noticeList)
        },

        # Blank every result item written by the previous run. jamovi does not reset result
        # items between runs, so without this a panel would keep the text of a variable the
        # user has already deselected.
        .clearComputedOutputs = function() {
            for (item in c("text", "text1", "clinicalInterpretation", "aboutAnalysis",
                           "outlierReport", "reportSentences", "glossary"))
                self$results[[item]]$setContent("<div></div>")
            self$results$distributionPlots$setState(NULL)
        },

        # One row per selected variable, also for one that cannot be summarized.
        .layoutStatistics = function() {
            vars <- unique(as.character(self$options$vars))
            labels <- lapply(vars, function(v) list(variable = .descriptivesCellText(v)))
            .layoutRows(self$results$statistics, vars, labels)
            .layoutRows(self$results$distribution, vars, labels)
        },

        .init = function() {
            if (length(self$options$vars) <= 200L) private$.layoutStatistics()
            size <- private$.distributionPlotSize(length(unique(self$options$vars)))
            self$results$distributionPlots$setSize(size[1], size[2])
        },

        # Show the collected notices and clear the previous results, once a run is
        # accepted or when no variable is chosen.
        .startRun = function() {
            private$.checking <- FALSE
            private$.renderNotices()
            private$.layoutStatistics()
            private$.clearComputedOutputs()
        },

        # The guidance panels that need no data.
        .fillGuidance = function() {
            if (!self$options$show_guidance) return()
            self$results$aboutAnalysis$setContent(private$.generateAboutContent())
            self$results$glossary$setContent(private$.generateGlossary())
        },

        .showWelcome = function() {
            private$.startRun()
            intro_msg <- paste0(
                "<h3>", .("Welcome to ClinicoPath Descriptives!"), "</h3>",
                "<p>", .("This tool generates descriptive statistics for numeric variables. Select one or more continuous variables from the options panel."), "</p>",
                "<p>", .("Enable Distribution diagnostics to inspect normality, skewness, and kurtosis."), "</p>"
            )
            self$results$todo$setContent(intro_msg)
            private$.fillGuidance()
        },

        .run = function() {
            # Reset per-run state (the R6 instance persists across runs).
            private$.shapiroCache <- list()
            private$.noticeList <- list()
            # Check if variables have been selected. If not, display a welcoming message with instructions.
            if (length(self$options$vars) == 0) {
                private$.showWelcome()
                return()
            }
            # Every reject() comes before the first write, so a refused run leaves the previous
            # results in place for jamovi to grey.
            private$.checking <- TRUE
            # The condition is zero ROWS, not zero complete rows - the two send
            # a user looking in completely different places, and the usual cause
            # of an empty frame here is an over-restrictive row filter.
            if (nrow(self$data) == 0) {
                jmvcore::reject(
                    .("The dataset has no rows. If a row filter is active, check that it does not exclude every case."),
                    code = "empty_data"
                )
            }

            if (!is.null(attr(self$data, "jmv-weights", exact = TRUE))) {
                private$.addNotice(
                    "INFO",
                    .("Weights not supported"),
                    .("Active dataset weights are ignored by this analysis; all descriptive statistics, distribution diagnostics, and outlier flags are computed unweighted per row.")
                )
            }
            
            vars <- self$options$vars

            run_data <- private$.numericInput(vars)
            vars_to_remove <- private$.excludeUnusable(vars, run_data)
            vars <- setdiff(vars, vars_to_remove)

            if (length(vars) == 0L) {
                jmvcore::reject(
                    .("No usable numeric variables remain. Every selected variable is nonnumeric or entirely missing. Check the selection and active filters."),
                    code = "no_usable_variables")
            }

            private$.startRun()
            # Clear any introductory message if variables are selected.
            self$results$todo$setContent("<div></div>")

            for (var in vars_to_remove) {
                reason <- if (is.numeric(run_data[[var]])) .("Every value of this variable is missing.")
                          else .("This variable is not numeric.")
                for (table in c("statistics", "distribution"))
                    .blankRow(self$results[[table]], var, list(variable = .descriptivesCellText(var)),
                              "variable", reason)
            }
            private$.noteThinVariables(vars, run_data)
            private$.noteFarValues(run_data, vars)
            private$.noteTables()

            private$.fillStatistics(vars, run_data)
            diagnostics <- if (self$options$distr) private$.fillDistribution(vars, run_data)
            if (self$options$distribution_plots)
                private$.prepareDistributionPlots(vars, run_data)

            if (self$options$summary_text)
                # One string: setContent() writes a non-repeated protobuf field, so a longer
                # vector (several variables) fails to serialize.
                self$results$text$setContent(paste(vapply(vars, function(v)
                    private$.summarizeVariable(v, run_data[[v]], diagnostics[[v]]), character(1)),
                    collapse = ""))
            if (self$options$styledTable)
                self$results$text1$setContent(private$.visualSummary(run_data, vars))

            private$.fillGuidance()
            if (self$options$show_guidance)
                self$results$clinicalInterpretation$setContent(
                    private$.generateClinicalInterpretation(
                        vars, run_data, n_excluded = length(vars_to_remove)))
            if (self$options$outliers)
                self$results$outlierReport$setContent(private$.generateOutlierReport(vars, run_data))
            if (self$options$report_sentences)
                self$results$reportSentences$setContent(private$.generateReportSentences(vars, run_data))
        },

        .noteTables = function() {
            self$results$statistics$setNote("rows",
                .("Each variable uses its own non-missing values, one per row, without weights. If a patient has several rows (blocks, cores, specimens or visits), aggregate to one row per patient before reading these as patient-level results."),
                init = FALSE)
            self$results$distribution$setNote("reading",
                .("Shapiro-Wilk tests for a departure from the normal distribution. A p-value of 0.05 or less is evidence of a departure; a larger one does not establish normality. Skewness is 0 for a symmetric distribution and Pearson kurtosis is 3 for a normal one (both Type 1, method of moments)."),
                init = FALSE)
        },

        .fillStatistics = function(vars, dataset) {
            for (var in vars) {
                private$.checkpoint(flush = FALSE)
                x <- as.numeric(dataset[[var]])
                m <- private$.measures(x)$value
                values <- list(
                    variable = .descriptivesCellText(var), n = sum(!is.na(x)), missing = sum(is.na(x)),
                    mean = m[["mean"]], sd = m[["sd"]], minimum = m[["min"]], q1 = m[["q1"]],
                    median = m[["median"]], q3 = m[["q3"]], maximum = m[["max"]])
                self$results$statistics$setRow(rowKey = var, values = values)
                .footnoteMissingCells(self$results$statistics, var, values["sd"],
                    if (values$n < 2L) .("A single value has no standard deviation.")
                    else .("The standard deviation could not be computed."))
            }
        },

        # Shapiro-Wilk, skewness and kurtosis of every variable; the values are returned for the sentences.
        .fillDistribution = function(vars, dataset) {
            table <- self$results$distribution
            out <- list()
            for (var in vars) {
                # Shapiro-Wilk runs per variable at up to n = 5000; yield here so
                # jamovi can process option changes and cancellations.
                private$.checkpoint(flush = FALSE)
                d <- private$.diagnose(var, dataset[[var]])
                table$setRow(rowKey = var, values = list(
                    variable = .descriptivesCellText(var), w = d$w, p = d$p,
                    skewness = d$skewness, kurtosis = d$kurtosis))
                .footnoteMissingCells(table, var, d[c("w", "p")], d$text)
                .footnoteMissingCells(table, var, d["skewness"],
                    .("Skewness needs at least 3 values that are not all identical."))
                .footnoteMissingCells(table, var, d["kurtosis"],
                    .("Kurtosis needs at least 4 values that are not all identical."))
                out[[var]] <- d
            }
            # Count only the tests reported above, excluding skipped or failed tests.
            if (sum(vapply(out, function(d) !is.na(d$p), logical(1))) > 1L)
                private$.addNotice(
                    "INFO",
                    .("Multiple distribution diagnostics"),
                    .("Shapiro-Wilk tests are reported for eligible variables without multiplicity adjustment. Treat these as exploratory distribution checks, not confirmatory hypothesis tests, and interpret them with the visual summaries.")
                )
            out
        },

        # A whole-number column that jamovi holds as Nominal or Ordinal
        # arrives as a factor carrying its recorded values; toNumeric()
        # returns those values (never the level codes). A plain factor or
        # text column has no values attribute and is still excluded below.
        .numericInput = function(vars) {
            run_data <- self$data
            for (var in vars) {
                if (!is.null(attr(run_data[[var]], "values", exact = TRUE))) {
                    converted <- jmvcore::toNumeric(run_data[[var]])
                    if (is.numeric(converted)) run_data[[var]] <- converted
                }
            }
            run_data
        },

        # Names of the variables that are not numeric or hold no value, each named in a notice.
        .excludeUnusable = function(vars, run_data) {
            vars_to_remove <- c()
            # Everything downstream of this loop assumes var_list holds numeric
            # columns with at least one non-missing value. Do not relax it.
            for (var in vars) {
                if (!is.numeric(run_data[[var]])) {
                    vars_to_remove <- c(vars_to_remove, var)
                    private$.addNotice("STRONG_WARNING", .("Variable excluded"),
                        private$.fmtVar(
                            .("{variable} was excluded from the summary because it is not a numeric column. Change its measure type to continuous, or remove it from the Variables list."),
                            var, escape = FALSE))
                } else if (all(is.na(run_data[[var]]))) {
                    vars_to_remove <- c(vars_to_remove, var)
                    private$.addNotice("STRONG_WARNING", .("Variable excluded"),
                        private$.fmtVar(
                            .("{variable} was excluded from the summary because every value in it is missing. Check the import and any active row filter for this column."),
                            var, escape = FALSE))
                }
            }
            vars_to_remove
        },

        # Summaries use each variable's own non-missing observations rather
        # than a common complete-case subset. Surface conditions that make
        # those variable-specific estimates especially easy to overinterpret.
        .noteThinVariables = function(vars, run_data) {
            for (var in vars) {
                n_total <- length(run_data[[var]])
                n_valid <- sum(!is.na(run_data[[var]]))
                n_missing <- n_total - n_valid
                missing_pct <- if (n_total > 0) 100 * n_missing / n_total else 0

                if (missing_pct > 20) {
                    private$.addNotice(
                        "STRONG_WARNING",
                        .("High missingness"),
                        private$.fmtVar(
                            if (n_missing == 1L && n_valid == 1L) {
                                .("{variable} has 1 missing value among {total} records ({percent}%); estimates use the single available observation and may not represent the full dataset. Review the missing-data mechanism before interpretation.")
                            } else if (n_missing == 1L) {
                                .("{variable} has 1 missing value among {total} records ({percent}%); estimates use the {available} available observations and may not represent the full dataset. Review the missing-data mechanism before interpretation.")
                            } else if (n_valid == 1L) {
                                .("{variable} has {missing} missing values among {total} records ({percent}%); estimates use the single available observation and may not represent the full dataset. Review the missing-data mechanism before interpretation.")
                            } else {
                                .("{variable} has {missing} missing values among {total} records ({percent}%); estimates use the {available} available observations and may not represent the full dataset. Review the missing-data mechanism before interpretation.")
                            },
                            var,
                            missing = n_missing,
                            total = n_total,
                            percent = private$.fmtPct(missing_pct, thresholds = 20),
                            available = n_valid,
                            escape = FALSE
                        )
                    )
                }

                if (n_valid == 1L) {
                    private$.addNotice(
                        "STRONG_WARNING",
                        .("Very small sample"),
                        private$.fmtVar(
                            .("{variable} has only 1 non-missing observation; descriptive estimates are unstable, normality cannot be assessed, and the output should not be used for clinical inference."),
                            var,
                            escape = FALSE
                        )
                    )
                } else if (n_valid < 3) {
                    private$.addNotice(
                        "STRONG_WARNING",
                        .("Very small sample"),
                        private$.fmtVar(
                            .("{variable} has only {available} non-missing observations; descriptive estimates are unstable, normality cannot be assessed, and the output should not be used for clinical inference."),
                            var,
                            available = n_valid,
                            escape = FALSE
                        )
                    )
                }
            }
        },

        # The statistics of one variable as one sentence, with its diagnostics when they were asked for.
        .summarizeVariable = function(myvar, x, diagnostics = NULL) {
            n_x <- sum(!is.na(x))
            missing_x <- sum(is.na(x))
            m <- as.list(private$.measures(x)$text)
            dist_text <- if (is.null(diagnostics)) "" else private$.distributionText(myvar, diagnostics)
            # A single observation has no standard deviation; printing
            # "Mean 5.00 \u{00B1} NA" reads as a broken calculation rather than
            # as an undefined quantity. Branch on the observation count, never
            # on the formatted SD, which is NA for any value that is not finite.
            if (n_x < 2) {
                summary_text <- private$.fmtVar(
                    .("<strong>{variable}</strong> (N = {n}, missing = {missing}): Mean {mean} (SD not defined for a single observation). Median: {median} (minimum: {minimum}; maximum: {maximum})."),
                    myvar,
                    n = n_x, missing = missing_x, mean = m$mean,
                    median = m$median, minimum = m$min, maximum = m$max)
                return(paste0(summary_text, dist_text, "<br><br>"))
            }
            # A bare "+/-" is ambiguous between SD and SEM, which differ by
            # sqrt(n); the single-observation branch above already names SD, so
            # the two branches also disagreed with each other.
            summary_text <- private$.fmtVar(
                .("<strong>{variable}</strong> (N = {n}, missing = {missing}): Mean {mean} (SD {sd}). Median: {median} (IQR: {q1} to {q3}; minimum: {minimum}; maximum: {maximum})."),
                myvar,
                n = n_x,
                missing = missing_x,
                mean = m$mean,
                sd = m$sd,
                median = m$median,
                q1 = m$q1,
                q3 = m$q3,
                minimum = m$min,
                maximum = m$max
            )
            paste0(summary_text, dist_text, "<br><br>")
        },

        # Shapiro-Wilk result of one variable: exact p and W, and the verdict sentence.
        # p stays NA, and the sentence says why, when the test did not run.
        .assessNormality = function(myvar, valid_data, n_unique) {
            p_val <- NA
            w_val <- NA_real_
            distribution_assessment <- NULL

            # n < 3 is a sample-size problem, not "constant data": with a
            # single observation the n-range message below is the one
            # that names the actual cause.
            if (n_unique == 1 && length(valid_data) >= 3) {
                # All values are identical - no variance
                distribution_assessment <- .("The data are constant and have no variance.")
            } else {
                # Shapiro-Wilk test (cached per run, shared with report sentences).
                # Returns NULL when n is outside the valid 3-5000 range.
                sw_test <- private$.shapiroResult(valid_data, key = myvar)
                if (!is.null(sw_test)) {
                    # Keep the exact p for the verdict; round only to display.
                    p_val <- sw_test$p.value
                    w_val <- unname(sw_test$statistic)
                    verdict <- private$.normalityVerdict(p_val)
                    distribution_assessment <- verdict$long

                    # Rounding ties substantially inflate Shapiro-Wilk false-positive
                    # rejection rates (e.g. discretized clinical scores). Use exact
                    # integer comparisons for the 20% and 50% cutoffs so IEEE-754
                    # roundoff (e.g. 100*(1 - 16/20) = 19.999999999999996) does not
                    # miss exact boundary counts, and use alphanumeric `{percent}`
                    # because jmvcore::format() ignores underscored placeholders.
                    n_valid_sw <- length(valid_data)
                    n_tied <- n_valid_sw - n_unique
                    tie_pct <- 100 * n_tied / n_valid_sw
                    if (n_valid_sw >= 20L && 5L * n_tied >= n_valid_sw) {
                        notice_type <- if (n_valid_sw >= 30L && 2L * n_tied >= n_valid_sw) "WARNING" else "INFO"
                        private$.addNotice(
                            notice_type,
                            .("Shapiro-Wilk sensitivity to ties"),
                            private$.fmtVar(
                                .("{variable} has {percent}% repeated observations beyond the first occurrence of each value ({unique} distinct values among {n} observations); rounding or discretization ties inflate Shapiro-Wilk false-positive rates, so rely primarily on visual inspection rather than the p-value alone."),
                                myvar,
                                percent = formatC(tie_pct, format = "f", digits = 1),
                                unique = n_unique,
                                n = n_valid_sw,
                                escape = FALSE
                            )
                        )
                    }
                }
            }

            if (is.null(distribution_assessment)) {
                # .shapiroResult() returns NULL for two different reasons:
                # n outside the valid 3-5000 range, or the test itself
                # erroring. Blaming the sample size when n is in range
                # sends the user hunting for the wrong problem, so name
                # only the cause that actually applies.
                n_valid <- length(valid_data)
                distribution_assessment <- if (n_valid < 3 || n_valid > 5000)
                    .fmt(
                        .("Normality was not assessed: the Shapiro-Wilk test needs between 3 and 5000 non-missing observations, and this variable has {n}. Inspect the distribution visually instead."),
                        n = n_valid)
                else
                    .("Normality was not assessed: the Shapiro-Wilk test could not be computed for this variable. Inspect the distribution visually instead.")
            }
            list(p = p_val, w = w_val, text = distribution_assessment)
        },

        # Shapiro-Wilk, skewness and kurtosis of one variable. NA where a statistic is undefined.
        .diagnose = function(myvar, x) {
            valid_data <- as.numeric(x)
            valid_data <- valid_data[!is.na(valid_data)]
            n_unique <- length(unique(valid_data))
            normality <- private$.assessNormality(myvar, valid_data, n_unique)

            # Normalize centered deviations to [-1, 1] before calling
            # moments::skewness()/kurtosis(). Both statistics are location-
            # and scale-invariant, so rescaling yields the exact same Type-1
            # values while preventing x^4 overflow/underflow to NaN at
            # extreme scales (e.g., 1e+/-100).
            skewness <- NA_real_
            kurtosis <- NA_real_
            if (length(valid_data) >= 3 && n_unique > 1) {
                scaled_data <- private$.scaledDifferences(valid_data)$x
                centered <- scaled_data - mean(scaled_data)
                dev_scale <- max(abs(centered))
                moments_x <- if (is.finite(dev_scale) && dev_scale > 0) centered / dev_scale else centered
                skewness <- moments::skewness(moments_x)
                # For n = 3, unadjusted Pearson kurtosis is 1.5 for every sample that is
                # not constant, so it needs at least 4 values.
                if (length(valid_data) >= 4) kurtosis <- moments::kurtosis(moments_x)
            }
            c(normality, list(
                skewness = if (is.finite(skewness)) skewness else NA_real_,
                kurtosis = if (is.finite(kurtosis)) kurtosis else NA_real_))
        },

        # The diagnostics of one variable as one sentence.
        .distributionText = function(myvar, d) {
            p_val <- d$p
            w_val <- formatC(d$w, format = "f", digits = 3)
            distribution_assessment <- d$text
            skew_available <- !is.na(d$skewness)
            kurt_available <- !is.na(d$kurtosis)
            skew_val <- private$.fmtNum(d$skewness, 2L)
            kurt_val <- private$.fmtNum(d$kurtosis, 2L)

            if (is.na(p_val)) {
                # Shapiro-Wilk eligibility is independent of whether the
                # descriptive moments can be computed. For n > 5000, retain
                # skewness and kurtosis while explaining why Shapiro-Wilk is
                # unavailable. Suppress only genuinely undefined moments.
                if (skew_available && kurt_available) {
                    private$.fmtVar(
                        .("<br><em>Distribution diagnostics for {variable}:</em> skewness = {skewness}; kurtosis = {kurtosis} (Type 1 method-of-moments; Pearson kurtosis, normal = 3). {assessment}"),
                        myvar,
                        skewness = skew_val,
                        kurtosis = kurt_val,
                        assessment = distribution_assessment
                    )
                } else if (skew_available) {
                    private$.fmtVar(
                        .("<br><em>Distribution diagnostics for {variable}:</em> skewness = {skewness} (Type 1 method-of-moments); kurtosis requires at least 4 observations. {assessment}"),
                        myvar,
                        skewness = skew_val,
                        assessment = distribution_assessment
                    )
                } else {
                    private$.fmtVar(
                        .("<br><em>Distribution diagnostics for {variable}:</em> {assessment}"),
                        myvar,
                        assessment = distribution_assessment
                    )
                }
            } else if (p_val < 0.001) {
                # .fmtP() carries the relation for a p below the reporting
                # bound, so a template that also supplies "=" rendered
                # "p-value = < 0.001". Below the bound the relation belongs
                # in the sentence, not in the value.
                if (skew_available && kurt_available) {
                    private$.fmtVar(
                        .("<br><em>Distribution diagnostics for {variable}:</em> Shapiro-Wilk p-value &lt; 0.001 (W = {w}); skewness = {skewness}; kurtosis = {kurtosis} (Type 1 method-of-moments; Pearson kurtosis, normal = 3). {assessment}"),
                        myvar,
                        w = w_val,
                        skewness = skew_val,
                        kurtosis = kurt_val,
                        assessment = distribution_assessment
                    )
                } else if (skew_available) {
                    private$.fmtVar(
                        .("<br><em>Distribution diagnostics for {variable}:</em> Shapiro-Wilk p-value &lt; 0.001 (W = {w}); skewness = {skewness} (Type 1 method-of-moments); kurtosis requires at least 4 observations. {assessment}"),
                        myvar,
                        w = w_val,
                        skewness = skew_val,
                        assessment = distribution_assessment
                    )
                } else {
                    private$.fmtVar(
                        .("<br><em>Distribution diagnostics for {variable}:</em> Shapiro-Wilk p-value &lt; 0.001 (W = {w}). {assessment}"),
                        myvar,
                        w = w_val,
                        assessment = distribution_assessment
                    )
                }
            } else {
                if (skew_available && kurt_available) {
                    private$.fmtVar(
                        .("<br><em>Distribution diagnostics for {variable}:</em> Shapiro-Wilk p-value = {p} (W = {w}); skewness = {skewness}; kurtosis = {kurtosis} (Type 1 method-of-moments; Pearson kurtosis, normal = 3). {assessment}"),
                        myvar,
                        p = private$.fmtP(p_val),
                        w = w_val,
                        skewness = skew_val,
                        kurtosis = kurt_val,
                        assessment = distribution_assessment
                    )
                } else if (skew_available) {
                    private$.fmtVar(
                        .("<br><em>Distribution diagnostics for {variable}:</em> Shapiro-Wilk p-value = {p} (W = {w}); skewness = {skewness} (Type 1 method-of-moments); kurtosis requires at least 4 observations. {assessment}"),
                        myvar,
                        p = private$.fmtP(p_val),
                        w = w_val,
                        skewness = skew_val,
                        assessment = distribution_assessment
                    )
                } else {
                    private$.fmtVar(
                        .("<br><em>Distribution diagnostics for {variable}:</em> Shapiro-Wilk p-value = {p} (W = {w}). {assessment}"),
                        myvar,
                        p = private$.fmtP(p_val),
                        w = w_val,
                        assessment = distribution_assessment
                    )
                }
            }
        },

        # Panels are laid out three to a row; the image grows by one row for every three variables.
        .maxPlotPanels = 48L,
        .distributionPlotSize = function(n) {
            n <- min(max(n, 1L), private$.maxPlotPanels)
            c(if (n == 1L) 400 else 260 * min(n, 3L), 60 + 190 * ceiling(n / 3))
        },

        # Histogram bars of one variable. The state keeps these and the median, never the values.
        # Whole numbers get bars centred on whole numbers, so none is empty for want of a value.
        .histogramBars = function(x) {
            x <- as.numeric(x)
            x <- x[!is.na(x)]
            ends <- range(x)
            if (ends[1] == ends[2]) {
                half <- if (ends[1] == 0) 0.5 else abs(ends[1]) / 20
                return(data.frame(xmin = ends[1] - half, xmax = ends[1] + half, count = length(x)))
            }
            if (!is.finite(diff(ends))) return(NULL)
            bars <- min(30, max(5, grDevices::nclass.FD(x)))
            breaks <- if (diff(ends) < 1e9 && all(x == round(x))) {
                width <- ceiling((diff(ends) + 1) / bars)
                ends[1] - 0.5 + width * 0:ceiling((diff(ends) + 1) / width)
            } else {
                ends[1] + diff(ends) * (0:bars) / bars
            }
            counts <- tabulate(findInterval(x, breaks, rightmost.closed = TRUE, all.inside = TRUE),
                               nbins = length(breaks) - 1L)
            data.frame(xmin = utils::head(breaks, -1L), xmax = breaks[-1L], count = counts)
        },

        .prepareDistributionPlots = function(vars, dataset) {
            if (length(vars) > private$.maxPlotPanels) {
                private$.addNotice("INFO", .("Distribution plots"), .fmt(
                    .("Only the first {shown} of {total} variables are drawn. The tables list all of them."),
                    shown = private$.maxPlotPanels, total = length(vars)))
                vars <- vars[seq_len(private$.maxPlotPanels)]
            }
            bars <- lapply(vars, function(v) private$.histogramBars(dataset[[v]]))
            drawn <- !vapply(bars, is.null, logical(1))
            if (!all(drawn))
                private$.addNotice("INFO", .("Distribution plots"), .fmt(
                    .("Not drawn because the values cover too wide a range: {variables}."),
                    variables = paste(vars[!drawn], collapse = ", ")))
            if (!any(drawn)) return()
            keys <- which(drawn)
            self$results$distributionPlots$setState(list(
                bars = do.call(rbind, lapply(keys, function(i) cbind(panel = i, bars[[i]]))),
                medians = data.frame(panel = keys, median = vapply(keys, function(i)
                    stats::median(as.numeric(dataset[[vars[i]]]), na.rm = TRUE), numeric(1))),
                labels = stats::setNames(vars[keys], keys)))
        },

        .plotDistributions = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)
            fill <- if (length(theme$fill) > 1L) theme$fill[2] else "#9DBFD9"
            line <- if (length(theme$color) > 0L) theme$color[1] else "#333333"
            labels <- state$labels
            plot <- ggplot2::ggplot(state$bars) +
                ggplot2::geom_rect(
                    ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = 0, ymax = .data$count),
                    fill = fill, color = line, linewidth = 0.2) +
                ggplot2::geom_vline(
                    data = state$medians, ggplot2::aes(xintercept = .data$median),
                    linetype = "dashed", color = line) +
                ggplot2::facet_wrap(~panel, ncol = min(3L, length(labels)), scales = "free",
                    labeller = ggplot2::as_labeller(function(keys)
                        ggplot2::label_wrap_gen(28)(list(unname(labels[keys])))[[1]])) +
                ggplot2::scale_x_continuous(n.breaks = 4, guide = ggplot2::guide_axis(check.overlap = TRUE)) +
                ggplot2::scale_y_continuous(n.breaks = 4, expand = ggplot2::expansion(mult = c(0, 0.05))) +
                ggplot2::labs(x = NULL, y = .("Number of rows"), caption = .("Dashed line: median")) +
                ggtheme +
                ggplot2::theme(plot.caption = ggplot2::element_text(size = 10, color = line))
            print(plot)
            TRUE
        },

        # Bars a histogram of each variable needs at the Freedman-Diaconis width 2 x IQR / n^(1/3).
        # gtExtras draws them all. One value far from the bulk (a 999 code) asks for thousands.
        .inlineBarCounts = function(dataset, vars) {
            vapply(vars, function(v) {
                x <- as.numeric(dataset[[v]])
                if (mean(is.na(x)) >= 0.99) return(0)
                x <- x[is.finite(x)]
                if (length(x) < 2L) return(0)
                bw <- 2 * stats::IQR(x) / length(x)^(1 / 3)
                if (bw > 0) diff(range(x)) / bw else grDevices::nclass.FD(x)
            }, numeric(1))
        },

        .noteFarValues = function(dataset, vars) {
            far <- vars[private$.inlineBarCounts(dataset, vars) > 200]
            if (length(far) == 0L) return()
            private$.addNotice("WARNING", .("Values far from the rest"), private$.fmtVar(
                if (length(far) == 1L)
                    .("{variable} has values far from the bulk of its data. Check the variable for sentinel codes such as 999 before analysis.")
                else
                    .("{variable} have values far from the bulk of their data. Check these variables for sentinel codes such as 999 before analysis."),
                paste(far, collapse = ", "), escape = FALSE))
        },

        # Conditions under which gt_plt_summary() cannot give a usable visual
        # table. Each is named in a notice and the numeric table is shown.
        .visualFallbackReasons = function(dataset, var_list) {
            fallback_reasons <- character()
            # gtExtras saves each inline plot through svglite, which it only suggests.
            if (!requireNamespace("svglite", quietly = TRUE))
                fallback_reasons <- c(fallback_reasons, .("The inline distribution plots need the svglite package, which is not installed, so a numeric summary table is shown instead. The descriptive estimates remain available."))
            # One observed value (with less than 99% missing) makes gt_plt_summary() fail.
            single_vars <- var_list[vapply(var_list, function(v) {
                y <- dataset[[v]]
                sum(!is.na(y)) == 1L && mean(is.na(y)) < 0.99
            }, logical(1))]
            if (length(single_vars) == 1L) {
                fallback_reasons <- c(fallback_reasons, private$.fmtVar(
                    .("{variable} has only one observed value, which the inline distribution plots cannot draw, so a numeric summary table is shown instead. Remove this variable to see the inline plots of the others."),
                    single_vars, escape = FALSE))
            } else if (length(single_vars) > 1L) {
                fallback_reasons <- c(fallback_reasons, private$.fmtVar(
                    .("{variable} have only one observed value each, which the inline distribution plots cannot draw, so a numeric summary table is shown instead. Remove these variables to see the inline plots of the others."),
                    paste(single_vars, collapse = ", "), escape = FALSE))
            }
            # Thousands of SVG bars would give megabytes of markup.
            hist_bars <- private$.inlineBarCounts(dataset, var_list)
            wide_vars <- var_list[hist_bars > 200]
            if (length(wide_vars) == 1L) {
                fallback_reasons <- c(fallback_reasons, private$.fmtVar(
                    .("{variable} has values far from the bulk of its data, so its inline histogram would need {bars} bars; a numeric summary table is shown instead."),
                    wide_vars, bars = format(ceiling(hist_bars[[wide_vars]]), scientific = FALSE, trim = TRUE), escape = FALSE))
            } else if (length(wide_vars) > 1L) {
                fallback_reasons <- c(fallback_reasons, private$.fmtVar(
                    .("{variable} have values far from the bulk of their data, so their inline histograms would need more than 200 bars each; a numeric summary table is shown instead."),
                    paste(wide_vars, collapse = ", "), escape = FALSE))
            }
            fallback_reasons
        },

        # The gtExtras table with inline plots, or the plain numeric table when it cannot be drawn.
        .visualSummary = function(dataset, var_list) {
            fallback_reasons <- private$.visualFallbackReasons(dataset, var_list)
            if (length(fallback_reasons) > 0L) {
                for (reason in fallback_reasons)
                    private$.addNotice("WARNING", .("Visual summary simplified"), reason)
                return(private$.gtExtras_style_fallback(dataset, var_list))
            }
            # CORRECT IMPLEMENTATION: Use gtExtras as intended by the package
            tryCatch({
                # var_list is already numeric-only and non-empty (filtered above),
                # so the old `numeric_vars <- var_list[sapply(..., is.numeric)]`
                # re-filter and its empty branch could never do anything.
                clean_data <- as.data.frame(dataset[var_list], stringsAsFactors = FALSE)

                # Ensure proper data types and remove any attributes that might interfere
                clean_data <- as.data.frame(lapply(clean_data, function(x) {
                    x <- as.numeric(x)
                    # Remove any attributes that might cause issues
                    attributes(x) <- NULL
                    x
                }), stringsAsFactors = FALSE)

                # Restore column names. gt_plt_summary() renders the name column
                # as raw HTML, so a column called "<img src=x onerror=...>" was
                # emitted verbatim into the text1 Html item. Escape the DISPLAY
                # names only; var_list stays raw for dataset[var_list] lookups.
                names(clean_data) <- htmltools::htmlEscape(var_list)

                # Pass an explicit title so gt_plt_summary() does not display
                # the internal variable name "clean_data".
                private$.checkpoint(flush = FALSE)
                summary_table <- clean_data |>
                    gtExtras::gt_plt_summary(title = .("Continuous Variable Summary"))
                # gt_plt_summary() fixes the statistics at one decimal place and has no argument
                # for it, so its three columns are filled with the text of the sentences.
                row_map <- match(summary_table[["_data"]][["name"]], names(clean_data))
                if (anyNA(row_map)) stop("unmatched variable names")
                shown <- private$.measureTexts(dataset, var_list)[, row_map, drop = FALSE]
                for (col in c("Mean", "Median", "SD"))
                    summary_table <- private$.gtText(summary_table, col, unname(shown[tolower(col), ]))
                summary_table <- summary_table |>
                    # Keep small positive counts distinguishable from no missing
                    # values, and incomplete variables distinguishable from empty ones.
                    gt::fmt(columns = "n_missing", fns = function(x)
                        paste0(.descriptivesPct(100 * x, trim = FALSE), "%")) |>
                    # gt_plt_summary() writes its headers and subtitle in English.
                    gt::cols_label(
                        name = .("Column"), value = .("Plot Overview"), n_missing = .("Missing"),
                        Mean = .("Mean"), Median = .("Median"), SD = .("SD")
                    ) |>
                    gt::tab_header(
                        title = .("Continuous Variable Summary"),
                        subtitle = .fmt(.("Rows: {rows}; columns: {cols}"),
                                        rows = nrow(clean_data), cols = ncol(clean_data))
                    )
                # Convert directly with gt::as_raw_html(). Do NOT fall back to
                # as.character(summary_table): a gt_tbl is an S3 list, so
                # base::as.character() deparses 24 KB of internal list text
                # without erroring and blocks .gtExtras_style_fallback() (for
                # example when any column has n_valid == 1 and < 99% missing).
                html_result <- as.character(gt::as_raw_html(summary_table))
                html_result <- private$.plainSparkLabels(html_result, clean_data[row_map])

                # gtExtras:::plot_data() suppresses inline histograms silently
                # whenever missingness is >= 99%. Disclose that omission.
                for (v in var_list) {
                    v_data <- dataset[[v]]
                    if (length(v_data) > 0 && mean(is.na(v_data)) >= 0.99) {
                        private$.addNotice(
                            "INFO",
                            .("Inline plot omitted"),
                            private$.fmtVar(
                                .("{variable} has {percent}% missing values (99% or more), so its inline distribution plot was omitted from the visual summary table; review the numeric summaries instead."),
                                v,
                                percent = private$.fmtPct(100 * mean(is.na(v_data))),
                                escape = FALSE
                            )
                        )
                    }
                }

                htmltools::HTML(private$.themeSafeGtHtml(html_result))
            }, error = function(e) {
                # A checkpoint restart is a plain error with code "restart".
                if (identical(e$code, "restart")) stop(e)
                # Preserve numerical output when gtExtras cannot render, but
                # disclose that the requested inline plots are absent.
                private$.addNotice(
                    "WARNING",
                    .("Visual summary simplified"),
                    .("The inline distribution plots could not be rendered, so a numeric summary table is shown instead. The Descriptive Statistics table holds the same values."))
                private$.gtExtras_style_fallback(dataset, var_list)
            })
        },

        # Print `text`, one string per row, in a column of a gt table.
        .gtText = function(tbl, col, text) {
            force(text)     # gt calls `fns` when it renders
            gt::fmt(tbl, columns = gt::all_of(col), fns = function(x) text)
        },

        # Remove a common offset before scaling to preserve small representable
        # differences. Anchor at zero across signs to avoid subtraction overflow.
        .scaledDifferences = function(v) {
            v <- as.numeric(v)
            anchor <- if (all(v > 0)) min(v) else if (all(v < 0)) max(v) else 0
            delta <- v - anchor
            scale <- max(abs(delta))
            list(x = if (is.finite(scale) && scale > 0) delta / scale else delta,
                 scale = scale)
        },

        # Scale-normalized sample standard deviation (Bessel-corrected, n - 1).
        .safeSd = function(x) {
            v <- as.numeric(x)
            v <- v[!is.na(v)]
            n <- length(v)
            if (n < 2L || any(!is.finite(v))) return(NA_real_)
            scaled <- private$.scaledDifferences(v)
            scaled$scale * stats::sd(scaled$x)
        },

        # TRUE where `v` has no more than `places` decimals (roundoff aside).
        .recordedAt = function(v, places)
            abs(v - round(v, places)) <= 64 * .Machine$double.eps * abs(v),

        # Decimals the values were recorded with. Values that need more than three (computed or
        # transformed ones) get as many as show three significant digits of their spread.
        .recordedDecimals = function(v) {
            for (places in 0:3)
                if (all(private$.recordedAt(v, places))) return(places)
            spread <- private$.safeSd(v)
            if (!is.finite(spread) || spread == 0) spread <- max(abs(v))
            limit <- max(0, 2 - floor(log10(spread)))
            for (places in 4:15)
                if (places >= limit || all(private$.recordedAt(v, places))) break
            min(places, limit)
        },

        # Mean, SD and quartiles of the observed values, exact (`value`) and as text for the
        # sentences and the styled table (`text`): the recorded precision of the data, with one more
        # decimal for the mean and the SD, and for the quartiles when they need it.
        .measures = function(x) {
            v <- as.numeric(x)
            v <- v[!is.na(v)]
            quartiles <- unname(stats::quantile(v, probs = c(0, .25, .5, .75, 1), type = 7))
            value <- c(mean = mean(v), sd = private$.safeSd(v), min = quartiles[1], q1 = quartiles[2],
                       median = quartiles[3], q3 = quartiles[4], max = quartiles[5])
            decimals <- private$.recordedDecimals(v)
            # A quartile can fall between two recorded values.
            between <- all(private$.recordedAt(v, decimals)) && !all(private$.recordedAt(quartiles, decimals))
            places <- decimals + c(1, 1, 0, between, between, between, 0)
            # A large measurement origin must not turn a small SD into roundoff.
            scale <- ifelse(names(value) == "sd", value, max(abs(v)))
            list(value = value, decimals = decimals,
                 text = stats::setNames(private$.fmtNum(value, places, scale), names(value)))
        },

        # The texts of .measures() for the styled tables: one column per variable. gt writes a
        # negative sign as U+2212 and an empty cell as a dash.
        .measureTexts = function(dataset, var_list) {
            texts <- vapply(var_list, function(v) private$.measures(dataset[[v]])$text, character(7))
            texts[is.na(texts)] <- "\u2014"
            sub("^-", "\u2212", texts)
        },

        # `places` decimals, and more where a value would show fewer than two significant digits
        # (an allele fraction of 0.002, an SD of 0.0004). A value that is only floating-point noise
        # relative to `scale` prints as zero. Very small and very large values use a power of ten.
        .fmtNum = function(x, places, scale = NA_real_) {
            unlist(Map(function(v, places, scale) {
                if (!is.finite(v)) return(NA_character_)
                noise <- is.finite(scale) && abs(v) <= 1e-8 * scale
                if (v != 0 && !noise && !private$.recordedAt(v, places))
                    places <- max(places, 1 - floor(log10(abs(v))))
                if (v != 0 && !noise && (places > 8 || abs(v) >= 1e15))
                    return(trimws(formatC(v, format = "g",
                                          digits = min(15, max(2, places + floor(log10(abs(v))) + 1),
                                                       if (abs(v) >= 1e15) 4))))
                sub("^-(0([.]0+)?)$", "\\1", formatC(v, format = "f", digits = min(places, 8)))
            }, as.numeric(x), places, scale), use.names = FALSE)
        },

        # gtExtras labels the two ends of each inline plot with SI suffixes
        # ("700 m" for 0.70, "12 k" for 12345) and offers no argument to turn
        # that off; a clinician reads "700 m" as 700. The rendered table has one
        # row per variable holding exactly two <text> labels (minimum, maximum);
        # they are rewritten as plain numbers with three significant digits.
        # A row without two labels (no plot was drawn) is left untouched, and so
        # is the whole table when its rows cannot be matched to `columns`.
        .plainSparkLabels = function(html, columns) {
            parts <- strsplit(html, "<tr", fixed = TRUE)[[1]]
            rows <- grep("<svg", parts, fixed = TRUE)
            if (length(rows) != length(columns) || length(rows) == 0L) return(html)
            for (i in seq_along(rows)) {
                x <- columns[[i]]
                x <- x[is.finite(x)]
                m <- gregexpr("<text[^>]*>[^<]*</text>", parts[rows[i]])
                labels <- regmatches(parts[rows[i]], m)[[1]]
                if (length(labels) != 2L || length(x) == 0L) next
                plain <- trimws(formatC(range(x), digits = 3, format = "fg"))
                # svglite sized the label for the original text: drop textLength
                # and lengthAdjust, or the browser stretches the new label to it.
                relabel <- function(lab, txt)
                    sub(">[^<]*</text>$", paste0(">", txt, "</text>"),
                        gsub('\\s+(textLength|lengthAdjust)="[^"]*"', "", lab))
                regmatches(parts[rows[i]], m) <- list(c(
                    relabel(labels[1], plain[1]), relabel(labels[2], plain[2])))
            }
            paste(parts, collapse = "<tr")
        },

        # Substitute a column name into a translatable template.
        #
        # .fmt() re-scans the string after EVERY substitution, so any
        # "{word}" inside a substituted value is picked up as a further
        # placeholder. Column names are user data: a column named "{n}" printed
        # the value of n in place of its own name, and "Ki67 {IHC}" printed
        # "Ki67 " plus an ellipsis (an unmatched placeholder). Passing a sentinel
        # through format() and putting the name in afterwards keeps the name
        # opaque. sub(fixed = TRUE) uses the replacement literally, so a name
        # containing "\\" or "&" survives intact.
        # escape = FALSE is for the Preformatted notices item: jamovi renders
        # Preformatted content as text, so an escaped name shows "&amp;" literally.
        .fmtVar = function(template, var, ..., escape = TRUE) {
            out <- .fmt(template, variable = "\001", ...)
            if (escape) var <- htmltools::htmlEscape(var)
            sub("\001", var, out, fixed = TRUE)
        },

        # A p-value is never zero. round(2.8e-12, 3) is 0, which printed as
        # "Shapiro-Wilk p-value = 0" - and that went into a draft manuscript
        # sentence. Report the conventional bound instead. Near 0.05, retain
        # enough decimals to keep the displayed p-value on the same side of the
        # decision threshold as the exact value; otherwise p = 0.0501 displayed
        # as 0.050 while the accompanying verdict correctly said no departure
        # was detected.
        # Both call sites write into Html result items, so the "<" is emitted as an
        # entity. (A literal "< 0.001" does in fact render: an HTML tokenizer only
        # opens a tag when "<" is followed by a letter, "!", "/" or "?", so "< " is
        # kept as text - verified with an HTML parser. The entity is still the
        # correct thing to write, but it is robustness, not a rendering fix.)
        .fmtP = function(p) {
            if (length(p) != 1 || is.na(p)) return(NA_character_)
            if (p < 0.001) return("&lt; 0.001")

            digits <- 3L
            while (p != 0.05 && digits < 15L && round(p, digits) == 0.05)
                digits <- digits + 1L

            formatC(p, format = "f", digits = digits)
        },

        # Format a percentage to at least 1 decimal place, retaining additional
        # decimals near decision thresholds (e.g., 5% or 20%) so the displayed
        # percentage stays on the same side of the threshold as the exact value.
        .fmtPct = function(pct, thresholds = numeric(0), min_digits = 1L) {
            if (length(pct) != 1 || is.na(pct)) return(NA_character_)
            digits <- as.integer(min_digits)
            for (thr in thresholds) {
                while (pct != thr && digits < 6L && round(pct, digits) == thr)
                    digits <- digits + 1L
            }
            .descriptivesPct(pct, digits = digits, trim = FALSE)
        },

        # Single source of truth for the normality verdict.
        #
        # The diagnostics text used to test the ROUNDED p (round(p, 3) > 0.05) and
        # the draft sentence the UNROUNDED one, so a variable with p = 0.0501
        # was declared "not consistent with a normal distribution" in one panel and
        # "showed normal distribution" in the other, both printing "p = 0.05".
        # Comparison is on the exact p; only the display is rounded.
        #
        # The wording is deliberately asymmetric: failing to reject H0 is not
        # evidence of normality, so the non-significant branch does not claim it.
        .normalityVerdict = function(p) {
            if (length(p) != 1 || is.na(p)) return(NULL)
            if (p > 0.05)
                list(normal = TRUE,
                     long = .("The data are consistent with a normal distribution (the test did not detect a departure, which is not the same as establishing normality)."),
                     short = .("no evidence of departure from normality"))
            else
                list(normal = FALSE,
                     long = .("The data are not consistent with a normal distribution; inspect the distribution visually and use appropriate tests."),
                     short = .("evidence of departure from normality"))
        },

        # Share one test per variable between diagnostics and report sentences.
        .shapiroResult = function(x, key = NULL) {
            if (is.null(private$.shapiroCache))
                private$.shapiroCache <- list()
            if (!is.null(key) && !is.null(private$.shapiroCache[[key]]))
                return(private$.shapiroCache[[key]]$value)
            valid <- x[!is.na(x)]
            result <- NULL
            if (length(valid) >= 3 && length(valid) <= 5000 && length(unique(valid)) > 1)
                result <- tryCatch(shapiro.test(private$.scaledDifferences(valid)$x),
                                   error = function(e) NULL)
            if (!is.null(key))
                private$.shapiroCache[[key]] <- list(value = result)
            result
        },
        # gt emits a self-contained white table with fixed dark text. That is
        # readable in light mode but becomes a conspicuous light-theme island in
        # jamovi dark mode. Make only the neutral canvas and default body text
        # inherit the host theme; keep deliberate saturated chart colours intact.
        .themeSafeGtHtml = function(html) {
            html <- as.character(html)
            html <- gsub(
                "background-color:\\s*#FFFFFF",
                "background-color: transparent",
                html,
                ignore.case = TRUE,
                perl = TRUE
            )
            html <- gsub(
                "background-color:\\s*#F8F9FA",
                "background-color: rgba(127, 127, 127, 0.08)",
                html,
                ignore.case = TRUE,
                perl = TRUE
            )
            html <- gsub(
                "(?<!-)color:\\s*#333333",
                "color: inherit",
                html,
                ignore.case = TRUE,
                perl = TRUE
            )
            # gtExtras 0.6.2 passes scales::cut_si(unit = "auto") in plot_data(),
            # appending the literal word "auto" to every SVG x-axis tick label
            # (e.g., "-4 auto", "1 Tauto", "1 \u00b5auto"). Strip the bogus suffix
            # (including after Unicode micro prefixes) and the fixed textLength
            # attribute on cleaned <text> nodes so labels stay honest.
            html <- gsub(
                '(<text\\b[^>]*?)\\s+textLength="[^"]*"\\s+lengthAdjust="[^"]*"([^>]*>[^<]*?)(?: auto|(?<=[A-Za-z\u00b5\u03bc])auto)(</text>)',
                "\\1\\2\\3",
                html,
                perl = TRUE
            )
            html <- gsub(
                "(<text\\b[^>]*>[^<]*?)(?: auto|(?<=[A-Za-z\u00b5\u03bc])auto)(</text>)",
                "\\1\\2",
                html,
                perl = TRUE
            )
            # The inline plots draw their axis line, ticks, median line and
            # labels in fixed black, unreadable on jamovi's dark theme: draw
            # them in the surrounding text colour instead.
            html <- gsub("stroke:\\s*#000000", "stroke: currentColor", html,
                         ignore.case = TRUE, perl = TRUE)
            gsub('(<text\\b[^>]*?\\bstyle=")', "\\1fill: currentColor; ", html, perl = TRUE)
        },

        # Fallback with gtExtras-style appearance
        .gtExtras_style_fallback = function(dataset, var_list) {
            # var_list arrives already filtered to numeric columns by .run(); the
            # single guard here asserts that invariant instead of silently
            # re-deriving it (the old re-filter and its empty branch never fired).
            if (length(var_list) == 0)
                return(htmltools::HTML(""))

            texts <- private$.measureTexts(dataset, var_list)
            summary_stats <- data.frame(
                Variable = var_list,
                Type = .("numeric"),
                N = vapply(dataset[var_list], function(x) sum(!is.na(x)), integer(1)),
                Missing = vapply(dataset[var_list], function(x) sum(is.na(x)), integer(1)),
                Mean = texts["mean", ],
                SD = texts["sd", ],
                Min = texts["min", ],
                Q25 = texts["q1", ],
                Median = texts["median", ],
                Q75 = texts["q3", ],
                Max = texts["max", ],
                stringsAsFactors = FALSE
            )

            # Create gtExtras-style table
            gt_table <- summary_stats |>
                gt::gt() |>
                gt::tab_header(
                    title = gt::md(paste0("**", .("Dataset Summary"), "**")),
                    subtitle = gt::md(paste0("*", .("Comprehensive statistics for numeric variables"), "*"))
                ) |>
                gt::cols_align(
                    align = "right",
                    columns = c("Mean", "SD", "Min", "Q25", "Median", "Q75", "Max")
                ) |>
                gt::cols_label(
                    Variable = .("Variable"),
                    Type = .("Type"),
                    N = .("N"),
                    Missing = .("Missing"),
                    Mean = .("Mean"),
                    SD = .("SD"),
                    Min = .("Min"),
                    Q25 = .("Q25"),
                    Median = .("Median"),
                    Q75 = .("Q75"),
                    Max = .("Max")
                ) |>
                gt::tab_style(
                    style = gt::cell_text(weight = "bold"),
                    locations = gt::cells_column_labels()
                ) |>
                gt::opt_stylize(style = 6, color = "blue") |>
                gt::tab_options(
                    table.font.size = 12,
                    heading.title.font.size = 16,
                    heading.subtitle.font.size = 12
                )
            htmltools::HTML(private$.themeSafeGtHtml(as.character(gt::as_raw_html(gt_table))))
        },

        # Generate clinical interpretation for continuous variables
        .generateClinicalInterpretation = function(variables, dataset, n_excluded = 0L) {
            if (length(variables) == 0) return("")
            
            # Calculate comprehensive clinical metrics
            n_vars <- length(variables)
            total_obs <- nrow(dataset)
            n_excluded <- as.integer(n_excluded)
            
            # Assess data completeness on exact unrounded percentages so
            # averaging, worst-variable selection, and threshold checks (<= 5%,
            # > 20%) match exact arithmetic and stay consistent with `notices`.
            completeness_exact <- vapply(variables, function(var) {
                var_data <- dataset[[var]]
                if (length(var_data) == 0L) 0 else sum(is.na(var_data)) / length(var_data) * 100
            }, numeric(1))

            avg_missing_exact <- mean(completeness_exact)
            # The mean across variables hides the variable that matters: four
            # complete variables plus one biomarker at 24% missing averages to
            # 4.8%, which used to print "Data completeness is excellent." and
            # never warn. The verdict now follows the worst variable; the average
            # is still reported, but it no longer decides anything.
            worst_missing_exact <- max(completeness_exact)
            worst_vars <- variables[completeness_exact == worst_missing_exact]
            worst_var_label <- paste(worst_vars, collapse = ", ")

            avg_missing <- private$.fmtPct(avg_missing_exact)
            worst_missing <- private$.fmtPct(worst_missing_exact, thresholds = c(5, 20))

            overview_text <- if (n_excluded > 0L) {
                .fmt(
                    .("Continuous variables summarized: {nvars}; records: {nobs}; selected variables excluded: {excluded} (see notices)"),
                    nvars = n_vars, nobs = total_obs, excluded = n_excluded)
            } else {
                .fmt(
                    .("Continuous variables analyzed: {nvars}; records: {nobs}"),
                    nvars = n_vars, nobs = total_obs)
            }

            worst_item <- if (worst_missing_exact > 0) {
                if (length(worst_vars) > 1L) {
                    paste0("<li>", private$.fmtVar(
                        .("Most incomplete variables (tied): {variable}, {pct}% missing"),
                        worst_var_label, pct = worst_missing), "</li>")
                } else {
                    paste0("<li>", private$.fmtVar(
                        .("Most incomplete variable: {variable}, {pct}% missing"),
                        worst_var_label, pct = worst_missing), "</li>")
                }
            } else {
                ""
            }
            
            # Generate clinical context
            clinical_text <- paste0(
                "<div style='padding: 15px; background-color: rgba(33, 159, 33, 0.1); border-left: 4px solid #4caf50; margin: 10px 0; border-radius: 4px; color: inherit;'>",
                "<h4 style='margin-top: 0; color: inherit;'>", .("Clinical Interpretation Guide"), "</h4>",
                "<p><strong>", .("Dataset Overview"), ":</strong> ",
                # "patient records" was an unearned claim: nothing here establishes
                # that a row is a patient, and in pathology series a row is very
                # often a block, a core or a repeated measurement.
                overview_text, "</p>",

                "<p><strong>", .("Data Quality Assessment"), ":</strong></p>",
                "<ul style='margin: 5px 0 10px 20px;'>",
                "<li>", .fmt(.("Average missing data: {pct}%"), pct = avg_missing), "</li>",
                worst_item,
                # Fixed dark hex foregrounds (#d32f2f, #388e3c) fell below 4.5:1 on
                # jamovi's dark theme - and these are the data-quality lines. Weight
                # carries the emphasis instead, and the colour follows the theme.
                if (worst_missing_exact > 20) paste0("<li style='color: inherit; font-weight: 600;'>", .("The high missing-data rate (above the conventional 20% screening threshold) may affect interpretation; review the missing-data mechanism."), "</li>") else "",
                if (worst_missing_exact <= 5 && n_excluded == 0L) paste0("<li style='color: inherit; font-weight: 600;'>", .("Each summarized variable has no more than 5% missing values (conventional screening heuristic)."), "</li>") else "",
                "</ul>",
                
                "<p><strong>", .("Clinical Applications"), ":</strong></p>",
                "<ul style='margin: 5px 0 10px 20px;'>",
                "<li>", .("Biomarker distribution assessment"), "</li>",
                "<li>", .("Preliminary distribution review before a dedicated reference-interval analysis"), "</li>",
                "<li>", .("Quality control and outlier detection"), "</li>",
                "<li>", .("Exploratory assessment of distributional features"), "</li>",
                "</ul>",

                "<p><strong>", .("Scope limitation"), ":</strong> ",
                .("This descriptive analysis does not establish or verify clinical reference intervals and does not by itself verify the assumptions of a later statistical model."),
                "</p>",
                
                # Backstop only: jmvcore's OptionVariables carries rejectInf = TRUE,
                # so a column holding Inf is rejected before .run() is reached.
                if (any(sapply(dataset[variables], function(x) any(is.infinite(x)))))
                    paste0("<p style='color: inherit; font-weight: 600;'><strong>",
                           .("Data quality alert: Some variables contain infinite or extreme values that may require investigation."),
                           "</strong></p>") else "",
                
                "</div>"
            )
            
            return(clinical_text)
        },
        
        # Generate explanatory content about the analysis
        .generateAboutContent = function() {
            about_text <- paste0(
                "<div style='padding: 15px; background-color: rgba(55, 72, 105, 0.06); border-left: 4px solid #6b7280; margin: 10px 0; border-radius: 4px; color: inherit;'>",
                "<h4 style='margin-top: 0; color: inherit;'>", .("About This Analysis"), "</h4>",
                
                "<p><strong>", .("What this analysis provides"), ":</strong></p>",
                "<ul style='margin: 5px 0 10px 20px;'>",
                "<li>", .("Descriptive statistics: mean, standard deviation, median, interquartile range (IQR: Q1 to Q3), and observed minimum/maximum"), "</li>",
                "<li>", .("Distribution plots of each variable"), "</li>",
                "<li>", .("Optional normality testing and distribution diagnostics"), "</li>",
                "</ul>",
                
                "<p><strong>", .("When to use this analysis"), ":</strong></p>",
                "<ul style='margin: 5px 0 10px 20px;'>",
                "<li>", .("Initial data exploration and quality assessment"), "</li>",
                "<li>", .("Biomarker characterization studies"), "</li>",
                "<li>", .("Preparation for statistical modeling"), "</li>",
                "<li>", .("Preliminary exploration when planning a dedicated laboratory reference-interval study"), "</li>",
                "</ul>",
                
                "<p><strong>", .("Key considerations"), ":</strong></p>",
                "<ul style='margin: 5px 0 10px 20px;'>",
                "<li>", .("Enable 'Distribution diagnostics' for normality assessment"), "</li>",
                "<li>", .("Consider data transformations if distributions are highly skewed"), "</li>",
                "<li>", .("Investigate outliers before proceeding with inferential statistics"), "</li>",
                "<li>", .("Every statistic here is computed per row. If the dataset holds several rows per patient (one per block, core or visit), aggregate to one row per patient before reading these numbers as patient-level results."), "</li>",
                "<li>", .("The tables follow jamovi's number format. The sentences and the styled table show the decimals of the data, with one more for the mean and the SD. P-values in sentences are normally shown to 3 decimal places, with additional digits near 0.05 when needed to preserve the test decision."), "</li>",
                "</ul>",
                
                "</div>"
            )
            
            return(about_text)
        },
        
        # Outlier detection using IQR method
        .detectOutliers = function(data, variables) {
            outlier_results <- list()
            
            for (var in variables) {
                # quantile() per variable over a long column; yield so jamovi can
                # process option changes and cancellations during the loop.
                private$.checkpoint()
                var_data <- as.numeric(data[[var]])
                var_data_clean <- var_data[!is.na(var_data)]
                
                if (length(var_data_clean) < 4) {
                    outlier_results[[var]] <- list(outliers = integer(0), method = "insufficient_data")
                    next
                }
                
                # IQR method (Hyndman-Fan type 7 linear interpolation, R default)
                Q1 <- unname(quantile(var_data_clean, 0.25, na.rm = TRUE, type = 7))
                Q3 <- unname(quantile(var_data_clean, 0.75, na.rm = TRUE, type = 7))
                IQR_val <- Q3 - Q1
                
                lower_bound <- Q1 - 1.5 * IQR_val
                upper_bound <- Q3 + 1.5 * IQR_val

                # Compare distances from Q1/Q3 so a large baseline offset cannot
                # inflate roundoff tolerance and mask genuine outliers.
                # With Q1 = Q3 both fences equal that quartile and the rule would
                # flag every observation that differs from it (all the non-zero
                # counts of a zero-inflated variable), so it is not applied.
                if (IQR_val == 0 && length(unique(var_data_clean)) > 1) {
                    outlier_results[[var]] <- list(outliers = integer(0), method = "zero_iqr")
                    next
                }
                # A constant variable has no other observations for a rule to flag.
                if (length(unique(var_data_clean)) == 1L) {
                    outlier_results[[var]] <- list(outliers = integer(0), method = "constant")
                    next
                }
                # The tie guard is a screening policy. It does not determine how
                # many observations would have been outside the fences.
                modal_count <- max(tabulate(match(var_data_clean, unique(var_data_clean))))
                if (modal_count > 2 / 3 * length(var_data_clean)) {
                    outlier_results[[var]] <- list(outliers = integer(0), method = "tied",
                                                 count = modal_count, total = length(var_data_clean))
                    next
                }

                outlier_indices <- which(.outsideIqrFences(var_data, 1.5, quartiles = c(Q1, Q3)))
                # Sort ascending so the reported list does not depend on row order.
                outlier_values <- sort(var_data[outlier_indices])
                
                # The recorded precision of the data; one more decimal for a fence between two
                # recorded values.
                decimals <- private$.recordedDecimals(var_data_clean)
                fences <- c(lower_bound, upper_bound)
                fences <- private$.fmtNum(fences, decimals + !private$.recordedAt(fences, decimals),
                                          scale = max(abs(var_data_clean)))
                outlier_results[[var]] <- list(
                    outliers = outlier_indices,
                    values = private$.fmtNum(outlier_values, decimals),
                    lower_bound = fences[1],
                    upper_bound = fences[2],
                    method = "iqr"
                )
            }
            
            return(outlier_results)
        },
        
        # Generate outlier detection report
        # This panel only lists results: a zero IQR and heavily tied values are native notices.
        .generateOutlierReport = function(variables, dataset) {
            if (length(variables) == 0) return("")
            
            outlier_results <- private$.detectOutliers(dataset, variables)
            
            report_html <- paste0(
                "<div style='padding: 15px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid #8a9bac; margin: 10px 0; border-radius: 4px; color: inherit;'>",
                "<h4 style='margin-top: 0; color: inherit;'>", .("Outlier Detection Results"), "</h4>",
                # The multiplication sign travels as a placeholder: a "\u{D7}"
                # escape inside .() is keyed in the catalog as the literal escape
                # text and never matches the parsed runtime string.
                "<p>", .fmt(.("Potential outliers flagged using the IQR method (values beyond Q1-1.5{times}IQR or Q3+1.5{times}IQR; quartiles via Hyndman-Fan type 7 linear interpolation, R default):"), times = "\u{D7}"), "</p>"
            )
            
            for (var in variables) {
                result <- outlier_results[[var]]
                safe_var <- htmltools::htmlEscape(var)

                # The bounds are IQR fences, not the observed range, so the old
                # "Range:" label was wrong; and " - " between them rendered as
                # "-5.00 - -1.00" for the negative values routine in clinical
                # chemistry. Each line is one translatable sentence.
                if (result$method == "insufficient_data") {
                    report_html <- paste0(report_html,
                        "<p><strong>", safe_var, ":</strong> ",
                        .("Fewer than 4 non-missing observations, so the IQR fences could not be computed."), "</p>")
                } else if (result$method == "zero_iqr") {
                    private$.addNotice(
                        "WARNING",
                        .("Zero IQR in outlier detection"),
                        private$.fmtVar(
                            .("{variable} has identical quartiles (IQR = 0), so the 1.5{times}IQR outlier rule was not applied to it: the fences collapse to a single value and would flag every non-modal observation."),
                            var,
                            times = "\u{D7}",
                            escape = FALSE
                        )
                    )
                    report_html <- paste0(report_html,
                        "<p><strong>", safe_var, ":</strong> ",
                        .fmt(
                            .("Q1 and Q3 are identical (IQR = 0), so the 1.5{times}IQR rule was not applied: its fences collapse to a single value and would flag every observation that differs from it."),
                            times = "\u{D7}"), "</p>")
                } else if (result$method == "constant") {
                    report_html <- paste0(report_html,
                        "<p><strong>", safe_var, ":</strong> ",
                        .("All observed values are identical, so no value can be flagged as an outlier."), "</p>")
                } else if (result$method == "tied") {
                    reason <- .fmt(
                        .("{count} of {total} observed values are identical. The 1.5{times}IQR rule was skipped because this exceeds two thirds."),
                        count = result$count, total = result$total, times = "\u{D7}")
                    private$.addNotice(
                        "WARNING", .("Heavily tied values in outlier detection"),
                        private$.fmtVar(.("{variable}. {reason}"), var,
                                        reason = reason, escape = FALSE)
                    )
                    report_html <- paste0(report_html,
                        "<p><strong>", safe_var, ":</strong> ", reason, "</p>")
                } else if (length(result$outliers) == 0) {
                    report_html <- paste0(report_html,
                        "<p><strong>", safe_var, ":</strong> ",
                        .fmt(
                            .("No observations were flagged beyond the IQR fences ({lower} to {upper})."),
                            lower = result$lower_bound, upper = result$upper_bound), "</p>")
                } else {
                    flagged_values <- paste(result$values, collapse = ", ")
                    flagged_sentence <- if (length(result$outliers) == 1L) {
                        .fmt(.("1 observation flagged (value: {values})."), values = flagged_values)
                    } else {
                        .fmt(.("{count} observations flagged (values: {values})."),
                             count = length(result$outliers), values = flagged_values)
                    }
                    report_html <- paste0(report_html,
                        "<p><strong>", safe_var, ":</strong> ",
                        flagged_sentence,
                        "<br><span style='color: inherit; font-size: 0.9em;'>",
                        .fmt(
                            .("IQR fences: {lower} to {upper}"),
                            lower = result$lower_bound, upper = result$upper_bound),
                        "</span></p>")
                }
            }
            
            report_html <- paste0(report_html,
                "<p style='margin-top: 15px; padding-top: 10px; border-top: 1px solid rgba(138, 155, 172, 0.5); font-size: 0.9em;'>",
                "<strong>", .("Clinical Note"), ":</strong> ", 
                .fmt(.("Outliers may indicate data entry errors, measurement issues, or genuine extreme values. For right-skewed distributions (such as many clinical biomarkers), symmetric 1.5{times}IQR fences routinely flag genuine upper-tail observations. Review outliers in clinical context before exclusion."), times = "\u{D7}"),
                "</p></div>"
            )
            
            return(report_html)
        },
        
        # Generate draft report sentences
        .generateReportSentences = function(variables, dataset) {
            if (length(variables) == 0) return("")
            
            sentences <- c()
            
            for (var in variables) {
                private$.checkpoint()
                var_data <- as.numeric(dataset[[var]])
                var_clean <- var_data[!is.na(var_data)]

                if (length(var_clean) == 0) next

                n <- length(var_clean)
                m <- as.list(private$.measures(var_clean)$text)

                # One translatable string per sentence: the old fragment
                # concatenation was untranslatable (a Turkish user got an English
                # sentence inside a translated frame) and could not be reordered.
                # "range {min}-{max}" also rendered as "range -5.00--1.00" for the
                # negative values routine in clinical chemistry.
                # Branch on the observation count, not on the formatted SD (same
                # reason as in .summarizeVariable()).
                # A bare "+/-" is ambiguous between SD and SEM, which differ by a
                # factor of sqrt(n); this is text the user is invited to paste into
                # a manuscript, so the dispersion measure is named.
                n_total <- length(var_data)
                n_missing <- n_total - n

                sentence <- if (n < 2) {
                    private$.fmtVar(
                        .("For {variable}, 1 of {total} records had a non-missing value ({missing} missing); the available observation was {value}."),
                        var,
                        total = n_total,
                        missing = n_missing,
                        value = m$min)
                } else {
                    private$.fmtVar(
                        .("For {variable}, {n} of {total} records had non-missing values ({missing} missing); the mean was {mean} (SD {sd}) and the median was {median} (IQR {q1} to {q3}; observed range {min} to {max})."),
                        var, n = n,
                        total = n_total, missing = n_missing,
                        mean = m$mean, sd = m$sd, median = m$median,
                        q1 = m$q1, q3 = m$q3,
                        min = m$min, max = m$max)
                }
                
                # Add distribution information if enabled
                if (self$options$distr && n >= 3 && n <= 5000) {
                    # Reuse the cached Shapiro-Wilk result from the diagnostics text
                    sw_test <- private$.shapiroResult(var_clean, key = var)

                    # Same verdict function as the diagnostics panel, so the two
                    # cannot disagree - previously this compared the exact p while
                    # the diagnostics compared the rounded one, and a variable with
                    # p = 0.0501 was reported as normal here and non-normal there,
                    # both printing "p = 0.05".
                    #
                    # "Data showed normal distribution" is also not a claim a
                    # non-significant test supports, and this is the text the user
                    # is invited to paste into a manuscript.
                    verdict <- private$.normalityVerdict(
                        if (is.null(sw_test)) NA_real_ else sw_test$p.value)

                    if (!is.null(verdict)) {
                        # .fmtP() carries the relation below the reporting bound, so
                        # the template must not also supply "="; it rendered
                        # "(p = < 0.001)" in the draft-reporting block.
                        w_val <- formatC(unname(sw_test$statistic), format = "f", digits = 3)
                        sw_sentence <- if (sw_test$p.value < 0.001)
                            .fmt(
                                .("The Shapiro-Wilk test showed {verdict} (W = {w}, p &lt; 0.001)."),
                                verdict = verdict$short,
                                w = w_val)
                        else
                            .fmt(
                                .("The Shapiro-Wilk test showed {verdict} (W = {w}, p = {p})."),
                                verdict = verdict$short,
                                w = w_val,
                                p = private$.fmtP(sw_test$p.value))
                        sentence <- paste0(sentence, " ", sw_sentence)
                    }
                }
                
                sentences <- c(sentences, sentence)
            }
            
            report_html <- paste0(
                "<div style='padding: 15px; background-color: rgba(33, 159, 33, 0.1); border-left: 4px solid #4caf50; margin: 10px 0; border-radius: 4px; color: inherit;'>",
                "<h4 style='margin-top: 0; color: inherit;'>", .("Draft Statistical Summary"), "</h4>",
                # An opaque white background with no foreground colour rendered
                # this box - the very text the user is invited to read and copy -
                # as light-on-white under jamovi's dark theme. A neutral
                # translucent tint reads as a raised panel over either ground.
                "<div style='background-color: rgba(127, 127, 127, 0.12); color: inherit; padding: 10px; border-radius: 3px; border: 1px solid rgba(76, 175, 80, 0.45);'>",
                paste(sentences, collapse = "<br><br>"),
                "</div>",
                "<p style='margin-top: 10px; font-size: 0.9em; color: inherit;'>",
                "<strong>", .("Usage"), ":</strong> ",
                .("Use this text as a draft only. Add the measurement units, study population, time point, and missing-data handling before using it in a manuscript or clinical document."),
                "</p></div>"
            )
            
            return(report_html)
        },
        
        # Generate statistical terminology glossary
        .generateGlossary = function() {
            glossary_html <- paste0(
                "<div style='padding: 15px; background-color: rgba(55, 72, 105, 0.06); border-left: 4px solid #6b7280; margin: 10px 0; border-radius: 4px; color: inherit;'>",
                "<h4 style='margin-top: 0; color: inherit;'>", .("Statistical Terminology"), "</h4>",
                
                "<div style='margin-bottom: 10px;'>",
                "<strong>", .("Mean"), ":</strong> ", .("Average value of all observations. Sensitive to outliers."), "<br>",
                "<strong>", .("Median"), ":</strong> ", .("Middle value when data is ordered. Less affected by outliers."), "<br>",
                "<strong>", .("Standard Deviation (SD)"), ":</strong> ", .("Measure of variability around the mean."), "<br>",
                "<strong>", .("Interquartile Range (IQR, Q1 to Q3)"), ":</strong> ", .("First and third quartiles (25th and 75th percentiles), computed via Hyndman-Fan type 7 linear interpolation (R default; may differ slightly from Tukey boxplot hinges in small samples). Their difference (Q3 minus Q1) is the scalar IQR width."), "<br>",
                "<strong>", .("Observed Range (Minimum to Maximum)"), ":</strong> ", .("Smallest and largest observed values (their difference, maximum minus minimum, is the scalar range)."), "<br>",
                "</div>",
                
                if (self$options$distr) {
                    paste0(
                        "<div style='margin-bottom: 10px; padding-top: 10px; border-top: 1px solid #d1d5db;'>",
                        "<strong>", .("Distribution Diagnostics"), ":</strong><br>",
                        # "p > 0.05 suggests normality" accepts the null, and it
                        # contradicted .normalityVerdict() - which is the single
                        # source of truth for the per-variable wording - two panels
                        # further up. Phrased as a rule, the glossary won.
                        "<strong>", .("Shapiro-Wilk Test"), ":</strong> ", .("Tests whether the data depart from a normal distribution. A small p-value (p &lt;= 0.05) is evidence of a departure; a larger p-value does not establish normality, it only means no departure was detected. The test is sensitive to sample size (flagging trivial departures in large samples and missing real ones in small samples) and to rounding or measurement ties (which inflate false-positive rejections), so pair W and p with a visual check of the distribution."), "<br>",
                        "<strong>", .("Skewness"), ":</strong> ", .("Measures asymmetry (unadjusted Type 1 method-of-moments; differs from SPSS/Excel Type 2 in small samples). Symmetric distributions have skewness = 0; &gt;0 = right-skewed, &lt;0 = left-skewed."), "<br>",
                        "<strong>", .("Kurtosis"), ":</strong> ", .("Measures tail heaviness (unadjusted Pearson Type 1; biased downward below 3 in small samples and requires at least 4 observations). 3 = normal, &gt;3 = heavy tails, &lt;3 = light tails."), "<br>",
                        "</div>"
                    )
                } else {
                    ""
                },
                
                if (self$options$outliers) {
                    paste0(
                        "<div style='margin-bottom: 10px; padding-top: 10px; border-top: 1px solid #d1d5db;'>",
                        "<strong>", .("Outlier Detection"), ":</strong><br>",
                        "<strong>", .("IQR Method"), ":</strong> ", .fmt(.("Values beyond Q1-1.5{times}IQR or Q3+1.5{times}IQR are flagged as potential outliers for investigation."), times = "\u{D7}"), "<br>",
                        "</div>"
                    )
                } else {
                    ""
                },
                
                "<p style='margin-top: 15px; font-size: 0.9em; color: inherit;'>",
                .("These statistics help assess data distribution, identify unusual values, and guide appropriate statistical analyses."),
                "</p></div>"
            )
            
            return(glossary_html)
        }
    ))
