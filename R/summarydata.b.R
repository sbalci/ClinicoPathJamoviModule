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

        # Blank every result item whose content depends on the variable
        # selection. jamovi does not reset result items between runs, so without
        # this an early return leaves the previous selection's mean/SD line on
        # screen next to a variable the user has already deselected.
        .clearComputedOutputs = function() {
            self$results$text$setContent("<div></div>")
            self$results$text1$setContent("<div></div>")
            self$results$clinicalInterpretation$setContent("<div></div>")
            self$results$outlierReport$setContent("<div></div>")
            self$results$reportSentences$setContent("<div></div>")
        },

        # Show the collected notices and clear the previous results, once a run is
        # accepted or when no variable is chosen.
        .startRun = function() {
            private$.checking <- FALSE
            private$.renderNotices()
            .deleteTableRows(self$results$statistics)
            private$.clearComputedOutputs()
            self$results$aboutAnalysis$setContent("<div></div>")
            self$results$glossary$setContent("<div></div>")
        },

        .showWelcome = function() {
            private$.startRun()
            intro_msg <- paste0(
                "<h3>", .("Welcome to ClinicoPath Descriptives!"), "</h3>",
                "<p>", .("This tool generates descriptive statistics for numeric variables. Select one or more continuous variables from the options panel."), "</p>",
                "<p>", .("Enable Distribution diagnostics to inspect normality, skewness, and kurtosis."), "</p>"
            )
            self$results$todo$setContent(intro_msg)
            if (self$options$show_guidance) {
                self$results$aboutAnalysis$setContent(private$.generateAboutContent())
                self$results$glossary$setContent(private$.generateGlossary())
            } else {
                self$results$aboutAnalysis$setContent("<div></div>")
                self$results$glossary$setContent("<div></div>")
            }
        },

        .run = function() {
        # Reset per-run state (the R6 instance persists across runs).
        private$.shapiroCache <- list()
        private$.noticeList <- list()
        # Check if variables have been selected. If not, display a welcoming message with instructions.
        if (length(self$options$vars) == 0) {
            private$.showWelcome()
            return()
        } else {
            # library-audit 2026-12-29 meddecide [MEDIUM] DONE: every reject() comes before the first
            #   write, so a refused run leaves the previous results for jamovi to grey (guide section 5).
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

            dp_opt <- self$options$decimal_places
            if (!is.numeric(dp_opt) || length(dp_opt) != 1L || !is.finite(dp_opt) ||
                dp_opt < 0 || dp_opt > 5 || dp_opt != floor(dp_opt)) {
                jmvcore::reject(
                    .("Decimal places must be a whole number between 0 and 5."),
                    code = "invalid_decimal_places"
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

            # A whole-number column that jamovi holds as Nominal or Ordinal
            # arrives as a factor carrying its recorded values; toNumeric()
            # returns those values (never the level codes). A plain factor or
            # text column has no values attribute and is still excluded below.
            run_data <- self$data
            for (var in vars) {
                if (!is.null(attr(run_data[[var]], "values", exact = TRUE))) {
                    converted <- jmvcore::toNumeric(run_data[[var]])
                    if (is.numeric(converted)) run_data[[var]] <- converted
                }
            }

            # Remove non-numeric variables and variables with all NAs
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

            vars <- setdiff(vars, vars_to_remove)

            if (length(vars) == 0L) {
                jmvcore::reject(
                    .("No usable numeric variables remain. Every selected variable is nonnumeric or entirely missing. Check the selection and active filters."),
                    code = "no_usable_variables")
            }

            private$.startRun()
            # Clear any introductory message if variables are selected.
            self$results$todo$setContent("<div></div>")

            # Summaries use each variable's own non-missing observations rather
            # than a common complete-case subset. Surface conditions that make
            # those variable-specific estimates especially easy to overinterpret.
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

            # Retrieve the data and construct the list of variables.
            dataset <- run_data
            # Use the filtered variable names directly as data[[]] keys. Round-tripping
            # through constructFormula/decomposeFormula can mangle names containing
            # spaces or special characters, breaking downstream dataset[[var]] lookups.
            var_list <- vars
            # mysummary function with optimized calculations
            mysummary <- function(myvar) {
                # Shapiro-Wilk runs per variable at up to n = 5000; yield here so
                # jamovi can process option changes and cancellations.
                private$.checkpoint(flush = FALSE)
                # var_list is numeric-only by construction (the is.numeric filter
                # above). jmvcore::toNumeric() is a no-op on character and factor
                # input, so it never was the guard it looked like; as.numeric()
                # matches what .gtExtras_style_fallback() and
                # .generateReportSentences() already do with the same columns.
                numeric_data <- as.numeric(dataset[[myvar]])

                # Sample size and missingness first, so the wording below can key
                # off the actual observation count rather than off a formatted NA.
                n_x <- sum(!is.na(numeric_data))
                missing_x <- sum(is.na(numeric_data))

                # Calculate all statistics at once with specified decimal places
                decimal_places <- self$options$decimal_places
                
                center <- mean(numeric_data, na.rm = TRUE)
                spread <- private$.safeSd(numeric_data)
                qs <- unname(stats::quantile(numeric_data, probs = c(0, .25, .5, .75, 1),
                                             na.rm = TRUE, type = 7))
                self$results$statistics$addRow(
                    rowKey = myvar, values = list(
                        variable = .descriptivesCellText(myvar), n = n_x, missing = missing_x,
                        mean = center, sd = if (is.finite(spread)) spread else "",
                        minimum = qs[1], q1 = qs[2], median = qs[3], q3 = qs[4], maximum = qs[5]))
                num_scale <- suppressWarnings(max(abs(numeric_data), na.rm = TRUE))
                mean_x <- private$.fmtNum(center, decimal_places, scale = num_scale)
                # SD is a spread. A large measurement origin must not suppress it.
                sd_x <- private$.fmtNum(spread, decimal_places, scale = spread)
                median_x <- private$.fmtNum(qs[3], decimal_places, scale = num_scale)
                q1_x <- private$.fmtNum(qs[2], decimal_places, scale = num_scale)
                q3_x <- private$.fmtNum(qs[4], decimal_places, scale = num_scale)
                min_x <- private$.fmtNum(qs[1], decimal_places, scale = num_scale)
                max_x <- private$.fmtNum(qs[5], decimal_places, scale = num_scale)
                dist_text <- ""
                # If the distribution diagnostics option is enabled, add additional tests.
                if (self$options$distr) {
                    # Shapiro-Wilk test (only valid if 3 <= sample size <= 5000)
                    # Use already cached numeric_data
                    valid_data <- na.omit(numeric_data)

                    # Initialize variables
                    p_val <- NA
                    w_val <- NA_character_
                    distribution_assessment <- NULL

                    # Check if data has variance (not all values identical)
                    n_unique <- length(unique(valid_data))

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
                            w_val <- formatC(unname(sw_test$statistic), format = "f", digits = 3)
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

                    # Normalize centered deviations to [-1, 1] before calling
                    # moments::skewness()/kurtosis(). Both statistics are location-
                    # and scale-invariant, so rescaling yields the exact same Type-1
                    # values while preventing x^4 overflow/underflow to NaN at
                    # extreme scales (e.g., 1e+/-100).
                    skew_num <- NA_real_
                    kurt_num <- NA_real_
                    if (length(valid_data) >= 3 && n_unique > 1) {
                        scaled_data <- private$.scaledDifferences(valid_data)$x
                        centered <- scaled_data - mean(scaled_data)
                        dev_scale <- max(abs(centered))
                        moments_x <- if (is.finite(dev_scale) && dev_scale > 0) centered / dev_scale else centered
                        skew_num <- moments::skewness(moments_x)
                        kurt_num <- moments::kurtosis(moments_x)
                    }
                    skew_val <- private$.fmtNum(skew_num, max(2L, decimal_places))
                    kurt_val <- private$.fmtNum(kurt_num, max(2L, decimal_places))
                    skew_available <- length(valid_data) >= 3 && n_unique > 1 && is.finite(skew_num)
                    # For n = 3, unadjusted Pearson kurtosis b2 is algebraically
                    # identical to 1.5 for every non-constant 3-point sample;
                    # require n >= 4 before displaying kurtosis.
                    kurt_available <- length(valid_data) >= 4 && n_unique > 1 && is.finite(kurt_num)

                    if (is.na(p_val)) {
                        # Shapiro-Wilk eligibility is independent of whether the
                        # descriptive moments can be computed. For n > 5000, retain
                        # skewness and kurtosis while explaining why Shapiro-Wilk is
                        # unavailable. Suppress only genuinely undefined moments.
                        if (skew_available && kurt_available) {
                            dist_text <- private$.fmtVar(
                                .("<br><em>Distribution diagnostics for {variable}:</em> skewness = {skewness}; kurtosis = {kurtosis} (Type 1 method-of-moments; Pearson kurtosis, normal = 3). {assessment}"),
                                myvar,
                                skewness = skew_val,
                                kurtosis = kurt_val,
                                assessment = distribution_assessment
                            )
                        } else if (skew_available) {
                            dist_text <- private$.fmtVar(
                                .("<br><em>Distribution diagnostics for {variable}:</em> skewness = {skewness} (Type 1 method-of-moments); kurtosis requires at least 4 observations. {assessment}"),
                                myvar,
                                skewness = skew_val,
                                assessment = distribution_assessment
                            )
                        } else {
                            dist_text <- private$.fmtVar(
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
                            dist_text <- private$.fmtVar(
                                .("<br><em>Distribution diagnostics for {variable}:</em> Shapiro-Wilk p-value &lt; 0.001 (W = {w}); skewness = {skewness}; kurtosis = {kurtosis} (Type 1 method-of-moments; Pearson kurtosis, normal = 3). {assessment}"),
                                myvar,
                                w = w_val,
                                skewness = skew_val,
                                kurtosis = kurt_val,
                                assessment = distribution_assessment
                            )
                        } else if (skew_available) {
                            dist_text <- private$.fmtVar(
                                .("<br><em>Distribution diagnostics for {variable}:</em> Shapiro-Wilk p-value &lt; 0.001 (W = {w}); skewness = {skewness} (Type 1 method-of-moments); kurtosis requires at least 4 observations. {assessment}"),
                                myvar,
                                w = w_val,
                                skewness = skew_val,
                                assessment = distribution_assessment
                            )
                        } else {
                            dist_text <- private$.fmtVar(
                                .("<br><em>Distribution diagnostics for {variable}:</em> Shapiro-Wilk p-value &lt; 0.001 (W = {w}). {assessment}"),
                                myvar,
                                w = w_val,
                                assessment = distribution_assessment
                            )
                        }
                    } else {
                        if (skew_available && kurt_available) {
                            dist_text <- private$.fmtVar(
                                .("<br><em>Distribution diagnostics for {variable}:</em> Shapiro-Wilk p-value = {p} (W = {w}); skewness = {skewness}; kurtosis = {kurtosis} (Type 1 method-of-moments; Pearson kurtosis, normal = 3). {assessment}"),
                                myvar,
                                p = private$.fmtP(p_val),
                                w = w_val,
                                skewness = skew_val,
                                kurtosis = kurt_val,
                                assessment = distribution_assessment
                            )
                        } else if (skew_available) {
                            dist_text <- private$.fmtVar(
                                .("<br><em>Distribution diagnostics for {variable}:</em> Shapiro-Wilk p-value = {p} (W = {w}); skewness = {skewness} (Type 1 method-of-moments); kurtosis requires at least 4 observations. {assessment}"),
                                myvar,
                                p = private$.fmtP(p_val),
                                w = w_val,
                                skewness = skew_val,
                                assessment = distribution_assessment
                            )
                        } else {
                            dist_text <- private$.fmtVar(
                                .("<br><em>Distribution diagnostics for {variable}:</em> Shapiro-Wilk p-value = {p} (W = {w}). {assessment}"),
                                myvar,
                                p = private$.fmtP(p_val),
                                w = w_val,
                                assessment = distribution_assessment
                            )
                        }
                    }
                }
                # A single observation has no standard deviation; printing
                # "Mean 5.00 \u{00B1} NA" reads as a broken calculation rather than
                # as an undefined quantity. Branch on the observation count, never
                # on the formatted SD: .fmtNum() maps every non-finite value to NA,
                # so an SD of NaN would be read back as "exactly one observation".
                # (jmvcore's OptionVariables rejects columns holding Inf before
                # .run() is reached, so today only n = 1 gets here - but the count
                # is the thing actually being asserted, so test the count.)
                if (n_x < 2) {
                    summary_text <- private$.fmtVar(
                        .("<strong>{variable}</strong> (N = {n}, missing = {missing}): Mean {mean} (SD not defined for a single observation). Median: {median} (minimum: {minimum}; maximum: {maximum})."),
                        myvar,
                        n = n_x, missing = missing_x, mean = mean_x,
                        median = median_x, minimum = min_x, maximum = max_x)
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
                    mean = mean_x,
                    sd = sd_x,
                    median = median_x,
                    q1 = q1_x,
                    q3 = q3_x,
                    minimum = min_x,
                    maximum = max_x
                )
                paste0(summary_text, dist_text, "<br><br>")
            }
            # lapply(), not purrr::map(): purrr re-wraps an error from mysummary()
            # and drops its code, so a checkpoint restart would read as a failure.
            results <- lapply(var_list, mysummary)
            # Count only the tests reported above, excluding skipped or failed tests.
            if (self$options$distr &&
                sum(vapply(private$.shapiroCache, function(x) !is.null(x$value), logical(1))) > 1L) {
                private$.addNotice(
                    "INFO",
                    .("Multiple distribution diagnostics"),
                    .("Shapiro-Wilk tests are reported for eligible variables without multiplicity adjustment. Treat these as exploratory distribution checks, not confirmatory hypothesis tests, and interpret them with the visual summaries.")
                )
            }
            # Collapse the per-variable summary strings into a single HTML string.
            # setContent() on an Html result item writes to a non-repeated protobuf
            # field, so a length > 1 vector (multiple variables) triggers a
            # serialization error. Each element already ends with <br><br>.
            results <- paste(unlist(results), collapse = "")
            self$results$text$setContent(results)
            # Conditions under which gt_plt_summary() cannot give a usable visual
            # table. Each is named in a notice and the numeric table is shown.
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
            # gtExtras bins each inline histogram with the Freedman-Diaconis width
            # 2 x IQR / n^(1/3), so one value far from the bulk (a 999 code) gives
            # thousands of SVG bars and megabytes of markup. Count them first.
            hist_bars <- vapply(var_list, function(v) {
                x <- as.numeric(dataset[[v]])
                if (mean(is.na(x)) >= 0.99) return(0)
                x <- x[is.finite(x)]
                if (length(x) < 2L) return(0)
                bw <- 2 * stats::IQR(x) / length(x)^(1 / 3)
                if (bw > 0) diff(range(x)) / bw else grDevices::nclass.FD(x)
            }, numeric(1))
            wide_vars <- var_list[hist_bars > 200]
            if (length(wide_vars) == 1L) {
                fallback_reasons <- c(fallback_reasons, private$.fmtVar(
                    .("{variable} has values far from the bulk of its data, so its inline histogram would need {bars} bars; a numeric summary table is shown instead. Check the variable for sentinel codes such as 999 before analysis."),
                    wide_vars, bars = format(ceiling(hist_bars[[wide_vars]]), scientific = FALSE, trim = TRUE), escape = FALSE))
            } else if (length(wide_vars) > 1L) {
                fallback_reasons <- c(fallback_reasons, private$.fmtVar(
                    .("{variable} have values far from the bulk of their data, so their inline histograms would need more than 200 bars each; a numeric summary table is shown instead. Check these variables for sentinel codes such as 999 before analysis."),
                    paste(wide_vars, collapse = ", "), escape = FALSE))
            }

            # CORRECT IMPLEMENTATION: Use gtExtras as intended by the package
            plot_dataset <- if (length(fallback_reasons) > 0L) {
                for (reason in fallback_reasons)
                    private$.addNotice("WARNING", .("Visual summary simplified"), reason)
                private$.gtExtras_style_fallback(dataset, var_list)
            } else tryCatch({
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
                dp <- self$options$decimal_places
                safe_sds <- vapply(var_list, function(v) private$.safeSd(dataset[[v]]), numeric(1))
                summary_table <- clean_data |>
                    gtExtras::gt_plt_summary(title = .("Continuous Variable Summary"))
                # Use the same stable SD as the native table, including finite
                # values where a large measurement origin obscures the spread.
                if (is.data.frame(summary_table[["_data"]]) &&
                    all(c("name", "SD") %in% names(summary_table[["_data"]]))) {
                    row_map <- match(summary_table[["_data"]][["name"]], names(clean_data))
                    mapped_sd <- ifelse(is.na(row_map), NA_real_, safe_sds[row_map])
                    fix_idx <- which(is.finite(mapped_sd))
                    if (length(fix_idx) > 0L)
                        summary_table[["_data"]][["SD"]][fix_idx] <- mapped_sd[fix_idx]
                }
                summary_table <- summary_table |>
                    # gt_plt_summary() has no precision argument and otherwise
                    # fixes these displayed statistics at one decimal place.
                    gt::fmt_number(
                        columns = c("Mean", "Median", "SD"),
                        decimals = dp,
                        use_seps = FALSE
                    ) |>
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
                row_scale <- vapply(clean_data, function(x) suppressWarnings(max(abs(x), na.rm = TRUE)), numeric(1))
                summary_table <- private$.gtSubPrecision(
                    summary_table, c("Mean", "Median", "SD"),
                    scale = unname(row_scale[match(summary_table[["_data"]][["name"]], names(clean_data))]),
                    dp = dp)

                # Convert directly with gt::as_raw_html(). Do NOT fall back to
                # as.character(summary_table): a gt_tbl is an S3 list, so
                # base::as.character() deparses 24 KB of internal list text
                # without erroring and blocks .gtExtras_style_fallback() (for
                # example when any column has n_valid == 1 and < 99% missing).
                html_result <- as.character(gt::as_raw_html(summary_table))
                label_cols <- match(summary_table[["_data"]][["name"]], names(clean_data))
                if (length(label_cols) > 0L && !anyNA(label_cols))
                    html_result <- private$.plainSparkLabels(html_result, clean_data[label_cols])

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

                htmltools::HTML(paste0(
                    private$.themeSafeGtHtml(html_result),
                    private$.rowLevelFootnoteHtml()
                ))
            }, error = function(e) {
                # A checkpoint restart is a plain error with code "restart".
                if (identical(e$code, "restart")) stop(e)
                # Preserve numerical output when gtExtras cannot render, but
                # disclose that the requested inline plots are absent.
                private$.addNotice(
                    "WARNING",
                    .("Visual summary simplified"),
                    .("The inline distribution plots could not be rendered, so a numeric summary table is shown instead. The descriptive estimates remain available; review the text summary for the same values."))
                private$.gtExtras_style_fallback(dataset, var_list)
            })
            
            
            self$results$text1$setContent(plot_dataset)
            
            # Educational material is optional so routine descriptive output stays
            # compact. One switch controls the three related guidance panels.
            if (self$options$show_guidance) {
                self$results$clinicalInterpretation$setContent(
                    private$.generateClinicalInterpretation(
                        var_list, dataset, n_excluded = length(vars_to_remove)))
                self$results$aboutAnalysis$setContent(private$.generateAboutContent())
                self$results$glossary$setContent(private$.generateGlossary())
            } else {
                self$results$clinicalInterpretation$setContent("<div></div>")
                self$results$aboutAnalysis$setContent("<div></div>")
                self$results$glossary$setContent("<div></div>")
            }
            
            # Generate outlier detection report if enabled
            if (self$options$outliers) {
                outlier_report <- private$.generateOutlierReport(var_list, dataset)
                self$results$outlierReport$setContent(outlier_report)
            } else {
                self$results$outlierReport$setContent("<div></div>")
            }
            
            # Generate report sentences if enabled
            if (self$options$report_sentences) {
                report_sentences <- private$.generateReportSentences(var_list, dataset)
                self$results$reportSentences$setContent(report_sentences)
            } else {
                self$results$reportSentences$setContent("<div></div>")
            }
        }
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

        # `scale` is the largest absolute observed value for location statistics
        # and the SD itself for spread. A non-zero statistic that rounds to zero at
        # `dp` decimals (an allele fraction of 0.002, an SD of 0.0004) keeps two
        # significant digits instead of printing "0.00"; a value that is only
        # floating-point noise relative to that scale still prints as zero.
        .fmtNum = function(x, dp = NULL, scale = NULL) {
            if (is.null(dp)) dp <- self$options$decimal_places
            if (length(x) == 0) return(character(0))
            v <- as.numeric(x)
            out <- trimws(formatC(v, format = "f", digits = dp))
            out <- sub("^-0(\\.0+)?$", "0\\1", out)
            if (!is.null(scale)) {
                tiny <- private$.subPrecision(v, dp, scale)
                out[tiny] <- private$.fmtTiny(v[tiny])
            }
            out[!is.finite(v)] <- NA_character_
            out
        },

        # TRUE where a non-zero statistic would print as zero at `dp` decimals
        # and is not floating-point noise relative to `scale` (see .fmtNum()).
        # Vectorized over `v` and `scale`.
        .subPrecision = function(v, dp, scale) {
            is.finite(v) & v != 0 & abs(v) < 0.5 * 10^(-dp) &
                is.finite(scale) & scale > 0 & abs(v) > 1e-8 * scale
        },

        .fmtTiny = function(v) trimws(formatC(v, format = "g", digits = 2)),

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

        # The gt summary tables print fixed decimals. A sub-precision statistic
        # gets the significant-digit text the text panels use, so the table and
        # the text never show "0.00" beside "0.0004". `scale` has one value per
        # table row; gt writes a negative sign as U+2212.
        .gtSubPrecision = function(tbl, columns, scale, dp) {
            for (col in columns) {
                values <- tbl[["_data"]][[col]]
                ref <- if (identical(col, "SD")) values else scale
                tiny <- which(private$.subPrecision(values, dp, ref))
                if (length(tiny) > 0L)
                    tbl <- gt::fmt(tbl, columns = gt::all_of(col), rows = tiny,
                                   fns = function(x) sub("^-", "\u2212", private$.fmtTiny(x)))
            }
            tbl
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

        # Concise row-level / available-case reminder appended beneath the
        # visual summary table (outside <table>) so it stays visible even when
        # show_guidance = FALSE without altering HTML table structure.
        .rowLevelFootnoteHtml = function() {
            paste0(
                "<p style='font-size: 0.85em; opacity: 0.85; margin-top: 6px; color: inherit;'>",
                .("Note: Statistics use each variable's available observations per row (unweighted). If rows are repeated blocks, cores, specimens, or visits per patient, aggregate to one row per patient before interpreting results at the patient level."),
                "</p>"
            )
        },

        # Fallback with gtExtras-style appearance
        .gtExtras_style_fallback = function(dataset, var_list) {
            # var_list arrives already filtered to numeric columns by .run(); the
            # single guard here asserts that invariant instead of silently
            # re-deriving it (the old re-filter and its empty branch never fired).
            if (length(var_list) == 0)
                return(htmltools::HTML(""))
            numeric_vars <- var_list

            # Match the text summary's precision (see decimal_places option)
            dp <- self$options$decimal_places

            # Calculate comprehensive summary statistics using vectorized operations
            calc_stats <- function(x) {
                x <- as.numeric(x)
                x_clean <- x[!is.na(x)]
                c(
                    n = length(x_clean),
                    missing = sum(is.na(x)),
                    mean = mean(x_clean, na.rm = TRUE),
                    sd = private$.safeSd(x_clean),
                    min = min(x_clean, na.rm = TRUE),
                    q25 = unname(quantile(x_clean, 0.25, na.rm = TRUE)),
                    median = median(x_clean, na.rm = TRUE),
                    q75 = unname(quantile(x_clean, 0.75, na.rm = TRUE)),
                    max = max(x_clean, na.rm = TRUE)
                )
            }
            
            # vapply with FUN.VALUE = numeric(9) always returns a 9 x k matrix,
            # k >= 1, so the old `if (!is.matrix(stats_matrix))` reshape was
            # unreachable and only made this path look defensive.
            stats_matrix <- vapply(dataset[numeric_vars], calc_stats, numeric(9))

            # A sub-precision statistic stays unrounded here so that
            # .gtSubPrecision() below can print its significant digits.
            row_scale <- pmax(abs(stats_matrix["min", ]), abs(stats_matrix["max", ]))
            rnd <- function(k) {
                v <- stats_matrix[k, ]
                ref <- if (identical(k, "sd")) v else row_scale
                ifelse(private$.subPrecision(v, dp, ref), v, round(v, dp))
            }

            summary_stats <- data.frame(
                Variable = numeric_vars,
                Type = rep(.("numeric"), length(numeric_vars)),
                N = round(stats_matrix["n", ]),
                Missing = round(stats_matrix["missing", ]),
                Mean = rnd("mean"),
                SD = rnd("sd"),
                Min = rnd("min"),
                Q25 = rnd("q25"),
                Median = rnd("median"),
                Q75 = rnd("q75"),
                Max = rnd("max"),
                stringsAsFactors = FALSE
            )
            
            # Create gtExtras-style table
            gt_table <- summary_stats |>
                gt::gt() |>
                gt::tab_header(
                    title = gt::md(paste0("**", .("Dataset Summary"), "**")),
                    subtitle = gt::md(paste0("*", .("Comprehensive statistics for numeric variables"), "*"))
                ) |>
                gt::fmt_number(
                    columns = c("Mean", "SD", "Min", "Q25", "Median", "Q75", "Max"),
                    decimals = dp,
                    use_seps = FALSE
                ) |>
                gt::sub_missing(
                    columns = "SD",
                    missing_text = "\u2014"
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
            gt_table <- private$.gtSubPrecision(
                gt_table, c("Mean", "SD", "Min", "Q25", "Median", "Q75", "Max"),
                scale = unname(row_scale), dp = dp)

            # Convert to HTML
            html <- paste0(
                private$.themeSafeGtHtml(as.character(gt::as_raw_html(gt_table))),
                private$.rowLevelFootnoteHtml()
            )
            return(htmltools::HTML(html))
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
                "<li>", .("Visual summary tables with distribution plots"), "</li>",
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
                "<li>", .("The decimal places option governs the text summary, the skewness and kurtosis values, the visual summary table, the outlier report and the draft statistical summary. P-values are normally shown to 3 decimal places, with additional digits near 0.05 when needed to preserve the test decision."), "</li>",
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
                
                # Bounds and values are formatted at the user's chosen precision;
                # they were fixed at 3 and 2 decimals respectively, which read as
                # more (or less) precision than the rest of the output.
                outlier_results[[var]] <- list(
                    outliers = outlier_indices,
                    values = outlier_values,
                    lower_bound = private$.fmtNum(lower_bound, scale = suppressWarnings(max(abs(var_data), na.rm = TRUE))),
                    upper_bound = private$.fmtNum(upper_bound, scale = suppressWarnings(max(abs(var_data), na.rm = TRUE))),
                    method = "iqr"
                )
            }
            
            return(outlier_results)
        },
        
        # Generate outlier detection report
        .generateOutlierReport = function(variables, dataset) {
            if (length(variables) == 0) return("")
            
            outlier_results <- private$.detectOutliers(dataset, variables)
            
            report_html <- paste0(
                "<div style='padding: 15px; background-color: rgba(255, 202, 33, 0.23); border-left: 4px solid #ffc107; margin: 10px 0; border-radius: 4px; color: inherit;'>",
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
                    flagged_values <- paste(private$.fmtNum(result$values, scale = max(abs(result$values))), collapse = ", ")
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
                "<p style='margin-top: 15px; padding-top: 10px; border-top: 1px solid #ffc107; font-size: 0.9em;'>",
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

                # Calculate statistics. These were hard-coded to 2 decimals, so a
                # user who set "Decimal places" to 4 got 4 in the summary and 2 in
                # the sentence they were told to paste into a manuscript.
                n <- length(var_clean)
                var_scale <- max(abs(var_clean))
                mean_val <- private$.fmtNum(mean(var_clean), scale = var_scale)
                spread <- private$.safeSd(var_clean)
                sd_val <- private$.fmtNum(spread, scale = spread)
                median_val <- private$.fmtNum(median(var_clean), scale = var_scale)
                quartiles_val <- unname(stats::quantile(var_clean, probs = c(0.25, 0.75), na.rm = TRUE, type = 7))
                q1_val <- private$.fmtNum(quartiles_val[1], scale = var_scale)
                q3_val <- private$.fmtNum(quartiles_val[2], scale = var_scale)
                min_val <- private$.fmtNum(min(var_clean), scale = var_scale)
                max_val <- private$.fmtNum(max(var_clean), scale = var_scale)

                # One translatable string per sentence: the old fragment
                # concatenation was untranslatable (a Turkish user got an English
                # sentence inside a translated frame) and could not be reordered.
                # "range {min}-{max}" also rendered as "range -5.00--1.00" for the
                # negative values routine in clinical chemistry.
                # Branch on the observation count, not on the formatted SD (same
                # reason as in mysummary()).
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
                        value = mean_val)
                } else {
                    private$.fmtVar(
                        .("For {variable}, {n} of {total} records had non-missing values ({missing} missing); the mean was {mean} (SD {sd}) and the median was {median} (IQR {q1} to {q3}; observed range {min} to {max})."),
                        var, n = n,
                        total = n_total, missing = n_missing,
                        mean = mean_val, sd = sd_val, median = median_val,
                        q1 = q1_val, q3 = q3_val,
                        min = min_val, max = max_val)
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
