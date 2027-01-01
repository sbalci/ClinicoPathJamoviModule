#' @title Survival Analysis for Continuous Explanatory Variable
#'
#' @description
#' Comprehensive survival analysis for continuous explanatory variables with optimal
#' cut-off determination, multiple cut-offs analysis, RMST analysis, residual diagnostics,
#' and advanced visualization options.
#'
#' @details
#' This function provides advanced survival analysis specifically designed for continuous
#' explanatory variables. It includes:
#'
#' **Core Features:**
#' - Optimal cut-off determination using maximally selected rank statistics
#' - Multiple cut-offs analysis with 4 different methods (quantile, recursive, tree-based, minimum p-value)
#' - Person-time analysis with interval stratification
#' - Date-based time calculation with multiple format support
#' - Multiple event level support (overall, cause-specific, and disease-free survival)
#' - Landmark analysis for time-dependent effects
#'
#' **Advanced Analytics:**
#' - Restricted Mean Survival Time (RMST) analysis
#' - Cox model residual diagnostics (Martingale, Deviance, Score, Schoenfeld)
#' - Log-log plots for proportional hazards assessment
#' - Enhanced error handling and data validation
#'
#' **Visualization Options:**
#' - Kaplan-Meier survival curves with optimal cut-offs
#' - Multiple cut-offs histogram with cut-point annotations
#' - Cumulative events and hazard plots
#' - KMunicate-style plots for publication
#' - Residual diagnostic plots (4-panel layout)
#' - Log-log plots for assumption checking
#'
#' @examples
#' \dontrun{
#' # Basic survival analysis with optimal cut-off
#' data("lung", package = "survival")
#' lung$status_binary <- ifelse(lung$status == 2, 1, 0)
#'
#' result1 <- survivalcont(
#'   data = lung,
#'   elapsedtime = "time",
#'   outcome = "status_binary",
#'   outcomeLevel = NULL, dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
#'   contexpl = "age",
#'   findcut = TRUE,
#'   sc = TRUE
#' )
#'
#' # Multiple cut-offs analysis with different methods
#' result2 <- survivalcont(
#'   data = lung,
#'   elapsedtime = "time",
#'   outcome = "status_binary",
#'   outcomeLevel = NULL, dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
#'   contexpl = "ph.karno",
#'   multiple_cutoffs = TRUE,
#'   num_cutoffs = "three",
#'   cutoff_method = "recursive",
#'   min_group_size = 15,
#'   sc = TRUE
#' )
#'
#' # RMST analysis with residual diagnostics
#' result3 <- survivalcont(
#'   data = lung,
#'   elapsedtime = "time",
#'   outcome = "status_binary",
#'   outcomeLevel = NULL, dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
#'   contexpl = "wt.loss",
#'   findcut = TRUE,
#'   rmst_analysis = TRUE,
#'   rmst_tau = 500,
#'   residual_diagnostics = TRUE,
#'   loglog = TRUE
#' )
#'
#' # Person-time analysis with date calculation
#' # Create sample data with dates
#' set.seed(123)
#' n <- 200
#' sample_data <- data.frame(
#'   biomarker = rnorm(n, 100, 25),
#'   event = rbinom(n, 1, 0.6),
#'   dx_date = as.Date("2020-01-01") + sample(0:365, n, replace = TRUE),
#'   fu_date = as.Date("2020-01-01") + sample(366:1095, n, replace = TRUE)
#' )
#'
#' result4 <- survivalcont(
#'   data = sample_data,
#'   tint = TRUE,
#'   dxdate = "dx_date",
#'   fudate = "fu_date",
#'   timetypedata = "ymd",
#'   timetypeoutput = "months",
#'   outcome = "event",
#'   outcomeLevel = NULL, dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
#'   contexpl = "biomarker",
#'   person_time = TRUE,
#'   time_intervals = "6, 12, 24",
#'   rate_multiplier = 1000
#' )
#'
#' # Comprehensive analysis with all features
#' result5 <- survivalcont(
#'   data = lung,
#'   elapsedtime = "time",
#'   outcome = "status_binary",
#'   outcomeLevel = NULL, dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
#'   contexpl = "meal.cal",
#'   findcut = TRUE,
#'   multiple_cutoffs = TRUE,
#'   num_cutoffs = "two",
#'   cutoff_method = "quantile",
#'   rmst_analysis = TRUE,
#'   rmst_tau = 400,
#'   residual_diagnostics = TRUE,
#'   person_time = TRUE,
#'   time_intervals = "100, 300, 500",
#'   sc = TRUE,
#'   ce = TRUE,
#'   ch = TRUE,
#'   kmunicate = TRUE,
#'   loglog = TRUE,
#'   ci95 = TRUE,
#'   risktable = TRUE
#' )
#' }
#'
#' @references
#' Hothorn, T., & Zeileis, A. (2008). Generalized maximally selected statistics.
#' Biometrics, 64(4), 1263-1269.
#'
#' Royston, P., & Parmar, M. K. (2013). Restricted mean survival time: an alternative
#' to the hazard ratio for the design and analysis of randomized trials with a
#' time-to-event outcome. BMC Medical Research Methodology, 13(1), 152.
#'
#' Morris, T. P., et al. (2019). Proposals on Kaplan-Meier plots in medical research
#' and a survey of stakeholder views: KMunicate. BMJ Open, 9(9), e030215.
#'
#' @importFrom R6 R6Class
#' @keywords internal
#' @return An \code{R6} class generator object for the \code{survivalcontClass} backend; used internally by the jamovi analysis wrapper and not called directly.

survivalcontClass <- if (requireNamespace("jmvcore")) {
    R6::R6Class(
        "survivalcontClass",
        inherit = survivalcontBase,
        private = list(
            .sourcifyOption = function(option) {
                if (!option$name %in% names(formals(survivalcont)))
                    return("")
                if (identical(option$name, "data"))
                    return(super$.sourcifyOption(option))
                value <- option$value
                if (is.list(value))
                    return("")
                if (is.character(value) && (length(value) != 1L || anyNA(value)))
                    return("")
                if (is.character(value)) {
                    if (identical(value, option$default))
                        return("")
                    return(paste0(option$name, " = ", encodeString(value, quote = '"')))
                }
                super$.sourcifyOption(option)
            },

            # Private fields for storing analysis results
            residuals_data = NULL,
            # In-memory only; reconstructed from the dataset after state restore.
            .cutpointPlotResult = NULL,
            # Result of .defineEventIndicator(), kept so .run() can render the
            # recode disclosure without redoing the work.
            .eventRecode = NULL,
            # TRUE below 10 events: descriptive output runs, cut-offs suppressed.
            .lowEventCount = FALSE,
            # What actually ran this cycle, as opposed to what the user ticked.
            .cutoffRan = FALSE,
            .multicutRan = FALSE,
            # Why .multipleCutoffs() returned NULL this cycle; .run() shows it.
            .multicutFailReason = NULL,
            # The marker's name inside surv_cutpoint(), which keys its result list by
            # column name beside its own "data", "minprop" and "cutpoint". A marker
            # called any of those aborted the search or lost the cut-off.
            .cutMarker = ".marker",

            # Competing Risk Helper Functions ----
            .isCompetingRisk = function(state = NULL) {
                # Check if competing risk analysis is active.
                #
                # The STATUS VECTOR decides this, not the options. This used to
                # read `self$options$multievent && analysistype == "compete"`
                # alone, which is blind to the outcomeorganizer hand-off: a
                # recoded Censored/Event/Competing column arrives already 0/1/2
                # with multievent = FALSE -- the user never fills
                # dod/dooc/awd/awod, that is the whole point of the recoded
                # column. The guard was therefore FALSE and the 0/1/2 vector
                # went into an ordinary survival::Surv(), which for a max status
                # of 2 subtracts 1 and NAs anything outside 0/1: Censored became
                # NA (row silently DELETED), Event became censored, and
                # Competing became the event. If this ever reverts to testing
                # the options alone, competing-risk data is analysed backwards
                # again with no warning.
                #
                # `state` is a plot's image$state. jmvcore's .load() restores
                # results from disk without calling .run(), so a renderer can
                # execute where private$.eventRecode is still NULL; the flag
                # then has to come off the serialised state.
                isTRUE(state$has_competing) ||
                    isTRUE(private$.eventRecode$has_competing) ||
                    (isTRUE(self$options$multievent) &&
                         identical(self$options$analysistype, "compete"))
            },

            .getDefaultCutpoints = function() {
                # Return time-unit aware default cutpoints (like singlearm)
                time_unit <- self$options$timetypeoutput
                switch(time_unit,
                    "days" = c(365, 1095, 1825),      # 1, 3, 5 years in days
                    "weeks" = c(52, 156, 260),        # 1, 3, 5 years in weeks
                    "months" = c(12, 36, 60),         # 1, 3, 5 years in months
                    "years" = c(1, 3, 5),             # 1, 3, 5 years
                    c(12, 36, 60)  # default to months if unknown
                )
            },

            # The factory text "12, 36, 60" is written in months but read in the selected
            # unit. Under any other unit, say so on the table and give the 1/3/5-year values.
            .factoryPointsNote = function(table, value, sentence = NULL) {
                factory <- identical(gsub("[[:space:]]", "", as.character(value)), "12,36,60") &&
                    !identical(self$options$timetypeoutput, "months")
                if (is.null(sentence))
                    sentence <- .("Time points 12, 36, 60 are read in {unit}, the selected time unit. This is also the built-in default, which is written in months; for 1, 3 and 5 years enter {points}.")
                table$setNote("unit_default", if (factory) .fmt(sentence,
                    unit = .timeUnitWord(self$options$timetypeoutput),
                    points = paste(private$.getDefaultCutpoints(), collapse = ", ")) else NULL)
            },

            # After a landmark, every reported time is measured FROM the landmark,
            # but the numbers carry no marker saying so -- a "median survival of 18
            # months" is really 18 months beyond the landmark. Stamp the tables that
            # print times on that scale.
            # x-axis label, including the landmark caveat when one is in force.
            .timeAxisLabel = function() {
                if (isTRUE(self$options$uselandmark) &&
                    is.finite(jmvcore::toNumeric(self$options$landmark)) &&
                    jmvcore::toNumeric(self$options$landmark) > 0)
                    .pasteT(.("Time ({unit}) from landmark"), unit = .timeUnitWord(self$options$timetypeoutput))
                else .pasteT(.("Time ({unit})"), unit = .timeUnitWord(self$options$timetypeoutput))
            },

            .landmarkSentence = function(results) {
                offset <- results$landmark_offset
                if (is.null(offset) || !is.finite(offset) || offset <= 0) return(NULL)
                .fmt(.("Times are measured from the landmark at {offset} {unit}, not from diagnosis; add {offset} to express a time as time from diagnosis."), offset = round(offset, 2), unit = .timeUnitWord(self$options$timetypeoutput))
            },

            .landmarkNote = function(tbl, results) {
                sentence <- private$.landmarkSentence(results)
                tbl$setNote("landmark", sentence)
                invisible(NULL)
            },

            .medianCiNote = function() {
                .("Confidence intervals use the complementary log-log transformation (conf.type='log-log'), as in Single Arm Survival, based on Greenwood's variance estimate; the median CI is the Brookmeyer-Crowley inversion of that pointwise band.")
            },

            # A cut-off is an observed marker value: six significant digits keep a
            # small marker from printing as 0 and a large one from moving a patient.
            .cutLabel = function(x) trimws(formatC(as.numeric(x), digits = 6, format = "fg")),

            # Translate only display labels created by surv_categorize().
            # Keep the fitted groups and exported cut-off column unchanged.
            .cutGroupLabels = function(x) {
                labels <- as.character(x)
                labels[labels == "high"] <- .("high")
                labels[labels == "low"] <- .("low")
                labels
            },

            # One year expressed in the selected output time scale. Single source
            # of truth for the factory-value rescaling in .plotEndTime()/.plotBy().
            .oneYear = function() {
                switch(self$options$timetypeoutput,
                    "days" = 365, "weeks" = 52, "months" = 12, "years" = 1, 12)
            },

            # Plot x-axis extent, unit-aware.
            #
            # `endplot` is an Integer option, so its default can only be a single
            # static number -- 60, which is five years ONLY in months. On a
            # day-scale study every survival curve was clipped at 60 days; on a
            # year-scale study the axis ran to 60 years. Treat the untouched
            # factory value as a request for the unit-aware 5-year point, as the
            # other survival analyses do. Any other value is the user's own and is
            # used as-is.
            .plotEndTime = function() {
                .plotWindow(self$options$endplot, self$options$byplot, self$options$timetypeoutput)$end
            },

            # Axis tick spacing, same factory-value rule (12 = one year in months).
            .plotBy = function() {
                .plotWindow(self$options$endplot, self$options$byplot, self$options$timetypeoutput)$by
            },

            # Safe plot y-axis bounds (fallback to [0, 1] when non-finite or inverted).
            .plotYLim = function() {
                y0 <- suppressWarnings(as.numeric(self$options$ybegin_plot))
                y1 <- suppressWarnings(as.numeric(self$options$yend_plot))
                if (length(y0) != 1L || length(y1) != 1L || !is.finite(y0) || !is.finite(y1) ||
                    y0 < 0 || y1 > 1 || y0 >= y1) {
                    return(c(0, 1))
                }
                c(y0, y1)
            },

            # Validated minimum group size percentage in [5, 30] (defaults to 10).
            .minGroupPct = function(warn = FALSE) {
                val <- suppressWarnings(as.numeric(self$options$min_group_size))
                if (length(val) != 1L || !is.finite(val) || val < 5 || val > 30) {
                    if (isTRUE(warn)) {
                        private$.addHtmlMessage(
                            "warning",
                            .("Invalid minimum group size"),
                            .("Minimum group size (%) must be between 5 and 30; defaulting to 10%.")
                        )
                    }
                    return(10)
                }
                val
            },

            # Backtick-quote non-syntactic names for formula strings via shared helper.
            .escapeVariableNames = function(var_names) {
                .escapeVariableNames(var_names)
            },

            # Map outcome to event-of-interest indicator respecting analysis type
            .eventOfInterestIndicator = function(outcome_vec) {
                if (!self$options$multievent) {
                    return(outcome_vec)
                }

                analysistype <- self$options$analysistype
                if (analysistype == "compete") {
                    # Cause-specific handling for event of interest; competing events censored
                    return(ifelse(outcome_vec == 1, 1,
                                  ifelse(is.na(outcome_vec), NA, 0)))
                }

                # overall and cause mappings are already 0/1
                return(outcome_vec)
            },

            # Helper function to create clinical tooltips and explanations
            .createClinicalTooltip = function(term, definition, example = NULL) {
                example_text <- if (!is.null(example)) {
                    paste0('<p style="margin: 8px 0 0 0; font-style: italic;"><strong>Example:</strong> ', example, '</p>')
                } else {
                    ""
                }

                tooltip_html <- glue::glue(
                    '<div style="background-color: rgba(33, 152, 239, 0.13); padding: 12px; border-radius: 6px; margin: 10px 0; border-left: 4px solid #1976d2; color: inherit;">
                        <h4 style="margin: 0 0 8px 0; color: inherit;">{term}</h4>
                        <p style="margin: 0;">{definition}</p>
                        {example_text}
                    </div>'
                )
                return(tooltip_html)
            },

            # Helper function to create clinical interpretation boxes
            .createInterpretationBox = function(title, content, warning = NULL) {
                # Every caller passes `warning = TRUE` as a FLAG ("style this as a
                # warning"), not as text -- so the box rendered a literal "TRUE"
                # under the content. Only interpolate `warning` when it is actual
                # message text.
                warning_html <- if (is.null(warning) || is.logical(warning)) {
                    ""
                } else {
                    glue::glue('<div class="warning-box"> {warning}</div>')
                }

                interpretation_html <- glue::glue(
                    '<div class="interpretation-box">
                    <h4 class="interpretation-title"> {title}</h4>
                    <div class="interpretation-content">{content}</div>
                    {warning_html}
                    </div>'
                )
                return(interpretation_html)
            },

            # Helper function to generate copy-ready clinical sentences
            .generateClinicalSentence = function(analysis_type, variable_name, result_values) {
                switch(analysis_type,
                    "cox_regression" = {
                        # `hr` arrives from finalfit pre-formatted, e.g.
                        # "0.30 (0.24-0.38, p<0.001)". as.numeric() on that returns
                        # NA *with a coercion warning*, and the warning handler
                        # below turned it into "N/A" -- so the sentence read
                        # "could not determine hazard ratio" for every perfectly
                        # valid model. Prefer a raw numeric when the caller
                        # supplies one (hr_numeric), otherwise pull the leading
                        # number out of the formatted string.
                        val <- result_values$hr_numeric
                        if (is.null(val) || length(val) == 0)
                            val <- result_values$hr

                        # `hr` can be a vector when a group has several rows; `||`
                        # on a vector errors under R >= 4.3, so reduce first.
                        if (length(val) > 1) val <- val[1]

                        if (is.null(val) || length(val) == 0 || all(is.na(val)) ||
                            identical(as.character(val), "-")) {
                            hr_val <- "N/A"
                        } else if (is.numeric(val)) {
                            hr_val <- round(val, 2)
                        } else {
                            # Leading number of a formatted "est (lo-hi, p=...)" string, as
                            # printed: its digits follow the CI width, and rounding it here
                            # told a reader that a real per-unit effect was "multiplied by 1".
                            token <- sub("^\\s*([0-9.eE+-]+).*$", "\\1", as.character(val))
                            hr_val <- if (is.na(suppressWarnings(as.numeric(token)))) "N/A" else token
                        }

                        if (identical(hr_val, "N/A")) {
                            glue::glue(.('Analysis of {variable} could not determine hazard ratio.'), variable = variable_name)
                        } else {
                            glue::glue(.('When {variable} increases by 1 unit, the instantaneous hazard rate of the event is multiplied by {hr} (a hazard ratio, not a risk ratio).'),
                                     variable = variable_name, hr = hr_val)
                        }
                    },

                    "median_survival" = {
                        median_val <- ifelse(is.null(result_values$median), "N/A", round(result_values$median, 1))
                        time_unit <- ifelse(is.null(result_values$time_unit), .("time units"), result_values$time_unit)
                        group_name <- ifelse(is.null(result_values$group), .("this group"), result_values$group)

                        if (median_val == "N/A") {
                            glue::glue(.('Median survival time for {group} could not be determined.'), group = group_name)
                        } else {
                            glue::glue(.('The median survival time for patients with {group} was {median} {time_unit}.'),
                                     group = group_name, median = median_val, time_unit = time_unit)
                        }
                    },

                    "cutoff_analysis" = {
                        cutoff_val <- if (is.null(result_values$cutoff)) "N/A" else private$.cutLabel(result_values$cutoff)
                        if (cutoff_val == "N/A") {
                            glue::glue(.('Optimal cut-off point for {variable} could not be determined.'), variable = variable_name)
                        } else {
                            glue::glue(.('The data-derived cut-off point for {variable} is {cutoff}; values at or below it form the low group and values above it the high group in this dataset.'),
                                     variable = variable_name, cutoff = cutoff_val)
                        }
                    },

                    # Default case
                    glue::glue(.('Analysis completed for {variable}.'), variable = variable_name)
                )
            },

            # Error recovery wrapper for safe analysis execution
            .lastAnalysisError = NULL,
            # " Reason reported: ..." for the notice of a step that .safeAnalysis() caught, or "".
            .failureReason = function() {
                if (is.null(private$.lastAnalysisError)) return("")
                paste0(" ", .pasteT(.("Reason reported: {reason}"), reason = private$.lastAnalysisError))
            },
            .safeAnalysis = function(analysis_function, context = "", fallback_value = NULL) {
                private$.lastAnalysisError <- NULL
                warn_env <- new.env(parent = emptyenv())
                warn_env$reported <- character()
                tryCatch({
                    withCallingHandlers(
                        analysis_function(),
                        warning = function(w) {
                            warning_message <- conditionMessage(w)
                            if (!warning_message %in% warn_env$reported) {
                                warn_env$reported <- c(warn_env$reported, warning_message)
                                warning_title <- if (nzchar(context)) {
                                    paste(context, .("warning"))
                                } else {
                                    .("Analysis warning")
                                }
                                private$.addHtmlMessage(
                                    "warning",
                                    warning_title,
                                    warning_message
                                )
                            }
                            invokeRestart("muffleWarning")
                        }
                    )
                }, error = function(e) {
                    # A jamovi restart arrives as an error; it is not a failed analysis.
                    if (identical(e$code, "restart")) stop(e)
                    # The caller reports the failure; keep the reason for its notice.
                    private$.lastAnalysisError <- conditionMessage(e)
                    return(fallback_value)
                })
            },

            # Clinical assumption checking
            .checkClinicalAssumptions = function(data, time_var, outcome_var, contexpl_var = NULL) {
                warnings <- list()
                # Sample size (n < 20 / n < 50) and marker variability (< 10 / < 20 unique
                # values) are reported once each, as notices in .run(); they are not
                # repeated in this box.
                n <- nrow(data)

                # Event rate checks
                events <- sum(data[[outcome_var]], na.rm = TRUE)
                event_rate <- events / n
                # The strong warning already reports heavy censoring and event counts.
                if (event_rate > 0.9) {
                    warnings <- append(warnings, glue::glue(
                        .('Very high event rate ({rate}%): few patients are censored. Check that censored patients were not coded as events.'),
                        rate = round(event_rate * 100, 1)
                    ))
                }

                # Follow-up time checks
                #
                # The threshold has to follow the selected output time scale. It was
                # hard-coded at 6, which is "6 months" only by coincidence: with the
                # scale set to years a perfectly ordinary 2.8-year median follow-up
                # was reported as "may be insufficient for meaningful survival
                # analysis", and with days a 100-day median was never flagged at all.
                # 6 months is the intended clinical threshold; express it in the
                # active unit.
                # The quantity graded here must be the FOLLOW-UP, by reverse
                # Kaplan-Meier (Schemper & Smith 1996). It was median(time),
                # which is the median time to event-or-censoring: in a
                # high-event cohort that sits far below the true observation
                # window, so this warning fired on cohorts whose follow-up was
                # perfectly adequate. See .medianFollowUp() in
                # R/utils-followup.R.
                # Status 0 is not "alive" under Cause Specific: an other-cause
                # death is a known end of observation, not a censoring.
                mfu <- .medianFollowUp(data[[time_var]],
                                       private$.eventRecode$alive[as.character(data$row_names)])
                median_time <- mfu$value
                short_followup <- switch(self$options$timetypeoutput,
                    "days"   = 183,
                    "weeks"  = 26,
                    "months" = 6,
                    "years"  = 0.5,
                    6)
                if (!is.na(median_time) && median_time < short_followup) {
                    safe_units <- htmltools::htmlEscape(.timeUnitWord(self$options$timetypeoutput))
                    warnings <- append(warnings, if (isTRUE(mfu$reverse)) glue::glue(
                        .('Short median follow-up ({time} {units}, reverse Kaplan-Meier). May be insufficient for meaningful survival analysis.'),
                        time = round(median_time, 1),
                        units = safe_units
                    ) else glue::glue(
                        .('Short median observed time ({time} {units}). Median follow-up could not be estimated by reverse Kaplan-Meier, so this is the median time to event-or-censoring, which understates how long the cohort was observed. Interpret the adequacy of follow-up with that in mind.'),
                        time = round(median_time, 1),
                        units = safe_units
                    ))
                }

                return(warnings)
            },

            # Helper function to restore original variable names in output tables
            .restoreOriginalNamesInTable = function(table_data, all_labels) {
                if (is.null(table_data) || nrow(table_data) == 0) return(table_data)

                # Create a mapping from cleaned names to original names
                name_mapping <- setNames(unlist(all_labels), names(all_labels))

                # Restore names in the first column (which typically contains variable names)
                if (ncol(table_data) > 0) {
                    first_col <- table_data[[1]]

                    # Process each row in the first column
                    for (i in seq_along(first_col)) {
                        current_name <- first_col[i]

                        # Skip if it's not a string or is empty
                        if (is.na(current_name) || current_name == "" || !is.character(current_name)) next

                        # Check if this name exists in our mapping and replace it
                        if (current_name %in% names(name_mapping)) {
                            table_data[i, 1] <- name_mapping[current_name]
                            next
                        }

                        # Also handle factor level names (e.g., "variable_name=level")
                        for (clean_name in names(name_mapping)) {
                            original_name <- name_mapping[clean_name]
                            if (startsWith(current_name, paste0(clean_name, "=")) ||
                                startsWith(current_name, paste0(clean_name, ":"))) {
                                table_data[i, 1] <- paste0(original_name, substr(current_name, nchar(clean_name) + 1L, nchar(current_name)))
                                break
                            }
                        }
                    }
                }

                return(table_data)
            },

            .detectCommonMisuses = function() {
                warnings <- c()

                # Detect inappropriate cut-off hunting
                # (num_cutoffs is capped at "four" in the UI, so the historical
                # "many cut-offs (>5)" warning branch could never fire; removed.)

                # Detect potential data snooping
                if (self$options$findcut && self$options$multiple_cutoffs) {
                    warnings <- c(warnings, .("Using both optimal cut-off and multiple cut-offs may lead to overfitting. Consider validation in independent dataset or cross-validation."
                    ))
                }

                # Landmark exclusion rate (>30%) is checked once in .cleandata(),
                # where it works for both direct elapsedtime and date-computed
                # intervals and avoids emitting duplicate warnings.

                return(warnings)
            },

            .markerGroups = function(n_cuts) {
                switch(as.character(n_cuts),
                    "1" = c("Low marker", "High marker"),
                    "2" = c("Low marker", "Middle marker", "High marker"),
                    "3" = c("Lowest marker", "Low-middle marker", "High-middle marker", "Highest marker"),
                    "4" = c("Lowest marker", "Low marker", "Middle marker", "High marker", "Highest marker"),
                    paste("Group", seq_len(n_cuts + 1)))
            },
            .requestedCutoffs = function() {
                switch(self$options$num_cutoffs, "two" = 2, "three" = 3, "four" = 4)
            },
            .survivalTimes = function(quiet = FALSE) {
                private$.parseSurvivalTimePoints(self$options$cutp, private$.getDefaultCutpoints(), quiet)
            },
            # Blank or "default" select 1, 3 and 5 years in the selected unit, as for
            # the survival time points; the factory "12, 36, 60" is used as typed.
            .intervalsTyped = function() {
                typed <- self$options$time_intervals
                if (tolower(gsub("[[:space:]]+", "", typed)) %in% c("", "default"))
                    private$.getDefaultCutpoints()
                else suppressWarnings(as.numeric(unlist(strsplit(trimws(typed), "[,[:space:]]+"))))
            },
            .personTimeRows = function(raw_bounds, longest = Inf) {
                bounds <- sort(unique(raw_bounds[is.finite(raw_bounds) & raw_bounds > 0 & raw_bounds < longest]))
                landmark <- isTRUE(self$options$uselandmark) && isTRUE(self$options$landmark > 0)
                starts <- c(0, bounds)
                rows <- c(overall = if (landmark) .("Overall (from landmark)") else .("Overall (0-max)"),
                          if (length(bounds)) stats::setNames(
                              paste0(starts, c(paste0("-", bounds), "+")), paste0("from:", starts)))
                lapply(rows, function(x) list(interval = x))
            },
            # `n_cuts` numbered cut-offs and the marker groups they form.
            .multipleCutoffRows = function(n_cuts, groups, times) {
                numbers <- seq_len(n_cuts)
                at <- expand.grid(time = times, group = groups, stringsAsFactors = FALSE)
                list(
                    multipleCutTable = stats::setNames(lapply(numbers, function(i)
                        list(cutpoint_number = i, group_created = groups[i + 1])), numbers),
                    multipleMedianTable = stats::setNames(lapply(groups, function(g) list(risk_group = g)), groups),
                    multipleSurvTable = stats::setNames(lapply(seq_len(nrow(at)), function(i)
                        list(risk_group = at$group[i], time_point = at$time[i])),
                        paste(at$group, at$time, sep = "_"))
                )
            },

            # The rows of each table that follow from the options. .init() lays them out, a run starts
            # by blanking them (`blank`) and fills them with .fillRow().
            .layoutKnownRows = function(blank = FALSE) {
                o <- self$options
                missing_time <- if (isTRUE(o$tint)) is.null(o$dxdate) || is.null(o$fudate) else is.null(o$elapsedtime)
                no_event <- isTRUE(o$multievent) &&
                    is.null(o$dod) && is.null(o$dooc) && is.null(o$awd) && is.null(o$awod)
                if (missing_time || is.null(o$outcome) || is.null(o$contexpl) || no_event ||
                    .competingDeclared(o, self$data)) return(invisible(NULL))
                variable <- .rocLabel(o$contexpl, note = FALSE)
                cut_groups <- c("high", "low")   # the order of surv_categorize() groups in survfit()
                cut_labels <- private$.cutGroupLabels(cut_groups)
                times <- private$.survivalTimes(quiet = TRUE)
                at <- expand.grid(time = times, group = 1:2)
                rows <- c(
                    list(coxTable = list(predictor = list(Explanatory = variable))),
                    if (isTRUE(o$stratified_cox) && length(o$strata_variable))
                        list(stratifiedCoxTable = list(predictor = list(term = variable))),
                    if (isTRUE(o$person_time))
                        list(personTimeTable = private$.personTimeRows(private$.intervalsTyped())),
                    if (isTRUE(o$rmst_analysis)) list(rmstTable = if (isTRUE(o$findcut))
                        stats::setNames(lapply(cut_labels, function(x) list(group = x)), cut_groups)
                        else list(Overall = list(group = "Overall"))),
                    if (isTRUE(o$findcut)) list(
                        rescutTable = list(cutoff = list()),
                        medianTable = stats::setNames(lapply(paste0(variable, " = ", cut_labels),
                                                             function(x) list(factor = x)), cut_groups),
                        survTable = stats::setNames(lapply(seq_len(nrow(at)), function(i) list(
                            strata = paste0(variable, " = ", cut_labels[at$group[i]]), time = at$time[i])),
                            paste(cut_groups[at$group], at$time, sep = "|"))),
                    if (isTRUE(o$multiple_cutoffs)) private$.multipleCutoffRows(
                        private$.requestedCutoffs(), private$.markerGroups(private$.requestedCutoffs()), times)
                )
                for (table_name in names(rows))
                    .layoutLabelledRows(self$results[[table_name]], rows[[table_name]], blank)
            },
            # Rows of the low and high groups when there is no cut-off.
            .footnoteNoCutoff = function(note) {
                cols <- c(rescutTable = "cutpoint", medianTable = "records", survTable = "surv", rmstTable = "rmst")
                for (table_name in names(cols))
                    .footnoteUnfilled(self$results[[table_name]], "Overall", cols[[table_name]], note)
            },
            .footnoteNoMultipleCutoffs = function(note) {
                cols <- c(multipleCutTable = "cutpoint_value", multipleMedianTable = "n_patients",
                          multipleSurvTable = "survival_prob")
                for (table_name in names(cols))
                    .footnoteUnfilled(self$results[[table_name]], character(), cols[[table_name]], note)
            },

            # init ----
            .init = function() {
                .initEventRecodeTable(self$results$eventRecodeTable, self$options, self$data)
                private$.layoutKnownRows()
                # Initialize HTML message outputs
                private$.initializeMessageOutputs()
                missing_time <- if (self$options$tint)
                    is.null(self$options$dxdate) || is.null(self$options$fudate)
                else is.null(self$options$elapsedtime)
                if (missing_time || is.null(self$options$outcome) || is.null(self$options$contexpl))
                    .clearIncompleteHtml(self$results)
                # Result visibility is declared once in survivalcont.r.yaml
                # (`visible:`); it is not mirrored here.
            }

            # getData ----
            ,
            .getData = function() {
                # The cleaned <-> original name mapping below is one-to-one:
                # janitor::clean_names() de-duplicates collisions with numeric
                # suffixes ("Age (yrs)", "Age yrs", "age.yrs" -> age_yrs,
                # age_yrs_2, age_yrs_3), and data.frame names are already unique,
                # so `all_labels == <original>` always matches exactly one column.
                mydata <- self$data

                original_names <- names(mydata)
                # Reserve internal column names and R reserved words before cleaning user
                # names. A source column named row_names (or an R keyword like `in` / `for`)
                # then receives a numeric suffix (e.g. `in_2`) and remains a valid identifier.
                internal_names <- c(
                    "row_names", "start", "end", "interval", "mytime", "myoutcome",
                    "myfactor", "rmst_groups", "risk_groups", "test_groups",
                    "if", "else", "repeat", "while", "function", "for", "in",
                    "next", "break", "true", "false", "null", "inf", "nan", "na"
                )
                names(mydata) <- janitor::make_clean_names(
                    c(internal_names, original_names)
                )[-seq_along(internal_names)]
                corrected_labels <- setNames(original_names, names(mydata))
                mydata$row_names <- .survivalRowIds(mydata)

                mydata <- labelled::set_variable_labels(
                    .data = mydata,
                    .labels = c(corrected_labels, row_names = "row_names")
                )

                # Only source variables belong in the selection/display mapping.
                all_labels <- labelled::var_label(mydata)[names(corrected_labels)]


                mytime <-
                    names(all_labels)[all_labels == self$options$elapsedtime]

                myoutcome <-
                    names(all_labels)[all_labels == self$options$outcome]

                mydxdate <-
                    names(all_labels)[all_labels == self$options$dxdate]

                myfudate <-
                    names(all_labels)[all_labels == self$options$fudate]

                mycontexpl <-
                    names(all_labels)[all_labels == self$options$contexpl]

                return(list(
                    "mydata_labelled" = mydata,
                    "mytime_labelled" = mytime,
                    "myoutcome_labelled" = myoutcome,
                    "mydxdate_labelled" = mydxdate,
                    "myfudate_labelled" = myfudate,
                    "mycontexpl_labelled" = mycontexpl,
                    "all_labels" = all_labels
                ))
            }

            # HTML Message Helper Methods ----
            ,
            .initializeMessageOutputs = function() {
                # Initialize all HTML message outputs as empty and invisible
                self$results$errors$setContent("")
                self$results$errors$setVisible(FALSE)

                self$results$strongWarnings$setContent("")
                self$results$strongWarnings$setVisible(FALSE)

                self$results$warnings$setContent("")
                self$results$warnings$setVisible(FALSE)

                self$results$infoMessages$setContent("")
                self$results$infoMessages$setVisible(FALSE)
            }
            ,
            .clearAnalysisOutputs = function() {
                .resetSurvivalRunState(self)
                for (tbl_name in c(
                    "coxTable", "stratifiedCoxTable", "personTimeTable",
                    "rmstTable", "residualsTable", "schoenfeldResidualsTable",
                    "rescutTable", "medianTable", "survTable",
                    "multipleCutTable", "multipleMedianTable", "multipleSurvTable"
                )) {
                    if (!is.null(self$results[[tbl_name]])) {
                        .deleteTableRows(self$results[[tbl_name]])
                    }
                }
                private$.layoutKnownRows(blank = TRUE)
                # The jamovi client skips an Html update whose content is "", so a run that
                # never refills these panels would keep the previous run's text on screen.
                for (html_name in c("coxSummary", "tCoxtext2", "personTimeSummary"))
                    self$results[[html_name]]$setContent("<div></div>")
                self$results$residualDiagnosticsExplanation$setContent("<div></div>")
                self$results$residualDiagnosticsExplanation$setVisible(FALSE)
                # Preformatted items are cleared by "".
                for (pre_name in c("rmstSummary", "medianSummary", "survTableSummary"))
                    self$results[[pre_name]]$setContent("")
            }

            ,
            .inputErrors = character(),
            .checking = FALSE,       # TRUE until the input is accepted
            .heldMessages = list(),  # messages of a run that may still be refused
            # The only place that empties the results: once the input is accepted, or when a variable is
            # missing. A refused run never gets here, so jamovi greys the previous results.
            .startResults = function() {
                private$.checking <- FALSE
                private$.initializeMessageOutputs()
                private$.clearAnalysisOutputs()
                self$results$clinicalWarnings$setContent("<div></div>")
                self$results$clinicalWarnings$setVisible(FALSE)
                self$results$eventRecodeInfo$setContent("<div></div>")  # "" would leave the previous run's disclosure
                for (held in private$.heldMessages) do.call(private$.addHtmlMessage, held)
                private$.heldMessages <- list()
            },
            .rejectInputErrors = function() {
                # A refused run shows its error only, so a warning that explains it (dates that could not be read) goes with it.
                held <- Filter(function(m) m[[1L]] %in% c("warning", "strongWarning"), private$.heldMessages)
                reasons <- c(private$.inputErrors, vapply(held, function(m) m[[3L]], character(1)))
                jmvcore::reject(paste(unique(reasons), collapse = " "))
            },
            # library-audit 2026-11-20 jsurvival [LOW] DEFERRED: Html message panels kept by maintainer
            #   decision; revisit when these messages have been tried as jmvcore::Notice in the jamovi app
            .addHtmlMessage = function(type, title, message) {
                if (identical(type, "error"))
                    private$.inputErrors <- c(private$.inputErrors, message)
                # render-state: .checking - FALSE outside .run(), so a plot redrawn from a saved file never holds
                if (private$.checking) {
                    private$.heldMessages[[length(private$.heldMessages) + 1L]] <- list(type, title, message)
                    return(invisible(NULL))
                }
                # Add a message to the appropriate HTML output
                # type: "error", "strongWarning", "warning", "info"

                # Determine which output to use and CSS class
                output_name <- switch(type,
                    "error" = "errors",
                    "strongWarning" = "strongWarnings",
                    "warning" = "warnings",
                    "info" = "infoMessages",
                    "warnings"  # default
                )

                css_class <- switch(type,
                    "error" = "error-message",
                    "strongWarning" = "strong-warning-message",
                    "warning" = "warning-message",
                    "info" = "info-message",
                    "warning-message"  # default
                )

                # Get current content
                current_content <- self$results[[output_name]]$content
                if (is.null(current_content)) {
                    current_content <- ""
                }

                # Create HTML for the new message
                new_message <- sprintf(
                    '<div class="%s" style="margin: 10px 0; padding: 10px; border-left: 4px solid; background-color: rgba(138, 155, 172, 0.06); color: inherit;">
                        <strong>%s:</strong> %s
                    </div>',
                    css_class,
                    htmltools::htmlEscape(title),
                    htmltools::htmlEscape(message)
                )

                # Append to current content
                updated_content <- paste0(current_content, new_message)

                # Update the output
                self$results[[output_name]]$setContent(updated_content)
                self$results[[output_name]]$setVisible(TRUE)
            }

            # todo ----
            ,
            .todo = function() {
                todo <- glue::glue(paste0(
                    '<div style="padding: 15px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid #007bff; color: inherit;"><h3 style="margin-top: 0; color: inherit;">',
                    .("Welcome to ClinicoPath - Survival Analysis for Continuous Variables"),
                    "</h3><p>",
                    .("<strong>Purpose:</strong> This tool helps you calculate an optimal cut-off for a continuous variable based on survival outcomes."),
                    "</p><h4>",
                    .("Analysis Features:"),
                    "</h4><ul><li>",
                    .("Automatic cut-off determination using maximally selected rank statistics"),
                    "</li><li>",
                    .("Median survival calculations"),
                    "</li><li>",
                    .("1, 3, 5-year survival estimates"),
                    "</li><li>",
                    .("Cox regression for continuous variables"),
                    "</li><li>",
                    .("Kaplan-Meier survival curves"),
                    "</li></ul><h4>",
                    .("Variable Requirements:"),
                    "</h4><ul><li>",
                    .("<strong>Explanatory Variable:</strong> Must be continuous (numeric)"),
                    "</li><li>",
                    .("<strong>Outcome Variable:</strong> Select the level representing death or event occurrence"),
                    "<ul><li>",
                    .("Use basic outcome level for simple analysis"),
                    "</li><li>",
                    .("Use advanced outcome options (Dead of Disease, Dead of Other, etc.) for overall, cause-specific, or disease-free survival analysis"),
                    "</li></ul></li><li>",
                    .("<strong>Survival Time:</strong> Should be numeric and continuous"),
                    "<ul><li>",
                    .("Enter directly, OR"),
                    "</li><li>",
                    .("Calculate from diagnosis/follow-up dates using advanced time options"),
                    "</li></ul></li></ul><h4>",
                    .("References:"),
                    "</h4><p>",
                    .("This function uses <code>survival</code>, <code>survminer</code>, and <code>finalfit</code> packages. Please cite jamovi and these packages in your publications."),
                    '</p><p><a href="https://cran.r-project.org/web/packages/survival/vignettes/survival.pdf" target="_blank">',
                    .("See survival package documentation here"),
                    "</a></p></div>"))

                html <- self$results$todo
                html$setContent(paste0(.multiEventPending(self$options), todo))
            }




            # Define Survival Time ----
            ,
            .definemytime = function() {

            ## Read Labelled Data ----

            labelled_data <- private$.getData()

            mydata <- labelled_data$mydata_labelled
            mytime_labelled <- labelled_data$mytime_labelled
            mydxdate_labelled <- labelled_data$mydxdate_labelled
            myfudate_labelled <- labelled_data$myfudate_labelled

            tint <- self$options$tint


                if (!tint) {
                    ### Precalculated Time ----

                    # The column carries no unit, so the option DECLARES the unit it is
                    # already in; nothing is converted. Days analysed under the default
                    # "months" printed day 12 as the 1-year survival.
                    private$.addHtmlMessage(
                        "info",
                        .("Time unit"),
                        sprintf(
                            .('Pre-calculated elapsed time is used exactly as supplied; no unit conversion is performed. The analysis assumes "%s" is the unit "%s" is already recorded in, and scales cutpoints, thresholds and axis labels accordingly. If that is not the unit of your data, change "Time Type in Output".'),
                            .timeUnitWord(self$options$timetypeoutput), self$options$elapsedtime))

                    mydata[["mytime"]] <-
                        jmvcore::toNumeric(mydata[[mytime_labelled]])

                    longest <- suppressWarnings(max(mydata[["mytime"]], na.rm = TRUE))
                    if (is.finite(longest) && longest / private$.oneYear() > 50)
                        private$.addHtmlMessage(
                            "warning",
                            .("Check the time unit"),
                            .fmt(.("The longest time in {var} is {longest} {unit}, which is more than 50 years. Check that {unit} is the unit this column is recorded in."),
                                 var = self$options$elapsedtime,
                                 longest = .fmtTimeLabel(longest),
                                 unit = .timeUnitWord(self$options$timetypeoutput)))


                } else if (tint) {
                    ### Time Interval ----

                    dxdate <- mydxdate_labelled
                    fudate <- myfudate_labelled
                    timetypedata <- self$options$timetypedata


                    # Check if input is numeric (Unix epoch) or text (requires parsing)
                    is_numeric_dx <- is.numeric(mydata[[dxdate]])
                    is_numeric_fu <- is.numeric(mydata[[fudate]])

                    date_notes <- list(shape = "", two_digit = NULL)
                    if (is_numeric_dx && is_numeric_fu) {
                        # Handle numeric Unix epoch input (from DateTime Converter)
                        #
                        # A bare number has no unit, so only epoch seconds are read.
                        # Day counts, Excel serials, YYYYMMDD and years are refused:
                        # read as seconds they divide the study duration by 86400 or
                        # more with no error.
                        for (col in list(list(dxdate, self$options$dxdate),
                                         list(fudate, self$options$fudate))) {
                            date_class <- .classifyNumericDates(mydata[[col[[1]]]])
                            if (!date_class$accepted && !identical(date_class$code, "empty"))
                                jmvcore::reject(.fmt(
                                    .("{var} contains numbers that cannot be read as dates (for example {example}). Numeric date columns must hold seconds since 1970. Convert the column with Date-Time Converter, or store the dates as text such as 2021-03-15."),
                                    var = col[[2]],
                                    example = base::format(date_class$example, scientific = FALSE, trim = TRUE)))
                        }
                        mydata[["start"]] <- as.POSIXct(mydata[[dxdate]], origin="1970-01-01", tz="UTC")
                        mydata[["end"]] <- as.POSIXct(mydata[[fudate]], origin="1970-01-01", tz="UTC")
                    } else if (!is_numeric_dx && !is_numeric_fu) {
                        # Handle text datetime input via lubridate
                        lubridate_functions <- list(
                            ymdhms = lubridate::ymd_hms,
                            ymd = lubridate::ymd,
                            ydm = lubridate::ydm,
                            mdy = lubridate::mdy,
                            myd = lubridate::myd,
                            dmy = lubridate::dmy,
                            dym = lubridate::dym
                        )

                        if (timetypedata %in% names(lubridate_functions)) {
                            # The shape guard, not the bare parser: lubridate reads text of the
                            # wrong shape at 100% (ymd_hms("15/01/2020 14:30") is 2015-01-20), and
                            # on a dd/mm vs mm/dd mismatch the rows that do parse are transposed.
                            # Refused values come back missing and are reported below instead of
                            # being removed later as "missing".
                            date_read <- .readSurvivalDates(mydata[[dxdate]], mydata[[fudate]], timetypedata)
                            date_notes <- .survivalDateNotes(date_read)
                            mydata[["start"]] <- date_read$start
                            mydata[["end"]] <- date_read$end
                            n_fail <- date_read$n_failed
                            n_dates <- date_read$n_inputs
                            if (!is.null(date_notes$two_digit))
                                private$.addHtmlMessage("strongWarning", .("Two-digit years"), date_notes$two_digit)
                            if (n_fail > 0) {
                                private$.addHtmlMessage(
                                    "warning",
                                    .("Unreadable dates"),
                                    paste(.fmt(.("{nfailed} of {ninputs} dates could not be read, so those patients were excluded. Check the date format: when it does not match the data, the dates that were read may have day and month swapped."),
                                         nfailed = n_fail, ninputs = n_dates), date_notes$shape))
                            }
                        } else {
                            return(NULL)
                        }
                    } else {
                        # Mixed types error
                        return(NULL)
                    }


                    if ( sum(!is.na(mydata[["start"]])) == 0 || sum(!is.na(mydata[["end"]])) == 0)  {
                        # Say why when the text's shape is the reason; otherwise the caller
                        # reports the generic failure.
                        if (nzchar(date_notes$shape))
                            jmvcore::reject(paste(
                                .("No date could be read with the selected date type."), date_notes$shape))
                        return(NULL)
                    }

                    # Registry placeholders parse as real dates.
                    for (col in list(list("start", self$options$dxdate),
                                     list("end", self$options$fudate))) {
                        plaus <- .checkDatePlausibility(mydata[[col[[1]]]])
                        if (plaus$n_implausible > 0L)
                            jmvcore::reject(.fmt(
                                .("{n} dates in {var} fall outside a plausible range (for example {example}). Replace placeholder dates before analyzing; a follow-up date such as 2199-01-01 is not a censoring date."),
                                n = plaus$n_implausible, var = col[[2]], example = plaus$examples[1]))
                    }

                    interval <- lubridate::interval(mydata[["start"]], mydata[["end"]])
                    mydata[["mytime"]] <- lubridate::time_length(interval, self$options$timetypeoutput)

                }


                df_time <- mydata %>% jmvcore::select(c("row_names", "mytime"))

                return(df_time)


            }

            # Define Outcome ----
            ,
            .definemyoutcome = function() {


            labelled_data <- private$.getData()

            mydata <- labelled_data$mydata_labelled
            myoutcome_labelled <- labelled_data$myoutcome_labelled


                # Delegated to the shared coder in utils-eventindicator.R. This block
                # previously had no null-check on outcomeLevel (it crashed with a
                # raw "replacement has 0 rows" error) and returned NULL silently
                # on a bad numeric outcome, leaving the user with a blank
                # analysis and no explanation.
                res <- .defineEventIndicator(
                    outcome      = mydata[[myoutcome_labelled]],
                    outcomeLevel = self$options$outcomeLevel,
                    multievent   = self$options$multievent,
                    analysistype = self$options$analysistype,
                    dod          = self$options$dod,
                    dooc         = self$options$dooc,
                    awd          = self$options$awd,
                    awod         = self$options$awod,
                    outcome_name = self$options$outcome
                )

                if (!is.null(res$error)) {
                    private$.addHtmlMessage("error", .("Outcome variable problem"), res$error)
                    return(NULL)
                }

                names(res$alive) <- as.character(mydata$row_names)
                private$.eventRecode <- res
                mydata[["myoutcome"]] <- res$status

                df_outcome <- mydata %>% jmvcore::select(c("row_names", "myoutcome"))

                return(df_outcome)

            }


            # Define Factor ----
            ,

            .definemyfactor = function() {


            labelled_data <- private$.getData()

            mydata_labelled <- labelled_data$mydata_labelled
            mycontexpl_labelled <- labelled_data$mycontexpl_labelled

            mydata <- mydata_labelled

            raw_factor <- mydata[[mycontexpl_labelled]]
            if (is.numeric(raw_factor) || !is.null(attr(raw_factor, "values", exact = TRUE))) {
                mydata[["myfactor"]] <- jmvcore::toNumeric(raw_factor)
            } else if (is.factor(raw_factor) || is.character(raw_factor)) {
                num_vals <- suppressWarnings(as.numeric(as.character(raw_factor)))
                non_na <- !is.na(raw_factor)
                if (any(non_na) && all(!is.na(num_vals[non_na]))) {
                    mydata[["myfactor"]] <- num_vals
                } else {
                    private$.addHtmlMessage(
                        "error",
                        .("Continuous variable problem"),
                        sprintf(
                            .("Variable \"%s\" is categorical (non-numeric) and cannot be analyzed as a continuous explanatory variable. Select a numeric variable, or use Survival Analysis for categorical predictors."),
                            self$options$contexpl
                        )
                    )
                    return(NULL)
                }
            } else {
                mydata[["myfactor"]] <- jmvcore::toNumeric(raw_factor)
            }


            df_factor <- mydata %>% jmvcore::select(c("row_names","myfactor"))

            return(df_factor)

            }

            # Validation Methods ----
            ,
            .validateAnalysisRequirements = function() {
                # Basic variable checks
                has_outcome <- !is.null(self$options$outcome)

                # If multi-event analysis is enabled, check for required event levels
                if (self$options$multievent) {
                    # Any assigned category starts the run. Requiring a death level kept a
                    # recurrence-only mapping (disease-free survival with Alive with Disease
                    # and Alive without Disease) on the welcome panel with nothing to say
                    # why; the shared coder reports a mapping it cannot use.
                    has_required_events <- !is.null(self$options$dod) || !is.null(self$options$dooc) ||
                        !is.null(self$options$awd) || !is.null(self$options$awod)
                    outcome_valid <- has_outcome && has_required_events
                } else {
                    outcome_valid <- has_outcome
                }

                # Check time variable requirements
                if (self$options$tint) {
                    # Time calculation from dates
                    time_valid <- !is.null(self$options$dxdate) && !is.null(self$options$fudate)
                } else {
                    # Direct elapsed time
                    time_valid <- !is.null(self$options$elapsedtime)
                }

                # Check continuous explanatory variable
                contexpl_valid <- !is.null(self$options$contexpl)

                basic_requirements <- outcome_valid && time_valid && contexpl_valid

                # Misuse Detection Guards
                #
                # These used to be written into the `todo` panel. `todo` is the
                # "you have not selected your variables yet" placeholder, and
                # .run() hides it (setVisible(FALSE)) on the very next line
                # whenever the requirements ARE met -- which is the only situation
                # in which a misuse warning is ever generated. So the data-snooping
                # and >30%-landmark-exclusion warnings were composed on every run
                # and never shown to anyone. They belong in the notices stream,
                # which .run() does not hide.
                if (basic_requirements && nrow(self$data) > 0) {
                    for (misuse_warning in private$.detectCommonMisuses())
                        private$.addHtmlMessage(
                            "warning",
                            .("Statistical Analysis Warning"),
                            misuse_warning)
                }

                return(basic_requirements)
            }
            ,
            .handleIncompleteAnalysis = function() {
                private$.todo()
                self$results$todo$setVisible(TRUE)
            }

            # Clean Data For Analysis ----
            ,
            .cleandata = function() {

            labelled_data <- private$.getData()

            mydata_labelled        <- labelled_data$mydata_labelled
            mytime_labelled        <- labelled_data$mytime_labelled
            myoutcome_labelled     <- labelled_data$myoutcome_labelled
            mydxdate_labelled      <- labelled_data$mydxdate_labelled
            myfudate_labelled      <- labelled_data$myfudate_labelled
            mycontexpl_labelled <- labelled_data$mycontexpl_labelled

                time <- private$.definemytime()
                outcome <- private$.definemyoutcome()
                factor <- private$.definemyfactor()

                if (is.null(time)) {
                    private$.addHtmlMessage(
                        "error",
                        .("Survival time problem"),
                        .("Survival time could not be calculated. Check the elapsed-time variable or the selected date variables and date format.")
                    )
                    return(NULL)
                }
                if (is.null(outcome))
                    return(NULL)
                if (is.null(factor)) {
                    if (!length(private$.inputErrors)) {
                        private$.addHtmlMessage(
                            "error",
                            .("Continuous variable problem"),
                            .("The selected continuous explanatory variable could not be read.")
                        )
                    }
                    return(NULL)
                }

                private$.checkpoint()

                cleanData <- dplyr::left_join(time, outcome, by = "row_names") %>%
                    dplyr::left_join(factor, by = "row_names")

                # Negative follow-up must be diagnosed BEFORE the landmark filter.
                #
                # .validateInputs() reports negative times, but it only runs after
                # .cleandata() -- and the landmark filter below deletes every row
                # with mytime < landmark first. Transposed diagnosis/follow-up dates
                # make every time negative, so with a landmark set the user was told
                # "No patients remain at risk at landmark time 1.00. Choose an
                # earlier landmark" and would keep lowering the landmark forever
                # instead of learning that their two date columns are swapped.
                n_negative <- sum(cleanData$mytime < 0, na.rm = TRUE)
                if (n_negative > 0) {
                    private$.addHtmlMessage(
                        "error",
                        .("Negative survival time"),
                        sprintf(
                            .("%d of %d record(s) have negative follow-up time. Follow-up cannot be negative; this usually means the diagnosis and follow-up date variables are swapped, or that the elapsed-time variable contains negative values."),
                            n_negative, nrow(cleanData)))
                    return(NULL)
                }

                # Landmark ----
                # https://www.emilyzabor.com/tutorials/survival_analysis_in_r_tutorial.html#landmark_method
                if (self$options$uselandmark) {

                  landmark <- jmvcore::toNumeric(self$options$landmark)
                    landmarked <- .applyLandmark(cleanData$mytime, landmark)

                    if (!landmarked$valid)
                        jmvcore::reject(.("Landmark time must be a finite, non-negative value."))

                    # Account for the landmark BEFORE the naOmit counter below, which
                    # otherwise attributes landmark exclusions to missing data. The
                    # >30% exclusion check in .detectCommonMisuses() reads
                    # self$options$elapsedtime and so never fires in date mode; this
                    # runs on the computed times and covers both.
                    n_pre_landmark <- nrow(cleanData)
                    n_na_time <- landmarked$n_missing
                    n_landmark_excluded <- landmarked$n_excluded
                    cleanData <- cleanData[landmarked$keep, , drop = FALSE]
                    cleanData$mytime <- landmarked$time[landmarked$keep]

                    # Rows with a missing time leave here, so naOmit cannot count them.
                    if (n_na_time > 0) {
                        private$.addHtmlMessage(
                            "warning",
                            .("Incomplete records excluded"),
                            sprintf(
                                .("%d of %d record(s) were excluded because survival time was missing."),
                                n_na_time, n_pre_landmark))
                    }

                    if (n_landmark_excluded > 0) {
                        excl_pct <- 100 * n_landmark_excluded / n_pre_landmark
                        private$.addHtmlMessage(
                            if (excl_pct > 30) "strongWarning" else "info",
                            .("Landmark exclusions"),
                            sprintf(
                                paste0(.("Landmark at %.2f %s: %d of %d patient(s) (%.1f%%) had an event or censoring at or before the landmark and were excluded; %d remain at risk. Reported times are measured FROM the landmark."),
                                       if (excl_pct > 30)
                                           paste0(" ", .("Excluding this share of the cohort can introduce selection bias; the landmark should be prespecified."))
                                       else ""),
                                landmark, .timeUnitWord(self$options$timetypeoutput),
                                n_landmark_excluded, n_pre_landmark, excl_pct,
                                nrow(cleanData)))
                    }

                    if (nrow(cleanData) == 0) {
                        private$.addHtmlMessage(
                            "error",
                            .("Landmark beyond follow-up"),
                            sprintf(
                                .("No patients remain at risk at landmark time %.2f. Choose an earlier landmark."),
                                landmark
                            )
                        )
                        return(NULL)
                    }
                }

                # Names cleanData ----

                if (self$options$tint) {
                    name1time <- "CalculatedTime"
                }

                if (!self$options$tint &&
                    !is.null(self$options$elapsedtime)) {
                    name1time <- mytime_labelled
                }

                name2outcome <- myoutcome_labelled

                if (self$options$multievent) {
                    name2outcome <- "CalculatedOutcome"
                }

                if (!is.null(self$options$contexpl)
                    ) {
                    name3contexpl <- mycontexpl_labelled
                    }

                if (identical(name1time, name3contexpl) ||
                    identical(name1time, name2outcome) ||
                    identical(name2outcome, name3contexpl)) {
                    jmvcore::reject(.("Follow-up Time, Outcome, and Continuous Explanatory Variable must be distinct columns."))
                }

                cleanData <- cleanData %>%
                    dplyr::rename(
                        !!name1time := mytime,
                        !!name2outcome := myoutcome,
                        !!name3contexpl := myfactor
                    )

                # The generated indicator must not replace a selected time/marker.
                analysis_outcome <- tail(make.unique(c(
                    names(cleanData), paste0(name2outcome, "_event")
                ), sep = "_"), 1L)
                cleanData[[analysis_outcome]] <- private$.eventOfInterestIndicator(cleanData[[name2outcome]])

                # naOmit ----
                n_before_complete_cases <- nrow(cleanData)
                cleanData <- jmvcore::naOmit(cleanData)
                if (nrow(cleanData) > 0 && !is.null(cleanData$row_names)) {
                    rownames(cleanData) <- as.character(cleanData$row_names)
                }
                n_excluded <- n_before_complete_cases - nrow(cleanData)

                if (n_excluded > 0) {
                    private$.addHtmlMessage(
                        "warning",
                        .("Incomplete records excluded"),
                        sprintf(
                            .("%d of %d record(s) were excluded because survival time, outcome, or the continuous explanatory variable was missing."),
                            n_excluded,
                            n_before_complete_cases
                        )
                    )
                }

                if (nrow(cleanData) == 0) {
                    private$.addHtmlMessage(
                        "error",
                        .("No complete records"),
                        .("No complete records remain after applying the selected variables and landmark restriction.")
                    )
                    return(NULL)
                }

                # Return Data ----

                return(
                    list(
                        "landmark_offset" = if (self$options$uselandmark)
                            jmvcore::toNumeric(self$options$landmark) else 0,
                        "landmark_excluded" = if (self$options$uselandmark) n_landmark_excluded else 0L,
                        # Raw dxdate->fudate interval for EVERY row, taken before
                        # the landmark shift/filter and naOmit; this is what the
                        # calculatedtime Output exports.
                        "calculated_time" = time,
                        "calculated_outcome" = outcome,
                        "name1time" = name1time,
                        "name2outcome" = name2outcome,
                        "analysis_outcome" = analysis_outcome,
                        "name3contexpl" = name3contexpl,
                        "cleanData" = cleanData,
                        "mytime_labelled" = mytime_labelled,
                        "myoutcome_labelled" = myoutcome_labelled,
                        "mydxdate_labelled" = mydxdate_labelled,
                        "myfudate_labelled" = myfudate_labelled,
                        "mycontexpl_labelled" = mycontexpl_labelled
                    )
                )

            }



            # Run Analysis ----
            ,
        .prepareContinuousRun = function() {
                private$.inputErrors <- character()
                private$.cutpointPlotResult <- NULL
                private$residuals_data <- NULL
                private$.heldMessages <- list()
                private$.checking <- TRUE
                on.exit(private$.checking <- FALSE, add = TRUE)
                private$.eventRecode <- NULL
                private$.cutoffRan <- FALSE
                private$.multicutRan <- FALSE
                private$.multicutFailReason <- NULL

                # Errors, Warnings ----

                ## No variable todo ----

                ## Validate Analysis Requirements ----
                not_continue_analysis <- !private$.validateAnalysisRequirements()


                if (not_continue_analysis) {
                    private$.startResults()
                    private$.handleIncompleteAnalysis()
                    return()
                }


                ## Input Validation and Data Checks ----

                # Enhanced input validation using helper method
                if (nrow(self$data) == 0) {
                    jmvcore::reject(.("Dataset contains no rows."))
                }

                private$.checkpoint()

                # Get Clean Data ----
                results <- private$.cleandata()

                if (is.null(results))
                    private$.rejectInputErrors()

                ## Competing risks are not implemented here ----
                # Gated once, rather than at each consumer: this analysis has ~15
                # places that build a survfit/coxph and only .cox was ever guarded.
                # survival::Surv() accepts the 0/1/2 competing-risk coding with a
                # warning jamovi never displays and then remaps 1 to censored,
                # 2 to event and 0 to NA -- so every one of those outputs would
                # render inverted. There is also no cumulative-incidence
                # implementation here to fall back on.
                #
                # This gate sits AFTER .cleandata(), not before it. It used to test
                # `multievent && analysistype == "compete"` at the very top of
                # .run(), which is FALSE for an outcomeorganizer hand-off -- the
                # 0/1/2 status arrives with multievent unset -- so exactly the case
                # that needs blocking walked straight past. .isCompetingRisk() reads
                # private$.eventRecode, which only exists once .cleandata() has run,
                # so the gate has to follow it.
                if (private$.isCompetingRisk()) {
                    private$.addHtmlMessage(
                        "error",
                        .("Competing risks not available in this analysis"),
                        .("Cut-off analysis for a continuous predictor does not support competing risks. Use Survival Analysis or Multivariable Survival Analysis for competing-risk models, or set survival type to Overall, Cause Specific, or Disease-Free here."))
                    private$.rejectInputErrors()
                }

                # The last checks. They stop on times or outcomes that are missing, not finite or negative,
                # and on data without any positive follow-up.
                if (!is.null(results$cleanData) &&
                    isFALSE(private$.validateInputs(
                        data = results$cleanData,
                        time_var = results$name1time,
                        outcome_var = results$name2outcome,
                        contexpl_var = results$name3contexpl)))
                    private$.rejectInputErrors()

                private$.startResults()

                # Always disclose how the outcome was recoded. A silent recode is a
                # clinical-safety hazard: the reader of a survival curve cannot otherwise
                # see which levels were collapsed into "censored", nor which estimand
                # the probability-scale outputs actually correspond to.
                if (!is.null(private$.eventRecode))
                {
                    self$results$eventRecodeInfo$setContent(
                        .describeEventIndicator(private$.eventRecode, self$options$outcome, followup = FALSE))
                    .fillEventRecodeTable(self$results$eventRecodeTable, private$.eventRecode)
                }

                # Event Count Validation (Critical for Survival Analysis) ----
                if (!is.null(results) && !is.null(results$cleanData) && !is.null(results$name2outcome)) {
                    # Calculate event count
                    n_events <- sum(results$cleanData[[results$name2outcome]] == 1, na.rm = TRUE)
                    n_total <- nrow(results$cleanData)

                    # ERROR: < 10 events (insufficient for analysis)
                    # Warn and continue with descriptive output; cut-point
                    # determination stays suppressed because a cut chosen from
                    # this few events would not generalise.
                    private$.lowEventCount <- n_events < 10
                    if (private$.lowEventCount) {
                        private$.addHtmlMessage(
                            type = "strongWarning",
                            title = sprintf(.("Only %d event(s) observed"), n_events),
                            message = sprintf(.("Only %d event(s) detected (n=%d total). Descriptive results are shown, but estimates from this many events are unstable with very wide confidence intervals. Cut-off determination is suppressed."), n_events, n_total)
                        )
                    }

                    # STRONG_WARNING: 10-19 events (very limited reliability)
                    if (n_events >= 10 && n_events < 20) {
                        private$.addHtmlMessage(
                            type = "strongWarning",
                            title = .("Limited Events"),
                            message = sprintf(.("Only %d events detected (n=%d total). Survival analysis with fewer than 20 events has very limited statistical reliability. Confidence intervals will be wide, median survival may be undefined, and Cox regression estimates are unstable. Consider: (1) collecting more data, (2) combining with external datasets, or (3) performing descriptive analysis only without hypothesis testing."), n_events, n_total)
                        )
                    }

                    # WARNING: 20-49 events (limited but acceptable)
                    if (n_events >= 20 && n_events < 50) {
                        private$.addHtmlMessage(
                            type = "warning",
                            title = .("Moderate Event Count"),
                            message = sprintf(.("%d events detected (n=%d total). Analysis is feasible but statistical power is limited. Confidence intervals may be wider than ideal. Results should be interpreted cautiously and ideally validated in larger cohorts."), n_events, n_total)
                        )
                    }

                    # Small sample size warning (below 20, .validateInputs() says "Very Small Sample")
                    if (n_total >= 20 && n_total < 50) {
                        private$.addHtmlMessage(
                            type = "warning",
                            title = .("Small Sample Size"),
                            message = sprintf(.("Total sample size n=%d is small for survival analysis. Asymptotic assumptions for confidence intervals and hypothesis tests may not hold. Results should be considered preliminary and validated in larger datasets."), n_total)
                        )
                    }

                    # Additional Data Quality Checks ----
                    # High censoring rate (event rate < 20% means >80% censored)
                    event_rate <- n_events / n_total
                    if (event_rate < 0.20) {
                        censoring_rate <- 100 * (1 - event_rate)
                        private$.addHtmlMessage(
                            type = "strongWarning",
                            title = .("High Censoring Rate"),
                            message = sprintf(.("%.1f%% of observations are censored (%d events among %d patients). Check the risk table and confidence intervals at prespecified times. Sparse late follow-up can make estimates imprecise or unavailable. Review reasons for censoring."), censoring_rate, n_events, n_total)
                        )
                    } else if (event_rate < 0.30 && event_rate >= 0.20) {
                        censoring_rate <- 100 * (1 - event_rate)
                        private$.addHtmlMessage(
                            type = "warning",
                            title = .("Moderate Censoring"),
                            message = sprintf(.("%.1f%% of observations are censored. While analysis is feasible, statistical power is reduced and late survival estimates may have wide confidence intervals."), censoring_rate)
                        )
                    }

                    # Short median follow-up is checked once, in
                    # .checkClinicalAssumptions() below, which renders into the
                    # Clinical Assumptions box. A second copy lived here and fired
                    # only for months (< 6) and years (< 2) with hard-coded
                    # thresholds, so month-scale data was warned twice in two
                    # different boxes while day- and week-scale data was never
                    # warned at all. Removed in favour of the unit-aware check.

                    # Limited variability in continuous explanatory variable
                    if (!is.null(results$name3contexpl) && !is.null(results$cleanData)) {
                        cont_var <- results$cleanData[[results$name3contexpl]]
                        if (!is.null(cont_var)) {
                            n_unique <- length(unique(cont_var[!is.na(cont_var)]))
                            if (n_unique < 10) {
                                private$.addHtmlMessage(
                                    type = "strongWarning",
                                    title = .("Very Limited Variability"),
                                    message = sprintf(.("Continuous variable \"%s\" has only %d unique values. This severely limits cut-off analysis and Cox regression assumptions. Consider: (1) treating as categorical, (2) verifying data quality, or (3) using a different variable with more variation."), self$options$contexpl, n_unique)
                                )
                            } else if (n_unique < 20) {
                                private$.addHtmlMessage(
                                    type = "warning",
                                    title = .("Limited Variability"),
                                    message = sprintf(.("Continuous variable \"%s\" has only %d unique values. While analysis is possible, optimal cut-off determination and Cox regression may be limited. Results should be interpreted cautiously."), self$options$contexpl, n_unique)
                                )
                            }
                        }
                    }
                }

                # Clinical Assumption Checking ----
            private$.publishContinuousModels(results)
        },

        .publishContinuousModels = function(results) {
                if (!is.null(results) && !is.null(results$cleanData)) {
                    clinical_warnings <- private$.checkClinicalAssumptions(
                        results$cleanData,
                        results$name1time,
                        results$name2outcome,
                        results$name3contexpl
                    )

                    if (length(clinical_warnings) > 0) {
                        warning_content <- private$.createInterpretationBox(
                            .("Clinical Assumptions Warning"),
                            paste(clinical_warnings, collapse = "<br><br>"),
                            warning = TRUE
                        )

                        # Store warnings for display
                        self$results$clinicalWarnings$setContent(warning_content)
                        self$results$clinicalWarnings$setVisible(TRUE)

                        # Notice removed - warnings displayed in HTML output only
                    }
                }

                if (!is.null(results$cleanData)) {
                    # Memory usage monitoring for large datasets
                    private$.checkMemoryUsage(results$cleanData)
                }


                # Run Analysis ----

                ## Run Continious Cox Regression ----
                private$.cox(results)



                ## Add the person-time analysis ----
                private$.checkpoint()  # Add checkpoint here

                # Run person-time analysis if enabled
                if (self$options$person_time) {
                    private$.personTimeAnalysis(results)
                }



                ## Run RMST analysis before cutoff (if enabled) ----
                # Whole-cohort RMST only when the cut-off block below will not run: there the
                # cut-off pass clears and rewrites the table, so a first pass only produced a
                # second, contradictory "Unsupported RMST horizon" message with another limit.
                if (self$options$rmst_analysis &&
                    !(self$options$findcut && !private$.lowEventCount)) {
                    private$.calculateRMST(results)
                }

                ## Run Residual diagnostics before cutoff (if enabled and cut-off block will not overwrite it) ----
                if (self$options$residual_diagnostics &&
                    !(self$options$findcut && !private$.lowEventCount)) {
                    private$.calculateResiduals(results)
                }

                ## Stratified Cox (if enabled) ----
                if (self$options$stratified_cox) {
                    private$.stratifiedCox(results)
                }

                ## Run Multiple Cut-offs Analysis (INDEPENDENT) ----
                multicut_results <- NULL



                if (self$options$multiple_cutoffs) {
                    # Use the original clean data, before any single cutoff processing
                    multicut_results <- if (private$.lowEventCount) NULL
                                        else private$.multipleCutoffs(results)
                    if (!is.null(multicut_results)) {
                        private$.multicutRan <- TRUE
                        private$.multipleCutoffTables(multicut_results)

                        # Persist only the vectors each renderer needs, and only for an
                        # image that is switched on (the state is saved into the .omv even
                        # when the image is hidden).
                        # state-payload: the histogram is drawn from the marker values; one
                        #   numeric column, about 8 KB per 1000 patients (2 KB compressed)
                        self$results$plotMultipleCutoffs$setState(list(
                            values = results$cleanData[[results$name3contexpl]],
                            cutoff_values = multicut_results$cutoff_values,
                            method = multicut_results$method
                        ))
                        if (isTRUE(self$options$sc)) {
                            # state-payload: the curves are refitted from rows; three columns
                            #   (time, status, group), about 16 KB per 1000 patients (8 KB compressed)
                            self$results$plotMultipleSurvival$setState(list(
                                time = results$cleanData[[results$name1time]],
                                outcome = results$cleanData[[results$analysis_outcome]],
                                risk_groups = multicut_results$risk_groups,
                                method = multicut_results$method
                            ))
                        }

                        # Add multiple cutoff groups to data
                        if (self$options$calculatedmulticut &&
                            self$results$calculatedmulticut$isNotFilled()) {
                            self$results$calculatedmulticut$setRowNums(results$cleanData$row_names)
                            self$results$calculatedmulticut$setValues(multicut_results$risk_groups)
                        }
                    } else if (private$.lowEventCount) {
                        private$.footnoteNoMultipleCutoffs(
                            .("Cut-off determination is suppressed with fewer than 10 events."))
                    } else {
                        reason <- private$.multicutFailReason
                        private$.footnoteNoMultipleCutoffs(.rocLabel(paste0(
                            .("The requested multiple cut-offs could not be estimated from these data"),
                            if (!is.null(reason)) paste0(": ", reason), "."), note = TRUE))
                        private$.addHtmlMessage(
                            "warning",
                            .("Multiple cut-offs unavailable"),
                            paste0(
                                .("The requested multiple cut-offs could not be estimated from these data"),
                                if (!is.null(reason)) paste0(": ", reason) else "",
                                ". ", .("Check variability, group-size constraints, and event counts, or use the continuous Cox model.")
                            )
                        )
                    }
                }

                # Add Calculated Time to Data (independent of cut-off analysis) ----
                # Export the raw interval, not cleanData$CalculatedTime: with a
                # landmark active that column is time FROM the landmark and rows
                # below the landmark are gone, so the exported "time from dxdate
                # to fudate" silently became a different quantity.
            private$.publishContinuousCutoff(results)
        },

        .publishContinuousCutoff = function(results) {
                if (self$options$tint && self$options$calculatedtime && self$results$calculatedtime$isNotFilled()) {
                    self$results$calculatedtime$setRowNums(results$calculated_time$row_names)
                    self$results$calculatedtime$setValues(results$calculated_time$mytime)
                }

                # Add Redefined Outcome to Data (independent of cut-off analysis) ----
                if (self$options$multievent  && self$options$outcomeredefined && self$results$outcomeredefined$isNotFilled()) {
                    self$results$outcomeredefined$setRowNums(results$calculated_outcome$row_names)
                    self$results$outcomeredefined$setValues(results$calculated_outcome$myoutcome)
                }

                ## Run Cut-off calculation and further analysis ----
                # Only the cut-off-specific block below depends on findcut; the
                # completion notices and educational explanations further down always run.
                if (self$options$findcut && private$.lowEventCount)
                    private$.footnoteNoCutoff(.("Cut-off determination is suppressed with fewer than 10 events."))
                if (self$options$findcut && !private$.lowEventCount) {


                ## Run Cut-off calculation ----
                res.cut <- private$.cutoff(results)

                if (is.null(res.cut)) {
                    private$.addHtmlMessage(
                        "warning",
                        .("Optimal cut-off unavailable"),
                        paste0(.("An optimal cut-off could not be estimated from these data. The continuous Cox model remains the primary analysis; check predictor variability, event count, and minimum group size."), private$.failureReason())
                    )
                    # No cut-off groups: report the whole-cohort RMST and continuous residuals instead.
                    if (self$options$rmst_analysis) private$.calculateRMST(results)
                    private$.footnoteNoCutoff(
                        .("No optimal cut-off could be estimated, so there are no low and high groups."))
                    if (self$options$residual_diagnostics) private$.calculateResiduals(results)
                    private$.addExplanations()
                    return()
                }

                private$.cutoffRan <- TRUE

                ## Run Cut-off Table ----
                private$.cutoffTable(res.cut)

                ## Run Categorise Data ----
                cutoffdata <- private$.cutoff2(res.cut, results)

                ## Validate group sizes after cut-off ----
                # Check for small groups that may produce unreliable statistics
                if (!is.null(cutoffdata) && !is.null(results$name3contexpl)) {
                    group_var <- results$name3contexpl
                    if (group_var %in% names(cutoffdata)) {
                        group_counts <- table(cutoffdata[[group_var]])
                        min_group_size <- min(group_counts)
                        min_group_name <- names(group_counts)[which.min(group_counts)]

                        # Count events in each group
                        outcome_var <- results$analysis_outcome
                        if (outcome_var %in% names(cutoffdata)) {
                            for (grp in names(group_counts)) {
                                grp_data <- cutoffdata[cutoffdata[[group_var]] == grp, ]
                                n_events_grp <- sum(grp_data[[outcome_var]], na.rm = TRUE)

                                # STRONG_WARNING for very small groups (n<10)
                                if (group_counts[grp] < 10) {
                                    private$.addHtmlMessage(
                                        type = "strongWarning",
                                        title = .("Very Small Group After Cut-off"),
                                        message = sprintf(.("Very small group size after cut-off: \"%s\" has only %d observations (%d events). Statistical tests (log-rank, Cox regression) are unreliable with such small groups. Consider: (1) alternative cut-off methods, (2) treating variable as continuous, or (3) collecting more data."), grp, group_counts[grp], n_events_grp)
                                    )
                                } else if (group_counts[grp] < 20) {
                                    # WARNING for small groups (10-19)
                                    private$.addHtmlMessage(
                                        type = "warning",
                                        title = .("Small Group After Cut-off"),
                                        message = sprintf(.("Small group size after cut-off: \"%s\" has %d observations (%d events). Statistical power is limited. Confidence intervals may be wide. Interpret results cautiously."), grp, group_counts[grp], n_events_grp)
                                    )
                                }

                                # Check events per group (minimum 5 for reliable survival analysis)
                                if (n_events_grp < 5 && n_events_grp > 0) {
                                    private$.addHtmlMessage(
                                        type = "strongWarning",
                                        title = .("Very Few Events in Group"),
                                        message = sprintf(.("Very few events in group \"%s\" (%d events out of %d observations). Survival estimates and confidence intervals are highly unstable. Median survival may be undefined. Cox regression unreliable."), grp, n_events_grp, group_counts[grp])
                                    )
                                }
                            }
                        }
                    }
                }

                ## Run RMST analysis with cutoff data (if enabled) ----
                if (self$options$rmst_analysis) {
                    private$.calculateRMST(results, cutoffdata)
                }

                ## Run Residual diagnostics with cutoff data (if enabled) ----
                if (self$options$residual_diagnostics) {
                    private$.calculateResiduals(results, cutoffdata)
                }








                ## Run median cutoff ----

                private$.mediancutoff(cutoffdata, results)

                ## Run life table cutoff ----

                private$.lifetablecutoff(cutoffdata, results)







                # Prepare Data For Plots ----

                private$.cutpointPlotResult <- res.cut
                self$results$plot4$setState(list(stateVersion = 2L))

                plotData2 <- list(
                    cutoffdata = cutoffdata[, intersect(c(results$name1time, results$analysis_outcome,
                                                          results$name3contexpl),
                                                        names(cutoffdata)), drop = FALSE],
                    results = list(
                        name1time = results$name1time,
                        analysis_outcome = results$analysis_outcome,
                        name3contexpl = results$name3contexpl
                    )
                    # ,
                    # not_continue_analysis = not_continue_analysis
                    )

                # Rows go only to the cut-off curves that are switched on; a hidden image's state is saved into
                # the .omv all the same
                shown <- c(plot5 = self$options$sc, plot2 = self$options$ce, plot3 = self$options$ch,
                           plot6 = self$options$kmunicate, plot7 = self$options$loglog)
                for (name in names(shown)) {
                    # state-payload: these curves are drawn from rows; three columns (time, status,
                    #   marker), about 5 KB per 1000 patients compressed
                    self$results[[name]]$setState(if (isTRUE(shown[[name]])) plotData2 else NULL)
                }

                # (residualsPlot state is set inside .calculateResiduals with the actual
                # residual data; do NOT overwrite it here with plotData2.)



                # Add calculatedcutoff to Data ----

                cutoffgr <- cutoffdata[[results$name3contexpl]]
                if (!is.factor(cutoffgr)) {
                    cutoffgr <- factor(cutoffgr, levels = c("low", "high"))
                }

                if (self$options$calculatedcutoff &&
                        self$results$calculatedcutoff$isNotFilled()) {
                        self$results$calculatedcutoff$setRowNums(results$cleanData$row_names)
                        self$results$calculatedcutoff$setValues(cutoffgr)
                }

                }
                # ---- End of cut-off-specific analysis block (findcut) ----

            # Analysis Completion INFO Notices ----
            # Add completion notices at the bottom (high position numbers)
            private$.finishContinuousRun(results)
        },

        .finishContinuousRun = function(results) {
            if (!is.null(results$cleanData) && !is.null(results$name3contexpl)) {
                # List completed analyses
                completed_analyses <- c()
                # These used to be built from the OPTIONS, so a suppressed or failed
                # cut-off search still announced "Successfully completed: cut-off
                # analysis" next to an empty table.
                if (isTRUE(private$.cutoffRan)) completed_analyses <- append(completed_analyses, .("cut-off analysis"))
                if (isTRUE(private$.multicutRan)) completed_analyses <- append(completed_analyses, .("multiple cut-off analysis"))
                # The rest are read off the tables (all emptied at the start of .run()),
                # so an RMST horizon error or a failed residual/Cox fit is not announced
                # as "Successfully completed".
                filled <- function(nm, col) .tableHasValues(self$results[[nm]], col)
                if (filled("rmstTable", "rmst")) completed_analyses <- append(completed_analyses, .("RMST analysis"))
                if (filled("residualsTable", "martingale")) completed_analyses <- append(completed_analyses, .("residual diagnostics"))
                if (filled("personTimeTable", "events")) completed_analyses <- append(completed_analyses, .("person-time analysis"))
                if (filled("coxTable", "all")) completed_analyses <- append(completed_analyses, .("Cox regression"))

                if (length(completed_analyses) > 0) {
                    analyses_list <- paste(completed_analyses, collapse = ", ")
                    private$.addHtmlMessage(
                        type = "info",
                        title = .("Analysis Complete"),
                        message = sprintf(.("Successfully completed: %s. Results are displayed in the tables and plots below. Review all sections carefully, paying special attention to any warnings or clinical assumptions."), analyses_list)
                    )
                }

                # Methodology notice (cite if publishing)
                if (isTRUE(private$.cutoffRan)) {
                    private$.addHtmlMessage(
                        type = "info",
                        title = .("Methodology Reference"),
                        message = .("The cut-off is the value that maximizes the standardized log-rank statistic (maximally selected rank statistic, survminer::surv_cutpoint / maxstat). The adjusted p in the cut-off table accounts for that search. A p-value computed afterwards on the low and high groups does not, and is not a valid test. Report the continuous Cox model as the primary analysis and validate the cut-off in independent data. When publishing, cite survminer and maxstat.")
                    )
                }
            }

            # Educational Explanations ----
            # Always add explanation content - visibility is controlled by YAML conditions
            private$.addExplanations()

        },

            .run = function() {
            private$.prepareContinuousRun()
            }





            # Continious Cox Regression ----
            ,
            .fitContinuousCox = function(formula, data) {
                withCallingHandlers(
                    survival::coxph(formula, data = data, x = TRUE),
                    warning = function(w) {
                        if (length(.coxConvergenceFailures(conditionMessage(w))))
                            stop(conditionMessage(w), call. = FALSE)
                    }
                )
            },

            .cox = function(results) {

                private$.checkpoint()

                ## Cox Regression ----

                # Wrap Cox regression analysis in error recovery
                cox_result <- private$.safeAnalysis(function() {

                    mytime <- results$name1time
                    myoutcome <- results$analysis_outcome
                    myfactor <- results$name3contexpl

                    mydata <- results$cleanData

                    mydata[[mytime]] <-
                        jmvcore::toNumeric(mydata[[mytime]])

                    # Guard against zero-event cohorts or constant markers before Cox fitting
                    n_ev <- sum(mydata[[myoutcome]] == 1, na.rm = TRUE)
                    x_vals <- jmvcore::toNumeric(mydata[[myfactor]])
                    x_fin <- x_vals[is.finite(x_vals)]
                    if (is.na(n_ev) || n_ev == 0L) {
                        stop(.("No events occurred in the analyzed cohort, so a Cox hazard ratio cannot be estimated."))
                    }
                    if (length(unique(x_fin)) < 2L || isTRUE(stats::sd(x_fin) == 0)) {
                        stop(.("The continuous explanatory variable is constant (zero variance), so a Cox hazard ratio cannot be estimated."))
                    }

                    myformula <-
                        paste("Surv(", private$.escapeVariableNames(mytime), ",", private$.escapeVariableNames(myoutcome), ")")

                    # cont_cut = 0 is load-bearing.
                    #
                    # finalfit's default is cont_cut = 5: a numeric explanatory
                    # variable with fewer than 5 distinct values is mutate_at'd to a
                    # FACTOR before the model is fitted. A 4-level integer score
                    # (Gleason group, Allred, budding tier) was therefore reported as
                    # four per-level hazard ratios -- 0.54 / 0.47 / 0.41 against a
                    # reference level -- where the continuous model gives a single
                    # HR of 0.7466. The table's own footnote still said "a one-unit
                    # increase", and every other path in this analysis (cox.zph, the
                    # cut-point search, RMST grouping, the residual model) kept using
                    # the untouched numeric column, so the displayed hazard ratios
                    # came from a different model than the rest of the report.
                    #
                    # Digits follow the CI width: on a marker in the thousands a strong
                    # per-unit effect is 1.00043, which two decimals print as 1.00
                    # beside p<0.001.
                    fit <- private$.fitContinuousCox(.asSurvivalFormula(paste0(
                        "survival::", myformula, " ~ ", private$.escapeVariableNames(myfactor))),
                        data = mydata)
                    cox_ci <- summary(fit)$conf.int
                    hr_digits <- ceiling(-log10(cox_ci[1, "upper .95"] - cox_ci[1, "lower .95"])) + 1
                    hr_digits <- if (is.finite(hr_digits)) min(15, max(2, hr_digits)) else 2

                    table_results <- finalfit::finalfit(
                        .data = mydata,
                        dependent = myformula,
                        explanatory = myfactor,
                        metrics = TRUE,
                        cont_cut = 0,
                        digits = c(hr_digits, hr_digits, 3)
                    )
                    # Both columns report the same one-predictor Cox model.
                    # Keep finalfit's p-value and use unrounded model limits.
                    limits <- cox_ci[1, c("exp(coef)", "lower .95", "upper .95")]
                    if (all(is.finite(limits)) && all(limits > 0) &&
                        any(round(limits, hr_digits) == 0)) {
                        interval <- .ratioInterval(limits[1], limits[2], limits[3], hr_digits)
                        for (j in 4:5) {
                            cell <- table_results[[1]][[j]]
                            table_results[[1]][[j]] <- paste0(interval, sub("^[^,]+", "", cell))
                        }
                    }
                    list(fit = fit, table_results = table_results)
                }, context = .("Cox regression analysis"))

                tCox <- cox_result$table_results

                # Check if Cox analysis was successful
                if (is.null(tCox) || is.null(tCox[[1]]) || is.null(tCox[[2]])) {
                    if (length(.coxConvergenceFailures(private$.lastAnalysisError))) {
                        private$.addHtmlMessage(
                            "strongWarning",
                            .("Cox model did not converge"),
                            .("Hazard ratios and their confidence intervals and p-values are withheld because the Cox model did not yield a reliable fit.")
                        )
                    }
                    error_msg <- paste0(.("Cox regression analysis failed. This may be due to insufficient data, convergence issues, or inappropriate data structure. Please check your variables and try again."), private$.failureReason()
                    )
                    self$results$tCoxtext2$setContent(private$.createInterpretationBox(
                        .("Analysis Error"), error_msg, warning = TRUE
                    ))
                    .footnoteUnfilled(self$results$coxTable, character(), "all", .rocLabel(error_msg, note = TRUE))
                    return()
                }

                # Restore original variable names in finalfit output table
                if (!is.null(tCox[[1]]) && nrow(tCox[[1]]) > 0) {
                    labelled_data <- private$.getData()
                    tCox[[1]] <- private$.restoreOriginalNamesInTable(tCox[[1]], labelled_data$all_labels)
                }

                # Test Proportional Hazards Assumption using cox.zph() ----
                # This is critical for validating Cox model assumptions
                tryCatch({
                    # Test proportional hazards assumption
                    zph_test <- survival::cox.zph(cox_result$fit)

                    # Check global test (overall model assumption)
                    global_p <- zph_test$table["GLOBAL", "p"]

                    if (!is.na(global_p) && global_p < 0.05) {
                        # PH assumption violated
                        private$.addHtmlMessage(
                            type = "strongWarning",
                            title = .("Proportional Hazards Assumption Violated"),
                            message = sprintf(.("Proportional hazards assumption violated (Schoenfeld residual test, %s). Cox model estimates may be unreliable. Hazard ratios may change over time. Consider: (1) time-varying coefficients, (2) the log-log plot for a visual check, or (3) a parametric survival model. Stratifying on another variable does not address non-proportionality of the marker itself."), .pValueText(global_p))
                        )
                    }

                    # Check individual covariate if applicable
                    # With one covariate its row and GLOBAL are the same test: one notice is enough.
                    if (nrow(zph_test$table) > 2) {
                        # Multiple rows mean we have individual covariate tests
                        covariate_rows <- rownames(zph_test$table)[rownames(zph_test$table) != "GLOBAL"]
                        for (var_name in covariate_rows) {
                            var_p <- zph_test$table[var_name, "p"]
                            if (!is.na(var_p) && var_p < 0.05) {
                                private$.addHtmlMessage(
                                    type = "strongWarning",
                                    title = .("Variable-Specific PH Violation"),
                                    message = sprintf(.("Proportional hazards assumption violated for \"%s\" (p=%.3f). The effect of this variable on hazard changes over time. Cox HR may not accurately represent the relationship across all time points."), var_name, var_p)
                                )
                            }
                        }
                    }
                }, error = function(e) {
                    # A failed PH test must never look like a passed one.
                    #
                    # This used to suppress the notice exactly when the message
                    # matched "singular" or "convergence" -- the two cases most
                    # worth reporting. The user then saw no proportional-hazards
                    # warning anywhere and had every reason to conclude the
                    # assumption held, when in fact the test never ran. The
                    # notice is now unconditional; only its wording varies.
                    fit_failure <- grepl("singular|convergence|infinite|did not converge",
                                         e$message, ignore.case = TRUE)

                    private$.addHtmlMessage(
                        type = "warning",
                        title = .("Proportional Hazards Test Could Not Be Performed"),
                        message = if (fit_failure) {
                            sprintf(.("The Cox model underlying the proportional hazards test did not converge (%s), so the assumption could NOT be tested. This is not evidence that proportional hazards holds. It usually means a covariate is collinear or perfectly separates the outcome, or that there are too few events. Check the Cox results below for implausibly large hazard ratios or very wide confidence intervals before interpreting them, and consider a log-log plot for visual assessment."),
                                    trimws(e$message))
                        } else {
                            .("The proportional hazards assumption could NOT be tested, so no conclusion about it should be drawn from the absence of a warning. This may occur with very small samples or perfect separation. Interpret the Cox results cautiously and consider visual inspection with log-log plots.")
                        }
                    )
                })

                # Create enhanced Cox results with clinical context
                cox_tooltip <- private$.createClinicalTooltip(
                    .("Cox Regression Analysis"),
                    .("Cox regression estimates the hazard ratio (HR) for a one-unit increase in the continuous predictor. HR > 1 indicates a higher instantaneous event rate and HR < 1 a lower rate, assuming a log-linear effect and proportional hazards."),
                    .("HR = 1.05 means each one-unit increase multiplies the hazard by 1.05; it is not a cumulative risk ratio and does not by itself establish causality.")
                )

                # Html content: markdown (**...**) would print literally.
                # Replace finalfit's post-exclusion dataframe count/Missing=0 with actual cohort counts.
                metrics_raw <- .tidyFinalfitMetrics(paste(as.character(unlist(tCox[[2]])), collapse = " "))
                n_total_df <- nrow(self$data)
                n_model_df <- nrow(results$cleanData)
                # Landmark exclusions are not missing data: count them separately.
                n_landmark_df <- if (is.null(results$landmark_excluded)) 0L else results$landmark_excluded
                n_missing_df <- max(0L, n_total_df - n_model_df - n_landmark_df)
                metrics_raw <- sub("Number in dataframe = [0-9]+",
                                   paste0("Number in dataframe = ", n_total_df), metrics_raw)
                metrics_raw <- sub("Missing = [0-9]+",
                                   paste0("Missing = ", n_missing_df,
                                          if (n_landmark_df > 0) paste0(", Excluded by landmark = ", n_landmark_df) else ""),
                                   metrics_raw)
                tCoxtext2 <- glue::glue(.('{tooltip}<p><b>Model Metrics:</b> {metrics}</p>'),
                    tooltip = cox_tooltip,
                    metrics = htmltools::htmlEscape(.coxMetricsText(metrics_raw)))

                if (self$options$uselandmark) {
                    landmark <- jmvcore::toNumeric(self$options$landmark)

                    tCoxtext2 <- glue::glue(.('{previous_text}<p><b>Landmark Analysis:</b> Analysis is conditional on remaining under observation and event-free through {time} {units}. This can address guarantee-time bias when the landmark is prespecified, but it changes the target population and does not remove ordinary confounding or lead-time bias.</p>'),
                        previous_text = tCoxtext2,
                        time = landmark,
                        units = htmltools::htmlEscape(.timeUnitWord(self$options$timetypeoutput)))
                }

                self$results$tCoxtext2$setContent(tCoxtext2)


                tCox_df <-
                    tibble::as_tibble(tCox[[1]], .name_repair = "minimal") %>%
                    janitor::clean_names(dat = ., case = "snake")


                # Continious Cox-Regression Table ----

                coxTable <- self$results$coxTable

                coxTable$setNote(
                    "scale",
                    .fmt(.("Hazard ratios are unadjusted and correspond to a one-unit increase in '{var}'. The model assumes a linear association with log hazard and proportional hazards over time."), var = .rocLabel(self$options$contexpl))
                )

                data_frame <- tCox_df

                # The first column was named "contexpl", which matches no column
                # declared in survivalcont.r.yaml (the column key there is
                # "Explanatory"). addRow() silently ignores an unmatched name, so
                # the variable-name column of the Cox table rendered empty on every
                # run -- the reader could not see WHICH predictor the hazard ratio
                # belonged to.
                names(data_frame) <- c(
                    "Explanatory",
                    "Levels",
                    "all",
                    "HR_univariable",
                    "HR_multivariable"
                )

                # One continuous predictor (cont_cut = 0), so one row.
                row_vals <- as.list(data_frame[1, ])
                row_vals$Explanatory <- .rocLabel(row_vals$Explanatory, note = FALSE)
                .fillRow(coxTable, "predictor", row_vals)


                # Continious coxTable explanation ----


                tCox_df <-
                    tibble::as_tibble(tCox[[1]], .name_repair = "minimal") %>%
                    janitor::clean_names(dat = ., case = "snake")

                names(tCox_df) <- names(data_frame) <- c(
                    "Explanatory",
                    "Levels",
                    "all",
                    "HR_univariable",
                    "HR_multivariable"
                )


                # https://stackoverflow.com/questions/38470355/r-fill-empty-cell-with-value-of-last-non-empty-cell

                while (length(ind <-
                    which(tCox_df$Explanatory == "")) > 0) {
                    tCox_df$Explanatory[ind] <- tCox_df$Explanatory[ind - 1]
                }

                # https://stackoverflow.com/questions/51180290/mutate-by-group-in-r

                # Enhanced clinical language summary
                tCox_df %>%
                    dplyr::group_by(Explanatory) %>%
                    dplyr::mutate(firstlevel = dplyr::first(Levels)) %>%
                    dplyr::mutate(
                        coxdescription = private$.generateClinicalSentence(
                            "cox_regression",
                            Explanatory,
                            list(hr = HR_multivariable, hr_univariate = HR_univariable)
                        )
                    ) %>%
                    dplyr::filter(HR_univariable != "-") %>%
                    dplyr::pull(coxdescription) -> coxSummary

                coxSummary <- htmltools::htmlEscape(coxSummary)

                # Add clinical interpretation box
                if (length(coxSummary) > 0) {
                    clinical_summary <- private$.createInterpretationBox(
                        .("Clinical Interpretation"),
                        paste(coxSummary, collapse = "<br><br>")
                    )

                    enhanced_summary <- paste(
                        clinical_summary,
                        "<br><hr><br>",
                        .("Copy-ready summary for clinical reports:"),
                        "<br><em>", paste(coxSummary, collapse = " "), "</em>",
                        sep = ""
                    )

                    self$results$coxSummary$setContent(enhanced_summary)
                } else {
                    # Reaching here means the filter above removed every row (no
                    # usable HR), not that anything was tested and found null.
                    # Reporting it as "no significant associations" invented a
                    # substantive negative finding out of an empty result.
                    self$results$coxSummary$setContent(
                        .("No Cox regression results are available to summarize. This usually means the model could not be fitted, or every hazard ratio was missing."))
                }
            }



                # Continuous Optimal Cut-off ----
            ,
            .cutoff = function(results) {
                min_pct <- private$.minGroupPct(warn = TRUE)

                # Wrap cutoff analysis in error recovery
                cutoff_result <- private$.safeAnalysis(function() {

                    mytime <- results$name1time
                    myoutcome <- results$analysis_outcome
                    myfactor <- results$name3contexpl

                    mydata <- results$cleanData

                    mydata[[mytime]] <-
                        jmvcore::toNumeric(mydata[[mytime]])

                    private$.checkpoint()

                    # https://rpkgs.datanovia.com/survminer/reference/surv_cutpoint.html

                    mydata[[private$.cutMarker]] <- mydata[[myfactor]]

                    res.cut <- survminer::surv_cutpoint(
                        mydata,
                        time = mytime,
                        event = myoutcome,
                        variables = private$.cutMarker,
                        minprop = min_pct / 100
                        # ,
                        # progressbar = TRUE
                    )

                    return(res.cut)

                }, context = .("Optimal cutoff analysis"), fallback_value = NULL)

                return(cutoff_result)

            }

            # Cut-off Table ----
            ,
            .cutoffTable = function(res.cut) {
                rescut_summary <- summary(res.cut)

                rescutTable <- self$results$rescutTable

                # Simple plain text title (table titles don't render HTML)
                rescutTable$setTitle(
                    .fmt(.("{var} Optimal Cut-off Analysis"), var = .rocLabel(self$options$contexpl))
                )

                # Add plain text interpretation note if cutoff was found
                if (!is.null(rescut_summary) && nrow(rescut_summary) > 0) {
                    cutoff_value <- rescut_summary[1, "cutpoint"]
                    variable_name <- self$options$contexpl

                    clinical_note <- .fmt(.("The data-derived cut-off point for {variableName} is {cutoffValue}; values at or below it form the low group and values above it the high group in this dataset."), variableName = variable_name, cutoffValue = private$.cutLabel(cutoff_value))

                    # Set table note with plain text (notes don't render HTML)
                    rescutTable$setNote("clinical", .rocLabel(clinical_note))
                }

                # Multiplicity caution (plain text)
                rescutTable$setNote("multiplicity", .("The statistic is the largest standardized log-rank score statistic over all candidate cut-offs. It uses a permutation variance, so it differs from the square root of a log-rank chi-square at the same cut. Adjusted p allows for that search (the smaller of the Lausen and Schumacher 1992 and Lausen, Sauerbrei and Schumacher 1994 approximations) and is conservative. A p-value computed on the low and high groups, including after exporting them, ignores the search and is not a valid test: it falls below 0.05 in about 43% of simulated data sets with no association. Validate the cut-off in independent data."))

                marker_stats <- res.cut[[private$.cutMarker]]
                data_frame <- rescut_summary
                data_frame$padjusted <- private$.selectionAdjustedP(
                    data_frame$statistic,
                    nrow(res.cut$data),
                    findInterval(marker_stats$cuts, sort(res.cut$data[[private$.cutMarker]])),
                    res.cut$minprop)
                .fillRow(rescutTable, "cutoff", c(data_frame[1, ]))
            }

            # Selection-adjusted p ----
            #
            # P(max |Z| >= b) over the cut-offs searched, with no true association. Two
            # published approximations, both conservative and each poor where the other
            # is good, so the smaller is used:
            # - Lausen & Schumacher (1992), Biometrics 48:73, for a continuum of cuts;
            #   overstates p when ties leave few cuts. minprop = 0.1, pmin = 0.007 gives
            #   the 0.123 of Hollander et al. (2004), Stat Med 23:1701, formula 3.
            # - The improved Bonferroni bound (Worsley 1982) of Lausen, Sauerbrei &
            #   Schumacher (1994), for the cuts actually searched, where `m` is the
            #   number of patients at or below each; overstates p as cuts multiply.
            # These are maxstat::pLausen92 and pLausen94, which jsurvival does not import.
            # In null simulations the smaller stayed at or below 5% for n = 40 to 1000,
            # with and without ties.
            ,
            .selectionAdjustedP = function(b, n, m, minprop) {
                pointwise <- 2 * stats::pnorm(b, lower.tail = FALSE)
                if (length(m) < 2L) return(pointwise)
                # Only Lausen (1992)'s continuous approximation requires b >= 1;
                # Lausen (1994)'s discrete Worsley bound applies for all b >= 0.
                continuous <- if (b < 1) {
                    1
                } else {
                    density <- stats::dnorm(b)
                    density * (b - 1 / b) * log((1 - minprop)^2 / minprop^2) + 4 * density / b
                }
                m1 <- m[-length(m)]
                m2 <- m[-1L]
                t <- sqrt(1 - m1 * (n - m2) / ((n - m1) * m2))
                discrete <- pointwise + max(sum(exp(-b^2 / 2) * (t - (b^2 / 4 - 1) * t^3 / 6)) / pi, 0)
                min(1, continuous, discrete)
            }

            # Categorise Data ----
            ,
            .cutoff2 = function(res.cut, results = NULL) {
                res.cat <- survminer::surv_categorize(res.cut)
                names(res.cat)[names(res.cat) == private$.cutMarker] <- results$name3contexpl
                if (!is.null(results) && !is.null(results$cleanData) &&
                    nrow(res.cat) == nrow(results$cleanData)) {
                    res.cat$row_names <- results$cleanData$row_names
                    rownames(res.cat) <- as.character(results$cleanData$row_names)
                }
                return(res.cat)
            }


            # Median ----
            ,
            .mediancutoff = function(cutoffdata, results) {

                private$.checkpoint()

                # 'results' is passed in from .run() (already computed via .cleandata())
                # to avoid re-running clean_names/labelled processing on every call.

                mydata <- cutoffdata

                ## Median Survival Table ----

                mytime <- results$name1time
                myoutcome <- results$analysis_outcome
                mycontexpl <- results$name3contexpl

                mydata[[mytime]] <-
                    jmvcore::toNumeric(mydata[[mytime]])


                # Escape variable names for safe formula construction
                escaped_time <- private$.escapeVariableNames(mytime)
                escaped_outcome <- private$.escapeVariableNames(myoutcome)
                escaped_contexpl <- private$.escapeVariableNames(mycontexpl)

                formula <-
                    paste('survival::Surv(',
                          escaped_time,
                          ',',
                          escaped_outcome,
                          ') ~ ',
                          escaped_contexpl)

                formula <- .asSurvivalFormula(formula)

                km_fit <- survival::survfit(formula, data = mydata, conf.type = "log-log")


                km_fit_median_df <- summary(km_fit)

                results1html <-
                    as.data.frame(km_fit_median_df$table) %>%
                    janitor::clean_names(dat = ., case = "snake") %>%
                    tibble::rownames_to_column(.data = .)


                results1table <- results1html
                names(results1table)[1] <- "factor"
                cut_groups <- .stripPrefix(results1table$factor, paste0(mycontexpl, "="))
                groups <- private$.cutGroupLabels(cut_groups)
                results2table <- results1table
                results2table$factor <- paste0(.rocLabel(self$options$contexpl, note = FALSE),
                                                " = ", groups)

                medianTable <- self$results$medianTable
                private$.landmarkNote(self$results$medianTable, results)
                medianTable$setNote("cimethod", private$.medianCiNote())
                max_obs_time <- max(mydata[[mytime]], na.rm = TRUE)
                if (is.finite(max_obs_time)) {
                    medianTable$setNote(
                        "rmean_horizon",
                        .fmt(
                            .("Restricted mean survival time (rmean) in this table is integrated up to the longest observed follow-up ({max} {unit}, survival::survfit default). For RMST at a prespecified or common group horizon (tau), see the Restricted Mean Survival Time table."),
                            max = round(max_obs_time, 2),
                            unit = .timeUnitWord(self$options$timetypeoutput)
                        )
                    )
                }
                data_frame <- results2table
                for (i in seq_along(data_frame[, 1, drop = TRUE])) {
                    .fillRow(medianTable, cut_groups[i], c(data_frame[i,]))
                    .footnoteMissingCells(medianTable, cut_groups[i], c(data_frame[i,]),
                        .("Not reached or not estimable within the observed follow-up."))
                }


                ## Median Survival Summary ----

                results1table %>%
                    dplyr::mutate(
                        factor_display = .pasteT(.("{variable} is {level}"),
                            variable = self$options$contexpl, level = groups),
                        lcl_str = ifelse(is.na(x0_95lcl), .("not reached"), as.character(round(x0_95lcl, digits = 2))),
                        ucl_str = ifelse(is.na(x0_95ucl), .("not reached"), as.character(round(x0_95ucl, digits = 2))),
                        ci_str = paste0("[", lcl_str, " - ", ucl_str, ", ", .("95% CI"), "]"),
                        description = dplyr::case_when(
                            is.na(median) ~ as.character(glue::glue(.('When {factor_val}, median survival was not reached during the observation period (the survival curve does not drop below 1/2).'),
                                factor_val = factor_display)),
                            TRUE ~ as.character(glue::glue(.('When {factor_val}, median survival is {median_val} {ci_str} {units}.'),
                                factor_val = factor_display,
                                median_val = round(median, digits = 2),
                                ci_str = ci_str,
                                units = .timeUnitWord(self$options$timetypeoutput)))
                        )
                    ) %>%
                    dplyr::select(description) %>%
                    dplyr::pull(.) -> km_fit_median_definition

                # Under censoring the median is where the KM curve reaches 50%, not where
                # half the subjects had the event; and a group without a median gets no
                # sentence about what its median means (same wording as Single Arm Survival).
                median_estimable <- any(is.finite(suppressWarnings(as.numeric(results1table$median))))
                medianSummary <- c(km_fit_median_definition,
                                   if (median_estimable) c(
                                       .("The Kaplan-Meier median is the first time at which estimated event-free probability is 50% or lower; if the curve is exactly 50% over an interval, the midpoint of that interval is reported."),
                                       .("Because the curve changes in steps, it need not equal exactly 50%; this is a cohort-level estimate, not a prediction that exactly half of individual patients survive beyond that time.")),
                                   private$.landmarkSentence(results)
                )


                self$results$medianSummary$setContent(medianSummary)

            }


            # Life Table ----
            ,
            .lifetablecutoff = function(cutoffdata, results) {

                private$.checkpoint()


                # survival table with flexible time points (preserving 1,3,5-yr default) ----

                # Use enhanced parsing method with 1,3,5 year defaults
                utimes <- private$.survivalTimes()
                private$.factoryPointsNote(self$results$survTable, self$options$cutp)

                # 'results' is passed in from .run() (already computed via .cleandata())
                # to avoid re-running clean_names/labelled processing on every call.

                mydata <- cutoffdata

                mytime <- results$name1time
                myoutcome <- results$analysis_outcome
                mycontexpl <- results$name3contexpl

                mydata[[mytime]] <-
                    jmvcore::toNumeric(mydata[[mytime]])


                # Escape variable names for safe formula construction
                escaped_time <- private$.escapeVariableNames(mytime)
                escaped_outcome <- private$.escapeVariableNames(myoutcome)
                escaped_contexpl <- private$.escapeVariableNames(mycontexpl)

                formula <-
                    paste('survival::Surv(',
                          escaped_time,
                          ',',
                          escaped_outcome,
                          ') ~ ',
                          escaped_contexpl)

                formula <- .asSurvivalFormula(formula)

                km_fit <- survival::survfit(formula, data = mydata, conf.type = "log-log")

                # Do not report survival at time points nobody was followed to.
                #
                # extend = TRUE carries the last Kaplan-Meier value and its interval
                # forward and relabels them with the requested time, so a cohort with
                # 30 months of follow-up printed a 60-month survival of 17.4%
                # (7.1-42.4) at n.risk = 0 -- a report-ready 5-year figure from 2.5
                # years of data. The multiple-cut-off table calls summary() WITHOUT
                # extend and prints NA for the same groups, so one result object
                # carried two contradictory 5-year statements; the RMST path already
                # hard-rejects horizons beyond observed follow-up.
                max_observed <- max(mydata[[mytime]], na.rm = TRUE)
                # When every group's curve has fallen to 0, survival beyond the last
                # time is a defined 0%, as in Single Arm Survival; nothing is extrapolated.
                strata_n <- if (is.null(km_fit$strata)) length(km_fit$surv) else km_fit$strata
                if (length(km_fit$surv) > 0 && all(km_fit$surv[cumsum(strata_n)] == 0))
                    max_observed <- Inf
                dropped <- utimes[utimes > max_observed]
                utimes <- utimes[utimes <= max_observed]
                survTable <- self$results$survTable
                .footnoteUnfilled(survTable, paste(rep(c("high", "low"), each = length(utimes)), utimes,
                                                   sep = "|", recycle0 = TRUE),
                    "surv", .("Beyond the observed follow-up of this group."))
                if (length(dropped) > 0)
                    self$results$survTable$setNote("horizon", .fmt(.("Time point(s) {dropped} have no estimate: they exceed the longest observed follow-up ({max} {unit}). Survival cannot be estimated beyond the data."), dropped = paste(dropped, collapse = ", "), max = round(max_observed, 2), unit = .timeUnitWord(self$options$timetypeoutput)))
                if (length(utimes) == 0) {
                    self$results$survTable$setNote("horizon", .fmt(.("No survival time point could be reported: every requested time exceeds the longest observed follow-up ({max} {unit}). Choose earlier time points."), max = round(max_observed, 2), unit = .timeUnitWord(self$options$timetypeoutput)))
                    self$results$survTableSummary$setContent("")
                    return()
                }

                km_fit_summary <- summary(km_fit, times = utimes, extend = TRUE)

                km_fit_df <-
                    as.data.frame(km_fit_summary[c(
                        "strata",
                        "time",
                        "n.risk",
                        "n.event",
                        "surv",
                        "std.err",
                        "lower",
                        "upper"
                    )])

                # Do not extrapolate survival beyond an individual stratum's longest
                # observed follow-up when one cut-off group ends earlier than the cohort.
                max_by_stratum <- tapply(mydata[[mytime]], mydata[[mycontexpl]], max, na.rm = TRUE)
                prefix <- paste0(mycontexpl, "=")
                s_chr <- as.character(km_fit_df$strata)
                stratum_levels <- ifelse(
                    startsWith(s_chr, prefix),
                    substr(s_chr, nchar(prefix) + 1L, nchar(s_chr)),
                    s_chr
                )
                stratum_max <- as.numeric(max_by_stratum[stratum_levels])
                # A curve that ended at 0 stays at 0: that is an estimate, not a gap.
                beyond_stratum <- !is.na(stratum_max) & km_fit_df$time > stratum_max & !(km_fit_df$surv %in% 0)
                if (any(beyond_stratum)) {
                    km_fit_df$surv[beyond_stratum] <- NA_real_
                    km_fit_df$std.err[beyond_stratum] <- NA_real_
                    km_fit_df$lower[beyond_stratum] <- NA_real_
                    km_fit_df$upper[beyond_stratum] <- NA_real_
                    affected_groups <- unique(stratum_levels[beyond_stratum])
                    affected_desc <- vapply(affected_groups, function(g) {
                        sprintf("%s = %s (max %s %s)", self$options$contexpl, g,
                                round(max_by_stratum[[g]], 2), .timeUnitWord(self$options$timetypeoutput))
                    }, character(1))
                    self$results$survTable$setNote(
                        "stratum_horizon",
                        .fmt(
                            .("Survival estimates are not reported (blank cells) for time points exceeding a group's longest observed follow-up: {groups}."),
                            groups = .rocLabel(paste(affected_desc, collapse = "; "))
                        )
                    )
                }

                # Greenwood/log-log limits have zero width where the curve is exactly 1
                # (before any event) or 0, and print as "100% (100%-100%)": false
                # certainty. Blank them, as Single Arm Survival does.
                km_boundary <- is.finite(km_fit_df$surv) & (km_fit_df$surv <= 0 | km_fit_df$surv >= 1)
                km_fit_df$lower[km_boundary] <- NA_real_
                km_fit_df$upper[km_boundary] <- NA_real_
                self$results$survTable$setNote("boundary_ci", if (any(km_boundary))
                    .("Confidence limits are left blank where the Kaplan-Meier event-free estimate is exactly 0% or 100%. The Greenwood-based complementary log-log interval degenerates at a probability boundary; the absence of observed events does not establish zero population risk."))

                km_fit_df2 <- km_fit_df

                groups <- private$.cutGroupLabels(stratum_levels)
                km_fit_df2$strata <- paste0(.rocLabel(self$options$contexpl, note = FALSE),
                                            " = ", groups)

                data_frame <- km_fit_df2

                surv_keys <- paste(stratum_levels, km_fit_df$time, sep = "|")
                private$.landmarkNote(self$results$survTable, results)


                for (i in seq_along(data_frame[, 1, drop = TRUE])) {
                    .fillRow(survTable, surv_keys[i], c(data_frame[i, ]))
                    surv_cells <- c(data_frame[i, c("surv", "lower", "upper")])
                    .footnoteMissingCells(survTable, surv_keys[i], surv_cells,
                        if (is.na(surv_cells$surv)) .("Beyond the observed follow-up of this group.")
                        else if (km_boundary[i]) .("Not estimable at this time point; see the table note.")
                        else .("Confidence limits could not be estimated for this survival estimate."))
                }




                # survTableSummary 1,3,5-yr survival summary ----

                km_fit_df$strata <- .pasteT(.("{variable} is {level}"),
                    variable = self$options$contexpl, level = groups)

                km_fit_df %>%
                    dplyr::mutate(
                        ci_str = ifelse(
                            is.na(surv) | is.na(lower) | is.na(upper),
                            "",
                            paste0("[", scales::percent(lower), "-", scales::percent(upper), ", ", .("95% CI"), "]")
                        ),
                        description = dplyr::case_when(
                            is.na(surv) ~ as.character(glue::glue(.('When {strata_val}, {time_val} {units} survival is not estimable (exceeds maximum observed follow-up in this group).'),
                                strata_val = strata, time_val = time,
                                units = .timeUnitWord(self$options$timetypeoutput))),
                            # A blanked (boundary) interval leaves "100.0% ." behind.
                            TRUE ~ sub(" \\.$", ".", as.character(glue::glue(.('When {strata_val}, {time_val} {units} survival is {survival} {ci_str}.'),
                                strata_val = strata, time_val = time,
                                survival = scales::percent(surv),
                                ci_str = ci_str,
                                units = .timeUnitWord(self$options$timetypeoutput))))
                        )
                    ) %>%
                    dplyr::select(description) %>%
                    dplyr::pull(.) -> survTableSummary

                self$results$survTableSummary$setContent(c(survTableSummary, private$.landmarkSentence(results)))
            }


            ,
            # Person-Time Analysis Function ----
            .personTimeAnalysis = function(results) {
                # Check if person_time option is enabled
                if (!self$options$person_time) {
                    return()
                }

                # Extract data
                mytime <- results$name1time
                myoutcome <- results$analysis_outcome
                mydata <- results$cleanData


                # Ensure time is numeric
                mydata[[mytime]] <- jmvcore::toNumeric(mydata[[mytime]])

                # Get total observed time
                total_time <- sum(mydata[[mytime]])

                # Count only event-of-interest (competing events are censored when present)
                total_events <- sum(mydata[[myoutcome]] == 1, na.rm = TRUE)

                # Get time unit
                time_unit <- self$options$timetypeoutput

                # Get rate multiplier
                rate_multiplier <- suppressWarnings(as.numeric(self$options$rate_multiplier))
                if (length(rate_multiplier) != 1L || !is.finite(rate_multiplier) || rate_multiplier <= 0) {
                    private$.addHtmlMessage(
                        "warning",
                        .("Invalid rate multiplier"),
                        .("Rate multiplier must be a positive number; defaulting to 100.")
                    )
                    rate_multiplier <- 100
                }

                # Calculate overall incidence rate
                overall_rate <- (total_events / total_time) * rate_multiplier

                # Calculate confidence intervals using Poisson exact method
                ci_lower <- (stats::qchisq(0.025, 2*total_events) / 2) / total_time * rate_multiplier
                ci_upper <- (stats::qchisq(0.975, 2*(total_events + 1)) / 2) / total_time * rate_multiplier

                # Exact (Garwood) bounds: a row with almost no accrued person-time
                # genuinely cannot rule out a very high rate. Correct, but it looks
                # like a bug without a footnote saying so. Do not cap it.
                self$results$personTimeTable$setNote(
                    "units",
                    .fmt(.("Rates are per {m} person-{unit}."),
                         m = base::format(rate_multiplier, scientific = FALSE, trim = TRUE),
                         unit = .timeUnitWord(time_unit)))
                self$results$personTimeTable$setNote(
                    "ci",
                    .("Exact (Garwood) Poisson 95% CI. Rows with 0 events give a one-sided 97.5% upper bound; intervals with very little accrued person-time yield correspondingly wide bounds."))

                round_rate <- function(x) {
                    ifelse(!is.finite(x) | x == 0 | abs(x) >= 0.01, round(x, 2), signif(x, 3))
                }

                # Add to personTimeTable - first the overall row
                raw_intervals <- private$.intervalsTyped()
                # rows-in-run: personTimeTable the time intervals end at the longest observed follow-up
                .layoutLabelledRows(self$results$personTimeTable,
                    private$.personTimeRows(raw_intervals, max(mydata[[mytime]], na.rm = TRUE)))
                private$.landmarkNote(self$results$personTimeTable, results)
                .fillRow(self$results$personTimeTable, "overall", list(
                    # Under a landmark, 0 is the landmark, not diagnosis.
                    interval=if (isTRUE(results$landmark_offset > 0)) .("Overall (from landmark)") else .("Overall (0-max)"),
                    events=total_events,
                    person_time=.roundFollowupTime(total_time, 2),
                    rate=overall_rate,
                    rate_ci_lower=ci_lower,
                    rate_ci_upper=ci_upper
                ))

                # Parse time intervals for stratified analysis
                # "[,\\s]+" is the regex [,\s]+, which inside a TRE bracket
                # expression means comma, literal backslash, or the letter "s" --
                # NOT whitespace. "12 36 60" therefore parsed to NA and every
                # boundary was silently dropped. Same class of bug as the one fixed
                # in .parseSurvivalTimePoints; use the same unambiguous pattern.
                private$.factoryPointsNote(self$results$personTimeTable, self$options$time_intervals,
                    .("Interval boundaries 12, 36, 60 are read in {unit}, the selected time unit. This is also the built-in default, which is written in months; for 1, 3 and 5 years enter {points}."))
                time_intervals <- sort(unique(raw_intervals[
                    is.finite(raw_intervals) & raw_intervals > 0 &
                        raw_intervals < max(mydata[[mytime]], na.rm = TRUE)
                ]))
                if (length(time_intervals) < length(raw_intervals)) {
                    private$.addHtmlMessage(
                        "warning",
                        .("Person-time intervals adjusted"),
                        .("Duplicate, non-positive, non-numeric, or out-of-range interval boundaries were ignored.")
                    )
                }

                if (length(time_intervals) > 0) {
                    # Create time intervals with configurable multiplier
                    max_time_extended <- private$.calculateTimeIntervals(mydata[[mytime]])
                    breaks <- c(0, time_intervals, max_time_extended)

                    # Loop through intervals
                    for (i in 1:(length(breaks)-1)) {
                        start_time <- breaks[i]
                        end_time <- breaks[i+1]

                        # Add checkpoint for responsiveness using configurable frequency
                        private$.performCheckpoint(i)

                        # Filter data for this interval
                        if (i == 1) {
                            # For first interval, include patients from the beginning
                            interval_data <- mydata
                            # But truncate follow-up time to the interval end
                            follow_up_times <- pmin(mydata[[mytime]], end_time)
                            # Count only event-of-interest inside interval
                            events_in_interval <- sum(mydata[[myoutcome]] == 1 & mydata[[mytime]] <= end_time, na.rm = TRUE)
                        } else {
                            # For later intervals, include only patients who survived past the previous cutpoint
                            survivors <- mydata[[mytime]] > start_time
                            interval_data <- mydata[survivors, ]

                            if (nrow(interval_data) == 0) {
                                # Skip if no patients in this interval
                                next
                            }

                            # Adjust entry time and follow-up time
                            adjusted_entry_time <- rep(start_time, nrow(interval_data))
                            adjusted_exit_time <- pmin(interval_data[[mytime]], end_time)
                            follow_up_times <- adjusted_exit_time - adjusted_entry_time

                            # Count only event-of-interest inside interval
                            events_in_interval <- sum(interval_data[[myoutcome]] == 1 &
                                                          interval_data[[mytime]] <= end_time &
                                                          interval_data[[mytime]] > start_time, na.rm = TRUE)
                        }

                        # Sum person-time in this interval
                        person_time_in_interval <- sum(follow_up_times)

                        # Calculate interval incidence rate
                        if (person_time_in_interval > 0) {
                            interval_rate <- (events_in_interval / person_time_in_interval) * rate_multiplier

                            # Calculate confidence intervals
                            if (events_in_interval > 0) {
                                interval_ci_lower <- (stats::qchisq(0.025, 2*events_in_interval) / 2) / person_time_in_interval * rate_multiplier
                                interval_ci_upper <- (stats::qchisq(0.975, 2*(events_in_interval + 1)) / 2) / person_time_in_interval * rate_multiplier
                            } else {
                                interval_ci_lower <- 0
                                interval_ci_upper <- (stats::qchisq(0.975, 2) / 2) / person_time_in_interval * rate_multiplier
                            }

                            # Add to personTimeTable
                            # The last break is max(time) * 1.1, an artefact of
                            # .calculateTimeIntervals() used to bound the pmin();
                            # printing it as the interval end advertised follow-up
                            # that does not exist (e.g. "60-385.715" when the
                            # longest observed time was 350.65). It is open-ended.
                            interval_label <- if (i == length(breaks) - 1)
                                paste0(start_time, "+") else paste0(start_time, "-", end_time)
                            .fillRow(self$results$personTimeTable, paste0("from:", start_time), list(
                                interval=interval_label,
                                events=events_in_interval,
                                person_time=.roundFollowupTime(person_time_in_interval, 2),
                                rate=interval_rate,
                                rate_ci_lower=interval_ci_lower,
                                rate_ci_upper=interval_ci_upper
                            ))
                        }
                    }
                }

                # Create summary text with interpretation
                event_scope <- if (private$.isCompetingRisk()) {
                    .("Event counts reflect the event of interest; competing events are treated as censored for rates.")
                } else if (self$options$multievent && self$options$analysistype == "overall") {
                    .("Event counts include all-cause events as defined in the outcome mapping.")
                } else {
                    .("Event counts reflect the specified event of interest.")
                }

                pt_ci_str <- paste0("[95% CI: ", round_rate(ci_lower), "-", round_rate(ci_upper), "]")
                landmark_html <- private$.landmarkSentence(results)
                landmark_p <- if (!is.null(landmark_html)) paste0("<p>", htmltools::htmlEscape(landmark_html), "</p>") else ""
                summary_html <- paste0(glue::glue(.('<h4>Person-Time Analysis Summary</h4>
                    <p>Total follow-up time: <b>{total_time_val} {units}</b></p>
                    <p>Number of events: <b>{events}</b></p>
                    <p>Overall incidence rate: <b>{rate}</b> per {multiplier} person-{units} {ci_str}</p>
                    <p>{scope}</p>
                    <p>This represents the rate at which events occurred in your study population. The incidence rate is calculated as the number of events divided by the total person-time at risk, accounting for varying follow-up durations across patients.</p>'),
                    total_time_val = .roundFollowupTime(total_time, 1),
                    units = htmltools::htmlEscape(.timeUnitWord(time_unit)),
                    events = total_events, rate = round_rate(overall_rate),
                    multiplier = htmltools::htmlEscape(as.character(rate_multiplier)),
                    ci_str = pt_ci_str,
                    scope = event_scope), landmark_p)

                self$results$personTimeSummary$setContent(summary_html)
            }







            # Cut-off Plot ----
            ,
            .plot4 = function(image4, ggtheme, theme, ...) {

                if (!self$options$findcut) {
                    return()
                }

                # render-route: data - the cut-point search is rebuilt from the dataset
                #   (requiresData); the state is a version stamp with no patient rows
                plotData <- image4$state

                if (is.null(plotData)) {
                    return()
                }

                # if (plotData$not_continue_analysis) {
                #     return()
                # }

                private$.checkpoint()

                # Legacy states also carried the patient frame inside res.cut.
                # Replace that payload before rebuilding the plot.
                if (!identical(plotData$stateVersion, 2L)) {
                    image4$setState(list(stateVersion = 2L))
                }
                res.cut <- private$.cutpointPlotResult
                if (is.null(res.cut)) {
                    if (is.null(self$data) || nrow(self$data) == 0L) return(FALSE)
                    # Isolate preprocessing notices from the live results: redraw
                    # must not append warnings or change completed tables.
                    fresh <- survivalcontClass$new(options = self$options, data = self$data)
                    fresh$init()
                    prep <- fresh$.__enclos_env__$private
                    results <- prep$.cleandata()
                    if (is.null(results)) return(FALSE)
                    res.cut <- prep$.cutoff(results)
                    if (is.null(res.cut)) return(FALSE)
                    private$.cutpointPlotResult <- res.cut
                }

                name3contexpl <- private$.cutMarker
                display_contexpl <- if (!is.null(self$options$contexpl) && nzchar(self$options$contexpl)) {
                    self$options$contexpl
                } else {
                    as.character(name3contexpl)
                }

                plot4 <-
                    plot(res.cut, name3contexpl, palette = "npg")

                p4 <- if (is.list(plot4) && !inherits(plot4, "plot_surv_cutpoint") && length(plot4) >= 1L) {
                    plot4[[1]]
                } else {
                    plot4
                }
                if (inherits(p4, "plot_surv_cutpoint")) {
                    attr(p4, "name") <- display_contexpl
                    if (!is.null(p4$maxstat)) {
                        p4$maxstat <- p4$maxstat +
                            ggplot2::labs(x = display_contexpl, colour = NULL) +
                            ggplot2::theme(legend.position = "bottom")
                        # The search distribution contains candidate thresholds, not
                        # patient measurements. Count each tested threshold once.
                        cuts <- p4$maxstat$data$cuts
                        # Reserve room for the outer half-bins in both panels so
                        # their vertical cut-off markers share an x coordinate.
                        span <- range(cuts)
                        pad <- if (diff(span) > 0) diff(span) / 30 else 0.5
                        limits <- span + c(-pad, pad)
                        p4$maxstat <- p4$maxstat + ggplot2::coord_cartesian(xlim = limits)
                        p4$distribution <- ggplot2::ggplot(
                            data.frame(cuts = cuts), ggplot2::aes(x = cuts)
                        ) +
                            ggplot2::geom_histogram(bins = 30, fill = "#0173B2", colour = "white") +
                            ggplot2::geom_vline(xintercept = attr(p4, "cutpoint"),
                                                linetype = "dashed") +
                            ggplot2::coord_cartesian(xlim = limits) +
                            ggplot2::labs(x = display_contexpl, y = .("Count"),
                                          title = .("Candidate cut-off values")) +
                            ggplot2::theme_classic()
                    }
                }

                .quietly(print(p4))
                TRUE
            }


            # Survival Curve with new cut-off ----
            ,
            .plot5 = function(image5, ggtheme, theme, ...) {



                if (!self$options$findcut) {
                    return()
                }

                plotData <- image5$state

                if (is.null(plotData)) {
                    return()
                }

                # if (plotData$not_continue_analysis) {
                #     return()
                # }

                private$.checkpoint()

                res.cat <- plotData$cutoffdata

                results <- plotData$results

                mytime <- results$name1time
                myoutcome <- results$analysis_outcome
                mycontexpl <- results$name3contexpl


                # Escape variable names for safe formula construction
                escaped_time <- private$.escapeVariableNames(mytime)
                escaped_outcome <- private$.escapeVariableNames(myoutcome)
                escaped_contexpl <- private$.escapeVariableNames(mycontexpl)

                formula <-
                    paste('survival::Surv(',
                          escaped_time,
                          ',',
                          escaped_outcome,
                          ') ~ ',
                          escaped_contexpl)

                myformula <- .asSurvivalFormula(formula)


                fit <- survival::survfit(
                    formula = myformula,
                    data = res.cat,
                    conf.type = "log-log"
                )
                fit$call$formula <- myformula

                # The "Plot Customization" panel advertises these controls for the
                # survival curves, but this plot -- the primary Kaplan-Meier output --
                # read only risk.table and conf.int. Plot End Time, Time Interval,
                # Y-axis Start/End, Censored observations and Median survival line
                # silently did nothing here, while .plot2/.plot3 already honoured
                # them. Applying them makes the panel mean what it says (and does
                # bound the x-axis at Plot End Time, as it already did elsewhere).
                plot5 <- .quietly(survminer::ggsurvplot(
                    fit,
                    data = res.cat,
                    xlab = private$.timeAxisLabel(),
                    legend.title = if (!is.null(self$options$contexpl) && nzchar(self$options$contexpl)) self$options$contexpl else as.character(mycontexpl),
                    break.time.by = private$.plotBy(),
                    xlim = c(0, private$.plotEndTime()),
                    ylim = private$.plotYLim(),
                    risk.table = self$options$risktable,
                    conf.int = self$options$ci95,
                    censor = self$options$censored,
                    surv.median.line = self$options$medianline
                ))
                .quietly(print(plot5))
                TRUE
            }


            # Cumulative Events with new cut-off ----
            # https://rpkgs.datanovia.com/survminer/survminer_cheatsheet.pdf
            ,
            .plot2 = function(image2, ggtheme, theme, ...) {

                if (!self$options$findcut) {
                    return()
                }

                if (!self$options$ce) {
                    return()
                }

                plotData <- image2$state


                if (is.null(plotData)) {
                    return()
                }

                # if (plotData$not_continue_analysis) {
                #     return()
                # }

                res.cat <- plotData$cutoffdata

                results <- plotData$results

                mytime <- results$name1time
                myoutcome <- results$analysis_outcome
                mycontexpl <- results$name3contexpl


                myformula <- .asSurvivalFormula(
                    paste0('survival::Surv(',
                          private$.escapeVariableNames(mytime),
                          ',',
                          private$.escapeVariableNames(myoutcome),
                          ') ~ ',
                          private$.escapeVariableNames(mycontexpl)))

                title2 <- if (!is.null(self$options$contexpl) && nzchar(self$options$contexpl)) {
                    self$options$contexpl
                } else {
                    as.character(mycontexpl)
                }

                fit <- survival::survfit(myformula, data = res.cat, conf.type = "log-log")
                fit$call$formula <- myformula

                plot2 <- .quietly(survminer::ggsurvplot(
                    fit,
                    data = res.cat,
                    xlab = private$.timeAxisLabel(),
                    ylab = .("Cumulative Events"),
                    legend = "top",
                    legend.title = title2,
                    break.time.by = private$.plotBy(),
                    xlim = c(0, private$.plotEndTime()),
                    ylim = private$.plotYLim(),
                    title = .pasteT(.("Cumulative Events {variable}"), variable = title2),
                    fun = "event",
                    risk.table = self$options$risktable,
                    conf.int = self$options$ci95,
                    censor = self$options$censored,
                    surv.median.line = self$options$medianline
                ))


                .quietly(print(plot2))
                TRUE
            }



            # Cumulative Hazard with new cut-off ----
            ,
            .plot3 = function(image3, ggtheme, theme, ...) {

                if (!self$options$findcut) {
                    return()
                }

                if (!self$options$ch) {
                    return()
                }

                plotData <- image3$state

                if (is.null(plotData)) {
                    return()
                }

                # if (plotData$not_continue_analysis) {
                #     return()
                # }

                res.cat <- plotData$cutoffdata

                results <- plotData$results

                mytime <- results$name1time
                myoutcome <- results$analysis_outcome
                mycontexpl <- results$name3contexpl


                myformula <- .asSurvivalFormula(
                    paste0('survival::Surv(',
                          private$.escapeVariableNames(mytime),
                          ',',
                          private$.escapeVariableNames(myoutcome),
                          ') ~ ',
                          private$.escapeVariableNames(mycontexpl)))

                title2 <- if (!is.null(self$options$contexpl) && nzchar(self$options$contexpl)) {
                    self$options$contexpl
                } else {
                    as.character(mycontexpl)
                }

                fit <- survival::survfit(myformula, data = res.cat, conf.type = "log-log")
                fit$call$formula <- myformula

                plot3 <- .quietly(survminer::ggsurvplot(
                    fit,
                    data = res.cat,
                    xlab = private$.timeAxisLabel(),
                    ylab = .("Cumulative Hazard"),
                    legend = "top",
                    legend.title = title2,
                    break.time.by = private$.plotBy(),
                    xlim = c(0, private$.plotEndTime()),
                    # For cumulative hazard, use NULL to allow auto-scaling beyond 1.0
                    ylim = NULL,
                    title = .pasteT(.("Cumulative Hazard {variable}"), variable = title2),
                    fun = "cumhaz",
                    risk.table = self$options$risktable,
                    conf.int = self$options$ci95,
                    censor = self$options$censored,
                    surv.median.line = self$options$medianline
                ))


                .quietly(print(plot3))
                TRUE
            }


            # KMunicate Style with new cut-off ----
            ,
            .plot6 = function(image6, ggtheme, theme, ...) {

                if (!self$options$findcut) {
                    return()
                }

                if (!self$options$kmunicate) {
                    return()
                }

                plotData <- image6$state

                if (is.null(plotData)) {
                    return()
                }

                # if (plotData$not_continue_analysis) {
                #     return()
                # }

                res.cat <- plotData$cutoffdata

                results <- plotData$results

                mytime <- results$name1time
                myoutcome <- results$analysis_outcome
                mycontexpl <- results$name3contexpl


                myformula <-
                    paste('survival::Surv(',
                          private$.escapeVariableNames(mytime),
                          ',',
                          private$.escapeVariableNames(myoutcome),
                          ') ~ ',
                          private$.escapeVariableNames(mycontexpl))

                myformula <- .asSurvivalFormula(myformula)

                # myformula <-
                #     paste0("survival::Surv(mytime, myoutcome) ~ ", contfactor)

                km_fit <- survival::survfit(myformula, data = res.cat, conf.type = "log-log")

                time_scale <-
                    seq(0, private$.plotEndTime(), by = private$.plotBy())


                plot6 <-
                    .quietly(
                        KMunicate::KMunicate(
                            fit = km_fit,
                            time_scale = time_scale,
                            .xlab = private$.timeAxisLabel()
                        ),
                        deprecation_pattern = "deprecat|defunct|superseded|geom_stepribbon|Removed [0-9]+ row"
                    )


                .quietly(
                    print(plot6),
                    deprecation_pattern = "deprecat|defunct|superseded|geom_stepribbon|Removed [0-9]+ row"
                )
                TRUE
            }

            # Multiple Cut-offs Analysis ----
            ,
            .multipleCutoffs = function(results) {
                # On failure this records WHY in private$.multicutFailReason and
                # returns NULL; .run() folds the reason into its single
                # "Multiple cut-offs unavailable" notice. (Formerly bare warning()
                # calls, which reached the Analysis Notes panel as a second,
                # differently worded copy of that notice.)
                fail <- function(reason) {
                    private$.multicutFailReason <- reason
                    NULL
                }
                tryCatch({
                    mytime <- results$name1time
                    myoutcome <- results$analysis_outcome
                    mycontexpl <- results$name3contexpl
                    mydata <- results$cleanData

                    # Convert to numeric
                    mydata[[mytime]] <- jmvcore::toNumeric(mydata[[mytime]])

                    # Extract continuous variable values
                    cont_var <- mydata[[mycontexpl]]
                    if (is.null(cont_var)) {
                        return(fail(sprintf(
                            .("the continuous variable '%s' was not found in the analysis data"),
                            self$options$contexpl)))
                    }

                    cont_var <- cont_var[!is.na(cont_var)]

                    # Check if we have enough data
                    if (length(cont_var) < 10) {
                        return(fail(sprintf(
                            .("only %d non-missing value(s) of '%s' are available; at least 10 are required"),
                            length(cont_var), self$options$contexpl)))
                    }






                    # Determine number of cutoffs
                    num_cuts <- private$.requestedCutoffs()

                    # Calculate cutoffs based on method
                    cutoff_values <- switch(self$options$cutoff_method,
                        "quantile" = private$.quantileCutoffs(cont_var, num_cuts),
                        "recursive" = private$.recursiveCutoffs(mydata, mytime, myoutcome, mycontexpl, num_cuts),
                        "tree" = private$.treeCutoffs(mydata, mytime, myoutcome, mycontexpl, num_cuts),
                        "minpval" = private$.minPvalueCutoffs(mydata, mytime, myoutcome, mycontexpl, num_cuts)
                    )

                    # Preserve the actual method when a tree used its existing
                    # quantile fallback or needed quantile supplementation.
                    actual_method <- attr(cutoff_values, "method", exact = TRUE)
                    if (is.null(actual_method)) actual_method <- self$options$cutoff_method

                    # Check if cutoffs were successfully calculated
                    if (is.null(cutoff_values) || length(cutoff_values) == 0) {
                        return(fail(sprintf(
                            .("the '%s' method returned no cut-off value"),
                            self$options$cutoff_method)))
                    }

                    # Sanitise, then ENFORCE the minimum group size.
                    #
                    # "Minimum Group Size (%)" was only ever honoured by the single
                    # cut-off path (survminer::surv_cutpoint's minprop). None of the
                    # four multiple-cut-off methods applied it to the resulting
                    # groups: on a 240-patient test set with the minimum set to 10%
                    # (24 patients), minimum-p-value produced groups of 182/3/55,
                    # recursive 109/14/117 and tree 19/90/131. A 3-patient "risk
                    # group" carries a median survival and a hazard ratio into a
                    # clinical report with no indication that it is unusable.
                    #
                    # Fixing it here rather than in each method: all four route
                    # through this call site, and the constraint is a property of the
                    # partition, not of how the candidate cut-points were found.
                    # Dropping non-finite/duplicate values here also disarms
                    # .treeCutoffs' `unique(cutoffs)[1:num_cuts]`, which pads with NA
                    # when de-duplication leaves fewer than num_cuts values.
                    cutoff_values <- sort(unique(cutoff_values[is.finite(cutoff_values)]))
                    if (length(cutoff_values) == 0) {
                        return(fail(sprintf(
                            .("the '%s' method returned no finite cut-off value"),
                            self$options$cutoff_method)))
                    }

                    min_group_pct <- private$.minGroupPct(warn = TRUE)
                    min_n <- ceiling(length(cont_var) * min_group_pct / 100)
                    n_requested <- as.integer(num_cuts)
                    # Cut-points that coincide (tied values, e.g. many zeros) are lost
                    # before the size rule runs; report them as ties, not as small groups.
                    n_distinct_cuts <- length(cutoff_values)
                    if (n_distinct_cuts < n_requested)
                        private$.addHtmlMessage(
                            "warning",
                            .("Coincident cut-offs merged"),
                            sprintf(
                                .("%d of the %d requested cut-off(s) coincided with another cut-off because of tied marker values and were merged; %d distinct cut-off(s) remain."),
                                n_requested - n_distinct_cuts, n_requested, n_distinct_cuts))
                    # Quantile cut-offs: recompute with fewer quantiles rather than
                    # deleting cut-points. Deleting merges neighbours unevenly - 4 cuts
                    # at a 25% minimum ended as one 80/20 split, though tertiles
                    # (~33% each) satisfy it.
                    if (startsWith(actual_method, "quantile")) {
                        group_sizes <- function(cuts) as.integer(table(cut(
                            mydata[[mycontexpl]], breaks = c(-Inf, cuts, Inf))))
                        while (length(cutoff_values) > 1 &&
                               min(group_sizes(cutoff_values)) < min_n) {
                            cutoff_values <- sort(unique(private$.quantileCutoffs(
                                cont_var, length(cutoff_values) - 1)))
                        }
                    }
                    repeat {
                        sizes <- as.integer(table(cut(
                            mydata[[mycontexpl]],
                            breaks = c(-Inf, cutoff_values, Inf)
                        )))
                        if (length(cutoff_values) <= 1 || all(sizes >= min_n))
                            break
                        # Merge the smallest undersized group with its smaller adjacent
                        # neighbour so genuine primary splits on the opposite side are kept.
                        smallest <- which.min(sizes)
                        drop_at <- if (smallest == 1L) {
                            1L
                        } else if (smallest == length(sizes)) {
                            smallest - 1L
                        } else if (sizes[smallest - 1L] <= sizes[smallest + 1L]) {
                            smallest - 1L
                        } else {
                            smallest
                        }
                        cutoff_values <- cutoff_values[-drop_at]
                    }

                    # The loop stops at one cut-off even if that cut-off still
                    # leaves an undersized group, so the reduction notice alone could
                    # imply a constraint that was not actually met.
                    final_sizes <- as.integer(table(cut(
                        mydata[[mycontexpl]], breaks = c(-Inf, cutoff_values, Inf))))
                    if (min(final_sizes) < min_n)
                        private$.addHtmlMessage(
                            "warning",
                            .("Minimum group size not met"),
                            sprintf(
                                .("The smallest reported group still has %d patient(s) (%.1f%%), below the %g%% minimum. No further cut-off can be removed without collapsing the grouping entirely. Interpret group-level estimates with caution."),
                                min(final_sizes), 100 * min(final_sizes) / length(cont_var),
                                min_group_pct))

                    if (length(cutoff_values) < n_distinct_cuts)
                        private$.addHtmlMessage(
                            "warning",
                            .("Cut-offs reduced to respect minimum group size"),
                            sprintf(
                                .("%d of the %d requested cut-off(s) produced a group smaller than the %g%% minimum (%d patients) and were removed. %d cut-off(s) defining %d group(s) are reported. Lower the minimum group size, request fewer cut-offs, or use the continuous Cox model."),
                                n_distinct_cuts - length(cutoff_values), n_distinct_cuts,
                                min_group_pct, min_n,
                                length(cutoff_values), length(cutoff_values) + 1))

                    # Create risk groups
                    risk_groups <- private$.createRiskGroups(mydata[[mycontexpl]], cutoff_values)


                    # Calculate survival statistics for each group
                    group_stats <- private$.calculateGroupStats(mydata, mytime, myoutcome, risk_groups)

                    return(list(
                        cutoff_values = cutoff_values,
                        risk_groups = risk_groups,
                        group_stats = group_stats,
                        method = actual_method,
                        num_cuts = length(cutoff_values),
                        original_data = mydata,
                        mytime = mytime,
                        myoutcome = myoutcome,
                        mycontexpl = mycontexpl,
                        landmark_offset = results$landmark_offset
                    ))
                }, error = function(e) {
                    if (identical(e$code, "restart")) stop(e)   # a jamovi restart is not a failure
                    fail(sprintf(.("the analysis stopped with an error: %s"), conditionMessage(e)))
                })
            }

            # Quantile-based cutoffs ----
            ,
            .quantileCutoffs = function(cont_var, num_cuts) {
                # Equally spaced interior quantiles for ANY number of cuts.
                #
                # This previously had branches only for num_cuts 2, 3 and 4, so
                # `quantiles` was never assigned for num_cuts == 1 and the call
                # below threw "object 'quantiles' not found". That throw escaped
                # the inner tryCatch in .recursiveCutoffs and took out the whole
                # multiple-cut-off feature -- no tables, no plot, no output
                # column -- leaving only a warning() the user never sees.
                num_cuts <- as.integer(num_cuts)
                if (is.na(num_cuts) || num_cuts < 1) return(numeric(0))

                quantiles <- seq_len(num_cuts) / (num_cuts + 1)
                cutoffs <- stats::quantile(cont_var, probs = quantiles, na.rm = TRUE)
                return(unname(as.numeric(cutoffs)))
            }

            # Recursive optimal cutoffs ----
            # True recursive binary subgroup partitioning: starts from the full cohort,
            # evaluates surv_cutpoint() within each active subgroup that can be split
            # into two children of size >= min_n, selects the split with the largest
            # standardized log-rank statistic, and replaces that subgroup with its two
            # children (<= cut, > cut).
            ,
            .recursiveCutoffs = function(mydata, mytime, myoutcome, mycontexpl, num_cuts) {
                if (!requireNamespace("survminer", quietly = TRUE)) {
                    return(private$.quantileCutoffs(mydata[[mycontexpl]], num_cuts))
                }

                x <- mydata[[mycontexpl]]
                ev <- mydata[[myoutcome]]
                min_n <- max(5L, as.integer(ceiling(nrow(mydata) * private$.minGroupPct() / 100)))
                intervals <- list(seq_len(nrow(mydata)))
                cutoffs <- numeric(0)
                fallback_method <- NULL

                for (step in seq_len(num_cuts)) {
                    private$.performCheckpoint(step, frequency = 1)
                    best_stat <- -Inf
                    best_cut <- NA_real_
                    best_k <- NA_integer_

                    for (k in seq_along(intervals)) {
                        idx <- intervals[[k]]
                        if (length(idx) < 2L * min_n) next
                        xk <- x[idx]
                        if (length(unique(xk[!is.na(xk)])) < 2L) next
                        if (sum(ev[idx] == 1, na.rm = TRUE) < 2L) next

                        sub_df <- mydata[idx, , drop = FALSE]
                        sub_df[[private$.cutMarker]] <- xk
                        sub_minprop <- min(0.499, max(0.01, min_n / nrow(sub_df)))

                        res <- tryCatch({
                            rc <- .quietly(survminer::surv_cutpoint(
                                sub_df,
                                time = mytime,
                                event = myoutcome,
                                variables = private$.cutMarker,
                                minprop = sub_minprop
                            ))
                            sm <- summary(rc)
                            cand <- as.numeric(sm$cutpoint[1L])
                            stat <- as.numeric(sm$statistic[1L])
                            list(cut = cand, stat = stat)
                        }, error = function(e) NULL)

                        if (is.null(res) || !is.finite(res$cut) || !is.finite(res$stat)) next
                        n_left <- sum(xk <= res$cut, na.rm = TRUE)
                        n_right <- sum(xk > res$cut, na.rm = TRUE)
                        if (n_left < min_n || n_right < min_n) next

                        if (res$stat > best_stat) {
                            best_stat <- res$stat
                            best_cut <- res$cut
                            best_k <- k
                        }
                    }

                    if (is.na(best_k)) {
                        if (length(cutoffs) == 0L) {
                            cutoffs <- private$.quantileCutoffs(x, num_cuts)
                            fallback_method <- "quantile (recursive fallback)"  # i18n-exempt: method key compared in code
                            private$.addHtmlMessage(
                                "warning",
                                .("Recursive cut-off search incomplete"),
                                .("A recursive optimal split could not be estimated. Quantile-based cut-points were used instead.")
                            )
                        }
                        break
                    }

                    cutoffs <- c(cutoffs, best_cut)
                    parent_idx <- intervals[[best_k]]
                    left_idx <- parent_idx[x[parent_idx] <= best_cut]
                    right_idx <- parent_idx[x[parent_idx] > best_cut]
                    intervals[[best_k]] <- left_idx
                    intervals[[length(intervals) + 1L]] <- right_idx
                }

                cutoffs <- sort(unique(cutoffs))
                attr(cutoffs, "method") <- fallback_method
                return(cutoffs)
            }

            # Tree-based partitioning ----
            ,
            .treeCutoffs = function(mydata, mytime, myoutcome, mycontexpl, num_cuts) {
                quantile_fallback <- function(reason) {
                    private$.addHtmlMessage(
                        "warning",
                        .("Tree-based cut-points unavailable"),
                        .fmt(.("The survival tree could not provide cut-points ({reason}). Quantile cut-points are shown instead."), reason = reason))
                    points <- private$.quantileCutoffs(mydata[[mycontexpl]], num_cuts)
                    attr(points, "method") <- "quantile (tree fallback)"
                    points
                }
                if (!requireNamespace("rpart", quietly = TRUE)) {
                    return(quantile_fallback(.("the rpart package is unavailable")))
                }

                # rpart::rpart() performs 10-fold cross-validation by default,
                # which draws from the RNG; isolate the seed with withr::local_seed
                # so the caller's .Random.seed is preserved.
                seed_val <- self$options$seed
                if (is.null(seed_val)) seed_val <- 12345
                withr::local_seed(seed_val)

                tryCatch({
                    # Prepare survival formula with escaped variable names
                    escaped_time <- private$.escapeVariableNames(mytime)
                    escaped_outcome <- private$.escapeVariableNames(myoutcome)
                    escaped_contexpl <- private$.escapeVariableNames(mycontexpl)

                    formula_str <- paste0("survival::Surv(", escaped_time, ", ", escaped_outcome, ") ~ ", escaped_contexpl)
                    formula <- .asSurvivalFormula(formula_str)

                    # rpart(..., method = "exp") requires strictly positive survival times.
                    # If any row has time == 0 and positive times exist, shift only the tree-fit
                    # copy by a tiny offset so ordering is preserved without altering model data.
                    tree_data <- mydata
                    t_vals <- jmvcore::toNumeric(tree_data[[mytime]])
                    if (any(!is.na(t_vals) & t_vals == 0)) {
                        pos_t <- t_vals[is.finite(t_vals) & t_vals > 0]
                        if (length(pos_t) == 0L) {
                            return(quantile_fallback(.("all observed times are zero")))
                        }
                        tree_data[[mytime]][!is.na(t_vals) & t_vals == 0] <- min(pos_t) * 1e-6
                        private$.addHtmlMessage(
                            "info",
                            .("Zero-time adjustment for survival tree"),
                            .("Observations with follow-up time 0 were shifted by a negligible positive offset only inside the survival-tree split search; all reported Kaplan-Meier, Cox, and RMST calculations use the original unmodified times.")
                        )
                    }

                    # Fit survival tree with minbucket enforcing the user's minimum group size
                    min_bucket <- max(5L, as.integer(ceiling(nrow(tree_data) * private$.minGroupPct() / 100)))
                    tree_fit <- rpart::rpart(
                        formula,
                        data = tree_data,
                        method = "exp",
                        control = rpart::rpart.control(
                            maxdepth = num_cuts + 1,
                            minbucket = min_bucket,
                            minsplit = max(10L, 2L * min_bucket),
                            cp = 0.01
                        )
                    )

                    # Extract split points
                    splits <- tree_fit$splits
                    if (is.null(splits) || nrow(splits) == 0) {
                        return(quantile_fallback(.("no split met the tree criteria")))
                    }

                    # rpart stores the splitting variable in rownames(splits),
                    # not in a column. The old test `splits[,1] == mycontexpl`
                    # compared the numeric `count` column against the variable
                    # NAME (e.g. "228" == "Age"), so it was FALSE on every row and
                    # `cutoffs` was always numeric(0). The rpart fit above was
                    # computed and thrown away, and the block below quietly
                    # substituted quantile cut-points -- making "tree" a silent
                    # alias for "quantile".
                    #
                    # Keep primary continuous splits only (ncat != 0 marks
                    # categorical splits, whose `index` is a category code rather
                    # than a cut-point).
                    split_rows <- rownames(splits)
                    is_var <- if (is.null(split_rows)) rep(FALSE, nrow(splits))
                              else split_rows == mycontexpl
                    # In rpart, a continuous split has abs(ncat) == 1 (the sign is
                    # the direction); anything larger is a categorical split whose
                    # `index` is a category code, not a cut-point.
                    if ("ncat" %in% colnames(splits))
                        is_var <- is_var & abs(splits[, "ncat"]) == 1
                    is_var[is.na(is_var)] <- FALSE

                    cutoffs <- if (any(is_var))
                        sort(unique(as.numeric(splits[is_var, "index"]))) else numeric(0)

                    if (length(cutoffs) == 0) {
                        return(quantile_fallback(.("no usable continuous split was found")))
                    }

                    if (length(cutoffs) > num_cuts) {
                        # Keep the tree's STRONGEST splits, not the numerically
                        # smallest ones. rpart reports an `improve` column that was
                        # never read; sorting by cut-point value and taking the first
                        # num_cuts discarded the root split. On a test cohort with
                        # hazard steps at 5, 10 and 31 the root split (index 30.94,
                        # improve 385.11) was dropped in favour of 5.03 and 9.96
                        # (improve 139.12 and 22.64). Because maxdepth is num_cuts + 1
                        # the tree normally returns more splits than requested, so
                        # this truncation was the common path and biased every
                        # tree-derived grouping toward low marker values.
                        var_splits <- splits[is_var, , drop = FALSE]
                        if ("improve" %in% colnames(var_splits)) {
                            keep <- order(var_splits[, "improve"], decreasing = TRUE)[seq_len(num_cuts)]
                            cutoffs <- sort(unique(as.numeric(var_splits[keep, "index"])))
                        } else {
                            cutoffs <- cutoffs[1:num_cuts]
                        }
                    } else if (length(cutoffs) < num_cuts) {
                        # Supplement with distinct admissible quantile cutoffs
                        x_vals <- mydata[[mycontexpl]]
                        cand_q <- private$.quantileCutoffs(x_vals, num_cuts)
                        added <- numeric(0)
                        for (q_val in cand_q) {
                            if (length(cutoffs) + length(added) >= num_cuts) break
                            trial <- sort(unique(c(cutoffs, added, q_val)))
                            if (length(trial) <= length(cutoffs) + length(added)) next
                            sz <- as.integer(table(cut(x_vals, breaks = c(-Inf, trial, Inf))))
                            if (all(sz >= min_bucket)) added <- c(added, q_val)
                        }
                        if (length(added) > 0L) {
                            cutoffs <- sort(unique(c(cutoffs, added)))
                            attr(cutoffs, "method") <- "tree + quantile"
                            private$.addHtmlMessage(
                                "warning",
                                .("Tree cut-points supplemented"),
                                .("The survival tree provided fewer cut-points than requested. Quantile cut-points supplement the tree splits; the displayed method is tree + quantile."))
                        }
                    }

                    return(cutoffs)
                }, error = function(e) {
                    if (identical(e$code, "restart")) stop(e)   # a jamovi restart is not a failure
                    return(quantile_fallback(conditionMessage(e)))
                })
            }

            # Minimum p-value cutoffs ----
            ,
            .minPvalueCutoffs = function(mydata, mytime, myoutcome, mycontexpl, num_cuts) {
                cont_var <- mydata[[mycontexpl]]
                # Make search reproducible with a user-configurable seed
                # (defaults to 12345). withr::local_seed sets the RNG here and
                # restores the previous state when this method returns, without
                # manually touching the global environment.
                seed_val <- self$options$seed
                if (is.null(seed_val)) seed_val <- 12345
                withr::local_seed(seed_val)
                sorted_vals <- sort(unique(cont_var))
                quantile_fallback <- function() {
                    points <- private$.quantileCutoffs(cont_var, num_cuts)
                    attr(points, "method") <- "quantile (minimum p-value fallback)"  # i18n-exempt: method key compared in code
                    points
                }

                # Trim candidate cut-points by OBSERVATION rank, not by position in
                # the unique-value vector.
                #
                # min_n counts patients but was used to index sorted_vals, which
                # counts distinct values. For an ordinal marker with, say, 8 distinct
                # values in 200 patients, 8 <= 2*20+1 held and the method returned
                # quantile cut-points -- while multipleCutTable, the plot and the
                # method note all still said "Minimum P-value". Quantiles of the
                # observations give the same guarantee without conflating the two
                # counts.
                min_prop <- private$.minGroupPct() / 100
                lo <- stats::quantile(cont_var, min_prop, na.rm = TRUE, names = FALSE)
                hi <- stats::quantile(cont_var, 1 - min_prop, na.rm = TRUE, names = FALSE)
                valid_cuts <- sorted_vals[sorted_vals >= lo & sorted_vals <= hi]

                if (length(valid_cuts) < num_cuts) {
                    private$.addHtmlMessage(
                        "warning",
                        .("Minimum p-value search not possible"),
                        sprintf(
                            .("'%s' has too few distinct values between the %g%% and %g%% quantiles to place %d cut-off(s). Quantile-based cut-points are shown instead of minimum-p-value cut-points."),
                            self$options$contexpl, self$options$min_group_size,
                            100 - self$options$min_group_size, num_cuts))
                    return(quantile_fallback())
                }

                # Enumerate every combination when the candidate space is small.
                # For larger spaces, evaluate 1000 UNIQUE combinations selected with
                # the user-controlled seed. The previous loop sampled independently,
                # repeated combinations, and could miss the optimum even when fewer
                # than 1000 combinations existed.
                min_n <- ceiling(length(cont_var) * min_prop)
                total_combinations <- choose(length(valid_cuts), num_cuts)
                exhaustive <- is.finite(total_combinations) && total_combinations <= 1000
                if (exhaustive) {
                    candidate_sets <- utils::combn(
                        valid_cuts,
                        num_cuts,
                        simplify = FALSE
                    )
                } else {
                    # Sample directly from rank-admissible combinations (stars-and-bars)
                    # so moderate/high min_group_size does not waste 85-100% of draws.
                    target <- 1000L
                    candidate_sets <- vector("list", target)
                    seen <- new.env(hash = TRUE, parent = emptyenv())
                    n_found <- 0L
                    attempts <- 0L
                    max_attempts <- 25000L
                    x_sorted <- sort(cont_var)
                    n_obs <- length(x_sorted)
                    slack <- n_obs - (num_cuts + 1L) * min_n

                    if (slack >= 0L) {
                        pool_size <- slack + num_cuts
                        while (n_found < target && attempts < max_attempts) {
                            attempts <- attempts + 1L
                            r <- sort(sample.int(pool_size, num_cuts))
                            pos <- r + seq_len(num_cuts) * (min_n - 1L)
                            cand <- x_sorted[pos]
                            if (length(unique(cand)) < num_cuts) next
                            key <- paste(cand, collapse = ",")
                            if (!exists(key, envir = seen, inherits = FALSE)) {
                                n_found <- n_found + 1L
                                candidate_sets[[n_found]] <- cand
                                assign(key, TRUE, envir = seen)
                            }
                            private$.performCheckpoint(attempts, frequency = 250)
                        }
                    }
                    # Fallback to unique-value draws if ties exhausted the rank pool
                    if (n_found == 0L) {
                        while (n_found < target && attempts < max_attempts * 2L) {
                            attempts <- attempts + 1L
                            idx <- sort(sample.int(length(valid_cuts), num_cuts))
                            key <- paste(idx, collapse = ",")
                            if (!exists(key, envir = seen, inherits = FALSE)) {
                                n_found <- n_found + 1L
                                candidate_sets[[n_found]] <- valid_cuts[idx]
                                assign(key, TRUE, envir = seen)
                            }
                            private$.performCheckpoint(attempts, frequency = 250)
                        }
                    }
                    candidate_sets <- candidate_sets[seq_len(n_found)]
                }

                best_log_pval <- Inf
                best_cuts <- NULL
                n_compared <- 0L

                # Hoist the iteration-invariant formula and base data frame out of the loop;
                # only the grouping vector changes each iteration.
                escaped_time <- private$.escapeVariableNames(mytime)
                escaped_outcome <- private$.escapeVariableNames(myoutcome)
                formula_str <- paste0("survival::Surv(", escaped_time, ", ", escaped_outcome, ") ~ test_groups")
                formula <- .asSurvivalFormula(formula_str)
                test_data <- mydata

                tryCatch({
                    for (i in seq_along(candidate_sets)) {
                        private$.performCheckpoint(i, frequency = 25)
                        test_cuts <- sort(candidate_sets[[i]])
                        test_groups <- private$.createRiskGroups(cont_var, test_cuts)

                        # Enforce the requested group-size constraint during the
                        # optimization. Removing a selected cut-point afterwards can
                        # produce a grouping that was never optimized.
                        group_sizes <- as.integer(table(test_groups))
                        if (length(group_sizes) != num_cuts + 1L ||
                            any(group_sizes < min_n)) {
                            next
                        }
                        n_compared <- n_compared + 1L

                        # Compare log p-values so strong markers (chisq > 1420) never
                        # underflow to 0.0 and lock in an arbitrary early candidate.
                        test_data$test_groups <- test_groups

                        log_pval <- tryCatch({
                            logrank_test <- survival::survdiff(formula, data = test_data)
                            df_lr <- sum(logrank_test$exp > 0) - 1L
                            if (df_lr < 1L) NA_real_
                            else stats::pchisq(
                                logrank_test$chisq,
                                df = df_lr,
                                lower.tail = FALSE,
                                log.p = TRUE
                            )
                        }, error = function(e) NA_real_)

                        if (is.finite(log_pval) && log_pval < best_log_pval) {
                            best_log_pval <- log_pval
                            best_cuts <- test_cuts
                        }
                    }

                    if (!exhaustive) {
                        private$.addHtmlMessage(
                            "info",
                            .("Approximate minimum p-value search"),
                            sprintf(
                                .("The candidate space contains %s cut-off combinations. A reproducible random sample of %d unique combinations was drawn using seed %d, and the %d that met the minimum group size were compared. The reported solution is approximate and must be validated independently."),
                                base::format(total_combinations, scientific = total_combinations >= 1e6,
                                             digits = 4, trim = TRUE),
                                length(candidate_sets),
                                seed_val,
                                n_compared
                            )
                        )
                    }

                    if (is.null(best_cuts)) {
                        private$.addHtmlMessage(
                            "warning",
                            .("Minimum p-value search found no admissible split"),
                            .("No evaluated combination both satisfied the minimum group-size requirement and produced a finite log-rank statistic. Quantile-based cut-points are shown instead."))
                        return(quantile_fallback())
                    }

                    return(best_cuts)
                }, error = function(e) {
                    if (identical(e$code, "restart")) stop(e)   # a jamovi restart is not a failure
                    private$.addHtmlMessage(
                        "warning",
                        .("Minimum p-value search failed"),
                        sprintf(.("The minimum-p-value search could not be completed (%s). Quantile-based cut-points are shown instead."), conditionMessage(e)))
                    return(quantile_fallback())
                })
            }

            # Create risk groups from cutoffs ----
            ,
            .createRiskGroups = function(cont_var, cutoffs) {
                # Labels describe the MARKER VALUE, not risk.
                #
                # These groups are formed purely by ordering the biomarker, with
                # no reference to the hazard direction. Calling the lowest-value
                # group "Low Risk" is therefore an assumption that high marker
                # values are harmful -- and it is exactly backwards for a
                # protective marker. On a test dataset where high values were
                # strongly protective, the group carrying 76/80 events was
                # labelled "Low Risk" and the group with 19/80 events "High
                # Risk". Neutral value-based labels cannot be wrong in that way;
                # the hazard ratios in the tables tell the reader the direction.
                if (length(cutoffs) == 1) {
                    # Reachable since the minimum-group-size enforcement in
                    # .multipleCutoffs can reduce a request to a single cut-off.
                    # Without this branch it fell through to the generic cut()
                    # fallback and relabelled the groups "Group 1"/"Group 2".
                    groups <- ifelse(cont_var <= cutoffs[1], "Low marker", "High marker")
                } else if (length(cutoffs) == 2) {
                    groups <- ifelse(cont_var <= cutoffs[1], "Low marker",
                                   ifelse(cont_var <= cutoffs[2], "Middle marker", "High marker"))
                } else if (length(cutoffs) == 3) {
                    groups <- ifelse(cont_var <= cutoffs[1], "Lowest marker",
                                   ifelse(cont_var <= cutoffs[2], "Low-middle marker",
                                         ifelse(cont_var <= cutoffs[3], "High-middle marker", "Highest marker")))
                } else if (length(cutoffs) == 4) {
                    groups <- ifelse(cont_var <= cutoffs[1], "Lowest marker",
                                   ifelse(cont_var <= cutoffs[2], "Low marker",
                                         ifelse(cont_var <= cutoffs[3], "Middle marker",
                                               ifelse(cont_var <= cutoffs[4], "High marker", "Highest marker"))))
                } else {
                    # Fallback for other numbers of cutoffs
                    groups <- cut(cont_var, breaks = c(-Inf, cutoffs, Inf),
                                labels = paste("Group", 1:(length(cutoffs) + 1)))
                }

                # Keep only the levels that actually exist in the data
                existing_levels <- intersect(private$.markerGroups(length(cutoffs)), unique(groups))
                return(factor(groups, levels = existing_levels))
            }

            # Calculate survival statistics by group ----
            ,
            .calculateGroupStats = function(mydata, mytime, myoutcome, risk_groups) {
                stats_list <- list()

                for (group in levels(risk_groups)) {
                    group_data <- mydata[risk_groups == group, ]

                    if (nrow(group_data) > 0) {
                        # Calculate median survival
                        escaped_time <- private$.escapeVariableNames(mytime)
                        escaped_outcome <- private$.escapeVariableNames(myoutcome)
                        formula_str <- paste0("survival::Surv(", escaped_time, ", ", escaped_outcome, ") ~ 1")
                        formula <- .asSurvivalFormula(formula_str)

                        km_fit <- survival::survfit(formula, data = group_data, conf.type = "log-log")

                        # Extract median survival statistics safely
                        surv_summary <- summary(km_fit)
                        median_val <- if (!is.null(surv_summary$table)) {
                            surv_summary$table["median"]
                        } else {
                            NA
                        }

                        lower_val <- if (!is.null(surv_summary$table)) {
                            surv_summary$table["0.95LCL"]
                        } else {
                            NA
                        }

                        upper_val <- if (!is.null(surv_summary$table)) {
                            surv_summary$table["0.95UCL"]
                        } else {
                            NA
                        }

                            stats_list[[group]] <- list(
                                group = group,
                                n = nrow(group_data),
                                events = sum(group_data[[myoutcome]] == 1, na.rm = TRUE),
                            median_surv = as.numeric(median_val),
                            median_lower = as.numeric(lower_val),
                            median_upper = as.numeric(upper_val),
                            surv_fit = km_fit  # Store the survival fit object for time-specific survival calculations
                        )
                    }
                }

                return(stats_list)
            }

            # Populate multiple cutoffs tables ----
            ,
            .multipleCutoffTables = function(multicut_results) {
                # Check if results are valid
                if (is.null(multicut_results) ||
                    is.null(multicut_results$cutoff_values) ||
                    is.null(multicut_results$group_stats)) {
                    return()
                }

                # rows-in-run: multipleCutTable, multipleMedianTable and multipleSurvTable: ties and the minimum
                #   group size can leave fewer cut-offs than requested, and their groups have other names
                time_points <- private$.survivalTimes()
                rows <- private$.multipleCutoffRows(length(multicut_results$cutoff_values),
                                                    names(multicut_results$group_stats), time_points)
                for (table_name in names(rows))
                    .layoutLabelledRows(self$results[[table_name]], rows[[table_name]])

                # Populate cut-off points table (without statistical columns)
                cutoff_table <- self$results$multipleCutTable

                # Name the group this cut-off opens using the same vocabulary as
                # every other table ("Low marker", "Middle marker", ...). It used to
                # read "Group 2"/"Group 3", which matched nothing else on screen.
                group_labels <- levels(multicut_results$risk_groups)
                for (i in seq_along(multicut_results$cutoff_values)) {
                    .fillRow(cutoff_table, as.character(i), list(
                        cutpoint_number = i,
                        cutpoint_value = signif(multicut_results$cutoff_values[i], 6),
                        group_created = if (length(group_labels) >= i + 1)
                            group_labels[i + 1] else paste("Group", i + 1)
                    ))
                }
                # Quantile cut-offs are set without looking at survival: there was no
                # search, so there is no multiplicity to warn about.
                cutoff_table$setNote("multiplicity",
                    if (!startsWith(multicut_results$method, "quantile"))
                        .("Warning: Multiple cut-off searches inflate type I error; treat p-values as exploratory and validate externally."))

                # Calculate and display overall log-rank test as separate text
                if (!is.null(multicut_results$risk_groups) && length(unique(multicut_results$risk_groups)) > 1) {
                    # Get the original data
                    mydata <- multicut_results$original_data
                    mydata$risk_groups <- multicut_results$risk_groups
                    mytime <- multicut_results$mytime
                    myoutcome <- multicut_results$myoutcome
                    mycontexpl <- multicut_results$mycontexpl

                    # Perform log-rank test comparing all groups
                    escaped_time <- private$.escapeVariableNames(mytime)
                    escaped_outcome <- private$.escapeVariableNames(myoutcome)
                    formula_str <- paste0("survival::Surv(", escaped_time, ", ", escaped_outcome, ") ~ risk_groups")
                    tryCatch({
                        logrank_test <- survival::survdiff(.asSurvivalFormula(formula_str), data = mydata)
                        overall_chisq <- logrank_test$chisq
                        overall_pval <- logrank_test$pvalue
                        if (is.null(overall_pval))   # survival releases without $pvalue
                            overall_pval <- stats::pchisq(logrank_test$chisq,
                                df = sum(logrank_test$exp > 0) - 1, lower.tail = FALSE)

                        # Set the log-rank test results as text
                        outcome_guided <- !startsWith(multicut_results$method, "quantile")
                        logrank_text <- paste0(
                            if (outcome_guided) .("Overall Log-rank Test (unadjusted)") else .("Overall Log-rank Test"),
                            ": \u03c7\u00b2 = ", round(overall_chisq, 3),
                            " (df = ", sum(logrank_test$exp > 0) - 1, "), ",
                            .pValueText(overall_pval))

                        interpretation <- if (outcome_guided)
                            .("This unadjusted p is not a valid test: the cut-offs were chosen from the same survival outcomes, so it falls below 0.05 in about 30% to 65% of simulated data sets with no association (150 patients, two cut-offs). No selection-adjusted p-value is available for several cut-offs chosen together. Validate data-derived cut-points independently before clinical use.")
                        else
                            .("The cut-offs are quantiles of the marker, set without reference to the survival outcomes, so this log-rank test needs no adjustment for cut-off selection.")

                        full_text <- paste(logrank_text, interpretation, sep = "\n\n")

                        # Store in a text result (we'll need to check what text output is available)
                        # For now, let's use a preformatted result
                        if (!is.null(self$results$multipleCutTable)) {
                            # We can add a note to the table or create a separate text output
                            # Let's add it as a note for now
                            self$results$multipleCutTable$setNote("logrank", full_text)
                        }

                    }, error = function(e) {
                        # Say so where the result would have been, rather than omit it.
                        self$results$multipleCutTable$setNote("logrank", sprintf(
                            .("The overall log-rank test across the cut-off groups could not be computed: %s"),
                            htmltools::htmlEscape(conditionMessage(e))))
                    })
                }

                # Populate median survival table
                median_table <- self$results$multipleMedianTable
                private$.landmarkNote(median_table, list(landmark_offset = multicut_results$landmark_offset))
                median_table$setNote("cimethod", private$.medianCiNote())

                for (group_name in names(multicut_results$group_stats)) {
                    stats <- multicut_results$group_stats[[group_name]]
                    if (!is.null(stats)) {
                        row <- list(
                            risk_group = stats$group,
                            n_patients = stats$n,
                            events = stats$events,
                            median_survival = stats$median_surv,
                            median_lower = stats$median_lower,
                            median_upper = stats$median_upper
                        )
                        .fillRow(median_table, group_name, row)
                        .footnoteMissingCells(median_table, group_name, row,
                            .("Not reached: the Kaplan-Meier curve (or its confidence limit) did not cross 50% in this group during observed follow-up."))
                    }
                }

                # Populate survival estimates table
                survtable <- self$results$multipleSurvTable
                private$.landmarkNote(survtable, list(landmark_offset = multicut_results$landmark_offset))

                private$.factoryPointsNote(survtable, self$options$cutp)

                any_boundary <- FALSE
                for (group_name in names(multicut_results$group_stats)) {
                    stats <- multicut_results$group_stats[[group_name]]
                    if (!is.null(stats) && !is.null(stats$surv_fit)) {
                        max_group_time <- if (length(stats$surv_fit$time) > 0L) max(stats$surv_fit$time, na.rm = TRUE) else NA_real_
                        for (time_point in time_points) {
                            row_key <- paste(group_name, time_point, sep = "_")
                            blank <- list(risk_group = stats$group, time_point = time_point, n_risk = NA_real_,
                                          survival_prob = NA_real_, surv_lower = NA_real_, surv_upper = NA_real_)
                            row_res <- tryCatch({
                                # Match single-cutoff survTable: extend = TRUE retains exact 0% survival
                                # after a group has exhausted to 0, while masking censored extrapolation.
                                surv_summary <- summary(stats$surv_fit, times = time_point, extend = TRUE)
                                surv_val <- if (length(surv_summary$surv) > 0L) surv_summary$surv[1L] else NA_real_
                                beyond_group <- !is.na(max_group_time) && time_point > max_group_time && !(surv_val %in% 0)

                                if (!beyond_group && is.finite(surv_val)) {
                                    # Zero-width limits at S = 0 or 1 are blanked, as in the survival table.
                                    boundary <- surv_val <= 0 || surv_val >= 1
                                    if (boundary) any_boundary <- TRUE
                                    # Don't multiply by 100 - the YAML format: pc does this automatically
                                    list(
                                        row = list(
                                            risk_group = stats$group,
                                            time_point = time_point,
                                            n_risk = surv_summary$n.risk[1],
                                            survival_prob = round(surv_val, 3),  # Keep as proportion
                                            surv_lower = if (boundary) NA_real_ else round(surv_summary$lower[1], 3),
                                            surv_upper = if (boundary) NA_real_ else round(surv_summary$upper[1], 3)
                                        ),
                                        note = if (boundary) .("Not estimable at this time point; see the table note.")
                                               else .("Not estimable at this time point.")
                                    )
                                } else {
                                    list(
                                        row = utils::modifyList(blank, list(n_risk = 0)),
                                        note = .("Beyond the observed follow-up of this group.")
                                    )
                                }
                            }, error = function(e) {
                                # Was skipped silently, so the time point just vanished from the table.
                                list(
                                    row = blank,
                                    note = sprintf(.("Could not be computed: %s"), .rocLabel(conditionMessage(e), note = TRUE))
                                )
                            })
                            row <- row_res$row
                            note <- row_res$note
                            .fillRow(survtable, row_key, row)
                            .footnoteMissingCells(survtable, row_key, row, note)
                        }
                    }
                }
                survtable$setNote("boundary_ci", if (any_boundary)
                    .("Confidence limits are left blank where the Kaplan-Meier event-free estimate is exactly 0% or 100%. The Greenwood-based complementary log-log interval degenerates at a probability boundary; the absence of observed events does not establish zero population risk."))
            }

            # Multiple cutoffs visualization ----
            ,
            .plotMultipleCutoffs = function(image, ggtheme, theme, ...) {
                if (!self$options$multiple_cutoffs) {
                    return()
                }

                # Get the stored multiple cutoffs results
                plotData <- image$state
                if (is.null(plotData) || is.null(plotData$cutoff_values) ||
                    is.null(plotData$values)) {
                    # Create fallback visualization
                    plot <- ggplot2::ggplot() +
                        ggplot2::geom_text(ggplot2::aes(x = 0.5, y = 0.5),
                                                      label = .("Multiple Cutoffs Analysis\nNot available for this run; see the messages above"),   # evaluated here, not inside aes()
                                          size = 6) +
                        ggplot2::xlim(0, 1) + ggplot2::ylim(0, 1) +
                        ggplot2::theme_void()
                    print(plot)
                    return(TRUE)
                }

                tryCatch({
                    cont_var <- plotData$values
                    cutoff_values <- plotData$cutoff_values

                    # Create histogram with cutoff lines
                    hist_data <- data.frame(values = cont_var)

                    plot <- ggplot2::ggplot(hist_data, ggplot2::aes(x = values)) +
                        ggplot2::geom_histogram(bins = 30, alpha = 0.7, fill = "lightblue", color = "black") +
                        ggplot2::geom_vline(
                            xintercept = cutoff_values,
                            color = "red",
                            linetype = "dashed",
                            linewidth = 1
                        ) +
                        ggplot2::labs(
                            title = .pasteT(.("Multiple Cut-offs for {contexpl}"), contexpl = self$options$contexpl),
                            subtitle = .pasteT(.("Method: {method} | Number of cut-offs: {nCutoffValues}"), method = plotData$method, nCutoffValues = length(cutoff_values)),
                            x = self$options$contexpl,
                            y = .("Frequency")
                        ) +
                        ggplot2::theme_minimal() +
                        ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5),
                                      plot.subtitle = ggplot2::element_text(hjust = 0.5))

                    # Add cutoff value annotations
                    for (i in seq_along(cutoff_values)) {
                        plot <- plot + ggplot2::annotate("text",
                                                        x = cutoff_values[i],
                                                        y = Inf,
                                                        label = paste0("Cut ", i, ": ", private$.cutLabel(cutoff_values[i])),
                                                        vjust = 1.2,
                                                        color = "red",
                                                        size = 3,
                                                        angle = 90)
                    }

                    print(plot)
                }, error = function(e) {
                    # Fallback plot in case of error
                    plot <- ggplot2::ggplot() +
                        ggplot2::geom_text(ggplot2::aes(x = 0.5, y = 0.5),
                                                      label = .("Multiple Cutoffs Visualization\nError in plot generation"),   # evaluated here, not inside aes()
                                          size = 6) +
                        ggplot2::xlim(0, 1) + ggplot2::ylim(0, 1) +
                        ggplot2::theme_void()
                    print(plot)
                })

                TRUE
            }

            # Multiple cutoffs survival plot ----
            ,
            .plotMultipleSurvival = function(image, ggtheme, theme, ...) {
                if (!self$options$multiple_cutoffs || !self$options$sc) {
                    return()
                }

                # Get the stored multiple cutoffs results
                plotData <- image$state
                if (is.null(plotData) || is.null(plotData$time) ||
                    is.null(plotData$outcome) || is.null(plotData$risk_groups)) {
                    plot <- ggplot2::ggplot() +
                        ggplot2::geom_text(ggplot2::aes(x = 0.5, y = 0.5),
                                                      label = .("Multiple Cutoffs Survival Plot\nNot available for this run; see the messages above"),   # evaluated here, not inside aes()
                                          size = 6) +
                        ggplot2::xlim(0, 1) + ggplot2::ylim(0, 1) +
                        ggplot2::theme_void()
                    print(plot)
                    return(TRUE)
                }

                tryCatch({
                    plot_data <- data.frame(
                        .time = plotData$time,
                        .outcome = plotData$outcome,
                        risk_groups = plotData$risk_groups
                    )

                    # Create survival formula
                    formula_str <- "survival::Surv(.time, .outcome) ~ risk_groups"
                    surv_formula <- .asSurvivalFormula(formula_str)

                    # Fit survival model
                    fit <- survival::survfit(surv_formula, data = plot_data, conf.type = "log-log")
                    # survminer re-parses fit$call$formula; passing the formula through a variable
                    # leaves a bare symbol there and ggsurvplot dies with
                    # "object of type 'symbol' is not subsettable".
                    fit$call$formula <- surv_formula

                    # A log-rank p on cut-offs chosen from these outcomes is not a test, so
                    # the curves carry none.
                    outcome_guided <- !startsWith(plotData$method, "quantile")

                    y_lim_mc <- private$.plotYLim()
                    pval_pos <- c(0.05 * private$.plotEndTime(), y_lim_mc[1] + 0.1 * diff(y_lim_mc))

                    # Create survival plot
                    surv_plot <- .quietly(survminer::ggsurvplot(
                        fit,
                        data = plot_data,
                        title = .pasteT(.("Survival Curves - Multiple Cut-offs for {contexpl}"), contexpl = self$options$contexpl),
                        subtitle = .pasteT(.("Method: {method} | Groups: {groups}{note}"),
                                           method = plotData$method, groups = length(levels(plotData$risk_groups)),
                                           note = if (outcome_guided) paste0(" | ", .("no p-value: groups were chosen from these data"))),
                        xlab = private$.timeAxisLabel(),
                        ylab = .("Survival Probability"),
                        legend.title = .("Marker groups"),
                        risk.table = self$options$risktable,
                        conf.int = self$options$ci95,
                        censor = self$options$censored,
                        surv.median.line = self$options$medianline,
                        pval = !outcome_guided,
                        pval.coord = pval_pos,
                        break.time.by = private$.plotBy(),
                        xlim = c(0, private$.plotEndTime()),
                        ylim = y_lim_mc,
                        palette = "jco",
                        ggtheme = ggplot2::theme_minimal()
                    ))

                    .quietly(print(surv_plot))
                }, error = function(e) {
                    # Fallback plot
                    plot <- ggplot2::ggplot() +
                        ggplot2::geom_text(ggplot2::aes(x = 0.5, y = 0.5),
                                                      label = .("Multiple Cutoffs Survival Plot\nError in plot generation"),   # evaluated here, not inside aes()
                                          size = 6) +
                        ggplot2::xlim(0, 1) + ggplot2::ylim(0, 1) +
                        ggplot2::theme_void()
                    print(plot)
                })

                TRUE
            }

            # RMST Analysis ----
            ,
            .calculateRMST = function(results, cutoffdata = NULL) {
                if (!self$options$rmst_analysis) {
                    return()
                }

                # rows-in-run: rmstTable gets the row "Overall" when a requested cut-off search gives no groups
                self$results$rmstSummary$setContent("")
                private$.landmarkNote(self$results$rmstTable, results)

                # Use cutoffdata if provided (for cutoff analysis), otherwise use original data
                data_to_use <- if (!is.null(cutoffdata)) cutoffdata else results$cleanData

                mytime <- results$name1time
                myoutcome <- results$analysis_outcome

                # For cutoff analysis, use the selected cut-off groups. Without a
                # cut-off, report the cohort RMST instead of silently dichotomising
                # the continuous predictor at its sample median.
                if (!is.null(cutoffdata) && results$name3contexpl %in% names(cutoffdata)) {
                    mygroup <- results$name3contexpl
                } else {
                    data_to_use$rmst_groups <- factor("Overall")
                    mygroup <- "rmst_groups"
                }

                # Comparisons require a common horizon supported by every group.
                group_max <- tapply(
                    data_to_use[[mytime]],
                    data_to_use[[mygroup]],
                    max,
                    na.rm = TRUE
                )
                max_supported_tau <- min(group_max[is.finite(group_max)])
                if (!is.finite(max_supported_tau) || max_supported_tau <= 0) {
                    self$results$rmstTable$setNote(
                        "support",
                        .("RMST could not be calculated because no follow-up horizon is supported in every group.")
                    )
                    return()
                }

                # Get tau from options or use the 75th percentile, bounded by
                # common observed support.
                raw_tau <- self$options$rmst_tau
                if (!is.null(raw_tau) && (length(raw_tau) != 1L || !is.finite(raw_tau) || raw_tau < 0)) {
                    self$results$rmstTable$setNote(
                        "support",
                        .("RMST time horizon must be a non-negative finite number (use 0 for the default 75th percentile horizon).")
                    )
                    # One RMST pass per run now (see .run()), so report on whichever pass runs.
                    private$.addHtmlMessage(
                        "error",
                        .("Invalid RMST horizon"),
                        .("RMST time horizon must be a non-negative finite number (use 0 for the default 75th percentile horizon).")
                    )
                    return()
                }
                if (!is.null(raw_tau) && raw_tau > 0) {
                    tau <- raw_tau
                    if (tau > max_supported_tau) {
                        self$results$rmstTable$setNote(
                            "support",
                            sprintf(
                                .("RMST time horizon must be no larger than %.2f, the maximum follow-up supported in every displayed group."),
                                max_supported_tau
                            )
                        )
                        private$.addHtmlMessage(
                            "error",
                            .("Unsupported RMST horizon"),
                            sprintf(
                                .("The requested RMST horizon %.2f exceeds the common observed follow-up limit of %.2f."),
                                tau,
                                max_supported_tau
                            )
                        )
                        return()
                    }
                } else {
                    tau <- min(
                        as.numeric(stats::quantile(
                            data_to_use[[mytime]],
                            0.75,
                            na.rm = TRUE,
                            names = FALSE
                        )),
                        max_supported_tau
                    )
                }

                if (tau <= 0) {
                    self$results$rmstTable$setNote("support",
                        .("The automatic RMST horizon is zero. Specify a positive horizon supported by the observed follow-up."))
                    return()
                }

                # Calculate RMST for each group in deterministic order
                rmst_results <- list()
                groups_without_events_before_tau <- character()
                groups <- if (is.factor(data_to_use[[mygroup]])) {
                    levels(droplevels(data_to_use[[mygroup]]))
                } else {
                    sort(unique(as.character(data_to_use[[mygroup]])))
                }
                groups <- groups[!is.na(groups)]

                for (group in groups) {
                    group_data <- data_to_use[data_to_use[[mygroup]] == group, ]

                    if (nrow(group_data) > 0) {
                        surv_obj <- survival::Surv(
                            time = group_data[[mytime]],
                            event = group_data[[myoutcome]]
                        )
                        km_fit <- survival::survfit(surv_obj ~ 1, data = group_data, conf.type = "log-log")

                        min_obs_time <- min(group_data[[mytime]], na.rm = TRUE)
                        if (is.finite(min_obs_time) && tau < min_obs_time) {
                            # No events or censorings occur before tau: S(t) = 1 on [0, tau],
                            # so RMST(tau) = tau. survfit's restricted mean summary
                            # cannot evaluate a horizon before its first observed time.
                            rmst <- tau
                            se_rmst <- NA_real_
                        } else {
                            rmean_tbl <- tryCatch(
                                summary(km_fit, rmean = tau, extend = TRUE)$table,
                                error = function(e) NULL
                            )
                            if (is.null(rmean_tbl)) {
                                rmst <- NA_real_
                                se_rmst <- NA_real_
                            } else {
                                rmst <- if (is.matrix(rmean_tbl))
                                    unname(rmean_tbl[1, "rmean"]) else unname(rmean_tbl[["rmean"]])
                                se_rmst <- if (is.matrix(rmean_tbl))
                                    unname(rmean_tbl[1, "se(rmean)"]) else unname(rmean_tbl[["se(rmean)"]])
                            }
                        }

                        if (!is.finite(rmst)) {
                            private$.addHtmlMessage(
                                type = "warning",
                                title = .("Insufficient Data for RMST"),
                                message = sprintf(.("RMST could not be estimated for group \"%s\"."), as.character(group))
                            )
                            if (group %in% self$results$rmstTable$rowKeys)
                                self$results$rmstTable$addFootnote(rowKey = group, col = "rmst", note = .rocLabel(
                                    sprintf(.("RMST could not be estimated for group \"%s\"."), as.character(group)), note = TRUE))
                            next
                        }

                        # An event at tau does not change the area up to tau.
                        if (!any(group_data[[myoutcome]] == 1 & group_data[[mytime]] < tau)) {
                            se_rmst <- NA_real_
                            groups_without_events_before_tau <-
                                c(groups_without_events_before_tau, as.character(group))
                        } else if (!is.finite(se_rmst)) {
                            private$.addHtmlMessage(
                                type = "warning",
                                title = .("RMST standard error unavailable"),
                                message = sprintf(.("The restricted mean survival time for group \"%s\" is shown without a confidence interval because its standard error could not be estimated."), as.character(group))
                            )
                            se_rmst <- NA_real_
                        }

                        z_crit <- stats::qnorm(0.975)
                        ci_lo <- if (is.finite(se_rmst)) max(0, rmst - z_crit * se_rmst) else NA_real_
                        ci_hi <- if (is.finite(se_rmst)) min(tau, rmst + z_crit * se_rmst) else NA_real_

                        rmst_results[[as.character(group)]] <- list(
                            group = as.character(group),
                            rmst = rmst,
                            se = se_rmst,
                            ci_lower = ci_lo,
                            ci_upper = ci_hi,
                            tau = tau,
                            n = nrow(group_data)
                        )
                    }
                }

                # Populate RMST table
                rmst_table <- self$results$rmstTable
                for (result in rmst_results) {
                    display <- result
                    display$group <- private$.cutGroupLabels(result$group)
                    .fillRow(rmst_table, result$group, display)
                    uncertainty_note <- if (result$group %in% groups_without_events_before_tau) {
                        .("No event was observed before the RMST horizon. The standard error and confidence interval are unavailable.")
                    } else {
                        .("Standard error could not be estimated, so no confidence interval is shown.")
                    }
                    .footnoteMissingCells(rmst_table, result$group, result, uncertainty_note)
                }
                rmst_table$setNote(
                    "method",
                    .("RMST and its Greenwood-based standard error are calculated from the Kaplan-Meier estimator using survival::survfit at a common observed time horizon. Wald 95% confidence intervals are shown.")
                )

                # Create RMST summary
                if (length(rmst_results) > 0) {
                    summary_text <- paste0(
                        .pasteT(.("Restricted Mean Survival Time (RMST) Analysis\nTime horizon (\u03c4): {tau} {timetypeoutput}\n\nThe RMST represents the average time a patient can expect to survive up to the specified time horizon.\nThis metric is particularly useful when the survival curves do not reach 50% (median undefined)."), tau = base::format(signif(tau, 6), trim = TRUE), timetypeoutput = .timeUnitWord(self$options$timetypeoutput)),
                        "\n\n")

                    # Add group comparisons if multiple groups
                    if (length(rmst_results) == 2) {
                        group_names <- names(rmst_results)
                        diff_rmst <- rmst_results[[group_names[2]]]$rmst - rmst_results[[group_names[1]]]$rmst
                        diff_se <- sqrt(
                            rmst_results[[group_names[2]]]$se^2 +
                                rmst_results[[group_names[1]]]$se^2
                        )
                        diff_ci <- diff_rmst + c(-1, 1) * stats::qnorm(0.975) * diff_se
                        group_names <- private$.cutGroupLabels(group_names)
                        if (all(is.finite(diff_ci))) {
                            summary_text <- .pasteT(.("{summaryText}Difference in RMST ({v1} vs {v2}): {diffRmst} {timetypeoutput} {lb}95% CI: {diffCi} to {diffCi2}]\nDescriptive interpretation: Patients in '{v1}' group had on average {v3} {v4} {timetypeoutput} of observed restricted survival up to {tau} {timetypeoutput}. Cut-off groups are data-derived, so this comparison is exploratory and requires external validation."), summaryText = summary_text, v1 = group_names[2], v2 = group_names[1], diffRmst = round(diff_rmst, 2), timetypeoutput = .timeUnitWord(self$options$timetypeoutput), diffCi = round(diff_ci[1], 2), diffCi2 = round(diff_ci[2], 2), v3 = abs(round(diff_rmst, 2)), v4 = if (diff_rmst > 0) .("more") else .("fewer"), tau = base::format(signif(tau, 6), trim = TRUE), lb = "[")
                        } else {
                            summary_text <- .pasteT(
                                .("{summaryText}Difference in RMST ({v1} vs {v2}): {diffRmst} {timetypeoutput}. A 95% confidence interval is unavailable because at least one group has no usable standard error. Cut-off groups are data-derived, so this comparison is exploratory and requires external validation."),
                                summaryText = summary_text, v1 = group_names[2],
                                v2 = group_names[1], diffRmst = round(diff_rmst, 2),
                                timetypeoutput = .timeUnitWord(self$options$timetypeoutput)
                            )
                        }
                    }

                    landmark_sentence <- private$.landmarkSentence(results)
                    if (!is.null(landmark_sentence))
                        summary_text <- paste0(summary_text, "\n", landmark_sentence)

                    self$results$rmstSummary$setContent(summary_text)
                }
            }

            # Residual Diagnostics ----
            ,
            .calculateResiduals = function(results, cutoffdata = NULL) {
                if (!self$options$residual_diagnostics) {
                    return()
                }

                # Clear rows from any previous (pre-cutoff) invocation so integer rowKeys are
                # not duplicated (addRow with an existing rowKey errors) when findcut is enabled.
                .deleteTableRows(self$results$residualsTable)
                .deleteTableRows(self$results$schoenfeldResidualsTable)

                # Use cutoffdata if provided, otherwise use original data
                data_to_use <- if (!is.null(cutoffdata)) cutoffdata else results$cleanData

                mytime <- results$name1time
                myoutcome <- results$analysis_outcome

                # Same column name in both frames: in cleanData it holds the raw
                # continuous marker, in surv_categorize() output it holds the
                # categorised groups. Which model was fitted is disclosed in the
                # table note below.
                myexplanatory <- results$name3contexpl

                tryCatch({
                    # Create Cox model formula
                    escaped_time <- private$.escapeVariableNames(mytime)
                    escaped_outcome <- private$.escapeVariableNames(myoutcome)
                    escaped_explanatory <- private$.escapeVariableNames(myexplanatory)
                    formula_str <- paste0("survival::Surv(", escaped_time, ", ", escaped_outcome, ") ~ ", escaped_explanatory)
                    cox_formula <- .asSurvivalFormula(formula_str)

                    # Fit Cox model
                    cox_model <- private$.fitContinuousCox(cox_formula, data = data_to_use)

                    # Calculate residuals
                    martingale_resid <- residuals(cox_model, type = "martingale")
                    deviance_resid <- residuals(cox_model, type = "deviance")
                    score_resid <- residuals(cox_model, type = "score")
                    schoenfeld_resid <- residuals(cox_model, type = "schoenfeld")

                    n_obs <- length(martingale_resid)

                    # Martingale, deviance, and score residuals are case-level.
                    # Schoenfeld residuals exist only at event times and cannot
                    # be aligned to these rows; they are reported separately.
                    # surv_categorize() output (the cutoffdata path) carries only
                    # time, event and the categorised marker -- no `row_names`
                    # column. `NULL[i]` is NULL, so as.integer() returned
                    # integer(0) and the is.na() test below threw "argument is of
                    # length zero". The whole tryCatch fell into its error handler,
                    # so BOTH residual tables showed a single all-NA row whenever
                    # residual diagnostics ran with findcut enabled.
                    row_ids <- data_to_use[["row_names"]]
                    if (is.null(row_ids)) row_ids <- rownames(data_to_use)

                    residuals_table <- self$results$residualsTable
                    n_shown <- min(100, n_obs)
                    # rows-in-run: residualsTable one row per patient left after exclusions
                    for (i in 1:n_shown) {  # Limit to first 100 observations for display
                        observation_id <- suppressWarnings(as.integer(row_ids[i]))
                        if (length(observation_id) != 1L || is.na(observation_id))
                            observation_id <- i
                        residuals_table$addRow(rowKey = i, values = list(
                            observation = observation_id,
                            martingale = round(martingale_resid[i], 4),
                            deviance = round(deviance_resid[i], 4),
                            score = if (is.matrix(score_resid)) round(score_resid[i, 1], 4) else round(score_resid[i], 4)
                        ))
                    }
                    residuals_table$setNote(
                        "alignment",
                        .("Schoenfeld residuals are indexed by event time, not by patient row, and are therefore reported in the separate event-time table.")
                    )
                    # A silent truncation reads as "these are all the cases".
                    if (n_obs > n_shown)
                        residuals_table$setNote("truncated", sprintf(
                            .("Showing the first %d of %d cases."), n_shown, n_obs))
                    model_note <- sprintf(
                        .("Residuals are from a Cox model of survival on %s."),
                        if (!is.null(cutoffdata))
                            sprintf(.("the cut-off groups of '%s'"), self$options$contexpl)
                        else sprintf(.("'%s' as a continuous predictor"), self$options$contexpl))
                    residuals_table$setNote("model", .rocLabel(model_note))

                    schoenfeld_values <- if (is.matrix(schoenfeld_resid)) {
                        schoenfeld_resid[, 1]
                    } else {
                        schoenfeld_resid
                    }
                    event_times <- suppressWarnings(as.numeric(
                        if (is.matrix(schoenfeld_resid)) rownames(schoenfeld_resid)
                        else names(schoenfeld_resid)
                    ))
                    if (length(event_times) != length(schoenfeld_values))
                        event_times <- rep(NA_real_, length(schoenfeld_values))

                    schoenfeld_table <- self$results$schoenfeldResidualsTable
                    schoenfeld_table$setNote("model", .rocLabel(model_note))
                    private$.landmarkNote(schoenfeld_table, results)
                    n_sch_shown <- min(100, length(schoenfeld_values))
                    if (length(schoenfeld_values) > n_sch_shown)
                        schoenfeld_table$setNote("truncated", sprintf(
                            .("Showing the first %d of %d event times."),
                            n_sch_shown, length(schoenfeld_values)))
                    # rows-in-run: schoenfeldResidualsTable one row per observed event time
                    for (i in seq_len(n_sch_shown)) {
                        schoenfeld_table$addRow(
                            rowKey = i,
                            values = list(
                                event_time = event_times[i],
                                residual = round(schoenfeld_values[i], 4)
                            )
                        )
                    }

                    # Store residuals for plotting. setState() persists the data with the
                    # results so the plot renders after a saved .omv is reopened without re-running.
                    # unname(): the row-name labels doubled the saved size.
                    residuals_state <- list(
                        martingale = unname(martingale_resid),
                        deviance = unname(deviance_resid),
                        fitted = unname(cox_model$linear.predictors),
                        model = model_note
                    )
                    private$residuals_data <- residuals_state
                    # state-payload: both panels are scatters of one point per patient; three
                    #   numeric columns, about 24 KB per 1000 patients (set only when shown)
                    self$results$residualsPlot$setState(residuals_state)

                }, error = function(e) {
                    if (identical(e$code, "restart")) stop(e)
                    private$.addHtmlMessage(
                        "warning",
                        .("Residual diagnostics could not be computed"),
                        .fmt(
                            .("Cox model residual calculation failed: {msg}"),
                            msg = conditionMessage(e)
                        )
                    )
                })
            }

            # Stratified Cox Regression ----
            ,
            .stratifiedCox = function(results) {
                # Previously a stub: it was never called from anywhere, and even
                # if it had been it only appended a note telling the user to go
                # and use a different analysis. Both options (stratified_cox,
                # strata_variable) were therefore inert, while the
                # PH-violation warning actively recommended them.
                #
                # The stratified model is always fitted on the CONTINUOUS predictor
                # (the primary analysis). It used to accept a `cutoffdata` argument
                # that no caller ever passed and that would have broken the
                # row_names match below, since surv_categorize() output has no
                # row_names column.
                if (!self$options$stratified_cox) return()

                tbl <- self$results$stratifiedCoxTable

                strata_var <- self$options$strata_variable
                if (is.null(strata_var) || length(strata_var) == 0) {
                    tbl$setNote("novar", .("Select a stratification variable to fit a stratified Cox model."))
                    return()
                }
                active_vars <- c(self$options$outcome, self$options$contexpl,
                    if (isTRUE(self$options$tint)) c(self$options$dxdate, self$options$fudate)
                    else self$options$elapsedtime)
                if (strata_var %in% active_vars) {
                    tbl$setNote("duplicate_role",
                        .("Choose a separate stratification variable. The outcome, time inputs and continuous predictor cannot define the strata."))
                    return()
                }

                mydata <- results$cleanData
                mytime    <- results$name1time
                myoutcome <- results$analysis_outcome
                if (is.null(myoutcome)) myoutcome <- results$name2outcome

                # The stratification variable is not carried through .cleandata(),
                # so pull it from the source frame and align by row name.
                labelled <- private$.getData()
                sv <- names(labelled$all_labels)[labelled$all_labels == strata_var]
                if (length(sv) == 0 || !sv[1] %in% names(labelled$mydata_labelled)) {
                    tbl$setNote("missing", .("The stratification variable could not be located in the data."))
                    return()
                }
                src <- labelled$mydata_labelled
                mydata[[".strata"]] <- src[[sv[1]]][
                    match(as.character(mydata$row_names), as.character(src$row_names))
                ]
                # An explicit NA factor level is not missing to is.na(). Restore
                # genuine missing codes before excluding unclassified strata.
                stratum <- mydata[[".strata"]]
                if (is.factor(stratum) && anyNA(levels(stratum))) {
                    old_levels <- levels(stratum)
                    values <- attr(stratum, "values", exact = TRUE)
                    levels(stratum) <- old_levels
                    if (!is.null(values) && length(values) == length(old_levels))
                        attr(stratum, "values") <- values[!is.na(old_levels)]
                    mydata[[".strata"]] <- stratum
                }
                n_before_strata <- nrow(mydata)
                mydata <- mydata[!is.na(mydata[[".strata"]]), , drop = FALSE]
                n_strata_excluded <- n_before_strata - nrow(mydata)
                if (n_strata_excluded > 0L) {
                    strata_excl_msg <- sprintf(
                        .("%d of %d analyzed record(s) had missing values in stratification variable '%s' and were excluded from the stratified Cox model (n=%d, events=%d analyzed)."),
                        n_strata_excluded,
                        n_before_strata,
                        strata_var,
                        nrow(mydata),
                        sum(mydata[[myoutcome]] == 1, na.rm = TRUE)
                    )
                    tbl$setNote("strata_excluded", .rocLabel(strata_excl_msg))
                    private$.addHtmlMessage(
                        "warning",
                        .("Missing stratification values excluded"),
                        strata_excl_msg
                    )
                }
                mydata[[".strata"]] <- droplevels(as.factor(mydata[[".strata"]]))

                if (nlevels(mydata[[".strata"]]) < 2) {
                    tbl$setNote("onelevel", .("The stratification variable has fewer than two levels in the analyzed rows."))
                    return()
                }

                # A continuous variable dropped in here yields one stratum per
                # patient. coxph does not error: it returns a non-converged fit that
                # was tabulated as a perfectly ordinary HR 1.00 (0.00, Inf), p = 1.00
                # with a note announcing "150 levels" -- a meaningless model with the
                # visual authority of a real one. Stratification is only meaningful
                # with a handful of reasonably sized strata.
                n_strata <- nlevels(mydata[[".strata"]])
                if (n_strata > max(10, floor(nrow(mydata) / 10))) {
                    tbl$setNote("toomany", sprintf(
                        .("Not fitted: '%s' has %d levels across %d analyzed rows (about %.1f patients per stratum). Stratification needs a small number of reasonably sized groups; a near-continuous variable gives one stratum per patient and no estimable hazard ratio. Use a categorical variable, or add this variable as a covariate in Multivariable Survival Analysis instead."),
                        .rocLabel(strata_var), n_strata, nrow(mydata), nrow(mydata) / n_strata))
                    return()
                }

                # A model can technically fit with a stratum containing almost no
                # patients or events, but that stratum contributes little or no
                # information and can make the pooled coefficient unstable. Disclose
                # this before showing a precise-looking hazard ratio.
                stratum_n <- table(mydata[[".strata"]])
                stratum_events <- tapply(
                    mydata[[myoutcome]] == 1,
                    mydata[[".strata"]],
                    sum,
                    na.rm = TRUE
                )
                sparse <- names(stratum_n)[
                    as.integer(stratum_n) < 10L |
                    as.integer(stratum_events[names(stratum_n)]) < 3L
                ]
                if (length(sparse) > 0L) {
                    sparse_details <- vapply(sparse, function(level) {
                        sprintf(
                            "%s (n=%d, events=%d)",
                            level,
                            stratum_n[[level]],
                            stratum_events[[level]]
                        )
                    }, character(1))
                    sparse_message <- sprintf(
                        .("Sparse strata detected: %s. Strata with fewer than 10 patients or 3 events provide limited information; interpret the pooled hazard ratio and proportional-hazards assessment cautiously."),
                        paste(sparse_details, collapse = "; ")
                    )
                    tbl$setNote("sparse", .rocLabel(sparse_message))
                    private$.addHtmlMessage(
                        "warning",
                        .("Sparse strata in stratified Cox model"),
                        sparse_message
                    )
                }

                contexpl <- results$name3contexpl

                cox_warns <- character(0)
                fit <- tryCatch({
                    fml <- .asSurvivalFormula(paste0(
                        "survival::Surv(", private$.escapeVariableNames(mytime), ", ",
                        private$.escapeVariableNames(myoutcome), ") ~ ",
                        private$.escapeVariableNames(contexpl), " + strata(.strata)"))
                    withCallingHandlers(
                        survival::coxph(fml, data = mydata),
                        warning = function(w) {
                            cox_warns <<- c(cox_warns, conditionMessage(w))
                            invokeRestart("muffleWarning")
                        }
                    )
                }, error = function(e) e)

                if (inherits(fit, "error")) {
                    private$.addHtmlMessage(
                        "warning",
                        .("Stratified Cox model could not be fitted"),
                        .fmt(
                            .("Stratified Cox regression failed: {msg}"),
                            msg = conditionMessage(fit)
                        )
                    )
                    tbl$setNote("not_calculated", .rocLabel(.fmt(.("Stratified Cox regression failed: {msg}"),
                                                         msg = conditionMessage(fit)), note = TRUE))
                    return()
                }

                failed_fit <- .coxConvergenceFailures(cox_warns)
                if (length(failed_fit)) {
                    msg <- .("Hazard ratios and their confidence intervals and p-values are withheld because the Cox model did not yield a reliable fit.")
                    tbl$setNote("convergence", msg)
                    private$.addHtmlMessage("strongWarning", .("Stratified Cox model did not converge"),
                                            paste(msg, paste(unique(failed_fit), collapse = " ")))
                    return()
                }

                sm <- summary(fit)$coefficients
                ci <- summary(fit)$conf.int
                # rownames() carry the janitor-cleaned column name, so a predictor
                # the user selected as "Ki-67 index" was tabulated as "ki_67_index".
                term_labels <- vapply(rownames(sm), function(nm) {
                    orig <- labelled$all_labels[[nm]]
                    if (is.null(orig)) nm else as.character(orig)
                }, character(1))
                has_nonfinite <- any(!is.finite(stats::coef(fit)))
                for (i in seq_len(nrow(sm))) {
                    key <- if (i == 1L) "predictor" else rownames(sm)[i]
                    row_vals <- list(
                        term     = .rocLabel(unname(term_labels[i]), note = FALSE),
                        hr       = unname(sm[i, "exp(coef)"]),
                        ci_lower = unname(ci[i, "lower .95"]),
                        ci_upper = unname(ci[i, "upper .95"]),
                        pvalue   = unname(sm[i, ncol(sm)])
                    )
                    .fillRow(tbl, key, row_vals)
                    .footnoteMissingCells(
                        tbl, key, row_vals[c("hr", "ci_lower", "ci_upper", "pvalue")],
                        .("Not estimable: predictor has no within-stratum variation or is collinear with the stratification variable.")
                    )
                }
                if (has_nonfinite || length(cox_warns) > 0L) {
                    warn_detail <- if (has_nonfinite) {
                        .("The stratified Cox hazard ratio could not be estimated because the predictor is collinear with or constant within the stratification variable.")
                    } else {
                        paste(unique(cox_warns), collapse = "; ")
                    }
                    tbl$setNote("convergence", .rocLabel(warn_detail))
                    private$.addHtmlMessage(
                        "warning",
                        .("Stratified Cox convergence warning"),
                        warn_detail
                    )
                }

                ci_width <- unname(ci[1, "upper .95"] - ci[1, "lower .95"])
                if (is.finite(ci_width) && ci_width > 0 && ci_width < 0.01) {
                    # Retain narrow intervals near one as well as small positive ratios.
                    relative_digits <- log10(ci[1, "upper .95"]) - log10(ci_width)
                    digits <- min(17L, max(6L, ceiling(relative_digits) + 2L))
                    tbl$setNote("precision", .fmt(
                        .("Per one unit of {term} the hazard ratio is {hr} ({lower} to {upper}); the table's rounding hides it. Rescale the variable for a readable ratio."),
                        term = .rocLabel(unname(term_labels[1])),
                        hr = sprintf("%.*g", digits, sm[1, "exp(coef)"]),
                        lower = sprintf("%.*g", digits, ci[1, "lower .95"]),
                        upper = sprintf("%.*g", digits, ci[1, "upper .95"])))
                }
                tbl$setNote("method", sprintf(
                    .("Baseline hazard allowed to differ across the %d levels of '%s'. Stratification removes the proportional-hazards assumption for that variable, so no hazard ratio is estimated for it."),
                    nlevels(mydata[[".strata"]]), .rocLabel(strata_var)))
            }

            # Log-Log Plot Function ----
            ,
            .plot7 = function(image, ggtheme, theme, ...) {
                if (!self$options$loglog || !self$options$findcut) {
                    return()
                }

                # Get the plot data from previous analysis
                plotData <- image$state
                if (is.null(plotData)) {
                    return()
                }

                res.cat <- plotData$cutoffdata
                results <- plotData$results

                if (is.null(res.cat) || is.null(results)) {
                    return()
                }

                mytime <- results$name1time
                myoutcome <- results$analysis_outcome
                mycontexpl <- results$name3contexpl

                # Create formula with escaped variable names
                escaped_time <- private$.escapeVariableNames(mytime)
                escaped_outcome <- private$.escapeVariableNames(myoutcome)
                escaped_contexpl <- private$.escapeVariableNames(mycontexpl)

                formula_str <- paste0('survival::Surv(', escaped_time, ',', escaped_outcome, ') ~ ', escaped_contexpl)
                myformula <- .asSurvivalFormula(formula_str)

                # Fit survival model
                fit <- survival::survfit(myformula, data = res.cat, conf.type = "log-log")
                # survminer re-parses fit$call$formula; passing the formula through a variable
                # leaves a bare symbol there and ggsurvplot dies with
                # "object of type 'symbol' is not subsettable".
                fit$call$formula <- myformula

                tryCatch({
                    # Create log-log plot using survminer
                    loglog_plot <- .quietly(survminer::ggsurvplot(
                        fit,
                        data = res.cat,
                        fun = "cloglog",
                        xlab = .pasteT(.("{axis} (log scale)"), axis = private$.timeAxisLabel()),
                        ylab = "log(-log(Survival))",
                        title = .pasteT(.("Log-Log Plot for {contexpl}"), contexpl = self$options$contexpl),
                        legend.title = self$options$contexpl,
                        risk.table = FALSE,
                        conf.int = FALSE
                    ))

                    .quietly(print(loglog_plot))
                }, error = function(e) {
                    # Fallback: create simple log-log plot with ggplot2
                    surv_data <- data.frame(
                        time = fit$time,
                        surv = fit$surv,
                        strata = rep(names(fit$strata), fit$strata)
                    )

                    # Remove zero survival values for log transformation
                    surv_data <- surv_data[surv_data$surv > 0 & surv_data$time > 0, ]

                    if (nrow(surv_data) > 0) {
                        surv_data$log_time <- log(surv_data$time)
                        surv_data$cloglog <- log(-log(surv_data$surv))

                        loglog_plot <- ggplot2::ggplot(surv_data, ggplot2::aes(x = log_time, y = cloglog, color = strata)) +
                            ggplot2::geom_line() +
                            ggplot2::labs(
                                x = paste0("log(", private$.timeAxisLabel(), ")"),
                                y = "log(-log(Survival))",
                                title = .pasteT(.("Log-Log Plot for {contexpl}"), contexpl = self$options$contexpl),
                                color = self$options$contexpl
                            ) +
                            ggplot2::theme_minimal()

                        print(loglog_plot)
                    }
                })

                TRUE
            }

            # Residuals Plot Function ----
            ,
            .plot9 = function(image, ggtheme, theme, ...) {
                # Prefer image state (persists across .omv reloads); fall back to the
                # private field for the same-session render path.
                residuals_data <- image$state
                if (is.null(residuals_data)) {
                    residuals_data <- private$residuals_data
                }
                if (!self$options$residual_diagnostics || is.null(residuals_data)) {
                    return()
                }

                tryCatch({

                    # Create a 2x2 plot layout
                    plot_data <- data.frame(
                        fitted = residuals_data$fitted,
                        martingale = residuals_data$martingale,
                        deviance = residuals_data$deviance
                    )

                    has_smooth_support <- length(unique(plot_data$fitted[is.finite(plot_data$fitted)])) >= 4L

                    # Martingale residuals vs fitted values
                    p1 <- ggplot2::ggplot(plot_data, ggplot2::aes(x = fitted, y = martingale)) +
                        ggplot2::geom_point(alpha = 0.6) +
                        ggplot2::geom_hline(yintercept = 0, linetype = "dashed") +
                        ggplot2::labs(
                            x = .("Linear Predictors"),
                            y = .("Martingale Residuals"),
                            title = .("Martingale Residuals vs Fitted")
                        ) +
                        ggplot2::theme_minimal()
                    if (has_smooth_support) {
                        p1 <- p1 + ggplot2::geom_smooth(method = "loess", se = FALSE, color = "red")
                    }

                    # Deviance residuals vs fitted values
                    p2 <- ggplot2::ggplot(plot_data, ggplot2::aes(x = fitted, y = deviance)) +
                        ggplot2::geom_point(alpha = 0.6) +
                        ggplot2::geom_hline(yintercept = 0, linetype = "dashed") +
                        ggplot2::labs(
                            x = .("Linear Predictors"),
                            y = .("Deviance Residuals"),
                            title = .("Deviance Residuals vs Fitted")
                        ) +
                        ggplot2::theme_minimal()
                    if (has_smooth_support) {
                        p2 <- p2 + ggplot2::geom_smooth(method = "loess", se = FALSE, color = "red")
                    }

                    # QQ plot of deviance residuals
                    p3 <- ggplot2::ggplot(plot_data, ggplot2::aes(sample = deviance)) +
                        ggplot2::stat_qq() +
                        ggplot2::stat_qq_line() +
                        ggplot2::labs(
                            x = .("Theoretical Quantiles"),
                            y = .("Sample Quantiles"),
                            title = .("Q-Q Plot of Deviance Residuals")
                        ) +
                        ggplot2::theme_minimal()

                    # Histogram of deviance residuals
                    p4 <- ggplot2::ggplot(plot_data, ggplot2::aes(x = deviance)) +
                        ggplot2::geom_histogram(bins = 30, alpha = 0.7, fill = "skyblue") +
                        ggplot2::labs(
                            x = .("Deviance Residuals"),
                            y = .("Frequency"),
                            title = .("Distribution of Deviance Residuals")
                        ) +
                        ggplot2::theme_minimal()

                    # Combine plots using patchwork if available, otherwise show first plot
                    if (requireNamespace("patchwork", quietly = TRUE)) {
                        combined_plot <- patchwork::wrap_plots(p1, p2, p3, p4, ncol = 2)
                        # With cut-off groups the linear predictor takes two values, so these
                        # panels cannot show the marker's functional form; the caption says
                        # which model the residuals come from.
                        if (!is.null(residuals_data$model))
                            combined_plot <- combined_plot +
                                patchwork::plot_annotation(caption = residuals_data$model)
                        print(combined_plot)
                    } else {
                        print(p1)
                    }

                }, error = function(e) {
                    # Fallback plot
                    fallback_plot <- ggplot2::ggplot() +
                        ggplot2::geom_text(ggplot2::aes(x = 0.5, y = 0.5,
                                                      label = "Residuals plot unavailable"),
                                          size = 6) +
                        ggplot2::xlim(0, 1) + ggplot2::ylim(0, 1) +
                        ggplot2::theme_void()
                    print(fallback_plot)
                })

                TRUE
            }

            # Educational Explanations ----
            ,
            # Each paragraph, heading and cell below is one .() string, and a sentence built around a value is
            # one .pasteT() template
            .addExplanations = function() {
                # Cox Regression Explanation
                private$.setExplanationContent("coxRegressionExplanation", paste0(
                    '<div class="explanation-box" style="background-color: rgba(33, 152, 255, 0.07); padding: 15px; border-radius: 8px; margin: 10px 0; color: inherit;"><h3 style="color: inherit; margin-top: 0;">',
                    .("Understanding Cox Regression for Continuous Variables"),
                    '</h3><div style="background-color: rgba(255, 255, 255, 0.08); padding: 12px; border-radius: 5px; margin: 10px 0; color: inherit;"><h4 style="color: inherit; margin-top: 0;">',
                    .("What is Cox Regression with Continuous Variables?"),
                    '</h4><p style="margin: 8px 0;">',
                    .("Cox regression with continuous variables analyzes how <strong>each unit increase</strong> in a continuous predictor (e.g., age, biomarker level) affects survival risk."),
                    '</p><div style="background-color: rgba(33, 184, 255, 0.11); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;">',
                    .("<strong> Key Concept:</strong> The reported HR assumes a linear change in log hazard for each unit increase. This is a model assumption, not proof of a biological dose-response relationship."),
                    '</div></div><div style="background-color: rgba(246, 163, 33, 0.11); padding: 12px; border-radius: 5px; margin: 10px 0; color: inherit;"><h4 style="color: inherit; margin-top: 0;">',
                    .("Interpreting Hazard Ratios (HR)"),
                    '</h4><table style="width: 100%; border-collapse: collapse; margin: 10px 0;"><tr style="background-color: rgba(255, 202, 33, 0.23); color: inherit;"><th style="padding: 8px; text-align: left; border: 1px solid #ffc107;">',
                    .("HR Value"),
                    '</th><th style="padding: 8px; text-align: left; border: 1px solid #ffc107;">',
                    .("Meaning"),
                    '</th><th style="padding: 8px; text-align: left; border: 1px solid #ffc107;">',
                    .("Clinical Example"),
                    '</th></tr><tr><td style="padding: 8px; border: 1px solid #ffc107;"><strong>',
                    .("HR = 1.0"),
                    '</strong></td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("Equal estimated hazards"),
                    '</td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("Check the confidence interval for the range of plausible associations."),
                    '</td></tr><tr style="background-color: rgba(255, 196, 33, 0.07); color: inherit;"><td style="padding: 8px; border: 1px solid #ffc107;"><strong>',
                    .("HR > 1.0"),
                    '</strong></td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("Higher estimated hazard"),
                    '</td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("HR = 1.05: 5% higher hazard per unit"),
                    '</td></tr><tr><td style="padding: 8px; border: 1px solid #ffc107;"><strong>',
                    .("HR < 1.0"),
                    '</strong></td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("Lower estimated hazard"),
                    '</td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("HR = 0.95: 5% lower hazard per unit"),
                    '</td></tr></table></div><div style="background-color: rgba(33, 159, 43, 0.1); padding: 12px; border-radius: 5px; margin: 10px 0; color: inherit;"><h4 style="color: inherit; margin-top: 0;">',
                    .("Clinical Examples"),
                    '</h4><div style="background-color: rgba(255, 255, 255, 0.08); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;"><strong>',
                    .("Example 1: Age and Cancer Survival"),
                    '</strong><p style="margin: 5px 0;">',
                    .("Age HR = 1.03 (95% CI: 1.01-1.05, p=0.001)"),
                    '</p><ul style="margin: 5px 0; padding-left: 20px;"><li>',
                    .("<strong>Interpretation:</strong> Each additional year of age multiplies the hazard by 1.03"),
                    "</li><li>",
                    .("<strong>10-year difference:</strong> 1.03^10 = 1.34 x the hazard for 70 vs 60 years old - a hazard ratio, not a 34% cumulative-risk difference"),
                    "</li><li>",
                    .("Interpret the confidence interval and p-value in light of the study design and the number of tests."),
                    '</li></ul></div><div style="background-color: rgba(153, 33, 170, 0.12); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;"><strong>',
                    .("Example 2: Biomarker Level"),
                    '</strong><p style="margin: 5px 0;">',
                    .("Protein X HR = 0.98 (95% CI: 0.96-0.99, p=0.02)"),
                    '</p><ul style="margin: 5px 0; padding-left: 20px;"><li>',
                    .("Each additional unit of protein X is associated with a 2% lower estimated hazard."),
                    "</li><li>",
                    .("For a 20-unit difference, the estimated hazard ratio is 0.98^20 = 0.67 under log-linearity. This association does not establish a treatment benefit."),
                    '</li></ul></div></div><div style="background-color: rgba(255, 169, 33, 0.14); padding: 10px; border-radius: 5px; margin-top: 10px; border-left: 4px solid #ff9800; color: inherit;"><strong>',
                    .("Important Assumptions:"),
                    '</strong><ul style="margin: 5px 0; padding-left: 20px;"><li>',
                    .("<strong>Linear relationship:</strong> Effect is constant across all values (may not always be true)"),
                    "</li><li>",
                    .("<strong>Proportional hazards:</strong> Relative effect stays constant over time"),
                    "</li><li>",
                    .("<strong>Non-linearity:</strong> If the relationship is not linear, consider a spline or a transformation first; a cut-off discards information"),
                    "</li></ul></div></div>"))

                # Cut-off Point Analysis Explanation
                private$.setExplanationContent("cutoffAnalysisExplanation", paste0(
                    '<div class="explanation-box" style="background-color: rgba(33, 152, 255, 0.07); padding: 15px; border-radius: 8px; margin: 10px 0; color: inherit;"><h3 style="color: inherit; margin-top: 0;">',
                    .("Understanding Cut-off Point Analysis"),
                    '</h3><div style="background-color: rgba(255, 255, 255, 0.08); padding: 12px; border-radius: 5px; margin: 10px 0; color: inherit;"><h4 style="color: inherit; margin-top: 0;">',
                    .("What is Cut-off Point Analysis?"),
                    '</h4><p style="margin: 8px 0;">',
                    .("Cut-off analysis transforms a <strong>continuous variable into lower- and higher-value groups</strong> using a data-derived threshold. The direction of risk must be read from the survival estimates; higher marker values are not automatically higher risk."),
                    '</p><div style="background-color: rgba(33, 184, 255, 0.11); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;">',
                    .("<strong> Goal:</strong> Find the value that creates two groups with the <strong>maximum survival difference</strong>"),
                    '</div></div><div style="background-color: rgba(246, 163, 33, 0.11); padding: 12px; border-radius: 5px; margin: 10px 0; color: inherit;"><h4 style="color: inherit; margin-top: 0;">',
                    .("How It Works"),
                    '</h4><div style="background-color: rgba(255, 255, 255, 0.08); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;"><strong>',
                    .("1. Maximally Selected Rank Statistics Method:"),
                    '</strong><ul style="margin: 5px 0; padding-left: 20px;"><li>',
                    .("Tests every candidate cut-off value (respecting the minimum group size)"),
                    "</li><li>",
                    .("For each cut-off, computes the standardized log-rank statistic"),
                    "</li><li>",
                    .("Selects the cut-off with the largest statistic (biggest difference)"),
                    "</li><li>",
                    .("The cut-off table reports a p-value adjusted for the cut-off search; it remains exploratory, so validate the cut-off in independent data"),
                    '</li></ul></div><table style="width: 100%; border-collapse: collapse; margin: 10px 0;"><tr style="background-color: rgba(255, 202, 33, 0.23); color: inherit;"><th style="padding: 8px; text-align: left; border: 1px solid #ffc107;">',
                    .("Step"),
                    '</th><th style="padding: 8px; text-align: left; border: 1px solid #ffc107;">',
                    .("Process"),
                    '</th><th style="padding: 8px; text-align: left; border: 1px solid #ffc107;">',
                    .("Output"),
                    '</th></tr><tr><td style="padding: 8px; border: 1px solid #ffc107;"><strong>',
                    .("1. Testing"),
                    '</strong></td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("Try multiple cut-offs"),
                    '</td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("Range of log-rank statistics"),
                    '</td></tr><tr style="background-color: rgba(255, 196, 33, 0.07); color: inherit;"><td style="padding: 8px; border: 1px solid #ffc107;"><strong>',
                    .("2. Selection"),
                    '</strong></td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("Find the maximum statistic"),
                    '</td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("Optimal cut-off value"),
                    '</td></tr><tr><td style="padding: 8px; border: 1px solid #ffc107;"><strong>',
                    .("3. Validation"),
                    '</strong></td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("Independent data (the adjusted p-value in the cut-off table does not replace it)"),
                    '</td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("Confirmed or rejected cut-off"),
                    '</td></tr></table></div><div style="background-color: rgba(33, 159, 43, 0.1); padding: 12px; border-radius: 5px; margin: 10px 0; color: inherit;"><h4 style="color: inherit; margin-top: 0;">',
                    .("Clinical Benefits"),
                    '</h4><div style="background-color: rgba(255, 255, 255, 0.08); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;"><strong>',
                    .("Advantages:"),
                    '</strong><ul style="margin: 5px 0; padding-left: 20px;"><li>',
                    .("<strong>Exploratory presentation:</strong> Grouped curves can illustrate a possible non-linear pattern"),
                    "</li><li>",
                    .("<strong>Information loss:</strong> Dichotomising a continuous predictor discards information and can reduce transportability"),
                    "</li><li>",
                    .("<strong>Validation:</strong> A data-derived threshold must be tested in independent data"),
                    "</li><li>",
                    .("<strong>Clinical use:</strong> Treatment or monitoring decisions require evidence beyond this analysis"),
                    '</li></ul></div><div style="background-color: rgba(153, 33, 170, 0.12); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;"><strong>',
                    .("Clinical Example:"),
                    '</strong><p style="margin: 5px 0;">',
                    .("Biomarker X data-derived cut-off = 25.3 ng/mL"),
                    '</p><ul style="margin: 5px 0; padding-left: 20px;"><li>',
                    .("Higher-value group (>25.3): 40% 5-year survival in the development sample"),
                    "</li><li>",
                    .("Lower-value group (\u226425.3): 75% 5-year survival in the development sample"),
                    "</li><li>",
                    .("Interpretation: a hypothesis for external validation, not a monitoring recommendation"),
                    '</li></ul></div></div><div style="background-color: rgba(255, 33, 67, 0.09); padding: 12px; border-radius: 5px; margin: 10px 0; color: inherit;"><h4 style="color: inherit; margin-top: 0;">',
                    .("Important Limitations"),
                    '</h4><ul style="margin: 5px 0; padding-left: 20px;"><li>',
                    .("<strong>Data-dependent:</strong> Optimal cut-off may vary between studies"),
                    "</li><li>",
                    .("<strong>Information loss:</strong> Converting continuous to binary loses precision"),
                    "</li><li>",
                    .("<strong>Validation needed:</strong> Cut-off should be confirmed in independent datasets"),
                    "</li><li>",
                    .("<strong>Population-specific:</strong> May not apply to different populations"),
                    '</li></ul></div><div style="background-color: rgba(255, 169, 33, 0.14); padding: 10px; border-radius: 5px; margin-top: 10px; border-left: 4px solid #ff9800; color: inherit;"><strong>',
                    .("Best Practices:"),
                    '</strong><ul style="margin: 5px 0; padding-left: 20px;"><li>',
                    .("Validate cut-off in independent cohort when possible"),
                    "</li><li>",
                    .("Consider clinical relevance, not just statistical significance"),
                    "</li><li>",
                    .("Report both continuous and cut-off analyses"),
                    "</li><li>",
                    .("Ensure adequate sample size in both groups"),
                    "</li></ul></div></div>"))

                # Multiple Cutoffs Explanation
                private$.setExplanationContent("multipleCutoffsExplanation", paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(255, 202, 33, 0.23); border-left: 4px solid #ffc107; color: inherit;"><h4 style="margin-top: 0; color: inherit;">',
                    .("Understanding Multiple Cut-offs Analysis"),
                    "</h4><p>",
                    .("<strong>Marker-value grouping:</strong> Creates ordered groups from a continuous variable; the survival ordering is estimated from the data rather than assumed by the labels."),
                    "</p><ul><li>",
                    .("<strong>Multiple Cut-offs:</strong> Derives 2-4 candidate cut-points"),
                    "</li><li>",
                    .("<strong>Groups:</strong> Creates ordered marker-value categories for exploratory comparison"),
                    "</li><li>",
                    .("<strong>Method Options:</strong> Quantile-based, tree-based, or minimum p-value approaches"),
                    "</li><li>",
                    .("<strong>Group Validation:</strong> Ensures adequate sample size in each risk group"),
                    "</li></ul><p>",
                    .("<em>Important:</em> Data-derived groups may suggest non-linear patterns but also increase overfitting and multiplicity; report the continuous model and validate cut-offs externally."),
                    "</p></div>"))

                # Person-Time Analysis Explanation
                private$.setExplanationContent("personTimeExplanation", paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 162, 64, 0.19); border-left: 4px solid #28a745; color: inherit;"><h4 style="margin-top: 0; color: inherit;">',
                    .("Understanding Person-Time Analysis"),
                    "</h4><p>",
                    .("<strong>Person-Time:</strong> Accounts for both number of participants and their observation duration."),
                    "</p><ul><li>",
                    .("<strong>Incidence Rate:</strong> Events per person-time unit (e.g., per 100 person-years)"),
                    "</li><li>",
                    .("<strong>Time Intervals:</strong> Analyzes rates across different follow-up periods"),
                    "</li><li>",
                    .("<strong>Rates by interval:</strong> The overall rate and the rate within each time interval"),
                    "</li><li>",
                    .("<strong>Confidence Intervals:</strong> Provide precision estimates for rates"),
                    "</li></ul><p>",
                    .("<em>Clinical use:</em> Essential for comparing event rates when follow-up times vary between groups."),
                    "</p></div>"))

                # RMST Analysis Explanation
                private$.setExplanationContent("rmstExplanation", paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 41, 56, 0.13); border-left: 4px solid #6c757d; color: inherit;"><h4 style="margin-top: 0; color: inherit;">',
                    .("Understanding Restricted Mean Survival Time (RMST)"),
                    "</h4><p>",
                    .("<strong>RMST:</strong> Average survival time up to a specified time horizon (\u03c4)."),
                    "</p><ul><li>",
                    .("<strong>Time-Limited Analysis:</strong> Mean survival within a defined observation period"),
                    "</li><li>",
                    .("<strong>Group Comparison:</strong> Difference in RMST between risk groups"),
                    "</li><li>",
                    .("<strong>Robust Measure:</strong> Less sensitive to tail behavior than median survival"),
                    "</li><li>",
                    .("<strong>Clinical Interpretation:</strong> Direct measure of expected survival time"),
                    "</li></ul><p>",
                    .("<em>When to use:</em> Particularly valuable when median survival cannot be estimated or for time-limited analyses."),
                    "</p></div>"))

                # Residual Diagnostics Explanation
                private$.setExplanationContent("residualDiagnosticsExplanation", paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(255, 202, 33, 0.4); border-left: 4px solid #fdcb6e; color: inherit;"><h4 style="margin-top: 0; color: inherit;">',
                    .("Understanding Cox Model Residual Diagnostics"),
                    "</h4><p>",
                    .("<strong>Model Residuals:</strong> Assess Cox model fit and identify potential issues."),
                    "</p><ul><li>",
                    .("<strong>Martingale Residuals:</strong> Detect functional form problems (should scatter around 0)"),
                    "</li><li>",
                    .("<strong>Deviance residuals.</strong> Transformed martingale residuals help identify observations poorly predicted by the model."),
                    "</li><li>",
                    .("<strong>Score Residuals:</strong> Assess influence of observations on coefficients"),
                    "</li><li>",
                    .("<strong>Schoenfeld Residuals:</strong> Event-time diagnostics for time-varying coefficient patterns; the formal proportional-hazards test is reported separately"),
                    "</li></ul><p>",
                    .("<em>Clinical interpretation:</em> Large residuals may indicate patients with unusual survival patterns requiring further investigation."),
                    "</p></div>"))

                # Log-Log Plot Explanation
                private$.setExplanationContent("loglogPlotExplanation", paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 139, 255, 0.09); border-left: 4px solid #3182ce; color: inherit;"><h4 style="margin-top: 0; color: inherit;">',
                    .("Understanding Log-Log Plots for the Proportional Hazards Assumption"),
                    "</h4><p>",
                    .("<strong>Purpose:</strong> The complementary log-log plot displays log(-log(S(t))) against log(time) for each group and is a visual check of the proportional hazards (PH) assumption underlying Cox regression."),
                    "</p><ul><li>",
                    .("<strong>Parallel curves:</strong> Roughly parallel, non-crossing lines support the PH assumption (an approximately constant hazard ratio over time)."),
                    "</li><li>",
                    .("Clear departures from parallelism may indicate a time-varying hazard ratio. Inspect the uncertainty and numbers at risk before drawing conclusions."),
                    "</li><li>",
                    .("<strong>Constant vertical gap:</strong> The distance between curves approximates the log hazard ratio between groups."),
                    "</li></ul><p>",
                    .("<em>Clinical interpretation:</em> If the curves are clearly non-parallel, consider stratified Cox regression, time-varying effects, or a parametric survival model rather than relying on a single hazard ratio."),
                    "</p></div>"))

                # Survival Plots Explanation
                private$.setExplanationContent("survivalPlotsExplanation", paste0(
                    '<div class="explanation-box" style="background-color: rgba(33, 152, 255, 0.07); padding: 15px; border-radius: 8px; margin: 10px 0; color: inherit;"><h3 style="color: inherit; margin-top: 0;">',
                    .("Understanding Survival Curves for Continuous Variables"),
                    '</h3><div style="background-color: rgba(255, 255, 255, 0.08); padding: 12px; border-radius: 5px; margin: 10px 0; color: inherit;"><h4 style="color: inherit; margin-top: 0;">',
                    .("Survival Curves with Cut-offs"),
                    '</h4><p style="margin: 8px 0;">',
                    .("When analyzing continuous variables, survival plots show <strong>separate curves for lower and higher marker-value groups</strong> based on a data-derived cut-off."),
                    '</p><div style="background-color: rgba(33, 184, 255, 0.11); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;"><strong>',
                    .("How to Read the Plot:"),
                    '</strong><ul style="margin: 5px 0; padding-left: 20px;"><li>',
                    .("<strong>Two curves:</strong> Higher marker values (above cut-off) vs lower marker values (at or below cut-off)"),
                    "</li><li>",
                    .("The vertical gap estimates an absolute difference in survival probabilities at that time. Selecting the split on these data can exaggerate the gap."),
                    "</li><li>",
                    .("<strong>P-value:</strong> Not shown on curves from a data-derived cut-off, because a p-value after a cut-off search is not a valid test. Use the adjusted p in the cut-off table."),
                    "</li><li>",
                    .("<strong>Risk tables:</strong> Show number of patients at each time point"),
                    '</li></ul></div></div><div style="background-color: rgba(246, 163, 33, 0.11); padding: 12px; border-radius: 5px; margin: 10px 0; color: inherit;"><h4 style="color: inherit; margin-top: 0;">',
                    .("Curve Interpretation Patterns"),
                    '</h4><table style="width: 100%; border-collapse: collapse; margin: 10px 0;"><tr style="background-color: rgba(255, 202, 33, 0.23); color: inherit;"><th style="padding: 8px; text-align: left; border: 1px solid #ffc107;">',
                    .("Pattern"),
                    '</th><th style="padding: 8px; text-align: left; border: 1px solid #ffc107;">',
                    .("Clinical Meaning"),
                    '</th></tr><tr><td style="padding: 8px; border: 1px solid #ffc107;"><strong>',
                    .("Wide separation early"),
                    '</strong></td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("Compare early estimates, confidence intervals and numbers at risk."),
                    '</td></tr><tr style="background-color: rgba(255, 196, 33, 0.07); color: inherit;"><td style="padding: 8px; border: 1px solid #ffc107;"><strong>',
                    .("Curves converge later"),
                    '</strong></td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("The absolute gap can narrow even with a constant hazard ratio."),
                    '</td></tr><tr><td style="padding: 8px; border: 1px solid #ffc107;"><strong>',
                    .("Parallel curves"),
                    '</strong></td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("Ordinary survival curves cannot establish proportional hazards. Inspect the log-log plot and Schoenfeld residuals."),
                    '</td></tr><tr style="background-color: rgba(255, 196, 33, 0.07); color: inherit;"><td style="padding: 8px; border: 1px solid #ffc107;"><strong>',
                    .("Crossing curves"),
                    '</strong></td><td style="padding: 8px; border: 1px solid #ffc107;">',
                    .("Investigate possible time-varying effects and uncertainty from sparse risk sets."),
                    '</td></tr></table></div><div style="background-color: rgba(33, 159, 43, 0.1); padding: 12px; border-radius: 5px; margin: 10px 0; color: inherit;"><h4 style="color: inherit; margin-top: 0;">',
                    .("Clinical Application Tips"),
                    '</h4><div style="background-color: rgba(255, 255, 255, 0.08); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;"><strong>',
                    .("Risk Stratification:"),
                    '</strong><ul style="margin: 5px 0; padding-left: 20px;"><li>',
                    .("Use the curves and estimates to determine which marker-value group had the higher observed event rate"),
                    "</li><li>",
                    .("Do not infer treatment benefit or causality from prognostic separation"),
                    "</li><li>",
                    .("Consider clinical context, not just statistical significance"),
                    '</li></ul></div><div style="background-color: rgba(153, 33, 170, 0.12); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;"><strong>',
                    .("Biomarker Validation:"),
                    '</strong><p style="margin: 5px 0;">',
                    .("Strong separation, even with a small p-value, is exploratory after data-driven cut-off selection and does not establish clinical utility. Before clinical use, evaluate:"),
                    '</p><ul style="margin: 5px 0; padding-left: 20px;"><li>',
                    .("Independent external validation of the cut-off and effect size"),
                    "</li><li>",
                    .("Calibration, discrimination, and incremental value beyond established predictors"),
                    "</li><li>",
                    .("Clinical consequences and decision-impact studies"),
                    '</li></ul></div></div><div style="background-color: rgba(255, 169, 33, 0.14); padding: 10px; border-radius: 5px; margin-top: 10px; border-left: 4px solid #ff9800; color: inherit;"><strong>',
                    .("Important Considerations:"),
                    '</strong><ul style="margin: 5px 0; padding-left: 20px;"><li>',
                    .("<strong>Cut-off validation:</strong> Confirm cut-off value in independent dataset"),
                    "</li><li>",
                    .("<strong>Clinical relevance:</strong> Ensure the difference is clinically meaningful"),
                    "</li><li>",
                    .("<strong>Sample size:</strong> Both groups should have adequate numbers for reliable estimates"),
                    "</li><li>",
                    .("<strong>Follow-up:</strong> Longer follow-up provides more reliable late-time estimates"),
                    "</li></ul></div></div>"))
            },

            # === EXTRACTED HELPER METHODS FOR MAINTAINABILITY ===

            # Helper function to safely set explanation content
            .setExplanationContent = function(result_name, content) {
                tryCatch({
                    self$results[[result_name]]$setContent(content)
                    if (identical(result_name, "residualDiagnosticsExplanation"))
                        self$results[[result_name]]$setVisible(
                            isTRUE(self$options$showExplanations) &&
                            isTRUE(self$options$residual_diagnostics))
                }, error = function(e) {
                    # Silently ignore if result does not exist
                })
            },

            # Input validation helper - prevents common data issues
            .validateInputs = function(data, time_var, outcome_var, contexpl_var) {
                if (is.null(data) || nrow(data) == 0) {
                    return(FALSE)
                }

                if (any(is.na(data[[time_var]]))) {
                    n_missing <- sum(is.na(data[[time_var]]))
                    private$.addHtmlMessage(
                        type = "error",
                        title = .("Invalid Survival Time"),
                        message = sprintf(.("Survival time contains %d missing (NA) value(s) after data cleaning. Every observation must have a valid finite follow-up time. Analysis was halted. Check the time variable (and the date inputs if time is calculated from dates)."), n_missing)
                    )
                    return(FALSE)
                }

                if (any(!is.finite(data[[time_var]]))) {
                    n_invalid <- sum(!is.finite(data[[time_var]]))
                    private$.addHtmlMessage(
                        type = "error",
                        title = .("Non-Finite Survival Time"),
                        message = sprintf(.("Survival time contains %d infinite or non-numeric value(s). Analysis was halted. Correct the elapsed-time variable or date inputs."), n_invalid)
                    )
                    return(FALSE)
                }

                if (any(data[[time_var]] < 0, na.rm = TRUE)) {
                    n_invalid <- sum(data[[time_var]] < 0, na.rm = TRUE)
                    private$.addHtmlMessage(
                        type = "error",
                        title = .("Negative Survival Time"),
                        message = sprintf(.("Survival time contains %d negative value(s). Follow-up time cannot be negative. Zero-time observations are retained because right-censored survival methods permit them."), n_invalid)
                    )
                    return(FALSE)
                }

                if (!any(data[[time_var]] > 0, na.rm = TRUE)) {
                    private$.addHtmlMessage(
                        type = "error",
                        title = .("No Positive Follow-up"),
                        message = .("At least one observation must have positive follow-up time. Zero-time observations may be retained, but an all-zero time variable cannot support survival estimation.")
                    )
                    return(FALSE)
                }

                if (any(is.na(data[[outcome_var]]))) {
                    n_missing <- sum(is.na(data[[outcome_var]]))
                    private$.addHtmlMessage(
                        type = "error",
                        title = .("Invalid Outcome"),
                        message = sprintf(.("Outcome/event indicator contains %d missing (NA) value(s) after data cleaning. Every observation must be classified as an event or as censored. Analysis was halted. Check the outcome variable and the selected event level."), n_missing)
                    )
                    return(FALSE)
                }

                if (!is.null(contexpl_var) && any(is.na(data[[contexpl_var]]))) {
                    n_missing <- sum(is.na(data[[contexpl_var]]))
                    pct_missing <- 100 * n_missing / nrow(data)
                    private$.addHtmlMessage(
                        type = "warning",
                        title = .("Missing Values in Explanatory Variable"),
                        message = sprintf(.("Variable \"%s\" has %d missing values (%.1f%%). These observations will be excluded from analysis. Consider investigating the pattern of missingness and whether imputation is appropriate."), contexpl_var, n_missing, pct_missing)
                    )
                }

                if (!is.null(contexpl_var) && any(!is.finite(data[[contexpl_var]]))) {
                    n_invalid <- sum(!is.finite(data[[contexpl_var]]))
                    private$.addHtmlMessage(
                        type = "error",
                        title = .("Non-Finite Continuous Variable"),
                        message = sprintf(.("The continuous explanatory variable contains %d infinite or non-numeric value(s). Analysis was halted."), n_invalid)
                    )
                    return(FALSE)
                }

                # Check for sufficient sample size
                if (nrow(data) < 20) {
                    private$.addHtmlMessage(
                        type = "strongWarning",
                        title = .("Very Small Sample"),
                        message = sprintf(.("Sample size (n=%d) is very small for survival analysis. Statistical inference is highly unreliable. Results should be considered exploratory only. Collect more data before drawing conclusions."), nrow(data))
                    )
                }

                return(TRUE)
            },

            # Large-data warning
            .checkMemoryUsage = function(data, warn_threshold = 50000) {
                n_rows <- nrow(data)

                if (n_rows > warn_threshold) {
                    private$.addHtmlMessage(
                        type = "info",
                        title = .("Large dataset detected"),
                        message = sprintf(
                            .("Dataset contains %d rows. Analysis may take longer than usual, especially with data-driven cut-off searches and diagnostic plots."),
                            n_rows
                        )
                    )
                }

                return(n_rows)
            },

            # Configurable checkpoint frequency for responsiveness
            .performCheckpoint = function(iteration, frequency = 5) {
                if (iteration %% frequency == 0) {
                    private$.checkpoint(FALSE)
                }
            },

            # Enhanced survival time points parsing with flexible options
            .parseSurvivalTimePoints = function(cutp_string, default_points = c(12, 36, 60), quiet = FALSE) {
                normalized <- if (is.null(cutp_string)) {
                    ""
                } else {
                    tolower(gsub("[[:space:]]+", "", cutp_string))
                }

                # Blank or "default" select the unit-aware 1-, 3- and 5-year points.
                # The factory text "12, 36, 60" is used as typed, as in Survival,
                # Single Arm and Multivariable Survival; .factoryPointsNote() says so.
                if (normalized %in% c("", "default")) {
                    return(default_points)
                }

                # Parse comma- or whitespace-separated values.
                #
                # The pattern was "[,\\\\s]+", i.e. the regex [,\s]+ -- comma, literal
                # BACKSLASH, or the letter "s". Whitespace was therefore not a
                # separator, so "6 12 24" parsed to NA and fell back to the defaults
                # while the table went on claiming to show the requested points. The
                # sibling parser in .personTimeAnalysis already uses [,\s]+.
                time_points <- tryCatch({
                    suppressWarnings(as.numeric(unlist(strsplit(trimws(cutp_string), "[,[:space:]]+"))))
                }, error = function(e) NA_real_)

                # This parser runs for several tables; show each warning once.
                warn_once <- function(title, message) {
                    if (!quiet && !isTRUE(grepl(htmltools::htmlEscape(title), self$results$warnings$content, fixed = TRUE)))
                        private$.addHtmlMessage("warning", title, message)
                }

                # Remove invalid values
                valid <- is.finite(time_points) & time_points > 0
                n_dropped <- sum(!valid)
                time_points <- time_points[valid]

                if (length(time_points) == 0) {
                    # Silently substituting defaults let the table label itself with
                    # times the user never asked for.
                    warn_once(
                        .("Survival time points not understood"),
                        sprintf(.("'%s' could not be read as a list of time points. Default points (%s) are shown instead. Enter positive numbers separated by commas."),
                                cutp_string, paste(default_points, collapse = ", ")))
                    return(default_points)
                }
                # A negative, zero or non-numeric entry used to vanish without a word.
                if (n_dropped > 0)
                    warn_once(
                        .("Some survival time points were ignored"),
                        sprintf(.("%d of the entries in '%s' were not positive numbers and were ignored. Survival is shown at: %s."),
                                n_dropped, cutp_string, paste(sort(unique(time_points)), collapse = ", ")))

                # Sort and return unique values
                return(sort(unique(time_points)))
            },

            # Flexible interval calculation with configurable multiplier
            .calculateTimeIntervals = function(time_var, max_multiplier = 1.1) {
                max_time <- max(time_var, na.rm = TRUE)
                return(max_time * max_multiplier)
            }
        ), # End of private list
        public = list(
        #' @description Initialize safely when the supplied data has no selected variables.
        #' @param noThrow Whether initialization errors are stored in the results.
        init = function(noThrow = FALSE) {
            if (!is.null(private$.data) && length(self$options$varsRequired) == 0L) {
                private$.data <- data.frame()
            }
            super$init(noThrow = noThrow)
        },
            #' @description
            #' Generate R source code for survivalcont analysis
            #' @return Character string with R syntax for reproducible analysis
            asSource = function() {
                has_time <- if (isTRUE(self$options$tint)) {
                    !is.null(self$options$dxdate) && !is.null(self$options$fudate)
                } else {
                    !is.null(self$options$elapsedtime)
                }
                outcome <- self$options$outcome

                if (!has_time || is.null(outcome))
                    return('')

                # Build the argument list in option-declaration order.
                #
                # This used to emit elapsedtime and outcome by hand AND then append
                # private$.asArgs(), which emits every option -- so both appeared
                # twice and the snippet failed with 'formal argument "elapsedtime"
                # matched by multiple actual arguments'. The manual escaping was also
                # wrong: it wrapped the name in backticks INSIDE a quoted string
                # ("`My Var`") and did nothing for names containing " or \.
                #
                # Every variable-name option is now emitted once, as a deparse()'d
                # string literal -- valid, fully escaped R for any column name.
                # Detecting by CLASS means variable options added later are handled
                # automatically. Matches condsurvival/finegray and siblings.
                declared <- names(formals(survivalcont))
                args <- character(0)
                for (option in private$.options$options) {
                    if (option$name == "data" || !option$name %in% declared)
                        next
                    if (inherits(option, "OptionVariable") || inherits(option, "OptionVariables")) {
                        val <- option$value
                        if (!is.null(val) && length(val) > 0 &&
                            is.character(val) && !anyNA(val) && !is.list(val))
                            args <- c(args, paste0(
                                option$name, " = ",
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

                paste0(pkg_name, '::survivalcont(\n    data = data,\n    ',
                       paste(args, collapse = ",\n    "), ')')
            }
        ) # End of public list
    )
}
