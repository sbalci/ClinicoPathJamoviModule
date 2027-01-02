#' @title Comprehensive Survival Analysis
#' 
#' @description
#' Performs comprehensive univariate and stratified survival analysis comparing survival between groups.
#' This analysis calculates person-time follow-up for each group and uses this to derive accurate
#' survival estimates and incidence rates that account for varying follow-up durations across groups.
#' The Cox proportional hazards model incorporates person-time by modeling the hazard function,
#' which represents the instantaneous event rate per unit of person-time.
#' 
#' **Key Features:**
#' - Kaplan-Meier survival curves with multiple plot types
#' - Cox proportional hazards regression (univariate and stratified)
#' - Median survival time with confidence intervals
#' - Restricted Mean Survival Time (RMST) analysis
#' - Person-time analysis with incidence rates
#' - Competing risks and cause-specific survival
#' - Landmark analysis for conditional survival
#' - Proportional hazards assumption testing
#' - Model residual diagnostics
#' - Pairwise group comparisons with multiple testing correction
#' 
#' **Statistical Methods:**
#' - Kaplan-Meier estimator for survival probabilities
#' - Log-rank test for group comparisons
#' - Cox proportional hazards model for risk assessment
#' - Competing risks analysis using cumulative incidence functions
#' - RMST for robust survival comparisons
#' 
#' **Visualization Options:**
#' - Standard survival curves
#' - Cumulative events and hazard plots
#' - KMunicate-style plots for publication
#' - Log-log plots for proportional hazards assessment
#' - Residual diagnostic plots
#' 
#' @param data The data as a data frame
#' @param elapsedtime Numeric variable containing survival time (time to event or censoring)
#' @param tint Logical. Use dates to calculate survival time from diagnosis and follow-up dates
#' @param dxdate Date variable for diagnosis date (when tint = TRUE)
#' @param fudate Date variable for follow-up/event date (when tint = TRUE)
#' @param explanatory Factor variable for group comparisons (e.g., treatment groups, risk categories)
#' @param outcome Event indicator variable (binary: 0=censored, 1=event) or factor for multi-state outcomes
#' @param outcomeLevel Event level when using factor outcome variable
#' @param dod Dead of disease level (for competing risks analysis)
#' @param dooc Dead of other causes level (for competing risks analysis)
#' @param awd Alive with disease level (for competing risks analysis)
#' @param awod Alive without disease level (for competing risks analysis)
#' @param analysistype Type of survival analysis: "overall", "cause", "dfs"
#'   (disease-free: Alive with Disease counts as an event), or "compete"
#' @param cutp Time points for survival probability estimation (comma-separated)
#' @param timetypedata Date format in data: "ymd", "dmy", "mdy", etc.
#' @param timetypeoutput Time unit for output: "days", "weeks", "months", "years"
#' @param uselandmark Logical. Perform landmark analysis
#' @param landmark Landmark time point for conditional survival analysis
#' @param pw Logical. Perform pairwise group comparisons
#' @param padjustmethod Multiple testing correction method for pairwise comparisons
#' @param ph_cox Logical. Test proportional hazards assumption
#' @param stratified_cox Logical. Use stratified Cox regression
#' @param strata_variable Variable for Cox model stratification
#' @param combinedText Logical. Also show each hazard ratio with its interval and p-value as one text column
#' @param rmst_analysis Logical. Calculate Restricted Mean Survival Time
#' @param rmst_tau Time horizon for RMST calculation (uses 75th percentile if NULL)
#' @param residual_diagnostics Logical. Calculate and display model residuals
#' @param export_survival_data Logical. Export survival estimates for external analysis
#' @param person_time Logical. Calculate person-time metrics and incidence rates
#' @param time_intervals Time intervals for stratified person-time analysis
#' @param rate_multiplier Multiplier for incidence rates (e.g., 100 for per 100 person-years)
#' @param sc Logical. Display survival curve plot
#' @param ce Logical. Display cumulative events plot
#' @param ch Logical. Display cumulative hazard plot
#' @param kmunicate Logical. Display KMunicate-style plot
#' @param loglog Logical. Display log-log plot for proportional hazards assessment
#' @param endplot Maximum time for plot x-axis
#' @param ybegin_plot Minimum value for plot y-axis
#' @param yend_plot Maximum value for plot y-axis
#' @param byplot Time interval for plot axis breaks
#' @param multievent Logical. Use multiple event levels for competing risks
#' @param ci95 Logical. Display 95% confidence intervals on plots
#' @param risktable Logical. Display risk table below survival curves
#' @param censored Logical. Display censoring marks on survival curves
#' @param pplot Logical. Display p-value on plots
#' @param medianline Type of median survival line: "none", "h", "v", "hv"
#' 
#' @return A comprehensive results object containing survival analysis outputs
#' 
#' @details
#' **Analysis Types:**
#' - **Overall Survival**: Time from study entry to death from any cause
#' - **Cause-Specific Survival**: Time to death from specific cause (censoring other deaths)
#' - **Competing Risks**: Accounts for multiple types of events that prevent observation of the primary outcome
#' 
#' **Person-Time Analysis:**
#' Calculates incidence rates accounting for varying follow-up times. Particularly useful for:
#' - Studies with differential loss to follow-up
#' - Comparison of event rates across populations
#' - Assessment of time-varying risk
#' 
#' **Restricted Mean Survival Time (RMST):**
#' Alternative to median survival when survival curves don't reach 50% or for comparing
#' survival over a specific time horizon. Represents the area under the survival curve
#' up to a specified time point.
#' 
#' **Model Diagnostics:**
#' - Proportional hazards assumption testing using Schoenfeld residuals
#' - Martingale and deviance residuals for outlier detection
#' - Log-log plots for visual assessment of proportional hazards
#' 
#' @examples
#' \donttest{
#' # Basic survival analysis using the bundled histopathology dataset
#' data("histopathology", package = "jsurvival")
#'
#' # Standard survival analysis with median and 1-, 3-, and 5-year survival
#' survival_result <- survival(
#'   data = histopathology,
#'   elapsedtime = "OverallTime",
#'   outcome = "Outcome",
#'   outcomeLevel = "1",
#'   dod = NULL,
#'   dooc = NULL,
#'   awd = NULL,
#'   awod = NULL,
#'   explanatory = "Grade",
#'   timetypeoutput = "months",
#'   cutp = "12, 36, 60",
#'   sc = TRUE,
#'   pw = TRUE
#' )
#'
#' # Survival analysis with person-time incidence rates
#' survival_with_pt <- survival(
#'   data = histopathology,
#'   elapsedtime = "OverallTime",
#'   outcome = "Outcome",
#'   outcomeLevel = "1",
#'   dod = NULL,
#'   dooc = NULL,
#'   awd = NULL,
#'   awod = NULL,
#'   explanatory = "LVI",
#'   person_time = TRUE,
#'   time_intervals = "12, 36, 60",
#'   rate_multiplier = 100
#' )
#'
#' # RMST analysis when proportional hazards may not hold
#' rmst_analysis <- survival(
#'   data = histopathology,
#'   elapsedtime = "OverallTime",
#'   outcome = "Outcome",
#'   outcomeLevel = "1",
#'   dod = NULL,
#'   dooc = NULL,
#'   awd = NULL,
#'   awod = NULL,
#'   explanatory = "LVI",
#'   rmst_analysis = TRUE,
#'   rmst_tau = 36
#' )
#'
#' # Competing risks analysis using the bundled histopathology dataset
#' competing_risks <- survival(
#'   data = histopathology,
#'   elapsedtime = "OverallTime",
#'   outcome = "Outcome2",
#'   outcomeLevel = NULL,
#'   multievent = TRUE,
#'   dod = "DOD",
#'   dooc = "DOOC",
#'   awd = "AWD",
#'   awod = "AWOD",
#'   analysistype = "compete",
#'   explanatory = "Grade"
#' )
#'
#' # Landmark analysis for conditional survival
#' landmark_survival <- survival(
#'   data = histopathology,
#'   elapsedtime = "OverallTime",
#'   outcome = "Outcome",
#'   outcomeLevel = "1",
#'   dod = NULL,
#'   dooc = NULL,
#'   awd = NULL,
#'   awod = NULL,
#'   explanatory = "Grade",
#'   uselandmark = TRUE,
#'   landmark = 12
#' )
#'
#' # Date-based survival calculation
#' date_survival <- survival(
#'   data = histopathology,
#'   tint = TRUE,
#'   dxdate = "SurgeryDate",
#'   fudate = "LastFollowUpDate",
#'   timetypedata = "ymd",
#'   timetypeoutput = "months",
#'   outcome = "Outcome",
#'   outcomeLevel = "1",
#'   dod = NULL,
#'   dooc = NULL,
#'   awd = NULL,
#'   awod = NULL,
#'   explanatory = "LVI"
#' )
#' }
#' 
#' @references
#' Klein JP, Moeschberger ML (2003). Survival Analysis: Techniques for Censored and Truncated Data. Springer.
#' 
#' Therneau TM, Grambsch PM (2000). Modeling Survival Data: Extending the Cox Model. Springer.
#' 
#' Royston P, Parmar MK (2013). Restricted mean survival time: an alternative to the hazard ratio for the design and analysis of randomized trials with a time-to-event outcome. BMC Medical Research Methodology 13:152.
#' 
#' @importFrom R6 R6Class
#' @importFrom survival Surv
#' @importFrom ggplot2 ggplot aes geom_line geom_point labs theme
#' @importFrom flexsurv flexsurvreg flexsurvspline
#' @noRd
NULL

# Note: `.escapeVariableNames` lives in R/utils-formula.R as the canonical
# definition. It was in R/utils.R until 2026-09-06, when commit 0247c20f split
# the formula helpers out; it was dropped in that move and restored on
# 2026-09-07. See tests/testthat/test-escape-variable-names.R.

# Helper function to restore original variable names in finalfit output tables
.restoreOriginalNamesInSurvivalTable <- function(table_data, name_mapping) {
    if (is.null(table_data) || nrow(table_data) == 0 || is.null(name_mapping)) {
        return(table_data)
    }
    
    # Restore names in the first column (which typically contains variable names)
    if (ncol(table_data) > 0) {
        first_col <- table_data[[1]]
        
        # For each cell in the first column, try to restore original name
        for (j in seq_along(first_col)) {
            cell_value <- first_col[j]
            if (!is.na(cell_value) && cell_value %in% names(name_mapping)) {
                table_data[j, 1] <- name_mapping[cell_value]
            }
        }
    }
    
    return(table_data)
}

# Helper function to get display name for variables (original name or fallback)
.survivalDisplayName <- function(var_name, name_mapping) {
    if (is.null(name_mapping) || is.null(var_name) || length(var_name) == 0) {
        return(as.character(var_name))
    }
    # name_mapping is cleaned name -> original name. Callers pass either form; an
    # original name is not a key, and `[` returns NA there (which %||% does not catch).
    display <- unname(name_mapping[var_name])
    ifelse(is.na(display), as.character(var_name), display)
}

#' Survival Analysis backend
#'
#' Backend R6 class for the jamovi `survival` analysis: Kaplan-Meier estimates,
#' median survival, Cox regression, restricted mean survival time, person-time
#' incidence rates, age adjustment and parametric survival models.
#'
#' @importFrom R6 R6Class
#' @keywords internal
#' @return An \code{R6} class generator object for the \code{survivalClass} backend; used internally by the jamovi analysis wrapper and not called directly.
survivalClass <- if (requireNamespace('jmvcore'))
    R6::R6Class(
        "survivalClass",
        inherit = survivalBase,
    public = list(
        #' @description Initialize safely when the supplied data has no selected variables.
        #' @param noThrow Whether initialization errors are stored in the results.
        init = function(noThrow = FALSE) {
            if (!is.null(private$.data) && length(self$options$varsRequired) == 0L) {
                private$.data <- data.frame()
            }
            super$init(noThrow = noThrow)
        }
    ),
        private = list(
            .sourcifyOption = function(option) {
                if (!option$name %in% names(formals(survival)))
                    return("")
                if (identical(option$name, "data"))
                    return(super$.sourcifyOption(option))
                value <- option$value
                unset <- is.null(value) || length(value) == 0 ||
                    (is.character(value) && length(value) == 1L && (is.na(value) || !nzchar(value)))
                # A Level option has no default, so the wrapper requires it: an unset one
                # must still appear, as NULL, or the copied call fails "argument missing".
                if (unset && identical(formals(survival)[[option$name]], quote(expr = )))
                    return(paste0(option$name, " = NULL"))
                if (is.null(value) || length(value) == 0)
                    return("")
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
            .parametric_model = NULL,
            .parametric_model_name = NULL,
            .parametric_results = NULL,
            .cachedGetData = NULL,
            # Result of .defineEventIndicator(), kept so .run() can render the
            # recode disclosure without redoing the work.
            .eventRecode = NULL,
            .coxNarrativeData = NULL,
            .cifTailRows = integer(),
            .cifTailSummary = function(group) {
                .fmt(.("In the {group} group, cumulative incidence first reached 50% at the final observation. The median is withheld because this crossing depends on a single event."), group = group)
            },
            .coxNonEstLevels = NULL,
            # TRUE until .startResults() has run: messages are held back, because a refused
            # run must not show its warnings over the previous results.
            .checking = FALSE,
            .noticeList = list(),
            # TRUE below 10 events: descriptive output runs, models suppressed.
            .lowEventCount = FALSE,
            # TRUE only once the bootstrap table holds results; the REMARK panel
            # reports what ran, not what was requested.
            .bootstrapRan = FALSE,
            # Number of distinct values when .cleandata() had to coerce a numeric
            # explanatory to a factor (finalfit's own < 5 rule); NULL otherwise.
            .explanatoryCoercedLevels = NULL,

            # Plot window in the output time unit: the factory 60 / 12 mean five years / one year
            # (.plotWindow() in utils-survivaldata.R), any other value is used as entered.
            .plotEndTime = function() .plotWindow(self$options$endplot, self$options$byplot, self$options$timetypeoutput)$end,
            .plotBy = function() .plotWindow(self$options$endplot, self$options$byplot, self$options$timetypeoutput)$by,

            # Messages are native notices, see utils-native-notices.R.
            # During the checks they are only collected; afterwards each one is drawn at once, so an early
            # return loses nothing.
            .addNotice = function(type, title, content) {
                private$.noticeList <- c(private$.noticeList,
                                         list(list(type = type, title = title, content = content)))
                # render-state: .checking - FALSE outside .run(), so a plot redrawn from a saved file never holds
                if (!private$.checking) .renderNativeNotices(self, private$.noticeList)
            },

            # After a landmark every reported time is measured FROM the landmark.
            # The wording matches survivalcont, so the same note reads the same.
            .timeAxisLabel = function(log_time = FALSE) {
                from_landmark <- isTRUE(self$options$uselandmark) &&
                    isTRUE(jmvcore::toNumeric(self$options$landmark) > 0)
                label <- if (log_time) {
                    if (from_landmark) .("log(Time) ({unit}) from landmark") else .("log(Time) ({unit})")
                } else {
                    if (from_landmark) .("Time ({unit}) from landmark") else .("Time ({unit})")
                }
                .pasteT(label, unit = .timeUnitWord(self$options$timetypeoutput))
            },

            .landmarkNote = function(tbl, results) {
                offset <- results$landmark_offset
                tbl$setNote("landmark", if (!is.null(offset) && is.finite(offset) && offset > 0)
                    .fmt(.("Times are measured from the landmark at {offset} {unit}, not from diagnosis; add {offset} to express a time as time from diagnosis."), offset = round(offset, 2), unit = .timeUnitWord(self$options$timetypeoutput)))
                invisible(NULL)
            },

            # The suffix for sentences that leave the report on their own.
            .droppedLevelsNote = function(kept, name, tables = c("medianTable", "coxTable")) {
                dropped <- kept$dropped[[name]]
                msg <- if (length(dropped) > 0) {
                    remaining <- kept$new_reference[[name]]
                    paste(c(
                        .fmt(.("No patients remain in level(s) {levels} of {var} after exclusions, so they were dropped."),
                             levels = .rocLabel(paste(dropped, collapse = ", "), note = TRUE),
                             var = .rocLabel(self$options$explanatory, note = TRUE)),
                        if (isTRUE(kept$reference_changed[[name]]) && !is.na(remaining))
                            .fmt(.("Hazard ratios are now relative to {level}."),
                                 level = .rocLabel(remaining, note = TRUE))),
                        collapse = " ")
                }
                for (tb in tables)
                    self$results[[tb]]$setNote("dropped_levels", msg)
            },

            .landmarkSuffix = function() {
                if (!isTRUE(self$options$uselandmark) ||
                    !isTRUE(jmvcore::toNumeric(self$options$landmark) > 0))
                    return("")
                paste0(" ", .fmt(.("Among patients event-free at the landmark of {offset} {unit}, with time measured from the landmark."),
                                 offset = jmvcore::toNumeric(self$options$landmark),
                                 unit = .timeUnitWord(self$options$timetypeoutput)))
            },

            # Unified survival formula builder - always escapes variable names
            # Original row indices for a cleaned frame.
            #
            # Keep source positions separate from the row IDs used by Output columns.
            .originalRowIndex = function(mydata) {
                if (is.null(mydata[["source_row_index"]]))
                    stop(.("Original row positions are unavailable."))
                as.integer(mydata[["source_row_index"]])
            }
            ,
            .normalizeFactorMissing = function(x) {
                if (is.factor(x) && anyNA(levels(x))) {
                    old_levels <- levels(x)
                    values <- attr(x, "values", exact = TRUE)
                    levels(x) <- old_levels
                    if (!is.null(values) && length(values) == length(old_levels))
                        attr(x, "values") <- values[!is.na(old_levels)]
                }
                x
            }
            ,
            .sourceColumn = function(name) {
                private$.normalizeFactorMissing(self$data[[name]])
            }
            ,
            # A raw name such as "group" can replace the cleaned column for
            # a different input "Group". Give optional terms their own keys,
            # retaining original names for presentation only.
            .modelColumn = function(mydata, label, key, continuous = FALSE) {
                key <- tail(make.unique(c(names(mydata), key)), 1L)
                values <- private$.sourceColumn(label)
                if (continuous) values <- jmvcore::toNumeric(values)
                mydata[[key]] <- values[private$.originalRowIndex(mydata)]
                mydata <- mydata[!is.na(mydata[[key]]), , drop = FALSE]
                list(data = mydata, key = key, label = label)
            },
            # Cox refits must use the requested strata or stop.
            .coxStrata = function(mydata, myfactor, table_name) {
                if (!isTRUE(self$options$stratified_cox))
                    return(list(data = mydata, key = NULL, label = NULL))

                table <- self$results[[table_name]]
                label <- self$options$strata_variable
                if (is.null(label) || identical(label, "")) {
                    table$setNote("strata_required",
                        .("Stratified Cox regression was requested, but no stratification variable was selected. The Cox model was not fitted."))
                    return(NULL)
                }
                if (identical(label, self$options$explanatory)) {
                    table$setNote("strata_required",
                        .("The stratification variable is the explanatory variable itself, so no hazard ratio can be estimated for it. Select another stratification variable."))
                    return(NULL)
                }
                if (!label %in% names(self$data)) {
                    table$setNote("strata_not_found",
                        .("Select an available stratification variable to fit this model."))
                    return(NULL)
                }

                column <- private$.modelColumn(mydata, label, ".cox_stratum")
                if (length(unique(column$data[[column$key]])) < 2L) {
                    table$setNote("constant_strata",
                        .("The selected stratification variable has fewer than two observed levels. The Cox model was not fitted."))
                    return(NULL)
                }
                kept <- .dropEmptyLevels(column$data, c(myfactor, column$key))
                if (length(kept$dropped[[myfactor]]) > 0)
                    private$.droppedLevelsNote(kept, myfactor, table_name)
                column$data <- kept$data
                column
            },
            .buildSurvFormula = function(time_var, outcome_var, group_var = NULL, ns_prefix = TRUE) {
                esc_time <- .escapeVariableNames(time_var)
                esc_outcome <- .escapeVariableNames(outcome_var)
                surv_fn <- if (ns_prefix) "survival::Surv" else "Surv"
                lhs <- paste0(surv_fn, "(", esc_time, ", ", esc_outcome, ")")
                if (is.null(group_var)) {
                    return(lhs)
                }
                esc_group <- .escapeVariableNames(group_var)
                paste(lhs, "~", esc_group)
            },

            # calibrationTable and
            # parametricModelComparison have a fixed row set, so .init() scaffolds the rows and
            # .run() fills them with setRow()
            .calibrationMetricLabels = function(t = "...") {
                c(slope = .("Calibration slope"),
                  meancal = .fmt(.("Mean calibration (observed - predicted at t = {t})"), t = t),
                  mae = .("Mean absolute difference across risk groups"),
                  cindex = .("C-index (Discrimination)"))
            },
            .parametricComparisonDists = function() {
                c("exp", "weibull", "lnorm", "llogis", "gamma", "gengamma", "gompertz")
            },

            # Levels of the explanatory variable in the order every table uses; NULL when it is not a
            # factor, because .init() sees no rows and cannot know its values.
            .explanatoryLevels = function() {
                name <- self$options$explanatory
                if (is.null(name) || !name %in% names(self$data)) return(NULL)
                levels(private$.sourceColumn(name))
            },

            # The rows of a table as c(key = label), from the options and the groups alone.
            .personTimeRows = function(groups, bounds, last = NULL) {
                starts <- c(0, bounds)
                ends <- c(paste0("-", bounds), if (is.null(last)) "+" else paste0("-", .fmtTimeLabel(last)))
                c(overall = if (isTRUE(self$options$uselandmark)) .("Overall (from landmark)") else .("Overall (0-max)"),
                  if (length(groups)) stats::setNames(
                      .pasteT(.("Group: {group}"), group = .rocLabel(groups, note = FALSE)), paste0("group:", groups)),
                  if (length(bounds)) stats::setNames(
                      paste0(starts, ends), paste0("from:", starts)))
            },
            .intervalBounds = function() {
                bounds <- suppressWarnings(as.numeric(private$.intervalsTyped()))
                sort(unique(bounds[is.finite(bounds) & bounds > 0]))
            },
            .intervalsTyped = function() {
                typed <- unlist(strsplit(self$options$time_intervals, "[,[:space:]]+"))
                typed[nzchar(typed)]
            },
            .parametricRows = function(groups) {
                dist <- self$options$parametric_distribution
                pars <- if (identical(dist, "survspline"))
                    paste0("gamma", seq(0L, as.integer(self$options$spline_knots) + 1L))
                    else flexsurv::flexsurv.dists[[dist]]$pars
                compared <- if (isTRUE(self$options$parametric_covariates)) groups[-1]
                c(stats::setNames(pars, pars),
                  if (length(compared)) stats::setNames(
                      .rocLabel(paste0(self$options$explanatory, ": ", compared), note = FALSE), paste0(".grp", compared)))
            },
            # The requested risk groups. A model of the groups alone predicts one survival per group,
            # so it cannot give more of them; any other shortfall shows only after the fit.
            .calibrationRows = function(groups) {
                n <- self$options$calibration_ngroups
                groups_only <- !isTRUE(self$options$stratified_cox) &&
                    !(isTRUE(self$options$rcs_analysis) && !is.null(self$options$rcs_variable)) &&
                    !(isTRUE(self$options$age_adjustment) && !is.null(self$options$age_variable))
                if (groups_only && !is.null(groups)) n <- min(n, length(groups))
                quantiles <- paste0("Q", seq_len(n), recycle0 = TRUE)
                stats::setNames(quantiles, quantiles)
            },

            # `rows`: c(key = label of the first column), or a list of label cells per key.
            .layoutTable = function(table_name, rows, blank = FALSE) {
                table <- self$results[[table_name]]
                label_col <- names(table$columns)[1]
                if (!is.list(rows)) rows <- lapply(rows, function(x) stats::setNames(list(x), label_col))
                .layoutLabelledRows(table, rows, blank)
            },

            .inputsMissing = function() {
                o <- self$options
                is.null(o$outcome) || is.null(o$explanatory) ||
                    (is.null(o$elapsedtime) && (!o$tint || is.null(o$dxdate) || is.null(o$fudate)))
            },

            # The time points of cutp: the usable ones, or 12, 36 and 60 when there is none.
            .cutpoints = function() {
                typed <- trimws(unlist(strsplit(as.character(self$options$cutp), ",")))
                typed <- typed[nzchar(typed)]
                times <- suppressWarnings(as.numeric(typed))
                ok <- is.finite(times) & times >= 0
                list(times = if (any(ok)) sort(unique(times[ok])) else c(12, 36, 60),
                     default = !any(ok), ignored = typed[!ok])
            },
            # Text, so a requested 1.5 prints as 1.5 and 12 as 12.
            .timeText = function(times) {
                vapply(times, base::format, character(1), digits = 15, trim = TRUE,
                       scientific = FALSE, drop0trailing = TRUE)
            },
            .pairIndex = function(n) {
                sizes <- seq_len(n - 1L)
                list(first = rep(sizes + 1L, times = sizes), second = sequence(sizes))
            },

            # One row per group, group and time point, pair of groups or model term.
            .groupTableRows = function(groups, competing) {
                o <- self$options
                labels <- .rocLabel(groups, note = FALSE)
                variable <- .rocLabel(o$explanatory, note = FALSE)
                by_group <- stats::setNames(labels, groups)
                # survfit() and cuminc() name a single curve "Overall".
                curves <- if (length(groups) == 1L) c(Overall = "Overall") else by_group
                if (competing) return(list(medianTable = curves))

                times <- private$.timeText(private$.cutpoints()$times)
                at <- expand.grid(time = times, curve = seq_along(curves), stringsAsFactors = FALSE)
                pairs <- private$.pairIndex(length(groups))
                compared <- seq_along(groups)[-1]
                by_level <- stats::setNames(
                    lapply(compared, function(i) list(variable = variable, levels = labels[i])),
                    paste0("group:", groups[compared], recycle0 = TRUE))
                age <- isTRUE(o$age_adjustment) && !is.null(o$age_variable)
                terms <- c(paste0(".group", groups[compared], recycle0 = TRUE), ".age",
                           paste0(".group", groups[compared], ":.age", recycle0 = TRUE))

                list(
                    medianTable = by_group,
                    coxTable = stats::setNames(lapply(seq_along(groups), function(i)
                        list(Explanatory = if (i == 1L) variable else "", Levels = labels[i])), groups),
                    rmstTable = if (isTRUE(o$rmst_analysis)) by_group,
                    survTable = stats::setNames(lapply(seq_len(nrow(at)), function(i)
                        list(strata = curves[[at$curve[i]]], time = at$time[i])),
                        paste(names(curves)[at$curve], at$time, sep = "|")),
                    pairwiseTable = if (isTRUE(o$pw) && length(groups) > 1L)
                        stats::setNames(lapply(seq_along(pairs$first), function(i)
                            list(rowname = labels[pairs$first[i]], name = labels[pairs$second[i]])),
                            paste(groups[pairs$first], groups[pairs$second], sep = "|")),
                    ageAdjustedCoxTable = if (age) c(by_level, if (!isTRUE(o$age_stratified_cox))
                        list(age = list(variable = .rocLabel(o$age_variable, note = FALSE), levels = ""))),
                    ageInteractionTable = if (age && isTRUE(o$age_interaction)) stats::setNames(
                        .rocLabel(.displayTerm(terms, c(.group = o$explanatory, .age = o$age_variable)), note = FALSE),
                        private$.interactionKeys(groups[compared])),
                    ageTimeScaleTable = if (age && isTRUE(o$age_time_scale)) by_level
                )
            },
            .interactionKeys = function(levels) {
                keys <- paste0("group:", levels, recycle0 = TRUE)
                c(keys, "age", paste0(keys, ":age", recycle0 = TRUE))
            },

            .footnoteUnfilled = function(table_name, filled, col,
                                         note = .("No patients remain in this group after exclusions.")) {
                .footnoteUnfilled(self$results[[table_name]], filled, col, note)
            },
            # A model has no estimate for its reference level, which moves when the first level is emptied.
            .footnoteUnfilledTerms = function(table_name, filled, col, reference) {
                if (is.null(reference)) return(invisible(NULL))
                own <- paste0("group:", reference, c("", ":age"))
                private$.footnoteUnfilled(table_name, c(filled, own), col)
                private$.footnoteUnfilled(table_name,
                    setdiff(unlist(self$results[[table_name]]$rowKeys), own), col,
                    .("This level is the reference after exclusions, so it has no estimate of its own."))
            },
            # Blank rows of a table that depends on another table's model: the reason belongs there as well.
            .shareReason = function(from, to) {
                reasons <- c("cr", "lowevents", "single_group", "strata_required", "strata_not_found",
                             "constant_strata", "unavailable")
                table <- self$results[[to]]
                if (table$rowCount == 0 || any(reasons %in% names(table$notes)) ||
                    .tableHasValues(table, names(table$columns)[2])) return(invisible(NULL))
                for (key in reasons) table$setNote(key, self$results[[from]]$notes[[key]]$note)
            },
            # One row per group, parameter, risk group or time interval is laid out here from .init(), and
            # .run() fills it with setRow()
            # `blank` starts a run: same rows, no value or footnote of the run before.
            .layoutKnownRows = function(blank = FALSE) {
                o <- self$options
                groups <- private$.explanatoryLevels()
                rows <- list(
                    personTimeTable = if (isTRUE(o$person_time))
                        private$.personTimeRows(groups, private$.intervalBounds()),
                    ageStandardizationTable = if (isTRUE(o$age_adjustment) && isTRUE(o$age_standardization) &&
                                                  !is.null(o$age_variable) && !is.null(groups))
                        stats::setNames(.rocLabel(groups, note = FALSE), groups),
                    calibrationGroupTable = if (isTRUE(o$calibration_curves)) private$.calibrationRows(groups),
                    parametricModelSummary = if (isTRUE(o$use_parametric)) private$.parametricRows(groups)
                )
                ready <- !private$.inputsMissing()
                competing <- .competingDeclared(o, self$data)
                if (ready && length(groups)) rows <- c(rows, private$.groupTableRows(groups, competing))
                for (table_name in names(rows))
                    private$.layoutTable(table_name, rows[[table_name]], blank)
                if (ready && competing && isTRUE(o$cif_all_causes) && length(groups))
                    .layoutObservedCif(self$results$cifTable, groups, private$.cutpoints()$times)
                # Integer keys, as in .fillCoxZphTable().
                if (ready && !competing && isTRUE(o$ph_cox)) {
                    .layoutRows(self$results$cox_phTable, 1:2,
                        list(list(term = .rocLabel(o$explanatory, note = FALSE)), list(term = "GLOBAL")))
                    if (blank) for (key in 1:2)
                        self$results$cox_phTable$setRow(rowKey = key, values = list(chisq = "", df = "", p = ""))
                }
                if (isTRUE(o$remark_checklist))
                    private$.fillRemarkItems(status = rep("", 20L), notes = rep("", 20L))
            },

            .init = function() {
                .initEventRecodeTable(self$results$eventRecodeTable, self$options, self$data)
                private$.layoutKnownRows()
                # Result visibility is declared in survival.r.yaml. The only imperative visibility
                # here is the onboarding panel and an outcome that declares competing risks.
                if (private$.inputsMissing()) {
                    .clearIncompleteHtml(self$results)
                    self$results$clinicalInterpretationExplanation$setVisible(FALSE)
                    self$results$copyReadySentencesExplanation$setVisible(FALSE)
                    self$results$todo$setVisible(TRUE)
                    private$.todo()
                } else {
                    self$results$todo$setVisible(FALSE)
                    if (.competingDeclared(self$options, self$data)) private$.showCompetingRiskTables(TRUE)
                }

                # Calibration metrics: all four rows up front; the time point is
                # only known here when the user set one (0 = median observed time).
                if (isTRUE(self$options$calibration_curves)) {
                    cal_t <- self$options$calibration_timepoint
                    cal_labels <- private$.calibrationMetricLabels(
                        t = if (!is.null(cal_t) && cal_t > 0) round(cal_t, 1) else "...")
                    for (key in names(cal_labels))
                        self$results$calibrationTable$addRow(rowKey = key,
                            values = list(metric = unname(cal_labels[[key]])))
                }
                # Distribution comparison: one row per candidate distribution; a
                # distribution that fails to fit stays as a blank row.
                if (isTRUE(self$options$use_parametric) && isTRUE(self$options$compare_distributions)) {
                    for (dd in private$.parametricComparisonDists())
                        self$results$parametricModelComparison$addRow(rowKey = dd,
                            values = list(distribution = private$.distLabel(dd)))
                }
            }
            ,


            .getData = function() {

            if (!is.null(private$.cachedGetData)) {
                return(private$.cachedGetData)
            }

            mydata <- self$data

            selected <- unique(c(self$options$outcome, self$options$explanatory,
                                 self$options$elapsedtime, self$options$dxdate,
                                 self$options$fudate))
            for (v in intersect(selected, names(mydata)))
                mydata[[v]] <- private$.normalizeFactorMissing(mydata[[v]])
            original_names <- names(mydata)

            labels <- setNames(original_names, original_names)

            # Encoded names start with a capital X: no source column can take the name of a
            # working column here (row_names, start) or inside finalfit (n, value, label).
            names(mydata) <- jmvcore::toB64(original_names)

            corrected_labels <-
                setNames(original_names, names(mydata))

            mydata <- labelled::set_variable_labels(.data = mydata,
                                                    .labels = corrected_labels)

            all_labels <- labelled::var_label(mydata)
            mydata$row_names <- .survivalRowIds(mydata)
            mydata$source_row_index <- seq_len(nrow(mydata))


            mytime <-
                names(all_labels)[all_labels == self$options$elapsedtime]

            myoutcome <-
                names(all_labels)[all_labels == self$options$outcome]

            mydxdate <-
                names(all_labels)[all_labels == self$options$dxdate]

            myfudate <-
                names(all_labels)[all_labels == self$options$fudate]

            myexplanatory <-
                names(all_labels)[all_labels == self$options$explanatory]

            result <- list(
                "mydata_labelled" = mydata
                , "mytime_labelled" = mytime
                , "myoutcome_labelled" = myoutcome
                , "mydxdate_labelled" = mydxdate
                , "myfudate_labelled" = myfudate
                , "myexplanatory_labelled" = myexplanatory
                , "all_labels" = all_labels
                , "original_names_mapping" = corrected_labels
            )
            private$.cachedGetData <- result
            return(result)


            }





            ,
            .todo = function() {

                 todo <- paste0(
                     paste0(
                         "<br>",
                         .("Welcome to ClinicoPath"),
                         "<br><br>"),
                     .("This tool will help you calculate median survivals and 1,3,5-yr survivals for a given risk factor."),
                     " <br><br> ",
                     .("Explanatory variable should be categorical (ordinal or nominal)."),
                     " <br><br> ",
                     .("Select outcome level from Outcome variable."),
                     " <br><br> ",
                     .("Outcome Level: if patient is dead or event (recurrence) occurred. You may also use advanced outcome options depending on your analysis type."),
                     " <br><br> ",
                     .("Survival time should be numeric and continuous. You may also use dates to calculate survival time in advanced elapsed time options."),
                     " <br><br> ",
                     .("This function uses survival, survminer, and finalfit packages. Please cite jamovi and the packages as given below."),
                     " <br><hr> <br> ",
                     .("See details for survival <a href = 'https://cran.r-project.org/web/packages/survival/vignettes/survival.pdf'>here</a>."))

                    html <- self$results$todo
                    html$setContent(todo)

            }

            # Input Validation ----
            ,
            .validateInputs = function() {
                # Check required variables
                if (is.null(self$options$outcome)) {
                    jmvcore::reject(.("Outcome variable is required. Please select a variable that indicates whether an event occurred (e.g., death, recurrence)."), code="missing_outcome")
                }
                
                if (is.null(self$options$explanatory)) {
                    jmvcore::reject(.("Explanatory variable is required. Please select a categorical variable to compare survival between groups."), code="missing_explanatory")
                }
                
                # Check time variables
                time_provided <- !is.null(self$options$elapsedtime)
                dates_provided <- self$options$tint && !is.null(self$options$dxdate) && !is.null(self$options$fudate)
                
                if (!time_provided && !dates_provided) {
                    jmvcore::reject(.("Time information is required. Either provide a survival time variable or enable date calculation with diagnosis and follow-up dates."), code="missing_time")
                }
                
                if (self$options$tint && (is.null(self$options$dxdate) || is.null(self$options$fudate))) {
                    jmvcore::reject(.("When using dates to calculate survival time, both diagnosis date and follow-up date are required."), code="incomplete_dates")
                }
                
                # Check multievent configuration
                if (self$options$multievent) {
                    if (is.null(self$options$dod) && is.null(self$options$dooc) &&
                        is.null(self$options$awd) && is.null(self$options$awod)) {
                        jmvcore::reject(.("When using multiple event levels, at least one outcome level (Dead of Disease, Dead of Other, Alive with Disease, or Alive without Disease) must be specified."), code="missing_multievent")
                    }
                }

                # Check role distinctness across selected variables (keep explanatory == strata_variable
                # on survival's graceful per-table strata_required note path).
                role_map <- list(
                    outcome = self$options$outcome,
                    explanatory = self$options$explanatory,
                    elapsedtime = if (!isTRUE(self$options$tint)) self$options$elapsedtime else NULL,
                    dxdate = if (isTRUE(self$options$tint)) self$options$dxdate else NULL,
                    fudate = if (isTRUE(self$options$tint)) self$options$fudate else NULL,
                    age_variable = if (isTRUE(self$options$age_adjustment) || isTRUE(self$options$age_time_scale)) self$options$age_variable else NULL,
                    strata_variable = if (isTRUE(self$options$stratified_cox)) self$options$strata_variable else NULL
                )
                role_map <- Filter(function(x) !is.null(x) && nzchar(as.character(x)), role_map)
                role_vals <- unlist(role_map, use.names = TRUE)
                if (anyDuplicated(role_vals)) {
                    dup_vars <- unique(role_vals[duplicated(role_vals)])
                    dup_vars <- Filter(function(v) {
                        roles <- names(role_vals)[role_vals == v]
                        !identical(sort(roles), c("explanatory", "strata_variable"))
                    }, dup_vars)
                    if (length(dup_vars) > 0) {
                        pair_msgs <- vapply(dup_vars, function(v) {
                            paste(names(role_vals)[role_vals == v], collapse = ", ")
                        }, character(1))
                        jmvcore::reject(
                            .fmt(.("Each analysis role must use a different variable. Duplicate assignment(s) found for: {details}."),
                                 details = paste(sprintf("%s (%s)", dup_vars, pair_msgs), collapse = "; ")),
                            code = "duplicate_role"
                        )
                    }
                }
                
                # Check data availability
                if (nrow(self$data) == 0) {
                    jmvcore::reject(.("No data available for analysis. Please check your dataset."), code="empty_data")
                }
                
                return(TRUE)
            },
            
            # FIX: Helper functions for competing risk analysis ----
            # These functions provide proper cumulative incidence function (CIF)
            # support for competing risk scenarios (analysistype = "compete")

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

            # The .r.yaml decides from the options; this follows only an outcome that arrives with competing
            # risks, from .init() and after every reject()
            # hidden-result: cifTable the outcome variable can declare competing risks (outcomeorganizer hand-off)
            # hidden-result: survTable a competing-risk outcome has no Kaplan-Meier survival to list
            # hidden-result: survTableSummary it retells survTable
            .showCompetingRiskTables = function(competing) {
                self$results$cifTable$setVisible(isTRUE(self$options$cif_all_causes) && competing)
                self$results$survTable$setVisible(!competing)
                self$results$survTableSummary$setVisible(isTRUE(self$options$showSummaries) && !competing)
            },

            .competingRiskPlotRefusal = function(feature, ggtheme = NULL) {
                # A renderer that just return()s under competing risks leaves an
                # empty panel, which reads as a rendering glitch rather than a
                # deliberate refusal -- and an empty panel is exactly what the
                # user sees when the plot IS broken. Draw the reason instead.
                p <- ggplot2::ggplot() +
                    ggplot2::annotate(
                        "text", x = 0, y = 0, hjust = 0.5, vjust = 0.5, size = 4,
                        lineheight = 1.2,
                        label = paste(
                            strwrap(.competingRiskUnavailable(feature), width = 60),
                            collapse = "\n")
                    ) +
                    ggplot2::theme_void()
                print(p)
                TRUE
            },

            .competingRiskCumInc = function(mydata, mytime, myoutcome, myfactor = NULL) {
                # Calculate cumulative incidence function for competing risks
                # Uses cmprsk package for proper handling of competing events
                #
                # Args:
                #   mydata: cleaned data frame
                #   mytime: time variable name
                #   myoutcome: outcome variable name (0=censored, 1=event, 2=competing)
                #   myfactor: grouping variable name (optional)
                # Returns:
                #   cuminc object from cmprsk package

                # cuminc() aborts on a cohort with no event of any type.
                if (!any(mydata[[myoutcome]] != 0, na.rm = TRUE))
                    return(NULL)

                mydata[[mytime]] <- jmvcore::toNumeric(mydata[[mytime]])
                
                # Get grouping variable if provided
                group_var <- if (!is.null(myfactor) && myfactor %in% names(mydata)) mydata[[myfactor]] else NULL

                cuminc_fit <- cmprsk::cuminc(
                    ftime = mydata[[mytime]],
                    fstatus = mydata[[myoutcome]],
                    group = group_var,
                    cencode = 0
                )
                return(cuminc_fit)
            },

            # Define Survival Time ----
            .definemytime = function() {

            # Read Labelled Data ----

            labelled_data <- private$.getData()

            mydata <- labelled_data$mydata_labelled
            mytime_labelled <- labelled_data$mytime_labelled
            mydxdate_labelled <- labelled_data$mydxdate_labelled
            myfudate_labelled <- labelled_data$myfudate_labelled

            tint <- self$options$tint


                if (!tint) {
                    # Precalculated Time ----

                    mydata[["mytime"]] <-
                        jmvcore::toNumeric(mydata[[mytime_labelled]])

                    # Validate: no infinite survival times
                    n_nonfinite <- sum(!is.na(mydata[["mytime"]]) & !is.finite(mydata[["mytime"]]))
                    if (n_nonfinite > 0) {
                        jmvcore::reject(.fmt(
                            .("Invalid data: {count} observation(s) have infinite (Inf) survival times. Follow-up time must be a finite number; replace infinite values or leave them empty to exclude as missing."),
                            count = n_nonfinite
                        ))
                    }

                    # Validate: no negative survival times
                    n_negative <- sum(mydata[["mytime"]] < 0, na.rm = TRUE)
                    if (n_negative > 0) {
                        jmvcore::reject(.fmt(
                            .("Invalid data: {count} observation(s) have negative survival times. Check that follow-up dates are after diagnosis dates and that time values are correct."),
                            count = n_negative
                        ))
                    }

                } else if (tint) {
                    # Time Interval ----

                    dxdate <- mydxdate_labelled # self$options$dxdate
                    fudate <- myfudate_labelled #self$options$fudate
                    timetypedata <- self$options$timetypedata


                    # Check if input is native Date/POSIXt, numeric (Unix epoch), or text
                    is_native_dx <- inherits(mydata[[dxdate]], c("Date", "POSIXt"))
                    is_native_fu <- inherits(mydata[[fudate]], c("Date", "POSIXt"))
                    is_numeric_dx <- !is_native_dx && is.numeric(mydata[[dxdate]])
                    is_numeric_fu <- !is_native_fu && is.numeric(mydata[[fudate]])

                    date_notes <- list(shape = "", two_digit = NULL)
                    if (is_native_dx && is_native_fu) {
                        mydata[["start"]] <- as.POSIXct(mydata[[dxdate]], tz = "UTC")
                        mydata[["end"]] <- as.POSIXct(mydata[[fudate]], tz = "UTC")
                    } else if (is_numeric_dx && is_numeric_fu) {
                        # Handle numeric Unix epoch input (from DateTime Converter).
                        # A bare number has no unit, so anything else is refused.
                        for (opt in c("dxdate", "fudate")) {
                            shape <- .classifyNumericDates(mydata[[if (opt == "dxdate") dxdate else fudate]])
                            if (!shape$accepted && !identical(shape$code, "empty"))
                                jmvcore::reject(.fmt(
                                    .("{var} contains numbers that cannot be read as dates (for example {example}). Numeric date columns must hold seconds since 1970. Convert the column with Date-Time Converter, or store the dates as text such as 2021-03-15."),
                                    var = self$options[[opt]],
                                    example = base::format(shape$example, scientific = FALSE, trim = TRUE)))
                        }
                        mydata[["start"]] <- as.POSIXct(mydata[[dxdate]], origin="1970-01-01", tz="UTC")
                        mydata[["end"]] <- as.POSIXct(mydata[[fudate]], origin="1970-01-01", tz="UTC")
                    } else if (!is_native_dx && !is_native_fu && !is_numeric_dx && !is_numeric_fu) {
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
                            # wrong shape at 100% (ymd_hms("15/01/2020 14:30") is 2015-01-20).
                            date_read <- .readSurvivalDates(mydata[[dxdate]], mydata[[fudate]], timetypedata)
                            date_notes <- .survivalDateNotes(date_read)
                            mydata[["start"]] <- date_read$start
                            mydata[["end"]] <- date_read$end
                            if (!is.null(date_notes$two_digit))
                                private$.addNotice("STRONG_WARNING", .("Two-digit years"), date_notes$two_digit)
                            if (date_read$n_failed > 0)
                                private$.addNotice("WARNING", .("Unreadable dates"), paste(.fmt(
                                    .("{nfailed} of {ninputs} dates could not be read, so those patients were excluded. Check the date format: when it does not match the data, the dates that were read may have day and month swapped."),
                                    nfailed = date_read$n_failed,
                                    ninputs = date_read$n_inputs), date_notes$shape))
                        } else {
                            # ERROR for invalid date format
                            jmvcore::reject(.fmt(
                                .("Unknown date format: {format}. Supported formats: {supported}. Select the matching format in Date Type options."),
                                format = self$options$timetypedata,
                                supported = paste(names(lubridate_functions), collapse = ", ")
                            ))
                        }
                    } else {
                        # ERROR for mixed date types
                        jmvcore::reject(.("Diagnosis date and follow-up date must use the same format (both numeric or both text). Check both date variables and select consistent inputs."))
                    }


                    if ( sum(!is.na(mydata[["start"]])) == 0 || sum(!is.na(mydata[["end"]])) == 0)  {
                        # ERROR for time calculation failure
                        jmvcore::reject(trimws(paste(.fmt(
                            .("Time difference cannot be calculated because date parsing produced no valid dates with the {format} setting. Verify that the selected format matches the data."),
                            format = self$options$timetypedata
                        ), date_notes$shape)))
                    }

                    for (opt in c("dxdate", "fudate")) {
                        plausible <- .checkDatePlausibility(mydata[[if (opt == "dxdate") "start" else "end"]])
                        if (plausible$n_implausible > 0)
                            jmvcore::reject(.fmt(
                                .("{n} dates in {var} fall outside a plausible range (for example {example}). Replace placeholder dates before analyzing; a follow-up date such as 2199-01-01 is not a censoring date."),
                                n = plausible$n_implausible,
                                var = self$options[[opt]],
                                example = plausible$examples[1]))
                    }

                    interval <- lubridate::interval(mydata[["start"]], mydata[["end"]])
                    mydata[["mytime"]] <- lubridate::time_length(interval, self$options$timetypeoutput)

                    # Validate: no negative survival times from date calculation
                    n_negative <- sum(mydata[["mytime"]] < 0, na.rm = TRUE)
                    if (n_negative > 0) {
                        jmvcore::reject(.fmt(
                            .("Invalid data: {count} observation(s) have negative survival times because follow-up precedes diagnosis. Check the date variables."),
                            count = n_negative
                        ))
                    }

                    # Plausibility guard for date-derived intervals (>150 years)
                    yr_units <- switch(as.character(self$options$timetypeoutput)[1],
                        days = 365.25, weeks = 52.1775, months = 12, years = 1, 12)
                    n_impl_interval <- sum(mydata[["mytime"]] / yr_units > 150, na.rm = TRUE)
                    if (n_impl_interval > 0) {
                        max_years <- suppressWarnings(max(mydata[["mytime"]], na.rm = TRUE)) / yr_units
                        med_years <- stats::median(mydata[["mytime"]], na.rm = TRUE) / yr_units
                        jmvcore::reject(sprintf(
                            .('Calculated follow-up from "%s" and "%s" is implausible: %d observation(s) exceed 150 years (longest %.0f years; median %.0f years). This usually indicates a sentinel, mistyped date, wrong century, or incorrect encoding. Correct the source dates before analysis; these rows have not been analyzed.'),
                            self$options$dxdate, self$options$fudate,
                            n_impl_interval, max_years, med_years))
                    }

                }


                df_time <- mydata %>%
                    jmvcore::select(c("row_names", "source_row_index", "mytime"))



                return(df_time)


            }

            # Define Outcome ----
            ,
            .definemyoutcome = function() {


            labelled_data <- private$.getData()

            mydata <- labelled_data$mydata_labelled
            myoutcome_labelled <- labelled_data$myoutcome_labelled


                # Delegated to the shared coder in utils-eventindicator.R so that all
                # five analyses that build an event indicator agree on validation
                # and on what happens to unselected levels and to NA.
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

                if (!is.null(res$error))
                    jmvcore::reject(res$error, code = "outcome_recode")

                private$.eventRecode <- res
                mydata[["myoutcome"]] <- res$status

                if (res$n_missing > 0) {
                    private$.addNotice(
                        "WARNING",
                        .("Missing outcome values excluded"),
                        .fmt(
                            .("{count} row(s) with missing outcome were excluded before model fitting."),
                            count = res$n_missing
                        )
                    )
                }

                df_outcome <- mydata %>% jmvcore::select(c("row_names", "myoutcome"))

                return(df_outcome)

            }


            # Define Factor ----
            ,

            .definemyfactor = function() {


            labelled_data <- private$.getData()

            mydata_labelled <- labelled_data$mydata_labelled
            myexplanatory_labelled <- labelled_data$myexplanatory_labelled

            mydata <- mydata_labelled

            mydata[["myfactor"]] <- mydata[[myexplanatory_labelled]]


            df_factor <- mydata %>% jmvcore::select(c("row_names","myfactor"))

            return(df_factor)

            }


            # Clean Data For Analysis ----
            ,
            .cleandata = function() {
                # Memory management for large datasets
                if (nrow(self$data) > 10000) {
                    # Force garbage collection before processing large datasets
                    gc(verbose = FALSE)
                }

            labelled_data <- private$.getData()

            mydata_labelled        <- labelled_data$mydata_labelled
            mytime_labelled        <- labelled_data$mytime_labelled
            myoutcome_labelled     <- labelled_data$myoutcome_labelled
            mydxdate_labelled      <- labelled_data$mydxdate_labelled
            myfudate_labelled      <- labelled_data$myfudate_labelled
            myexplanatory_labelled <- labelled_data$myexplanatory_labelled

                time <- private$.definemytime()
                outcome <- private$.definemyoutcome()
                factor <- private$.definemyfactor()

                if (is.null(time) || is.null(outcome) || is.null(factor)) {
                    jmvcore::reject(.("Error: Data could not be cleaned for analysis."))
                }

                cleanData <- dplyr::left_join(time, outcome, by = "row_names") %>%
                    dplyr::left_join(factor, by = "row_names")

                # Landmark ----
                # https://www.emilyzabor.com/tutorials/survival_analysis_in_r_tutorial.html#landmark_method
                if (self$options$uselandmark) {

                  landmark <- jmvcore::toNumeric(self$options$landmark)
                  if (all(is.na(cleanData$mytime)))
                      jmvcore::reject(.("No complete records remain after applying the selected variables and landmark restriction."))
                  applied <- .applyLandmark(cleanData$mytime, landmark)

                  # A negative landmark would ADD to every survival time.
                  if (!applied$valid)
                      jmvcore::reject(.("Landmark time must be zero or positive."))

                  cleanData$mytime <- applied$time
                  cleanData <- cleanData[applied$keep, , drop = FALSE]

                  if (nrow(cleanData) == 0) {
                      jmvcore::reject(.fmt(
                          .("Landmark time {landmark} is beyond all observed follow-up times; no patients remain at risk."),
                          landmark = sprintf("%.2f", landmark)
                      ))
                  }
                }

                # Time Dependent Covariate ----
                # https://www.emilyzabor.com/tutorials/survival_analysis_in_r_tutorial.html#time-dependent_covariate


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

                if (!is.null(self$options$explanatory)
                    ) {
                    name3explanatory <- myexplanatory_labelled
                    }

                    cleanData <- cleanData %>%
                        dplyr::rename(
                            !!name1time := mytime,
                            !!name2outcome := myoutcome,
                            !!name3explanatory := myfactor
                        )

                # naOmit ----

                # Missing outcomes are reported where they are recoded; say how many
                # rows a missing time or explanatory value removes here as well.
                na_time <- is.na(cleanData[[name1time]])
                na_expl <- if (!is.null(self$options$explanatory) && name3explanatory %in% names(cleanData))
                    is.na(cleanData[[name3explanatory]]) else rep(FALSE, nrow(cleanData))
                na_out <- is.na(cleanData[[name2outcome]])
                n_dropped_other <- sum((na_time | na_expl) & !na_out)
                if (n_dropped_other > 0)
                    private$.addNotice(
                        "WARNING",
                        .("Rows with missing time or explanatory values excluded"),
                        .fmt(.("{count} row(s) were excluded before analysis: {ntime} with missing time and {nexpl} with a missing explanatory value."),
                             count = n_dropped_other,
                             ntime = sum(na_time & !na_out),
                             nexpl = sum(na_expl & !na_out)))

                cleanData <- jmvcore::naOmit(cleanData)

                # Say what is wrong here. Left alone, an entirely missing time or group column
                # reached survfit() and surfaced as its "data set has no non-missing observations".
                if (nrow(cleanData) == 0)
                    jmvcore::reject(.("No complete records remain after applying the selected variables and landmark restriction."))

                # Every check has passed: from here on results are written.
                private$.startResults()
                if (self$options$uselandmark)
                  self$results$medianTable$setNote("landmark_cohort",
                      .fmt(.("Landmark analysis at {time} {unit}: {n} patients excluded (follow-up ended at or before the landmark) and {missing} with missing time. All estimates are conditional on being event-free at the landmark and are not comparable with unlandmarked survival times."),
                          time = landmark,
                          unit = .timeUnitWord(self$options$timetypeoutput),
                          n = applied$n_excluded,
                          missing = applied$n_missing))

                # An Ordinal column would give unlabelled contr.poly rows, and a
                # level left without patients would silently re-base the contrast.
                cleanData <- .unorderFactors(cleanData, name3explanatory)
                levels_kept <- .dropEmptyLevels(cleanData, name3explanatory)
                cleanData <- levels_kept$data
                private$.droppedLevelsNote(levels_kept, name3explanatory)

                # One coding of the explanatory variable for EVERY engine ----
                #
                # finalfit's default is cont_cut = 5: on its own copy of the data
                # it silently mutate_at's any NUMERIC explanatory with fewer than
                # 5 distinct values to a FACTOR before fitting, so the Cox table
                # came back level-wise (Grade 2 vs 1, Grade 3 vs 1). Nothing else
                # in this analysis applies that rule -- survival::coxph for the
                # convergence probe and for the stratified re-fit, survival::cox.zph
                # for the proportional-hazards test, and the age-adjusted models all
                # saw the untouched numeric column and fitted a single per-one-unit
                # linear trend. One user selection therefore produced two different
                # estimands in the same report: 1.02 / 1.12 per level in the Cox
                # table beside 1.06 per unit in the age-adjusted table, and a
                # cox.zph line with df = 1 testing a model the table never showed.
                # Worse, the stratified overwrite matches finalfit's rows by
                # <term name minus variable name>, which is "" for a numeric term,
                # so it never fired: a Sex-stratified request printed the
                # UNSTRATIFIED hazard ratios under a "NOT stratified" disclaimer.
                #
                # Apply finalfit's own rule ONCE, here, on the same data finalfit
                # would see (post-naOmit), so every engine fits the same column.
                # The test is deliberately identical to finalfit's -- strictly
                # fewer than 5 distinct values -- so a genuinely continuous
                # explanatory is left untouched and behaves exactly as before.
                # The finalfit call in .cox() then passes cont_cut = 0 so it can
                # never re-derive a coding of its own.
                private$.explanatoryCoercedLevels <- NULL
                if (!is.null(name3explanatory) &&
                    name3explanatory %in% names(cleanData) &&
                    is.numeric(cleanData[[name3explanatory]]) &&
                    dplyr::n_distinct(cleanData[[name3explanatory]]) < 5) {
                    private$.explanatoryCoercedLevels <-
                        dplyr::n_distinct(cleanData[[name3explanatory]])
                    cleanData[[name3explanatory]] <-
                        as.factor(cleanData[[name3explanatory]])
                }


                # Prepare Data For Plots ----

                plotData <- list(
                    "name1time" = name1time,
                    "name2outcome" = name2outcome,
                    "name3explanatory" = name3explanatory,
                    "cleanData" = cleanData[, intersect(c(name1time, name2outcome, name3explanatory),
                                                       names(cleanData)), drop = FALSE],
                    # The legend title travels in state; a renderer never loads the dataset to recover a label
                    "title2" = .survivalDisplayName(
                        jmvcore::constructFormula(terms = name3explanatory),
                        labelled_data$original_names_mapping),
                    # The competing-risk flag has to TRAVEL WITH THE STATE.
                    # jmvcore's Analysis$.load() restores results from disk and
                    # can render a plot without ever calling .run(), so
                    # private$.eventRecode is NULL in that instance and the
                    # renderer's guard would silently fall through to FALSE.
                    "has_competing" = private$.isCompetingRisk()
                )

                # Rows go only to the curves that are switched on; a hidden image's state is
                # saved into the .omv all the same.
                shown <- c(plot = self$options$sc, plot2 = self$options$ce, plot3 = self$options$ch,
                           plot6 = self$options$kmunicate, plot7 = self$options$loglog)
                for (name in names(shown)) {
                    # state-payload: a Kaplan-Meier curve is drawn from rows; three columns
                    #   (time, status, group), about 4 KB per 1000 patients compressed
                    self$results[[name]]$setState(if (isTRUE(shown[[name]])) plotData else NULL)
                }

                # Return Data ----

                return(
                    list(
                        "name1time" = name1time,
                        "name2outcome" = name2outcome,
                        "name3explanatory" = name3explanatory,
                        "cleanData" = cleanData,
                        "landmark_offset" = if (self$options$uselandmark)
                            jmvcore::toNumeric(self$options$landmark) else 0,
                        # Every row's date-derived time, before the landmark shift and
                        # naOmit: what the calculatedtime Output column promises.
                        "calculatedTimeData" = time,
                        "calculatedOutcomeData" = outcome,
                        "mytime_labelled" = mytime_labelled,
                        "myoutcome_labelled" = myoutcome_labelled,
                        "mydxdate_labelled" = mydxdate_labelled,
                        "myfudate_labelled" = myfudate_labelled,
                        "myexplanatory_labelled" = myexplanatory_labelled
                    )
                )

            }

            ,
            # Reset dynamic outputs at the start of every run so skipped branches
            # cannot show stale rows, prose, or plots from an earlier run.
            .resetRunOutputs = function() {
                dyn_tables <- c(
                    "medianTable", "coxTable", "survTable", "cifTable",
                    "rmstTable", "pairwiseTable",
                    "residualsTable", "cox_phTable", "ageAdjustedCoxTable",
                    "ageInteractionTable", "ageTimeScaleTable"
                )
                for (tb in dyn_tables) {
                    if (!is.null(self$results[[tb]]))
                        .deleteTableRows(self$results[[tb]])
                }
                private$.layoutKnownRows(blank = TRUE)
                if (self$results$weightedLogRankTable$rowCount > 0) {
                    for (rn in seq_len(self$results$weightedLogRankTable$rowCount))
                        self$results$weightedLogRankTable$setRow(rowNo = rn, values = list(
                            test = "", rho = "", chisq = "", df = "", pvalue = "", weighting = ""))
                }
                if (self$results$bootstrapValidationTable$rowCount > 0) {
                    for (rn in seq_len(self$results$bootstrapValidationTable$rowCount))
                        self$results$bootstrapValidationTable$setRow(rowNo = rn, values = list(
                            metric = "", apparent = "", optimism = "", corrected = "", n_bootstrap = ""))
                }
                if (self$results$rcsTestTable$rowCount > 0) {
                    for (rn in seq_len(self$results$rcsTestTable$rowCount))
                        self$results$rcsTestTable$setRow(rowNo = rn, values = list(
                            model = "", df = "", loglik = "", aic = "",
                            lr_chisq = "", lr_df = "", p_value = "", conclusion = ""))
                }
                if (self$results$calibrationTable$rowCount > 0) {
                    for (key in self$results$calibrationTable$rowKeys)
                        self$results$calibrationTable$setRow(rowKey = key, values = list(
                            value = "", ci_lower = "", ci_upper = "", ideal = "", interpretation = ""))
                }
                if (self$results$parametricModelComparison$rowCount > 0) {
                    for (key in self$results$parametricModelComparison$rowKeys)
                        self$results$parametricModelComparison$setRow(rowKey = key, values = list(
                            aic = "", bic = "", loglik = "", df = ""))
                }
                .resetSurvivalRunState(self)
                # The client skips an empty Html update. An empty div replaces
                # old estimates even when input validation stops the run.
                for (nm in c("subtitle", "medianSummary", "survTableSummary", "rmstSummary",
                             "coxSummary", "pairwiseSummary", "ageAdjustedCoxHeading"))
                    self$results[[nm]]$setContent("")
                for (nm in c("eventRecodeInfo", "tCoxtext2", "phInterpretation",
                             "personTimeSummary", "personTimeExplanation", "remarkChecklist", "ageAdjustedExplanation",
                             "medianSurvivalExplanation", "survivalTablesExplanation",
                             "coxRegressionExplanation", "survivalPlotsExplanation",
                             "weightedLogRankExplanation", "bootstrapValidationExplanation",
                             "calibrationInterpretation", "rcsInterpretation",
                             "ageAdjustedInterpretation", "ageTimeScaleInterpretation",
                             "ageStandardizationInterpretation", "survivalExportSummary"))
                    self$results[[nm]]$setContent("<div></div>")
                for (nm in c("clinicalInterpretationExplanation", "copyReadySentencesExplanation",
                             "residualDiagnosticsExplanation")) {
                    self$results[[nm]]$setContent("<div></div>")
                    self$results[[nm]]$setVisible(FALSE)
                }
            },

            # The only place that empties the results. .cleandata() calls it after its last check,
            # .prepareSurvivalRun() when there is nothing to analyze.
            # Every reject() comes before the first write, so a refused run leaves the previous results for
            # jamovi to grey
            .startResults = function() {
                if (!private$.checking) return(invisible(NULL))
                private$.checking <- FALSE
                private$.resetRunOutputs()
                .renderNativeNotices(self, private$.noticeList)
                invisible(NULL)
            },

            # Checks the input, cleans the rows and shows the outcome coding. NULL: nothing to analyze.
            .prepareSurvivalRun = function() {

                # Reset cached data for this analysis cycle
                private$.cachedGetData <- NULL
                private$.eventRecode <- NULL
                private$.coxNarrativeData <- NULL
                private$.cifTailRows <- integer()
                private$.coxNonEstLevels <- NULL
                private$.bootstrapRan <- FALSE

                private$.checking <- TRUE
                private$.noticeList <- list()
                on.exit({
                    if (private$.checking) private$.eventRecode <- NULL   # refused: not the coding of what is shown
                    private$.checking <- FALSE
                }, add = TRUE)

                # Keep the onboarding panel for the initial no-variable state.
                # Once variables have been supplied, let jmvcore::reject()
                # propagate so jamovi can show its standard analysis-level error
                # without collapsing or imperatively hiding the results pane.
                if (private$.inputsMissing()) {
                    private$.startResults()
                    private$.todo()
                    self$results$todo$setVisible(TRUE)
                    return()
                }

                private$.validateInputs()

                # Get Clean Data ----
                results <- private$.cleandata()

                # Populate subtitle with explanatory variable (Preformatted: no HTML escaping)
                if (!is.null(self$options$explanatory)) {
                    subtitle_text <- .pasteT(.("Survival Analysis - {variable}"), variable = self$options$explanatory)
                    self$results$subtitle$setContent(subtitle_text)
                }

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

                private$.checkpoint()  # Add checkpoint here
                results
            },

            # Clinical Safety: Event Count Checking ----
            .noteEventCount = function(results) {
                n_events <- sum(results$cleanData[[results$name2outcome]] == 1, na.rm = TRUE)

                # Very few events: warn, but still produce descriptive output.
                # This used to jmvcore::reject(), so the user got nothing at all.
                # There is no universal safe event count independent of model
                # complexity, and a small series still has a legitimate KM curve,
                # median and event count. Model-based output is gated separately
                # below, where a low event count genuinely does invalidate it.
                private$.lowEventCount <- n_events < 10
                if (private$.lowEventCount) {
                    private$.addNotice(
                        "STRONG_WARNING",
                        .fmt(.("Only {count} event(s) observed"), count = n_events),
                        .fmt(
                            .("Descriptive results (Kaplan-Meier, median, counts) are shown, but with {count} event(s) they are unstable and confidence intervals will be very wide. Hazard ratios and other model-based output are suppressed."),
                            count = n_events
                        ))
                }

                # Low event count warnings via prominent messages and table notes.
                if (n_events >= 10 && n_events < 20) {
                    private$.addNotice(
                        "STRONG_WARNING",
                        .fmt(.("Only {count} events observed"), count = n_events),
                        .fmt(
                            .("Model estimates may be unstable with {count} events. Simplify the model, combine sparse categories, or increase the sample size."),
                            count = n_events
                        ))
                    self$results$medianTable$setNote("lowevents",
                        .fmt(.("Caution: Only {count} events detected. Results may be unreliable. Consider increasing sample size or simplifying the model."), count = n_events))
                } else if (n_events >= 20 && n_events < 50) {
                    private$.addNotice(
                        "WARNING",
                        .fmt(.("Limited event count: {count}"), count = n_events),
                        .fmt(
                            .("Basic Kaplan-Meier and Cox analyses are available, but {count} events may be insufficient for complex calibration, spline, or bootstrap models."),
                            count = n_events
                        ))
                    self$results$medianTable$setNote("moderateevents",
                        .fmt(.("Note: {count} events detected. Adequate for basic KM/Cox but limited for complex models (calibration, RCS, bootstrap)."), count = n_events))
                }

            },

            .publishMedianAndRmst = function(results) {
                for (tb in c("medianTable", "survTable", "rmstTable", "personTimeTable",
                             "cifTable", "calibrationTable", "parametricModelSummary"))
                    private$.landmarkNote(self$results[[tb]], results)

                ## Median Survival ----
                    private$.medianSurv(results)
                private$.checkpoint()  # Add checkpoint here
                
                ## RMST Analysis ----
                # The competing-risk refusal now lives INSIDE .calculateRMST()
                # (single gate, single note). The gate used to be here and tested
                # `multievent && analysistype == "compete"`, which is FALSE for an
                # outcomeorganizer hand-off -- so a 0/1/2 status walked straight
                # into survfit() and the table was populated with inverted RMSTs
                # (39.01 / 39.54 instead of 42.27 / 42.66) computed on 20 of 30
                # records, under a comment saying that must not happen.
                if (self$options$rmst_analysis) {
                    rmst_tau <- if (is.null(self$options$rmst_tau) || self$options$rmst_tau == 0) {
                        NULL  # Use default (75th percentile)
                    } else {
                        self$options$rmst_tau
                    }
                    
                    rmst_results <- private$.calculateRMST(results, tau = rmst_tau)

                    # An out-of-range horizon returns no table, and the sentence
                    # would otherwise keep describing the previous horizon.
                    self$results$rmstSummary$setContent("")
                    if (!is.null(rmst_results$table)) {
                        # Populate RMST table
                        rmst_table <- self$results$rmstTable
                        for (i in seq_len(nrow(rmst_results$table))) {
                            key <- rmst_results$table$Group[i]
                            rmst_vals <- list(
                                group = .rocLabel(rmst_results$table$Group[i], note = FALSE),
                                rmst = rmst_results$table$RMST[i],
                                se = rmst_results$table$SE[i],
                                ci_lower = rmst_results$table$CI_Lower[i],
                                ci_upper = rmst_results$table$CI_Upper[i],
                                tau = rmst_results$table$Tau[i]
                            )
                            .fillRow(rmst_table, key, rmst_vals)
                            .footnoteMissingCells(rmst_table, key, rmst_vals,
                                .("Not estimable (zero variance or no events before horizon)."))
                        }
                        private$.footnoteUnfilled("rmstTable", rmst_results$table$Group, "rmst")
                        
                        # Add interpretation
                        self$results$rmstSummary$setContent(
                            paste0(rmst_results$interpretation, private$.landmarkSuffix()))

                        # Add tau selection note
                        if (is.null(rmst_tau)) {
                            actual_tau <- base::format(signif(rmst_results$tau, 6), trim = TRUE)
                            self$results$rmstTable$setNote("tau_default",
                                sprintf(.("Time horizon (tau) was automatically set to %s: the smaller of the overall 75th percentile of follow-up and the maximum follow-up supported in every group. Specify a supported custom tau for a clinically meaningful horizon."), actual_tau))
                        }
                    }
                }
            },

            .publishSurvivalEstimates = function(results) {
                private$.checkpoint()  # Add checkpoint here

                ## Cox ----
                # Every competing-risk gate below asks private$.isCompetingRisk(),
                # never `multievent && analysistype == "compete"`. The option pair
                # is blind to the outcomeorganizer hand-off, which delivers an
                # already-recoded 0/1/2 status with multievent = FALSE -- so every
                # one of these blocks used to run on a status vector that
                # survival::Surv() silently inverts (1 -> censored, 2 -> event,
                # 0 -> NA). And each refusal now says so on the output it blocks:
                # an empty table with no note reads as a glitch, not a decision.
                #
                # Blank the Cox text first: every path but a full .cox() would leave
                # the previous model's summaries beside a note that none was fitted.
                self$results$coxSummary$setContent("")
                self$results$tCoxtext2$setContent("<div></div>")
                self$results$phInterpretation$setContent("<div></div>")
                if (private$.isCompetingRisk()) {
                    # Every producer below is skipped, so its setState() never
                    # runs -- and a state left over from the PREVIOUS (valid)
                    # outcome variable would still render: a correct-looking
                    # curve sitting next to a refusal note. Drop them. The KM
                    # family (plot/plot2/plot3/plot6/plot7) does not need this;
                    # its state is written every run and carries has_competing,
                    # so those renderers refuse on their own.
                    for (p in c("plot8", "residualsPlot", "calibrationPlot",
                                "rcsPlot", "parametricSurvivalPlot"))
                        self$results[[p]]$setState(NULL)
                    self$results$coxTable$setNote("cr", .competingRiskUnavailable(.("Cox regression"), self))
                    private$.addNotice(
                        "INFO",
                        .("Cox regression skipped (competing risks)"),
                        .("Competing-risk mode is selected, so this analysis reports cumulative incidence and Gray's test, and fits no Cox model. Two models answer two different questions. A cause-specific Cox model censors competing events and estimates the cause-specific hazard, the event rate among patients still free of every event. A Fine-Gray model estimates the subdistribution hazard, which relates a variable to the cumulative incidence of the event.")
                    )
                } else if (private$.lowEventCount) {
                    self$results$coxTable$setNote("lowevents",
                        .("Cox regression suppressed: fewer than 10 events."))
                } else {
                    private$.cox(results)
                }
                private$.shareReason("coxTable", "cox_phTable")
                private$.checkpoint()  # Add checkpoint here

                ## Age-Adjusted Cox ----
                if (self$options$age_adjustment && is.null(self$options$age_variable))
                    self$results$ageAdjustedCoxTable$setNote("pending",
                        .("Select an age variable to fit the age-adjusted model."))
                if (self$options$age_adjustment && !is.null(self$options$age_variable)) {
                    if (private$.isCompetingRisk()) {
                        self$results$ageAdjustedCoxTable$setNote(
                            "cr", .competingRiskUnavailable(.("Age-adjusted Cox regression"), self))
                    } else if (private$.lowEventCount) {
                        self$results$ageAdjustedCoxTable$setNote(
                            "lowevents",
                            .("Age-adjusted Cox regression suppressed: fewer than 10 events."))
                        if (self$options$age_interaction) {
                            self$results$ageInteractionTable$setNote(
                                "lowevents",
                                .("Age interaction test suppressed: fewer than 10 events."))
                        }
                    } else {
                        private$.ageAdjustedCox(results)
                    }
                    private$.shareReason("ageAdjustedCoxTable", "ageInteractionTable")
                }
                private$.checkpoint()

                ## Age as Time Scale ----
                if (self$options$age_adjustment && self$options$age_time_scale && !is.null(self$options$age_variable)) {
                    if (private$.isCompetingRisk()) {
                        self$results$ageTimeScaleTable$setNote(
                            "cr", .competingRiskUnavailable(.("Age as time scale"), self))
                    } else if (private$.lowEventCount) {
                        self$results$ageTimeScaleTable$setNote(
                            "lowevents",
                            .("Age-as-time-scale Cox regression suppressed: fewer than 10 events."))
                    } else {
                        private$.ageTimeScaleCox(results)
                    }
                }
                private$.checkpoint()

                ## Age Standardization (SMR) ----
                if (self$options$age_adjustment && self$options$age_standardization && !is.null(self$options$age_variable)) {
                    if (private$.isCompetingRisk()) {
                        self$results$ageStandardizationTable$setNote(
                            "cr", .competingRiskUnavailable(.("Age standardization (SMR)"), self))
                    } else {
                        private$.ageStandardization(results)
                    }
                }
                private$.checkpoint()

                ## Age-based plots ----
                # Give them the cleaned frame instead of letting each renderer
                # rebuild one from self$data -- see .setAgePlotState().
                if (self$options$age_adjustment &&
                    (self$options$age_stratified_km || self$options$adjusted_curves)) {
                    private$.setAgePlotState(results)
                }
                private$.checkpoint()

                ## Survival Table ----
                    private$.survTable(results)
                private$.checkpoint()  # Add checkpoint here

                ## Export Survival Data ----
                # Same reason as RMST above: the exported survival estimates come
                # from a survfit built on the 0/1/2 status, which Surv() silently
                # inverts.
                if (isTRUE(self$options$export_survival_data)) {
                    if (private$.isCompetingRisk()) {
                        private$.addNotice(
                            "WARNING",
                            .("Survival data export skipped (competing risks)"),
                            .competingRiskUnavailable(.("Exported survival estimates"), self)
                        )
                    } else {
                        private$.exportSurvivalData(results)
                    }
                }
                private$.checkpoint()  # Add checkpoint here

                ## Parametric Survival Models (flexsurv) ----
                # .parametricSurvival() carries its own .isCompetingRisk() gate.
                if (self$options$use_parametric) {
                    if (private$.lowEventCount && !private$.isCompetingRisk()) {
                        for (tbl in c("parametricModelSummary",
                                      if (isTRUE(self$options$compare_distributions)) "parametricModelComparison"))
                            self$results[[tbl]]$setNote(
                                "lowevents",
                                .("Parametric survival model suppressed: fewer than 10 events."))
                    } else {
                        private$.parametricSurvival(results)
                    }
                }
                private$.checkpoint()  # Add checkpoint here

            },

            ## Calibration, spline, pairwise, bootstrap, person-time and saved columns ----
            .publishSurvivalDiagnostics = function(results) {
                # Calibration uses the selected spline variable as a linear predictor.
                # Apply the same outcome leakage check to both optional models.
                endpoint_vars <- c(self$options$outcome, if (isTRUE(self$options$tint))
                    c(self$options$dxdate, self$options$fudate) else self$options$elapsedtime)
                invalid_spline <- isTRUE(self$options$rcs_analysis) &&
                    !is.null(self$options$rcs_variable) && self$options$rcs_variable %in% endpoint_vars
                if (invalid_spline) {
                    msg <- if (identical(self$options$rcs_variable, self$options$elapsedtime))
                        .("The survival time cannot be used as a spline predictor: it is the outcome, so any association with it is built in.")
                    else .("Select a baseline predictor for the spline. The outcome and dates used to compute follow-up cannot also be predictors.")
                }
                if (self$options$calibration_curves) {
                    if (private$.isCompetingRisk()) {
                        self$results$calibrationTable$setNote(
                            "cr", .competingRiskUnavailable(.("Calibration curves"), self))
                    } else if (invalid_spline) {
                        self$results$calibrationTable$setNote("unavailable", msg)
                        private$.addNotice("WARNING", .("Calibration unavailable"), msg)
                    } else if (!private$.lowEventCount) {
                        private$.calculateCalibration(results)
                    } else {
                        self$results$calibrationTable$setNote(
                            "lowevents",
                            .("Calibration curves suppressed: fewer than 10 events."))
                    }
                    # The reason belongs to the blank risk-group rows as well.
                    for (key in c("cr", "unavailable", "lowevents", "strata_required", "strata_not_found", "constant_strata"))
                        self$results$calibrationGroupTable$setNote(key, self$results$calibrationTable$notes[[key]]$note)
                }
                private$.checkpoint()

                ## Non-Linearity Assessment (RCS) ----
                if (self$options$rcs_analysis && is.null(self$options$rcs_variable))
                    self$results$rcsTestTable$setNote("pending",
                        .("Select a continuous variable to assess with restricted cubic splines."))
                if (self$options$rcs_analysis && !is.null(self$options$rcs_variable)) {
                    if (private$.isCompetingRisk()) {
                        self$results$rcsTestTable$setNote(
                            "cr", .competingRiskUnavailable(.("Restricted cubic spline assessment"), self))
                    } else if (invalid_spline) {
                        self$results$rcsTestTable$setNote("unavailable", msg)
                        private$.addNotice("WARNING", .("RCS analysis unavailable"), msg)
                    } else if (private$.lowEventCount) {
                        for (rn in 1:2) {
                            self$results$rcsTestTable$setRow(rowNo = rn, values = list(
                                model = "", df = "", loglik = "", aic = "", lr_chisq = "",
                                lr_df = "", p_value = "", conclusion = ""))
                        }
                        self$results$rcsTestTable$setNote(
                            "lowevents",
                            .("Restricted cubic spline assessment suppressed: fewer than 10 events."))
                    } else {
                        private$.calculateRCS(results)
                    }
                }
                private$.checkpoint()

                ## Pairwise ----
                if (self$options$pw) {
                    if (private$.isCompetingRisk()) {
                        self$results$pairwiseTable$setNote(
                            "cr", .competingRiskUnavailable(.("Pairwise log-rank comparisons"), self))
                    } else {
                        private$.pairwise(results)
                    }
                }

                ## Weighted Log-Rank Tests ----
                if (self$options$weightedLogRank) {
                    if (private$.isCompetingRisk()) {
                        self$results$weightedLogRankTable$setNote(
                            "cr", .competingRiskUnavailable(.("Weighted log-rank tests"), self))
                    } else {
                        private$.calculateWeightedLogRank(results)
                    }
                }
                private$.checkpoint()

                ## Bootstrap Internal Validation ----
                if (self$options$bootstrapValidation) {
                    if (private$.isCompetingRisk()) {
                        self$results$bootstrapValidationTable$setNote(
                            "cr", .competingRiskUnavailable(.("Bootstrap internal validation"), self))
                    } else if (!private$.lowEventCount) {
                        private$.calculateBootstrapValidation(results)
                    } else {
                        self$results$bootstrapValidationTable$setNote(
                            "lowevents",
                            .("Bootstrap validation suppressed: fewer than 10 events."))
                    }
                }
                private$.checkpoint()

                ## REMARK Checklist ----
                if (self$options$remark_checklist) {
                    private$.generateRemarkChecklist(results)
                }
                private$.checkpoint()

                ## Add the person-time analysis ----
                private$.checkpoint()  # Add checkpoint here

                # Run person-time analysis if enabled
                if (self$options$person_time) {
                    if (private$.isCompetingRisk()) {
                        self$results$personTimeTable$setNote(
                            "cr", .competingRiskUnavailable(.("Person-time incidence rates"), self))
                    } else {
                        private$.personTimeAnalysis(results)
                    }
                }
                
                ## Additional Model Diagnostics ----
                # Note: residual diagnostics are handled within .cox() function
                # when self$options$residual_diagnostics is TRUE



                # Add Calculated Time to Data ----


                if (self$options$tint && self$options$calculatedtime && self$results$calculatedtime$isNotFilled()) {
                    # Unshifted times for every row, so the column never depends on the
                    # landmark, outcome or explanatory options (absent from its clearWith).
                    self$results$calculatedtime$setRowNums(results$calculatedTimeData$row_names)
                    self$results$calculatedtime$setValues(results$calculatedTimeData$mytime)
                }


                # Add Redefined Outcome to Data ----

                # Every source row, because status_factor runs along them. Competing:
                # the Censored/Event/Competing factor, never 0/1/2, which comes back
                # nominal and turns level 2 into censoring. See outcomeorganizer.
                if (self$options$multievent && self$results$outcomeredefined$isNotFilled()) {
                    saved <- private$.eventRecode$status_factor
                    self$results$outcomeredefined$setRowNums(results$calculatedOutcomeData$row_names)
                    self$results$outcomeredefined$setValues(
                        if (is.null(saved)) as.integer(results$calculatedOutcomeData$myoutcome) else saved)
                }

                # Populate explanations if enabled
                private$.populateExplanations()

                # Populate enhanced clinical content
                private$.populateEnhancedClinicalContent()
            },

            .finishSurvivalRun = function(results) {
                tryCatch({
                    n_obs <- nrow(results$cleanData)
                    # Count only primary events (status == 1), matching the event-count
                    # check above. .eventIndicator() returns status >= 1, which would also
                    # count competing events (status 2) in competing-risk mode.
                    n_events <- sum(results$cleanData[[results$name2outcome]] == 1, na.rm = TRUE)
                    event_rate <- if (n_obs > 0) (n_events / n_obs) * 100 else NA_real_
                    private$.addNotice(
                        "INFO",
                        .("Analysis complete"),
                        .fmt(
                            .("Survival analysis completed on {observations} observations with {events} events ({rate}% event rate)."),
                            observations = n_obs,
                            events = n_events,
                            rate = sprintf("%.1f", event_rate)
                        )
                    )
                }, error = function(e) invisible(NULL))
            },

            .run = function() {
                results <- private$.prepareSurvivalRun()
                if (is.null(results)) return()
                private$.noteEventCount(results)
                private$.publishMedianAndRmst(results)
                private$.publishSurvivalEstimates(results)
                private$.publishSurvivalDiagnostics(results)
                private$.finishSurvivalRun(results)
            }

            # RMST Analysis Function ----
            ,
            .calculateRMST = function(results, tau = NULL) {
                # Restricted Mean Survival Time calculation
                #
                # RMST is the area under a Kaplan-Meier curve, so it assumes a
                # single event type. Under the competing-risk 0/1/2 coding
                # survival::Surv() does not error -- it warns "Invalid status
                # value, converted to NA" and remaps 1 to censored, 2 to event and
                # 0 to NA. The table stays populated and looks authoritative while
                # being computed backwards on a shrunken denominator. Refuse here
                # rather than at the call site, so every caller is covered.
                if (private$.isCompetingRisk()) {
                    self$results$rmstTable$setNote(
                        "cr", .competingRiskUnavailable(.("Restricted mean survival time"), self))
                    return(NULL)
                }
                tryCatch({
                    mytime <- results$name1time
                    myoutcome <- results$name2outcome
                    myfactor <- results$name3explanatory
                    mydata <- results$cleanData
                    
                    mydata[[mytime]] <- jmvcore::toNumeric(mydata[[mytime]])
                    
                    # RMST comparisons require a common horizon supported by every
                    # group. A group whose KM curve has already reached S(t) = 0
                    # at its last event supports any horizon beyond that event
                    # (S(u) = 0 identically for u >= t_last).
                    group_levels <- levels(droplevels(factor(mydata[[myfactor]])))
                    group_support <- vapply(group_levels, function(g) {
                        gd <- mydata[mydata[[myfactor]] == g, , drop = FALSE]
                        if (nrow(gd) == 0) return(NA_real_)
                        gmax <- suppressWarnings(max(gd[[mytime]], na.rm = TRUE))
                        if (!is.finite(gmax)) return(NA_real_)
                        gfit <- tryCatch(
                            survival::survfit(survival::Surv(gd[[mytime]], gd[[myoutcome]]) ~ 1),
                            error = function(e) NULL
                        )
                        if (!is.null(gfit) && length(gfit$surv) > 0 &&
                            isTRUE(min(gfit$surv, na.rm = TRUE) <= sqrt(.Machine$double.eps))) {
                            return(Inf)
                        }
                        gmax
                    }, numeric(1))
                    if (all(!is.finite(group_support))) {
                        group_support <- tapply(mydata[[mytime]], mydata[[myfactor]], max, na.rm = TRUE)
                    }
                    max_supported_tau <- min(group_support[!is.na(group_support)])
                    if (!is.finite(max_supported_tau) || max_supported_tau <= 0) {
                        self$results$rmstTable$setNote(
                            "support",
                            .("RMST could not be calculated because no positive follow-up horizon is supported in every group."))
                        return(NULL)
                    }

                    if (is.null(tau)) {
                        tau <- min(
                            as.numeric(stats::quantile(mydata[[mytime]], 0.75,
                                                       na.rm = TRUE, names = FALSE)),
                            max_supported_tau
                        )
                        if (tau <= 0) {
                            self$results$rmstTable$setNote("support",
                                .("The automatic RMST horizon is zero. Specify a positive horizon supported by the observed follow-up."))
                            return(NULL)
                        }
                    } else if (is.finite(tau) && tau > max_supported_tau && tau <= max_supported_tau * (1 + 1e-6)) {
                        tau <- max_supported_tau   # a horizon typed back from the report, rounded at 6 digits
                    } else if (!is.finite(tau) || tau <= 0 || tau > max_supported_tau) {
                        self$results$rmstTable$setNote(
                            "support",
                            sprintf(
                                .("RMST time horizon must be greater than 0 and no larger than %s, the maximum follow-up supported in every group."),
                                base::format(signif(max_supported_tau, 6), trim = TRUE)
                            ))
                        return(NULL)
                    }

                    formula <- .asSurvivalFormula(private$.buildSurvFormula(mytime, myoutcome, myfactor))

                    private$.checkpoint()

                    # Calculate RMST for each group, guarding tau < min(group_time)
                    # where survival:::survmean would otherwise error with
                    # "Truncation point for the mean is < smallest survival".
                    groups <- if (!is.null(myfactor) && myfactor %in% names(mydata)) {
                        levels(droplevels(factor(mydata[[myfactor]])))
                    } else {
                        "Overall"
                    }
                    rmst_values <- numeric(length(groups))
                    rmst_se <- numeric(length(groups))
                    grp_names <- as.character(groups)

                    for (gi in seq_along(groups)) {
                        g_data <- if (!is.null(myfactor) && myfactor %in% names(mydata)) {
                            mydata[mydata[[myfactor]] == groups[gi], , drop = FALSE]
                        } else {
                            mydata
                        }
                        min_obs_t <- suppressWarnings(min(g_data[[mytime]], na.rm = TRUE))
                        if (is.finite(min_obs_t) && tau < min_obs_t) {
                            rmst_values[gi] <- tau
                            rmst_se[gi] <- 0
                        } else {
                            g_fit <- survival::survfit(
                                survival::Surv(g_data[[mytime]], g_data[[myoutcome]]) ~ 1,
                                conf.type = "log-log"
                            )
                            g_tbl <- summary(g_fit, rmean = tau, extend = TRUE)$table
                            rmst_values[gi] <- if (is.matrix(g_tbl)) unname(g_tbl[1, "rmean"]) else unname(g_tbl[["rmean"]])
                            rmst_se[gi] <- if (is.matrix(g_tbl)) unname(g_tbl[1, "se(rmean)"]) else unname(g_tbl[["se(rmean)"]])
                        }
                    }

                    rmst_table <- data.frame(
                        Group = grp_names,
                        # Unrounded: two decimals turned an SE of 0.004 years into 0.00.
                        RMST = rmst_values,
                        SE = rmst_se,
                        # The exact horizon: a rounded one cannot reproduce the estimates beside it.
                        Tau = rep(tau, length(grp_names)),
                        stringsAsFactors = FALSE
                    )

                    # Wald intervals supplied on the unrounded estimate scale and clamped to [0, tau].
                    valid_se <- is.finite(rmst_se) & rmst_se > 0
                    rmst_table$CI_Lower <- ifelse(valid_se, pmax(0, rmst_values - 1.96 * rmst_se), NA_real_)
                    rmst_table$CI_Upper <- ifelse(valid_se, pmin(tau, rmst_values + 1.96 * rmst_se), NA_real_)
                    
                    return(list(
                        table = rmst_table,
                        tau = tau,
                        interpretation = .pasteT(.("Restricted Mean Survival Time (RMST) represents the average survival time up to {tau} {timetypeoutput}. This metric is useful when median survival cannot be estimated (curves don't reach 50%) or when comparing survival over a specific time horizon."), tau = base::format(signif(tau, 6), trim = TRUE), timetypeoutput = .timeUnitWord(self$options$timetypeoutput))
                    ))
                }, error = function(e) {
                    if (identical(e$code, "restart")) stop(e)   # a jamovi restart is not a failure
                    err_msg <- .pasteT(.("Error calculating RMST: {message}"), message = conditionMessage(e))
                    self$results$rmstTable$setNote("unavailable", .rocLabel(err_msg, note = TRUE))
                    private$.addNotice("WARNING", .("RMST calculation unavailable"), err_msg)
                    return(list(
                        table = NULL,
                        tau = NULL,
                        interpretation = err_msg
                    ))
                })
            }
            
            # Median Survival Function ----
            ,
            .medianSurv = function(results) {

                mytime <- results$name1time
                myoutcome <- results$name2outcome
                myfactor <- results$name3explanatory
                myexplanatory_labelled <- results$myexplanatory_labelled

                mydata <- results$cleanData

                mydata[[mytime]] <-
                    jmvcore::toNumeric(mydata[[mytime]])

                ## Median Survival Table ----

                # FIX: Branch logic for competing risk vs standard survival
                if (private$.isCompetingRisk()) {
                    # COMPETING RISK MODE: Use cumulative incidence function
                    # This provides proper handling of competing events

                    cuminc_fit <- private$.competingRiskCumInc(mydata, mytime, myoutcome, myfactor)

                    # Process cumulative incidence by group if factor exists
                    if (!is.null(myfactor) && myfactor %in% names(mydata)) {
                        # Get groups in factor level order
                        groups <- levels(droplevels(factor(mydata[[myfactor]])))

                        # Create results table manually from CIF
                        results2table <- data.frame(
                            factor = character(0),
                            records = numeric(0),
                            events = numeric(0),
                            median = numeric(0),
                            x0_95lcl = numeric(0),
                            x0_95ucl = numeric(0),
                            stringsAsFactors = FALSE
                        )

                        for (group in groups) {
                            # Get CIF for this group and event type 1
                            cif_name <- paste(group, "1", sep = " ")

                            # A cohort with no event of interest has no such curve,
                            # but its records and events still belong in the table.
                            cif_est <- if (cif_name %in% names(cuminc_fit)) cuminc_fit[[cif_name]]$est
                            cif_times <- if (cif_name %in% names(cuminc_fit)) cuminc_fit[[cif_name]]$time

                            # Calculate median: time when CIF reaches 0.5
                            median_time <- NA

                            # CIF quantile CIs require specialized methods
                            # (e.g., bootstrap or Fieller-type intervals);
                            # the Wald approximation median +/- 1.96*SE is not
                            # valid for cumulative incidence quantiles.
                            ci_lower <- NA
                            ci_upper <- NA

                            # Count events and records for this group
                            group_data <- mydata[mydata[[myfactor]] == group, ]
                            n_records <- nrow(group_data)
                            n_events <- sum(group_data[[myoutcome]] == 1, na.rm = TRUE)  # Event of interest only

                            half <- 0.5 - sqrt(.Machine$double.eps)
                            if (length(cif_est) > 0 && any(!is.na(cif_est)) && max(cif_est, na.rm = TRUE) >= half) {
                                median_idx <- which(!is.na(cif_est) & cif_est >= half)[1]
                                candidate <- cif_times[median_idx]
                                max_time_g <- suppressWarnings(max(group_data[[mytime]], na.rm = TRUE))
                                n_at_risk <- sum(group_data[[mytime]] >= candidate, na.rm = TRUE)
                                n_events_at_tail <- sum(group_data[[mytime]] == candidate & group_data[[myoutcome]] == 1, na.rm = TRUE)
                                if (is.finite(max_time_g) && candidate >= max_time_g &&
                                    (n_at_risk <= 1L || n_events_at_tail <= 1L)) {
                                    private$.cifTailRows <- c(private$.cifTailRows, nrow(results2table) + 1L)
                                    prev_est <- if (median_idx > 1L) cif_est[median_idx - 1L] else 0
                                    private$.addNotice(
                                        "WARNING",
                                        .("Competing-risk median reached only at final observation"),
                                        .fmt(.("In group {group}, the cumulative incidence of the event of interest reaches 50% only at the very last observed time ({time} {unit}), stepping from {before}% to {after}% with {atrisk} subject(s) still at risk. That step is driven by the final observation rather than by the cohort, so no median is reported."),
                                             group = as.character(group),
                                             time = base::format(round(candidate, 1), trim = TRUE),
                                             unit = .timeUnitWord(self$options$timetypeoutput),
                                             before = sprintf("%.1f", 100 * prev_est),
                                             after = sprintf("%.1f", 100 * cif_est[median_idx]),
                                             atrisk = n_at_risk)
                                    )
                                } else {
                                    median_time <- candidate
                                }
                            }

                            results2table <- rbind(results2table, data.frame(
                                factor = as.character(group),
                                records = n_records,
                                events = n_events,
                                median = median_time,
                                x0_95lcl = ci_lower,
                                x0_95ucl = ci_upper,
                                stringsAsFactors = FALSE
                            ))
                        }
                    } else {
                        # No grouping variable - overall CIF ("1 1" in cmprsk::cuminc)
                        cif_key <- if ("1 1" %in% names(cuminc_fit)) "1 1" else "1"
                        cif_est <- cuminc_fit[[cif_key]]$est
                        cif_times <- cuminc_fit[[cif_key]]$time

                        median_time <- NA
                        half <- 0.5 - sqrt(.Machine$double.eps)
                        if (length(cif_est) > 0 && any(!is.na(cif_est)) && max(cif_est, na.rm = TRUE) >= half) {
                            median_idx <- which(!is.na(cif_est) & cif_est >= half)[1]
                            candidate <- cif_times[median_idx]
                            max_time_all <- suppressWarnings(max(mydata[[mytime]], na.rm = TRUE))
                            n_at_risk <- sum(mydata[[mytime]] >= candidate, na.rm = TRUE)
                            n_events_at_tail <- sum(mydata[[mytime]] == candidate & mydata[[myoutcome]] == 1, na.rm = TRUE)
                            if (is.finite(max_time_all) && candidate >= max_time_all &&
                                (n_at_risk <= 1L || n_events_at_tail <= 1L)) {
                                private$.cifTailRows <- 1L
                                prev_est <- if (median_idx > 1L) cif_est[median_idx - 1L] else 0
                                private$.addNotice(
                                    "WARNING",
                                    .("Competing-risk median reached only at final observation"),
                                    .fmt(.("The cumulative incidence of the event of interest reaches 50% only at the very last observed time ({time} {unit}), stepping from {before}% to {after}% with {atrisk} subject(s) still at risk. That step is driven by the final observation rather than by the cohort, so no median is reported."),
                                         time = base::format(round(candidate, 1), trim = TRUE),
                                         unit = .timeUnitWord(self$options$timetypeoutput),
                                         before = sprintf("%.1f", 100 * prev_est),
                                         after = sprintf("%.1f", 100 * cif_est[median_idx]),
                                         atrisk = n_at_risk)
                                )
                            } else {
                                median_time <- candidate
                            }
                        }

                        results2table <- data.frame(
                            factor = "Overall",
                            records = nrow(mydata),
                            events = sum(mydata[[myoutcome]] == 1, na.rm = TRUE),
                            median = median_time,
                            x0_95lcl = NA,
                            x0_95ucl = NA,
                            stringsAsFactors = FALSE
                        )
                    }

                } else {
                    # STANDARD SURVIVAL MODE: Use Kaplan-Meier

                    formula <- .asSurvivalFormula(private$.buildSurvFormula(mytime, myoutcome, myfactor))

                    private$.checkpoint()

                    km_fit <- survival::survfit(formula, data = mydata, conf.type = "log-log")

                    grp_max <- if (!is.null(myfactor) && myfactor %in% names(mydata)) {
                        tapply(mydata[[mytime]], droplevels(as.factor(mydata[[myfactor]])),
                               function(x) suppressWarnings(max(x, na.rm = TRUE)))
                    } else {
                        suppressWarnings(max(mydata[[mytime]], na.rm = TRUE))
                    }
                    common_tau <- suppressWarnings(min(grp_max[is.finite(grp_max)]))
                    km_fit_median_df <- if (is.finite(common_tau) && common_tau > 0) {
                        summary(km_fit, rmean = common_tau)
                    } else {
                        summary(km_fit)
                    }





                    tbl_raw <- km_fit_median_df$table
                    if (!is.matrix(tbl_raw)) {
                        tbl_df <- as.data.frame(t(tbl_raw))
                        grp_name <- if (!is.null(myfactor) && myfactor %in% names(mydata)) as.character(mydata[[myfactor]][1]) else "Overall"
                        rownames(tbl_df) <- paste0(myexplanatory_labelled, "=", grp_name)
                    } else {
                        tbl_df <- as.data.frame(tbl_raw)
                    }

                    results1html <- tbl_df %>%
                        janitor::clean_names(dat = ., case = "snake") %>%
                        tibble::rownames_to_column(.data = .)

                results1table <- results1html

                names(results1table)[1] <- "factor"


                results2table <- results1table

                results2table$factor <- .stripPrefix(
                    results1table$factor, paste0(myexplanatory_labelled, "="))
                }

                # At this point, results2table exists for both competing risk and standard survival

                medianTable <- self$results$medianTable
                data_frame <- results2table
                if (!private$.isCompetingRisk() && "events" %in% names(data_frame) && "se_rmean" %in% names(data_frame)) {
                    no_ev_rows <- suppressWarnings(as.numeric(data_frame$events)) == 0
                    no_ev_rows[is.na(no_ev_rows)] <- FALSE
                    if (any(no_ev_rows)) {
                        data_frame$se_rmean[no_ev_rows] <- NA_real_
                        medianTable$setNote("noevents",
                            .("In groups with zero events, the restricted mean equals the longest follow-up and has no standard error."))
                    }
                }
                # rows-in-run: medianTable a competing-risk outcome with one group left has one row, "Overall"
                if (!all(data_frame$factor %in% medianTable$rowKeys)) .deleteTableRows(medianTable)
                for (i in seq_along(data_frame[, 1, drop = TRUE])) {
                    key <- as.character(data_frame$factor[i])
                    # Map columns explicitly to match schema
                    row_values <- list(
                        factor = .rocLabel(data_frame$factor[i], note = FALSE),
                        records = if ("records" %in% names(data_frame)) data_frame$records[i] else NA,
                        events = if ("events" %in% names(data_frame)) data_frame$events[i] else NA,
                        rmean = if ("rmean" %in% names(data_frame)) data_frame$rmean[i] else NA,
                        se_rmean = if ("se_rmean" %in% names(data_frame)) data_frame$se_rmean[i] else NA,
                        median = if ("median" %in% names(data_frame)) data_frame$median[i] else NA,
                        x0_95lcl = if ("x0_95lcl" %in% names(data_frame)) data_frame$x0_95lcl[i] else NA,
                        x0_95ucl = if ("x0_95ucl" %in% names(data_frame)) data_frame$x0_95ucl[i] else NA
                    )
                    .fillRow(medianTable, key, row_values)
                    .footnoteMissingCells(medianTable, key, row_values,
                        if (private$.isCompetingRisk())
                            .("Not computed for the cumulative-incidence median; see the table note.")
                        else .("Not reached or not estimable within the observed follow-up."))
                    if (private$.isCompetingRisk() && is.na(row_values$median) && isTRUE(row_values$events > 0)) {
                        medianTable$addFootnote(
                            rowKey = key, col = "median",
                            if (i %in% private$.cifTailRows)
                                .("Cumulative incidence first reached 50% at the final observation. The median is withheld because this crossing depends on a single event.")
                            else .("Cumulative incidence did not reach 50% within the observed follow-up.")
                        )
                    }
                }
                private$.footnoteUnfilled("medianTable", data_frame$factor, "records")

                # Add note for competing risk median CI limitation
                if (private$.isCompetingRisk()) {
                    medianTable$setNote("crci",
                        .("Confidence intervals for competing risk median times are not available (CIF quantile CIs require specialized methods such as bootstrap)."))
                    medianTable$setNote("no_target", if (sum(results2table$events) == 0)
                        .("No event of interest was observed, so its cumulative incidence is zero throughout follow-up and no time can be reported."))
                    medianTable$setNote("cr_timepoints", if (!isTRUE(self$options$cif_all_causes))
                        .("Time-point estimates in competing-risks mode are cumulative incidences; turn on 'All event types at selected times' to show them."))
                    # Gray's test is the between-group comparison in this mode
                    # (Cox / log-rank / pairwise are refused); cuminc() already
                    # computed it, so show it rather than leave no inference at all.
                    gray <- cuminc_fit$Tests
                    if (is.matrix(gray) && "1" %in% rownames(gray)) {
                        medianTable$setNote("gray",
                            .fmt(.("Gray's test for equality of cumulative incidence of the event of interest across groups: chi-square = {stat}, df = {df}, {p}."),
                                 stat = sprintf("%.2f", gray["1", "stat"]),
                                 df = as.integer(gray["1", "df"]),
                                 p = .pValueText(gray["1", "pv"])))
                    }
                }

                # Pre-calculated time carries no unit, so the setting only names it.
                medianTable$setNote("time_unit", if (!isTRUE(self$options$tint)) sprintf(
                    .('Pre-calculated elapsed time is used exactly as supplied; no unit conversion is performed. The analysis assumes "%s" is the unit "%s" is already recorded in, and labels results and default plot axes accordingly; time points you enter are read in that unit as typed. If that is not the unit of your data, change "Time Type in Output".'),
                    .timeUnitWord(self$options$timetypeoutput), .rocLabel(self$options$elapsedtime, note = TRUE)))
                # Restrict every group's mean to the shortest group's longest follow-up
                # (the common horizon reached by every group) instead of carrying a
                # shorter-followed censored arm flat across unobserved time.
                medianTable$setNote("rmean", if (!private$.isCompetingRisk()) .fmt(
                    .("Restricted mean: mean survival time up to {tau}, the shortest group's longest follow-up (the common horizon reached by every group, matching the RMST table)."),
                    tau = base::format(signif(if (exists("common_tau") && is.finite(common_tau) && common_tau > 0) common_tau else max(results$cleanData[[results$name1time]], na.rm = TRUE), 6), trim = TRUE)))
                medianTable$setNote("ci_method", if (!private$.isCompetingRisk())
                    .("Confidence intervals use the complementary log-log transformation with Greenwood's variance, as in Single Arm Survival."))

                # Zero events in a group: the KM curve never drops, the median is
                # undefined and any HR against it is degenerate. Say so up front.
                zero_groups <- results2table$factor[
                    !is.na(results2table$events) & as.numeric(results2table$events) == 0]
                if (length(zero_groups) > 0 && nrow(results2table) > 1) {
                    private$.addNotice(
                        "WARNING",
                        .("No events in one or more groups"),
                        .fmt(
                            .("Group(s) with zero events: {groups}. Their median is undefined and hazard ratios involving them are not estimable (the estimate diverges); compare these groups descriptively."),
                            groups = paste(zero_groups, collapse = ", ")
                        ))
                }

                ## Median Survival Summary ----

                # survfit may return character "NA" values for undefined
                # medians/CIs in very small or single-group datasets. Coerce
                # explicitly before formatting; round("NA") raises and used to
                # abort an otherwise valid descriptive analysis.
                median_num <- suppressWarnings(as.numeric(results2table$median))
                lower_num <- suppressWarnings(as.numeric(results2table$x0_95lcl))
                upper_num <- suppressWarnings(as.numeric(results2table$x0_95ucl))

                km_fit_median_definition <- vapply(
                    seq_len(nrow(results2table)),
                    function(i) {
                        factor_label <- .pasteT(.("{variable} is {level}"),
                            variable = self$options$explanatory, level = as.character(results2table$factor[i]))

                        if (private$.isCompetingRisk()) {
                            if (i %in% private$.cifTailRows)
                                return(private$.cifTailSummary(results2table$factor[i]))
                            return(if (is.finite(median_num[i]))
                                sprintf(.("When %s, the cumulative incidence of the event of interest reached 50%% at %.1f %s."),
                                        factor_label, median_num[i], .timeUnitWord(self$options$timetypeoutput))
                            else .pasteT(.("When {factorLabel}, the cumulative incidence of the event of interest did not reach 50% during observed follow-up."), factorLabel = factor_label))
                        }

                        if (!is.finite(median_num[i])) {
                            return(.pasteT(.("When {factorLabel}, median survival is undefined because the survival curve does not fall to 0.5 during observed follow-up."), factorLabel = factor_label))
                        }

                        # One sentence per case; the opening bracket is a value because jmvcore's
                        # translator cuts an untranslated string at " [".
                        if (is.finite(lower_num[i]) && is.finite(upper_num[i])) {
                            .pasteT(.("When {factorLabel}, median survival is {median} {lb}{lower} - {upper}, 95% CI] {unit}."),
                                    factorLabel = factor_label, median = sprintf("%.1f", median_num[i]), lb = "[",
                                    lower = sprintf("%.1f", lower_num[i]), upper = sprintf("%.1f", upper_num[i]),
                                    unit = .timeUnitWord(self$options$timetypeoutput))
                        } else if (is.finite(lower_num[i])) {
                            .pasteT(.("When {factorLabel}, median survival is {median} {lb}{lower} - not reached, 95% CI] {unit}."),
                                    factorLabel = factor_label, median = sprintf("%.1f", median_num[i]), lb = "[",
                                    lower = sprintf("%.1f", lower_num[i]),
                                    unit = .timeUnitWord(self$options$timetypeoutput))
                        } else {
                            .pasteT(.("When {factorLabel}, median survival is {median} {lb}95% CI not estimable] {unit}."),
                                    factorLabel = factor_label, median = sprintf("%.1f", median_num[i]), lb = "[",
                                    unit = .timeUnitWord(self$options$timetypeoutput))
                        }
                    },
                    character(1)
                )

                km_fit_median_definition <- paste0(km_fit_median_definition, private$.landmarkSuffix())

                if (private$.isCompetingRisk()) {
                    medianSummary <- c(
                        km_fit_median_definition,
                        .("In competing-risks mode, the median time is the earliest time at which the cause-specific Aalen-Johansen cumulative incidence reaches 50%."),
                        .("Confidence intervals for competing-risk median times are not available in this table; see the Cumulative Incidence Table for point-wise 95% confidence intervals and Gray's test for group comparison.")
                    )
                } else {
                    # Under censoring the median is where the KM curve reaches 50%, not where
                    # half the subjects had the event (same wording as Single Arm Survival).
                    medianSummary <- c(km_fit_median_definition,
                                       if (any(is.finite(median_num))) c(
                                           .("The Kaplan-Meier median is the first time at which estimated event-free probability is 50% or lower; if the curve is exactly 50% over an interval, the midpoint of that interval is reported."),
                                           .("Because the curve changes in steps, it need not equal exactly 50%; this is a cohort-level estimate, not a prediction that exactly half of individual patients survive beyond that time.")),
                                       .("Note: Confidence intervals are calculated on the complementary log-log scale (conf.type = 'log-log') using Greenwood's variance estimate, which keeps them inside 0 to 1.")
                                       )
                }

                self$results$medianSummary$setContent(medianSummary)
            }

            ## Cox Regression Function ----
            ,
            # .cox() only orders the phases; each phase below is a helper with its inputs as arguments (no
            # method over 350 lines)
            .cox = function(results) {
                ### Cox Regression ----

                if (private$.isCompetingRisk()) return()

                input <- private$.coxInput(results)
                if (is.null(input)) return()
                mydata <- input$data
                myfactor <- input$group
                strata_var <- input$strata$key

                private$.noteCoxEventsPerVariable(mydata, input$outcome, myfactor)
                tCox <- private$.fitCoxTable(mydata, input$response, myfactor)
                check <- private$.checkCoxConvergence(mydata, input$response, myfactor)
                shown_model <- check$model
                narrative_model <- check$model
                diverged <- check$diverged

                # Manually calculate and override stratified HRs if strata requested
                strat_applied <- FALSE
                if (!is.null(strata_var) && strata_var %in% names(mydata)) {
                    rows <- private$.stratifyCoxRows(tCox, mydata, input$response, myfactor, strata_var, diverged)
                    strat_applied <- rows$applied
                    if (strat_applied) shown_model <- rows$model
                    diverged <- rows$diverged
                    metrics <- private$.stratifyCoxMetrics(rows$tCox, mydata, input$response, myfactor, input$strata,
                                                           strat_applied, input$n_before_strata)
                    tCox <- metrics$tCox
                    if (!is.null(metrics$model)) narrative_model <- metrics$model
                }

                nonest_levels <- private$.nonEstimableCoxLevels(mydata, input$outcome, myfactor, diverged)
                tCox <- private$.blankCoxLevels(tCox, myfactor, nonest_levels)
                private$.keepCoxNarrative(narrative_model, mydata, myfactor, nonest_levels)

                # Restore original variable names in Cox regression table
                if (!is.null(tCox[[1]]) && nrow(tCox[[1]]) > 0) {
                    labelled_data <- private$.getData()
                    original_names_mapping <- labelled_data$original_names_mapping
                    tCox[[1]] <- .restoreOriginalNamesInSurvivalTable(tCox[[1]], original_names_mapping)
                }

                private$.publishCoxMetrics(tCox, nonest_levels)
                private$.fillCoxTable(tCox, private$.coxRatios(shown_model, myfactor))
                private$.publishCoxSummary(tCox, strat_applied, input$strata)
                if (self$options$ph_cox || self$options$residual_diagnostics)
                    private$.publishCoxDiagnostics(input, results$name3explanatory)
            },

            # The cleaned rows, names and strata of the Cox model; NULL when it cannot be fitted (the table says why).
            .coxInput = function(results) {
                mytime <- results$name1time
                mytime <- jmvcore::constructFormula(terms = mytime)

                myoutcome <- results$name2outcome
                myoutcome <-
                    jmvcore::constructFormula(terms = myoutcome)


                myfactor <- results$name3explanatory
                myfactor <-
                    jmvcore::constructFormula(terms = myfactor)

                mydata <- results$cleanData

                mydata[[mytime]] <-
                    jmvcore::toNumeric(mydata[[mytime]])

                myformula <- private$.buildSurvFormula(mytime, myoutcome, ns_prefix = FALSE)

                n_before_strata <- nrow(mydata)
                strata_info <- private$.coxStrata(mydata, myfactor, "coxTable")
                if (is.null(strata_info)) return(NULL)
                mydata <- strata_info$data

                private$.checkpoint()

                if (length(unique(mydata[[myfactor]])) < 2) {
                    self$results$coxTable$setNote(
                        "single_group",
                        .("Cox regression requires at least two observed groups. Descriptive survival results remain available.")
                    )
                    return(NULL)
                }
                list(data = mydata, time = mytime, outcome = myoutcome, group = myfactor, response = myformula,
                     strata = strata_info, n_before_strata = n_before_strata)
            },

            .noteCoxEventsPerVariable = function(mydata, myoutcome, myfactor) {
                # EPV (events per variable) check
                n_events_cox <- sum(mydata[[myoutcome]] == 1, na.rm = TRUE)
                n_levels <- length(unique(mydata[[myfactor]])) - 1  # df for factor
                if (n_levels > 0) {
                    epv <- n_events_cox / n_levels
                    if (epv < 5) {
                        self$results$coxTable$setNote("epv_critical",
                            sprintf(.("Events per variable = %.1f (< 5). Cox model is likely unreliable; consider reducing categories or increasing sample size."), epv))
                    } else if (epv < 10) {
                        self$results$coxTable$setNote("epv_warning",
                            sprintf(.("Events per variable = %.1f (< 10). Cox model may be unstable; interpret hazard ratios with caution."), epv))
                    }
                }
            },

            # finalfit's table and metrics line. Always unstratified factors: a strata() term gives finalfit
            # 'not found' or C-stack errors.
            .fitCoxTable = function(mydata, myformula, explanatory_formula) {
                # cont_cut = 0 is load-bearing: it stops finalfit re-deriving a
                # coding of its own. .cleandata() has already applied finalfit's
                # own < 5 distinct values rule to the shared column, so every
                # engine below (the convergence probe, the stratified re-fit,
                # cox.zph, the age-adjusted models) fits exactly this coding.
                # finalfit prints a column's label where there is one. The rows are matched by the
                # column's own name below (.blankCoxLevels()), so it gets no label here; the name
                # the user typed is put back at the end.
                for (v in names(mydata)) attr(mydata[[v]], "label") <- NULL
                tCox <- suppressWarnings(.finalfitTable(
                    .data = mydata,
                    dependent = myformula,
                    explanatory = explanatory_formula,
                    metrics = TRUE,
                    cont_cut = 0
                ))

                # setNote unconditionally (NULL clears) so the note cannot survive
                # a switch to a different explanatory variable.
                self$results$coxTable$setNote(
                    "coerced_to_factor",
                    if (is.null(private$.explanatoryCoercedLevels)) NULL else sprintf(
                        .("%s was supplied as a numeric column with only %d distinct values, so it is analyzed as a categorical variable throughout: every hazard ratio compares one level with the reference level, not a one-unit increase. To model it as a linear trend instead, use Survival Analysis for Continuous Variable."),
                        .rocLabel(self$options$explanatory, note = TRUE),
                        private$.explanatoryCoercedLevels
                    )
                )
                tCox
            },

            # The same model fitted directly: finalfit hides its warnings. Returns the model and the terms
            # whose estimates diverged.
            .checkCoxConvergence = function(mydata, myformula, explanatory_formula) {
                # Cox model convergence check (capture warnings for monotone likelihood / divergence)
                cox_narrative_model <- NULL
                cox_conv_warnings <- character(0)
                cox_diverged_terms <- character(0)
                self$results$coxTable$getColumn("hr")$setTitle(.("HR"))
                self$results$coxTable$getColumn("HR_univariable")$setTitle(.("HR (Univariable)"))
                self$results$coxTable$setNote("convergence", NULL)
                self$results$coxTable$setNote("convergence_skipped", NULL)
                tryCatch({
                    cox_check_formula <- .asSurvivalFormula(paste(myformula, "~", explanatory_formula))
                    cox_check_model <- withCallingHandlers(
                        survival::coxph(cox_check_formula, data = mydata),
                        warning = function(w) {
                            cox_conv_warnings <<- c(cox_conv_warnings, conditionMessage(w))
                            invokeRestart("muffleWarning")
                        }
                    )
                    cox_narrative_model <- cox_check_model
                    cf_chk <- stats::coef(cox_check_model)
                    se_chk <- tryCatch(sqrt(diag(stats::vcov(cox_check_model))), error = function(e) rep(NA_real_, length(cf_chk)))
                    conv_fail <- .coxConvergenceFailures(cox_conv_warnings)
                    div_mask <- !is.finite(cf_chk) | abs(cf_chk) > 15 | !is.finite(se_chk) | se_chk > 15
                    if (any(div_mask)) {
                        cox_diverged_terms <- unique(c(cox_diverged_terms, names(cf_chk)[div_mask]))
                    }
                    if ((!is.null(cox_check_model$iter) && cox_check_model$iter >= 20) ||
                        length(conv_fail) > 0 || length(cox_diverged_terms) > 0) {
                        self$results$coxTable$setNote("convergence",
                            .("Cox model did not converge cleanly or showed monotone likelihood / complete separation. Divergent hazard ratios, confidence intervals, and p-values are withheld; compare groups with the log-rank or pairwise tests."))
                    }
                }, error = function(e) {
                    self$results$coxTable$setNote("convergence_skipped",
                        .("Cox convergence check could not be performed. Review model metrics carefully."))
                })
                list(model = cox_narrative_model, diverged = cox_diverged_terms)
            },

            # Replaces the table's hazard ratios by the stratified ones, matched level by level.
            .stratifyCoxRows = function(tCox, mydata, myformula, explanatory_formula, strata_var, cox_diverged_terms) {
                strat_applied <- FALSE
                factors_list <- trimws(unlist(strsplit(explanatory_formula, "\\+")))
                for (var in factors_list) {
                    strat_warnings <- character(0)
                    strat_form <- .asSurvivalFormula(paste(myformula, "~", var, "+ strata(", jmvcore::composeTerm(strata_var), ")"))
                    strat_mod <- try(withCallingHandlers(
                        survival::coxph(strat_form, data = mydata),
                        warning = function(w) {
                            strat_warnings <<- c(strat_warnings, conditionMessage(w))
                            invokeRestart("muffleWarning")
                        }
                    ), silent = TRUE)
                    if (!inherits(strat_mod, "try-error")) {
                        mod_sum <- summary(strat_mod)
                        coefs <- mod_sum$coefficients
                        cis <- mod_sum$conf.int
                        strat_conv_fail <- .coxConvergenceFailures(strat_warnings)
                        for (i in seq_len(nrow(coefs))) {
                            term_name <- rownames(coefs)[i]
                            cf_i <- coefs[i, 1]
                            se_i <- coefs[i, 3]
                            is_div <- !is.finite(cf_i) || abs(cf_i) > 15 || !is.finite(se_i) || se_i > 15 ||
                                !is.finite(cis[i, 3]) || !is.finite(cis[i, 4]) ||
                                (length(strat_conv_fail) > 0 && abs(cf_i) > 10)
                            if (is_div) {
                                cox_diverged_terms <- unique(c(cox_diverged_terms, term_name))
                            }
                            hr <- sprintf("%.2f", cis[i, 1])
                            lower <- sprintf("%.2f", cis[i, 3])
                            upper <- sprintf("%.2f", cis[i, 4])
                            pval <- coefs[i, 5]
                            formatted_hr <- if (is_div) "" else sprintf("%s (%s-%s, %s)", hr, lower, upper, .pValueText(pval))
                            level_name <- .stripPrefix(term_name, var)
                            var_col <- as.character(tCox[[1]][, 1])
                            var_col[var_col == ""] <- NA_character_
                            for (k in seq_along(var_col))
                                if (is.na(var_col[k]) && k > 1) var_col[k] <- var_col[k - 1]

                            idx <- which(var_col == var &
                                         as.character(tCox[[1]][, 2]) == level_name)
                            if (length(idx) >= 1) {
                                tCox[[1]][idx[1], 4] <- formatted_hr
                                tCox[[1]][idx[1], 5] <- formatted_hr
                                strat_applied <- TRUE
                            }
                        }
                        if (length(strat_conv_fail) > 0 || length(cox_diverged_terms) > 0) {
                            self$results$coxTable$setNote("convergence",
                                .("Stratified Cox model did not converge cleanly or showed monotone likelihood / complete separation. Divergent hazard ratios, confidence intervals, and p-values are withheld; compare groups with the log-rank or pairwise tests."))
                        }
                    }
                }
                list(tCox = tCox, model = strat_mod, applied = strat_applied, diverged = cox_diverged_terms)
            },

            # Replaces the metrics line by the stratified model's; `model` stays NULL when that model is not the
            # one shown.
            .stratifyCoxMetrics = function(tCox, mydata, myformula, explanatory_formula, strata_info,
                                           strat_applied, n_before_strata) {
                strata_var <- strata_info$key
                # Update model metrics for multivariable stratified model
                multi_form <- .asSurvivalFormula(paste(myformula, "~", explanatory_formula, "+ strata(", jmvcore::composeTerm(strata_var), ")"))
                multi_mod <- try(survival::coxph(multi_form, data = mydata), silent = TRUE)
                if (!inherits(multi_mod, "try-error") && isTRUE(strat_applied)) {
                    s_multi <- summary(multi_mod)
                    conc_str <- if (!is.null(s_multi$concordance)) {
                        .pasteT(.("Concordance = {value} (SE = {se})"),
                             value = round(unname(s_multi$concordance[1]), 3),
                             se = round(unname(s_multi$concordance[2]), 3))
                    } else ""
                    rsq_str <- if (!is.null(s_multi$rsq)) {
                        sprintf(.("R-square = %s ( Max possible = %s )"),
                                round(s_multi$rsq[1], 3),
                                round(s_multi$rsq[2], 3))
                    } else ""
                    lrt_p <- s_multi$logtest["pvalue"]
                    lrt_str <- .pasteT(.("Likelihood ratio test = {stat} (df = {df}, {p})"),
                                    stat = round(unname(s_multi$logtest["test"]), 2),
                                    df = as.integer(round(s_multi$logtest["df"])),
                                    p = .pValueText(unname(lrt_p)))
                    # The columns hold the stratified estimate now; their titles say so.
                    for (column in c("hr", "HR_univariable"))
                        self$results$coxTable$getColumn(column)$setTitle(.("HR (stratified)"))
                    strat_counts <- .pasteT(
                        .("Number in dataframe = {nData}, Number in model = {nModel}, Missing = {nMissing}, Number of events = {nEvents}"),
                        nData = n_before_strata, nModel = s_multi$n,
                        nMissing = n_before_strata - s_multi$n, nEvents = s_multi$nevent)
                    # Absent metrics ("") are dropped, not left as ", , ". .pasteT, not .fmt:
                    # a strata name with braces must stay literal.
                    strat_metrics <- paste(Filter(nzchar, c(strat_counts, conc_str, rsq_str, lrt_str)), collapse = ", ")
                    tCox[[2]][[1]] <- .pasteT(.("Stratified by {strata}: {metrics}"),
                                           strata = htmltools::htmlEscape(strata_info$label), metrics = strat_metrics)
                } else if (!isTRUE(strat_applied)) {
                    # Never claim stratification that was not applied.
                    tCox[[2]][[1]] <- .pasteT(.("NOT stratified (the stratified estimates could not be matched to the table) - {v1}"), v1 = tCox[[2]][[1]])
                }
                list(tCox = tCox, model = if (!inherits(multi_mod, "try-error") && isTRUE(strat_applied)) multi_mod)
            },

            .nonEstimableCoxLevels = function(mydata, myoutcome, myfactor, cox_diverged_terms) {
                # A level with zero events or complete separation makes the partial
                # likelihood monotone: the coefficient diverges and its Wald CI
                # (0 to Inf) and p (near 1) carry no information. Blank those rows
                # and exclude them from narrative summaries.
                ev_by_level <- tapply(mydata[[myoutcome]] == 1, factor(mydata[[myfactor]]), sum, na.rm = TRUE)
                cox_levels <- levels(factor(mydata[[myfactor]]))
                div_levels <- if (length(cox_diverged_terms) > 0) .stripPrefix(cox_diverged_terms, myfactor) else character(0)
                nonest_levels <- unique(c(
                    if (isTRUE(ev_by_level[[cox_levels[1]]] == 0)) cox_levels[-1]
                    else names(ev_by_level)[ev_by_level == 0],
                    intersect(div_levels, cox_levels)
                ))
                private$.coxNonEstLevels <- nonest_levels
                self$results$coxTable$setNote("not_estimable", if (length(nonest_levels) > 0) .fmt(
                    .("Hazard ratio not estimable for {levels}: zero events or complete separation makes the Cox estimate diverge, so its confidence interval and p-value carry no information. Compare the groups with the log-rank test or the pairwise comparisons."),
                    levels = paste(.rocLabel(nonest_levels, note = TRUE), collapse = ", ")))
                nonest_levels
            },

            .blankCoxLevels = function(tCox, myfactor, nonest_levels) {
                if (length(nonest_levels) > 0) {
                    var_col <- as.character(tCox[[1]][, 1])
                    var_col[var_col == ""] <- NA_character_
                    for (k in seq_along(var_col))
                        if (is.na(var_col[k]) && k > 1) var_col[k] <- var_col[k - 1]
                    blank_rows <- which(var_col == myfactor &
                                        as.character(tCox[[1]][, 2]) %in% nonest_levels)
                    tCox[[1]][blank_rows, 4] <- ""
                    tCox[[1]][blank_rows, 5] <- ""
                }
                tCox
            },

            # The estimates that the narrative panels quote.
            .keepCoxNarrative = function(cox_narrative_model, mydata, myfactor, nonest_levels) {
                if (is.null(cox_narrative_model)) return(invisible(NULL))
                model_summary <- summary(cox_narrative_model)
                cis <- model_summary$conf.int
                coefs <- model_summary$coefficients
                model_levels <- cox_narrative_model$xlevels[[myfactor]]
                terms <- .stripPrefix(rownames(coefs), myfactor)
                treatment_contrast <- identical(
                    cox_narrative_model$contrasts[[myfactor]], "contr.treatment") &&
                    model_levels[1] %in% as.character(mydata[[myfactor]]) &&
                    all(!is.na(coefs[, "coef"]))
                comparison <- ifelse(treatment_contrast & terms %in% model_levels[-1],
                    paste0(self$options$explanatory, ": ", terms, " vs ", model_levels[1]),
                    .pasteT(.("{variable}: {term} (model contrast)"), variable = self$options$explanatory, term = terms))
                private$.coxNarrativeData <- data.frame(
                    comparison = comparison,
                    hr = cis[, "exp(coef)"],
                    hrLower = cis[, "lower .95"],
                    hrUpper = cis[, "upper .95"],
                    hrp = coefs[, "Pr(>|z|)"],
                    n = cox_narrative_model$n,
                    stringsAsFactors = FALSE
                )
                nonest_terms <- (treatment_contrast & terms %in% nonest_levels) |
                    !is.finite(coefs[, "coef"]) | abs(coefs[, "coef"]) > 15 |
                    !is.finite(coefs[, "se(coef)"]) | coefs[, "se(coef)"] > 15 |
                    !is.finite(cis[, "upper .95"])
                private$.coxNarrativeData <- private$.coxNarrativeData[!nonest_terms, , drop = FALSE]
            },

            .publishCoxMetrics = function(tCox, nonest_levels) {
                # paste0, not glue: the metrics line carries the strata column
                # name, and glue would evaluate any {...} in it as R code.
                tCoxtext2 <- paste0("<br><b>", .("Model Metrics:"), "</b> ",
                                    .coxMetricsText(.tidyFinalfitMetrics(unlist(tCox[[2]]))),
                                    "<br>")
                # Monotone likelihood: the LR test and concordance stay valid
                # (Heinze & Schemper 2001); only the Wald results for those levels do not.
                if (length(nonest_levels) > 0) {
                    tCoxtext2 <- paste0(tCoxtext2, htmltools::htmlEscape(.fmt(
                        .("The hazard ratio for {levels} could not be estimated. The likelihood ratio test and concordance remain valid; Wald confidence intervals and p-values for that level do not."),
                        levels = paste(nonest_levels, collapse = ", "))), "<br>")
                }

                if (self$options$uselandmark) {

                  landmark <- jmvcore::toNumeric(self$options$landmark)

                  tCoxtext2 <- paste0(tCoxtext2,
                                      sprintf(.("<br><b>Landmark analysis at %s %s.</b>"),
                                              format(landmark),
                                              .timeUnitWord(self$options$timetypeoutput)),
                                      " ", .("All times reported here are measured FROM the landmark, not from study entry, and all estimates are conditional on being event-free at the landmark. They are not comparable with unlandmarked survival times.")
                  )
                }


                self$results$tCoxtext2$setContent(tCoxtext2)
            },

            # Unrounded hazard ratio, 95% limits and p-value of each level, from the model itself.
            .coxRatios = function(model, myfactor) {
                if (is.null(model)) return(NULL)
                fit <- summary(model)
                list(level = .stripPrefix(rownames(fit$conf.int), myfactor),
                     values = cbind(fit$conf.int[, c(1, 3, 4), drop = FALSE], fit$coefficients[, 5]))
            },

            # The number cells of one estimate; without one they are blank.
            .ratioCells = function(values = rep(NA_real_, 4L), prefix = "") {
                cells <- lapply(unname(values), function(v) if (is.finite(v)) v else "")
                stats::setNames(cells, paste0(prefix, c("hr", "lower", "upper", "p")))
            },

            .fillCoxTable = function(tCox, ratios) {
                tCox_df <-
                    tibble::as_tibble(tCox[[1]], .name_repair = "minimal") %>%
                    janitor::clean_names(dat = ., case = "snake")


                ## Cox-Regression Table ----

                coxTable <- self$results$coxTable

                data_frame <- tCox_df

                names(data_frame) <- c("Explanatory",
                                       "Levels",
                                       "all",
                                       "HR_univariable",
                                       "HR_multivariable")

                for (i in seq_along(data_frame[, 1, drop = TRUE])) {
                    # Map columns explicitly to match schema
                    row_values <- list(
                        Explanatory = if ("Explanatory" %in% names(data_frame)) .rocLabel(data_frame$Explanatory[i], note = FALSE) else NA,
                        Levels = if ("Levels" %in% names(data_frame)) .rocLabel(data_frame$Levels[i], note = FALSE) else NA,
                        all = if ("all" %in% names(data_frame)) data_frame$all[i] else NA,
                        HR_univariable = if ("HR_univariable" %in% names(data_frame)) data_frame$HR_univariable[i] else NA
                    )
                    key <- as.character(data_frame$Levels[i])
                    # A reference level ("-") and a withheld estimate ("") have no numbers. A numeric variable is one
                    # row without a level name.
                    at <- if (row_values$HR_univariable %in% c("-", "", NA)) NA_integer_
                        else if (identical(ratios$level, "")) 1L else match(key, ratios$level)
                    numbers <- if (is.na(at)) private$.ratioCells() else private$.ratioCells(ratios$values[at, ])
                    .fillRow(coxTable, key, c(row_values, numbers))
                    if (identical(row_values$HR_univariable, "-"))
                        coxTable$addFootnote(rowKey = key, col = "hr", note = .("Reference level"))
                }
                private$.footnoteUnfilled("coxTable", as.character(data_frame$Levels), "all")

                # Extreme HR detection
                tryCatch({
                    hr_strings <- data_frame$HR_univariable[data_frame$HR_univariable != "-"]
                    hr_numeric <- suppressWarnings(as.numeric(gsub("^([0-9.]+).*", "\\1", hr_strings)))
                    hr_numeric <- hr_numeric[!is.na(hr_numeric)]
                    if (length(hr_numeric) > 0) {
                        if (any(hr_numeric > 10 | hr_numeric < 0.1)) {
                            coxTable$setNote("extreme_hr",
                                .("Some hazard ratios are extreme (HR > 10 or < 0.1), which may indicate sparse data, complete separation, or data quality issues. Verify group sizes and event counts."))
                        }
                    }
                }, error = function(e) {
                    # Silently skip HR check on parse failure
                })
            },

            .publishCoxSummary = function(tCox, strat_applied, strata_info) {
                tCox_df <-
                    tibble::as_tibble(tCox[[1]], .name_repair = "minimal") %>%
                    janitor::clean_names(dat = ., case = "snake")

                names(tCox_df) <- c("Explanatory",
                                    "Levels",
                                    "all",
                                    "HR_univariable",
                                    "HR_multivariable")


                # https://stackoverflow.com/questions/38470355/r-fill-empty-cell-with-value-of-last-non-empty-cell

                while (length(ind <-
                              which(tCox_df$Explanatory == "")) > 0) {
                    tCox_df$Explanatory[ind] <- tCox_df$Explanatory[ind - 1]
                }

                # https://stackoverflow.com/questions/51180290/mutate-by-group-in-r

                tCox_df %>%
                    dplyr::group_by(Explanatory) %>%
                    dplyr::mutate(firstlevel = dplyr::first(Levels)) %>%
                    dplyr::mutate(
                        coxdescription = .pasteT(.("For {Explanatory}, the {Levels} group had an estimated hazard ratio of {HRUnivariable} relative to the reference group ({firstlevel}). A hazard ratio is a ratio of instantaneous event rates among those still at risk, not a ratio of cumulative risks, and it assumes the ratio stays constant over follow-up. If the confidence interval includes 1, the data are compatible with no difference in hazard."), Explanatory = Explanatory, Levels = Levels, HRUnivariable = HR_univariable, firstlevel = firstlevel)
                    ) %>%
                    dplyr::filter(HR_univariable != '-', HR_univariable != '') %>%
                    dplyr::pull(coxdescription) -> coxSummary




                coxSummary <- unlist(coxSummary)

                coxSummary <- c(coxSummary, if (strat_applied)
                                .pasteT(.("A hazard ratio greater than 1 indicates a higher event rate than the reference group, and less than 1 a lower event rate. These hazard ratios are stratified by {strataVar}: each stratum has its own baseline hazard, and no other variable is adjusted for. They are associations estimated from observational data, not causal effects, and they assume proportional hazards within strata over the follow-up period."), strataVar = strata_info$label)
                                else
                                .("A hazard ratio greater than 1 indicates a higher event rate than the reference group, and less than 1 a lower event rate. These are unadjusted, univariable associations estimated from observational data: they are not adjusted for confounding, they are not causal effects, and they assume proportional hazards over the follow-up period.")
                )
                coxSummary[length(coxSummary)] <- paste0(coxSummary[length(coxSummary)], private$.landmarkSuffix())

                self$results$coxSummary$setContent(coxSummary)
            },

            # Proportional hazards test and residuals, both from one refit of the model shown.
            .publishCoxDiagnostics = function(input, source_name) {
                mydata <- input$data
                mytime <- input$time
                myoutcome <- input$outcome
                myfactor <- input$group
                strata_var <- input$strata$key

                mydata[[mytime]] <- jmvcore::toNumeric(mydata[[mytime]])

                if (!is.null(strata_var) && strata_var %in% names(mydata)) {
                    formula <- .asSurvivalFormula(paste(
                        private$.buildSurvFormula(mytime, myoutcome),
                        "~", .escapeVariableNames(myfactor),
                        "+ strata(", jmvcore::composeTerm(strata_var), ")"
                    ))
                } else {
                    formula <- .asSurvivalFormula(private$.buildSurvFormula(mytime, myoutcome, myfactor))
                }

                private$.checkpoint()  # Add checkpoint here

                cox_ph_warnings <- character(0)
                cox_model <- withCallingHandlers(
                    survival::coxph(formula, data = mydata),
                    warning = function(w) {
                        cox_ph_warnings <<- c(cox_ph_warnings, conditionMessage(w))
                        invokeRestart("muffleWarning")
                    }
                )
                display_map <- stats::setNames(self$options$explanatory, source_name)

                if (self$options$ph_cox)
                    private$.publishPhTest(cox_model, cox_ph_warnings, display_map)
                if (self$options$residual_diagnostics)
                    private$.publishResiduals(cox_model, mydata, display_map)
            },

            .publishPhTest = function(cox_model, cox_ph_warnings, display_map) {
                cf_ph <- stats::coef(cox_model)
                se_ph <- tryCatch(sqrt(diag(stats::vcov(cox_model))), error = function(e) rep(NA_real_, length(cf_ph)))
                ph_diverged <- length(.coxConvergenceFailures(cox_ph_warnings)) > 0 ||
                    any(!is.finite(cf_ph) | abs(cf_ph) > 15 | !is.finite(se_ph) | se_ph > 15) ||
                    (length(private$.coxNonEstLevels %||% character(0)) > 0)
                if (isTRUE(ph_diverged)) {
                    msg <- .("Proportional hazards test was withheld because the Cox model had zero-event groups, complete separation, or non-convergent coefficients; Schoenfeld test p-values from a divergent fit are uninformative.")
                    self$results$cox_phTable$setNote("unavailable", msg)
                    private$.addNotice("WARNING", NULL, msg)
                    self$results$plot8$setState(NULL)
                } else {
                zph <- tryCatch(survival::cox.zph(cox_model), error = function(e) e)
                if (inherits(zph, "error")) {
                    msg <- .fmt(
                        .("Proportional hazards test could not be computed for this model: {message}"),
                        message = conditionMessage(zph)
                    )
                    self$results$cox_phTable$setNote("unavailable", .rocLabel(msg, note = TRUE))
                    self$results$plot8$setState(NULL)
                } else {
                    .fillCoxZphTable(self$results$cox_phTable, zph, display_map)
                    self$results$cox_phTable$setNote("ph",
                        .("A non-significant test is <i>no evidence of a violation</i>, which is not the same as confirming proportional hazards holds. GLOBAL is the joint test across all terms."))

                    tryCatch({
                        ph_p <- zph$table[, "p"]
                        ph_p <- ph_p[!is.na(ph_p)]
                        if (length(ph_p) > 0 && any(ph_p < 0.05)) {
                            private$.addNotice(
                                "STRONG_WARNING",
                                .fmt(.("Proportional hazards assumption may be violated (smallest cox.zph {p})"),
                                     p = .pValueText(min(ph_p))),
                                .("cox.zph p-values below 0.05 indicate potential violation of the proportional hazards assumption for one or more terms; the hazard ratio is then an average over follow-up, not a constant effect. Consider time-varying effects, stratification, or splitting follow-up; see the PH interpretation section for details.")
                            )
                        }
                    }, error = function(e) invisible(NULL))

                    # Generate enhanced PH interpretation using the original display name
                    ph_interpretation <- private$.generatePHInterpretation(zph, self$options$explanatory)
                    self$results$phInterpretation$setContent(ph_interpretation)

                    # Fit terms = FALSE for Schoenfeld plotting so multi-level factors
                    # produce one panel per non-reference contrast instead of collapsing.
                    zph_plot <- tryCatch(survival::cox.zph(cox_model, terms = FALSE), error = function(e) zph)
                    plot_raw_names <- colnames(zph_plot$y)
                    plot_disp_names <- .displayTerm(plot_raw_names, display_map)
                    cf_all <- stats::coef(cox_model)
                    plot_betas <- vapply(seq_along(plot_raw_names), function(k) {
                        nm <- plot_raw_names[k]
                        if (!is.null(cf_all) && nm %in% names(cf_all) && is.finite(cf_all[[nm]])) {
                            unname(cf_all[[nm]])
                        } else {
                            mean(zph_plot$y[, k], na.rm = TRUE)
                        }
                    }, numeric(1))

                    image8 <- self$results$plot8
                    # Store serializable components of cox.zph for plotting
                    # (the full cox.zph object contains call/function refs that
                    #  can cause protobuf serialization issues)
                    zph_state <- list(
                        table = as.data.frame(zph_plot$table),
                        time = as.numeric(zph_plot$time),
                        x = as.numeric(zph_plot$x),
                        n_vars = ncol(zph_plot$y),
                        var_names = plot_disp_names,
                        betas = plot_betas,
                        y = as.data.frame(zph_plot$y)
                    )
                    image8$setState(zph_state)
                }
                }
            },

            .publishResiduals = function(cox_model, mydata, display_map) {
                residuals_data <- private$.calculateResiduals(cox_model, mydata, display_map)

                # Populate residuals table
                if (!is.null(residuals_data)) {
                    residuals_table <- self$results$residualsTable
                    # rows-in-run: residualsTable one row per patient left after exclusions
                    for (i in seq_len(nrow(residuals_data))) {
                        residuals_table$addRow(rowKey = i, values = list(
                            observation = residuals_data$observation[i],
                            lp = residuals_data$lp[i],
                            martingale = residuals_data$martingale[i],
                            deviance = residuals_data$deviance[i],
                            score = residuals_data$score[i]
                        ))
                    }

                    # Add residuals plot data
                    image9 <- self$results$residualsPlot
                    image9$setState(list(
                        residuals_data = residuals_data
                    ))
                }
            }

            # Calculate Residuals Function ----
            ,
            .calculateResiduals = function(cox_model, mydata, display_map = NULL) {
                tryCatch({
                    # Calculate different types of residuals
                    martingale_res <- residuals(cox_model, type = "martingale")
                    deviance_res <- residuals(cox_model, type = "deviance")
                    score_res <- residuals(cox_model, type = "score")
                    # Schoenfeld residuals exist only for EVENTS (one per event
                    # time, not one per subject), so they cannot fill a per-row
                    # table; the cox.zph plot above is their proper display.
                    lp <- stats::predict(cox_model, type = "lp")

                    # Create data frame with residuals
                    residuals_df <- data.frame(
                        # The source row, so an outlier points at the right patient.
                        observation = private$.originalRowIndex(mydata),
                        lp = round(as.numeric(lp), 4),
                        martingale = round(martingale_res, 4),
                        deviance = round(deviance_res, 4),
                        score = if (is.matrix(score_res)) round(score_res[,1], 4) else round(score_res, 4)
                    )
                    if (is.matrix(score_res) && ncol(score_res) > 1) {
                        first_term <- .displayTerm(colnames(score_res)[1], display_map)
                        self$results$residualsTable$setNote("score_term",
                            .fmt(.("Score residuals are shown for the first model term ({term}) only."),
                                 term = .rocLabel(first_term, note = TRUE)))
                    }

                    return(residuals_df)
                    
                }, error = function(e) {
                    self$results$residualsTable$setNote(
                        "calculation_error",
                        .rocLabel(.fmt(
                            .("Residual diagnostics could not be calculated: {message}"),
                            message = conditionMessage(e)
                        ), note = TRUE)
                    )
                    return(NULL)
                })
            }

            # Generate PH Interpretation Function ----
            ,
            .generatePHInterpretation = function(zph, covariate_name) {
                covariate_name <- htmltools::htmlEscape(covariate_name)
                tryCatch({
                    # Extract test results
                    zph_table <- zph$table
                    p_value <- zph_table[nrow(zph_table), "p"]  # GLOBAL p-value

                    # Determine if PH assumption is violated
                    ph_violated <- isTRUE(p_value < 0.05)

                    # Build HTML interpretation
                    html <- paste0(
                        "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 20px; border-radius: 8px; margin: 10px 0; color: inherit;'><h4 style='margin-top: 0; color: inherit;'>",
                        .("Proportional Hazards Assessment"),
                        "</h4>")

                    # Status indicator
                    if (!is.finite(p_value)) {
                        html <- paste0(
                            html,
                            "<div style='background-color: rgba(138, 155, 172, 0.14); border-left: 4px solid #6c757d; padding: 15px; margin: 15px 0; border-radius: 4px; color: inherit;'><strong style='color: inherit;'> ",
                            .("Proportional Hazards Global Test Not Estimable"),
                            "</strong><br/><p style='margin: 10px 0 0 0;'>",
                            .("Global test p-value is not available for this model."),
                            "</p></div>")
                    } else if (ph_violated) {
                        # The warning itself is a notice, see .publishPhTest().
                        html <- paste0(
                            html,
                            "<p>",
                            htmltools::htmlEscape(.pasteT(.("Global test p-value {p}; a value below 0.05 suggests a violation."),
                                                       p = if (p_value < 0.0001) "< 0.0001" else sprintf("= %.4f", p_value))),
                            "</p>")
                    } else {
                        html <- paste0(
                            html,
                            "<div style='background-color: rgba(33, 162, 64, 0.19); border-left: 4px solid #28a745; padding: 15px; margin: 15px 0; border-radius: 4px; color: inherit;'><strong style='color: inherit;'> ",
                            .("No Evidence Against the Proportional Hazards Assumption"),
                            "</strong><br/>",
                            "<p style='margin: 10px 0 0 0;'>",
                            htmltools::htmlEscape(.pasteT(.("Global test p-value {p}; this is not below 0.05, so the test gives no evidence of a violation."),
                                                       p = if (p_value < 0.0001) "< 0.0001" else sprintf("= %.4f", p_value))),
                            "</p>",
                            "</div>")
                    }

                    # Educational content
                    html <- paste0(
                        html,
                        "<div style='margin: 20px 0;'>",
                        paste0(
                            "<h5 style='color: inherit; margin-bottom: 10px;'>",
                            .("Understanding the Test:"),
                            "</h5>"),
                        "<ul style='line-height: 1.8;'>",
                        paste0(
                            "<li>",
                            .("<strong>Null Hypothesis:</strong> The hazard ratio remains constant over time (PH assumption holds)"),
                            "</li>"),
                        paste0(
                            "<li>",
                            .("<strong>Test Method:</strong> Schoenfeld residuals correlation with time"),
                            "</li>"),
                        "<li>",
                        .pasteT(.("<strong>Interpretation:</strong> p < 0.05 suggests the effect of '{covariateName}' changes over time"), covariateName = covariate_name),
                        "</li></ul></div>")

                    # Recommendations if violated
                    if (ph_violated) {
                        html <- paste0(
                            html,
                            "<div style='background-color: rgba(33, 144, 255, 0.11); padding: 15px; border-radius: 4px; margin: 15px 0; color: inherit;'>",
                            paste0(
                                "<h5 style='color: inherit; margin-top: 0;'>",
                                .("Recommended Solutions:"),
                                "</h5>"),
                            "<ol style='line-height: 1.8; margin: 10px 0;'><li>",
                            .pasteT(.("<strong>Stratified Cox Model:</strong> Stratifying by '{covariateName}' removes its hazard ratio from the model, so it helps only when another variable is the comparison of interest"), covariateName = covariate_name),
                            "<pre style='background-color: rgba(255, 255, 255, 0.06); padding: 10px; margin: 5px 0; border-left: 3px solid #0056b3; color: inherit;'>survival::coxph(Surv(time, status) ~ other_vars + strata(",
                            covariate_name,
                            "))</pre></li><li>",
                            .("<strong>Time-Dependent Coefficients:</strong> Add interaction with time"),
                            "<pre style='background-color: rgba(255, 255, 255, 0.06); padding: 10px; margin: 5px 0; border-left: 3px solid #0056b3; color: inherit;'>survival::coxph(Surv(time, status) ~ ",
                            covariate_name,
                            " + tt(",
                            covariate_name,
                            "), tt = function(x, t, ...) x * t)</pre></li><li><strong>Alternative Approaches:</strong><ul style='margin: 5px 0;'>",
                            paste0(
                                "<li>",
                                .("Restricted Mean Survival Time (RMST) analysis - does not assume proportional hazards"),
                                "</li>"),
                            paste0(
                                "<li>",
                                .("Accelerated failure time (AFT) models - different parametric assumption"),
                                "</li>"),
                            paste0(
                                "<li>",
                                .("Landmark analysis - analyze survival from specific time points"),
                                "</li>"),
                            "</ul></li></ol></div>")
                    } else {
                        html <- paste0(
                            html,
                            "<div style='background-color: rgba(33, 159, 43, 0.1); padding: 15px; border-radius: 4px; margin: 15px 0; color: inherit;'>",
                            paste0(
                                "<h5 style='color: inherit; margin-top: 0;'>",
                                .("Next Steps:"),
                                "</h5>"),
                            "<p style='margin: 5px 0;'>",
                            .("The test did not detect a departure from proportional hazards. That is absence of evidence, not evidence of absence: a non-significant test is also what you see with few events or short follow-up. Inspect the Schoenfeld residual plot before relying on a constant hazard ratio."),
                            "</p>",
                            paste0(
                                "<p style='margin: 10px 0 0 0;'><em>",
                                .("Note: Also examine the Schoenfeld residual plot above for visual confirmation."),
                                "</em></p>"),
                            "</div>")
                    }

                    # Close main div
                    html <- paste0(html, "</div>")

                    return(html)

                }, error = function(e) {
                    return(paste0(
                        "<p>",
                        .pasteT(.("Error generating PH interpretation: {message}"), message = htmltools::htmlEscape(e$message)),
                        "</p>"))
                })
            }

            # Export Survival Data Function ----
            ,
            .exportSurvivalData = function(results) {
                # Export Kaplan-Meier estimates for external analysis
                if (!self$options$export_survival_data) {
                    return()
                }
                # .resetRunOutputs() blanks survivalExportSummary on every run, but an
                # option outside the column's clearWith leaves the column filled. Recompute
                # (one survfit) so the summary is always written; write the column only
                # when it needs filling.
                fill_column <- self$results$export_survival_data$isNotFilled()
                
                tryCatch({
                    mytime <- results$name1time
                    myoutcome <- results$name2outcome
                    myfactor <- results$name3explanatory
                    mydata <- results$cleanData
                    
                    mydata[[mytime]] <- jmvcore::toNumeric(mydata[[mytime]])

                    formula <- .asSurvivalFormula(private$.buildSurvFormula(mytime, myoutcome, myfactor))

                    private$.checkpoint()

                    km_fit <- survival::survfit(formula, data = mydata, conf.type = "log-log")

                    # Each patient gets the KM probability from THEIR OWN curve at
                    # THEIR OWN follow-up time.
                    #
                    # The previous version called summary() once per row and took
                    # $surv[1]. For a stratified fit that is wrong: with an
                    # explanatory variable, summary(km_fit, times = t)$surv returns
                    # ONE VALUE PER STRATUM in stratum order, so [1] handed every
                    # patient the FIRST group's probability regardless of the group
                    # they are actually in. Measured on a two-group fixture, 28 of 30
                    # second-group rows carried the wrong number. The column was dead
                    # (see the result-item/option name mismatch fixed alongside this),
                    # so no user ever saw it -- but wiring the column up without
                    # fixing this would have shipped a plausible wrong value into the
                    # user's dataset. It was also O(n) survfit summaries; one call now.
                    times  <- mydata[[mytime]]
                    utimes <- sort(unique(times[!is.na(times)]))
                    surv_vals <- rep(NA_real_, nrow(mydata))

                    if (length(utimes) > 0) {
                        s_all <- summary(km_fit, times = utimes, extend = TRUE)

                        if (is.null(km_fit$strata) || is.null(s_all$strata)) {
                            # Single curve: match on follow-up time alone.
                            surv_vals <- s_all$surv[match(times, s_all$time)]
                        } else {
                            # Stratified: match on (stratum, time). The stratum is
                            # identified by POSITION rather than by rebuilding the
                            # "<term>=<level>" label, because the formula term has been
                            # through .escapeVariableNames() and may be backtick-quoted.
                            # survfit orders strata by the grouping factor's levels, so
                            # level i corresponds to names(km_fit$strata)[i].
                            grp  <- factor(mydata[[myfactor]])
                            snam <- names(km_fit$strata)
                            if (nlevels(grp) == length(snam)) {
                                key_tab <- paste(as.character(s_all$strata), s_all$time, sep = "\r")
                                key_pat <- paste(snam[as.integer(grp)], times, sep = "\r")
                                surv_vals <- s_all$surv[match(key_pat, key_tab)]
                            }
                            # If the strata do not line up with the factor levels we
                            # cannot say which curve belongs to which patient, so the
                            # column stays NA. A blank cell is recoverable; a
                            # confidently mislabelled survival probability is not.
                        }
                    }
                    surv_vals <- round(as.numeric(surv_vals), 4)

                    # Add to data sheet as exportable Output column
                    if (fill_column) {
                        self$results$export_survival_data$setRowNums(results$cleanData$row_names)
                        self$results$export_survival_data$setValues(surv_vals)
                    }
                    # No setTitle() here: unlike timeinterval's unit-dependent column,
                    # this one has no dynamic part, so the static varTitle in the
                    # .r.yaml is the single source of the column name.

                    # Create summary for user. Report how many rows actually carry a
                    # value: a stratum that could not be matched leaves NA, and the
                    # old wording claimed every observation was exported regardless.
                    n_written <- sum(!is.na(surv_vals))
                    export_summary <- paste0(
                        paste0(
                            "<h4>",
                            .("Survival Data Export Summary"),
                            "</h4>"),
                        "<p>",
                        .pasteT(.("Added the Kaplan-Meier survival probability at each case's own follow-up time{v1} as a new column, for {nWritten} of {nMydata} observations."), v1 = if (!is.null(myfactor)) paste0(", ", .("taken from that case's own group curve")) else "", nWritten = n_written, nMydata = nrow(mydata)),
                        "</p>",
                        if (n_written < nrow(mydata))
                            paste0(
                                "<p>",
                                .pasteT(.("{nMydata} row(s) are blank because no curve could be matched to them."), nMydata = nrow(mydata) - n_written),
                                "</p>")
                        else "",
                        "<p>",
                        .pasteT(.("Time range: {v1} to {v2} {timetypeoutput}"), v1 = round(min(times, na.rm=TRUE), 1), v2 = round(max(times, na.rm=TRUE), 1), timetypeoutput = .timeUnitWord(self$options$timetypeoutput)),
                        "</p>")

                    self$results$survivalExportSummary$setContent(export_summary)

                }, error = function(e) {
                    if (identical(e$code, "restart")) stop(e)   # a jamovi restart is not a failure
                    # NOT warning(): jamovi shows R warnings only in the
                    # undifferentiated Analysis Notes panel, mixed in with package
                    # chatter, so a failed export used to look identical to a
                    # successful one -- the checkbox stayed ticked and no column
                    # appeared.
                    private$.addNotice("WARNING", NULL,
                        .pasteT(.("The survival probabilities could not be exported, so no column was added: {v1}"), v1 = conditionMessage(e)))
                })
            }


            # Survival Table Function ----
            ,
            .survTable = function(results) {
                private$.showCompetingRiskTables(private$.isCompetingRisk())
                self$results$survTable$getColumn("time")$setTitle(private$.timeAxisLabel())
                if (private$.isCompetingRisk()) {
                    if (isTRUE(self$options$cif_all_causes)) {
                        cutpoints <- private$.cutpoints()
                        self$results$cifTable$setNote("cutpoints", if (cutpoints$default)
                            .("No valid time point was entered, so 12, 36 and 60 were used.")
                            else if (length(cutpoints$ignored))
                            .("Invalid time points were omitted; enter non-negative finite numbers.")
                            else NULL)
                        d <- results$cleanData
                        .populateObservedCif(self$results$cifTable,
                            jmvcore::toNumeric(d[[results$name1time]]),
                            d[[results$name2outcome]], cutpoints$times,
                            if (is.null(results$name3explanatory)) NULL
                            else d[[results$name3explanatory]],
                            extend_exhausted = TRUE)
                    }
                    return()
                }

                mytime <- results$name1time
                myoutcome <- results$name2outcome
                myfactor <- results$name3explanatory
                myexplanatory_labelled <- results$myexplanatory_labelled

                mydata <- results$cleanData

                mydata[[mytime]] <-
                    jmvcore::toNumeric(mydata[[mytime]])

                ## Median Survival Table ----

                formula <- .asSurvivalFormula(private$.buildSurvFormula(mytime, myoutcome, myfactor))

                private$.checkpoint()

                km_fit <- survival::survfit(formula, data = mydata, conf.type = "log-log")

                # Cutpoint parsing. `as.numeric()` on a non-numeric token yields NA,
                # and summary.survfit() then aborts with "times contains missing
                # values" -- which killed the WHOLE analysis, not just this table,
                # because a single typo in a free-text option propagated out of
                # .run(). Parse defensively and report what was ignored.
                cutpoints <- private$.cutpoints()
                utimes <- cutpoints$times
                bad_tokens <- cutpoints$ignored

                if (length(bad_tokens) > 0) {
                    survTableNotes <- .pasteT(.("Ignored cutpoint(s) that are not non-negative numbers: {badTokens}."), badTokens = paste(bad_tokens, collapse = ", "))
                } else {
                    survTableNotes <- NULL
                }

                if (cutpoints$default) {
                    survTableNotes <- paste(c(survTableNotes,
                        .("No usable cutpoints were supplied, so the default 12, 36, 60 was used.")),
                        collapse = " ")
                }

                private$.checkpoint()  # Add checkpoint here

                km_fit_summary <- summary(km_fit, times = utimes, extend = TRUE)

                summary_strata <- km_fit_summary$strata
                if (is.null(summary_strata))
                    summary_strata <- rep("Overall", length(km_fit_summary$time))

                km_fit_df <- data.frame(
                    strata = as.character(summary_strata),
                    time = km_fit_summary$time,
                    n.risk = km_fit_summary$n.risk,
                    n.event = km_fit_summary$n.event,
                    surv = km_fit_summary$surv,
                    std.err = km_fit_summary$std.err,
                    lower = km_fit_summary$lower,
                    upper = km_fit_summary$upper,
                    stringsAsFactors = FALSE
                )

                # summary(times=) counts events since the previous listed time. The
                # running total is taken before unsupported rows are dropped.
                km_fit_df$cum.event <- stats::ave(km_fit_df$n.event, km_fit_df$strata, FUN = cumsum)

                # self$results$tableview$setContent(km_fit_df)

                # Do not report survival BEYOND a group's observed follow-up.
                #
                # `extend = TRUE` is required so that every group gets a row at
                # every requested cutpoint, but it also carries the last
                # Kaplan-Meier estimate forward indefinitely. With the default
                # cutpoints (12, 36, 60) and a cohort followed for two years, the
                # table used to report a "60-month survival" -- complete with a
                # confidence interval -- computed from ZERO patients at risk. For a
                # group whose last record happens to be an event the carried-forward
                # value is 0%, i.e. the table asserted that nobody survives five
                # years on the strength of two years of data.
                #
                # This is the same extrapolation that .calculateRMST() already
                # refuses; apply the rule here too. Leave the unsupported rows blank
                # and say which ones, so a blank row never reads as a glitch.
                # A curve that reached 0 is the exception: every patient had the
                # event, so S(t) = 0 at all later times is an estimate, not a guess.
                if (!is.null(km_fit$strata)) {
                    group_values <- as.character(mydata[[myfactor]])
                    group_max <- tapply(mydata[[mytime]], group_values, max, na.rm = TRUE)
                    strata_max <- stats::setNames(as.numeric(group_max),
                                                  paste0(myfactor, "=", names(group_max)))
                } else {
                    strata_max <- stats::setNames(
                        max(mydata[[mytime]], na.rm = TRUE), "Overall")
                }

                row_max <- strata_max[km_fit_df$strata]
                beyond_support <- !is.na(row_max) & km_fit_df$time > row_max & km_fit_df$surv > 0

                if (any(beyond_support)) {
                    dropped <- unique(km_fit_df$time[beyond_support])
                    survTableNotes <- paste(c(survTableNotes, .pasteT(
                        .("Cutpoint(s) {cutpoints} exceed the observed follow-up in at least one group (longest follow-up per group: {followup} {unit}) and are blank for each group whose follow-up ended earlier, unless its curve had already reached 0%; groups still under follow-up keep their estimates. Kaplan-Meier estimates beyond the last observation are extrapolation, not estimates, and would be shown with no patients still at risk."),
                        cutpoints = paste(dropped, collapse = ", "),
                        followup = paste(sprintf("%s = %.1f",
                                      .rocLabel(.stripPrefix(names(strata_max), paste0(myfactor, "=")), note = TRUE),
                                      as.numeric(strata_max)), collapse = "; "),
                        unit = .timeUnitWord(self$options$timetypeoutput))), collapse = " ")

                    km_fit_df <- km_fit_df[!beyond_support, , drop = FALSE]
                }

                # Values are used as typed (as in Single Arm Survival); the built-in
                # default is written in months, so say what it means in another unit.
                if (identical(gsub("[[:space:]]", "", as.character(self$options$cutp)), "12,36,60") &&
                    !identical(self$options$timetypeoutput, "months")) {
                    year_units <- switch(self$options$timetypeoutput, days = 365, weeks = 52, years = 1, 12)
                    survTableNotes <- paste(c(survTableNotes, .fmt(
                        .("Time points 12, 36, 60 are read in {unit}, the selected time unit. This is also the built-in default, which is written in months; for 1, 3 and 5 years enter {points}."),
                        unit = .timeUnitWord(self$options$timetypeoutput),
                        points = paste(round(c(1, 3, 5) * year_units), collapse = ", "))), collapse = " ")
                }

                if (!is.null(survTableNotes)) {
                    self$results$survTable$setNote("cutpoints", survTableNotes)
                }

                prefix <- paste0(myexplanatory_labelled, "=")
                labelled <- startsWith(km_fit_df$strata, prefix)
                km_fit_df$strata <- .stripPrefix(km_fit_df$strata, prefix)
                curves <- .stripPrefix(names(strata_max), paste0(myfactor, "="))
                km_keys <- paste(km_fit_df$strata, private$.timeText(km_fit_df$time), sep = "|", recycle0 = TRUE)
                survTable <- self$results$survTable
                # rows-in-run: survTable when exclusions leave one group its curve is named "Overall"
                laid_out <- as.character(unlist(survTable$rowKeys))
                observed <- sub("[|][^|]*$", "", laid_out) %in% curves
                if (!any(observed)) .deleteTableRows(survTable)
                private$.footnoteUnfilled("survTable", c(km_keys, laid_out[!observed]), "surv",
                    .("Beyond the observed follow-up of this group."))
                private$.footnoteUnfilled("survTable", laid_out[observed], "surv")

                if (nrow(km_fit_df) == 0) {
                    self$results$survTableSummary$setContent(
                        .("No requested time point falls within the observed follow-up of every group."))
                    return()
                }

                for (col in c("std.err", "lower", "upper"))
                    km_fit_df[[col]][!is.finite(km_fit_df[[col]])] <- NA_real_

                km_boundary <- is.finite(km_fit_df$surv) &
                    (km_fit_df$surv <= 0 | km_fit_df$surv >= 1)
                if (any(km_boundary)) {
                    km_fit_df$lower[km_boundary] <- NA_real_
                    km_fit_df$upper[km_boundary] <- NA_real_
                    self$results$survTable$setNote(
                        "boundary_ci",
                        .("Confidence limits are left blank where the Kaplan-Meier event-free estimate is exactly 0% or 100%. The Greenwood-based complementary log-log interval degenerates at a probability boundary; the absence of observed events does not establish zero population risk."))
                } else {
                    self$results$survTable$setNote("boundary_ci", NULL)
                }

                data_frame <- km_fit_df
                for (i in seq_along(data_frame[, 1, drop = TRUE])) {
                    # Map columns explicitly to match schema
                    row_values <- list(
                        strata = if ("strata" %in% names(data_frame)) .rocLabel(data_frame$strata[i], note = FALSE) else NA,
                        time = private$.timeText(data_frame$time[i]),
                        n.risk = if ("n.risk" %in% names(data_frame)) data_frame$`n.risk`[i] else NA,
                        n.event = if ("n.event" %in% names(data_frame)) data_frame$`n.event`[i] else NA,
                        surv = if ("surv" %in% names(data_frame)) data_frame$surv[i] else NA,
                        lower = if ("lower" %in% names(data_frame)) data_frame$lower[i] else NA,
                        upper = if ("upper" %in% names(data_frame)) data_frame$upper[i] else NA
                    )
                    .fillRow(survTable, km_keys[i], row_values)
                    .footnoteMissingCells(survTable, km_keys[i], row_values,
                        .("Not estimable at this time point; see the table note."))
                }

                self$results$survTable$setNote("ci_method",
                    .("Confidence intervals use the complementary log-log transformation with Greenwood's variance, as in Single Arm Survival."))

                ## survTableSummary survival at the requested time points ----

                km_fit_df2 <- km_fit_df
                if (any(labelled))
                    km_fit_df2$strata[labelled] <- .pasteT(.("{variable} is {level}"),
                        variable = self$options$explanatory, level = km_fit_df$strata[labelled])

                # Determine time unit label from user option
                time_unit_label <- .timeUnitWord(self$options$timetypeoutput)
                if (is.null(time_unit_label)) time_unit_label <- "month"
                # Singularize for label (e.g., "months" -> "month")
                time_unit_label <- sub("s$", "", time_unit_label)

                landmark_suffix <- private$.landmarkSuffix()
                km_fit_df2 %>%
                    dplyr::mutate(
                        ci_text = ifelse(is.na(lower), .("95% CI not estimable"),
                                         paste0(scales::percent(lower, accuracy = 0.1), "-", scales::percent(upper, accuracy = 0.1), ", ", .("95% CI"))),
                        description =
                            paste0(.pasteT(.("When {strata}, {time} {timeUnitLabel} survival is {surv} {lb}{ciText}]. For the {strata} group, the estimated probability of surviving beyond {time} {timeUnitLabel}s was {surv} {lb}{ciText}]. At this time point, {nRisk} subjects were still at risk; {nEvent} events occurred since the previous time point, {cumEvent} in total by this time."), strata = strata, time = time, timeUnitLabel = time_unit_label, surv = scales::percent(surv, accuracy = 0.1), ciText = ci_text, nRisk = n.risk, nEvent = n.event, cumEvent = cum.event, lb = "["), landmark_suffix)
                    ) %>%
                    dplyr::select(description) %>%
                    dplyr::pull(.) -> survTableSummary

                survTableSummaryWithNote <- c(survTableSummary,
                                              .("Note: Confidence intervals for survival probabilities are calculated on the complementary log-log scale (conf.type = 'log-log') using Greenwood's variance estimate, for better performance with censored survival data."))
                
                self$results$survTableSummary$setContent(survTableSummaryWithNote)

            }


            # Pairwise Function ----
            ,
            .pairwise = function(results) {
                ##  pairwise comparison ----
                
                # Skip if competing risk analysis
                if (private$.isCompetingRisk()) {
                    return()
                }

                mytime <- results$name1time
                myoutcome <- results$name2outcome
                myfactor <- results$name3explanatory

                mydata <- results$cleanData

                mydata[[mytime]] <-
                    jmvcore::toNumeric(mydata[[mytime]])

                if (length(unique(mydata[[myfactor]])) < 2) {
                    self$results$pairwiseTable$setNote("single_group",
                        .("Pairwise comparisons require at least two observed groups."))
                    return()
                }

                ## Median Survival Table ----

                formula_p <- .asSurvivalFormula(private$.buildSurvFormula(mytime, myoutcome, myfactor))

                padjustmethod <- self$options$padjustmethod

                private$.checkpoint()

                # Determine rho for the selected pairwise test (0 = standard log-rank).
                pw_rho <- 0
                test_type <- self$options$survivalTestType
                # Keys encode the Fleming-Harrington rho passed to survdiff;
                # rho=1 is exactly the Peto-Peto test. "logrank" leaves pw_rho = 0.
                if (test_type == "fh_rho0_5") {
                    pw_rho <- 0.5
                } else if (test_type == "fh_rho1") {
                    pw_rho <- 1
                }

                pw_test <- if (pw_rho == 0) .("log-rank")
                    else if (pw_rho == 1) .("Peto-Peto (Fleming-Harrington rho = 1)")
                    else .fmt(.("Fleming-Harrington (rho = {rho})"), rho = pw_rho)

                # Use the same two-group survdiff as pairwise_survdiff, retaining
                # its expected counts and variance. A group can leave the risk
                # set before any events occur. The resulting p = 1 has no df.
                # Labels are data, never the names of temporary columns.
                groups <- droplevels(as.factor(mydata[[myfactor]]))
                labels <- levels(groups)
                pairs <- private$.pairIndex(length(labels))
                first_idx <- pairs$first
                second_idx <- pairs$second
                events <- tabulate(as.integer(groups[mydata[[myoutcome]] == 1]),
                                   nbins = length(labels))
                no_events <- (events[first_idx] + events[second_idx]) == 0L
                p_values <- rep(NA_real_, length(first_idx))
                for (i in which(!no_events)) {
                    if (i %% 10L == 0L) private$.checkpoint()
                    in_pair <- groups %in% labels[c(first_idx[i], second_idx[i])]
                    pair <- mydata[in_pair, , drop = FALSE]
                    pair[[myfactor]] <- droplevels(groups[in_pair])
                    fit <- tryCatch(
                        survival::survdiff(formula_p, data = pair, rho = pw_rho),
                        error = function(e) {
                            if (identical(e$code, "restart")) stop(e)
                            NULL
                        })
                    if (!is.null(fit) && sum(fit$exp > 0) == 2L &&
                        is.finite(fit$var[1, 1]) && fit$var[1, 1] > 0 &&
                        is.finite(fit$chisq))
                        p_values[i] <- stats::pchisq(fit$chisq, df = 1, lower.tail = FALSE)
                }
                estimable <- is.finite(p_values)
                if (any(estimable))
                    p_values[estimable] <- stats::p.adjust(p_values[estimable], method = padjustmethod)
                mypairwise2 <- data.frame(rowname = labels[first_idx], name = labels[second_idx],
                                          value = p_values, stringsAsFactors = FALSE)
                if (any(no_events))
                    self$results$pairwiseTable$setNote("zero_event_pair",
                        .("Pairs where both groups have zero events are not estimable and are excluded from the multiple-testing adjustment."))
                if (any(!estimable & !no_events))
                    self$results$pairwiseTable$setNote("unavailable",
                        .("Blank p-values indicate comparisons excluded from the adjustment because the test could not be estimated. Check for non-overlapping risk sets or tied event times."))
                self$results$pairwiseTable$setNote(
                    "unstratified",
                    if (isTRUE(self$options$stratified_cox) && !is.null(self$options$strata_variable))
                        .("Pairwise comparisons are unstratified and do not adjust for the stratification variable used in the Cox model.")
                    else NULL
                )

                ## Pairwise Table ----

                pairwiseTable <- self$results$pairwiseTable

                data_frame <- mypairwise2
                pair_keys <- paste(data_frame$rowname, data_frame$name, sep = "|")
                for (i in seq_along(data_frame[, 1, drop = TRUE])) {

                    if (i %% 10 == 0) {  # Optional: add checkpoints periodically for larger tables
                        private$.checkpoint()  # Add checkpoint here
                    }

                    # Map columns explicitly to match schema
                    p_cell <- if ("value" %in% names(data_frame) && is.finite(data_frame$value[i])) data_frame$value[i] else ""
                    row_values <- list(
                        rowname = if ("rowname" %in% names(data_frame)) .rocLabel(data_frame$rowname[i], note = FALSE) else NA,
                        name = if ("name" %in% names(data_frame)) .rocLabel(data_frame$name[i], note = FALSE) else NA,
                        value = p_cell
                    )
                    .fillRow(pairwiseTable, pair_keys[i], row_values)
                }
                private$.footnoteUnfilled("pairwiseTable", pair_keys, "value",
                    .("No patients remain in one of these groups after exclusions."))

                thefactor <-
                    jmvcore::constructFormula(terms = self$options$explanatory)

                # Get original display name for table title
                labelled_data <- private$.getData()
                original_names_mapping <- labelled_data$original_names_mapping
                title2 <- .survivalDisplayName(self$options$explanatory, original_names_mapping)

                pairwiseTable$setTitle(.fmt(
                    .("Pairwise comparisons: {factor}"),
                    factor = title2
                ))

                pairwiseTable$setNote(
                    key = "padjust",
                    note = .pasteT(.("{v1} p-value adjustment method: {padjustmethod}"), v1 = .fmt(.("Test: {test}."), test = pw_test), padjustmethod = padjustmethod)
                )

                # A blank p-value needs a reason even in the two-group case.
                pairwiseSummary <- vapply(seq_len(nrow(mypairwise2)), function(k) {
                    first <- mypairwise2$rowname[k]
                    second <- mypairwise2$name[k]
                    p_k <- mypairwise2$value[k]
                    if (!is.finite(p_k)) {
                        reason <- if (no_events[k])
                            .("The survival difference between {first} and {second} could not be tested because neither group has any events.")
                        else
                            .("The survival difference between {first} and {second} could not be tested. Check for non-overlapping risk sets or tied event times.")
                        return(.pasteT(reason, first = first, second = second))
                    }
                    p_txt <- format.pval(p_k, digits = 3, eps = 0.001)
                    paste(
                        .pasteT(.("The difference of {group} between {first} and {second} has a p-value of {p}."),
                                group = title2, first = first, second = second, p = p_txt),
                        .pasteT(.("The survival difference between {first} and {second} groups was tested using a {test} test. The p-value of {p} {verdict} in survival between these groups (using {adjustment} adjustment for multiple comparisons)."),
                                first = first, second = second, test = pw_test, p = p_txt,
                                verdict = if (p_k < 0.05) .("indicates a statistically significant difference") else .("suggests no statistically significant difference"),
                                adjustment = padjustmethod))
                }, character(1))

                pairwiseSummary <- unlist(pairwiseSummary)


                self$results$pairwiseSummary$setContent(pairwiseSummary)


                if (nrow(mypairwise2) == 1L && estimable[1]) {
                    # Two levels: the single pairwise row IS the overall test, so
                    # no multiplicity adjustment applies. Keep the table in place
                    # (hiding it left an empty heading) and say why in a note.
                    pairwiseTable$setNote("twolevels",
                        .fmt(.("The explanatory variable has only two levels, so there is a single {test} comparison and no multiplicity adjustment is applied."), test = pw_test))
                    self$results$pairwiseSummary$setContent(
                        .("No pairwise comparison beyond the overall test when the explanatory variable has fewer than 3 levels."))
                }


            }


            ,
            # Weighted Log-Rank Tests Function ----
            .calculateWeightedLogRank = function(results) {
                if (!self$options$weightedLogRank) {
                    return()
                }

                # Skip if competing risk analysis
                if (private$.isCompetingRisk()) {
                    return()
                }

                mytime <- results$name1time
                myoutcome <- results$name2outcome
                myfactor <- results$name3explanatory
                mydata <- results$cleanData

                mydata[[mytime]] <- jmvcore::toNumeric(mydata[[mytime]])

                # Check that there is an explanatory variable with >1 level
                if (is.null(self$options$explanatory) || length(unique(mydata[[myfactor]])) < 2) {
                    return()
                }

                formula_obj <- .asSurvivalFormula(private$.buildSurvFormula(mytime, myoutcome, myfactor))

                # Define the tests to run.
                # NOTE: survival::survdiff(rho=) implements the Fleming-Harrington
                # G-rho family with weights S(t)^rho. It CANNOT produce Gehan-Breslow
                # (weights = number at risk) or Tarone-Ware (weights = sqrt of number at
                # risk), so those tests are not offered here. rho=1 is exactly the
                # Peto-Peto modification of the Gehan-Wilcoxon test (weights = KM S(t)).
                tests <- list(
                    list(name = .("Log-Rank (standard)"), rho = 0,
                         weighting = .("Equal weighting across all time points")),
                    list(name = .("Fleming-Harrington (rho=0.5)"), rho = 0.5,
                         weighting = .("Weights S(t)^0.5; moderate emphasis on early differences")),
                    list(name = .("Peto-Peto (Fleming-Harrington rho=1)"), rho = 1,
                         weighting = .("Weights S(t); emphasizes early events (Peto-Peto modification of Gehan-Wilcoxon)"))
                )

                table <- self$results$weightedLogRankTable

                if (sum(mydata[[myoutcome]] == 1, na.rm = TRUE) == 0) {
                    for (i in seq_along(tests)) {
                        table$setRow(rowNo = i, values = list(
                            test = tests[[i]]$name,
                            rho = tests[[i]]$rho,
                            chisq = "",
                            df = "",
                            pvalue = "",
                            weighting = tests[[i]]$weighting
                        ))
                    }
                    table$setNote("no_events",
                        .("No events were observed, so weighted log-rank tests cannot be computed."))
                    return()
                }

                for (i in seq_along(tests)) {
                    test_info <- tests[[i]]

                    tryCatch({
                        sd_result <- survival::survdiff(formula_obj,
                                                        data = mydata,
                                                        rho = test_info$rho)

                        chisq_val <- sd_result$chisq
                        # survdiff's own p-value: a group with no expected events (censored
                        # before the first event) does not count towards the degrees of freedom.
                        df_val <- sum(sd_result$exp > 0) - 1
                        if (!is.finite(df_val) || df_val < 1 || !is.finite(chisq_val)) {
                            table$setRow(rowNo = i, values = list(
                                test = test_info$name,
                                rho = test_info$rho,
                                chisq = "",
                                df = "",
                                pvalue = "",
                                weighting = test_info$weighting
                            ))
                            table$setNote("no_events",
                                .("Fewer than two groups had positive expected events, so the weighted log-rank test is not estimable."))
                        } else {
                            p_val <- sd_result$pvalue
                            if (is.null(p_val))   # survival releases without $pvalue
                                p_val <- stats::pchisq(chisq_val, df = df_val, lower.tail = FALSE)

                            table$setRow(rowNo = i, values = list(
                                test = test_info$name,
                                rho = test_info$rho,
                                chisq = chisq_val,
                                df = as.integer(df_val),
                                pvalue = p_val,
                                weighting = test_info$weighting
                            ))
                        }
                    }, error = function(e) {
                        table$setRow(rowNo = i, values = list(
                            test = test_info$name,
                            rho = test_info$rho,
                            chisq = "",
                            df = "",
                            pvalue = "",
                            weighting = .pasteT(.("Error: {message}"), message = conditionMessage(e))
                        ))
                    })
                }

                # Get display name for title
                labelled_data <- private$.getData()
                original_names_mapping <- labelled_data$original_names_mapping
                title2 <- .survivalDisplayName(self$options$explanatory, original_names_mapping)
                table$setTitle(.fmt(.("Weighted Log-Rank Tests - {title}"), title = title2))

                table$setNote("tests", .fmt(.("All tests compare survival distributions across levels of {title}. These are members of the Fleming-Harrington G-rho family (survival::survdiff): rho=0 is the standard log-rank test (equal weight at all time points); larger rho weights early events more heavily (weights = S(t)^rho). When survival curves cross or the proportional hazards assumption is violated, different rho values may yield different conclusions."), title = .rocLabel(title2, note = TRUE)))
                table$setNote("petopeto",
                    .("survival::survdiff(rho=1) is exactly the Peto-Peto modification of the Gehan-Wilcoxon test (weights = Kaplan-Meier S(t)). The Gehan-Breslow (weights = number at risk) and Tarone-Ware (weights = sqrt of number at risk) tests use different weights and cannot be produced by survdiff()."))

                # Populate explanation if summaries enabled
                if (self$options$showSummaries) {
                    private$.populateWeightedLogRankExplanation()
                }
            }


            ,
            .populateWeightedLogRankExplanation = function() {
                html <- paste0(
                    "<h3>",
                    .("Weighted Log-Rank Tests"),
                    "</h3><p>",
                    .("The Fleming-Harrington family of weighted log-rank tests generalizes the standard log-rank test by applying different weights to events at different time points. The weighting is controlled by the parameter <b>rho (\u03c1)</b>:"),
                    "</p><table border='1' cellpadding='5' style='border-collapse:collapse;'><tr><th>",
                    .("Test"),
                    "</th><th>\u03c1</th><th>",
                    .("Weighting"),
                    "</th><th>",
                    .("Best For"),
                    "</th></tr><tr><td>",
                    .("Log-Rank (standard)"),
                    "</td><td>0</td><td>",
                    .("Equal weight at all time points"),
                    "</td><td>",
                    .("General use; optimal under proportional hazards"),
                    "</td></tr><tr><td>",
                    .("Fleming-Harrington (\u03c1=0.5)"),
                    "</td><td>0.5</td><td>",
                    .("Weights = S(t)<sup>0.5</sup> (moderate early emphasis)"),
                    "</td><td>",
                    .("Compromise between log-rank and Peto-Peto"),
                    "</td></tr><tr><td>",
                    .("Peto-Peto (Fleming-Harrington \u03c1=1)"),
                    "</td><td>1</td><td>",
                    .("Weights = S(t), the Kaplan-Meier estimate (early emphasis)"),
                    "</td><td>",
                    .("Detecting early differences; robust to late censoring"),
                    "</td></tr></table><p><i>",
                    .("Note: survival::survdiff() implements only the Fleming-Harrington G-\u03c1 family. The Gehan-Breslow (weights = number at risk) and Tarone-Ware (weights = sqrt of number at risk) tests use different weights and are not available via survdiff()."),
                    "</i></p><h4>",
                    .("When to Use Weighted Tests"),
                    "</h4><ul><li>",
                    .("<b>If curves cross:</b> The standard log-rank test may miss differences when survival curves cross. Weighted tests can detect early or late divergence that the standard test misses."),
                    "</li><li>",
                    .("<b>If early events matter more:</b> Use Peto-Peto (\u03c1=1) when early mortality is of primary clinical interest (e.g., perioperative outcomes, acute treatment toxicity)."),
                    "</li><li>",
                    .("<b>Sensitivity analysis:</b> Running multiple weighted tests can reveal whether conclusions depend on the time horizon of interest."),
                    "</li></ul><h4>",
                    .("Interpreting Discordant Results"),
                    "</h4><p>",
                    .("If the standard log-rank test is significant but the Peto-Peto (\u03c1=1) test is not (or vice versa), this suggests the survival difference is concentrated in a specific part of the curve. Reporting both tests provides a more complete picture of the survival comparison."),
                    "</p><p><i>",
                    .("Reference: Harrington DP, Fleming TR (1982). A class of rank test procedures for censored survival data. Biometrika, 69(3), 553-566."),
                    "</i></p>")
                self$results$weightedLogRankExplanation$setContent(html)
            }


            ,
            # Bootstrap Internal Validation Function ----
            .calculateBootstrapValidation = function(results) {
                if (!self$options$bootstrapValidation) {
                    return()
                }

                # Skip if competing risk analysis
                if (private$.isCompetingRisk()) {
                    return()
                }

                mytime <- results$name1time
                myoutcome <- results$name2outcome
                mydata <- results$cleanData

                mydata[[mytime]] <- jmvcore::toNumeric(mydata[[mytime]])

                # Need at least an explanatory variable for a meaningful model
                if (is.null(self$options$explanatory)) {
                    self$results$bootstrapValidationTable$setNote(
                        "info",
                        .("Bootstrap validation requires an explanatory variable in the Cox model.")
                    )
                    return()
                }

                myfactor <- results$name3explanatory
                n_boot <- self$options$bootstrapValN

                table <- self$results$bootstrapValidationTable
                strata_info <- private$.coxStrata(mydata, myfactor, "bootstrapValidationTable")
                if (is.null(strata_info)) return()
                mydata <- strata_info$data
                strata_var <- strata_info$key

                # Count events on the exact cohort that will be resampled.
                n_events <- sum(mydata[[myoutcome]] == 1, na.rm = TRUE)
                if (n_events < 10) {
                    table$setNote("warning",
                        .pasteT(.("Only {nEvents} events observed. Bootstrap validation requires adequate events (recommended: >= 10) for stable estimates."), nEvents = n_events))
                    return()
                }
                if (length(unique(mydata[[myfactor]])) < 2) {
                    table$setNote(
                        "single_group",
                        .("Bootstrap validation requires at least two observed groups."))
                    return()
                }
                table$setNote(
                    "strata",
                    if (!is.null(strata_var)) .pasteT(.("Stratified by {var}"), var = .rocLabel(strata_info$label, note = TRUE)) else NULL
                )

                tryCatch({
                    # Build formula for Cox model
                    formula_str <- paste0(
                        'survival::Surv(', jmvcore::composeTerm(mytime), ', ', jmvcore::composeTerm(myoutcome), ') ~ ', jmvcore::composeTerm(myfactor),
                        if (!is.null(strata_var)) paste0(' + survival::strata(', jmvcore::composeTerm(strata_var), ')') else ''
                    )
                    formula_obj <- .asSurvivalFormula(formula_str)

                    # Fit standard Cox model and get apparent C-index
                    cox_fit <- survival::coxph(formula_obj, data = mydata)
                    apparent_concordance <- survival::concordance(cox_fit)
                    c_apparent <- apparent_concordance$concordance

                    # Bootstrap internal validation (Harrell's optimism approach)
                    # User-configurable seed for reproducibility (defaults to 42).
                    seed_val <- self$options$seed
                    if (is.null(seed_val)) seed_val <- 42
                    withr::local_seed(seed_val)
                    table$setNote("seed", .fmt(.("Random seed: {seed}"), seed = seed_val))
                    # Pre-initialise to NA so failed bootstrap draws stay NA
                    # without needing `<<-` from the error handler below.
                    optimism_values <- rep(NA_real_, n_boot)
                    slope_values <- rep(NA_real_, n_boot)
                    successful_boots <- 0
                    orig_levels <- if (is.factor(mydata[[myfactor]])) levels(droplevels(mydata[[myfactor]])) else NULL

                    for (b in seq_len(n_boot)) {
                        tryCatch({
                            boot_idx <- sample(nrow(mydata), replace = TRUE)
                            boot_data <- mydata[boot_idx, , drop = FALSE]

                            # Exclude resamples that drop a factor level
                            if (!is.null(orig_levels)) {
                                boot_levels <- levels(droplevels(factor(boot_data[[myfactor]])))
                                if (!all(orig_levels %in% boot_levels)) next
                            }

                            boot_warnings <- character(0)
                            boot_fit <- withCallingHandlers(
                                survival::coxph(formula_obj, data = boot_data),
                                warning = function(w) {
                                    boot_warnings <<- c(boot_warnings, conditionMessage(w))
                                    invokeRestart("muffleWarning")
                                }
                            )
                            cf_b <- stats::coef(boot_fit)
                            se_b <- tryCatch(sqrt(diag(stats::vcov(boot_fit))), error = function(e) rep(NA_real_, length(cf_b)))
                            if (length(cf_b) == 0 || any(!is.finite(cf_b) | abs(cf_b) > 15) ||
                                any(!is.finite(se_b) | se_b > 15) ||
                                length(.coxConvergenceFailures(boot_warnings)) > 0) {
                                next
                            }

                            boot_concordance <- survival::concordance(boot_fit)
                            c_boot <- boot_concordance$concordance

                            lp_orig <- tryCatch(
                                predict(boot_fit, newdata = mydata, type = "lp"),
                                error = function(e) NULL
                            )

                            if (!is.null(lp_orig) && all(is.finite(lp_orig)) &&
                                isTRUE(stats::sd(lp_orig) >= 1e-8)) {
                                surv_obj <- survival::Surv(mydata[[mytime]], mydata[[myoutcome]])
                                test_concordance <- if (!is.null(strata_var)) {
                                    survival::concordance(
                                        surv_obj ~ lp_orig + survival::strata(mydata[[strata_var]]),
                                        reverse = TRUE
                                    )
                                } else {
                                    survival::concordance(
                                        surv_obj ~ lp_orig, reverse = TRUE
                                    )
                                }
                                c_test <- test_concordance$concordance
                                if (is.finite(c_boot) && is.finite(c_test)) {
                                    optimism_values[b] <- c_boot - c_test
                                    successful_boots <- successful_boots + 1
                                }

                                slope_warnings <- character(0)
                                slope_fit <- tryCatch(
                                    withCallingHandlers(
                                        if (!is.null(strata_var)) {
                                            survival::coxph(surv_obj ~ lp_orig + survival::strata(mydata[[strata_var]]))
                                        } else {
                                            survival::coxph(surv_obj ~ lp_orig)
                                        },
                                        warning = function(w) {
                                            slope_warnings <<- c(slope_warnings, conditionMessage(w))
                                            invokeRestart("muffleWarning")
                                        }
                                    ),
                                    error = function(e) NULL
                                )
                                if (!is.null(slope_fit) && length(.coxConvergenceFailures(slope_warnings)) == 0) {
                                    s_val <- unname(stats::coef(slope_fit)[1])
                                    s_se <- tryCatch(sqrt(stats::vcov(slope_fit)[1, 1]), error = function(e) NA_real_)
                                    if (is.finite(s_val) && abs(s_val) <= 10 && is.finite(s_se) && s_se <= 10) {
                                        slope_values[b] <- s_val
                                    }
                                }
                            }
                        }, error = function(e) {
                            NULL
                        })
                    }

                    valid_optimism <- optimism_values[!is.na(optimism_values)]
                    valid_slopes <- slope_values[!is.na(slope_values)]
                    excluded_boot <- n_boot - length(valid_optimism)
                    if (excluded_boot > 0.1 * n_boot) {
                        self$results$bootstrapValidationTable$setNote(
                            "excluded_boot",
                            .fmt(.("Warning: {excl} of {total} bootstrap resamples ({pct}%) were excluded due to missing factor levels, non-convergence, or monotone likelihood. The remaining resamples are not a random sample, so optimism-corrected metrics may be biased."),
                                 excl = excluded_boot, total = n_boot,
                                 pct = round(100 * excluded_boot / n_boot, 1))
                        )
                    } else {
                        self$results$bootstrapValidationTable$setNote("excluded_boot", NULL)
                    }

                    if (length(valid_optimism) < 10) {
                        self$results$bootstrapValidationTable$setNote(
                            "warning",
                            .pasteT(.("Only {nValidOptimism} successful bootstrap resamples. Results may be unreliable."), nValidOptimism = length(valid_optimism))
                        )
                        return()
                    }

                    mean_optimism <- mean(valid_optimism)
                    c_corrected <- c_apparent - mean_optimism
                    # When a near-null 1-df predictor produces wildly variable slope ratios
                    # (sign flips / heavy tails), withhold the mean slope rather than reporting
                    # an unstable ratio as under/overfitting.
                    slope_reason <- if (length(valid_slopes) < 10) {
                        .("The mean calibration slope is withheld because fewer than 10 bootstrap resamples yielded usable slope estimates.")
                    } else if (stats::sd(valid_slopes) > 2) {
                        .("The mean calibration slope is withheld because the bootstrap slopes varied widely (standard deviation above 2).")
                    }
                    mean_slope <- if (is.null(slope_reason)) mean(valid_slopes) else NA_real_
                    table$setNote("slope_unstable", slope_reason)

                    # Somers' Dxy = 2 * (C - 0.5)
                    dxy_apparent <- 2 * (c_apparent - 0.5)
                    dxy_corrected <- 2 * (c_corrected - 0.5)
                    dxy_optimism <- dxy_apparent - dxy_corrected

                    # Populate table
                    private$.bootstrapRan <- TRUE
                    table$setRow(rowNo = 1, values = list(
                        metric = .("C-index (Harrell's concordance)"),
                        apparent = round(c_apparent, 4),
                        optimism = round(mean_optimism, 4),
                        corrected = round(c_corrected, 4),
                        n_bootstrap = as.integer(length(valid_optimism))
                    ))

                    table$setRow(rowNo = 2, values = list(
                        metric = "Somers' Dxy",
                        apparent = round(dxy_apparent, 4),
                        optimism = round(dxy_optimism, 4),
                        corrected = round(dxy_corrected, 4),
                        n_bootstrap = as.integer(length(valid_optimism))
                    ))

                    table$setRow(rowNo = 3, values = list(
                        metric = .("Calibration slope"),
                        apparent = 1.0000,
                        optimism = if (is.finite(mean_slope)) round(1 - mean_slope, 4) else "",
                        corrected = if (is.finite(mean_slope)) round(mean_slope, 4) else "",
                        n_bootstrap = as.integer(length(valid_slopes))
                    ))

                    # Get display name
                    labelled_data <- private$.getData()
                    original_names_mapping <- labelled_data$original_names_mapping
                    title2 <- .survivalDisplayName(self$options$explanatory, original_names_mapping)

                    table$setTitle(.fmt(.("Bootstrap Internal Validation - {title}"), title = title2))
                    table$setNote("model", private$.bootstrapScope())

                    # Interpretation note
                    interp <- ifelse(
                        mean_optimism > 0.05,
                        .("Substantial optimism detected; the apparent C-index overestimates the model's true discriminative ability."),
                        ifelse(mean_optimism > 0.02,
                               .("Moderate optimism detected; the corrected C-index provides a more realistic estimate."),
                               .("Minimal optimism; the apparent performance is close to the internally validated estimate.")
                        )
                    )

                    slope_interp <- if (!is.finite(mean_slope)) {
                        ""  # The slope-specific note already explains why it was withheld.
                    } else paste0(" ", ifelse(
                        mean_slope < 0.8,
                        .("Calibration slope < 0.8 suggests the model predictions are too extreme (overfitting)."),
                        ifelse(mean_slope < 0.9,
                               .("Calibration slope slightly below 1 indicates mild overfitting."),
                               ifelse(mean_slope > 1.1,
                                      .("Calibration slope above 1 suggests the predictions are too moderate (underfitting)."),
                                      .("Calibration slope near 1 indicates little overfitting.")))
                    ))

                    table$setNote("interpretation", paste0(
                        interp, slope_interp, " ",
                        .fmt(.("Based on {n} successful bootstrap resamples."), n = length(valid_optimism))
                    ))

                    # Populate explanation if summaries enabled
                    if (self$options$showSummaries) {
                        private$.populateBootstrapValidationExplanation(
                            c_apparent, c_corrected, mean_optimism, mean_slope,
                            length(valid_optimism), n_events, slope_reason
                        )
                    }

                }, error = function(e) {
                    msg <- .fmt(.("Bootstrap validation failed: {message}"), message = conditionMessage(e))
                    table$setNote("unavailable", .rocLabel(msg, note = TRUE))
                    private$.addNotice("WARNING", .("Bootstrap validation unavailable"), msg)
                })
            }


            ,
            .bootstrapScope = function() {
                .("Validation covers the group Cox model with any selected stratification. Separate models with age adjustment or splines are excluded.")
            },
            .populateBootstrapValidationExplanation = function(
                c_apparent, c_corrected, optimism, cal_slope,
                n_successful, n_events, slope_reason = NULL
            ) {

                # C-index quality rating
                c_rating <- if (c_corrected >= 0.8) "excellent"
                            else if (c_corrected >= 0.7) "good"
                            else if (c_corrected >= 0.6) "moderate"
                            else "poor"

                html <- paste0(
                    paste0(
                        "<h3>",
                        .("Bootstrap Internal Validation"),
                        "</h3>"),
                    "<p>",
                    private$.bootstrapScope(),
                    "</p><p>",
                    .("Internal validation assesses whether a Cox model's apparent performance is optimistic due to overfitting. The bootstrap method (Harrell 1996) estimates the <b>optimism</b>: the amount by which the apparent C-index overestimates the model's true discriminative ability on new data."),
                    "</p>",
                    paste0(
                        "<h4>",
                        .("Results Summary"),
                        "</h4>"),
                    "<ul><li>",
                    .pasteT(.("<b>Apparent C-index:</b> {cApparent} (performance on the data used to build the model)"), cApparent = round(c_apparent, 3)),
                    "</li><li>",
                    .pasteT(.("<b>Optimism:</b> {optimism} (average over-estimation from {nSuccessful} bootstrap resamples)"), optimism = round(optimism, 3), nSuccessful = n_successful),
                    "</li><li>",
                    .pasteT(.("<b>Corrected C-index:</b> {cCorrected} (realistic estimate of model performance; rated as <b>{cRating}</b>)"), cCorrected = round(c_corrected, 3), cRating = c_rating),
                    "</li><li>",
                    # The table blanks a non-finite slope; never print "NA" here.
                    if (is.finite(cal_slope))
                        .pasteT(.("<b>Calibration slope:</b> {calSlope} (ideal = 1.0; values &lt; 1 indicate overfitting)"), calSlope = round(cal_slope, 3))
                    else if (!is.null(slope_reason)) slope_reason
                    else .("<b>Calibration slope:</b> not estimable; it could not be estimated across the bootstrap resamples, so it is withheld."),
                    "</li></ul>",
                    paste0(
                        "<h4>",
                        .("Interpretation Guide"),
                        "</h4>"),
                    "<table border='1' cellpadding='5' style='border-collapse:collapse;'>",
                    paste0(
                        "<tr><th>",
                        .("Metric"),
                        "</th><th>",
                        .("Ideal Value"),
                        "</th><th>",
                        .("Concern Threshold"),
                        "</th></tr>"),
                    paste0(
                        "<tr><td>",
                        .("C-index"),
                        "</td><td>\u2265 0.7</td><td>",
                        .("&lt; 0.6 (poor discrimination)"),
                        "</td></tr>"),
                    paste0(
                        "<tr><td>",
                        .("Optimism"),
                        "</td><td>&lt; 0.02</td><td>",
                        .("&gt; 0.05 (overfitting)"),
                        "</td></tr>"),
                    paste0(
                        "<tr><td>",
                        .("Calibration slope"),
                        "</td><td>1.0</td><td>",
                        .("&lt; 0.8 (predictions too extreme)"),
                        "</td></tr>"),
                    "</table>",
                    paste0(
                        "<h4>",
                        .("How It Works"),
                        "</h4>"),
                    "<p>",
                    .pasteT(.("For each of {nSuccessful} bootstrap resamples:"), nSuccessful = n_successful),
                    "</p><ol>",
                    paste0(
                        "<li>",
                        .("A bootstrap sample (same size, with replacement) is drawn"),
                        "</li>"),
                    paste0(
                        "<li>",
                        .("The Cox model is fit on the bootstrap sample (apparent performance)"),
                        "</li>"),
                    paste0(
                        "<li>",
                        .("The bootstrap model is tested on the ORIGINAL data (test performance)"),
                        "</li>"),
                    paste0(
                        "<li>",
                        .("Optimism = apparent - test performance"),
                        "</li>"),
                    "</ol>",
                    paste0(
                        "<p>",
                        .("The corrected C-index = apparent C-index minus average optimism."),
                        "</p>"),
                    paste0(
                        "<h4>",
                        .("Clinical Context"),
                        "</h4>"),
                    "<p>",
                    .pasteT(.("This model was built on {nEvents} events. {caution} The bootstrap correction removes optimism relative to THIS dataset and this set of predictors only; it cannot show how the model behaves in a different population, laboratory or era. Only fitting the same model to independent data answers that question."), nEvents = n_events, caution = if (n_events < 20) {
                        .("With fewer than 20 events, the model is at high risk of overfitting.")
                    } else if (n_events < 50) {
                        .("With 20-50 events, moderate caution is warranted.")
                    } else {
                        .("With 50+ events, the model has reasonable stability.")
                    }),
                    "</p><p><i>",
                    .("Reference: Harrell FE Jr, Lee KL, Mark DB (1996). Multivariable prognostic models: issues in developing models, evaluating assumptions and adequacy, and measuring and reducing errors. Statistics in Medicine, 15(4), 361-387."),
                    "</i></p>")
                self$results$bootstrapValidationExplanation$setContent(html)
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
                myoutcome <- results$name2outcome
                mydata <- results$cleanData

                # Ensure time is numeric
                mydata[[mytime]] <- jmvcore::toNumeric(mydata[[mytime]])

                # Get total observed time
                total_time <- sum(mydata[[mytime]])

                # Get total events
                # Count only primary events (event type 1), not competing events (type 2)
                total_events <- sum(mydata[[myoutcome]] == 1, na.rm = TRUE)

                # Get time unit
                time_unit <- .timeUnitWord(self$options$timetypeoutput)

                # Get rate multiplier
                rate_multiplier <- suppressWarnings(as.numeric(self$options$rate_multiplier))
                if (length(rate_multiplier) != 1L || !is.finite(rate_multiplier) || rate_multiplier <= 0) {
                    self$results$personTimeTable$setNote("multiplier",
                        .("The Rate Multiplier must be greater than zero; 100 was used instead."))
                    rate_multiplier <- 100
                }
                if (!is.finite(total_time) || total_time <= 0) {
                    self$results$personTimeTable$setNote("zero_time",
                        .("No positive person-time was accrued, so incidence rates cannot be calculated."))
                    return()
                }

                # Calculate overall incidence rate
                overall_rate <- (total_events / total_time) * rate_multiplier

                # Calculate confidence intervals using Poisson exact method
                ci_lower <- (stats::qchisq(0.025, 2*total_events) / 2) / total_time * rate_multiplier
                ci_upper <- (stats::qchisq(0.975, 2*(total_events + 1)) / 2) / total_time * rate_multiplier

                # Rows: overall, one per group, one per interval. The bounds below the longest follow-up
                # give the intervals, so a bound beyond it changes the rows laid out in .init().
                myexplanatory <- results$name3explanatory
                groups <- private$.explanatoryLevels() %||%
                    (if (!is.null(myexplanatory) && myexplanatory %in% names(mydata)) levels(droplevels(factor(mydata[[myexplanatory]]))))
                max_followup <- max(mydata[[mytime]], na.rm = TRUE)
                time_intervals <- private$.intervalBounds()
                time_intervals <- time_intervals[time_intervals < max_followup]
                pt_rows <- private$.personTimeRows(groups, time_intervals, last = max_followup)
                private$.layoutTable("personTimeTable", pt_rows)

                self$results$personTimeTable$setNote("rate_unit",
                    .fmt(.("Rates are per {m} person-{unit}."), m = rate_multiplier, unit = time_unit))

                # Exact (Garwood) bounds: a row with almost no accrued person-time
                # genuinely cannot rule out a very high rate. Correct, but it looks
                # like a bug without a footnote saying so. Do not cap it.
                self$results$personTimeTable$setNote(
                    "ci",
                    .("Exact (Garwood) Poisson 95% CI. Rows with 0 events give a one-sided 97.5% upper bound; intervals with very little accrued person-time yield correspondingly wide bounds."))

                round_rate <- function(x) {
                    ifelse(!is.finite(x) | x == 0 | abs(x) >= 0.01, round(x, 2), signif(x, 3))
                }

                # Add to personTimeTable - first the overall row
                self$results$personTimeTable$setRow(rowKey="overall", values=list(
                    events=total_events,
                    person_time=.roundFollowupTime(total_time, 2),
                    rate=overall_rate,
                    rate_ci_lower=ci_lower,
                    rate_ci_upper=ci_upper
                ))

                # FIX: Add group-stratified person-time analysis
                # If explanatory variable exists, calculate person-time for each group
                zero_pt_groups <- character(0)
                if (!is.null(myexplanatory) && myexplanatory %in% names(mydata)) {
                    for (group in groups) {
                        # Filter data for this group
                        group_data <- mydata[mydata[[myexplanatory]] == group, ]
                        group_key <- paste0("group:", group)

                        if (nrow(group_data) > 0) {
                            # Calculate group-specific metrics
                            group_time <- sum(group_data[[mytime]], na.rm = TRUE)
                            group_events <- sum(group_data[[myoutcome]] == 1, na.rm = TRUE)

                            # Calculate group incidence rate
                            if (group_time > 0) {
                                group_rate <- (group_events / group_time) * rate_multiplier

                                # Calculate confidence intervals using Poisson exact method
                                if (group_events > 0) {
                                    group_ci_lower <- (stats::qchisq(0.025, 2*group_events) / 2) / group_time * rate_multiplier
                                    group_ci_upper <- (stats::qchisq(0.975, 2*(group_events + 1)) / 2) / group_time * rate_multiplier
                                } else {
                                    group_ci_lower <- 0
                                    group_ci_upper <- (stats::qchisq(0.975, 2) / 2) / group_time * rate_multiplier
                                }

                                # Add to personTimeTable with group label
                                self$results$personTimeTable$setRow(rowKey=group_key, values=list(
                                    events=group_events,
                                    person_time=.roundFollowupTime(group_time, 2),
                                    rate=group_rate,
                                    rate_ci_lower=group_ci_lower,
                                    rate_ci_upper=group_ci_upper
                                ))
                            } else {
                                zero_pt_groups <- c(zero_pt_groups, as.character(group))
                                self$results$personTimeTable$setRow(rowKey=group_key, values=list(
                                    events=group_events,
                                    person_time=0,
                                    rate="",
                                    rate_ci_lower="",
                                    rate_ci_upper=""
                                ))
                            }
                        } else {
                            .blankRow(self$results$personTimeTable, group_key, list(interval = pt_rows[[group_key]]), "events",
                                .("No patients remain in this group after exclusions."))
                        }
                    }
                }
                self$results$personTimeTable$setNote(
                    "zero_pt_groups",
                    if (length(zero_pt_groups) > 0)
                        .fmt(.("No positive person-time was accrued in group(s): {groups}. Their events are included in the Overall row, and their rates are left blank."),
                             groups = paste(.rocLabel(zero_pt_groups, note = TRUE), collapse = ", "))
                )

                # Parse time intervals for stratified analysis
                intervals_typed <- private$.intervalsTyped()
                intervals_dropped <- intervals_typed[!suppressWarnings(as.numeric(intervals_typed)) %in% time_intervals]
                if (length(intervals_dropped) > 0)
                    self$results$personTimeTable$setNote("intervals", .fmt(
                        .("Interval bounds not used: {values}. Each must be a positive number below the longest follow-up ({max})."),
                        values = paste(intervals_dropped, collapse = ", "),
                        max = base::format(signif(max_followup, 6), trim = TRUE)))

                if (length(time_intervals) > 0) {
                    # Create time intervals bounded by observed maximum follow-up
                    breaks <- c(0, time_intervals, max_followup)

                    # Loop through intervals
                    for (i in 1:(length(breaks)-1)) {
                        start_time <- breaks[i]
                        end_time <- breaks[i+1]

                        # Add checkpoint for responsiveness
                        if (i %% 5 == 0) {
                            private$.checkpoint()
                        }

                        # Filter data for this interval
                        if (i == 1) {
                            # For first interval, include patients from the beginning
                            interval_data <- mydata
                            # But truncate follow-up time to the interval end
                            follow_up_times <- pmin(mydata[[mytime]], end_time)
                            # Count only primary events (type 1) within this interval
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

                            # Count only primary events (type 1) within this interval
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
                            self$results$personTimeTable$setRow(rowKey=paste0("from:", start_time), values=list(
                                interval=pt_rows[[paste0("from:", start_time)]],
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
                landmark_suffix <- htmltools::htmlEscape(private$.landmarkSuffix())
                summary_html <- paste0(
                    paste0(
                        "<h4>",
                        .("Person-Time Analysis Summary"),
                        "</h4><p>"),
                    .pasteT(.("Total follow-up time: <b>{totalTime} {timeUnit}</b>"), totalTime = .roundFollowupTime(total_time, 1), timeUnit = time_unit),
                    "</p> <p>",
                    .pasteT(.("Number of events: <b>{totalEvents}</b>"), totalEvents = total_events),
                    "</p> <p>",
                    .pasteT(.("Overall incidence rate: <b>{overallRate}</b> per {rateMultiplier} person-{timeUnit} {lb}95% CI: {ciLower}-{ciUpper}]"), overallRate = round_rate(overall_rate), rateMultiplier = rate_multiplier, timeUnit = time_unit, ciLower = round_rate(ci_lower), ciUpper = round_rate(ci_upper), lb = "["),
                    "</p> <p>",
                    .("This represents the rate at which events occurred in your study population. The incidence rate is calculated as the number of events divided by the total person-time at risk."),
                    landmark_suffix,
                    "</p>")

                self$results$personTimeSummary$setContent(summary_html)

                # Add explanatory output for person-time analysis
                if (self$options$showExplanations) {
                    person_time_explanation_html <- paste0(
                        '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 152, 255, 0.07); border-left: 4px solid #4169e1; color: inherit;"><h4 style="margin-top: 0; color: inherit;">',
                        .("Understanding Person-Time Analysis"),
                        '</h4><p style="margin-bottom: 10px;">',
                        .("Person-time analysis calculates incidence rates by accounting for the total time each patient was at risk:"),
                        '</p><ul style="margin-left: 20px;"><li>',
                        .("<strong>Person-Time:</strong> Sum of individual follow-up periods for all patients in each group"),
                        "</li><li>",
                        .("<strong>Incidence Rate:</strong> Events per unit time (e.g., per 100 person-years)"),
                        "</li><li>",
                        .("<strong>95% CI:</strong> Confidence interval calculated using the exact (Garwood) Poisson method"),
                        '</li></ul><p style="margin-bottom: 5px;"><strong>',
                        .("Clinical interpretation:"),
                        '</strong></p><ul style="margin-left: 20px;"><li>',
                        .("Person-time analysis handles varying follow-up durations effectively"),
                        "</li><li>",
                        .("Higher rates indicate more frequent event occurrence in that group"),
                        "</li><li>",
                        .("Particularly useful when follow-up times vary significantly between groups"),
                        "</li><li>",
                        .("These are <strong>crude</strong> rates: each assumes a constant hazard over the interval it summarizes, and none is adjusted for any other variable. Where the hazard changes with time, prefer the Kaplan-Meier and Cox output above"),
                        "</li><li>",
                        .("No rate ratio or between-group test is computed here; use the log-rank test and the hazard ratio for group comparisons"),
                        "</li></ul></div>")
                    self$results$personTimeExplanation$setContent(person_time_explanation_html)
                }
            }

            ,
            .survPlotLogLog = function(.data, time_var, outcome_var, factor_var, ...) {
                # Keep the finalfit::surv_plot styling contract (Lancet palette, font
                # sizes, theme_classic, and theme_cleantable on the risk table) while
                # fitting survival::survfit(..., conf.type = "log-log") so the plotted
                # confidence ribbon matches medianTable and survTable.
                invisible(finalfit::surv_plot)
                args <- list(...)
                .formula <- .asSurvivalFormula(
                    private$.buildSurvFormula(time_var, outcome_var, factor_var, ns_prefix = FALSE)
                )
                fit <- survival::survfit(.formula, data = .data, conf.type = "log-log")
                fit$call$formula <- .formula
                args$fit <- fit
                args$data <- .data
                if (is.null(args$xlab)) args$xlab <- "Time"
                if (is.null(args$ylab)) args$ylab <- "Probability"
                if (is.null(args$censor)) args$censor <- FALSE
                if (is.null(args$conf.int)) args$conf.int <- FALSE
                if (is.null(args$risk.table)) args$risk.table <- TRUE
                if (is.null(args$linetype)) args$linetype <- "strata"
                if (is.null(args$palette)) args$palette <- "lancet"
                if (is.null(args$legend.title)) args$legend.title <- ""
                if (is.null(args$font.x)) args$font.x <- 14
                if (is.null(args$font.y)) args$font.y <- 14
                if (is.null(args$font.tickslab)) args$font.tickslab <- 12
                if (is.null(args$ggtheme)) args$ggtheme <- ggplot2::theme_classic()
                ggsurv <- do.call(survminer::ggsurvplot, args)
                if (!is.null(ggsurv$table)) {
                    ggsurv$table <- ggsurv$table + survminer::theme_cleantable()
                }
                ggsurv
            }

            # Survival Curve ----
            ,
            .plot = function(image, ggtheme, theme, ...) {
                sc <- self$options$sc

                if (!sc)
                    return()

                # Ask .isCompetingRisk(state), not the options. The option pair
                # `multievent && analysistype == "compete"` is FALSE for an
                # outcomeorganizer hand-off (0/1/2 status, multievent unset), so
                # this guard never fired and the curve rendered fully INVERTED:
                # the group holding every real event drew a flat line at 1.000
                # while the group with zero real events fell to 0.225. The flag is
                # read off image$state because .load() can render without .run().
                if (private$.isCompetingRisk(image$state))
                    return(private$.competingRiskPlotRefusal(
                        .("The Kaplan-Meier survival curve"), ggtheme))

                results <- image$state

                if (is.null(results)) {
                    return()
                }

                mytime <- results$name1time
                myoutcome <- results$name2outcome
                myfactor <- results$name3explanatory

                y_lo <- suppressWarnings(as.numeric(self$options$ybegin_plot))
                y_hi <- suppressWarnings(as.numeric(self$options$yend_plot))
                if (length(y_lo) != 1L || !is.finite(y_lo) || length(y_hi) != 1L || !is.finite(y_hi) ||
                    y_lo < 0 || y_hi > 1 || y_lo >= y_hi) {
                    y_lo <- 0
                    y_hi <- 1
                }

                plotData <- results$cleanData

                plotData[[mytime]] <-
                    jmvcore::toNumeric(plotData[[mytime]])

                # Display name of the grouping variable; a state saved before it was stored
                # falls back to the column name.
                title2 <- if (is.null(results$title2)) myfactor else results$title2

                plot <- private$.survPlotLogLog(
                    .data = plotData,
                    time_var = mytime,
                    outcome_var = myoutcome,
                    factor_var = myfactor,
                    xlab = private$.timeAxisLabel(),
                    pval = self$options$pplot,
                    pval.method = self$options$pplot,
                    legend = 'top',
                    legend.title = title2,
                    legend.labs = levels(factor(plotData[[myfactor]])),
                    break.time.by = private$.plotBy(),
                    xlim = c(0, private$.plotEndTime()),
                    ylim = c(y_lo, y_hi),
                    title = .fmt(
                        .("Survival curves for {group}"),
                        group = title2
                    ),
                    subtitle = .("Based on Kaplan-Meier estimates"),
                    risk.table = self$options$risktable,
                    conf.int = self$options$ci95,
                    censor = self$options$censored,
                    surv.median.line = self$options$medianline
                )

                # plot <- plot + ggtheme

                print(plot)
                TRUE

            }



            # Cumulative Events ----
            # https://rpkgs.datanovia.com/survminer/survminer_cheatsheet.pdf
            ,
            .plot2 = function(image2, ggtheme, theme, ...) {
                ce <- self$options$ce

                if (!ce)
                    return()

                # See .plot(): the option pair misses the outcomeorganizer
                # hand-off and this curve renders inverted.
                if (private$.isCompetingRisk(image2$state))
                    return(private$.competingRiskPlotRefusal(
                        .("The cumulative-events plot"), ggtheme))

                results <- image2$state

                if (is.null(results)) {
                    return()
                }

                mytime <- results$name1time
                myoutcome <- results$name2outcome
                myfactor <- results$name3explanatory

                y_lo <- suppressWarnings(as.numeric(self$options$ybegin_plot))
                y_hi <- suppressWarnings(as.numeric(self$options$yend_plot))
                if (length(y_lo) != 1L || !is.finite(y_lo) || length(y_hi) != 1L || !is.finite(y_hi) ||
                    y_lo < 0 || y_hi > 1 || y_lo >= y_hi) {
                    y_lo <- 0
                    y_hi <- 1
                }

                plotData <- results$cleanData

                plotData[[mytime]] <-
                    jmvcore::toNumeric(plotData[[mytime]])

                # Display name of the grouping variable; a state saved before it was stored
                # falls back to the column name.
                title2 <- if (is.null(results$title2)) myfactor else results$title2

                plot2 <- private$.survPlotLogLog(
                    .data = plotData,
                    time_var = mytime,
                    outcome_var = myoutcome,
                    factor_var = myfactor,
                    xlab = private$.timeAxisLabel(),
                    pval = self$options$pplot,
                    pval.method = self$options$pplot,
                    legend = 'top',
                    legend.title = title2,
                    legend.labs = levels(factor(plotData[[myfactor]])),
                    break.time.by = private$.plotBy(),
                    xlim = c(0, private$.plotEndTime()),
                    ylim = c(y_lo, y_hi),
                    title = .fmt(
                        .("Cumulative events for {group}"),
                        group = title2
                    ),
                    fun = "event",
                    risk.table = self$options$risktable,
                    conf.int = self$options$ci95,
                    censor = self$options$censored,
                    surv.median.line = self$options$medianline
                )

                print(plot2)
                TRUE

            }



            # Cumulative Hazard ----
            ,
            .plot3 = function(image3, ggtheme, theme, ...) {
                ch <- self$options$ch

                if (!ch)
                    return()

                # See .plot(): the option pair misses the outcomeorganizer
                # hand-off and this curve renders inverted.
                if (private$.isCompetingRisk(image3$state))
                    return(private$.competingRiskPlotRefusal(
                        .("The cumulative-hazard plot"), ggtheme))

                results <- image3$state

                if (is.null(results)) {
                    return()
                }

                mytime <- results$name1time
                myoutcome <- results$name2outcome
                myfactor <- results$name3explanatory

                plotData <- results$cleanData

                plotData[[mytime]] <-
                    jmvcore::toNumeric(plotData[[mytime]])

                # Display name of the grouping variable; a state saved before it was stored
                # falls back to the column name.
                title2 <- if (is.null(results$title2)) myfactor else results$title2

                plot3 <- private$.survPlotLogLog(
                    .data = plotData,
                    time_var = mytime,
                    outcome_var = myoutcome,
                    factor_var = myfactor,
                    xlab = private$.timeAxisLabel(),
                    ylab = .("Cumulative Hazard"),
                    pval = self$options$pplot,
                    pval.method = self$options$pplot,
                    legend = 'top',
                    legend.title = title2,
                    legend.labs = levels(factor(plotData[[myfactor]])),
                    break.time.by = private$.plotBy(),
                    xlim = c(0, private$.plotEndTime()),
                    # For cumulative hazard, use NULL to allow auto-scaling beyond 1.0
                    ylim = NULL,
                    title = .fmt(
                        .("Cumulative hazard for {group}"),
                        group = title2
                    ),
                    fun = "cumhaz",
                    risk.table = self$options$risktable,
                    conf.int = self$options$ci95,
                    censor = self$options$censored,
                    # survminer refuses median lines when fun = "cumhaz"; draw them
                    # on the cumulative hazard scale (-log(0.5) = log(2)) below.
                    surv.median.line = "none"
                )

                if (inherits(plot3, "ggsurvplot") &&
                    self$options$medianline %in% c("h", "v", "hv")) {
                    med_formula <- .asSurvivalFormula(private$.buildSurvFormula(mytime, myoutcome, myfactor))
                    med_fit <- tryCatch(
                        survival::survfit(med_formula, data = plotData, conf.type = "log-log"),
                        error = function(e) NULL
                    )
                    if (!is.null(med_fit)) {
                        med_tbl <- summary(med_fit)$table
                        med_vals <- if (is.matrix(med_tbl)) med_tbl[, "median"] else med_tbl[["median"]]
                        med_vals <- suppressWarnings(as.numeric(med_vals))
                        med_vals <- med_vals[is.finite(med_vals)]
                        if (length(med_vals) > 0) {
                            if (self$options$medianline %in% c("h", "hv")) {
                                plot3$plot <- plot3$plot + ggplot2::geom_hline(
                                    yintercept = log(2), linetype = "dashed", color = "grey40")
                            }
                            if (self$options$medianline %in% c("v", "hv")) {
                                plot3$plot <- plot3$plot + ggplot2::geom_vline(
                                    xintercept = med_vals, linetype = "dashed", color = "grey40")
                            }
                        }
                    }
                }

                print(plot3)
                TRUE
            }
            
            # Log-Log Survival Plot (for PH assumption) ----
            ,
            .plot7 = function(image7, ggtheme, theme, ...) {
                loglog <- self$options$loglog

                if (!loglog)
                    return()

                # See .plot(): the option pair misses the outcomeorganizer
                # hand-off and this curve renders inverted.
                if (private$.isCompetingRisk(image7$state))
                    return(private$.competingRiskPlotRefusal(
                        .("The log-log survival plot"), ggtheme))

                results <- image7$state

                if (is.null(results)) {
                    return()
                }

                mytime <- results$name1time
                mytime <- jmvcore::constructFormula(terms = mytime)

                myoutcome <- results$name2outcome
                myoutcome <-
                    jmvcore::constructFormula(terms = myoutcome)

                myfactor <- results$name3explanatory
                myfactor <-
                    jmvcore::constructFormula(terms = myfactor)

                plotData <- results$cleanData

                plotData[[mytime]] <-
                    jmvcore::toNumeric(plotData[[mytime]])

                myformula <- .asSurvivalFormula(private$.buildSurvFormula(mytime, myoutcome, myfactor))

                km_fit <- survival::survfit(myformula, data = plotData, conf.type = "log-log")

                # Display name of the grouping variable; a state saved before it was stored
                # falls back to the column name.
                title2 <- if (is.null(results$title2)) myfactor else results$title2

                # log(-log S(t)) against log(t) from the Kaplan-Meier fit at its own event times.
                # The estimate is a step function, so it is drawn with geom_step. (This used to try
                # finalfit::surv_plot() + scale_x_log10() first; that always errored, and users only
                # ever saw a fallback that sampled the curve on a 100-point grid.)
                km_summary <- summary(km_fit, censored = FALSE)
                plot_data <- data.frame(
                    time = km_summary$time,
                    surv = km_summary$surv,
                    strata = if (is.null(km_summary$strata)) "Overall"
                             else sub("^[^=]*=", "", as.character(km_summary$strata))
                )
                # log(-log S) is undefined at S = 1 and S = 0, log(t) at t = 0.
                plot_data <- plot_data[plot_data$time > 0 & plot_data$surv > 0 & plot_data$surv < 1, ]
                if (nrow(plot_data) == 0)
                    return(FALSE)
                plot_data$log_time <- log(plot_data$time)
                plot_data$log_log_surv <- log(-log(plot_data$surv))

                plot7 <- ggplot2::ggplot(plot_data, ggplot2::aes(x = log_time, y = log_log_surv, colour = strata)) +
                    ggplot2::geom_step(linewidth = 1) +
                    ggplot2::labs(
                        x = private$.timeAxisLabel(log_time = TRUE),
                        y = .("log(-log(Survival))"),
                        colour = title2,
                        title = .fmt(
                            .("Log-log plot for {group}"),
                            group = title2
                        ),
                        subtitle = .("Parallel lines suggest proportional hazards")
                    ) +
                    ggtheme

                print(plot7)
                TRUE
            }


            # KMunicate Style ----
            ,
            .plot6 = function(image6, ggtheme, theme, ...) {
                kmunicate <- self$options$kmunicate

                if (!kmunicate)
                    return()

                # See .plot(): the option pair misses the outcomeorganizer
                # hand-off and this curve renders inverted.
                if (private$.isCompetingRisk(image6$state))
                    return(private$.competingRiskPlotRefusal(
                        .("The KMunicate-style plot"), ggtheme))

                results <- image6$state

                if (is.null(results)) {
                    return()
                }

                mytime <- results$name1time
                mytime <- jmvcore::constructFormula(terms = mytime)

                myoutcome <- results$name2outcome
                myoutcome <-
                    jmvcore::constructFormula(terms = myoutcome)


                myfactor <- results$name3explanatory
                myfactor <-
                    jmvcore::constructFormula(terms = myfactor)

                plotData <- results$cleanData

                plotData[[mytime]] <-
                    jmvcore::toNumeric(plotData[[mytime]])




                myformula <- .asSurvivalFormula(private$.buildSurvFormula(mytime, myoutcome, myfactor))

                km_fit <- survival::survfit(myformula, data = plotData, conf.type = "log-log")

                time_scale <- seq(0, private$.plotEndTime(), by = private$.plotBy())

                km_theme <- if (inherits(ggtheme, "theme")) ggtheme
                    else if (is.list(ggtheme)) {
                        found <- Filter(function(z) inherits(z, "theme"), ggtheme)
                        if (length(found) > 0) found[[1]] else NULL
                    } else NULL
                km_args <- list(
                    fit = km_fit,
                    time_scale = time_scale,
                    .xlab = private$.timeAxisLabel(),
                    .risk_table = if (isTRUE(self$options$risktable)) "KMunicate" else NULL,
                    .alpha = if (isTRUE(self$options$ci95)) 0.25 else 0
                )
                if (!is.null(km_theme)) km_args$.theme <- km_theme

                plot6 <- .quietly(do.call(KMunicate::KMunicate, km_args))

                .quietly(print(plot6))
                TRUE

            }


            # Residuals Plot ----
            ,
            .plot9 = function(image9, ggtheme, theme, ...) {
                residual_diagnostics <- self$options$residual_diagnostics

                if (!residual_diagnostics)
                    return()

                # Residuals come from the Cox fit, which is refused under
                # competing risks -- see .plot() for why the option pair alone
                # let the hand-off through.
                if (private$.isCompetingRisk(image9$state))
                    return(private$.competingRiskPlotRefusal(
                        .("Cox residual diagnostics"), ggtheme))

                plot_state <- image9$state

                if (is.null(plot_state) || is.null(plot_state$residuals_data)) {
                    return()
                }

                residuals_data <- plot_state$residuals_data
                
                tryCatch({
                    # Create residuals plot
                    # Older saved states carry no lp column; fall back to the row index.
                    has_lp <- !is.null(residuals_data$lp)
                    residuals_data$.x <- if (has_lp) residuals_data$lp else residuals_data$observation
                    plot9 <- ggplot2::ggplot(residuals_data, ggplot2::aes(x = .x, y = martingale)) +
                        ggplot2::geom_point(color = "blue", alpha = 0.6) +
                        ggplot2::geom_hline(yintercept = 0, linetype = "dashed")
                    # A loess smoother needs a spread of x; a single binary
                    # covariate gives two lp values, where group means say it all.
                    if (length(unique(residuals_data$.x)) >= 10) {
                        plot9 <- plot9 +
                            ggplot2::geom_smooth(method = "loess", se = TRUE, color = "red", formula = y ~ x)
                    } else {
                        plot9 <- plot9 +
                            ggplot2::stat_summary(fun = mean, geom = "point", shape = 4, size = 4, color = "red")
                    }
                    plot9 <- plot9 +
                        ggplot2::labs(
                            x = if (has_lp) .("Linear predictor (log relative hazard)") else .("Observation index"),
                            y = .("Martingale residuals"),
                            title = .("Cox model residual diagnostics"),
                            subtitle = .("Martingale residuals against the linear predictor; a trend suggests a mis-specified functional form")
                        ) +
                        ggtheme
                    
                    print(plot9)
                    TRUE
                    
                }, error = function(e) {
                    image9$setError(.fmt(
                        .("Error creating residuals plot: {message}"),
                        message = conditionMessage(e)
                    ))
                    FALSE
                })
            }
            
            # cox.zph ----
            ,
            .plot8 = function(image8, ggtheme, theme, ...) {
                ph_cox <- self$options$ph_cox

                if (!ph_cox)
                    return()

                # Schoenfeld residuals come from the Cox fit, which is refused
                # under competing risks -- see .plot() for why the option pair
                # alone let the hand-off through.
                if (private$.isCompetingRisk(image8$state))
                    return(private$.competingRiskPlotRefusal(
                        .("The proportional-hazards (Schoenfeld) plot"), ggtheme))

                zph_state <- image8$state

                if (is.null(zph_state)) {
                    return()
                }

                tryCatch({
                    # Reconstruct Schoenfeld residual plots from serializable state
                    time_vals <- as.numeric(zph_state$time)
                    x_vals <- if (is.numeric(zph_state$x) && length(zph_state$x) == length(time_vals)) {
                        as.numeric(zph_state$x)
                    } else if (is.data.frame(zph_state$x) && nrow(zph_state$x) == length(time_vals)) {
                        as.numeric(zph_state$x[[1]])
                    } else {
                        time_vals
                    }
                    y_df <- zph_state$y
                    var_names <- zph_state$var_names
                    n_vars <- zph_state$n_vars
                    betas <- zph_state$betas

                    if (is.null(n_vars) || n_vars == 0) return()

                    # Build readable time tick labels on the transformed x axis
                    ord <- order(x_vals)
                    x_ord <- x_vals[ord]
                    t_ord <- time_vals[ord]
                    tick_pos <- unique(stats::quantile(x_ord, probs = seq(0, 1, length.out = min(5L, length(unique(x_ord)))), na.rm = TRUE, names = FALSE))
                    tick_idx <- vapply(tick_pos, function(tp) which.min(abs(x_ord - tp)), integer(1))
                    tick_labs <- base::format(signif(t_ord[tick_idx], 3), trim = TRUE)

                    # Create multi-panel plot for each variable contrast
                    plots <- list()
                    for (j in seq_len(n_vars)) {
                        var_name <- if (!is.null(var_names) && j <= length(var_names)) var_names[j] else paste("Var", j)
                        resid_vals <- y_df[[j]]
                        p_val <- if (!is.null(zph_state$table) && j <= nrow(zph_state$table)) {
                            zph_state$table[j, ncol(zph_state$table)]
                        } else NA
                        ref_beta <- if (!is.null(betas) && j <= length(betas) && is.finite(betas[j])) {
                            betas[j]
                        } else {
                            mean(resid_vals, na.rm = TRUE)
                        }

                        plot_df <- data.frame(x = x_vals, residual = resid_vals)
                        p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = x, y = residual)) +
                            ggplot2::geom_point(alpha = 0.5, size = 1) +
                            ggplot2::geom_smooth(method = "loess", se = TRUE, color = "red", formula = y ~ x) +
                            ggplot2::geom_hline(yintercept = ref_beta, linetype = "dashed", color = "grey50") +
                            ggplot2::scale_x_continuous(breaks = tick_pos, labels = tick_labs) +
                            ggplot2::labs(
                                x = private$.timeAxisLabel(),
                                y = .("Beta(t) (Scaled Schoenfeld Residuals)"),
                                title = paste0("PH Test: ", var_name),
                                subtitle = if (!is.na(p_val)) .pValueText(p_val) else NULL
                            ) +
                            ggtheme
                        plots[[j]] <- p
                    }

                    if (length(plots) == 1) {
                        print(plots[[1]])
                    } else {
                        # Use patchwork or gridExtra if available, otherwise just print first
                        if (requireNamespace("patchwork", quietly = TRUE)) {
                            combined <- patchwork::wrap_plots(plots)
                            print(combined)
                        } else {
                            # Fallback: arrange with gridExtra
                            tryCatch({
                                do.call(gridExtra::grid.arrange, c(plots, ncol = min(2, length(plots))))
                            }, error = function(e2) {
                                print(plots[[1]])
                            })
                        }
                    }
                    TRUE
                }, error = function(e) {
                    image8$setError(.fmt(
                        .("The proportional-hazards test plot could not be created: {message}"),
                        message = conditionMessage(e)
                    ))
                    FALSE
                })

            }
            
            # Set Explanation Content Helper ----
            ,
            .setExplanationContent = function(outputName, htmlContent) {
                if (self$options$showExplanations && !is.null(self$results[[outputName]])) {
                    self$results[[outputName]]$setContent(htmlContent)
                    if (identical(outputName, "residualDiagnosticsExplanation"))
                        self$results[[outputName]]$setVisible(isTRUE(self$options$residual_diagnostics))
                }
            }
            
            # Populate Explanations ----
            ,
            # Each paragraph, heading and cell below is one .() string, and a sentence built around a value is
            # one .pasteT() template
            # One method per panel, none over 350 lines
            .populateExplanations = function() {
                if (!self$options$showExplanations) return()

                # personTimeExplanation is written by the person-time method itself
                # (it describes exactly what that table contains); do not overwrite it here.
                private$.populateMedianExplanation()
                private$.populateCoxExplanation()
                private$.populateSurvivalTablesExplanation()
                private$.populateRmstExplanation()
                private$.populateResidualsExplanation()
                private$.populateSurvivalPlotsExplanation()
                private$.populateParametricExplanation()
            },

            .populateMedianExplanation = function() {
                if (private$.isCompetingRisk()) {
                    private$.setExplanationContent("medianSurvivalExplanation", paste0(
                        '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 149, 188, 0.1); border-left: 4px solid #17a2b8; color: inherit;"><h4>',
                        .("Understanding Competing-Risk Cumulative Incidence Medians"),
                        "</h4><p>",
                        .("In competing-risks mode, the median time is the earliest time at which the cause-specific Aalen-Johansen cumulative incidence of the event of interest reaches 50%. Competing events prevent the event of interest from occurring, so cumulative incidence frequently remains below 50% even with complete follow-up."),
                        "</p><p>",
                        .("Between-group differences are tested with Gray's test (shown in the table note) rather than the standard log-rank test."),
                        "</p></div>"))
                } else
                private$.setExplanationContent("medianSurvivalExplanation", paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 149, 188, 0.1); border-left: 4px solid #17a2b8; color: inherit;"><h4>',
                    .("Understanding Your Median Survival Results"),
                    "</h4><p>",
                    .("<strong>What is Median Survival?</strong> Under censoring, the Kaplan-Meier median is the earliest time at which the estimated survival probability reaches 50%. It need not equal the time at which half of the observed patients experienced the event."),
                    "</p><h5>",
                    .("How to Read Your Results:"),
                    '</h5><table style="width:100%; margin: 10px 0;"><tr style="background-color: rgba(138, 155, 172, 0.06); color: inherit;"><td style="padding: 5px;"><strong>',
                    .("Records"),
                    '</strong></td><td style="padding: 5px;">',
                    .("Total number of patients in your study group"),
                    '</td></tr><tr><td style="padding: 5px;"><strong>',
                    .("Events"),
                    '</strong></td><td style="padding: 5px;">',
                    .("Number of patients who experienced the outcome (e.g., death, recurrence)"),
                    '</td></tr><tr style="background-color: rgba(138, 155, 172, 0.06); color: inherit;"><td style="padding: 5px;"><strong>',
                    .("Median"),
                    '</strong></td><td style="padding: 5px;">',
                    .("Earliest time at which the estimated Kaplan-Meier survival probability reaches 50%"),
                    '</td></tr><tr><td style="padding: 5px;"><strong>',
                    .("95% CI"),
                    '</strong></td><td style="padding: 5px;">',
                    .("Range of median values compatible with the data (over repeated studies, 95% of such intervals contain the true median)"),
                    '</td></tr><tr style="background-color: rgba(138, 155, 172, 0.06); color: inherit;"><td style="padding: 5px;"><strong>',
                    .("Not Reached (NR)"),
                    '</strong></td><td style="padding: 5px;">',
                    .("Estimated Kaplan-Meier survival probability remained above 50% throughout observed follow-up. This may mean long survival, but short follow-up or heavy censoring gives the same result."),
                    "</td></tr></table><h5>",
                    .("Practical Example:"),
                    "</h5><p>",
                    .("If median survival = 24 months with 95% CI (18-30):"),
                    "</p><ul><li>",
                    .("Estimated survival probability reached 50% at 24 months"),
                    "</li><li>",
                    .("Medians from 18 to 30 months are compatible with these data; over repeated studies, 95% of such intervals would contain the true median"),
                    "</li><li>",
                    .("This helps summarize typical event timing while accounting for right-censoring"),
                    "</li></ul><h5>",
                    .("Important Notes:"),
                    "</h5><ul><li>",
                    .("Median is better than mean for survival data as it is not affected by extreme values"),
                    "</li><li>",
                    .("Wide confidence intervals suggest more uncertainty (often due to small sample size)"),
                    "</li><li>",
                    .("\"Not Reached\" means estimated survival remained above 50% during observed follow-up; check the follow-up duration and censoring before treating it as favorable survival"),
                    "</li></ul></div>"))
            },

            .populateCoxExplanation = function() {
                if (private$.isCompetingRisk()) {
                    private$.setExplanationContent("coxRegressionExplanation", paste0("<p>",
                        .("Cox regression is not fitted for a competing-risk outcome, so there are no hazard ratios to explain here. Use the cumulative incidence output."),
                        "</p>"))
                } else
                private$.setExplanationContent("coxRegressionExplanation", paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(255, 202, 33, 0.23); border-left: 4px solid #ffc107; color: inherit;"><h4>',
                    .("Understanding Your Cox Regression Results"),
                    "</h4><p>",
                    .("<strong>What is Cox Regression?</strong> This analysis compares the rate at which the event occurs between groups, using every patient for as long as they were actually followed."),
                    "</p><h5>",
                    .("Key Metric: Hazard Ratio (HR)"),
                    "</h5><p>",
                    .("The hazard ratio compares how fast the event is happening in one group versus another, counting only the patients still event-free at each moment. It is not a ratio of cumulative risks and it does not mean one group is X times more likely to have the event: an HR of 2 does not say that twice as many patients end up with the event by the end of follow-up. For cumulative percentages read the survival probability table and the Kaplan-Meier curve in this same analysis."),
                    '</p><table style="width:100%; margin: 10px 0; border-collapse: collapse;"><tr style="background-color: rgba(138, 155, 172, 0.06); color: inherit;"><th style="padding: 8px; text-align: left;">',
                    .("HR Value"),
                    '</th><th style="padding: 8px; text-align: left;">',
                    .("Meaning"),
                    '</th><th style="padding: 8px; text-align: left;">',
                    .("Plain English"),
                    '</th></tr><tr><td style="padding: 8px; border-top: 1px solid #dee2e6;"><strong>',
                    .("HR = 1.0"),
                    '</strong></td><td style="padding: 8px; border-top: 1px solid #dee2e6;">',
                    .("No difference"),
                    '</td><td style="padding: 8px; border-top: 1px solid #dee2e6;">',
                    .("Event rate is the same in both groups at any given moment"),
                    '</td></tr><tr style="background-color: rgba(255, 33, 67, 0.09); color: inherit;"><td style="padding: 8px;"><strong>',
                    .("HR = 2.0"),
                    '</strong></td><td style="padding: 8px;">',
                    .("Twice the hazard"),
                    '</td><td style="padding: 8px;">',
                    .("Event rate is 2\u00d7 as high at any given moment"),
                    '</td></tr><tr style="background-color: rgba(33, 159, 43, 0.1); color: inherit;"><td style="padding: 8px;"><strong>',
                    .("HR = 0.5"),
                    '</strong></td><td style="padding: 8px;">',
                    .("Half the hazard"),
                    '</td><td style="padding: 8px;">',
                    .("Event rate is half as high at any given moment"),
                    '</td></tr><tr style="background-color: rgba(255, 33, 67, 0.09); color: inherit;"><td style="padding: 8px;"><strong>',
                    .("HR = 3.0"),
                    '</strong></td><td style="padding: 8px;">',
                    .("Three times the hazard"),
                    '</td><td style="padding: 8px;">',
                    .("Event rate is 3\u00d7 as high at any given moment"),
                    '</td></tr><tr style="background-color: rgba(33, 159, 43, 0.1); color: inherit;"><td style="padding: 8px;"><strong>',
                    .("HR = 0.25"),
                    '</strong></td><td style="padding: 8px;">',
                    .("Quarter the hazard"),
                    '</td><td style="padding: 8px;">',
                    .("Event rate is one quarter as high at any given moment"),
                    "</td></tr></table><h5>",
                    .("Statistical Significance:"),
                    "</h5><ul><li>",
                    .("<strong>P-value < 0.05:</strong> The data are unlikely under the hypothesis of no difference. This is not the probability that the finding is due to chance."),
                    "</li><li>",
                    .("<strong>95% CI includes 1.0:</strong> The difference is NOT statistically significant"),
                    "</li><li>",
                    .("<strong>95% CI excludes 1.0:</strong> The difference IS statistically significant"),
                    "</li></ul><h5>",
                    .("Clinical Example:"),
                    "</h5><p>",
                    .("If Treatment A vs Treatment B shows HR = 0.60 (95% CI: 0.40-0.85, p=0.004):"),
                    '</p><ul style="background-color: rgba(33, 159, 43, 0.1); padding: 10px; border-radius: 5px; color: inherit;"><li>',
                    .("Treatment A has 0.60 times the hazard of Treatment B at any moment - a relative rate, not a 40% cut in cumulative risk"),
                    "</li><li>",
                    .("The result is statistically significant (p < 0.05 and CI excludes 1.0)"),
                    "</li><li>",
                    .("The interval 0.40 to 0.85 is the range of hazard ratios compatible with the data; it does not translate directly into a cumulative risk difference"),
                    "</li></ul><h5>",
                    .("Important Considerations:"),
                    "</h5><ul><li>",
                    .("HR assumes proportional hazards (the hazard ratio stays constant over time); it is not a cumulative risk ratio"),
                    "</li><li>",
                    .("Wide confidence intervals suggest uncertainty (often from small sample size)"),
                    "</li><li>",
                    .("Statistical significance does not always mean clinical importance"),
                    "</li></ul></div>"))
            },

            .populateSurvivalTablesExplanation = function() {
                if (private$.isCompetingRisk()) {
                    private$.setExplanationContent("survivalTablesExplanation", paste0(
                        '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 162, 64, 0.19); border-left: 4px solid #28a745; color: inherit;"><h4>',
                        .("Understanding Your Cumulative Incidence Tables"),
                        "</h4><p>",
                        .("In competing-risks mode, Kaplan-Meier survival probabilities are replaced by Aalen-Johansen cumulative incidence estimates. The cumulative incidence shows the absolute probability of experiencing the event of interest by each time point while accounting for competing events that preclude it."),
                        "</p></div>"))
                } else
                private$.setExplanationContent("survivalTablesExplanation", paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 162, 64, 0.19); border-left: 4px solid #28a745; color: inherit;"><h4>',
                    .("Understanding Your Survival Probability Tables"),
                    "</h4><p>",
                    .("<strong>What are Survival Tables?</strong> These tables show the percentage of patients surviving at key time points, which are standard benchmarks in medical research."),
                    "</p><h5>",
                    .("How to Read the Table Columns:"),
                    '</h5><table style="width:100%; margin: 10px 0; border-collapse: collapse;"><tr style="background-color: rgba(138, 155, 172, 0.06); color: inherit;"><th style="padding: 8px; text-align: left;">',
                    .("Column"),
                    '</th><th style="padding: 8px; text-align: left;">',
                    .("What It Means"),
                    '</th><th style="padding: 8px; text-align: left;">',
                    .("Example"),
                    '</th></tr><tr><td style="padding: 8px; border-top: 1px solid #dee2e6;"><strong>',
                    .("Time"),
                    '</strong></td><td style="padding: 8px; border-top: 1px solid #dee2e6;">',
                    .("Time point of measurement"),
                    '</td><td style="padding: 8px; border-top: 1px solid #dee2e6;">',
                    .("12 months (1 year)"),
                    '</td></tr><tr style="background-color: rgba(138, 155, 172, 0.06); color: inherit;"><td style="padding: 8px;"><strong>',
                    .("n.risk"),
                    '</strong></td><td style="padding: 8px;">',
                    .("Patients still being followed"),
                    '</td><td style="padding: 8px;">',
                    .("85 of 100 still in study"),
                    '</td></tr><tr><td style="padding: 8px;"><strong>',
                    .("n.event"),
                    '</strong></td><td style="padding: 8px;">',
                    .("Events since the previous time point"),
                    '</td><td style="padding: 8px;">',
                    .("6 events in this interval"),
                    '</td></tr><tr style="background-color: rgba(138, 155, 172, 0.06); color: inherit;"><td style="padding: 8px;"><strong>',
                    .("survival"),
                    '</strong></td><td style="padding: 8px;">',
                    .("% surviving past this time"),
                    '</td><td style="padding: 8px;">',
                    .("85% still event-free"),
                    '</td></tr><tr><td style="padding: 8px;"><strong>',
                    .("95% CI"),
                    '</strong></td><td style="padding: 8px;">',
                    .("Confidence range"),
                    '</td><td style="padding: 8px;">',
                    .("78-92% compatible with the data"),
                    "</td></tr></table><h5>",
                    .("Common Medical Benchmarks:"),
                    '</h5><div style="background-color: rgba(33, 152, 239, 0.13); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;"><ul style="margin: 5px 0;"><li>',
                    .("<strong>1-year survival:</strong> Short-term prognosis indicator"),
                    "</li><li>",
                    .("<strong>3-year survival:</strong> Medium-term outcome measure"),
                    "</li><li>",
                    .("<strong>5-year survival:</strong> Standard long-term benchmark (especially in cancer)"),
                    "</li><li>",
                    .("<strong>10-year survival:</strong> Very long-term outcomes (chronic diseases)"),
                    "</li></ul></div><h5>",
                    .("Practical Example:"),
                    "</h5><p>",
                    .("If your table shows:"),
                    '</p><table style="background-color: rgba(138, 155, 172, 0.06); padding: 5px; margin: 10px 0; color: inherit;"><tr><td>',
                    .("5-year survival = 72% (95% CI: 65-79%)"),
                    "</td></tr></table><p>",
                    .("This means:"),
                    "</p><ul><li>",
                    .("an estimated 72% remained event-free at 5 years"),
                    "</li><li>",
                    .("Rates from 65% to 79% are compatible with these data; over repeated studies, 95% of such intervals would contain the true rate"),
                    "</li><li>",
                    .("This can be compared to published rates for similar populations"),
                    "</li></ul><h5>",
                    .("Key Points to Remember:"),
                    "</h5><ul><li>",
                    .("Decreasing \"n.risk\" over time is normal (patients complete follow-up)"),
                    "</li><li>",
                    .("Wider confidence intervals at later times reflect fewer patients at risk"),
                    "</li><li>",
                    .("Compare your rates to established benchmarks in your field"),
                    "</li><li>",
                    .("Consider both statistical and clinical significance"),
                    "</li></ul></div>"))
            },

            .populateRmstExplanation = function() {
                private$.setExplanationContent("rmstExplanation", paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 41, 56, 0.13); border-left: 4px solid #6c757d; color: inherit;"><h4>',
                    .("Understanding Restricted Mean Survival Time (RMST)"),
                    "</h4><p>",
                    .("<strong>RMST:</strong> Average survival time up to a specified time horizon (\u03c4)."),
                    "</p><ul><li>",
                    .("<strong>Interpretation:</strong> Mean survival time within the observation period"),
                    "</li><li>",
                    .("<strong>Time Horizon (\u03c4):</strong> Maximum follow-up time considered"),
                    "</li><li>",
                    .("<strong>Robust Measure:</strong> Less affected by tail behavior than median survival"),
                    "</li><li>",
                    .("<strong>Comparing groups:</strong> The difference between two groups' RMST is a difference in mean survival time up to the horizon; this table gives each group's value, not a test of the difference"),
                    "</li></ul><p>",
                    .("<em>When to use:</em> Particularly useful when median survival cannot be estimated (too few events) or when comparing survival over a specific time period."),
                    "</p></div>"))
            },

            .populateResidualsExplanation = function() {
                private$.setExplanationContent("residualDiagnosticsExplanation", paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(255, 202, 33, 0.4); border-left: 4px solid #fdcb6e; color: inherit;"><h4>',
                    .("Understanding Cox Model Residual Diagnostics"),
                    "</h4><p>",
                    .("<strong>Model Residuals:</strong> Help assess model fit and identify potential problems."),
                    "</p><ul><li>",
                    .("<strong>Martingale Residuals:</strong> Detect outliers and functional form issues (should scatter around 0)"),
                    "</li><li>",
                    .("<strong>Deviance residuals.</strong> Transformed martingale residuals help identify observations poorly predicted by the model."),
                    "</li><li>",
                    .("<strong>Score Residuals:</strong> Assess influence of observations on regression coefficients"),
                    "</li><li>",
                    .("<strong>Schoenfeld Residuals:</strong> Test proportional hazards assumption (should be independent of time)"),
                    "</li></ul><p>",
                    .("<em>Clinical interpretation:</em> Large residuals may indicate patients with unusual survival patterns or data quality issues."),
                    "</p></div>"))
            },

            .populateSurvivalPlotsExplanation = function() {
                if (private$.isCompetingRisk()) {
                    private$.setExplanationContent("survivalPlotsExplanation", paste0(
                        '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 163, 188, 0.21); border-left: 4px solid #bee5eb; color: inherit;"><h4>',
                        .("Understanding Competing-Risk Plots"),
                        "</h4><p>",
                        .("Kaplan-Meier survival, cumulative-event, cumulative-hazard, and log-log plots are withheld in competing-risks mode because treating competing events as censored overestimates absolute risk. Use the cumulative incidence plot and table instead."),
                        "</p></div>"))
                } else
                private$.setExplanationContent("survivalPlotsExplanation", paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 163, 188, 0.21); border-left: 4px solid #bee5eb; color: inherit;"><h4>',
                    .("Understanding Your Survival Curves and Plots"),
                    "</h4><p>",
                    .("<strong>What are Survival Curves?</strong> These graphs show how the probability of survival changes over time for different groups."),
                    "</p><h5>",
                    .("Types of Plots Available:"),
                    '</h5><table style="width:100%; margin: 10px 0; border-collapse: collapse;"><tr style="background-color: rgba(138, 155, 172, 0.06); color: inherit;"><th style="padding: 8px; text-align: left;">',
                    .("Plot Type"),
                    '</th><th style="padding: 8px; text-align: left;">',
                    .("What It Shows"),
                    '</th><th style="padding: 8px; text-align: left;">',
                    .("When to Use"),
                    '</th></tr><tr><td style="padding: 8px; border-top: 1px solid #dee2e6;"><strong>',
                    .("Survival Curve"),
                    '</strong></td><td style="padding: 8px; border-top: 1px solid #dee2e6;">',
                    .("% surviving over time"),
                    '</td><td style="padding: 8px; border-top: 1px solid #dee2e6;">',
                    .("Standard presentation"),
                    '</td></tr><tr style="background-color: rgba(138, 155, 172, 0.06); color: inherit;"><td style="padding: 8px;"><strong>',
                    .("Cumulative Events"),
                    '</strong></td><td style="padding: 8px;">',
                    .("% experiencing event"),
                    '</td><td style="padding: 8px;">',
                    .("Focus on event occurrence"),
                    '</td></tr><tr><td style="padding: 8px;"><strong>',
                    .("Cumulative Hazard"),
                    '</strong></td><td style="padding: 8px;">',
                    .("Accumulated risk"),
                    '</td><td style="padding: 8px;">',
                    .("Technical assessment"),
                    '</td></tr><tr style="background-color: rgba(138, 155, 172, 0.06); color: inherit;"><td style="padding: 8px;"><strong>',
                    .("Log-Log Plot"),
                    '</strong></td><td style="padding: 8px;">',
                    .("Model assumptions"),
                    '</td><td style="padding: 8px;">',
                    .("Check proportional hazards"),
                    "</td></tr></table><h5>",
                    .("How to Read Survival Curves:"),
                    '</h5><div style="background-color: rgba(255, 202, 33, 0.23); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;"><ul style="margin: 5px 0;"><li>',
                    .("<strong>Y-axis (0-1 or 0-100%):</strong> Probability of survival"),
                    "</li><li>",
                    .("<strong>X-axis:</strong> Time since study start"),
                    "</li><li>",
                    .("<strong>Steps down:</strong> Each step represents an event"),
                    "</li><li>",
                    .("<strong>Tick marks (+):</strong> Censored patients (lost to follow-up)"),
                    "</li><li>",
                    .("<strong>Shaded areas:</strong> 95% confidence intervals"),
                    "</li></ul></div><h5>",
                    .("What to Look For:"),
                    '</h5><table style="width:100%; margin: 10px 0;"><tr><td style="padding: 8px; background-color: rgba(33, 159, 43, 0.1); color: inherit;"><strong>',
                    .("Curves separate early"),
                    '</strong></td><td style="padding: 8px;">',
                    .("Visible separation; check the log-rank test for statistical evidence"),
                    '</td></tr><tr><td style="padding: 8px; background-color: rgba(255, 33, 67, 0.09); color: inherit;"><strong>',
                    .("Curves overlap"),
                    '</strong></td><td style="padding: 8px;">',
                    .("No clear separation by eye; overlap is not evidence of no difference - check the log-rank test, especially with few events"),
                    '</td></tr><tr><td style="padding: 8px; background-color: rgba(33, 152, 239, 0.13); color: inherit;"><strong>',
                    .("Curves cross"),
                    '</strong></td><td style="padding: 8px;">',
                    .("Effect changes over time"),
                    '</td></tr><tr><td style="padding: 8px; background-color: rgba(255, 202, 33, 0.23); color: inherit;"><strong>',
                    .("Steep drop"),
                    '</strong></td><td style="padding: 8px;">',
                    .("High early event rate"),
                    '</td></tr><tr><td style="padding: 8px; background-color: rgba(153, 33, 170, 0.12); color: inherit;"><strong>',
                    .("\u2192 Flat plateau"),
                    '</strong></td><td style="padding: 8px;">',
                    .("Stable period (few events)"),
                    "</td></tr></table><h5>",
                    .("Risk Table (Below Plot):"),
                    "</h5><p>",
                    .("Shows how many patients are still being followed at each time point:"),
                    "</p><ul><li>",
                    .("Helps assess reliability of estimates"),
                    "</li><li>",
                    .("Fewer patients = wider confidence intervals"),
                    "</li><li>",
                    .("Important for interpreting late time points"),
                    "</li></ul><h5>",
                    .("Clinical Interpretation Tips:"),
                    "</h5><ul><li>",
                    .("<strong>Median survival:</strong> Where curve crosses 50% line"),
                    "</li><li>",
                    .("<strong>1-year survival:</strong> Height of curve one year after the start of follow-up (12 months, 52 weeks or 365 days)"),
                    "</li><li>",
                    .("<strong>Statistical significance:</strong> Read it from the log-rank test or the Cox p-value; overlapping confidence bands do not by themselves mean p &gt;= 0.05"),
                    "</li><li>",
                    .("<strong>Clinical significance:</strong> Consider if differences are meaningful for patients"),
                    "</li></ul></div>"))
            },

            .populateParametricExplanation = function() {
                private$.setExplanationContent("parametricModelsExplanation", paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(216, 33, 50, 0.18); border-left: 4px solid #dc3545; color: inherit;"><h4>',
                    .("Understanding Parametric Survival Models"),
                    "</h4><p>",
                    .("<strong>Parametric Models:</strong> Alternative to Cox regression with explicit hazard function shapes."),
                    "</p><ul><li>",
                    .("<strong>Exponential:</strong> Constant hazard rate (memoryless property)"),
                    "</li><li>",
                    .("<strong>Weibull:</strong> Monotonic hazard (increasing, decreasing, or constant)"),
                    "</li><li>",
                    .("<strong>Log-Normal:</strong> Hazard increases then decreases"),
                    "</li><li>",
                    .("<strong>Log-Logistic:</strong> Similar to log-normal but with heavier tails"),
                    "</li><li>",
                    .("<strong>Gamma:</strong> Flexible hazard shape with gamma distribution"),
                    "</li><li>",
                    .("<strong>Splines:</strong> Flexible non-parametric hazard estimation"),
                    "</li></ul><p>",
                    .("<em>Advantages:</em> Provide explicit survival functions and permit direct comparison of distributional assumptions. Extrapolation is not provided by this analysis."),
                    "</p><p>",
                    .("<em>Model Selection:</em> Compare AIC/BIC values - lower is better. Visual fit assessment with Kaplan-Meier overlay."),
                    "</p></div>"))
            }

            # Clinical Interpretation Helper Functions ----
            ,
            .generateClinicalInterpretation = function(results, analysis_type = "overall") {
                if (!self$options$showSummaries) return("")
                
                interpretations <- list()
                
                # Median Survival Clinical Context
                if (!is.null(results$medianData) && nrow(results$medianData) > 0) {
                    for (i in seq_len(nrow(results$medianData))) {
                        # Safe column access with fallbacks
                        group_name <- tryCatch({
                            results$medianData[[i, 1]]
                        }, error = function(e) paste("Group", i))
                        
                        median_val <- tryCatch({
                            col_names <- names(results$medianData)
                            if ("median" %in% col_names) {
                                results$medianData[[i, "median"]]
                            } else if ("time" %in% col_names) {
                                results$medianData[[i, "time"]]
                            } else if (ncol(results$medianData) >= 2) {
                                results$medianData[[i, 2]]  # Second column as fallback
                            } else {
                                NA
                            }
                        }, error = function(e) NA)
                        
                        ci_lower <- tryCatch({
                            col_names <- names(results$medianData)
                            if ("lcl" %in% col_names) {
                                results$medianData[[i, "lcl"]]
                            } else if ("x0_95lcl" %in% col_names) {
                                results$medianData[[i, "x0_95lcl"]]
                            } else if ("x0_95lcl" %in% col_names) {
                                results$medianData[[i, "x0_95lcl"]]
                            } else if ("lower" %in% col_names) {
                                results$medianData[[i, "lower"]]
                            } else if ("conf.low" %in% col_names) {
                                results$medianData[[i, "conf.low"]]
                            } else {
                                NA
                            }
                        }, error = function(e) NA)
                        
                        ci_upper <- tryCatch({
                            col_names <- names(results$medianData)
                            if ("ucl" %in% col_names) {
                                results$medianData[[i, "ucl"]]
                            } else if ("x0_95ucl" %in% col_names) {
                                results$medianData[[i, "x0_95ucl"]]
                            } else if ("x0_95ucl" %in% col_names) {
                                results$medianData[[i, "x0_95ucl"]]
                            } else if ("upper" %in% col_names) {
                                results$medianData[[i, "upper"]]
                            } else if ("conf.high" %in% col_names) {
                                results$medianData[[i, "conf.high"]]
                            } else {
                                NA
                            }
                        }, error = function(e) NA)
                        
                        median_val <- round(suppressWarnings(as.numeric(median_val)), 1)
                        ci_lower <- round(suppressWarnings(as.numeric(ci_lower)), 1)
                        ci_upper <- round(suppressWarnings(as.numeric(ci_upper)), 1)

                        # Report the estimate and its uncertainty; do not grade it.
                        #
                        # "Median not reached" was previously called a favorable
                        # prognostic finding. It is not, on its own: short
                        # follow-up and heavy censoring produce exactly the same
                        # result as genuinely good survival. Likewise, thresholds
                        # at 6 / 12 / 36 / 60 declared "urgent intervention",
                        # "chronic condition" or "excellent long-term prognosis"
                        # without knowing the disease, the endpoint, the treatment
                        # setting -- or even the time unit, since the sentence was
                        # hard-coded to "months" while the unit is user-selectable.
                        time_unit <- .timeUnitWord(self$options$timetypeoutput)

                        if (private$.isCompetingRisk()) {
                            clinical_meaning <- if (i %in% private$.cifTailRows)
                                private$.cifTailSummary(group_name)
                            else if (is.na(median_val)) .fmt(
                                .("In the {group} group the cumulative incidence of the event of interest did not reach 50% during the observed follow-up."),
                                group = group_name)
                            else .fmt(
                                .("In the {group} group the cumulative incidence of the event of interest reached 50% at {median} {unit}."),
                                group = group_name, median = median_val, unit = time_unit)
                        } else if (is.na(median_val) || median_val == "NR") {
                            clinical_meaning <- .fmt(
                                .("In the {group} group the median was not reached: estimated Kaplan-Meier survival probability remained above 50% during the observed follow-up. This may reflect genuinely long survival, but short follow-up or heavy censoring produces the same result, so it should be read together with the number at risk over time."),
                                group = group_name
                            )
                        } else if (is.na(ci_lower) && is.na(ci_upper)) {
                            clinical_meaning <- .fmt(
                                .("In the {group} group, estimated Kaplan-Meier survival probability reached 50% at {median} {unit}."),
                                group = group_name,
                                median = median_val,
                                unit = time_unit
                            )
                        } else {
                            clinical_meaning <- .fmt(
                                .("In the {group} group, estimated Kaplan-Meier survival probability reached 50% at {median} {unit} (95% CI {lower} to {upper})."),
                                group = group_name,
                                median = median_val,
                                unit = time_unit,
                                lower = ifelse(is.na(ci_lower), "NR", ci_lower),
                                upper = ifelse(is.na(ci_upper), "NR", ci_upper)
                            )
                        }
                        
                        interpretations[[paste("median", group_name)]] <- clinical_meaning
                    }
                }
                
                # Cox Regression Clinical Context
                if (!is.null(results$coxData) && nrow(results$coxData) > 0) {
                    for (i in seq_len(nrow(results$coxData))) {
                        # Safer column access with dynamic column detection
                        cox_cols <- names(results$coxData)
                        
                        comparison <- tryCatch({
                            if (any(c("comparison", "term", "group", "variable") %in% cox_cols)) {
                                idx <- which(c("comparison", "term", "group", "variable") %in% cox_cols)[1]
                                col_name <- c("comparison", "term", "group", "variable")[idx]
                                results$coxData[[i, col_name]]
                            } else if (ncol(results$coxData) >= 1) {
                                results$coxData[[i, 1]]  # First column as fallback
                            } else {
                                paste("Group", i)
                            }
                        }, error = function(e) paste("Group", i))
                        
                        hr <- tryCatch({
                            hr_candidates <- c("hr", "hazard.ratio", "exp.coef", "HR", "exp_coef")
                            hr_col <- intersect(hr_candidates, cox_cols)[1]
                            if (!is.na(hr_col)) {
                                as.numeric(results$coxData[[i, hr_col]])
                            } else {
                                NA
                            }
                        }, error = function(e) NA)
                        
                        ci_lower <- tryCatch({
                            lower_candidates <- c("hrLower", "conf.low", "lower", "hr.lower", "ci_lower")
                            lower_col <- intersect(lower_candidates, cox_cols)[1]
                            if (!is.na(lower_col)) {
                                as.numeric(results$coxData[[i, lower_col]])
                            } else {
                                NA
                            }
                        }, error = function(e) NA)
                        
                        ci_upper <- tryCatch({
                            upper_candidates <- c("hrUpper", "conf.high", "upper", "hr.upper", "ci_upper")
                            upper_col <- intersect(upper_candidates, cox_cols)[1]
                            if (!is.na(upper_col)) {
                                as.numeric(results$coxData[[i, upper_col]])
                            } else {
                                NA
                            }
                        }, error = function(e) NA)
                        
                        p_val <- tryCatch({
                            p_candidates <- c("hrp", "p.value", "pvalue", "p", "Pr...z..")
                            p_col <- intersect(p_candidates, cox_cols)[1]
                            if (!is.na(p_col)) {
                                as.numeric(results$coxData[[i, p_col]])
                            } else {
                                NA
                            }
                        }, error = function(e) NA)
                        
                        if (!is.na(hr)) {
                            # Describe the hazard ratio; do not convert it into a
                            # cumulative "% risk reduction" and do not grade its
                            # clinical importance.
                            #
                            # A hazard ratio is a ratio of instantaneous hazards,
                            # averaged over follow-up under proportional hazards.
                            # "HR 0.62 = 38% risk reduction" reads as an absolute
                            # cumulative-risk statement, which it is not: the
                            # absolute benefit depends on the baseline risk, the
                            # endpoint, and the length of follow-up. Nor can a
                            # fixed HR cut-off decide clinical meaningfulness
                            # without knowing any of those. (Hernan, "The Hazards
                            # of Hazard Ratios", Epidemiology 2010.)
                            direction <- if (hr < 1)
                                .("a lower hazard") else if (hr > 1)
                                .("a higher hazard") else .("the same hazard")

                            statistical_context <- if (is.na(p_val)) {
                                .("p-value not available")
                            } else if (p_val < 0.001) {
                                .("p < 0.001")
                            } else {
                                .fmt(.("p = {p}"), p = base::format(round(p_val, 3), nsmall = 3))
                            }

                            crosses_one <- !is.na(ci_lower) && !is.na(ci_upper) &&
                                           ci_lower < 1 && ci_upper > 1

                            clinical_meaning <- paste0(.fmt(
                                .("{comparison}: hazard ratio {hr} (95% CI {lower} to {upper}, {stats}) - {direction} in the compared group relative to the reference. The hazard ratio is a relative rate, not a cumulative risk difference; the absolute benefit or harm depends on the baseline risk, the endpoint and the length of follow-up."),
                                comparison = comparison,
                                hr = round(hr, 2),
                                lower = round(ci_lower, 2),
                                upper = round(ci_upper, 2),
                                stats = statistical_context,
                                direction = direction),
                                if (crosses_one)
                                    paste0(" ", .("The confidence interval includes 1, so the data are compatible with no difference."))
                            )

                            interpretations[[paste("cox", gsub(" ", "_", comparison))]] <- clinical_meaning
                        }
                    }
                }
                
                return(lapply(interpretations, paste0, private$.landmarkSuffix()))
            }
            
            ,
            .generateClinicalGlossary = function() {
                glossary_html <- paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(138, 155, 172, 0.06); border-left: 4px solid #6c757d; color: inherit;"><h4>',
                    .("Clinical Terminology Glossary"),
                    '</h4><div style="display: grid; gap: 10px; margin-top: 15px;"><div style="background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-radius: 5px;">',
                    .("<strong>Event:</strong> The outcome of interest being studied (e.g., death, disease recurrence, treatment failure)"),
                    '</div><div style="background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-radius: 5px;">',
                    .("<strong>Censoring:</strong> When a patient is lost to follow-up or the study ends before the event occurs"),
                    '</div><div style="background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-radius: 5px;">',
                    .("<strong>Median Survival:</strong> Time at which the Kaplan-Meier estimate of event-free probability reaches 50% or lower. If it stays at exactly 50% over an interval, the midpoint is reported."),
                    '</div><div style="background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-radius: 5px;">',
                    .("<strong>Hazard Ratio (HR):</strong> Ratio of instantaneous event rates between two groups (HR=2 means the event rate is twice as high at any given moment). It is a relative rate, not a cumulative risk ratio - the absolute difference depends on baseline risk and follow-up length."),
                    '</div><div style="background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-radius: 5px;">',
                    .("<strong>95% Confidence Interval:</strong> Range of values compatible with the data; over repeated studies, 95% of such intervals contain the true value"),
                    '</div><div style="background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-radius: 5px;">',
                    .("<strong>P-value:</strong> How compatible the data are with no difference - the probability of a result at least this extreme if there were truly no difference. It is not the probability that the finding occurred by chance, nor that the null hypothesis is true."),
                    '</div><div style="background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-radius: 5px;">',
                    .("<strong>Person-Time:</strong> Total follow-up time accounting for varying observation periods"),
                    '</div><div style="background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-radius: 5px;">',
                    .("<strong>Kaplan-Meier:</strong> Non-parametric method to estimate survival probability over time"),
                    '</div><div style="background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-radius: 5px;">',
                    .("<strong>Cox Regression:</strong> Model for how predictors relate to the instantaneous event rate over follow-up. Under proportional hazards, their hazard ratios are constant over time."),
                    '</div><div style="background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-radius: 5px;">',
                    .("<strong>RMST:</strong> Restricted Mean Survival Time - average survival within a specific time window"),
                    "</div></div></div>");
                
                return(glossary_html)
            }
            
            ,
            .generateCopyReadySentences = function(results) {
                if (!self$options$showSummaries) return("")
                
                sentences <- list()
                
                # Generate copy-ready sentences for median survival
                if (!is.null(results$medianData) && nrow(results$medianData) > 0) {
                    median_sentences <- c()
                    
                    for (i in seq_len(nrow(results$medianData))) {
                        # Safe column access for median survival data
                        group_name <- tryCatch({
                            results$medianData[[i, 1]]
                        }, error = function(e) paste("Group", i))
                        
                        median_val <- tryCatch({
                            col_names <- names(results$medianData)
                            if ("median" %in% col_names) {
                                results$medianData[[i, "median"]]
                            } else if ("time" %in% col_names) {
                                results$medianData[[i, "time"]]
                            } else {
                                NA
                            }
                        }, error = function(e) NA)
                        
                        ci_lower <- tryCatch({
                            col_names <- names(results$medianData)
                            if ("x0_95lcl" %in% col_names) {
                                results$medianData[[i, "x0_95lcl"]]
                            } else if ("lcl" %in% col_names) {
                                results$medianData[[i, "lcl"]]
                            } else if ("lower" %in% col_names) {
                                results$medianData[[i, "lower"]]
                            } else {
                                NA
                            }
                        }, error = function(e) NA)
                        
                        ci_upper <- tryCatch({
                            col_names <- names(results$medianData)
                            if ("x0_95ucl" %in% col_names) {
                                results$medianData[[i, "x0_95ucl"]]
                            } else if ("ucl" %in% col_names) {
                                results$medianData[[i, "ucl"]]
                            } else if ("upper" %in% col_names) {
                                results$medianData[[i, "upper"]]
                            } else {
                                NA
                            }
                        }, error = function(e) NA)
                        
                        median_val <- round(suppressWarnings(as.numeric(median_val)), 1)
                        ci_lower <- round(suppressWarnings(as.numeric(ci_lower)), 1)
                        ci_upper <- round(suppressWarnings(as.numeric(ci_upper)), 1)

                        if (private$.isCompetingRisk()) {
                            sentence <- if (i %in% private$.cifTailRows)
                                private$.cifTailSummary(group_name)
                            else if (is.na(median_val)) .fmt(
                                .("For the {group} group the cumulative incidence of the event of interest did not reach 50% during the observed follow-up."),
                                group = group_name)
                            else .fmt(
                                .("For the {group} group the cumulative incidence of the event of interest reached 50% at {median} {unit}."),
                                group = group_name, median = median_val, unit = .timeUnitWord(self$options$timetypeoutput))
                        } else if (is.na(median_val) || median_val == "NR") {
                            # "Not reached" is a statement about the observed
                            # follow-up, not a favourable prognosis -- short
                            # follow-up produces the same result.
                            sentence <- .fmt(
                                .("Median survival was not reached for the {group} group: estimated Kaplan-Meier survival probability remained above 50% during the observed follow-up."),
                                group = group_name
                            )
                        } else if (is.na(ci_lower) && is.na(ci_upper)) {
                            sentence <- .fmt(
                                .("Median survival for the {group} group was {median} {unit}."),
                                group = group_name,
                                median = median_val,
                                unit = .timeUnitWord(self$options$timetypeoutput)
                            )
                        } else {
                            # The unit is user-selectable; this sentence used to
                            # say "months" whatever the user had chosen.
                            sentence <- .fmt(
                                .("Median survival for the {group} group was {median} {unit} (95% CI: {lower} to {upper} {unit})."),
                                group = group_name,
                                median = median_val,
                                unit = .timeUnitWord(self$options$timetypeoutput),
                                lower = ifelse(is.na(ci_lower), "NR", ci_lower),
                                upper = ifelse(is.na(ci_upper), "NR", ci_upper)
                            )
                        }
                        median_sentences <- c(median_sentences, sentence)
                    }
                    
                    sentences[["median_results"]] <- median_sentences
                }
                
                # Generate copy-ready sentences for Cox regression
                if (!is.null(results$coxData) && nrow(results$coxData) > 0) {
                    cox_sentences <- c()
                    
                    for (i in seq_len(nrow(results$coxData))) {
                        # Safe column access for Cox regression data
                        cox_cols <- names(results$coxData)
                        
                        comparison <- tryCatch({
                            if (any(c("comparison", "term", "group", "variable") %in% cox_cols)) {
                                idx <- which(c("comparison", "term", "group", "variable") %in% cox_cols)[1]
                                col_name <- c("comparison", "term", "group", "variable")[idx]
                                results$coxData[[i, col_name]]
                            } else {
                                paste("Group", i)
                            }
                        }, error = function(e) paste("Group", i))
                        
                        hr <- tryCatch({
                            hr_candidates <- c("hr", "hazard.ratio", "exp.coef", "HR")
                            hr_col <- intersect(hr_candidates, cox_cols)[1]
                            if (!is.na(hr_col)) {
                                as.numeric(results$coxData[[i, hr_col]])
                            } else {
                                NA
                            }
                        }, error = function(e) NA)
                        
                        ci_lower <- tryCatch({
                            lower_candidates <- c("hrLower", "conf.low", "lower", "hr.lower")
                            lower_col <- intersect(lower_candidates, cox_cols)[1]
                            if (!is.na(lower_col)) {
                                as.numeric(results$coxData[[i, lower_col]])
                            } else {
                                NA
                            }
                        }, error = function(e) NA)
                        
                        ci_upper <- tryCatch({
                            upper_candidates <- c("hrUpper", "conf.high", "upper", "hr.upper")
                            upper_col <- intersect(upper_candidates, cox_cols)[1]
                            if (!is.na(upper_col)) {
                                as.numeric(results$coxData[[i, upper_col]])
                            } else {
                                NA
                            }
                        }, error = function(e) NA)
                        
                        p_val <- tryCatch({
                            p_candidates <- c("hrp", "p.value", "pvalue", "p", "Pr...z..")
                            p_col <- intersect(p_candidates, cox_cols)[1]
                            if (!is.na(p_col)) {
                                as.numeric(results$coxData[[i, p_col]])
                            } else {
                                NA
                            }
                        }, error = function(e) NA)
                        
                        if (!is.na(hr)) {
                            significance <- ifelse(p_val < 0.05, .("statistically significant"), .("not statistically significant"))
                            p_text <- if (is.na(p_val)) .("p-value not available")
                                else if (p_val < 0.001) "p < 0.001"
                                else sprintf("p = %.3f", p_val)
                            # "reduced/increased risk" reads as a cumulative-risk
                            # claim. A hazard ratio is a relative rate.
                            direction <- ifelse(hr < 1, .("a lower hazard"), .("a higher hazard"))

                            # Do not lead with a direction the interval does not
                            # support: an HR of 0.85 with a CI of 0.60 to 1.20 is
                            # compatible with both a lower and a higher hazard.
                            crosses_one <- !is.na(ci_lower) && !is.na(ci_upper) &&
                                           ci_lower < 1 && ci_upper > 1

                            sentence <- if (crosses_one) {
                                .fmt(
                                    .("Cox regression estimated a hazard ratio of {hr} for {comparison} (95% CI: {lower} to {upper}, {p}); the interval includes 1, so these data are compatible with both a lower and a higher hazard."),
                                    comparison = comparison,
                                    hr = round(hr, 2),
                                    lower = round(ci_lower, 2),
                                    upper = round(ci_upper, 2),
                                    p = p_text
                                )
                            } else {
                                .fmt(
                                    .("Cox regression estimated {direction} for {comparison}, with a hazard ratio of {hr} (95% CI: {lower} to {upper}, {p}), which was {significance}."),
                                    direction = direction,
                                    comparison = comparison,
                                    hr = round(hr, 2),
                                    lower = round(ci_lower, 2),
                                    upper = round(ci_upper, 2),
                                    p = p_text,
                                    significance = significance
                                )
                            }
                            if ("n" %in% cox_cols)
                                sentence <- paste(sentence, .fmt(
                                    .("N = {n} observations."), n = results$coxData$n[i]))
                            cox_sentences <- c(cox_sentences, sentence)
                        }
                    }
                    
                    sentences[["cox_results"]] <- cox_sentences
                }
                
                # Generate copy-ready sentences for survival probabilities
                if (!is.null(results$survTable) && nrow(results$survTable) > 0) {
                    surv_sentences <- c()
                    
                    # Report at the cutpoints the user actually asked for, in the
                    # unit they chose. This used to be hard-coded to 12/36/60 and
                    # then divided by 12 to print "1-year", "3-year", "5-year" --
                    # so a cohort measured in days was reported as 1/3/5 years
                    # when the cutpoints happened to be 12, 36 and 60 days.
                    common_times <- suppressWarnings(as.numeric(trimws(
                        unlist(strsplit(self$options$cutp, ",")))))
                    common_times <- sort(unique(common_times[is.finite(common_times) & common_times >= 0]))
                    if (length(common_times) == 0) common_times <- c(12, 36, 60)
                    time_unit <- .timeUnitWord(self$options$timetypeoutput)

                    for (time_point in common_times) {
                        surv_at_time <- results$survTable[as.numeric(results$survTable$time) == time_point, ]
                        
                        if (nrow(surv_at_time) > 0) {
                            for (j in seq_len(nrow(surv_at_time))) {
                                group <- surv_at_time[[j, 1]]
                                survival <- round(surv_at_time[[j, "surv"]] * 100, 1)
                                ci_lower <- round(suppressWarnings(as.numeric(surv_at_time[[j, "lower"]])) * 100, 1)
                                ci_upper <- round(suppressWarnings(as.numeric(surv_at_time[[j, "upper"]])) * 100, 1)
                                
                                # A curve at 0% has no confidence limits.
                                sentence <- if (!is.finite(ci_lower) || !is.finite(ci_upper)) .fmt(
                                    .("Survival at {time} {unit} for the {group} group was {survival}%."),
                                    time = time_point, unit = time_unit, group = group, survival = survival)
                                else .fmt(
                                    .("Survival at {time} {unit} for the {group} group was {survival}% (95% CI: {lower}% to {upper}%)."),
                                    time = time_point,
                                    unit = time_unit,
                                    group = group,
                                    survival = survival,
                                    lower = ci_lower,
                                    upper = ci_upper
                                )
                                surv_sentences <- c(surv_sentences, sentence)
                            }
                        }
                    }
                    
                    sentences[["survival_probabilities"]] <- surv_sentences
                }
                
                return(lapply(sentences, paste0, private$.landmarkSuffix()))
            }
            
            ,
            .populateEnhancedClinicalContent = function() {
                if (!self$options$showExplanations && !self$options$showSummaries) return()
                
                # Collect all analysis results from result objects with enhanced validation
                results <- list()
                
                # More robust data collection with validation
                tryCatch({
                    if (!is.null(self$results$medianTable) && 
                        self$results$medianTable$rowCount > 0) {
                        df <- self$results$medianTable$asDF
                        df <- df[!is.na(df$records), , drop = FALSE]   # laid-out rows without patients
                        if (nrow(df) > 0 && ncol(df) > 0) {
                            results$medianData <- df
                        }
                    }
                }, error = function(e) {
                    private$.addNotice(
                        "WARNING",
                        NULL,
                        .fmt(
                            .("Median survival data could not be added to the clinical summary: {message}"),
                            message = conditionMessage(e)
                        )
                    )
                })
                
                tryCatch({
                    if (!is.null(private$.coxNarrativeData))
                        results$coxData <- private$.coxNarrativeData
                }, error = function(e) {
                    private$.addNotice(
                        "WARNING",
                        NULL,
                        .fmt(
                            .("Cox regression data could not be added to the clinical summary: {message}"),
                            message = conditionMessage(e)
                        )
                    )
                })
                
                tryCatch({
                    if (!is.null(self$results$survTable) && 
                        self$results$survTable$rowCount > 0) {
                        df <- self$results$survTable$asDF
                        df <- df[!is.na(df$n.risk), , drop = FALSE]   # laid-out rows without an estimate
                        if (nrow(df) > 0 && ncol(df) > 0) {
                            results$survTable <- df
                        }
                    }
                }, error = function(e) {
                    private$.addNotice(
                        "WARNING",
                        NULL,
                        .fmt(
                            .("Survival probability data could not be added to the clinical summary: {message}"),
                            message = conditionMessage(e)
                        )
                    )
                })
                
                # Generate clinical interpretations
                clinical_interpretations <- private$.generateClinicalInterpretation(results)
                
                # Generate copy-ready sentences
                copy_sentences <- private$.generateCopyReadySentences(results)
                
                # Add Clinical Glossary
                if (self$options$showExplanations) {
                    private$.setExplanationContent("clinicalGlossaryExplanation", private$.generateClinicalGlossary())
                }
                
                # Add Enhanced Clinical Interpretation
                if (self$options$showSummaries && length(clinical_interpretations) > 0) {
                    interpretation_html <- paste(
                        '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 149, 236, 0.1); border-left: 4px solid #007bff; color: inherit;">',
                        paste0(
                            "<h4>",
                            .("Clinical Interpretation"),
                            "</h4>"),
                        paste(lapply(clinical_interpretations, function(x) paste('<p>', htmltools::htmlEscape(x), '</p>')), collapse = ""),
                        '</div>'
                    )
                    
                    if (self$options$showSummaries && !is.null(self$results[["clinicalInterpretationExplanation"]])) {
                        self$results$clinicalInterpretationExplanation$setContent(interpretation_html)
                        self$results$clinicalInterpretationExplanation$setVisible(TRUE)
                    }
                }
                
                # Add Copy-Ready Clinical Report Sentences
                if (self$options$showSummaries && length(copy_sentences) > 0) {
                    copy_html <- paste0(
                        '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 149, 236, 0.1); border-left: 4px solid #007bff; color: inherit;"><h4>',
                        .("Copy-Ready Clinical Report Sentences"),
                        "</h4>")
                    
                    for (section_name in names(copy_sentences)) {
                        section_title <- switch(section_name,
                            median_results = .("Median Results"),
                            cox_results = .("Cox Results"),
                            survival_probabilities = .("Survival Probabilities"),
                            tools::toTitleCase(gsub("_", " ", section_name)))
                        copy_html <- paste0(copy_html, '<h5>', section_title, ':</h5><div style="background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 10px; border-radius: 5px; margin: 10px 0;">')
                        
                        for (sentence in copy_sentences[[section_name]]) {
                            copy_html <- paste0(copy_html, '<p style="margin: 5px 0; padding: 5px; background-color: rgba(138, 155, 172, 0.06); border-radius: 3px; color: inherit;">', htmltools::htmlEscape(sentence), '</p>')
                        }
                        
                        copy_html <- paste0(copy_html, '</div>')
                    }
                    
                    copy_html <- paste0(copy_html, '</div>')
                    
                    if (self$options$showSummaries && !is.null(self$results[["copyReadySentencesExplanation"]])) {
                        self$results$copyReadySentencesExplanation$setContent(copy_html)
                        self$results$copyReadySentencesExplanation$setVisible(TRUE)
                    }
                }
            }

            # ================================================================
            # Calibration Curves for Survival Models (Gap 5)
            # ================================================================
            ,
            .calculateCalibration = function(results) {
                tryCatch({
                    # The metric rows are scaffolded in .init(). Blank their values
                    # so an early return or a failed step cannot leave a previous
                    # run's numbers next to this run's note.
                    for (key in names(private$.calibrationMetricLabels()))
                        self$results$calibrationTable$setRow(rowKey = key, values = list(
                            value = "", ci_lower = "", ci_upper = "",
                            ideal = "", interpretation = ""))

                    mytime <- results$name1time
                    myoutcome <- results$name2outcome
                    myfactor <- results$name3explanatory
                    mydata <- results$cleanData

                    # Optionally include RCS variable (when rcs_analysis is active)
                    # or age variable (when age_adjustment is active) for richer calibration.
                    extra_terms <- character(0)
                    spline_label <- NULL
                    if (isTRUE(self$options$rcs_analysis) &&
                        !is.null(self$options$rcs_variable) &&
                        self$options$rcs_variable %in% names(self$data) &&
                        !identical(self$options$rcs_variable, self$options$explanatory)) {
                        spline_label <- self$options$rcs_variable
                        spline <- private$.modelColumn(mydata, spline_label, ".cox_spline", TRUE)
                        mydata <- spline$data
                        extra_terms <- c(extra_terms, spline$key)
                    }
                    if (isTRUE(self$options$age_adjustment) &&
                        !is.null(self$options$age_variable) &&
                        self$options$age_variable %in% names(self$data) &&
                        !identical(self$options$age_variable, self$options$explanatory) &&
                        !identical(self$options$age_variable, spline_label)) {
                        age <- private$.modelColumn(mydata, self$options$age_variable, ".cox_age", TRUE)
                        mydata <- age$data
                        age_var <- age$key
                        if (isTRUE(self$options$age_stratified_cox)) {
                            cp_raw <- unlist(strsplit(self$options$age_group_cutpoints, ","))
                            cp_num <- suppressWarnings(as.numeric(trimws(cp_raw)))
                            cp_num <- sort(unique(cp_num[is.finite(cp_num)]))
                            if (length(cp_num) == 0) cp_num <- c(50, 65, 75)
                            mydata$.age_band <- cut(mydata[[age_var]], breaks = c(-Inf, cp_num, Inf), include.lowest = TRUE)
                        } else {
                            extra_terms <- c(extra_terms, age_var)
                        }
                    }

                    # The calibration must assess the model reported, so it carries
                    # the same strata.
                    strata_term <- character(0)
                    strata_info <- private$.coxStrata(mydata, myfactor, "calibrationTable")
                    if (is.null(strata_info)) return()
                    mydata <- .dropEmptyLevels(strata_info$data, myfactor)$data
                    strata_var <- strata_info$key
                    if (isTRUE(self$options$age_adjustment) &&
                        isTRUE(self$options$age_stratified_cox) &&
                        ".age_band" %in% names(mydata) &&
                        length(unique(mydata$.age_band)) >= 2) {
                        strata_term <- c(strata_term, "strata(.age_band)")
                    }
                    if (!is.null(strata_var))
                        strata_term <- c(strata_term, paste0("strata(", jmvcore::composeTerm(strata_var), ")"))
                    if (length(unique(mydata[[myfactor]])) < 2 && length(extra_terms) == 0) {
                        msg <- .("Calibration requires at least two observed groups or a continuous covariate.")
                        self$results$calibrationTable$setNote("unavailable", msg)
                        return()
                    }

                    # Need Cox model - fit it.
                    #
                    # Escape each term separately and join afterwards. Escaping
                    # the assembled string instead back-quoted the whole thing as
                    # a single name -- `grp + age` -- which is not a column, so
                    # the fit died with "object 'grp + age' not found" whenever a
                    # second covariate was added.
                    rhs_terms <- unique(c(myfactor, extra_terms))
                    esc_rhs <- paste(c(.escapeVariableNames(rhs_terms), strata_term), collapse = " + ")
                    formula <- .asSurvivalFormula(paste(private$.buildSurvFormula(mytime, myoutcome), "~", esc_rhs))
                    # Point the formula at this frame and keep the model frame on
                    # the fit. Without it, survival's methods try to re-evaluate
                    # `data = mydata` in the formula's environment, which does not
                    # hold it -- the whole output failed with
                    # "Calibration error: object 'mydata' not found".
                    environment(formula) <- environment()
                    # This optional refit may use more covariates than the main
                    # Cox model and needs its own check before making predictions.
                    fit_warnings <- character()
                    cox_model <- withCallingHandlers(
                        survival::coxph(formula, data = mydata, x = TRUE, y = TRUE, model = TRUE),
                        warning = function(w) {
                            if (length(.coxConvergenceFailures(conditionMessage(w)))) {
                                fit_warnings <<- c(fit_warnings, conditionMessage(w))
                                invokeRestart("muffleWarning")
                            }
                        }
                    )
                    if (length(fit_warnings) || any(!is.finite(stats::coef(cox_model))) ||
                        any(!is.finite(stats::vcov(cox_model)))) {
                        msg <- .("The Cox model for calibration did not yield stable estimates. Calibration and discrimination are withheld. Check for separation or redundant predictors.")
                        self$results$calibrationTable$setNote("unavailable", msg)
                        private$.addNotice("WARNING", .("Calibration unavailable"), msg)
                        return()
                    }

                    # Determine calibration time point
                    time_col <- mydata[[mytime]]
                    event_col <- mydata[[myoutcome]]
                    cal_time <- self$options$calibration_timepoint
                    if (is.null(cal_time) || cal_time <= 0) {
                        cal_time <- median(time_col, na.rm = TRUE)
                    }

                    n_groups <- self$options$calibration_ngroups

                    # Predicted survival at calibration time point
                    surv_fit <- survival::survfit(cox_model)
                    # Get linear predictor for risk scoring
                    lp <- predict(cox_model, type = "lp")

                    basehaz_df <- survival::basehaz(cox_model, centered = TRUE)
                    if (nrow(basehaz_df) == 0) {
                        msg <- .pasteT(.("Calibration time point ({calTime}) exceeds maximum observed time. Choose a smaller value."), calTime = round(cal_time, 1))
                        self$results$calibrationTable$setNote("unavailable", msg)
                        private$.addNotice("WARNING", .("Calibration unavailable"), msg)
                        return()
                    }
                    max_cal_time <- if ("strata" %in% names(basehaz_df)) {
                        min(tapply(basehaz_df$time, basehaz_df$strata, max, na.rm = TRUE))
                    } else {
                        max(basehaz_df$time, na.rm = TRUE)
                    }
                    if (!is.finite(max_cal_time) || max_cal_time < cal_time) {
                        msg <- if ("strata" %in% names(basehaz_df)) {
                            .fmt(.("Calibration time point ({calTime}) exceeds the maximum follow-up in at least one stratum ({maxTime}). Choose a smaller value to avoid extrapolating beyond observed stratum support."),
                                 calTime = round(cal_time, 1), maxTime = round(max_cal_time, 1))
                        } else {
                            .pasteT(.("Calibration time point ({calTime}) exceeds maximum observed time. Choose a smaller value."), calTime = round(cal_time, 1))
                        }
                        self$results$calibrationTable$setNote("unavailable", msg)
                        private$.addNotice("WARNING", .("Calibration unavailable"), msg)
                        return()
                    }
                    # Each patient's model-predicted survival at the calibration time.
                    # predict() takes the baseline of the patient's own stratum and
                    # the last step at or before cal_time; one pooled H0 would be
                    # wrong for a stratified model.
                    at_cal_time <- mydata
                    at_cal_time[[mytime]] <- cal_time
                    pred_surv <- unname(stats::predict(cox_model, newdata = at_cal_time, type = "survival"))

                    # Create risk groups by quantiles of predicted survival
                    pred_round <- round(pred_surv, 8)
                    unique_preds <- sort(unique(pred_round))
                    n_unique_pred <- length(unique_preds)
                    # Reduce groups if too few unique predicted values
                    effective_groups <- min(n_groups, n_unique_pred)
                    if (effective_groups < 2) {
                        msg <- .("Cannot create risk groups - too little variation in predicted survival. Add continuous covariates for meaningful calibration.")
                        self$results$calibrationTable$setNote("unavailable", msg)
                        private$.addNotice("WARNING", .("Calibration unavailable"), msg)
                        return()
                    }
                    if (n_unique_pred <= n_groups) {
                        risk_group <- factor(
                            match(pred_round, unique_preds),
                            levels = seq_len(n_unique_pred),
                            labels = paste0("Q", seq_len(n_unique_pred))
                        )
                    } else {
                        breaks <- quantile(pred_surv, probs = seq(0, 1, length.out = effective_groups + 1),
                                           na.rm = TRUE)
                        # Handle duplicated breaks
                        breaks <- unique(breaks)
                        if (length(breaks) < 3) {
                            msg <- .("Cannot create risk groups - too little variation in predicted survival. Add continuous covariates for meaningful calibration.")
                            self$results$calibrationTable$setNote("unavailable", msg)
                            private$.addNotice("WARNING", .("Calibration unavailable"), msg)
                            return()
                        }
                        breaks[1] <- breaks[1] - 0.001
                        breaks[length(breaks)] <- breaks[length(breaks)] + 0.001
                        risk_group <- cut(pred_surv, breaks = breaks, include.lowest = TRUE,
                                          labels = paste0("Q", seq_len(length(breaks) - 1)))
                    }

                    # Observed survival per group via KM
                    group_table <- self$results$calibrationGroupTable
                    private$.layoutTable("calibrationGroupTable",
                        stats::setNames(levels(risk_group), levels(risk_group)))
                    # Groups are quantiles of predicted SURVIVAL, so Q1 is the highest-risk
                    # group; Events stops at cal_time, the span the KM column covers.
                    group_table$setNote("groups", .pasteT(
                        .("Risk groups are quantiles of predicted survival at {time} {unit}: Q1 has the lowest predicted survival (highest risk). Events counts the events at or before {time} {unit}, the period the observed Kaplan-Meier estimate covers."),
                        time = round(cal_time, 1), unit = .timeUnitWord(self$options$timetypeoutput)))
                    group_pred <- c()
                    group_obs <- c()

                    surv_obj <- survival::Surv(time_col, event_col)

                    for (g in levels(risk_group)) {
                        idx <- which(risk_group == g)
                        n_g <- length(idx)
                        events_g <- sum(event_col[idx] == 1 & time_col[idx] <= cal_time, na.rm = TRUE)
                        if (n_g < 5) {
                            .blankRow(group_table, g, list(group = g, n = as.integer(n_g), events = as.integer(events_g)),
                                "predicted", .("Fewer than 5 patients fall in this risk group, so it is not assessed."))
                            next
                        }
                        mean_pred <- mean(pred_surv[idx], na.rm = TRUE)

                        # KM estimate at cal_time (log-log CI matching the rest of the analysis)
                        km_g <- survival::survfit(surv_obj[idx] ~ 1, conf.type = "log-log")
                        km_summary <- summary(km_g, times = cal_time, extend = TRUE)

                        # Past the group's last observation only a curve that
                        # reached 0 still has an estimate; censored tails do not.
                        observed <- cal_time <= max(km_g$time) || km_summary$surv == 0
                        obs_surv <- if (observed && is.finite(km_summary$surv)) km_summary$surv else NA_real_
                        obs_lower <- if (observed && is.finite(km_summary$lower) && km_summary$surv > 0 && km_summary$surv < 1) km_summary$lower else NA_real_
                        obs_upper <- if (observed && is.finite(km_summary$upper) && km_summary$surv > 0 && km_summary$surv < 1) km_summary$upper else NA_real_

                        group_table$setRow(rowKey = g, values = list(
                            group = g,
                            n = as.integer(n_g),
                            events = as.integer(events_g),
                            predicted = mean_pred,
                            observed = if (is.na(obs_surv)) "" else obs_surv,
                            observed_lower = if (is.na(obs_lower)) "" else obs_lower,
                            observed_upper = if (is.na(obs_upper)) "" else obs_upper
                        ))

                        if (!is.na(obs_surv)) {
                            group_pred <- c(group_pred, mean_pred)
                            group_obs <- c(group_obs, obs_surv)
                        }
                    }

                    # Calibration metrics.
                    #
                    # These used to be an ordinary least-squares regression of
                    # grouped observed survival on grouped predicted survival,
                    # with its slope labelled "calibration slope" and its
                    # intercept "calibration-in-the-large". Neither is the
                    # survival estimand of that name: the OLS fit ignores
                    # censoring, uses only the handful of group means, and its
                    # intercept is not a measure of mean calibration. R-squared
                    # and mean-absolute-error thresholds were arbitrary on top of
                    # that.
                    #
                    # Replaced with the standard pair:
                    #   * calibration slope  - the coefficient of the model's own
                    #     linear predictor when refitted as the sole covariate
                    #     (Van Houwelingen). 1.0 means the predicted spread of
                    #     risk matches the observed spread; below 1 indicates
                    #     over-fitted, too-extreme predictions.
                    #   * mean calibration   - observed Kaplan-Meier survival at
                    #     the calibration time minus mean predicted survival.
                    #     Kaplan-Meier handles censoring, which the OLS did not.
                    cal_table <- self$results$calibrationTable

                    # --- calibration slope --------------------------------------
                    slope_fit <- tryCatch({
                        slope_data <- mydata
                        slope_data$.cal_lp <- lp
                        slope_rhs <- paste(c(".cal_lp", strata_term), collapse = " + ")
                        slope_form <- .asSurvivalFormula(
                            paste(private$.buildSurvFormula(mytime, myoutcome), "~", slope_rhs),
                            env = environment())
                        survival::coxph(slope_form, data = slope_data)
                    }, error = function(e) NULL)

                    if (!is.null(slope_fit)) {
                        cal_slope <- unname(stats::coef(slope_fit)[1])
                        slope_ci  <- tryCatch(stats::confint(slope_fit),
                                              error = function(e) matrix(NA_real_, 1, 2))
                        cal_table$setRow(rowKey = "slope", values = list(
                            value = if (is.finite(cal_slope)) cal_slope else "",
                            ci_lower = if (is.finite(slope_ci[1, 1])) slope_ci[1, 1] else "",
                            ci_upper = if (is.finite(slope_ci[1, 2])) slope_ci[1, 2] else "",
                            ideal = "1.0",
                            interpretation = if (!is.finite(cal_slope)) .("Not estimable")
                                else .("Apparent slope - 1 by construction on the development data")
                        ))

                        cal_table$setNote("slope_apparent",
                            .("The calibration slope is 1 by construction here, because the model is evaluated on the same data it was fitted to. It becomes informative only on external data or after internal validation (bootstrap or cross-validation). The same optimism affects the other rows in this table."))
                    }

                    # --- mean calibration at the calibration time ----------------
                    km_overall <- tryCatch(
                        summary(survival::survfit(survival::Surv(time_col, event_col) ~ 1, conf.type = "log-log"),
                                times = cal_time, extend = TRUE),
                        error = function(e) NULL)

                    if (!is.null(km_overall) && length(km_overall$surv) == 1) {
                        obs_overall  <- km_overall$surv
                        pred_overall <- mean(pred_surv, na.rm = TRUE)
                        lo_diff <- if (is.finite(km_overall$lower) && obs_overall > 0 && obs_overall < 1) km_overall$lower - pred_overall else ""
                        hi_diff <- if (is.finite(km_overall$upper) && obs_overall > 0 && obs_overall < 1) km_overall$upper - pred_overall else ""
                        cal_table$setRow(rowKey = "meancal", values = list(
                            metric = unname(private$.calibrationMetricLabels(t = round(cal_time, 1))[["meancal"]]),
                            value = obs_overall - pred_overall,
                            ci_lower = lo_diff,
                            ci_upper = hi_diff,
                            ideal = "0.0",
                            interpretation = sprintf(.("Observed %.3f vs predicted %.3f"), obs_overall, pred_overall)
                        ))
                    }

                    # --- group-level agreement, reported without a grade ---------
                    if (length(group_pred) >= 3) {
                        mae <- mean(abs(group_obs - group_pred))
                        cal_table$setRow(rowKey = "mae", values = list(
                            value = mae,
                            ci_lower = "",
                            ci_upper = "",
                            ideal = "0.0",
                            interpretation = sprintf(.("Averaged over %d risk groups; descriptive only"), length(group_pred))
                        ))
                    }

                    if (TRUE) {
                        # C-index (discrimination)
                        c_index <- tryCatch({
                            survival::concordance(cox_model)$concordance
                        }, error = function(e) NA)

                        if (!is.na(c_index)) {
                            c_se <- tryCatch({
                                sqrt(survival::concordance(cox_model)$var)
                            }, error = function(e) NA)

                            cal_table$setRow(rowKey = "cindex", values = list(
                                value = c_index,
                                ci_lower = if (is.finite(c_se)) max(0, c_index - 1.96 * c_se) else "",
                                ci_upper = if (is.finite(c_se)) min(1, c_index + 1.96 * c_se) else "",
                                ideal = "1.0",
                                interpretation = if (c_index >= 0.8) .("Excellent") else if (c_index >= 0.7) .("Good")
                                                 else if (c_index >= 0.6) .("Moderate") else .("Poor")
                            ))
                        }
                    }

                    cal_table$setNote("model", .fmt(
                        .("Model assessed: {terms}. Switching on splines or age adjustment adds that variable to this model."),
                        terms = .rocLabel(paste(unique(c(
                            self$options$explanatory,
                            if (isTRUE(self$options$rcs_analysis)) self$options$rcs_variable,
                            if (isTRUE(self$options$age_adjustment) && !isTRUE(self$options$age_stratified_cox)) self$options$age_variable,
                            if (isTRUE(self$options$age_adjustment) && isTRUE(self$options$age_stratified_cox)) paste0("strata(", self$options$age_variable, " band)"),
                            if (!is.null(strata_var)) paste0("strata(", strata_info$label, ")"))),
                            collapse = " + "), note = TRUE)))
                    cal_table$setNote("time",
                        .fmt(.("Calibration assessed at t = {t}. N = {n} patients in {k} risk groups."), 
                            t = round(cal_time, 1),
                            n = sum(!is.na(pred_surv)),
                            k = length(group_pred)))

                    # Store data for plot
                    self$results$calibrationPlot$setState(list(
                        group_pred = group_pred,
                        group_obs = group_obs,
                        cal_time = cal_time
                    ))

                    # Calibration interpretation
                    if (self$options$showExplanations && length(group_pred) >= 3) {
                        html <- paste0(
                            "<div style='font-family: Arial, sans-serif; max-width: 700px; line-height: 1.5;'><h3>",
                            .("Calibration Assessment"),
                            "</h3><p>",
                            .("Calibration measures how well the model's predicted survival probabilities match observed outcomes. Points near the 45-degree line indicate good calibration."),
                            "</p><ul><li>",
                            .("<strong>Calibration slope</strong>: Values near 1.0 indicate well-calibrated predictions. Slope < 1 suggests overfitting (predictions too extreme); slope > 1 suggests underfitting."),
                            "</li><li>",
                            .("<strong>Mean calibration</strong>: Observed minus predicted survival near 0 means no systematic over- or under-prediction at the chosen time point."),
                            "</li><li>",
                            .("<strong>C-index</strong>: Discrimination ability (0.5 = random, 1.0 = perfect). Note: good discrimination does not guarantee good calibration."),
                            "</li></ul><div style='background-color: rgba(33, 159, 43, 0.1); padding: 12px; border-left: 4px solid #4CAF50; margin-top: 15px; color: inherit;'>",
                            .("<strong>Clinical note:</strong> For survival models used to guide treatment decisions, calibration is as important as discrimination. A well-discriminating model that is poorly calibrated may systematically over- or under-estimate risk, leading to inappropriate treatment allocation."),
                            "</div></div>")
                        self$results$calibrationInterpretation$setContent(html)
                    }

                }, error = function(e) {
                    msg <- .pasteT(.("Calibration error: {message}"), message = conditionMessage(e))
                    self$results$calibrationTable$setNote("unavailable", .rocLabel(msg, note = TRUE))
                    private$.addNotice("WARNING", .("Calibration unavailable"), msg)
                })
            }

            ,
            .plotCalibration = function(image, ggtheme, theme, ...) {
                state <- image$state
                if (is.null(state)) return(FALSE)
                if (length(state$group_pred) < 3) {
                    print(ggplot2::ggplot() + ggplot2::theme_void() +
                        ggplot2::annotate("text", x = 0.5, y = 0.5, size = 4.2, label = paste(strwrap(
                            .("A calibration plot needs at least three risk groups. This model predicts fewer distinct risks (a two-level explanatory variable gives two), so observed and predicted survival are compared in the table only."),
                            60), collapse = "\n")))
                    return(TRUE)
                }

                plot_df <- data.frame(
                    predicted = state$group_pred,
                    observed = state$group_obs
                )

                p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = predicted, y = observed)) +
                    ggplot2::geom_abline(intercept = 0, slope = 1, linetype = "dashed",
                                         color = "gray50", linewidth = 0.8) +
                    ggplot2::geom_point(size = 4, color = "#2196F3") +
                    ggplot2::geom_smooth(method = "lm", se = TRUE, color = "#F44336",
                                         fill = "#FFCDD2", linewidth = 0.8) +
                    ggplot2::labs(
                        title = .pasteT(.("Calibration Plot (t = {time})"), time = round(state$cal_time, 1)),
                        x = .("Predicted Survival Probability"),
                        y = .("Observed Survival Probability (KM)")
                    ) +
                    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
                    ggtheme

                print(p)
                TRUE
            }

            # ================================================================
            # Restricted Cubic Splines - Non-Linearity Assessment (Gap 8)
            # ================================================================
            ,
            .calculateRCS = function(results) {
                tryCatch({
                    mytime <- results$name1time
                    myoutcome <- results$name2outcome
                    myfactor <- results$name3explanatory
                    mydata <- results$cleanData

                    rcs_var <- self$options$rcs_variable
                    n_knots <- self$options$rcs_knots

                    # The rcs_variable is not in cleanData (which only has time/outcome/explanatory)
                    # Pull it from the original data and add it to mydata
                    if (is.null(rcs_var) || !(rcs_var %in% names(self$data))) {
                        msg <- .("Selected variable not found in the data.")
                        self$results$rcsTestTable$setNote("unavailable", msg)
                        private$.addNotice("WARNING", .("RCS analysis unavailable"), msg)
                        return()
                    }

                    spline <- private$.modelColumn(mydata, rcs_var, ".cox_spline", TRUE)
                    mydata <- spline$data

                    # Stratification drops rows with no stratum. That has to happen before the
                    # spline values are read: the curve's knots, range and reference median must
                    # be those of the rows the model is fitted on, or the plotted curve is not
                    # the fitted model.
                    strata_info <- private$.coxStrata(mydata, myfactor, "rcsTestTable")
                    if (is.null(strata_info)) return()
                    mydata <- .dropEmptyLevels(strata_info$data, myfactor)$data
                    strata_suffix <- if (is.null(strata_info$key)) "" else
                        paste0(" + strata(", jmvcore::composeTerm(strata_info$key), ")")

                    rcs_values <- mydata[[spline$key]]
                    if (length(rcs_values) == 0) {
                        msg <- .("No patient has both a value of the spline variable and a stratification value.")
                        self$results$rcsTestTable$setNote("unavailable", msg)
                        private$.addNotice("WARNING", .("RCS analysis unavailable"), msg)
                        return()
                    }
                    if (all(is.na(rcs_values))) {
                        msg <- .("Selected variable contains no numeric values.")
                        self$results$rcsTestTable$setNote("unavailable", msg)
                        private$.addNotice("WARNING", .("RCS analysis unavailable"), msg)
                        return()
                    }

                    n_unique <- length(unique(rcs_values[!is.na(rcs_values)]))
                    if (n_unique < n_knots + 2) {
                        msg <- .pasteT(.("Too few unique values ({nUnique}) for {nKnots} knots. Need at least {v1}."), nUnique = n_unique, nKnots = n_knots, v1 = n_knots + 2)
                        self$results$rcsTestTable$setNote("unavailable", msg)
                        private$.addNotice("WARNING", .("RCS analysis unavailable"), msg)
                        return()
                    }

                    # Build formulas (preserving stratification when stratified_cox is active)
                    surv_part <- private$.buildSurvFormula(mytime, myoutcome)

                    # Linear model
                    rcs_var_safe <- jmvcore::composeTerm(spline$key)
                    include_factor <- !is.null(myfactor) && nchar(myfactor) > 0 &&
                        !identical(rcs_var, self$options$explanatory) &&
                        length(unique(mydata[[myfactor]])) >= 2
                    if (include_factor) {
                        formula_linear <- .asSurvivalFormula(paste0(surv_part, ' ~ ', rcs_var_safe, ' + ', myfactor, strata_suffix))
                        formula_spline <- .asSurvivalFormula(paste0(surv_part, ' ~ splines::ns(', rcs_var_safe,
                                                            ', df = ', n_knots - 1, ') + ', myfactor, strata_suffix))
                    } else {
                        formula_linear <- .asSurvivalFormula(paste0(surv_part, ' ~ ', rcs_var_safe, strata_suffix))
                        formula_spline <- .asSurvivalFormula(paste0(surv_part, ' ~ splines::ns(', rcs_var_safe,
                                                            ', df = ', n_knots - 1, ')', strata_suffix))
                    }

                    # Fit both models
                    cox_linear <- survival::coxph(formula_linear, data = mydata)
                    cox_spline <- survival::coxph(formula_spline, data = mydata)

                    # Extract test results using non-aliased (estimable) df
                    loglik_linear <- cox_linear$loglik[2]
                    loglik_spline <- cox_spline$loglik[2]
                    df_linear <- sum(!is.na(stats::coef(cox_linear)))
                    df_spline <- sum(!is.na(stats::coef(cox_spline)))
                    lr_chisq <- max(0, 2 * (loglik_spline - loglik_linear))
                    lr_df <- df_spline - df_linear
                    lr_p <- if (is.finite(lr_df) && lr_df > 0) {
                        stats::pchisq(lr_chisq, df = lr_df, lower.tail = FALSE)
                    } else {
                        NA_real_
                    }

                    # Populate test table
                    table <- self$results$rcsTestTable

                    table$setRow(rowNo = 1, values = list(
                        model = .pasteT(.("Linear ({variable})"), variable = .rocLabel(rcs_var, note = FALSE)),
                        df = as.integer(df_linear),
                        loglik = loglik_linear,
                        aic = AIC(cox_linear),
                        lr_chisq = "",
                        lr_df = "",
                        p_value = "",
                        conclusion = ""
                    ))

                    conclusion <- if (!is.finite(lr_p)) {
                        .("Likelihood ratio test not estimable (collinear spline basis).")
                    } else if (lr_p < 0.05) {
                        .pasteT(.("Significant non-linearity ({lrP}). Use spline model."), lrP = .pValueText(lr_p))
                    } else {
                        .pasteT(.("No evidence of non-linearity ({lrP}); this does not prove the effect is linear."), lrP = .pValueText(lr_p))
                    }

                    table$setRow(rowNo = 2, values = list(
                        model = .pasteT(.("Spline ({variable}, {knots} knots)"), variable = .rocLabel(rcs_var, note = FALSE), knots = n_knots),
                        df = as.integer(df_spline),
                        loglik = loglik_spline,
                        aic = AIC(cox_spline),
                        lr_chisq = if (is.finite(lr_p)) lr_chisq else "",
                        lr_df = if (is.finite(lr_p)) as.integer(lr_df) else "",
                        p_value = if (is.finite(lr_p)) lr_p else "",
                        conclusion = conclusion
                    ))

                    table$setNote("info",
                        .fmt(.("Null hypothesis: linear effect of {var}. Natural splines with {df} degrees of freedom."), 
                            var = .rocLabel(rcs_var, note = TRUE),
                            df = n_knots - 1))

                    # Prepare HR curve data for plot
                    var_range <- range(rcs_values, na.rm = TRUE)
                    var_seq <- seq(var_range[1], var_range[2], length.out = 100)
                    var_median <- median(rcs_values, na.rm = TRUE)

                    # Build prediction data
                    # For plotting, we need to extract the spline HR relative to median
                    # Knots as the fitted model recorded them (the terms' predvars), so the curve
                    # cannot be drawn on another basis than the coefficients belong to. The
                    # recomputation from the model's rows is the fallback.
                    fitted_ns <- Filter(function(e) is.call(e) && grepl("ns$", deparse(e[[1]])[1]),
                                        as.list(attr(cox_spline$terms, "predvars"))[-1])
                    # makepredictcall() stores the knots in that call as numbers, not as code.
                    spline_knots <- if (length(fitted_ns) == 1 && is.numeric(fitted_ns[[1]]$knots) &&
                        is.numeric(fitted_ns[[1]]$Boundary.knots))
                        list(inner = fitted_ns[[1]]$knots, boundary = fitted_ns[[1]]$Boundary.knots)
                    else {
                        from_data <- splines::ns(rcs_values, df = n_knots - 1)
                        list(inner = attr(from_data, "knots"), boundary = attr(from_data, "Boundary.knots"))
                    }
                    spline_basis <- splines::ns(var_seq, knots = spline_knots$inner,
                                                Boundary.knots = spline_knots$boundary)
                    ref_basis <- splines::ns(var_median, knots = spline_knots$inner,
                                             Boundary.knots = spline_knots$boundary)

                    # Get spline coefficients from Cox model
                    spline_coef_names <- grep("splines::ns", names(coef(cox_spline)), value = TRUE)
                    spline_coefs <- coef(cox_spline)[spline_coef_names]

                    if (length(spline_coefs) > 0 && ncol(spline_basis) == length(spline_coefs) && all(is.finite(spline_coefs))) {
                        lp_curve <- as.numeric(spline_basis %*% spline_coefs)
                        lp_ref <- as.numeric(ref_basis %*% spline_coefs)
                        hr_curve <- exp(lp_curve - lp_ref)

                        # Approximate CIs using variance-covariance matrix
                        vcov_spline <- vcov(cox_spline)
                        spline_vcov <- vcov_spline[spline_coef_names, spline_coef_names]
                        se_curve <- sqrt(rowSums((spline_basis - matrix(ref_basis, nrow = nrow(spline_basis),
                                                                        ncol = ncol(ref_basis), byrow = TRUE)) %*%
                                                  spline_vcov *
                                                  (spline_basis - matrix(ref_basis, nrow = nrow(spline_basis),
                                                                         ncol = ncol(ref_basis), byrow = TRUE))))
                        hr_lower <- exp(lp_curve - lp_ref - 1.96 * se_curve)
                        hr_upper <- exp(lp_curve - lp_ref + 1.96 * se_curve)

                        self$results$rcsPlot$setState(list(
                            var_seq = var_seq,
                            hr_curve = hr_curve,
                            hr_lower = hr_lower,
                            hr_upper = hr_upper,
                            var_name = rcs_var,
                            var_median = var_median,
                            n_knots = n_knots,
                            p_value = lr_p
                        ))
                    }

                    # Interpretation
                    if (self$options$showExplanations) {
                        rcs_var_html <- htmltools::htmlEscape(rcs_var)
                        html <- paste0(
                            "<div style='font-family: Arial, sans-serif; max-width: 700px; line-height: 1.5;'>",
                            paste0(
                                "<h3>",
                                .("Non-Linearity Assessment (Restricted Cubic Splines)"),
                                "</h3>"),
                            "<p>",
                            .pasteT(.("This analysis tests whether the effect of <strong>{rcsVarHtml}</strong> on survival follows a linear pattern or a more complex non-linear curve."), rcsVarHtml = rcs_var_html),
                            "</p>",
                            paste0(
                                "<h4>",
                                .("Likelihood Ratio Test"),
                                "</h4>"),
                            "<p>",
                            .pasteT(.("The LR test compares a Cox model with a linear term for {rcsVarHtml} against a model with natural splines ({nKnots} knots, {v1} df). A significant p-value (< 0.05) indicates non-linearity."), rcsVarHtml = rcs_var_html, nKnots = n_knots, v1 = n_knots - 1),
                            "</p>",
                            paste0(
                                "<h4>",
                                .("HR Curve Plot"),
                                "</h4>"),
                            "<p>",
                            .pasteT(.("The hazard ratio curve shows how the relative risk changes across values of {rcsVarHtml}, with the reference point at the median value ({varMedian}). A flat HR curve indicates no predictor effect. The vertical axis is on a log scale, so a straight line indicates a log-linear effect and curvature indicates a departure from linearity."), rcsVarHtml = rcs_var_html, varMedian = round(var_median, 1)),
                            "</p><div style='background-color: rgba(255, 169, 33, 0.14); padding: 12px; border-left: 4px solid #FF9800; margin-top: 15px; color: inherit;'>",
                            .("<strong>Clinical note:</strong> Non-linear effects are common for continuous variables like age (J-shaped mortality), tumor size (threshold effects), and biomarker levels. If non-linearity is significant, reporting only a single HR per unit increase is misleading. Instead, report the HR curve or use meaningful cut-points."),
                            "</div></div>")
                        self$results$rcsInterpretation$setContent(html)
                    }

                }, error = function(e) {
                    msg <- .pasteT(.("RCS analysis error: {message}"), message = conditionMessage(e))
                    self$results$rcsTestTable$setNote("unavailable", .rocLabel(msg, note = TRUE))
                    private$.addNotice("WARNING", .("RCS analysis unavailable"), msg)
                })
            }

            ,
            .plotRCS = function(image, ggtheme, theme, ...) {
                state <- image$state
                if (is.null(state) || is.null(state$hr_curve)) return(FALSE)

                plot_df <- data.frame(
                    x = state$var_seq,
                    hr = state$hr_curve,
                    lower = state$hr_lower,
                    upper = state$hr_upper
                )

                p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = x, y = hr)) +
                    ggplot2::geom_hline(yintercept = 1, linetype = "dashed",
                                         color = "gray50", linewidth = 0.5) +
                    ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper),
                                         fill = "#BBDEFB", alpha = 0.5) +
                    ggplot2::geom_line(color = "#1565C0", linewidth = 1.2) +
                    ggplot2::geom_vline(xintercept = state$var_median, linetype = "dotted",
                                         color = "#F44336", linewidth = 0.5) +
                    ggplot2::labs(
                        title = .pasteT(.("Hazard Ratio Curve: {varName} ({nKnots} knots)"), varName = state$var_name, nKnots = state$n_knots),
                        subtitle = .pasteT(.("Reference: median = {median} | Non-linearity {p}"),
                                           median = round(state$var_median, 1),
                                           p = .pValueText(state$p_value)),
                        x = state$var_name,
                        y = .("Hazard Ratio")
                    ) +
                    ggplot2::scale_y_continuous(trans = "log2",
                        breaks = c(0.25, 0.5, 1, 2, 4, 8)) +
                    ggtheme

                print(p)
                TRUE
            }

            # ================================================================
            # Parametric Plot Stubs (features disabled for this release)
            # These prevent crashes if use_parametric is accidentally enabled
            # ================================================================
            ,
            # How to read a covariate coefficient, per distribution.
            #
            # This used to state, for every distribution, that coefficients were
            # on the log-time (AFT) scale and that a negative value meant shorter
            # survival. That is wrong for the rate-parameterised families: in
            # flexsurv, exp, gompertz and gamma place covariates on the log-RATE
            # parameter, where the sign is inverted -- a positive coefficient
            # means shorter survival. For exponential and Gompertz that
            # parameterisation is proportional hazards, so exp(coef) is a hazard
            # ratio rather than a time ratio.
            #
            # The scale is read from flexsurv itself rather than hard-coded, so a
            # new distribution added to the option list cannot silently inherit
            # the wrong wording.
            .covariateScaleNote = function(dist) {

                if (identical(dist, "survspline")) {
                    return(switch(self$options$spline_scale,
                        hazard = .("Covariate coefficients are log hazard ratios (proportional hazards); a positive value indicates a higher hazard, i.e. shorter survival."),
                        # All three spline links are increasing in the covariate
                        # effect, and increasing each one lowers S(t). Verified by
                        # inverting the links at S = 0.6: hazard 0.536, odds 0.551,
                        # normal 0.521 -- every one shorter. The odds and normal
                        # cases previously said "longer survival", which is
                        # backwards: for scale="odds" the model is on the log odds
                        # of FAILURE, not of surviving.
                        odds = .("Covariate coefficients are log odds ratios for failure (proportional odds); a <b>positive</b> value indicates higher odds of the event, i.e. shorter survival."),
                        normal = .("Covariate coefficients are on the probit scale, where the link is -qnorm(S(t)); a <b>positive</b> value lowers the survival probability, i.e. shorter survival."),
                        .("The covariate coefficient scale depends on the spline scale selected.")))
                }

                loc <- tryCatch(flexsurv::flexsurv.dists[[dist]]$location,
                                error = function(e) NULL)

                if (identical(loc, "rate")) {
                    ph <- dist %in% c("exp", "gompertz")
                    .pasteT(.("Covariate coefficients are on the log-rate scale; a <b>positive</b> value indicates shorter survival{v1}"), v1 = if (ph) paste0(". ", .("This is a proportional-hazards parameterization, so exp(coefficient) is a hazard ratio.")) else ".")
                } else if (!is.null(loc)) {
                    .("Covariate coefficients are on the log-time (accelerated failure time) scale; a <b>negative</b> value indicates shorter survival, and exp(coefficient) is a time ratio.")
                } else {
                    .("The covariate coefficient scale depends on the selected distribution; see the flexsurv documentation.")
                }
            }
            ,
            .distLabel = function(dist) {
                labs <- c(exp = "Exponential", weibull = "Weibull", lnorm = "Log-Normal",
                          llogis = "Log-Logistic", gamma = "Gamma", gengamma = "Generalized Gamma",
                          gompertz = "Gompertz", survspline = "Royston-Parmar spline")
                if (!is.null(dist) && dist %in% names(labs)) unname(labs[dist]) else dist
            }
            ,
            # Parametric survival models (flexsurv): distribution fit, AIC/BIC
            # comparison, model summary, and a fitted-vs-Kaplan-Meier plot.
            # Same-day deaths are among the worst outcomes in a cohort, so a model
            # that needs positive times must say it left them out.
            .timeZeroNote = function(is_zero, status) {
                if (!any(is_zero)) return(NULL)
                .fmt(.("{n} patients with survival time 0, including {events} with an event, were excluded from this model because it needs positive times."),
                     n = sum(is_zero), events = sum(status[is_zero] == 1, na.rm = TRUE))
            }
            ,
            .parametricSurvival = function(results) {
                if (!isTRUE(self$options$use_parametric)) return()
                if (!requireNamespace("flexsurv", quietly = TRUE)) {
                    self$results$parametricModelSummary$setNote("flexsurv",
                        .("The flexsurv package is required for parametric survival models."))
                    return()
                }
                if (private$.isCompetingRisk()) {
                    self$results$parametricModelSummary$setNote("compete",
                        .("Parametric survival models are shown for standard (single-event) survival and are not available for competing-risks analyses."))
                    return()
                }

                mydata <- results$cleanData
                df <- data.frame(
                    .time   = jmvcore::toNumeric(mydata[[results$name1time]]),
                    .status = jmvcore::toNumeric(mydata[[results$name2outcome]])
                )
                keep <- stats::complete.cases(df) & df$.time > 0
                self$results$parametricModelSummary$setNote("time_zero",
                    private$.timeZeroNote(stats::complete.cases(df) & df$.time <= 0, df$.status))
                df   <- df[keep, , drop = FALSE]
                if (nrow(df) < 5 || sum(df$.status, na.rm = TRUE) < 2) {
                    self$results$parametricModelSummary$setNote("data",
                        .("Not enough events / observations to fit a parametric survival model."))
                    return()
                }

                factorName <- results$name3explanatory
                useCov <- isTRUE(self$options$parametric_covariates) &&
                          !is.null(factorName) && factorName %in% names(mydata)
                if (useCov) {
                    grp_raw <- mydata[[factorName]]
                    grp_sub <- grp_raw[keep]
                    if (is.factor(grp_raw)) {
                        kept_p <- .dropEmptyLevels(data.frame(.grp = grp_sub), ".grp")
                        df$.grp <- kept_p$data$.grp
                        if (length(kept_p$dropped[[".grp"]]) > 0)
                            private$.droppedLevelsNote(kept_p, ".grp", "parametricModelSummary")
                    } else {
                        df$.grp <- factor(grp_sub)
                    }
                    if (nlevels(df$.grp) < 2) useCov <- FALSE
                }
                rhs  <- if (useCov) ".grp" else "1"
                form <- .asSurvivalFormula(paste0("survival::Surv(.time, .status) ~ ", rhs))
                dist <- self$options$parametric_distribution

                fitOne <- function(dd) {
                    if (dd == "survspline") {
                        flexsurv::flexsurvspline(form, data = df,
                            k = as.integer(self$options$spline_knots),
                            scale = self$options$spline_scale)
                    } else {
                        flexsurv::flexsurvreg(form, data = df, dist = dd)
                    }
                }

                fit <- tryCatch(fitOne(dist), error = function(e) e)
                if (inherits(fit, "error")) {
                    self$results$parametricModelSummary$setNote("fit",
                        .rocLabel(.fmt(.("Parametric fit failed: {message}"), message = conditionMessage(fit)), note = TRUE))
                    return()
                }

                # ---- Model summary (parameters + Wald p for covariate terms) ----
                res     <- fit$res
                covrows <- if (useCov) grep("^\\.grp", rownames(res)) else integer(0)
                smy     <- self$results$parametricModelSummary
                grp_levels <- private$.explanatoryLevels() %||% levels(df$.grp)
                smy_rows <- private$.parametricRows(grp_levels)
                private$.layoutTable("parametricModelSummary", smy_rows)
                for (key in setdiff(names(smy_rows), rownames(res)))
                    .blankRow(smy, key, list(parameter = smy_rows[[key]]), "estimate",
                        if (key %in% paste0(".grp", as.character(df$.grp)))
                            .("This level is the reference after exclusions, so it has no estimate of its own.")
                        else .("No patients remain in this group after exclusions."))
                for (i in seq_len(nrow(res))) {
                    est <- res[i, "est"]; se <- res[i, "se"]
                    lo <- res[i, "L95%"]; hi <- res[i, "U95%"]
                    # "" not NA_real_: a numeric NA shows as "NaN" in jamovi.
                    pv  <- if (i %in% covrows && is.finite(se) && se > 0)
                               2 * stats::pnorm(-abs(est / se)) else ""
                    prm <- rownames(res)[i]
                    if (useCov && startsWith(prm, ".grp"))
                        prm <- paste0(self$options$explanatory, ": ", substring(prm, 5))
                    .fillRow(smy, rownames(res)[i], list(
                        parameter = .rocLabel(prm, note = FALSE),
                        estimate = if (is.finite(est)) est else "",
                        se = if (is.finite(se)) se else "",
                        ci_lower = if (is.finite(lo)) lo else "",
                        ci_upper = if (is.finite(hi)) hi else "",
                        pvalue = pv
                    ))
                }
                if (useCov && ".grp" %in% names(df))
                    smy$setNote("reference", .fmt(
                        .("Each level of {variable} is compared with its reference level, {level}."),
                        variable = .rocLabel(self$options$explanatory, note = TRUE),
                        level = .rocLabel(levels(factor(df$.grp))[1], note = TRUE)))
                smy$setNote("pvalue", .("A p-value is given for covariate effects only; testing a distribution parameter (shape, scale, rate) against zero has no clinical meaning."))
                smy$setNote("modelfit", .fmt(.("{dist} model - AIC {aic}, BIC {bic}, log-likelihood {loglik}{cov}"), 
                        dist = private$.distLabel(dist),
                        aic = round(AIC(fit), 1),
                        bic = round(BIC(fit), 1),
                        loglik = round(as.numeric(stats::logLik(fit)), 1),
                        cov = if (useCov) paste0(". ", private$.covariateScaleNote(dist)) else "."))

                # ---- Distribution comparison (AIC / BIC / logLik) ----
                if (isTRUE(self$options$compare_distributions)) {
                    cmp <- self$results$parametricModelComparison
                    for (dd in private$.parametricComparisonDists()) {
                        f <- tryCatch(flexsurv::flexsurvreg(form, data = df, dist = dd),
                                      error = function(e) NULL)
                        # Every row is written, so a fit that fails now cannot keep
                        # the numbers of an earlier run; it stays a blank row.
                        cmp$setRow(rowKey = dd, values = if (is.null(f))
                            list(aic = "", bic = "", loglik = "", df = "")
                        else list(
                            aic = AIC(f), bic = BIC(f),
                            loglik = as.numeric(stats::logLik(f)), df = f$npars
                        ))
                    }
                }

                # ---- Fitted-vs-Kaplan-Meier plot state (serializable coords) ----
                if (isTRUE(self$options$parametric_survival_plots)) {
                    grid <- seq(min(df$.time), max(df$.time), length.out = 100)
                    fitted_df <- tryCatch({
                        ps <- summary(fit, type = "survival", t = grid, tidy = TRUE)
                        names(ps)[names(ps) == "est"] <- "surv"
                        ps$grp <- if (useCov) as.character(ps$.grp) else "Overall"
                        ps[, c("time", "surv", "grp")]
                    }, error = function(e) NULL)
                    km_df <- tryCatch({
                        km  <- survival::survfit(form, data = df)
                        grp <- if (useCov) sub("^\\.grp=", "", rep(names(km$strata), km$strata))
                               else rep("Overall", length(km$time))
                        data.frame(time = km$time, surv = km$surv, grp = grp)
                    }, error = function(e) NULL)
                    self$results$parametricSurvivalPlot$setState(list(
                        fitted = fitted_df, km = km_df,
                        dist = private$.distLabel(dist),
                        timeLabel = private$.timeAxisLabel()
                    ))
                }
            }
            ,
            .plotParametricSurvival = function(image, ggtheme, theme, ...) {
                state <- image$state
                if (is.null(state) || is.null(state$fitted) || nrow(state$fitted) == 0)
                    return(FALSE)
                if (!requireNamespace("ggplot2", quietly = TRUE)) return(FALSE)

                p <- ggplot2::ggplot() +
                    ggplot2::geom_line(
                        data = state$fitted,
                        ggplot2::aes(x = time, y = surv, color = grp),
                        linewidth = 1
                    )
                if (!is.null(state$km) && nrow(state$km) > 0) {
                    p <- p + ggplot2::geom_step(
                        data = state$km,
                        ggplot2::aes(x = time, y = surv, color = grp),
                        linetype = "dashed", alpha = 0.6
                    )
                }
                p <- p +
                    ggplot2::scale_y_continuous(limits = c(0, 1), name = .("Survival probability")) +
                    ggplot2::labs(
                        x = state$timeLabel,
                        title = .pasteT(.("Parametric survival ({dist}) vs Kaplan-Meier"), dist = state$dist),
                        color = "Group",
                        caption = .("Solid = fitted parametric model; dashed = Kaplan-Meier")
                    ) +
                    ggtheme
                print(p)
                TRUE
            }

            # ================================================================
            # Age-Adjusted Cox Regression (Part A)
            # ================================================================
            ,
            .addAgeVariable = function(mydata) {
                # Pull age variable from self$data into cleanData
                # Follows same pattern as RCS variable (line ~4434)
                age_var <- self$options$age_variable
                if (is.null(age_var) || !(age_var %in% names(self$data))) {
                    return(list(mydata = mydata, age_col_name = NULL))
                }
                age <- private$.modelColumn(mydata, age_var, ".cox_age", TRUE)
                mydata <- .dropEmptyLevels(age$data, names(age$data))$data
                list(mydata = mydata, age_col_name = age$key)
            }
            ,
            # State for the two age-based plots.
            #
            # Both renderers used to rebuild their own frame from self$data and
            # self$options -- raw elapsedtime, raw outcome, no landmark shift --
            # which silently disagreed with every other output in the report:
            #   * tint (dates) mode: self$options$elapsedtime is NULL, so the
            #     renderer returned FALSE and drew a BLANK panel with no message.
            #   * multievent: outcomeLevel is unset by design, so the event
            #     indicator fell back to as.numeric(as.character(outcome)) -- all
            #     NA for text levels -- and the panel went blank as well.
            #   * uselandmark: the renderer never applied the landmark shift, so
            #     the curves beside a landmarked median table were the
            #     UN-landmarked ones (medians 28.1/37.6/44.4 next to a table
            #     reporting 26.8/28.1/37.4 on 158 of 200 patients).
            # Feed them the same cleaned frame the rest of the analysis uses.
            .setAgePlotState = function(results) {
                age_var <- self$options$age_variable
                if (is.null(age_var) || !(age_var %in% names(self$data)))
                    return()

                mydata <- results$cleanData
                age_col <- jmvcore::toNumeric(private$.sourceColumn(age_var))[
                    private$.originalRowIndex(mydata)]

                plot_data <- data.frame(
                    time  = jmvcore::toNumeric(mydata[[results$name1time]]),
                    event = mydata[[results$name2outcome]],
                    group = as.factor(mydata[[results$name3explanatory]]),
                    age   = age_col,
                    stringsAsFactors = FALSE
                )
                plot_data <- plot_data[stats::complete.cases(plot_data), , drop = FALSE]

                state <- list(
                    plot_data     = plot_data,
                    group_label   = self$options$explanatory,
                    age_label     = age_var,
                    # Travels with the state for the same reason as in
                    # .cleandata(): .load() can render without calling .run().
                    has_competing = private$.isCompetingRisk()
                )
                self$results$ageStratifiedKMPlot$setState(state)
                if (private$.isCompetingRisk())
                    self$results$adjustedCurvesPlot$setState(list(has_competing = TRUE))
            }
            ,
            .ageAdjustedCox = function(results) {
                # Skip if competing risk analysis
                if (private$.isCompetingRisk()) {
                    return()
                }
                input <- private$.ageCoxInput(results)
                if (is.null(input)) return()

                interpretation_parts <- list()
                tryCatch({
                    fits <- private$.fitAgeCox(input)
                    private$.fillAgeCoxTable(fits, input)
                    interpretation_parts <- private$.ageCoxChangeText(fits, input$group)
                    self$results$ageAdjustedInterpretation$setContent(
                        paste(interpretation_parts, collapse = "\n"))

                    # R1 release repair: derive drawing coordinates from THIS fit,
                    # including baseline/age strata, never a renderer-side refit.
                    private$.setAdjustedCurveState(fits$adjusted$model, fits$data,
                        results$name3explanatory, self$options$age_variable,
                        input$strata$label, self$options$age_stratified_cox)

                }, error = function(e) {
                    msg <- .fmt(
                        .("Age-adjusted Cox regression failed: {message}"),
                        message = conditionMessage(e)
                    )
                    self$results$ageAdjustedCoxTable$setNote("unavailable", .rocLabel(msg, note = TRUE))
                    private$.addNotice("WARNING", .("Age-adjusted analysis unavailable"), msg)
                })

                if (self$options$age_interaction)
                    private$.testAgeInteraction(input, results$name3explanatory, interpretation_parts)
                if (self$options$showExplanations) private$.explainAgeAdjustment()
            }
            ,
            # The rows, names and strata of the age-adjusted models; NULL when they cannot be fitted (the table
            # says why).
            .ageCoxInput = function(results) {
                mytime <- results$name1time
                mytime <- jmvcore::constructFormula(terms = mytime)
                myoutcome <- results$name2outcome
                myoutcome <- jmvcore::constructFormula(terms = myoutcome)
                myfactor <- results$name3explanatory
                myfactor <- jmvcore::constructFormula(terms = myfactor)
                mydata <- results$cleanData
                mydata[[mytime]] <- jmvcore::toNumeric(mydata[[mytime]])

                # Pull age variable into data
                age_result <- private$.addAgeVariable(mydata)
                mydata <- age_result$mydata
                age_col_name <- age_result$age_col_name

                if (is.null(age_col_name)) {
                    msg <- .("Age variable not found in data.")
                    self$results$ageAdjustedCoxTable$setNote("unavailable", msg)
                    private$.addNotice("WARNING", .("Age-adjusted analysis unavailable"), msg)
                    return(NULL)
                }

                if (nrow(mydata) < 10) {
                    msg <- .("Insufficient observations for age-adjusted analysis after removing missing values.")
                    self$results$ageAdjustedCoxTable$setNote("unavailable", msg)
                    private$.addNotice("WARNING", .("Age-adjusted analysis unavailable"), msg)
                    return(NULL)
                }

                strata_info <- private$.coxStrata(mydata, myfactor, "ageAdjustedCoxTable")
                if (is.null(strata_info)) return(NULL)
                mydata <- strata_info$data
                if (length(unique(mydata[[myfactor]])) < 2) {
                    self$results$ageAdjustedCoxTable$setNote(
                        "single_group",
                        .("Age-adjusted Cox regression requires at least two observed groups after exclusions."))
                    return(NULL)
                }
                list(data = mydata, time = mytime, outcome = myoutcome, group = myfactor, age = age_col_name,
                     strata = strata_info)
            }
            ,
            # The model without and with age; age enters as a covariate or as strata of the age bands.
            .fitAgeCox = function(input) {
                mydata <- input$data
                strata_rhs <- if (!is.null(input$strata$key))
                    paste0(" + strata(", jmvcore::composeTerm(input$strata$key), ")")

                if (self$options$age_stratified_cox) {
                    # Create age groups from cutpoints (reject non-numeric / infinite)
                    cutpoints_str <- self$options$age_group_cutpoints
                    cutpoints <- suppressWarnings(as.numeric(trimws(strsplit(cutpoints_str, ",")[[1]])))
                    cutpoints <- cutpoints[is.finite(cutpoints)]
                    if (length(cutpoints) == 0) cutpoints <- c(50, 65, 75)
                    cutpoints <- sort(unique(cutpoints))

                    mydata$.age_band <- cut(mydata[[input$age]],
                        breaks = c(-Inf, cutpoints, Inf),
                        include.lowest = TRUE)

                    if (!is.null(input$strata$key)) {
                        # Warn about cross-stratification
                        n_cross <- length(unique(interaction(mydata$.age_band, mydata[[input$strata$key]])))
                        n_events <- sum(mydata[[input$outcome]] == 1, na.rm = TRUE)
                        if (n_events / n_cross < 5) {
                            self$results$ageAdjustedCoxTable$setNote("sparse",
                                .("Warning: Cross-stratification creates sparse strata (< 5 events per stratum). Consider using fewer age groups or removing one stratification variable."))
                        }
                    }
                    age_term <- "strata(.age_band)"
                    heading_text <- .fmt(.("Age-Stratified Cox Model\nAge groups: {groups}\nN = {n}"),
                            groups = paste(levels(mydata$.age_band), collapse = ", "),
                            n = nrow(mydata))
                } else {
                    age_term <- jmvcore::composeTerm(input$age)
                    heading_text <- .pasteT(.("Age-Adjusted Cox Regression\nAdjusting for: {ageColName}\nN = {nMydata}"), ageColName = self$options$age_variable, nMydata = nrow(mydata))
                }
                self$results$ageAdjustedCoxHeading$setContent(heading_text)

                # The "unadjusted" model carries the same stratified_cox strata as the
                # adjusted one, so the comparison isolates the effect of age.
                if (!is.null(strata_rhs))
                    self$results$ageAdjustedCoxTable$setNote("strata",
                        .fmt(.("Both models are stratified by {var}; the unadjusted column differs from the adjusted one only by age."),
                             var = .rocLabel(input$strata$label, note = TRUE)))

                model <- paste(private$.buildSurvFormula(input$time, input$outcome), "~", input$group)
                list(data = mydata,
                     unadjusted = private$.ageCoxFit(paste0(model, strata_rhs), mydata),
                     adjusted = private$.ageCoxFit(paste0(model, " + ", age_term, strata_rhs), mydata))
            }
            ,
            .ageCoxFit = function(formula_text, mydata) {
                warned <- character(0)
                model <- withCallingHandlers(
                    survival::coxph(.asSurvivalFormula(formula_text), data = mydata, model = TRUE),
                    warning = function(w) {
                        warned <<- c(warned, conditionMessage(w))
                        invokeRestart("muffleWarning")
                    }
                )
                fit <- summary(model)
                list(model = model, ci = fit$conf.int, coef = fit$coefficients,
                     failures = .coxConvergenceFailures(warned))
            }
            ,
            .ageCoxDiverged = function(fit, idx) {
                if (is.na(idx) || idx < 1 || idx > nrow(fit$coef)) return(TRUE)
                cf_i <- fit$coef[idx, 1]
                se_i <- fit$coef[idx, 3]
                !is.finite(cf_i) || abs(cf_i) > 15 || !is.finite(se_i) || se_i > 15 ||
                    !is.finite(fit$ci[idx, 3]) || !is.finite(fit$ci[idx, 4]) ||
                    (length(fit$failures) > 0 && abs(cf_i) > 10)
            }
            ,
            # One estimate as text and as numbers; both are blank when it diverged.
            .ageCoxCells = function(fit, idx, prefix) {
                if (private$.ageCoxDiverged(fit, idx))
                    return(list(text = "", numbers = private$.ratioCells(prefix = prefix), diverged = TRUE))
                ci <- fit$ci[idx, c(1, 3, 4)]
                list(text = sprintf("%.2f (%.2f-%.2f)", ci[1], ci[2], ci[3]),
                     numbers = private$.ratioCells(c(ci, fit$coef[idx, 5]), prefix), diverged = FALSE)
            }
            ,
            .fillAgeCoxTable = function(fits, input) {
                mydata <- fits$data
                myfactor <- input$group
                ageTable <- self$results$ageAdjustedCoxTable
                if (is.factor(mydata[[myfactor]]))
                    ageTable$setNote("reference", .fmt(
                        .("Each level of {variable} is compared with its reference level, {level}."),
                        variable = .rocLabel(self$options$explanatory, note = TRUE),
                        level = .rocLabel(levels(mydata[[myfactor]])[1], note = TRUE)))

                # Find group-related rows in adjusted model
                adj_names <- rownames(fits$adjusted$ci)
                unadj_names <- rownames(fits$unadjusted$ci)
                level_names <- .stripPrefix(unadj_names, myfactor)
                level_counts <- table(mydata[[myfactor]])
                any_age_div <- FALSE

                for (i in seq_along(unadj_names)) {
                    level_name <- level_names[i]
                    unadjusted <- private$.ageCoxCells(fits$unadjusted, i, "uni_")
                    adjusted <- private$.ageCoxCells(fits$adjusted, match(unadj_names[i], adj_names), "multi_")
                    any_age_div <- any_age_div || unadjusted$diverged || adjusted$diverged

                    .fillRow(ageTable, paste0("group:", level_name), c(list(
                        variable = .rocLabel(self$options$explanatory, note = FALSE),
                        levels = .rocLabel(level_name, note = FALSE),
                        n = if (level_name %in% names(level_counts)) as.character(unname(level_counts[[level_name]])) else as.character(nrow(mydata)),
                        hr_unadjusted = unadjusted$text,
                        hr_age_adjusted = adjusted$text
                    ), unadjusted$numbers, adjusted$numbers))
                }
                private$.footnoteUnfilledTerms("ageAdjustedCoxTable",
                    c("age", paste0("group:", level_names)), "uni_hr",
                    levels(mydata[[myfactor]])[1])
                ageTable$setNote(
                    "not_estimable",
                    if (any_age_div) .("One or more hazard ratios were not estimable (zero events, complete separation, or non-convergence) and are left blank; change-in-estimate percentages are withheld for divergent coefficients.")
                )

                # Add age row for covariate model
                if (self$options$age_stratified_cox) return(invisible(NULL))
                age_idx <- match(c(input$age, jmvcore::composeTerm(input$age)), adj_names)
                age_idx <- age_idx[!is.na(age_idx)][1]
                if (is.na(age_idx)) return(invisible(NULL))
                age <- private$.ageCoxCells(fits$adjusted, age_idx, "multi_")
                .fillRow(ageTable, "age", c(list(
                    variable = .rocLabel(self$options$age_variable, note = FALSE),
                    levels = if (age$diverged) .("per unit (not estimable)") else .("per unit"),
                    n = "",
                    hr_unadjusted = "-",
                    hr_age_adjusted = age$text
                ), private$.ratioCells(prefix = "uni_"), age$numbers))
                ageTable$addFootnote(rowKey = "age", col = "uni_hr", note = .("Age is not in the unadjusted model."))
            }
            ,
            # Compares the two hazard ratios of the first contrast, only when it converged in both models.
            .ageCoxChangeText = function(fits, myfactor) {
                interpretation_parts <- list()
                unadjusted <- fits$unadjusted
                adjusted <- fits$adjusted
                if (nrow(unadjusted$ci) > 0 && nrow(adjusted$ci) > 0 &&
                    !private$.ageCoxDiverged(unadjusted, 1L) && !private$.ageCoxDiverged(adjusted, 1L)) {
                    # Change in the hazard ratio itself, as the ratio of the two estimates
                    # (symmetric: 1.25 -> 1.00 and 1.00 -> 1.25 are both 25%). This is the
                    # quantity the 10% change-in-estimate convention is stated for. The
                    # relative change of the COEFFICIENT, used before, divides by a number
                    # near zero when the unadjusted hazard ratio is near 1: 1.03 -> 1.00
                    # read "changed by 100%".
                    log_hr_unadj <- log(unadjusted$ci[1, 1])
                    log_hr_adj <- log(adjusted$ci[1, 1])
                    hr_change <- (exp(abs(log_hr_adj - log_hr_unadj)) - 1) * 100
                    safe_factor_label <- htmltools::htmlEscape(self$options$explanatory %||% myfactor)

                    if (is.finite(hr_change)) {
                        if (hr_change > 10) {
                            interpretation_parts <- c(interpretation_parts,
                                sprintf(.("<p><b>The hazard ratio changed by %.1f%% after age adjustment.</b> A change of this size is the conventional change-in-estimate signal for confounding by age, but it does not establish it: the Cox model is non-collapsible, so adjusted and unadjusted hazard ratios differ in magnitude even when the added covariate is unrelated to the exposure. If age lies on the causal pathway between %s and survival, adjustment removes part of the association rather than removing bias. This comparison covers the first coefficient of the model only.</p>"),
                                    hr_change, safe_factor_label))
                        } else {
                            interpretation_parts <- c(interpretation_parts,
                                sprintf(.("<p><b>The hazard ratio changed by %.1f%% after age adjustment</b>, below the conventional 10%% change-in-estimate threshold. A small change does not rule out confounding by age in the relationship between %s and survival: opposing biases can cancel, the change-in-estimate rule is a heuristic with no inferential guarantee, and this comparison covers the first coefficient of the model only.</p>"),
                                    hr_change, safe_factor_label))
                        }
                    }
                }

                if (self$options$age_stratified_cox) {
                    interpretation_parts <- c(interpretation_parts,
                        sprintf(.("<p>The model stratifies by age groups (%s), allowing different baseline hazards for each age group.</p>"),
                            paste(levels(fits$data$.age_band), collapse = ", ")))
                }
                interpretation_parts
            }
            ,
            # ---- Age Interaction Test ----
            .testAgeInteraction = function(input, source_name, interpretation_parts) {
                mydata <- input$data
                mytime <- input$time
                myoutcome <- input$outcome
                myfactor <- input$group
                age_col_name <- input$age
                existing_strata_var <- input$strata$key
                tryCatch({
                    # Same strata as the adjusted model. The verdict comes from
                    # the joint test: a Wald test per coefficient depends on the
                    # reference level and can contradict it.
                    strata_rhs <- if (!is.null(existing_strata_var))
                        paste0(" + strata(", jmvcore::composeTerm(existing_strata_var), ")") else ""
                    int_lhs <- paste0("survival::Surv(", mytime, ", ", myoutcome, ") ~ ",
                                      myfactor)
                    age_term <- jmvcore::composeTerm(age_col_name)
                    cox_main <- survival::coxph(
                        .asSurvivalFormula(paste0(int_lhs, " + ", age_term, strata_rhs)), data = mydata)
                    cox_interaction <- survival::coxph(
                        .asSurvivalFormula(paste0(int_lhs, " * ", age_term, strata_rhs)), data = mydata)
                    joint_test <- stats::anova(cox_main, cox_interaction)
                    joint_p <- joint_test[2, "Pr(>|Chi|)"]

                    int_summary <- summary(cox_interaction)
                    int_coefs <- int_summary$coefficients
                    int_display <- stats::setNames(
                        c(self$options$explanatory, self$options$age_variable),
                        c(source_name, age_col_name)
                    )
                    int_labels <- .displayTerm(rownames(int_coefs), int_display)

                    intTable <- self$results$ageInteractionTable
                    int_levels <- .stripPrefix(utils::head(names(stats::coef(cox_main)), -1L), myfactor)
                    int_keys <- stats::setNames(private$.interactionKeys(int_levels),
                                                names(stats::coef(cox_interaction)))[rownames(int_coefs)]
                    for (i in seq_len(nrow(int_coefs))) {
                        c_val <- int_coefs[i, 1]
                        se_val <- int_coefs[i, 3]
                        z_val <- int_coefs[i, 4]
                        p_val <- int_coefs[i, 5]
                        .fillRow(intTable, int_keys[[i]], list(
                            term = .rocLabel(int_labels[i], note = FALSE),
                            coef = if (is.finite(c_val)) c_val else "",
                            hr = if (is.finite(c_val)) exp(c_val) else "",
                            se = if (is.finite(se_val)) se_val else "",
                            z = if (is.finite(z_val)) z_val else "",
                            pvalue = if (is.finite(p_val)) p_val else ""
                        ))
                    }

                    private$.footnoteUnfilledTerms("ageInteractionTable", int_keys, "coef",
                                                   levels(mydata[[myfactor]])[1])

                    # Check if any interaction terms are significant
                    int_terms <- grep(":", rownames(int_coefs), value = TRUE)
                    if (length(int_terms) > 0) {
                        intTable$setNote("joint", .fmt(
                            .("Joint likelihood-ratio test of all interaction terms: chi-square = {stat}, df = {df}, {p}."),
                            stat = sprintf("%.2f", joint_test[2, "Chisq"]),
                            df = as.integer(joint_test[2, "Df"]),
                            p = .pValueText(joint_p)))
                        intTable$setNote("age_zero",
                            .("Main-effect rows are hazard ratios at age 0, because age is not centered, and are not meaningful on their own. Read the interaction rows and the joint test."))

                        if (isTRUE(joint_p < 0.05)) {
                            int_msg <- paste0(
                                "<p>",
                                .("<b>Significant age interaction detected.</b> Age enters this model as a continuous variable, so the interaction row in the Age x Group Interaction Test table is the change in the log hazard ratio of the explanatory variable per one-unit increase in age, not a comparison between age bands. It says the estimated effect is not flat across ages in this sample; it does not say at which age the effect becomes important. Reporting the hazard ratio at specific ages, or an age-stratified model, describes such data more fully than one overall adjusted hazard ratio."),
                                "</p>")
                        } else {
                            int_msg <- paste0(
                                "<p>",
                                .("<b>No significant age interaction was detected.</b> This is absence of evidence, not evidence that the effect is the same at every age: interaction tests have low power, so a real difference can go undetected. Age is continuous here, so the interaction row in the Age x Group Interaction Test table is the change in the log hazard ratio per one-unit increase in age; compare its Coefficient with its SE column, because an SE that is large next to the coefficient means effect modification of clinically important size has not been ruled out. The choice between age adjustment and stratification rests on the proportional hazards check and on subject-matter grounds, not on this p-value."),
                                "</p>")
                        }
                        # Append interaction message to existing interpretation
                        # Note: jamovi result objects don't expose a .content property,
                        # so we rebuild from interpretation_parts captured in outer scope.
                        interpretation_parts <- c(interpretation_parts, int_msg)
                        self$results$ageAdjustedInterpretation$setContent(
                            paste(interpretation_parts, collapse = "\n"))
                    }

                }, error = function(e) {
                    msg <- .fmt(
                        .("Age interaction test failed: {message}"),
                        message = conditionMessage(e)
                    )
                    self$results$ageInteractionTable$setNote("unavailable", .rocLabel(msg, note = TRUE))
                    private$.addNotice("WARNING", .("Age interaction test unavailable"), msg)
                })
            }
            ,
            .explainAgeAdjustment = function() {
                explanation <- paste0(
                    "<h4>",
                    .("Age-Adjusted Survival Analysis"),
                    "</h4><p>",
                    .("Age adjustment accounts for differences in age distribution between comparison groups. This is critical because cancer incidence and mortality are strongly age-dependent."),
                    "</p><h5>",
                    .("Methods Available:"),
                    "</h5><ul><li>",
                    .("<b>Age as Covariate:</b> Includes age in the Cox model (Surv ~ group + age). Assumes a log-linear relationship between age and hazard. Reports the HR for the group variable adjusted for age."),
                    "</li><li>",
                    .("<b>Age-Stratified Cox:</b> Creates age groups and allows separate baseline hazards (Surv ~ group + strata(age_group)). No assumption about the age-hazard relationship. Preferred when the proportional hazards assumption for age is violated."),
                    "</li><li>",
                    .("<b>Age Interaction Test:</b> Tests whether the group effect varies by age (Surv ~ group * age). Age stays continuous here, so the interaction coefficient is the change in the log hazard ratio per one-unit increase in age, not a contrast between age bands."),
                    "</li></ul><h5>",
                    .("Interpretation Guide:"),
                    "</h5><p>",
                    .("A change of more than 10% in the hazard ratio (the symmetric percentage change between adjusted and unadjusted HRs, reported above) after age adjustment is the conventional change-in-estimate signal for confounding by age. It does not establish confounding: the Cox model is non-collapsible, so adjusted and unadjusted hazard ratios differ in magnitude even when the added covariate is unrelated to the exposure, and a small change does not rule confounding out either. If the interaction test is significant, age-stratified results may be more informative than a single adjusted HR."),
                    "</p><h5>",
                    .("References:"),
                    "</h5><p>",
                    .("Rothman KJ, Greenland S, Lash TL. Modern Epidemiology. 3rd ed. Lippincott Williams & Wilkins; 2008."),
                    "</p>")
                self$results$ageAdjustedExplanation$setContent(explanation)
            }

            # ================================================================
            # Age as Time Scale Cox Model
            # ================================================================
            # Uses Surv(age_at_entry, age_at_event, event) instead of
            # Surv(followup_time, event).
            # ================================================================
            ,
            .ageTimeScaleCox = function(results) {
                tryCatch({
                    mytime <- results$name1time
                    mytime <- jmvcore::constructFormula(terms = mytime)
                    myoutcome <- results$name2outcome
                    myoutcome <- jmvcore::constructFormula(terms = myoutcome)
                    myfactor <- results$name3explanatory
                    myfactor <- jmvcore::constructFormula(terms = myfactor)
                    mydata <- results$cleanData
                    mydata[[mytime]] <- jmvcore::toNumeric(mydata[[mytime]])

                    # Pull age variable
                    age_result <- private$.addAgeVariable(mydata)
                    mydata <- age_result$mydata
                    age_col_name <- age_result$age_col_name

                    if (is.null(age_col_name)) {
                        msg <- .("Age variable not found in data.")
                        self$results$ageTimeScaleTable$setNote("unavailable", msg)
                        private$.addNotice("WARNING", .("Age-as-time-scale analysis unavailable"), msg)
                        return()
                    }

                    # Calculate age at entry and age at event/censoring
                    # age_at_entry = age (at diagnosis/enrollment, plus landmark offset if landmarked)
                    # age_at_event = age_at_entry + post-entry follow-up time
                    # Both must be in same units (typically years)
                    age_entry <- mydata[[age_col_name]]
                    followup_time <- mydata[[mytime]]

                    # Determine time unit from option
                    time_unit <- self$options$timetypeoutput
                    if (is.null(time_unit)) time_unit <- "months"

                    # Convert follow-up (and any landmark offset) to years for age scale
                    followup_years <- switch(time_unit,
                        "days"   = followup_time / 365.25,
                        "weeks"  = followup_time / 52.18,
                        "months" = followup_time / 12,
                        "years"  = followup_time,
                        followup_time / 12  # default assume months
                    )
                    landmark_offset <- if (isTRUE(self$options$uselandmark) && !is.null(self$options$landmark)) {
                        jmvcore::toNumeric(self$options$landmark)
                    } else 0
                    landmark_years <- switch(time_unit,
                        "days"   = landmark_offset / 365.25,
                        "weeks"  = landmark_offset / 52.18,
                        "months" = landmark_offset / 12,
                        "years"  = landmark_offset,
                        landmark_offset / 12
                    )

                    age_entry <- age_entry + landmark_years
                    age_exit <- age_entry + followup_years

                    self$results$ageTimeScaleTable$setNote("exit_age",
                        if (any(age_exit > 120, na.rm = TRUE)) .fmt(
                            .("Some ages at exit exceed 120 years (maximum {max}). Check that {unit} is the unit of the time variable and that age is in years."),
                            max = round(max(age_exit, na.rm = TRUE)), unit = .timeUnitWord(time_unit)))

                    # Validate
                    valid <- !is.na(age_entry) & !is.na(age_exit) & age_exit > age_entry & age_entry >= 0
                    self$results$ageTimeScaleTable$setNote("time_zero",
                        private$.timeZeroNote(!is.na(age_entry) & !is.na(age_exit) & age_exit <= age_entry,
                                              mydata[[myoutcome]]))
                    if (sum(valid) < 10) {
                        msg <- .("Insufficient valid observations for age-as-time-scale analysis. Check that age and follow-up time are in compatible units.")
                        self$results$ageTimeScaleTable$setNote("unavailable", msg)
                        private$.addNotice("WARNING", .("Age-as-time-scale analysis unavailable"), msg)
                        return()
                    }

                    mydata <- mydata[valid, , drop = FALSE]
                    mydata$.age_entry <- age_entry[valid]
                    mydata$.age_exit <- age_exit[valid]
                    levels_kept <- .dropEmptyLevels(mydata, myfactor)
                    if (length(levels_kept$dropped[[myfactor]]) > 0)
                        private$.droppedLevelsNote(levels_kept, myfactor, "ageTimeScaleTable")
                    strata_info <- private$.coxStrata(levels_kept$data, myfactor, "ageTimeScaleTable")
                    if (is.null(strata_info)) return()
                    mydata <- strata_info$data
                    if (length(unique(mydata[[myfactor]])) < 2) {
                        self$results$ageTimeScaleTable$setNote(
                            "single_group",
                            .("Age-as-time-scale Cox regression requires at least two observed groups after exclusions."))
                        return()
                    }
                    age_entry <- mydata$.age_entry
                    age_exit <- mydata$.age_exit
                    strata_rhs_ats <- ""
                    if (!is.null(strata_info$key)) {
                        strata_rhs_ats <- paste0(" + strata(", jmvcore::composeTerm(strata_info$key), ")")
                        self$results$ageTimeScaleTable$setNote("strata",
                            .pasteT(.("Stratified by {var}."), var = .rocLabel(strata_info$label, note = TRUE)))
                    }
                    formula_str <- paste0(
                        "survival::Surv(.age_entry, .age_exit, ", myoutcome, ") ~ ", myfactor, strata_rhs_ats)
                    cox_age <- survival::coxph(.asSurvivalFormula(formula_str), data = mydata)

                    # Refuse to publish a non-converged fit.
                    #
                    # With few events on the age time scale coxph can diverge and
                    # still return an object. It was written straight to the
                    # table, producing hazard ratios like 1,615,474,749 with a CI
                    # of (0, Inf) and an interpretation panel underneath
                    # narrating it as though it had estimated something. A
                    # coefficient whose |value| is enormous, or whose standard
                    # error is not finite, is a divergence, not a finding.
                    cf <- stats::coef(cox_age)
                    se <- suppressWarnings(sqrt(diag(stats::vcov(cox_age))))
                    diverged <- length(cf) == 0 || any(!is.finite(cf)) ||
                                any(abs(cf) > 20) || any(!is.finite(se)) || any(se > 20)

                    if (isTRUE(diverged)) {
                        self$results$ageTimeScaleTable$setNote("noconverge",
                            .("Age-as-time-scale model did not converge, so no hazard ratio is reported. This normally means one group has no events on the age scale, or the groups are perfectly separated. Use the standard time scale, or combine categories, before interpreting."))
                        return()
                    }

                    cox_summary <- summary(cox_age)
                    coefs <- cox_summary$conf.int

                    # Populate results table
                    ageTable <- self$results$ageTimeScaleTable
                    if (is.factor(mydata[[myfactor]]))
                        ageTable$setNote("reference", .fmt(
                            .("Each level of {variable} is compared with its reference level, {level}."),
                            variable = .rocLabel(self$options$explanatory, note = TRUE),
                            level = .rocLabel(levels(mydata[[myfactor]])[1], note = TRUE)))
                    for (i in seq_len(nrow(coefs))) {
                        term_name <- rownames(coefs)[i]
                        var_name <- self$options$explanatory   # as typed, not the cleaned name
                        level_name <- .stripPrefix(term_name, myfactor)

                        .fillRow(ageTable, paste0("group:", level_name), list(
                            variable = .rocLabel(var_name, note = FALSE),
                            levels = .rocLabel(level_name, note = FALSE),
                            hr = coefs[i, 1],
                            ci_lower = coefs[i, 3],
                            ci_upper = coefs[i, 4],
                            pvalue = cox_summary$coefficients[i, 5]
                        ))
                    }
                    private$.footnoteUnfilledTerms("ageTimeScaleTable",
                        paste0("group:", .stripPrefix(rownames(coefs), myfactor)), "hr",
                        levels(mydata[[myfactor]])[1])

                    # Interpretation
                    interpretation <- paste0(
                        paste0(
                            "<h4>",
                            .("Cox Model with Age as Time Scale"),
                            "</h4>"),
                        "<p>",
                        .("This model uses chronological age as the time axis instead of follow-up time from enrollment. The survival function represents the probability of surviving past a given age, conditional on being alive at age of enrollment."),
                        "</p><p>N = ",
                        nrow(mydata),
                        " | ", .("Age range:"), " ",
                        round(min(age_entry), 1),
                        " - ",
                        round(max(age_exit), 1),
                        " ", .timeUnitWord("years"), "</p><p>",
                        .("<b>When to use:</b> Cohorts followed for disease onset, where age is the main driver of risk and ages at entry differ. For patients timed from diagnosis, time since diagnosis is usually the natural scale and this model is a sensitivity analysis."),
                        paste0(
                            "</p><p>",
                            .("<b>Reference:</b> Thiebaut & Benichou, Stat Med 2004; Korn, Graubard & Midthune, Am J Epidemiol 1997."),
                            "</p>"))
                    self$results$ageTimeScaleInterpretation$setContent(interpretation)

                }, error = function(e) {
                    msg <- .fmt(
                        .("Age-as-time-scale analysis failed: {message}"),
                        message = conditionMessage(e)
                    )
                    self$results$ageTimeScaleTable$setNote("unavailable", msg)
                    private$.addNotice("WARNING", .("Age-as-time-scale analysis unavailable"), msg)
                })
            }

            # ================================================================
            # Age Standardization (SMR / Direct Standardization)
            # ================================================================
            ,
            .ageStandardization = function(results) {
                tryCatch({
                    mytime <- results$name1time
                    mytime <- jmvcore::constructFormula(terms = mytime)
                    myoutcome <- results$name2outcome
                    myoutcome <- jmvcore::constructFormula(terms = myoutcome)
                    myfactor <- results$name3explanatory
                    myfactor <- jmvcore::constructFormula(terms = myfactor)
                    mydata <- results$cleanData
                    mydata[[mytime]] <- jmvcore::toNumeric(mydata[[mytime]])

                    # Pull age variable
                    age_result <- private$.addAgeVariable(mydata)
                    mydata <- age_result$mydata
                    age_col_name <- age_result$age_col_name

                    if (is.null(age_col_name)) {
                        msg <- .("Age variable not found in data.")
                        self$results$ageStandardizationTable$setNote("unavailable", msg)
                        private$.addNotice("WARNING", .("Age standardization unavailable"), msg)
                        return()
                    }

                    # Create age groups (reject non-numeric / infinite tokens)
                    cutpoints_str <- self$options$age_group_cutpoints
                    cutpoints <- suppressWarnings(as.numeric(trimws(strsplit(cutpoints_str, ",")[[1]])))
                    cutpoints <- cutpoints[is.finite(cutpoints)]
                    if (length(cutpoints) == 0) cutpoints <- c(50, 65, 75)
                    cutpoints <- sort(unique(cutpoints))

                    mydata$.age_band <- cut(mydata[[age_col_name]],
                        breaks = c(-Inf, cutpoints, Inf),
                        include.lowest = TRUE)

                    event_col <- mydata[[myoutcome]]
                    group_col <- mydata[[myfactor]]
                    groups <- private$.explanatoryLevels() %||% levels(factor(group_col))

                    smrTable <- self$results$ageStandardizationTable
                    method <- self$options$age_standardization_method
                    time_col_std <- jmvcore::toNumeric(mydata[[mytime]])
                    ref_events <- tapply(event_col == 1, mydata$.age_band, sum, na.rm = TRUE)
                    ref_pt <- tapply(time_col_std, mydata$.age_band, sum, na.rm = TRUE)
                    # An undefined reference rate cannot be treated as zero or
                    # silently removed while its events remain in the numerator.
                    total_pt <- sum(ref_pt, na.rm = TRUE)
                    if (!is.finite(total_pt) || total_pt <= 0 ||
                        any(ref_events > 0 & ref_pt <= 0, na.rm = TRUE)) {
                        msg <- .("Age standardization requires positive person-time overall and in every age band with events. Check the follow-up times and age bands.")
                        smrTable$setNote("support", msg)
                        private$.addNotice("WARNING", .("Age standardization unavailable"), msg)
                        return()
                    }

                    private$.layoutTable("ageStandardizationTable",
                        stats::setNames(.rocLabel(groups, note = FALSE), groups))
                    emptied <- !groups %in% as.character(group_col)
                    for (g in groups[emptied])
                        .blankRow(smrTable, g, list(group = .rocLabel(g, note = FALSE)), "observed",
                            .("No patients remain in this group after exclusions."))
                    groups <- groups[!emptied]

                    if (method == "indirect") {
                        # Indirect standardization: compare each group to overall
                        # Expected deaths = sum(age-specific rate in reference * person-time in study)
                        age_groups <- levels(mydata$.age_band)

                        # Age-specific reference rates on the PERSON-TIME scale.
                        #
                        # These were previously the proportion of each age group
                        # that ever had an event -- tapply(event == 1, ..., mean).
                        # A proportion is not a rate: it rises simply because
                        # follow-up is longer, and it treats a censored patient
                        # the same as one followed to the end. Expected counts
                        # built from it, and the SMR and Poisson interval built
                        # from those, all inherit that dependence on follow-up
                        # while being presented as age-standardized mortality.
                        # events / person-time is the quantity the SMR needs.
                        ref_rates  <- ifelse(!is.na(ref_pt) & ref_pt > 0,
                                             ref_events / ref_pt, NA_real_)

                        for (g_idx in seq_along(groups)) {
                            g <- groups[g_idx]
                            group_mask <- group_col == g
                            group_data <- mydata[group_mask, ]
                            group_time <- time_col_std[group_mask]

                            observed <- sum(group_data[[myoutcome]] == 1, na.rm = TRUE)

                            # Expected: reference rate x this group's person-time
                            # in each age band.
                            expected <- 0
                            for (ag in age_groups) {
                                in_ag <- which(group_data$.age_band == ag)
                                pt_in_ag <- sum(group_time[in_ag], na.rm = TRUE)
                                rate <- ref_rates[ag]
                                if (!is.na(rate) && pt_in_ag > 0) {
                                    expected <- expected + pt_in_ag * rate
                                }
                            }

                            if (expected > 0) {
                                smr <- observed / expected

                                # CI using exact Poisson method
                                ci <- stats::poisson.test(observed, expected)
                                smr_lower <- ci$conf.int[1]
                                smr_upper <- ci$conf.int[2]
                                p_val <- ci$p.value
                            } else {
                                smr <- NA_real_
                                smr_lower <- NA_real_
                                smr_upper <- NA_real_
                                p_val <- NA_real_
                            }

                            smrTable$setRow(rowKey = g, values = list(
                                group = .rocLabel(g, note = FALSE),
                                observed = as.integer(observed),
                                expected = round(expected, 2),
                                smr = if (is.finite(smr)) round(smr, 3) else "",
                                smr_ci_lower = if (is.finite(smr_lower)) round(smr_lower, 3) else "",
                                smr_ci_upper = if (is.finite(smr_upper)) round(smr_upper, 3) else "",
                                pvalue = if (is.finite(p_val)) p_val else ""
                            ))
                        }

                        smrTable$setNote("internal_ref",
                            .("Expected deaths derived from the overall study cohort (internal reference). CIs assume fixed external reference rates and may be anti-conservative for internal comparisons."))

                        # Interpretation
                        interpretation <- paste0(
                            paste0(
                                "<h4>",
                                .("Indirect Age Standardization (SMR)"),
                                "</h4>"),
                            "<p>",
                            .("The Standardized Mortality Ratio (SMR) compares observed deaths in each group to the number expected based on age-specific rates from the overall study population."),
                            "</p><ul>",
                            paste0(
                                "<li>",
                                .("<b>SMR = 1.0:</b> Mortality is as expected for the age distribution"),
                                "</li>"),
                            paste0(
                                "<li>",
                                .("<b>SMR > 1.0:</b> More deaths than expected (excess mortality)"),
                                "</li>"),
                            paste0(
                                "<li>",
                                .("<b>SMR < 1.0:</b> Fewer deaths than expected"),
                                "</li>"),
                            "</ul><p>",
                            .pasteT(.("95% CI based on exact Poisson method. Age groups used: {ageGroups}"), ageGroups = paste(age_groups, collapse = ", ")),
                            "</p>")

                    } else {
                        # Direct standardization: apply group-specific rates to a standard population
                        age_groups <- levels(mydata$.age_band)
                        total_n <- nrow(mydata)

                        # Standard weights: the cohort's age distribution of
                        # PERSON-TIME, and group rates on the same scale. As with
                        # the indirect method above, the age-specific quantity was
                        # the proportion ever having an event, which is not a rate
                        # and depends on how long each group happened to be
                        # followed.
                        std_pt <- ref_pt
                        std_pt[is.na(std_pt)] <- 0
                        std_weights <- std_pt / total_pt

                        for (g_idx in seq_along(groups)) {
                            g <- groups[g_idx]
                            group_mask <- group_col == g
                            group_data <- mydata[group_mask, ]
                            group_time <- time_col_std[group_mask]

                            observed <- sum(group_data[[myoutcome]] == 1, na.rm = TRUE)

                            # Age-specific event RATES in this group (events per
                            # unit person-time), not proportions.
                            g_events <- tapply(group_data[[myoutcome]] == 1,
                                               group_data$.age_band, sum, na.rm = TRUE)
                            g_pt     <- tapply(group_time, group_data$.age_band,
                                               sum, na.rm = TRUE)
                            required_bands <- names(std_weights)[std_weights > 0]
                            unsupported <- required_bands[
                                is.na(g_pt[required_bands]) | g_pt[required_bands] <= 0]
                            smrTable$setNote(paste0("support_", g_idx), NULL)
                            if (length(unsupported) > 0) {
                                smrTable$setRow(rowKey = g, values = list(
                                    group = .rocLabel(g, note = FALSE),
                                    observed = as.integer(observed),
                                    expected = "",
                                    smr = "",
                                    smr_ci_lower = "",
                                    smr_ci_upper = "",
                                    pvalue = ""
                                ))
                                smrTable$setNote(paste0("support_", g_idx), .fmt(
                                    .("Direct standardization is not estimable for {group}: no person-time in required age band(s) {bands}. Use groups with overlapping age support or combine age bands before comparing standardized rates."),
                                    group = .rocLabel(g, note = TRUE),
                                    bands = .rocLabel(paste(unsupported, collapse = ", "), note = TRUE)))
                                next
                            }
                            group_rates <- ifelse(!is.na(g_pt) & g_pt > 0,
                                                  g_events / g_pt, NA_real_)

                            # Directly standardized rate: group rates weighted by
                            # the standard person-time distribution.
                            std_rate <- 0
                            for (ag in names(std_weights)) {
                                rate <- group_rates[ag]
                                if (!is.na(rate)) {
                                    std_rate <- std_rate + rate * std_weights[ag]
                                }
                            }

                            # Report the DIRECTLY STANDARDIZED RATE, not an O/E ratio.
                            #
                            # O/E is the INDIRECT estimand. Computing it here as
                            # observed / (std_rate * total_pt) divided every group by
                            # the same whole-cohort person-time, so the ratio collapsed:
                            # on data where group B's age-specific mortality was exactly
                            # DOUBLE group A's in every band, both groups printed
                            # SMR = 0.5 and the real two-fold difference vanished. The
                            # standardized rates themselves (the quantity direct
                            # standardization exists to produce) were never shown.
                            #
                            # A directly standardized rate is a weighted sum of
                            # independent Poisson rates, so its variance is
                            # sum(w_i^2 * d_i / pt_i^2); the CI is taken on the log
                            # scale to keep it positive.
                            var_std <- 0
                            for (ag in names(std_weights)) {
                                d_ag  <- g_events[ag]; pt_ag <- g_pt[ag]
                                if (!is.na(d_ag) && !is.na(pt_ag) && pt_ag > 0)
                                    var_std <- var_std +
                                        (as.numeric(std_weights[ag])^2) * d_ag / (pt_ag^2)
                            }
                            se_log <- if (std_rate > 0 && var_std > 0)
                                sqrt(var_std) / std_rate else NA_real_
                            rate_lo <- if (is.na(se_log)) NA_real_ else std_rate * exp(-1.96 * se_log)
                            rate_hi <- if (is.na(se_log)) NA_real_ else std_rate * exp( 1.96 * se_log)

                            rate_mult <- suppressWarnings(as.numeric(self$options$rate_multiplier))
                            if (length(rate_mult) != 1L || !is.finite(rate_mult) || rate_mult <= 0) rate_mult <- 100
                            std_rate_scaled <- std_rate * rate_mult
                            rate_lo_scaled <- if (is.na(se_log)) NA_real_ else std_rate_scaled * exp(-1.96 * se_log)
                            rate_hi_scaled <- if (is.na(se_log)) NA_real_ else std_rate_scaled * exp( 1.96 * se_log)

                            smrTable$setRow(rowKey = g, values = list(
                                group = .rocLabel(g, note = FALSE),
                                observed = as.integer(observed),
                                expected = round(as.numeric(std_rate * sum(g_pt, na.rm = TRUE)), 2),
                                smr = as.numeric(std_rate_scaled),
                                smr_ci_lower = if (is.finite(rate_lo_scaled)) as.numeric(rate_lo_scaled) else "",
                                smr_ci_upper = if (is.finite(rate_hi_scaled)) as.numeric(rate_hi_scaled) else "",
                                pvalue = ""
                            ))
                        }

                        rate_mult_note <- suppressWarnings(as.numeric(self$options$rate_multiplier))
                        if (length(rate_mult_note) != 1L || !is.finite(rate_mult_note) || rate_mult_note <= 0) rate_mult_note <- 100
                        smrTable$setNote("directrate",
                            .fmt(.("Direct method: the 'SMR / Standardized Rate' column holds the directly standardized rate per {m} person-{unit} (using the cohort's person-time age distribution as the standard), with a log-scale 95% confidence interval. Compare groups by the ratio of these rates. 'Expected Events' is the events this group's standardized rate implies over its own person-time. Switch to the indirect method for an observed/expected SMR."),
                                 m = rate_mult_note, unit = .timeUnitWord(self$options$timetypeoutput)))

                        interpretation <- paste0(
                            paste0(
                                "<h4>",
                                .("Direct Age Standardization"),
                                "</h4>"),
                            "<p>",
                            .("Age-specific rates from each group are applied to the overall study population age distribution (as the standard). This produces standardized rates that are comparable across groups regardless of their age composition."),
                            "</p><p>",
                            .pasteT(.("Standard population: overall study cohort. Age groups: {ageGroups}"), ageGroups = paste(age_groups, collapse = ", ")),
                            "</p>")
                    }

                    self$results$ageStandardizationInterpretation$setContent(interpretation)

                }, error = function(e) {
                    msg <- .fmt(
                        .("Age standardization failed: {message}"),
                        message = conditionMessage(e)
                    )
                    self$results$ageStandardizationTable$setNote("unavailable", .rocLabel(msg, note = TRUE))
                    private$.addNotice("WARNING", .("Age standardization unavailable"), msg)
                })
            }

            # ================================================================
            # Age-Stratified KM Plot
            # ================================================================
            ,
            .plotAgeStratifiedKM = function(image, ggtheme, theme, ...) {
                if (!self$options$age_adjustment || !self$options$age_stratified_km) {
                    return(FALSE)
                }
                # The age-adjusted TABLES this curve belongs with are refused
                # under competing risks, and a lone surviving curve there reads
                # as a result the analysis is standing behind.
                if (private$.isCompetingRisk(image$state))
                    return(private$.competingRiskPlotRefusal(
                        .("Age-stratified Kaplan-Meier curves"), ggtheme))

                state <- image$state
                if (is.null(state) || is.null(state$plot_data)) {
                    return(FALSE)
                }

                tryCatch({
                    # The cleaned frame from .setAgePlotState(): same time scale,
                    # same event coding and same landmark shift as every other
                    # output in the report.
                    plot_data <- state$plot_data

                    if (nrow(plot_data) < 10) return(FALSE)

                    # Create age groups (reject non-numeric / infinite tokens)
                    cutpoints_str <- self$options$age_group_cutpoints
                    cutpoints <- suppressWarnings(as.numeric(trimws(strsplit(cutpoints_str, ",")[[1]])))
                    cutpoints <- cutpoints[is.finite(cutpoints)]
                    if (length(cutpoints) == 0) cutpoints <- c(50, 65, 75)
                    cutpoints <- sort(unique(cutpoints))

                    plot_data$age_group <- cut(plot_data$age,
                        breaks = c(-Inf, cutpoints, Inf),
                        include.lowest = TRUE)

                    fit <- survival::survfit(
                        survival::Surv(time, event) ~ age_group + group,
                        data = plot_data,
                        conf.type = "log-log")

                    # Draw the facets directly rather than through
                    # survminer::ggsurvplot(facet.by = ). With the installed
                    # survminer/ggplot2 pair, surv_summary() returns only a
                    # combined `strata` column -- no `age_group` -- so the facet
                    # spec died in ggplot2's combine_vars() with "At least one
                    # layer must contain all faceting variables". The error
                    # surfaced at PRINT time, inside the plot device, so this
                    # renderer returned TRUE and jamovi drew a blank white panel:
                    # the option produced an empty result area in every
                    # configuration, and had never produced a curve.
                    #
                    # survfit() pads multi-term strata labels to equal width
                    # ("group=Control    "), hence the trimws(); and an age band
                    # from cut() legitimately contains a comma ("(75, Inf]"),
                    # so the split is on the literal ", group=" separator, never
                    # on ", ".
                    sep <- ", group="
                    lbl <- names(fit$strata)
                    at <- regexpr(sep, lbl, fixed = TRUE)
                    if (any(at < 0)) return(FALSE)
                    age_lab <- trimws(substring(lbl, nchar("age_group=") + 1L, at - 1L))
                    grp_lab <- trimws(substring(lbl, at + nchar(sep)))
                    idx <- rep(seq_along(fit$strata), fit$strata)

                    km <- data.frame(
                        time = fit$time, surv = fit$surv,
                        lower = fit$lower, upper = fit$upper,
                        age_group = age_lab[idx], group = grp_lab[idx],
                        stringsAsFactors = FALSE)
                    # Anchor every curve at (t = 0, S = 1) BEFORE any event at t = 0
                    # so time-zero events step down from 1.0 instead of up to 1.0.
                    origin <- data.frame(
                        time = 0, surv = 1, lower = 1, upper = 1,
                        age_group = age_lab, group = grp_lab,
                        stringsAsFactors = FALSE)
                    km <- rbind(origin, km)
                    km$age_group <- factor(km$age_group,
                                           levels = levels(plot_data$age_group))
                    km$group <- factor(km$group, levels = levels(plot_data$group))
                    km <- km[order(km$age_group, km$group, km$time, -km$surv), , drop = FALSE]

                    # Build step-edged ribbon coordinates so the 95% CI ribbon is
                    # piecewise-constant and matches geom_step().
                    step_ribbon <- do.call(rbind, lapply(
                        split(km, list(km$age_group, km$group), drop = TRUE),
                        function(d) {
                            n_d <- nrow(d)
                            if (n_d < 2L) return(d)
                            idx_rep <- rep(seq_len(n_d), each = 2L)
                            out <- d[idx_rep[-length(idx_rep)], , drop = FALSE]
                            out$time <- d$time[idx_rep[-1L]]
                            out
                        }
                    ))

                    p <- ggplot2::ggplot(
                            km, ggplot2::aes(x = time, y = surv, colour = group))
                    if (isTRUE(self$options$ci95) && !is.null(step_ribbon) && nrow(step_ribbon) > 0)
                        p <- p + ggplot2::geom_ribbon(
                            data = step_ribbon,
                            ggplot2::aes(x = time, ymin = lower, ymax = upper, fill = group),
                            alpha = 0.12, colour = NA, inherit.aes = FALSE)
                    p <- p +
                        ggplot2::geom_step(linewidth = 0.7) +
                        ggplot2::facet_wrap(~ age_group) +
                        ggplot2::coord_cartesian(ylim = c(0, 1)) +
                        ggplot2::labs(
                            x = private$.timeAxisLabel(),
                            y = .("Survival probability"),
                            colour = state$group_label, fill = state$group_label,
                            title = .("Age-Stratified Kaplan-Meier Curves"),
                            subtitle = .pasteT(.("Age bands from {ageLabel}; N = {nPlotData}"), ageLabel = state$age_label, nPlotData = nrow(plot_data))) +
                        ggtheme

                    print(p)
                    return(TRUE)

                }, error = function(e) {
                    return(FALSE)
                })
            }

            # ================================================================
            # Adjusted Survival Curves (Phase 1A)
            # ================================================================
            # Coordinates come from the exact model used by the age-adjusted table.
            # Each patient's baseline stratum is retained under every group assignment.
            # ================================================================
            ,
            .setAdjustedCurveState = function(fit, data, group_var, age_var,
                                               strata_var, age_strata) {
                if (!self$options$adjusted_curves) return(invisible(NULL))
                tryCatch({
                    if (any(!is.finite(stats::coef(fit))))
                        stop(.('The model could not be evaluated under this adjustment method.'))
                    groups <- levels(droplevels(as.factor(data[[group_var]])))
                    curves <- lapply(groups, function(g) {
                        nd <- data
                        nd[[group_var]] <- factor(g, levels = groups)
                        sf <- survival::survfit(fit, newdata = nd, se.fit = FALSE)
                        grid <- sort(unique(c(0, sf$time)))
                        if (!is.null(sf$strata)) {
                            # Subject curves have different stratum-specific grids.
                            # Align them before averaging; do not extrapolate a
                            # stratum's terminal plateau past its observed follow-up.
                            ends <- tapply(sf$time,
                                rep(seq_along(sf$strata), sf$strata), max)
                            grid <- grid[grid <= min(ends)]
                        }
                        sm <- summary(sf, times = grid, extend = TRUE)
                        if (length(sm$surv) != length(grid) * nrow(nd))
                            stop(.('The model could not be evaluated under this adjustment method.'))
                        data.frame(time = grid, surv = rowMeans(matrix(sm$surv,
                            nrow = length(grid))), group = g, stringsAsFactors = FALSE)
                    })
                    curves <- do.call(rbind, curves)
                    age_label <- if (isTRUE(age_strata)) paste0("strata(", age_var,
                        ": ", paste(levels(data$.age_band), collapse = ", "), ")") else age_var
                    if (!is.null(strata_var))
                        age_label <- paste0(age_label, " + strata(", strata_var, ")")
                    caption <- .("Confidence intervals for standardized curves are not implemented here and are left blank. Appropriate uncertainty estimation, such as patient-level bootstrapping, is required.")
                    if (isTRUE(age_strata) || !is.null(strata_var)) {
                        caption <- paste(.fmt(
                            .("Standardized curves end at {end} {unit}, the shortest follow-up among the strata they average over; a stratum has no estimate after its own follow-up ends."),
                            end = round(max(curves$time), 2), unit = .timeUnitWord(self$options$timetypeoutput)),
                            caption)
                    }
                    self$results$adjustedCurvesPlot$setState(list(
                        curves = curves, group_label = self$options$explanatory,
                        age_label = self$options$age_variable, has_competing = FALSE,
                        subtitle = .fmt(
                            .("Direct standardization: all {n} patients assigned to each group; Cox model {group} + {age}"),
                            n = nrow(data), group = self$options$explanatory, age = age_label),
                        caption = caption, time_label = private$.timeAxisLabel()))
                }, error = function(e) {
                    msg <- conditionMessage(e)
                    self$results$adjustedCurvesPlot$setState(list(error = msg))
                    private$.addNotice("WARNING", .("Adjusted curves unavailable"), msg)
                })
                invisible(NULL)
            }
            ,
            .plotAdjustedCurves = function(image, ggtheme, theme, ...) {
                if (!self$options$age_adjustment || !self$options$adjusted_curves)
                    return(FALSE)
                state <- image$state
                if (private$.isCompetingRisk(state))
                    return(private$.competingRiskPlotRefusal(
                        .("Age-adjusted survival curves"), ggtheme))
                if (is.null(state)) return(FALSE)
                # Older saved states have patient rows but no baseline stratum.
                # They cannot reconstruct a stratified model faithfully on redraw.
                if (!is.null(state$plot_data)) {
                    state <- list(error = .("Saved adjusted curves need recalculation. Re-run the analysis to use the current model."))
                    image$setState(state)
                }
                if (!is.null(state$error)) {
                    grid::grid.newpage()
                    grid::grid.text(paste(strwrap(paste(
                        .("Adjusted curves unavailable"), state$error), width = 85),
                        collapse = "\n"), gp = grid::gpar(fontsize = 11))
                    return(TRUE)
                }
                if (is.null(state$curves) || !nrow(state$curves)) return(FALSE)
                p <- ggplot2::ggplot(state$curves,
                    ggplot2::aes(x = time, y = surv, colour = group)) +
                    ggplot2::geom_step() + ggtheme +
                    ggplot2::scale_y_continuous(limits = c(0, 1)) +
                    ggplot2::labs(x = state$time_label, y = .("Survival Probability"),
                        colour = state$group_label,
                        title = .fmt(.("Survival Curves Standardized for {age}"),
                            age = state$age_label),
                        subtitle = paste(strwrap(state$subtitle, width = 95), collapse = "\n"),
                        caption = paste(strwrap(state$caption, width = 95), collapse = "\n"))
                .quietly(print(p))
                TRUE
            }

            # ================================================================
            # REMARK Reporting Checklist
            # ================================================================
            # The 20 items of Altman et al. 2012, Table 1, with their numbers and
            # wording. An item is marked as reported only when this run's output
            # holds what the item asks for; everything else is for the manuscript.
            # ================================================================
            ,
            .remarkItems = function() {
                list(
                    c(.("Introduction"), .("Marker and hypotheses"), .("State the marker examined, the study objectives, and any pre-specified hypotheses.")),
                    c(.("Patients"), .("Eligibility and patient characteristics"), .("Describe the characteristics (for example, disease stage or co-morbidities) of the study patients, including their source and inclusion and exclusion criteria.")),
                    c(.("Patients"), .("Treatment allocation"), .("Describe treatments received and how chosen (for example, randomized or rule-based).")),
                    c(.("Specimen characteristics"), .("Specimen handling"), .("Describe type of biological material used (including control samples) and methods of preservation and storage.")),
                    c(.("Assay methods"), .("Assay protocol and blinding"), .("Specify the assay method used and provide (or reference) a detailed protocol, including specific reagents or kits used, quality control procedures, reproducibility assessments, quantitation methods, and scoring and reporting protocols. Specify whether and how assays were performed blinded to the study endpoint.")),
                    c(.("Study design"), .("Case selection and follow-up"), .("State the method of case selection, including whether prospective or retrospective and whether stratification or matching (for example, by stage of disease or age) was used. Specify the time period from which cases were taken, the end of the follow-up period, and the median follow-up time.")),
                    c(.("Study design"), .("Clinical endpoints"), .("Precisely define all clinical endpoints examined.")),
                    c(.("Study design"), .("Candidate variables"), .("List all candidate variables initially examined or considered for inclusion in models.")),
                    c(.("Study design"), .("Sample size and power"), .("Give rationale for sample size; if the study was designed to detect a specified effect size, give the target power and effect size.")),
                    c(.("Statistical analysis methods"), .("Models, assumptions and missing data"), .("Specify all statistical methods, including details of any variable selection procedures and other model-building issues, how model assumptions were verified, and how missing data were handled.")),
                    c(.("Statistical analysis methods"), .("Marker values and cutpoints"), .("Clarify how marker values were handled in the analyses; if relevant, describe methods used for cutpoint determination.")),
                    c(.("Data"), .("Patient flow and event counts"), .("Describe the flow of patients through the study, including the number of patients included in each stage of the analysis (a diagram may be helpful) and reasons for dropout. Specifically, both overall and for each subgroup extensively examined report the number of patients and the number of events.")),
                    c(.("Data"), .("Distributions and missing values"), .("Report distributions of basic demographic characteristics (at least age and sex), standard (disease-specific) prognostic variables, and tumor marker, including numbers of missing values.")),
                    c(.("Analysis and presentation"), .("Marker and prognostic variables"), .("Show the relation of the marker to standard prognostic variables.")),
                    c(.("Analysis and presentation"), .("Univariable effects"), .("Present univariable analyses showing the relation between the marker and outcome, with the estimated effect (for example, hazard ratio and survival probability). Preferably provide similar analyses for all other variables being analyzed. For the effect of a tumor marker on a time-to-event outcome, a Kaplan-Meier plot is recommended.")),
                    c(.("Analysis and presentation"), .("Multivariable estimates and intervals"), .("For key multivariable analyses, report estimated effects (for example, hazard ratio) with confidence intervals for the marker and, at least for the final model, all other variables in the model.")),
                    c(.("Analysis and presentation"), .("Adjustment for prognostic variables"), .("Among reported results, provide estimated effects with confidence intervals from an analysis in which the marker and standard prognostic variables are included, regardless of their statistical significance.")),
                    c(.("Analysis and presentation"), .("Further investigations"), .("If done, report results of further investigations, such as checking assumptions, sensitivity analyses, and internal validation.")),
                    c(.("Discussion"), .("Interpretation and limitations"), .("Interpret the results in the context of the pre-specified hypotheses and other relevant studies; include a discussion of limitations of the study.")),
                    c(.("Discussion"), .("Future research and clinical value"), .("Discuss implications for future research and clinical value."))
                )
            }
            ,
            .generateRemarkChecklist = function(results) {
                if (!self$options$remark_checklist) return()

                # What this run actually produced, never what was requested.
                competing <- private$.isCompetingRisk()
                has_cox <- .tableHasValues(self$results$coxTable, "all")
                has_surv <- .tableHasValues(self$results$survTable, "surv")
                has_plot <- !competing && (isTRUE(self$options$sc) || isTRUE(self$options$kmunicate))
                has_adjusted <- .tableHasValues(self$results$ageAdjustedCoxTable, "n") && !isTRUE(self$options$age_stratified_cox)
                has_ph <- .tableHasValues(self$results$cox_phTable, "chisq")
                has_bootstrap <- isTRUE(private$.bootstrapRan)
                has_calibration <- .tableHasValues(self$results$calibrationGroupTable, "n")
                has_pairwise <- .tableHasValues(self$results$pairwiseTable, "value")
                mydata <- results$cleanData

                methods <- c(
                    if (competing) .("Aalen-Johansen cumulative incidence and Gray's test") else .("Kaplan-Meier estimation"),
                    if (has_cox) .("Cox regression"),
                    if (has_adjusted) .("age-adjusted Cox regression"),
                    if (has_ph) .("cox.zph test of proportional hazards"),
                    if (has_pairwise) .fmt(.("pairwise tests with {method} adjustment"), method = self$options$padjustmethod),
                    if (has_bootstrap) .("bootstrap internal validation"))

                shown <- c(.("hazard ratios"), .("survival probabilities"), .("a Kaplan-Meier plot"))
                univariable <- c(has_cox, has_surv, has_plot)

                further <- c(if (has_ph) .("proportional hazards test"),
                             if (has_bootstrap) .("bootstrap internal validation"))

                reported <- rep(FALSE, 20)
                reported[15] <- all(univariable)
                reported[16] <- has_adjusted
                reported[18] <- length(further) > 0

                notes <- rep("", 20)
                notes[1] <- .fmt(.("Variable analyzed here: {var}."), var = self$options$explanatory)
                notes[7] <- .fmt(.("Outcome variable analyzed here: {var}. The definition of the endpoint belongs in the manuscript."),
                                 var = self$options$outcome)
                notes[10] <- paste0(.fmt(.("Run here: {methods}."), methods = paste(methods, collapse = "; ")), " ",
                                    .fmt(.("Complete-case analysis: {n} of {total} rows were used."),
                                         n = nrow(mydata), total = nrow(self$data)))
                notes[11] <- .fmt(.("Analyzed by level of {var}. Any cutpoint and how it was chosen belong in the manuscript."),
                                  var = self$options$explanatory)
                notes[12] <- .("Patients and events per group are in the median survival table. The flow of patients and the reasons for exclusion belong in the manuscript.")
                notes[15] <- if (reported[15]) .("Hazard ratios, survival probabilities and a Kaplan-Meier plot are shown here.")
                    else paste(c(
                        .fmt(.("Not shown here: {missing}."), missing = paste(shown[!univariable], collapse = ", ")),
                        if (competing) .("Competing-risks mode reports cumulative incidence instead.")),
                        collapse = " ")
                notes[16] <- if (reported[16]) .("Hazard ratios with confidence intervals are shown here for the marker and age.")
                    else .("Multivariable Survival fits such a model.")
                notes[17] <- .("Needs a model holding the standard prognostic variables; Multivariable Survival fits one.")
                notes[18] <- paste(c(
                    if (reported[18]) .fmt(.("Shown here: {items}."), items = paste(further, collapse = ", "))
                    else .("No such investigation was completed in this run."),
                    if (has_calibration) .("Calibration here is apparent, on the data used to fit the model, and is not validation.")),
                    collapse = " ")

                brief <- notes
                if (nchar(notes[1]) > 48L) brief[1] <- .("Marker named below")
                brief[7] <- .("Define the outcome in the manuscript")
                brief[10] <- .fmt(.("{n} of {total} rows used"),
                                  n = nrow(mydata), total = nrow(self$data))
                brief[11] <- .("Describe any cutpoint selection")
                brief[12] <- .("Group counts in the median survival table")
                brief[15] <- if (reported[15]) .("Ratios, probabilities and curve shown")
                    else if (competing) .("Cumulative incidence shown instead")
                    else .("Some outputs are missing")
                brief[16] <- if (reported[16]) .("Marker and age included")
                    else .("Use Multivariable Survival")
                brief[17] <- .("Include standard prognostic variables")
                brief[18] <- if (has_calibration) .("Apparent calibration is not validation")
                    else if (reported[18]) paste(further, collapse = ", ") else notes[18]

                self$results$remarkChecklist$setContent(
                    private$.generateRemarkGuide(reported, notes, brief))
            },

            .fillRemarkItems = function(status, notes, brief = notes) {
                items <- private$.remarkItems()
                .fillDeclaredTable(self$results$remarkItems, data.frame(number = seq_along(items),
                    section = vapply(items, function(x) x[1], character(1)),
                    item = vapply(items, function(x) x[2], character(1)),
                    status = status, note = brief))
                # Numbered notes wrap below the table. Keep every published item in
                # full, including any run-specific qualification behind the short note.
                for (i in seq_along(items)) {
                    text <- items[[i]][3]
                    if (nzchar(notes[i])) text <- paste(text, .rocLabel(notes[i]))
                    self$results$remarkItems$setNote(paste0("item", i),
                        paste0("<b>", i, ".</b> ", text), init = FALSE)
                }
                self$results$remarkItems$setNote("reference",
                    "Altman DG et al. BMC Med 2012;10:51 (doi:10.1186/1741-7015-10-51), Table 1; McShane LM et al. JNCI 2005;97(16):1180-1184.")
            },

            .generateRemarkGuide = function(reported, notes, brief) {
                private$.fillRemarkItems(ifelse(reported, .("Reported in this output"),
                                                .("Report in the manuscript")), notes, brief)
                paste0(
                    "<p>",
                    .("REMARK: Altman DG et al. (2012); McShane LM et al. (2005)."),
                    "</p>")
        }

        )
    )
