#' @title Odds Ratio Analysis for Binary Outcomes
#' @description
#' Performs logistic regression analysis to calculate odds ratios for binary outcomes.
#' This function provides comprehensive odds ratio tables, forest plots, and optional
#' nomogram generation for clinical prediction. It supports both categorical and
#' continuous explanatory variables and includes diagnostic metrics for binary predictors.
#'
#' @details
#' The function performs the following analyses:
#' \itemize{
#'   \item Logistic regression using finalfit package
#'   \item Odds ratio calculation with 95% confidence intervals
#'   \item Forest plot generation for visualization
#'   \item Optional nomogram creation for clinical prediction
#'   \item Likelihood ratio calculations for diagnostic metrics
#'   \item Sensitivity and specificity analysis for binary predictors
#' }
#'
#' The function automatically cleans variable names using janitor::clean_names()
#' and preserves original variable labels for display. The regression uses
#' complete cases for the selected outcome and explanatory variables only.
#'
#' @section International Usage:
#' For international users, the function includes \code{outcomeLevel} and
#' \code{outcomeNegativeLevel} parameters to explicitly specify which outcome
#' levels represent the positive (event) and negative (reference/non-event)
#' cases. Any other outcome levels are excluded with a warning. This is essential
#' for unambiguous interpretation of odds ratios, likelihood ratios, and
#' diagnostic metrics.
#'
#' @section Nomogram Features:
#' When showNomogram is enabled, the function generates:
#' \itemize{
#'   \item Prediction nomogram based on the fitted logistic model
#'   \item Diagnostic metrics (sensitivity, specificity, likelihood ratios) for the
#'     chosen \code{predictorLevel} and \code{predictorNegativeLevel}; with either
#'     set to \code{NULL} they wait for those choices while the model and nomogram
#'     still run
#'   \item Contingency table analysis
#'   \item User guidance for interpretation
#' }
#'
#' @examples
#' \dontrun{
#' # Basic odds ratio analysis
#' result <- oddsratio(
#'   data = clinical_data,
#'   explanatory = c("age", "gender", "smoking"),
#'   outcome = "mortality",
#'   outcomeLevel = "Yes",
#'   outcomeNegativeLevel = "No",
#'   predictorLevel = NULL,
#'   predictorNegativeLevel = NULL
#' )
#'
#' # With nomogram and specified outcome and predictor levels
#' result <- oddsratio(
#'   data = clinical_data,
#'   explanatory = c("age", "treatment"),
#'   outcome = "recurrence",
#'   outcomeLevel = "Yes",
#'   outcomeNegativeLevel = "No",
#'   diagnosticPredictor = "treatment",
#'   predictorLevel = "Treated",
#'   predictorNegativeLevel = "Control",
#'   showNomogram = TRUE
#' )
#' }
#'
#' @references
#' Harrison, E., Drake, T., & Ots, R. (2019). finalfit: Quickly create elegant
#' regression results tables and plots when modelling. R package version 0.9.7.
#'
#' @author ClinicoPath Development Team
#' @seealso \code{\link[finalfit]{finalfit}}, \code{\link[rms]{rms}}
#'
#' @importFrom R6 R6Class
#' @importFrom pROC roc
#'
#' @keywords internal
#' @return An \code{R6} class generator object for the \code{oddsratioClass} backend; used internally by the jamovi analysis wrapper and not called directly.

oddsratioClass <- if (requireNamespace('jmvcore')) R6::R6Class(
    "oddsratioClass",
    inherit = oddsratioBase,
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

        .nom_object = NULL,

        # Syntax-mode code generation (Category G1 hardening) ----
        # Serialize an arbitrary R value (scalar, vector, named/unnamed list)
        # into a single valid R literal that cannot break out of quotes or
        # inject extra arguments into the generated ClinicoPath::oddsratio(...) call.
        .R_literal = function(x) {
            if (is.null(x)) return("NULL")
            if (is.list(x)) {
                if (length(x) == 0L) return("list()")
                nms <- names(x)
                elems <- vapply(seq_along(x), function(i) {
                    val_src <- private$.R_literal(x[[i]])
                    if (!is.null(nms) && nzchar(nms[i])) {
                        paste0(paste(deparse(nms[i]), collapse = ""), " = ", val_src)
                    } else {
                        val_src
                    }
                }, character(1))
                return(paste0("list(", paste(elems, collapse = ", "), ")"))
            }
            paste(
                deparse(x, backtick = TRUE,
                        control = c("keepNA", "keepInteger", "niceNames")),
                collapse = ""
            )
        },

        .sourcifyOption = function(option) {
            if (identical(option$name, "data")) return("data = data")
            declared <- c(
                "explanatory", "outcome", "outcomeLevel", "outcomeNegativeLevel",
                "showNomogram", "usePenalized",
                "diagnosticPredictor", "predictorLevel", "predictorNegativeLevel",
                "showExplanations"
            )
            name <- option$name
            if (is.null(name) || !(name %in% declared)) return("")
            value <- option$value
            # A Level option has no default, so the generated wrapper takes it as a
            # REQUIRED argument: dropping an unset one made the copied call fail with
            # 'argument "predictorLevel" is missing'. Emit it as NULL instead.
            # (Matched by name: jmvcore's OptionLevel carries the R6 classname
            # "OptionString", so inherits(option, "OptionLevel") is always FALSE.)
            level_options <- c("outcomeLevel", "outcomeNegativeLevel",
                               "predictorLevel", "predictorNegativeLevel")
            if (is.null(value) && name %in% level_options)
                return(paste0(name, " = NULL"))
            if (is.null(value) || identical(value, option$default)) return("")
            if (name == "explanatory" && length(value) == 0L) return("")
            paste0(name, " = ", private$.R_literal(value))
        },

        # Notice management helpers ----
        # Notices are rendered to dedicated Html outputs (errors / strongWarnings /
        # warnings / infoMessages) declared in oddsratio.r.yaml. The helper
        # signature is retained so callers do not need to change.
        # library-audit 2026-11-20 jsurvival [LOW] DEFERRED: Html message panels kept by maintainer
        #   decision; revisit when these messages have been tried as jmvcore::Notice in the jamovi app
        .addNotice = function(type, message, name = NULL) {
            # jmvcore::NoticeType constants: ERROR=0, STRONG_WARNING=1, WARNING=2, INFO=3
            type_str <- switch(
                as.character(type),
                "0" = "error",
                "1" = "strongWarning",
                "2" = "warning",
                "3" = "info",
                "warning"
            )
            title <- switch(
                type_str,
                "error" = .("Error"),
                "strongWarning" = .("Strong warning"),
                "warning" = .("Warning"),
                "info" = .("Information"),
                .("Notice")
            )
            private$.addHtmlMessage(type_str, title, message)
        },

        .addHtmlMessage = function(type, title, message) {
            output_name <- switch(type,
                "error" = "errors",
                "strongWarning" = "strongWarnings",
                "warning" = "warnings",
                "info" = "infoMessages",
                "warnings"
            )
            border_color <- switch(type,
                "error" = "#d9534f",
                "strongWarning" = "#e67e22",
                "warning" = "#f0ad4e",
                "info" = "#5bc0de",
                "#f0ad4e"
            )
            current_content <- self$results[[output_name]]$content
            if (is.null(current_content)) current_content <- ""
            new_message <- sprintf(
                '<div style="margin: 10px 0; padding: 10px; border-left: 4px solid %s; background-color: rgba(138, 155, 172, 0.06); color: inherit;"><strong>%s:</strong> %s</div>',
                border_color,
                htmltools::htmlEscape(title),
                htmltools::htmlEscape(message)
            )
            self$results[[output_name]]$setContent(paste0(current_content, new_message))
            self$results[[output_name]]$setVisible(TRUE)
        },

        # Legacy no-ops kept so existing call sites don't break
        .insertNotices = function() invisible(NULL),

        .resetNotices = function() {
            for (out in c("errors", "strongWarnings", "warnings", "infoMessages")) {
                if (!is.null(self$results[[out]])) {
                    self$results[[out]]$setContent("")
                    self$results[[out]]$setVisible(FALSE)
                }
            }
        },

        # Memory cleanup ----
        .finalize = function() {
            private$.nom_object <- NULL
            super$.finalize()
        },

        # Map janitor-cleaned variable names back to the names the user selected.
        #
        # Look the name up in `all_labels` (cleaned -> original) rather than
        # indexing `self$options$explanatory` by position:
        # `explanatory_variable_names` has entries removed when a label fails to
        # map, while `self$options$explanatory` keeps all of them, so a position
        # in one does not address the same variable in the other. Every
        # user-facing message naming an explanatory variable goes through here.
        .originalNames = function(cleaned, all_labels) {
            out <- unlist(all_labels)[cleaned]
            ifelse(is.na(out), cleaned, unname(out))
        },

        # Enhanced input validation for data quality and user inputs
        # Returns validation results with errors, warnings, and informational messages
        .validateInputs = function(mydata, dependent_var, explanatory_vars, user_outcome_level = NULL, user_outcome_neg_level = NULL) {
            validation_results <- list(
                errors = character(0),
                strong_warnings = character(0),
                warnings = character(0),
                info = character(0),
                should_stop = FALSE
            )
            
            # 1. Outcome validation (with explicit positive and negative level selection)
            if (!is.null(dependent_var) && dependent_var %in% names(mydata)) {
                outcome_data <- mydata[[dependent_var]]
                outcome_data <- outcome_data[!is.na(outcome_data)]
                if (is.factor(outcome_data)) {
                    outcome_data <- droplevels(outcome_data)
                }
                
                if (length(outcome_data) == 0) {
                    validation_results$errors <- c(validation_results$errors,
                        .("Outcome variable contains no non-missing values."))
                    validation_results$should_stop <- TRUE
                } else {
                    # Check if outcome is factor or can be converted to factor
                    if (is.factor(outcome_data)) {
                        outcome_levels <- levels(outcome_data)
                    } else {
                        unique_vals <- unique(outcome_data)
                        outcome_levels <- as.character(unique_vals)
                    }
                    
                    # Require at least 2 distinct outcome levels
                    if (length(outcome_levels) < 2) {
                        validation_results$errors <- c(validation_results$errors,
                            .("Outcome variable must have at least 2 different values for logistic regression."))
                        validation_results$should_stop <- TRUE
                    } else if (is.null(user_outcome_level) || is.null(user_outcome_neg_level)) {
                        validation_results$errors <- c(validation_results$errors,
                            .("Please select both the positive and negative outcome levels from the dropdown menus below the outcome variable."))
                        validation_results$should_stop <- TRUE
                    } else if (identical(as.character(user_outcome_level), as.character(user_outcome_neg_level))) {
                        validation_results$errors <- c(validation_results$errors,
                            .("Outcome positive and negative levels must be different. Please select distinct positive and negative outcome levels."))
                        validation_results$should_stop <- TRUE
                    } else if (!user_outcome_level %in% outcome_levels) {
                        validation_results$errors <- c(validation_results$errors,
                            .fmt(
                                .("Specified positive outcome level '{level}' not found in outcome variable. Available levels: {levels}"),
                                level = user_outcome_level,
                                levels = paste(outcome_levels, collapse = ", ")))
                        validation_results$should_stop <- TRUE
                    } else if (!user_outcome_neg_level %in% outcome_levels) {
                        validation_results$errors <- c(validation_results$errors,
                            .fmt(
                                .("Specified negative outcome level '{level}' not found in outcome variable. Available levels: {levels}"),
                                level = user_outcome_neg_level,
                                levels = paste(outcome_levels, collapse = ", ")))
                        validation_results$should_stop <- TRUE
                    } else {
                        extra_outcome_levels <- setdiff(outcome_levels, c(user_outcome_neg_level, user_outcome_level))
                        if (length(extra_outcome_levels) > 0) {
                            n_excluded_outcome <- sum(as.character(outcome_data) %in% extra_outcome_levels)
                            validation_results$warnings <- c(validation_results$warnings,
                                .fmt(
                                    .("Outcome variable has {n} observed levels ({allLevels}). Excluded {nExcl} observation(s) with unselected outcome level(s) ({excluded}) so only '{pos}' (positive) vs '{neg}' (negative) are analyzed."),
                                    n = length(outcome_levels),
                                    allLevels = paste(outcome_levels, collapse = ", "),
                                    nExcl = n_excluded_outcome,
                                    excluded = paste(extra_outcome_levels, collapse = ", "),
                                    pos = user_outcome_level,
                                    neg = user_outcome_neg_level))
                            keep_rows <- is.na(mydata[[dependent_var]]) |
                                (as.character(mydata[[dependent_var]]) %in% c(user_outcome_neg_level, user_outcome_level))
                            mydata <- mydata[keep_rows, , drop = FALSE]
                        }

                        outcome_selected <- factor(
                            as.character(outcome_data[as.character(outcome_data) %in% c(user_outcome_neg_level, user_outcome_level)]),
                            levels = c(user_outcome_neg_level, user_outcome_level)
                        )
                        outcome_counts <- table(outcome_selected)

                        # Binary outcome - check for severe imbalance
                        min_count <- min(outcome_counts)
                        total_count <- sum(outcome_counts)
                        min_proportion <- min_count / total_count
                        
                        if (min_count < 5) {
                            validation_results$strong_warnings <- c(validation_results$strong_warnings,
                                .fmt(
                                    .("Outcome variable has very few observations in one category ({minCount} out of {totalCount}). Results may be unreliable."),
                                    minCount = min_count, totalCount = total_count))
                        } else if (min_proportion < 0.05) {
                            minority_pct <- sprintf("%.1f%%", min_proportion * 100)
                            validation_results$strong_warnings <- c(validation_results$strong_warnings,
                                .fmt(
                                    .("Outcome variable is severely imbalanced ({percent} in minority class). Consider using specialized methods for imbalanced data."),
                                    percent = minority_pct))
                        }
                        
                        validation_results$info <- c(validation_results$info,
                            .fmt(.("Outcome level modeled as the event: '{level}' (negative/reference level: '{neg}')."),
                                 level = user_outcome_level, neg = user_outcome_neg_level))
                        
                        validation_results$info <- c(validation_results$info,
                            .fmt(
                                .("Outcome variable summary: {counts}"),
                                counts = paste(names(outcome_counts), "=", outcome_counts, collapse = ", ")))
                    }
                }
            }
            
            # 2. Explanatory variable validation
            if (!is.null(dependent_var) && length(explanatory_vars) > 0 && dependent_var %in% explanatory_vars) {
                validation_results$errors <- c(validation_results$errors,
                    .fmt(.("The outcome variable '{variable}' cannot also be selected as an explanatory variable."),
                         variable = dependent_var))
                validation_results$should_stop <- TRUE
            }
            if (length(explanatory_vars) > 0) {
                for (var_name in explanatory_vars) {
                    if (var_name %in% names(mydata)) {
                        var_data <- mydata[[var_name]]
                        var_data_clean <- var_data[!is.na(var_data)]
                        if (is.factor(var_data_clean)) {
                            var_data_clean <- droplevels(var_data_clean)
                        }
                        
                        if (length(var_data_clean) == 0) {
                            validation_results$warnings <- c(validation_results$warnings,
                                .fmt(.("Explanatory variable '{variable}' contains no non-missing values."), variable = var_name))
                        } else if (length(unique(var_data_clean)) == 1) {
                            validation_results$warnings <- c(validation_results$warnings,
                                .fmt(
                                    .("Explanatory variable '{variable}' has no variation (all values are the same). It will not contribute to the model."),
                                    variable = var_name))
                        } else if (is.factor(var_data)) {
                            # Factor variable validation
                            factor_levels <- levels(var_data_clean)
                            factor_counts <- table(var_data_clean)

                            if (is.ordered(var_data)) {
                                validation_results$info <- c(validation_results$info,
                                    .fmt(
                                        .("Ordered factor '{variable}' will be treated as nominal (unordered) for modeling and output."),
                                        variable = var_name))
                            }
                            
                            if (length(factor_levels) > 10) {
                                validation_results$warnings <- c(validation_results$warnings,
                                    .fmt(
                                        .("Explanatory variable '{variable}' has {n} levels. Consider grouping categories or using as continuous if ordinal."),
                                        variable = var_name, n = length(factor_levels)))
                            }
                            
                            # Check for sparse categories
                            sparse_categories <- sum(factor_counts < 5)
                            if (sparse_categories > 0) {
                                validation_results$warnings <- c(validation_results$warnings,
                                    .fmt(
                                        .("Explanatory variable '{variable}' has {n} categories with fewer than 5 observations. Consider combining categories."),
                                        variable = var_name, n = sparse_categories))
                            }
                        } else if (is.numeric(var_data)) {
                            # Numeric variable validation
                            #
                            # A low-cardinality numeric is fitted as a linear
                            # trend, so a value carried by only a handful of
                            # patients has high leverage on the whole slope. The
                            # factor branch above already warns about sparse
                            # categories; the same column typed as a number used
                            # to get no warning at all, and after the switch to
                            # cont_cut = 0 that silence also swallowed the
                            # separation / "not estimable" signal such a level
                            # would have produced under the old factor coding.
                            n_distinct_num <- length(unique(var_data_clean))
                            if (n_distinct_num > 2 && n_distinct_num <= 10) {
                                sparse_values <- sum(table(var_data_clean) < 5)
                                if (sparse_values > 0) {
                                    validation_results$warnings <- c(validation_results$warnings,
                                        .fmt(
                                            .("Explanatory variable '{variable}' is entered as continuous and has {n} value(s) carried by fewer than 5 observations; those rows have high leverage on the fitted trend."),
                                            variable = var_name, n = sparse_values))
                                }
                            }

                            if (any(is.infinite(var_data_clean))) {
                                validation_results$warnings <- c(validation_results$warnings,
                                    .fmt(.("Explanatory variable '{variable}' contains infinite values."), variable = var_name))
                            }
                            
                            # Check for extreme values
                            q99 <- stats::quantile(var_data_clean, 0.99, na.rm = TRUE)
                            q01 <- stats::quantile(var_data_clean, 0.01, na.rm = TRUE)
                            extreme_high <- sum(var_data_clean > q99 + 3 * (q99 - q01), na.rm = TRUE)
                            extreme_low <- sum(var_data_clean < q01 - 3 * (q99 - q01), na.rm = TRUE)
                            
                            if (extreme_high + extreme_low > 0) {
                                validation_results$info <- c(validation_results$info,
                                    .fmt(
                                        .("Explanatory variable '{variable}' may contain extreme outliers ({n} potential outliers)."),
                                        variable = var_name, n = extreme_high + extreme_low))
                            }
                        }
                    }
                }
            }
            
            # 3. Data quality checks
            total_rows <- nrow(mydata)
            complete_rows <- sum(stats::complete.cases(mydata))
            missing_proportion <- (total_rows - complete_rows) / total_rows
            
            if (missing_proportion > 0.1) {
                validation_results$warnings <- c(validation_results$warnings,
                    .fmt(
                        .("Large amount of missing data: {percent}% of rows will be removed ({removed} out of {total} rows)."),
                        percent = round(missing_proportion * 100, 1),
                        removed = total_rows - complete_rows,
                        total = total_rows))
            } else if (missing_proportion > 0) {
                validation_results$info <- c(validation_results$info,
                    .fmt(
                        .("Missing data: {percent}% of rows will be removed ({removed} out of {total} rows)."),
                        percent = round(missing_proportion * 100, 1),
                        removed = total_rows - complete_rows,
                        total = total_rows))
            }
            
            if (complete_rows < 50) {
                validation_results$warnings <- c(validation_results$warnings,
                    .fmt(
                        .("Small sample size after removing missing data: {n} observations. Results may be unreliable."),
                        n = complete_rows))
            }
            
            # Check for perfect separation risk
            if (complete_rows < length(explanatory_vars) * 10) {
                validation_results$warnings <- c(validation_results$warnings,
                    .("Sample size is small relative to number of explanatory variables. Risk of overfitting or convergence issues."))
            }
            
            return(validation_results)
        },

        .init = function() {
            if (is.null(self$options$outcome) || !length(self$options$explanatory) ||
                is.null(self$options$outcomeLevel) || is.null(self$options$outcomeNegativeLevel)) {
                .clearIncompleteHtml(self$results)
                private$.hideOddsResults()
            }
        },

        # Empty dynamic tables can retain previous cells in the desktop preview.
        # Reveal each result only when the current fit provides its replacement.
        .hideOddsResults = function() {
            for (key in c("fittedTable", "plot", "diagnosticContingency", "plot_nomogram"))
                self$results[[key]]$setVisible(FALSE)
        },

        .setOddsPanel = function(name, content) {
            self$results[[name]]$setContent(content)
            self$results[[name]]$setVisible(TRUE)
        },

        # Main execution function that orchestrates the entire odds ratio analysis
        # Handles data preprocessing, model fitting, and result generation
        .prepareOddsRun = function() {
            # This also runs before missing levels return or validation rejects.
            # A nonempty Html update erases the saved report in the client.
            for (name in c("text", "text2", "diagnosticMetrics", "nomogram", "todo")) {
                self$results[[name]]$setContent("<div></div>")
                self$results[[name]]$setVisible(FALSE)
            }
            private$.hideOddsResults()
            self$results$plot$setState(NULL)
            for (name in c("fittedTable", "diagnosticContingency"))
                .populateSurvivalTable(self$results[[name]], data.frame())
            # Keep the pending note for API readers until a comparison is available.
            if (isTRUE(self$options$showNomogram))
                self$results$diagnosticContingency$setNote("pending",
                    .("Select the Diagnostic Predictor and its positive and negative levels to fill this table."))
            # Static text, written first, so the panels are not empty headings while the
            # variables are still being selected or after a refusal.
            if (isTRUE(self$options$showExplanations)) private$.addExplanations()

            # Reset notices and cached state at start of each run
            private$.resetNotices()
            private$.nom_object <- NULL
            self$results$plot_nomogram$setState(NULL)







            # Initial Message ----

            is_empty_level <- function(x) {
                is.null(x) || length(x) != 1 || is.na(x) || !nzchar(as.character(x))
            }

            if (is.null(self$options$explanatory) || is.null(self$options$outcome))
            {

                todo <- paste0(
                    "<br>", .("Welcome to ClinicoPath"),
                    "<br><br>",
                    .("Select one outcome variable, identify its positive (event) and negative (reference) levels, and add one or more categorical or continuous explanatory variables. The analysis reports logistic-regression odds ratios with confidence intervals and a matching forest plot."),
                    "<br><br>",
                    .("Missing observations are removed only for variables used by each analysis path (complete cases across the selected outcome and explanatory variables for the regression table; paired complete outcome and diagnostic-predictor observations for diagnostic metrics). Variable names with spaces or special characters are handled automatically and restored in the output.")
                )

                # https://finalfit.org/articles/all_tables_examples.html#default-1

                private$.setOddsPanel("todo", todo)
                return()

            } else if (is_empty_level(self$options$outcomeLevel) ||
                       is_empty_level(self$options$outcomeNegativeLevel)) {
                
                obs_levels_str <- ""
                if (!is.null(self$data) && nrow(self$data) > 0 &&
                    self$options$outcome %in% names(self$data)) {
                    out_col <- self$data[[self$options$outcome]]
                    out_col <- out_col[!is.na(out_col)]
                    if (is.factor(out_col)) out_col <- droplevels(out_col)
                    if (length(out_col) > 0) {
                        tb <- table(out_col)
                        obs_levels_str <- paste0(
                            "<br><br><b>", .("Observed outcome levels:"), "</b> ",
                            htmltools::htmlEscape(paste(sprintf("%s (n = %d)", names(tb), as.integer(tb)), collapse = ", "))
                        )
                    }
                }

                # Require both positive and negative outcome levels
                todo <- paste0(
                    "<br><b>", .("Positive and Negative Outcome Levels Required"), "</b>",
                    "<br><br>",
                    .("Please select both the 'Positive Level' (event, e.g., 'Dead', 'Event', 'Yes') and the 'Negative Level' (reference/non-event, e.g., 'Alive', 'No Event', 'No') of your outcome variable."),
                    obs_levels_str,
                    "<br><br>",
                    .("This is required for correct calculation of:"),
                    "<br>\u2022 ", .("Odds ratios interpretation (Positive vs Negative)"),
                    "<br>\u2022 ", .("Likelihood ratios"),
                    "<br>\u2022 ", .("Sensitivity and specificity"),
                    "<br>\u2022 ", .("Diagnostic test performance metrics"),
                    "<br><br>",
                    .("Use the 'Positive Level' and 'Negative Level' dropdown menus below the outcome variable to make your selections. Any other levels in a multi-level outcome variable will be excluded."),
                    "<br><br>",
                    .("Logistic regression needs the same outcome window for every patient. For a status taken from censored or unequal follow-up, use the survival analyses instead.")
                )
                
                private$.setOddsPanel("todo", todo)
                return()
                
            }

                private$.insertNotices()

                if (nrow(self$data) == 0) {
                    jmvcore::reject(.("No data available for analysis. The dataset has no rows or all observations have been filtered out. Check your data import, verify variable selections, and review missing-value patterns."))
                }

                # CHECKPOINT: Before data preprocessing - which can be time-consuming
                private$.checkpoint()

                # Restrict all preprocessing to variables used by this analysis.
                # In particular, missing values in unrelated dataset columns must
                # not remove observations from the regression.
                model_columns <- unique(c(self$options$outcome, self$options$explanatory))
                selected_columns <- model_columns
                if (isTRUE(self$options$showNomogram) &&
                    !is.null(self$options$diagnosticPredictor)) {
                    selected_columns <- unique(c(
                        selected_columns,
                        self$options$diagnosticPredictor
                    ))
                }

                missing_columns <- setdiff(selected_columns, names(self$data))
                if (length(missing_columns) > 0) {
                    jmvcore::reject(.fmt(
                        .("Selected variable(s) not found in the data: {variables}."),
                        variables = paste(missing_columns, collapse = ", ")
                    ))
                }

                mydata <- jmvcore::select(self$data, selected_columns)

                # An actual NA factor level is not missing to complete.cases().
                # levels<- removes that level and restores genuine missing codes,
                # preserving level order, ordered status and variable metadata.
                for (nm in names(mydata)) {
                    x <- mydata[[nm]]
                    if (is.factor(x) && anyNA(levels(x))) {
                        old_levels <- levels(x)
                        values <- attr(x, "values", exact = TRUE)
                        levels(x) <- old_levels
                        if (!is.null(values) && length(values) == length(old_levels)) {
                            attr(x, "values") <- values[!is.na(old_levels)]
                        }
                        mydata[[nm]] <- x
                    }
                }

                # Perform input validation before processing
            private$.validateOddsData(name, is_empty_level, model_columns, mydata, x, values)
        },

        .validateOddsData = function(name, is_empty_level, model_columns, mydata, x, values) {
                validation_results <- private$.validateInputs(
                    mydata[, model_columns, drop = FALSE],
                    self$options$outcome,
                    self$options$explanatory,
                    self$options$outcomeLevel,
                    self$options$outcomeNegativeLevel
                )
                
                # Handle validation errors - stop execution if critical errors found
                if (validation_results$should_stop) {
                    validation_error <- sub(
                        "[.]+$",
                        "",
                        paste(validation_results$errors, collapse = "; ")
                    )
                    critical_message <- .fmt(
                        .("Critical validation errors detected: {errors}. Ensure distinct positive and negative outcome levels are selected, explanatory variables have sufficient variation, and consider removing rows with missing data."),
                        errors = validation_error)
                    # Surface the critical error in the dedicated 'errors' Html output
                    # before aborting, so the previously-empty item is populated.
                    private$.addNotice(jmvcore::NoticeType$ERROR, critical_message)
                    jmvcore::reject(critical_message)
                }

                # Exclude any rows whose non-missing outcome level is outside the
                # explicitly selected positive and negative pair (never pool unselected
                # levels into the reference/negative category).
                out_raw_col <- mydata[[self$options$outcome]]
                keep_outcome_rows <- is.na(out_raw_col) |
                    (as.character(out_raw_col) %in% c(self$options$outcomeNegativeLevel, self$options$outcomeLevel))
                if (!all(keep_outcome_rows)) {
                    mydata <- mydata[keep_outcome_rows, , drop = FALSE]
                }

                original_names <- names(mydata)

                # Clean variable names
                mydata <- janitor::clean_names(mydata)

                # Guard against R reserved words (e.g., "Repeat" -> "repeat", "Function" -> "function",
                # "In" -> "in"), which cause finalfit joins, rms::lrm, and unquoted indexing to fail.
                r_reserved <- c("if", "else", "repeat", "while", "function", "for", "in", "next", "break",
                                "TRUE", "FALSE", "NULL", "Inf", "NaN", "NA",
                                "NA_integer_", "NA_real_", "NA_complex_", "NA_character_")
                nm_clean <- names(mydata)
                bad_res <- nm_clean %in% r_reserved
                if (any(bad_res)) {
                    nm_clean[bad_res] <- paste0(nm_clean[bad_res], "_var")
                    nm_clean <- make.unique(nm_clean, sep = "_")
                    names(mydata) <- nm_clean
                }

                # Now apply the labels to the cleaned names.
                # Since the variable names have been cleaned, you must match the labels to the cleaned names.
                # The labels vector should have names that are the cleaned names and values that are the original names.
                corrected_labels <- setNames(original_names, names(mydata))

                # Apply the corrected labels
                mydata <- labelled::set_variable_labels(
                    .data = mydata,
                    .labels = corrected_labels)

                # Retrieve all variable labels
                all_labels <- labelled::var_label(mydata)

                # Retrieve the variable name from the label
                dependent_variable_name_from_label <- names(all_labels)[all_labels == self$options$outcome]
                if (length(dependent_variable_name_from_label) == 0) {
                    jmvcore::reject(
                        .("The selected outcome could not be mapped after variable-name normalization.")
                    )
                }
                if (length(dependent_variable_name_from_label) > 1) {
                    # Ambiguous label; pick first but warn
                    validation_results$warnings <- c(validation_results$warnings,
                        .fmt(
                            .("Outcome label matches multiple variables after cleaning; using '{variable}'. Please verify selection."),
                            variable = all_labels[[dependent_variable_name_from_label[1]]]))
                    dependent_variable_name_from_label <- dependent_variable_name_from_label[1]
                }

                # Explicitly order outcome levels as c(outcomeNegativeLevel, outcomeLevel)
                # so negative is reference (0) and positive is modeled as the event (1).
                if (!is.null(self$options$outcomeLevel) &&
                    !is.null(self$options$outcomeNegativeLevel) &&
                    !is.null(dependent_variable_name_from_label)) {
                    outcome_var <- mydata[[dependent_variable_name_from_label]]
                    outcome_lbl <- attr(outcome_var, "label", exact = TRUE)

                    positive_level <- as.character(self$options$outcomeLevel)
                    negative_level <- as.character(self$options$outcomeNegativeLevel)
                    new_levels <- c(negative_level, positive_level)

                    mydata[[dependent_variable_name_from_label]] <- factor(
                        as.character(outcome_var),
                        levels = new_levels
                    )
                    if (!is.null(outcome_lbl)) {
                        attr(mydata[[dependent_variable_name_from_label]], "label") <- outcome_lbl
                    }
                }

                # Add validation strong warnings, warnings, and info as notices
                if (length(validation_results$strong_warnings) > 0) {
                    for (warn_msg in validation_results$strong_warnings) {
                        private$.addNotice(jmvcore::NoticeType$STRONG_WARNING, warn_msg)
                    }
                }
                if (length(validation_results$warnings) > 0) {
                    for (warn_msg in validation_results$warnings) {
                        private$.addNotice(jmvcore::NoticeType$WARNING, warn_msg)
                    }
                }
                if (length(validation_results$info) > 0) {
                    for (info_msg in validation_results$info) {
                        private$.addNotice(jmvcore::NoticeType$INFO, info_msg)
                    }
                }

                # Retrieve the variable names vector from the label vector
                labels <- self$options$explanatory

                explanatory_variable_names <- names(all_labels)[match(labels, all_labels)]
                # Handle ambiguous mappings
                if (any(is.na(explanatory_variable_names))) {
                    missing_labels <- labels[is.na(explanatory_variable_names)]
                    # Emitted directly: this site is AFTER the loop that turns
                    # validation_results into notices, so appending to
                    # validation_results$warnings here would never be shown.
                    private$.addNotice(jmvcore::NoticeType$WARNING,
                        .fmt(
                            .("Could not map some explanatory variables after cleaning: {variables}."),
                            variables = paste(missing_labels, collapse = ", ")))
                    explanatory_variable_names <- explanatory_variable_names[!is.na(explanatory_variable_names)]
                }

                # Convert ordered factors, character, and logical predictors to unordered factors
                # so EPV df, sparse-category checks, separation checks, and colon guards all apply.
                if (!is.null(explanatory_variable_names)) {
                    for (v in explanatory_variable_names) {
                        if (!is.null(v) && v %in% names(mydata)) {
                            lab <- attr(mydata[[v]], "label", exact = TRUE)
                            if (is.ordered(mydata[[v]])) {
                                mydata[[v]] <- factor(mydata[[v]], ordered = FALSE)
                                if (!is.null(lab)) attr(mydata[[v]], "label") <- lab
                            } else if (is.character(mydata[[v]]) || is.logical(mydata[[v]])) {
                                mydata[[v]] <- factor(mydata[[v]])
                                if (!is.null(lab)) attr(mydata[[v]], "label") <- lab
                            }
                        }
                    }
                }

                # Keep a cleaned copy for the independent 2x2 diagnostic
                # calculation. Its complete cases are outcome + diagnostic
                # predictor, whereas the regression complete cases are outcome +
                # explanatory variables. Neither path is affected by unrelated
                # columns or by missingness in the other path.
            private$.prepareOddsDesign(name, is_empty_level, mydata, x, values, all_labels, dependent_variable_name_from_label, warn_msg, explanatory_variable_names, v)
        },

        .prepareOddsDesign = function(name, is_empty_level, mydata, x, values, all_labels, dependent_variable_name_from_label, warn_msg, explanatory_variable_names, v) {
                diagnostic_source <- mydata

                model_names <- unique(c(
                    dependent_variable_name_from_label,
                    explanatory_variable_names
                ))
                model_names <- model_names[!is.na(model_names) & nzchar(model_names)]
                mydata <- mydata[, model_names, drop = FALSE]
                model_data_raw <- mydata
                n_dataframe <- nrow(model_data_raw)
                mydata <- jmvcore::naOmit(mydata)

                if (nrow(mydata) == 0) {
                    jmvcore::reject(
                        .("No complete observations remain for the selected outcome and explanatory variables.")
                    )
                }

                for (v in names(mydata)) {
                    if (is.factor(mydata[[v]])) {
                        mydata[[v]] <- droplevels(mydata[[v]])
                    }
                    if (is.factor(model_data_raw[[v]])) {
                        model_data_raw[[v]] <- droplevels(model_data_raw[[v]])
                    }
                }

                # finalfit refuses a colon in an explanatory factor level (it marks an
                # interaction there) and says so in R terms. Say it in jamovi's, before it does.
                if (!isTRUE(self$options$usePenalized)) {
                    colon_levels <- unlist(lapply(setdiff(names(mydata), dependent_variable_name_from_label),
                        function(v) if (is.factor(mydata[[v]])) grep(":", levels(mydata[[v]]), fixed = TRUE, value = TRUE)))
                    if (length(colon_levels) > 0)
                        jmvcore::reject(.fmt(
                            .("Standard logistic regression here cannot use factor levels that contain a colon ({levels}). Rename those levels in the data (double-click the column and edit the level names), or tick 'Firth penalized logistic regression', which accepts them."),
                            levels = paste(utils::head(unique(colon_levels), 5), collapse = ", ")))
                }

                observed_outcome <- mydata[[dependent_variable_name_from_label]]
                if (!is.factor(observed_outcome)) {
                    observed_outcome <- factor(observed_outcome)
                    mydata[[dependent_variable_name_from_label]] <- observed_outcome
                }
                if (!is.factor(model_data_raw[[dependent_variable_name_from_label]])) {
                    model_data_raw[[dependent_variable_name_from_label]] <- factor(
                        model_data_raw[[dependent_variable_name_from_label]],
                        levels = levels(observed_outcome)
                    )
                }
                if (nlevels(observed_outcome) != 2 ||
                    !(self$options$outcomeLevel %in% levels(observed_outcome))) {
                    jmvcore::reject(.fmt(
                        .("After removing incomplete cases for the selected model, the outcome must retain exactly two observed levels including the selected positive level '{level}'."),
                        level = self$options$outcomeLevel
                    ))
                }

                no_variation <- vapply(
                    explanatory_variable_names,
                    function(v) length(unique(mydata[[v]])) < 2,
                    logical(1)
                )
                if (any(no_variation)) {
                    jmvcore::reject(.fmt(
                        .("The following explanatory variable(s) have no variation after complete-case filtering: {variables}."),
                        variables = paste(private$.originalNames(
                            explanatory_variable_names[no_variation],
                            all_labels), collapse = ", ")
                    ))
                }

                non_finite <- vapply(
                    explanatory_variable_names,
                    function(v) is.numeric(mydata[[v]]) && any(!is.finite(mydata[[v]])),
                    logical(1)
                )
                if (any(non_finite)) {
                    jmvcore::reject(.fmt(
                        .("The following numeric explanatory variable(s) contain infinite values: {variables}. Replace infinite values before fitting the model."),
                        variables = paste(private$.originalNames(
                            explanatory_variable_names[non_finite],
                            all_labels), collapse = ", ")
                    ))
                }

                # A numeric with exactly two distinct values is the SAME model
                # whether it is fitted as a 0/1 term or as a two-level factor --
                # identical odds ratio, interval and p-value -- so cont_cut = 0
                # buys nothing here and costs the descriptive column: a 0/1
                # diagnostic marker was summarised as "Mean (SD) 0.2 (0.4)"
                # instead of the per-level n (%) cross-tab a pathologist reads
                # off that row, in the table AND in the forest plot. Coerce once,
                # before any fit, so finalfit, logistf and rms::lrm still all see
                # the same term, and before the separation check below so a
                # 0/1 marker with an empty 2x2 cell is warned about too. (Do NOT
                # express this as cont_cut = 3 instead: that puts or_plot's
                # factorlist back out of step with its own glmmulti fit and
                # re-breaks the fit_id join for binaries.)
                non_unit_binary <- character(0)
                for (v in explanatory_variable_names) {
                    if (is.numeric(mydata[[v]]) &&
                        length(unique(mydata[[v]])) == 2L) {
                        uvals <- sort(unique(mydata[[v]]))
                        if (!isTRUE(all.equal(diff(uvals), 1))) {
                            non_unit_binary <- c(non_unit_binary, private$.originalNames(v, all_labels))
                        }
                        lab <- attr(mydata[[v]], "label", exact = TRUE)
                        mydata[[v]] <- factor(mydata[[v]])
                        if (!is.null(lab)) attr(mydata[[v]], "label") <- lab
                        model_data_raw[[v]] <- factor(model_data_raw[[v]], levels = levels(mydata[[v]]))
                        if (!is.null(lab)) attr(model_data_raw[[v]], "label") <- lab
                    }
                }
                if (length(non_unit_binary) > 0) {
                    private$.addNotice(
                        jmvcore::NoticeType$INFO,
                        .fmt(
                            .("Two-value numeric predictor(s) {variables} were converted to two-level factors; odds ratios compare the higher value with the lower value rather than a one-unit increase."),
                            variables = paste(non_unit_binary, collapse = ", ")
                        )
                    )
                }

                # Every fit, the forest plot and the Firth rows find a coefficient by
                # its name, paste0(variable, level). Factor `grade` level 2 and a
                # numeric column `grade2` share that name, and the two rows then
                # swap estimates in a table that looks normal. The reference level
                # counts too: finalfit joins it on the same name.
                coef_names <- sapply(explanatory_variable_names, function(v) {
                    x <- mydata[[v]]
                    if (is.numeric(x)) v else paste0(v, levels(factor(x)))
                }, simplify = FALSE)
                coef_owner <- rep(names(coef_names), lengths(coef_names))
                coef_names <- unlist(coef_names, use.names = FALSE)
                name_clash <- unique(coef_owner[coef_names %in% coef_names[duplicated(coef_names)]])
                if (length(name_clash) > 0) {
                    jmvcore::reject(.fmt(
                        .("These explanatory variables produce the same model term name, so their odds ratios cannot be told apart: {variables}. Rename one of them."),
                        variables = paste(private$.originalNames(name_clash, all_labels), collapse = ", ")
                    ))
                }

                # glm drops an aliased column and finalfit then stops on a tibble
                # size mismatch. Same tolerance as glm.fit.
                design <- stats::model.matrix(
                    .asSurvivalFormula(paste("~", paste(jmvcore::composeTerms(explanatory_variable_names), collapse = " + "))),
                    mydata)
                design_qr <- qr(design, tol = 1e-11)
                if (design_qr$rank < ncol(design)) {
                    aliased <- attr(design, "assign")[design_qr$pivot[-seq_len(design_qr$rank)]]
                    jmvcore::reject(.fmt(
                        .("Perfect collinearity: {variables} is fully determined by the other explanatory variables, so its odds ratio cannot be estimated. Remove it, or the variable it duplicates."),
                        variables = paste(private$.originalNames(
                            explanatory_variable_names[unique(aliased)], all_labels), collapse = ", ")
                    ))
                }

                # Additional diagnostics: EPV and separation checks
            private$.prepareOddsFit(is_empty_level, mydata, x, values, all_labels, dependent_variable_name_from_label, warn_msg, explanatory_variable_names, v, diagnostic_source, n_dataframe)
        },

        .prepareOddsFit = function(is_empty_level, mydata, x, values, all_labels, dependent_variable_name_from_label, warn_msg, explanatory_variable_names, v, diagnostic_source, n_dataframe) {
                extra_warnings <- c()
                if (!is.null(dependent_variable_name_from_label) && !is.null(self$options$outcomeLevel)) {
                    # Events-per-variable uses the rarer of the two outcome classes:
                    # logistic-regression EPV is driven by the minority count, which is
                    # not necessarily the user-selected positive level.
                    n_event <- sum(mydata[[dependent_variable_name_from_label]] == self$options$outcomeLevel, na.rm = TRUE)
                    n_nonevent <- sum(!is.na(mydata[[dependent_variable_name_from_label]])) - n_event
                    evt_count <- min(n_event, n_nonevent)
                    df_predictors <- 0
                    for (v in explanatory_variable_names) {
                        if (!is.null(v) && v %in% names(mydata)) {
                            if (is.factor(mydata[[v]])) {
                                df_predictors <- df_predictors + max(1, nlevels(mydata[[v]]) - 1)
                            } else {
                                df_predictors <- df_predictors + 1
                            }
                        }
                    }
                    if (df_predictors > 0) {
                        epv <- evt_count / df_predictors
                        epv_rounded <- round(epv, 2)
                        if (epv < 5) {
                            # Use STRONG_WARNING for critically low EPV
                            private$.addNotice(jmvcore::NoticeType$STRONG_WARNING,
                                .fmt(
                                    if (isTRUE(self$options$usePenalized))
                                        .("Low events-per-variable (EPV \u2248 {epv}). Odds ratios may be unstable even with Firth penalization; interpret them with caution.")
                                    else
                                        .("Low events-per-variable (EPV \u2248 {epv}). Odds ratios may be unstable; consider penalized/Firth logistic regression."),
                                    epv = epv_rounded))
                        } else if (epv < 10) {
                            extra_warnings <- c(extra_warnings,
                                .fmt(
                                    .("Borderline events-per-variable (EPV \u2248 {epv}). Interpret odds ratios with caution."),
                                    epv = epv_rounded))
                        }
                    }

                    # Simple separation check for categorical predictors
                    for (v in explanatory_variable_names) {
                        if (!is.null(v) && v %in% names(mydata) && is.factor(mydata[[v]]) && nlevels(mydata[[v]]) >= 2) {
                            tab <- table(mydata[[v]], mydata[[dependent_variable_name_from_label]])
                            if (any(tab == 0)) {
                                extra_warnings <- c(extra_warnings,
                                    .fmt(
                                        if (isTRUE(self$options$usePenalized))
                                            .("Possible separation detected for '{variable}' (a zero cell in its cross-table with the outcome). Firth penalization is in use, which keeps the estimate finite.")
                                        else
                                            .("Possible separation detected for '{variable}' (a zero cell in its cross-table with the outcome). Consider penalized/Firth logistic regression."),
                                        variable = all_labels[[v]]))
                            }
                        }
                    }
                }

                # Declare the coding actually used for ordinal-looking numeric
                # predictors. Passing cont_cut = 0 to finalfit stops it silently
                # re-specifying the model, but silence about the resulting linear
                # trend would just trade a hidden choice for an undeclared one: a
                # pathologist who typed Grade as 1/2/3 usually means three groups,
                # not a constant step in log odds between consecutive grades.
                #
                # The cutoff is deliberately NOT finalfit's retired `< 5`. Every
                # numeric is now fitted linearly, so a Gleason grade group (1-5),
                # a Nottingham score (3-9) or an Allred score (0-8) needs the same
                # disclosure that a 1-3 grade does; inheriting the old threshold
                # would have named T stage and stayed silent about Gleason in the
                # same model, implying Gleason had been handled some other way.
                few_level_numeric <- Filter(
                    function(v) {
                        x <- mydata[[v]]
                        u <- length(unique(x))
                        is.numeric(x) && u > 2 && u <= 10 &&
                            all(x == floor(x))
                    },
                    explanatory_variable_names)
                if (length(few_level_numeric) > 0) {
                    private$.addNotice(
                        jmvcore::NoticeType$INFO,
                        .fmt(
                            .("Entered as continuous: {variables}. Each is modeled as one odds ratio per one-unit increase, which assumes a constant step in log odds between consecutive values. To estimate a separate odds ratio for each level instead, change the variable's measure type to Nominal or Ordinal in the data setup."),
                            variables = paste(vapply(few_level_numeric, function(v)
                                sprintf("%s (%d values)",
                                        private$.originalNames(v, all_labels),
                                        length(unique(mydata[[v]]))),
                                character(1)), collapse = ", ")))
                }

                # Merge extra warnings into validation results now that they're populated
                if (length(extra_warnings) > 0) {
                    for (warn_msg in extra_warnings) {
                        private$.addNotice(jmvcore::NoticeType$WARNING, warn_msg)
                    }
                }

                formulaDependent <- jmvcore::constructFormula(
                    terms = dependent_variable_name_from_label)

                formulaExplanatory <- jmvcore::composeTerms(
                    listOfComponents = explanatory_variable_names
                )

                # CHECKPOINT: Before running finalfit - which can be computationally intensive
                private$.checkpoint()

                fit_standard_model <- function() {
                    tryCatch({
                        # cont_cut = 0 is load-bearing, and .quietly() keeps
                        # third-party chatter out of the results pane.
                        #
                        # finalfit's default is cont_cut = 5: it runs
                        #   select(contains(explanatory)) %>% summarise_if(is.numeric, n_distinct)
                        #     %>% keep(~ .x < cont_cut) %>% mutate_at(as.factor)
                        # on its OWN copy of the data and then fits the model on the
                        # mutated frame. A numeric score with fewer than 5 distinct
                        # values (Grade 1/2/3, Gleason group, budding tier) was
                        # therefore reported here as a set of level-wise odds ratios,
                        # while .fitFirthModel() (logistf) and .prepareRmsNomogram()
                        # (rms::lrm) fitted the SAME column linearly. Ticking the
                        # Firth checkbox silently respecified the model rather than
                        # only changing the estimator, and the nomogram described a
                        # different model from the table printed above it.
                        # cont_cut = 0 disables the rewrite so every path fits what
                        # the analyst actually selected. Same fix, same reason, as
                        # R/survivalcont.b.R:2041 and R/multisurvival.b.R:6940.
                        #
                        # .quietly() suppresses profile-likelihood progress messages,
                        # which jamovi otherwise prints in Analysis Notes. It muffles
                        # only deprecation-flavoured WARNINGS, so the substantive
                        # "glm.fit: fitted probabilities numerically 0 or 1 occurred"
                        # separation warning still reaches the user.
                        # Profile-likelihood CIs (= confint(glm)); when profiling
                        # fails (typically separation) fall back to Wald CIs and
                        # record that, so the table note can say which was used.
                        # keep_fit_id = TRUE gives each row its model term, which
                        # lets the forest plot drop exactly the rows the table
                        # marks "not estimable"; the column is removed below.
                        # finalfit prints attr(col, "label") where a column still has one
                        # and the cleaned name where it does not, then blanks a label that
                        # repeats the row above. Labels survive on some columns only, so
                        # `Age` (cleaned "age", label lost) followed by `age` (cleaned
                        # "age_2", label "age") printed one "age" and an empty cell. Give
                        # finalfit the cleaned names alone: they are unique, and
                        # .restoreOriginalNamesInTable() maps each back.
                        ff_data <- mydata
                        for (v in names(ff_data)) attr(ff_data[[v]], "label") <- NULL
                        ff_res <- tryCatch(
                            list(
                                df = .quietly(finalfit::finalfit(
                                    .data = ff_data,
                                    dependent = formulaDependent,
                                    explanatory = formulaExplanatory,
                                    metrics = FALSE,
                                    cont_cut = 0,
                                    keep_fit_id = TRUE
                                )),
                                ci_type = "profile"
                            ),
                            error = function(e_prof) {
                                list(
                                    df = .quietly(finalfit::finalfit(
                                        .data = ff_data,
                                        dependent = formulaDependent,
                                        explanatory = formulaExplanatory,
                                        metrics = FALSE,
                                        cont_cut = 0,
                                        confint_type = "default",
                                        keep_fit_id = TRUE
                                    )),
                                    ci_type = "default"
                                )
                            }
                        )
                        ci_type <- ff_res$ci_type
                        df_out <- ff_res$df
                        fit_ids <- as.character(df_out$fit_id)
                        df_out <- df_out[, setdiff(names(df_out), c("fit_id", "index")), drop = FALSE]

                        glm_fit <- .quietly(finalfit::glmmulti(
                            .data = mydata,
                            dependent = formulaDependent,
                            explanatory = formulaExplanatory
                        ))
                        aic_val <- round(glm_fit$aic, 1)
                        # A higher fitted probability always predicts the selected event.
                        # Median-based ROC direction can otherwise reverse this ranking.
                        auc_val <- tryCatch(
                            round(as.numeric(pROC::roc(glm_fit$y, glm_fit$fitted.values,
                                levels = c(0, 1), direction = "<", quiet = TRUE)$auc), 3),
                            error = function(e) NA_real_
                        )
                        # Judged per fit: the univariable column comes from its own
                        # one-predictor models, and a term separated there is not
                        # always the term separated in the multivariable model.
                        uni_fits <- lapply(explanatory_variable_names, function(v)
                            .quietly(finalfit::glmmulti(
                                .data = mydata, dependent = formulaDependent,
                                explanatory = jmvcore::composeTerm(v))))
                        separated <- list(
                            "OR (multivariable)" = private$.separatedTerms(glm_fit),
                            "OR (univariable)" = unlist(lapply(uni_fits, private$.separatedTerms)))
                        # finalfit rounds tiny limits to 0.00. Retrieve unrounded limits
                        # only for ambiguous cells, using the same CI method as the table.
                        refine_intervals <- function(cells, fits) {
                            candidates <- which(grepl("(^|[(])0[.]00[ -]", cells))
                            if (!length(candidates)) return(cells)
                            for (fit in fits) {
                                ids <- names(stats::coef(fit))
                                if (!any(ids %in% fit_ids[candidates])) next
                                raw <- .quietly(finalfit::fit2df(
                                    fit, condense = FALSE, confint_type = ci_type))
                                for (i in candidates) {
                                    hit <- which(raw$explanatory == fit_ids[i])
                                    if (length(hit) != 1L) next
                                    cells[i] <- paste0(
                                        .ratioInterval(raw$OR[hit], raw$L95[hit], raw$U95[hit]),
                                        sub("^[^,]+", "", cells[i]))
                                }
                            }
                            cells
                        }
                        df_out[["OR (multivariable)"]] <- refine_intervals(
                            df_out[["OR (multivariable)"]], list(glm_fit))
                        df_out[["OR (univariable)"]] <- refine_intervals(
                            df_out[["OR (univariable)"]], uni_fits)
                        hl_txt <- if (length(separated[["OR (multivariable)"]]) > 0)
                            .("not applicable (separation)")
                        else
                            private$.hosmerLemeshow(glm_fit$y, glm_fit$fitted,
                                                    nrow(unique(stats::model.matrix(glm_fit))) <= glm_fit$rank)
                        coef_table <- stats::coef(summary(glm_fit))
                        scale_notes <- private$.perSdNotes(
                            rownames(coef_table),
                            coef_table[, 1L],
                            coef_table[, 1L] - stats::qnorm(0.975) * coef_table[, 2L],
                            coef_table[, 1L] + stats::qnorm(0.975) * coef_table[, 2L],
                            setdiff(explanatory_variable_names, separated[["OR (multivariable)"]]),
                            mydata, all_labels)
                        # as.character(): the numbers print exactly as paste0() printed them.
                        metrics_out <- as.data.frame(
                            .fmt(
                                .("Number in dataframe = {ndf}, Number in model = {nmodel}, Missing = {nmissing}, AIC = {aic}, C-statistic (in-sample) = {cstat}, H&L = {hl}"),
                                ndf = as.character(n_dataframe),
                                nmodel = as.character(nrow(mydata)),
                                nmissing = as.character(n_dataframe - nrow(mydata)),
                                aic = as.character(aic_val),
                                cstat = if (is.na(auc_val)) .("not available") else as.character(auc_val),
                                hl = hl_txt
                            ),
                            stringsAsFactors = FALSE
                        )
                        names(metrics_out) <- NULL
                        class(metrics_out) <- c("data.frame.ff", class(metrics_out))
                        list(df_out, metrics_out, fit_ids, ci_type,
                             separated = separated, scale_notes = scale_notes)
                    },
                        error = function(e) {
                            message <- .fmt(
                                .("Standard logistic regression could not be fitted: {message}. Review outcome coding, predictor variation, sparse categories, and separation; consider Firth penalized regression when appropriate."),
                                message = conditionMessage(e)
                            )
                            private$.addNotice(jmvcore::NoticeType$ERROR, message)
                            jmvcore::reject(message)
                        }
                    )
                }

                # Use Firth penalized logistic regression if requested and package is available
            private$.publishOddsFit(is_empty_level, mydata, values, all_labels, dependent_variable_name_from_label, warn_msg, explanatory_variable_names, v, diagnostic_source, n_dataframe, formulaDependent, formulaExplanatory, fit_standard_model, ci_type, separated, scale_notes, message)
        },

        .publishOddsFit = function(is_empty_level, mydata, values, all_labels, dependent_variable_name_from_label, warn_msg, explanatory_variable_names, v, diagnostic_source, n_dataframe, formulaDependent, formulaExplanatory, fit_standard_model, ci_type, separated, scale_notes, message) {
                if (isTRUE(self$options$usePenalized)) {
                    if (requireNamespace("logistf", quietly = TRUE)) {
                        private$.checkpoint()
                        # Use our custom Firth implementation that mimics finalfit structure
                        tOdds <- private$.fitFirthModel(
                            .data = mydata,
                            dependent = dependent_variable_name_from_label,
                            explanatory = explanatory_variable_names,
                            n_missing = n_dataframe - nrow(mydata),
                            all_labels = all_labels
                        )
                        
                        private$.addNotice(jmvcore::NoticeType$INFO,
                            .("Firth penalized likelihood logistic regression used to reduce bias and handle potential separation."))
                    } else {
                        private$.addNotice(jmvcore::NoticeType$STRONG_WARNING,
                            .("The 'logistf' package is required for Firth penalized regression but is not installed. Falling back to standard logistic regression."))
                        
                        tOdds <- fit_standard_model()
                    }
                } else {
                    tOdds <- fit_standard_model()
                }
                
                # Restore original variable names in the finalfit output table
                if (!is.null(tOdds[[1]]) && nrow(tOdds[[1]]) > 0) {
                    tOdds[[1]] <- private$.restoreOriginalNamesInTable(tOdds[[1]], all_labels)
                }

                # Replace odds ratios that the fit could not actually identify.
                # See .separatedTerms(): under separation glm returns an arbitrary
                # coefficient, and printing exp() of it states an odds ratio of
                # ~1e23, or 0.69 (p = 0.997), as fact. A Firth fit has no
                # `separated` element: its estimate is finite.
                nonest <- private$.markNonEstimableOR(
                    tOdds[[1]], tOdds[[3]], tOdds$separated, tOdds$tiny)
                tOdds[[1]] <- nonest$table
                if (length(nonest$flagged) > 0) {
                    private$.addNotice(
                        jmvcore::NoticeType$STRONG_WARNING,
                        .fmt(
                            .("The odds ratio could not be estimated for: {variables}. The data separate the outcome on these terms, alone or jointly, so the maximum-likelihood estimate does not exist and the fit only stops at an arbitrary value. The cell is shown as 'not estimable': this is neither a large odds ratio nor evidence of no association. Enable Firth penalized logistic regression to obtain a finite estimate, or combine sparse categories. Terms whose multivariable odds ratio is not estimable are omitted from the forest plot."),
                            variables = paste(nonest$flagged, collapse = ", ")
                        )
                    )
                }
                if (length(nonest$extreme) > 0) {
                    extreme_msg <- if (isTRUE(self$options$usePenalized)) {
                        .fmt(
                            .("The Firth odds ratio for {variables} could not be printed: its value or a confidence limit is too extreme, or a confidence limit could not be computed. Check convergence and rescale extreme predictors before interpreting."),
                            variables = paste(nonest$extreme, collapse = ", ")
                        )
                    } else {
                        .fmt(
                            .("The odds ratio for {variables} exists but cannot be printed: its value or a confidence limit is too extreme, or a confidence limit could not be computed. This is not separation. Rescale the variable to read it in the table."),
                            variables = paste(nonest$extreme, collapse = ", ")
                        )
                    }
                    private$.addNotice(jmvcore::NoticeType$WARNING, extreme_msg)
                }
                for (note in tOdds$scale_notes) {
                    private$.addNotice(jmvcore::NoticeType$INFO, note)
                }

                # Rows of the multivariable column marked "not estimable" are
                # dropped from the forest plot (finalfit::or_plot refits the
                # same unpenalized model and would draw an OR of ~1e30 on an
                # axis to 1e+118, flattening every estimable row). So are rows too
                # extreme to print: the plot's text column would print them anyway.
                mv_rows <- unlist(nonest$rows[names(nonest$rows) == "OR (multivariable)"])
                excluded_fit_ids <- tOdds[[3]][c(mv_rows, nonest$rows$extreme)]
                row_labels <- function(rows) {
                    lvl <- as.character(tOdds[[1]][[2]])[rows]
                    ifelse(
                        is.na(lvl) | !nzchar(lvl) | lvl %in% c("Mean (SD)", "Median (IQR)"),
                        nonest$var_col[rows],
                        paste0(nonest$var_col[rows], " (", lvl, ")"))
                }
                excluded_labels <- if (length(mv_rows) > 0) row_labels(mv_rows) else character(0)
                extreme_labels <- if (length(nonest$rows$extreme) > 0) row_labels(nonest$rows$extreme) else character(0)

                # Name the interval and p-value methods actually used in this run.
                ci_type <- if (length(tOdds) >= 4L) tOdds[[4]] else NULL
                ci_note <- paste(if (is.null(ci_type)) {
                    .("Confidence intervals: profile penalized likelihood. P-values: penalized likelihood-ratio test.")
                } else if (identical(ci_type, "default")) {
                    .("Confidence intervals: Wald (profile-likelihood intervals could not be computed for this model). P-values: Wald test.")
                } else {
                    .("Confidence intervals: profile likelihood. P-values: Wald test.")
                }, .fmt(
                    .("Univariable and multivariable columns use the same {n} complete cases."),
                    n = nrow(mydata)))
                if (length(nonest$flagged) > 0) {
                    ci_note <- paste(ci_note, .("Not estimable: the data separate the outcome, so no finite odds ratio exists."))
                }


                # Main analysis execution starts here

                text2 <- paste0(
                    "<br><b>", .("Model Metrics:"), "</b> ",
                    paste(htmltools::htmlEscape(unlist(tOdds[[2]])), collapse = " "),
                    "<br>"
                )


                private$.setOddsPanel("text2", text2)

                .populateSurvivalTable(self$results$fittedTable, tOdds[[1]])
                self$results$fittedTable$setVisible(self$results$fittedTable$rowCount > 0L)
                private$.setOddsPanel("text", paste0(
                    "<p><small>", htmltools::htmlEscape(ci_note), "</small></p>"))

                ## plot Data ----
                # Save variable/term metadata only. The renderer reads the dataset
                # through requiresData and reconstructs the same model frame.
                plotData <- list(
                    "stateVersion" = 2L,
                    "formulaDependent" = formulaDependent,
                    "formulaExplanatory" = formulaExplanatory,
                    "originalNames" = all_labels,
                    "originalOutcomeName" = self$options$outcome,
                    "originalExplanatoryNames" = self$options$explanatory,
                    "excludedFitIds" = excluded_fit_ids,
                    "excludedLabels" = excluded_labels,
                    "extremeLabels" = extreme_labels,
                    "confintType" = ci_type
                )

                # The penalized forest plot is verified here, in .run(), not in
                # .plot(): the results tree is committed after .run(), and
                # renderers re-run on every resize and on .omv reopen while
                # .resetNotices() fires only in .run() -- so a notice written from
                # a renderer is both unreliably propagated and duplicated once per
                # render.
                # ponytail: this fits the penalized model once more than strictly
                # necessary (the renderer refits it to draw); cache the grob if the
                # second fit ever shows up in a profile.
            private$.publishOddsDiagnostics(is_empty_level, mydata, all_labels, dependent_variable_name_from_label, warn_msg, explanatory_variable_names, v, diagnostic_source, formulaDependent, formulaExplanatory, separated, message, nonest, plotData)
        },

        .publishOddsDiagnostics = function(is_empty_level, mydata, all_labels, dependent_variable_name_from_label, warn_msg, explanatory_variable_names, v, diagnostic_source, formulaDependent, formulaExplanatory, separated, message, nonest, plotData) {
                if (isTRUE(self$options$usePenalized) &&
                    requireNamespace("logistf", quietly = TRUE)) {
                    private$.checkpoint()
                    firth_plot <- private$.firthOrPlot(
                            .data         = mydata,
                            dependent     = formulaDependent,
                            explanatory   = formulaExplanatory,
                            outcome_label = self$options$outcome,
                            all_labels    = all_labels)
                    # A failure is not a statement about the data: say it failed, and why.
                    if (inherits(firth_plot, "error")) {
                        private$.addNotice(jmvcore::NoticeType$WARNING, .fmt(
                            .("The penalized (Firth) forest plot could not be drawn: {message}"),
                            message = conditionMessage(firth_plot)))
                    } else if (is.null(firth_plot)) {
                        private$.addNotice(jmvcore::NoticeType$WARNING,
                            .("The penalized (Firth) forest plot has no finite, printable odds ratios to display and is withheld. Check the odds ratio table and convergence warnings above."))
                    }
                }

                # library-audit 2026-11-20 jsurvival [LOW] REJECTED: this state holds names and labels
                #   only (stateVersion 2); the rows were removed on 2026-10-30 (guide section 17)
                image <- self$results$plot
                image$setState(plotData)
                image$setVisible(TRUE)




                if (self$options$showNomogram) {
                    private$.checkpoint()

                    # A failed diagnostic comparison supersedes the initial
                    # selection prompt in both the table and the text panel.
                    diagnostic_failure <- function(msg) {
                        self$results$diagnosticContingency$setNote("pending", .rocLabel(msg))
                        private$.setOddsPanel("diagnosticMetrics",
                            paste0("<p>", htmltools::htmlEscape(msg), "</p>"))
                    }

                    # Select predictor for diagnostic metrics
                    diagnostic_predictor <- NULL
                    diagnostic_predictor_original_name <- NULL
                    diagnostics_ok <- TRUE

                    # Check if user explicitly selected a diagnostic predictor
                    if (!is.null(self$options$diagnosticPredictor)) {
                        diagnostic_predictor <- names(all_labels)[match(self$options$diagnosticPredictor, all_labels)]
                        diagnostic_predictor_original_name <- self$options$diagnosticPredictor

                        if (length(diagnostic_predictor) > 1) {
                            warn_msg <- .fmt(
                                .("Diagnostic predictor label matches multiple variables; using '{variable}'."),
                                variable = diagnostic_predictor_original_name)
                            private$.addNotice(jmvcore::NoticeType$WARNING, warn_msg)
                            diagnostic_predictor <- diagnostic_predictor[1]
                        }

                        # Check if selected predictor is in explanatory variables
                        if (identical(diagnostic_predictor_original_name, self$options$outcome)) {
                            # A comparison against itself can look perfect or inverted
                            # depending on level order. Keep the independent model.
                            msg <- .("Choose a diagnostic predictor different from the outcome. Diagnostic accuracy cannot be assessed by comparing a variable with itself.")
                            private$.addNotice(jmvcore::NoticeType$WARNING, msg)
                            diagnostic_failure(msg)
                            diagnostics_ok <- FALSE
                        } else if (diagnostic_predictor_original_name %in% self$options$explanatory) {
                            private$.addNotice(jmvcore::NoticeType$INFO,
                                .fmt(
                                    .("Using '{variable}' (from model) for diagnostic metrics (sensitivity, specificity, likelihood ratios)."),
                                    variable = diagnostic_predictor_original_name))
                        } else {
                            private$.addNotice(jmvcore::NoticeType$INFO,
                                .fmt(
                                    .("Using '{variable}' for diagnostic metrics. Note: This variable is NOT in the logistic regression model. Diagnostic metrics are calculated independently of the odds ratio model."),
                                    variable = diagnostic_predictor_original_name))
                        }
                    }

                    # Default to first explanatory variable if not specified
                    if (is.null(diagnostic_predictor) && length(explanatory_variable_names) > 0) {
                        diagnostic_predictor <- explanatory_variable_names[1]
                        # Not self$options$explanatory[1]: entries that failed to map
                        # are dropped from explanatory_variable_names above without
                        # being dropped from self$options$explanatory, so position 1
                        # is not guaranteed to be the same variable in both.
                        diagnostic_predictor_original_name <- private$.originalNames(
                            diagnostic_predictor, all_labels)

                        if (length(explanatory_variable_names) > 1) {
                            private$.addNotice(jmvcore::NoticeType$INFO,
                                .fmt(
                                    .("Using '{variable}' (first explanatory variable) for diagnostic metrics. To use a different variable, specify it in the 'Diagnostic Predictor' box."),
                                    variable = diagnostic_predictor_original_name))
                        } else {
                            private$.addNotice(jmvcore::NoticeType$INFO,
                                .fmt(
                                    .("Using '{variable}' for diagnostic metrics (sensitivity, specificity, likelihood ratios)."),
                                    variable = diagnostic_predictor_original_name))
                        }
                    }

                    # Ensure diagnostic predictor is available
                    if (is.null(diagnostic_predictor) ||
                        !(diagnostic_predictor %in% names(diagnostic_source))) {
                        private$.addNotice(jmvcore::NoticeType$WARNING,
                            .("No diagnostic predictor is available. Diagnostic metrics were skipped; the prediction nomogram can still be generated from the regression model."))
                        diagnostic_failure(.("Diagnostic metrics were not calculated because no diagnostic predictor was available."))
                        diagnostics_ok <- FALSE
                    }

                    if (diagnostics_ok) {
                        # A numeric with two distinct values (0/1 marker) is a
                        # binary test, not a continuous one; factor() below
                        # turns it into a two-level 2x2 margin.
                        .dp_vals <- diagnostic_source[[diagnostic_predictor]]
                        pred_is_continuous <- is.numeric(.dp_vals) &&
                            length(unique(.dp_vals[!is.na(.dp_vals)])) > 2L
                        diagnostic_data <- diagnostic_source[, c(
                            dependent_variable_name_from_label,
                            diagnostic_predictor
                        ), drop = FALSE]
                        diagnostic_data <- jmvcore::naOmit(diagnostic_data)

                        diagnostic_data[[dependent_variable_name_from_label]] <- droplevels(factor(
                            diagnostic_data[[dependent_variable_name_from_label]]
                        ))
                        diagnostic_data[[diagnostic_predictor]] <- droplevels(factor(
                            diagnostic_data[[diagnostic_predictor]]
                        ))

                        diagnostic_levels <- nlevels(diagnostic_data[[diagnostic_predictor]])
                        outcome_levels_n <- nlevels(diagnostic_data[[dependent_variable_name_from_label]])
                        if (nrow(diagnostic_data) == 0 || pred_is_continuous ||
                            diagnostic_levels < 2 || outcome_levels_n != 2) {
                            private$.addNotice(jmvcore::NoticeType$WARNING,
                                .fmt(
                                    .("Diagnostic metrics for '{variable}' require paired complete observations with at least two observed categorical predictor levels and two observed outcome levels. The prediction nomogram is unaffected."),
                                    variable = diagnostic_predictor_original_name))
                            diagnostic_failure(.("Diagnostic metrics were not calculated because a valid paired 2\u00d72 table could not be formed."))
                            diagnostics_ok <- FALSE
                        }
                    }

                    # Both the positive and negative predictor levels must be explicitly
                    # selected: a wrong guess swaps sensitivity with 1 - specificity or
                    # pools unselected categories into negative. An empty box (allowNone
                    # sends NULL) leaves the diagnostic metrics waiting while the model
                    # and nomogram still run.
                    predictor_level <- self$options$predictorLevel
                    predictor_neg_level <- self$options$predictorNegativeLevel
                    if (diagnostics_ok &&
                        (is_empty_level(predictor_level) || is_empty_level(predictor_neg_level))) {
                        level_counts <- table(diagnostic_data[[diagnostic_predictor]])
                        pending_msg <- .fmt(
                            .("Diagnostic metrics are waiting for the Predictor Positive Level and Predictor Negative Level. Choose which levels of '{variable}' represent the positive and negative test results. Observed levels: {levels}. The logistic model, odds ratios, forest plot and nomogram are not affected."),
                            variable = diagnostic_predictor_original_name,
                            levels = paste(sprintf("%s (n = %d)", names(level_counts), as.integer(level_counts)), collapse = ", "))
                        # The LevelSelector is bound to the Diagnostic Predictor
                        # box, so it lists no levels until that box is filled.
                        if (is.null(self$options$diagnosticPredictor)) {
                            pending_msg <- paste(pending_msg, .fmt(
                                .("To choose a level, first put '{variable}' in the Diagnostic Predictor box."),
                                variable = diagnostic_predictor_original_name))
                        }
                        private$.addNotice(jmvcore::NoticeType$INFO, pending_msg)
                        private$.setOddsPanel("diagnosticMetrics", paste0(
                            "<p>", htmltools::htmlEscape(pending_msg), "</p>"
                        ))
                        diagnostics_ok <- FALSE
                    }

                    if (diagnostics_ok) {
                        obs_pred_levels <- levels(diagnostic_data[[diagnostic_predictor]])
                        if (!(predictor_level %in% obs_pred_levels)) {
                            err_msg <- .fmt(
                                .("The selected positive predictor level '{level}' is not present among paired complete observations. Available levels: {levels}."),
                                level = predictor_level,
                                levels = paste(obs_pred_levels, collapse = ", ")
                            )
                            private$.addNotice(jmvcore::NoticeType$WARNING, err_msg)
                            diagnostic_failure(err_msg)
                            diagnostics_ok <- FALSE
                        } else if (!(predictor_neg_level %in% obs_pred_levels)) {
                            err_msg <- .fmt(
                                .("The selected negative predictor level '{level}' is not present among paired complete observations. Available levels: {levels}."),
                                level = predictor_neg_level,
                                levels = paste(obs_pred_levels, collapse = ", ")
                            )
                            private$.addNotice(jmvcore::NoticeType$WARNING, err_msg)
                            diagnostic_failure(err_msg)
                            diagnostics_ok <- FALSE
                        } else if (identical(as.character(predictor_level), as.character(predictor_neg_level))) {
                            err_msg <- .fmt(
                                .("Predictor positive and negative levels for '{variable}' must be different (both set to '{level}')."),
                                variable = diagnostic_predictor_original_name,
                                level = predictor_level
                            )
                            private$.addNotice(jmvcore::NoticeType$WARNING, err_msg)
                            diagnostic_failure(err_msg)
                            diagnostics_ok <- FALSE
                        } else {
                            extra_pred_levels <- setdiff(obs_pred_levels, c(predictor_level, predictor_neg_level))
                            if (length(extra_pred_levels) > 0) {
                                keep_pred <- as.character(diagnostic_data[[diagnostic_predictor]]) %in%
                                    c(predictor_level, predictor_neg_level)
                                n_excl_pred <- sum(!keep_pred)
                                diagnostic_data <- diagnostic_data[keep_pred, , drop = FALSE]
                                private$.addNotice(jmvcore::NoticeType$WARNING,
                                    .fmt(
                                        .("Diagnostic predictor '{variable}' has {n} observed levels ({allLevels}). Excluded {nExcl} observation(s) with unselected predictor level(s) ({excluded}) from the 2x2 diagnostic table so only '{pos}' (+) vs '{neg}' (-) are compared."),
                                        variable = diagnostic_predictor_original_name,
                                        n = length(obs_pred_levels),
                                        allLevels = paste(obs_pred_levels, collapse = ", "),
                                        nExcl = n_excl_pred,
                                        excluded = paste(extra_pred_levels, collapse = ", "),
                                        pos = predictor_level,
                                        neg = predictor_neg_level
                                    ))
                            }
                            diagnostic_data[[diagnostic_predictor]] <- factor(
                                as.character(diagnostic_data[[diagnostic_predictor]]),
                                levels = c(predictor_neg_level, predictor_level)
                            )
                            diagnostic_data[[dependent_variable_name_from_label]] <- droplevels(factor(
                                diagnostic_data[[dependent_variable_name_from_label]]
                            ))
                            if (nrow(diagnostic_data) == 0 ||
                                nlevels(diagnostic_data[[dependent_variable_name_from_label]]) != 2) {
                                private$.addNotice(jmvcore::NoticeType$WARNING,
                                    .fmt(
                                        .("Diagnostic metrics for '{variable}' require both outcome levels to be present among the selected positive and negative predictor levels. The prediction nomogram is unaffected."),
                                        variable = diagnostic_predictor_original_name))
                                diagnostic_failure(.("Diagnostic metrics were not calculated because a valid paired 2\u00d72 table could not be formed."))
                                diagnostics_ok <- FALSE
                            }
                        }
                    }

                    if (diagnostics_ok) {
                        # Calculate likelihood ratios with support for specified predictor levels
                        lr_results <- private$.calculateLikelihoodRatios(
                            diagnostic_data,
                            dependent_variable_name_from_label,
                            diagnostic_predictor,
                            self$options$outcomeLevel,
                            self$options$predictorLevel,
                            self$options$outcomeNegativeLevel,
                            self$options$predictorNegativeLevel
                        )
                    
                        # A diagnostic configuration error should not discard a
                        # successfully fitted regression model or prediction nomogram.
                        if (!is.null(lr_results$error) && lr_results$error) {
                            private$.addNotice(jmvcore::NoticeType$WARNING, lr_results$message)
                            diagnostic_failure(lr_results$message)
                            diagnostics_ok <- FALSE
                        }
                    }

                    if (diagnostics_ok) {
                    # Create diagnostic metrics text with explanatory information
                    # Using paste0() for reliability (glue had template issues)

                    # Get predictor level warning if present
                    predictor_warning <- if (!is.null(lr_results$predictor_level_warning)) lr_results$predictor_level_warning else ""

                    # Get statistical warnings and recommendations if present
                    statistical_warnings <- if (!is.null(lr_results$statistical_warnings) && lr_results$statistical_warnings != "") lr_results$statistical_warnings else ""
                    statistical_recommendations <- if (!is.null(lr_results$statistical_recommendations) && lr_results$statistical_recommendations != "") lr_results$statistical_recommendations else ""

                    # Get contingency table details
                    cont_table <- lr_results$contingency_table
                    predictor_levels <- rownames(cont_table)
                    outcome_levels <- colnames(cont_table)

                    # Format diagnostic metrics, rendering undefined (NA) values
                    # explicitly rather than as a misleading 0% or numeric. LRs
                    # derived from an undefined metric are also shown as undefined.
                    # A point estimate on its own overstates what a small 2x2
                    # supports, so each metric carries its interval; when the
                    # interval is not computable the text says so rather than
                    # leaving a blank that reads as certainty.
                    lr_ci <- lr_results$ci
                    ci_pct <- function(key) {
                        v <- if (is.null(lr_ci)) NULL else lr_ci[[key]]
                        if (is.null(v) || length(v) != 2 || anyNA(v)) return("")
                        sprintf(" (95%% CI %.1f-%.1f%%)", v[1] * 100, v[2] * 100)
                    }
                    ci_num <- function(key) {
                        v <- if (is.null(lr_ci)) NULL else lr_ci[[key]]
                        if (length(v) != 2L || any(!is.finite(v)))
                            return(paste0(" (", .("95% CI not estimable"), ")"))
                        sprintf(" (95%% CI %.2f-%.2f)", v[1], v[2])
                    }

                    sens_txt <- if (is.na(lr_results$sensitivity)) .("undefined (no positive cases)") else paste0(sprintf("%.1f%%", lr_results$sensitivity * 100), ci_pct("sensitivity"))
                    spec_txt <- if (is.na(lr_results$specificity)) .("undefined (no negative cases)") else paste0(sprintf("%.1f%%", lr_results$specificity * 100), ci_pct("specificity"))
                    # Inf is a real (diverging) value, not a missing one, so it
                    # needs its own wording -- previously only is.na was caught
                    # and "Inf" was printed verbatim.
                    fmt_lr <- function(v, infinite_txt) {
                        if (is.null(v) || length(v) == 0 || is.na(v)) .("undefined (no informative cells)")
                        else if (is.infinite(v)) infinite_txt
                        else sprintf("%.2f", v)
                    }
                    plr_txt  <- paste0(fmt_lr(lr_results$positive_lr, .("infinite (no false positives)")), ci_num("positive_lr"))
                    nlr_txt  <- paste0(fmt_lr(lr_results$negative_lr, .("infinite (no true negatives)")), ci_num("negative_lr"))

                    # Build full metrics text with all features
                    metrics_text <- paste0(
                        "<br>",
                        predictor_warning,

                        "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 15px; border-radius: 8px; margin: 10px 0; color: inherit;'>",
                        "<b>", .("Diagnostic Metrics:"), "</b><br>",
                        .fmt(.("Sensitivity: {value}"), value = sens_txt), "<br>",
                        .fmt(.("Specificity: {value}"), value = spec_txt), "<br>",
                        .fmt(.("Positive LR: {value}"), value = plr_txt), "<br>",
                        .fmt(.("Negative LR: {value}"), value = nlr_txt), "<br>",
                        "<small style='opacity: 0.75; color: inherit;'>", .("Unadjusted 2\u00d72 estimates. Clopper-Pearson exact intervals for sensitivity and specificity; log method (Simel et al. 1991) for the likelihood ratios. Computed as in epiR::epi.tests() with its default settings."), "</small>",
                        "</div>",

                        statistical_warnings,
                        statistical_recommendations,

                        "<div style='background-color: rgba(33, 159, 43, 0.1); padding: 15px; border-radius: 8px; margin: 10px 0; color: inherit;'>",
                        "<b> ", .("Important: Please Verify These Interpretations"), "</b><br>",
                        "<small>",
                        "<b>", .("Positive outcome level:"), "</b> '", htmltools::htmlEscape(lr_results$positive_outcome_used), "' ",
                        "<span style='opacity: 0.75; color: inherit;'>(", htmltools::htmlEscape(lr_results$outcome_determination_method), ")</span><br>",
                        "<b>", .("Negative outcome level:"), "</b> '", htmltools::htmlEscape(lr_results$negative_outcome_used), "' ",
                        "<span style='opacity: 0.75; color: inherit;'>(", htmltools::htmlEscape(lr_results$outcome_determination_method), ")</span><br>",
                        "<b>", .("Positive predictor level:"), "</b> '", htmltools::htmlEscape(lr_results$positive_predictor_used), "' ",
                        "<span style='opacity: 0.75; color: inherit;'>(", htmltools::htmlEscape(lr_results$predictor_determination_method), ")</span><br>",
                        "<b>", .("Negative predictor level:"), "</b> '", htmltools::htmlEscape(lr_results$negative_predictor_used), "' ",
                        "<span style='opacity: 0.75; color: inherit;'>(", htmltools::htmlEscape(lr_results$predictor_determination_method), ")</span><br><br>",

                        "<b> ", .("Contingency Table:"), "</b><br>",
                        private$.formatContingencyGuide(outcome_levels, predictor_levels, cont_table),
                        .fmt(
                            .("TP: {tp}, FP: {fp}, FN: {fn}, TN: {tn}"),
                            tp = lr_results$tp, fp = lr_results$fp,
                            fn = lr_results$fn, tn = lr_results$tn), "<br>",
                        "<span style='opacity: 0.75; color: inherit;'>",
                        .fmt(
                            .("Based on {n} observations with both the outcome and this predictor recorded; the regression model above uses {nmodel} rows. The two sets need not be the same patients."),
                            n = sum(cont_table), nmodel = nrow(mydata)),
                        "</span><br><br>",

                        "<b> ", .("How to Use:"), "</b><br>",
                        "1. ", .("Check that the positive and negative outcome and predictor levels are correct for your study"), "<br>",
                        "2. ", .("If incorrect, use the 'Positive Level', 'Negative Level', 'Predictor Positive Level', and 'Predictor Negative Level' dropdowns to specify the correct levels"), "<br>",
                        "3. ", .("These unadjusted diagnostic metrics depend on these interpretations being correct"), "<br>",
                        "4. ", .("Different languages/coding may require manual specification"),
                        "</small>",
                        "</div>",
                        "<br>"
                    )

                        private$.setOddsPanel("diagnosticMetrics", metrics_text)
                    }

                    private$.checkpoint()

                    # rms::nomogram represents an ordinary maximum-likelihood
                    # lrm model. Do not display it beside Firth estimates because
                    # that would silently present two different fitted models, and
                    # do not display it when standard MLE estimates are flagged as
                    # non-estimable due to complete or quasi-complete separation.
                    if (isTRUE(self$options$usePenalized)) {
                        private$.setOddsPanel("nomogram",
                            paste0(
                                "<p><strong>", .("Prediction nomogram not generated."), "</strong> ",
                                .("The odds-ratio model uses Firth penalized likelihood, whereas the available nomogram implementation uses ordinary maximum-likelihood logistic regression."),
                                "</p>"
                            )
                        )
                        private$.addNotice(jmvcore::NoticeType$WARNING,
                            .("The prediction nomogram was not generated because Firth penalized regression is selected. Diagnostic metrics, when available, remain unadjusted 2x2 estimates."))
                    } else if (length(nonest$flagged) > 0) {
                        private$.setOddsPanel("nomogram",
                            paste0(
                                "<p><strong>", .("Prediction nomogram not generated."), "</strong> ",
                                .fmt(
                                    .("Maximum-likelihood odds ratios could not be estimated due to separation for: {variables}. Enable Firth penalized regression or combine sparse categories before interpreting model-based predictions."),
                                    variables = htmltools::htmlEscape(paste(nonest$flagged, collapse = ", "))
                                ),
                                "</p>"
                            )
                        )
                        private$.addNotice(jmvcore::NoticeType$WARNING,
                            .fmt(
                                .("Prediction nomogram was not generated because maximum-likelihood estimates could not be identified for separated predictor(s): {variables}."),
                                variables = paste(nonest$flagged, collapse = ", ")
                            ))
                    } else {
                        # Prepare data for the prediction nomogram.
                        nom_results <- private$.prepareRmsNomogram(
                            mydata,
                            dependent_variable_name_from_label,
                            explanatory_variable_names
                        )

                        if (!is.null(nom_results$fit)) {
                            private$.createNomogram(nom_results$fit, nom_results$dd, all_labels)
                            if (!is.null(private$.nom_object)) {
                                # library-audit 2026-09-15 jsurvival [LOW] DONE: state is the drawn
                                #   rms::nomogram object (axis scales, ~4 KB, no rows, no fit), not patient data
                                self$results$plot_nomogram$setState(list(nom = private$.nom_object))
                                self$results$plot_nomogram$setVisible(TRUE)
                            } else {
                                self$results$plot_nomogram$setState(NULL)
                            }
                        } else {
                            self$results$plot_nomogram$setState(NULL)
                            # Notices are single-line, so the multi-line
                            # troubleshooting detail returned by
                            # .prepareRmsNomogram() goes to the nomogram Html
                            # output and the notice points at it.
                            private$.addNotice(jmvcore::NoticeType$WARNING,
                                .("Prediction nomogram could not be generated due to model fitting issues; see the Nomogram panel for details. The odds ratio analysis completed successfully, and the nomogram is an unvalidated visualization whose failure does not alter the fitted odds-ratio table."))
                            nomogram_detail <- ""
                            if (!is.null(nom_results$error) && nzchar(nom_results$error)) {
                                nomogram_detail <- paste0(
                                    "<pre style='white-space: pre-wrap; margin: 0; color: inherit;'>",
                                    htmltools::htmlEscape(nom_results$error),
                                    "</pre>"
                                )
                            }
                            private$.setOddsPanel("nomogram", paste0(
                                "<div style='padding: 10px; border-left: 4px solid #f0ad4e; background-color: rgba(138, 155, 172, 0.06); color: inherit;'>",
                                paste0(
                                    "<p><strong>",
                                    .("Prediction nomogram not generated."),
                                    "</strong></p>"),
                                nomogram_detail,
                                "</div>"
                            ))
                        }
                    }
                }
                # Educational Explanations ----
            private$.finishOddsRun()
        },

        .finishOddsRun = function() {
                if (self$options$showExplanations) {
                    private$.addExplanations()
                }

                # Add completion notice for successful analysis
                private$.addNotice(jmvcore::NoticeType$INFO,
                    .("Odds ratio analysis completed; read it together with any warnings above."))


        },

        .run = function() {
            # Tables and separately rendered forests compare levels to the first
            # level. Sum contrasts can silently match the wrong numeric labels.
            withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
            private$.prepareOddsRun()
        }




        ,
        # Calculates likelihood ratios, sensitivity, and specificity for binary predictors
        # Supports user-specified positive outcome levels for international data
        # Returns diagnostic metrics including sensitivity, specificity, and likelihood ratios
        # Confidence intervals for sensitivity, specificity and the likelihood
        # ratios of a 2x2 diagnostic table.
        #
        # ---------------------------------------------------------------------
        # ADAPTED FROM epiR, with thanks.
        #   Source : epiR::epi.tests() and epiR's internal zexact(), version 2.0.95
        #   Author : Mark Stevenson and Evan Sergeant, with contributors
        #            (Cord Heuer, Telmo Nunes, Jonathon Marshall, Javier Sanchez,
        #            Ron Thornton, Jeno Reiczigel, Jim Robison-Cox,
        #            Paola Sebastiani, Peter Solymos, Kazuki Yoshida, Geoff Jones,
        #            Sarah Pirikahu, Simon Firestone, Ryan Kyle, Johann Popp,
        #            Mathew Jay, Allison Cheung, Nagendra Singanallur, Aniko Szabo,
        #            Ahmad Rabiee)
        #   Licence: GPL (>= 2) -- compatible with this package's GPL-2.
        #   URL    : https://CRAN.R-project.org/package=epiR
        #
        # WHY VENDORED RATHER THAN IMPORTED. oddsratio ships to the jsurvival
        # submodule, and it is the ONLY analysis routed there that would need
        # epiR. Adding epiR to jsurvival's Imports makes every jamovi user of a
        # survival module install a full epidemiology package for one call, and
        # _updateModules.R correctly refuses to ship an undeclared dependency.
        # Reproducing the ~15 lines of arithmetic keeps the numbers identical to
        # the sibling analyses that DO call epiR, at no dependency cost.
        #
        # The methods are epiR's defaults, matching what those siblings get when
        # they call epi.tests() without a `method` argument:
        #   * sensitivity / specificity : method = "exact", i.e. the
        #     Clopper-Pearson interval in epiR's 1 - qbeta() form (zexact).
        #     NOTE this is NOT the Wilson score interval -- epi.tests()'s default
        #     is "exact"; "wilson" is one of four non-default alternatives.
        #   * likelihood ratios : the log method (Simel et al. 1991), written in
        #     epiR's algebraically identical form.
        #
        # Cell convention matches epi.tests(matrix(c(tp,fp,fn,tn), 2, byrow=TRUE)):
        #   a = tp, b = fp, c = fn, d = tn, M1 = a + c, M0 = b + d.
        # ---------------------------------------------------------------------
        .diagnosticCIs = function(tp, fp, fn, tn, conf.level = 0.95) {
            none <- c(NA_real_, NA_real_)
            out <- list(sensitivity = none, specificity = none,
                        positive_lr = none, negative_lr = none)

            res <- tryCatch({
                z <- stats::qnorm(1 - (1 - conf.level) / 2)
                alpha2 <- 0.5 * (1 - conf.level)

                # epiR zexact(): Clopper-Pearson exact interval for a / n.
                exact_ci <- function(a, n) {
                    if (!is.finite(a) || !is.finite(n) || n <= 0) return(none)
                    lb <- if (a == 0) 1 else a
                    ub <- if (a == n) n - 1 else a
                    low <- 1 - stats::qbeta(1 - alpha2, n + 1 - a, lb)
                    upp <- 1 - stats::qbeta(alpha2, n - ub, a + 1)
                    if (a == 0) low <- 0
                    if (a == n) upp <- 1
                    c(low, upp)
                }

                M1 <- tp + fn      # actual positives
                M0 <- fp + tn      # actual negatives

                se_ci <- exact_ci(tp, M1)
                sp_ci <- exact_ci(tn, M0)

                se <- if (M1 > 0) tp / M1 else NA_real_
                sp <- if (M0 > 0) tn / M0 else NA_real_

                # Log-method intervals. The two ratios become undefined at
                # DIFFERENT boundaries, so they need separate guards -- a single
                # combined guard (se and sp both strictly inside 0..1) throws away
                # intervals that are perfectly well defined. Concretely, with
                # tp/fp/fn/tn = 20/5/0/15 the sensitivity is exactly 1, yet LR+ is
                # 4.00 (95% CI 1.87-8.55): only the specificity term contributes
                # to its standard error. Rejecting that on account of se == 1 lost
                # a real interval, which an exhaustive comparison against epiR
                # over 4156 tables surfaced.
                #
                #   LR+ = se / (1 - sp)      needs se > 0 (log) and sp < 1 (denominator)
                #   LR- = (1 - se) / sp      needs se < 1 (log) and sp > 0 (denominator)
                #
                # When se == 1 and sp == 0 together, the standard error collapses
                # to zero and the interval is the degenerate [1, 1]. That is what
                # epiR reports, so it is reproduced here for consistency; such a
                # table also has empty cells, which the assumption check flags
                # separately.
                base_ok <- is.finite(se) && is.finite(sp) && M1 > 0 && M0 > 0

                plr_ci <- none
                if (base_ok && se > 0 && sp < 1) {
                    plr <- se / (1 - sp)
                    se_log_plr <- sqrt((1 - se) / (M1 * se) + sp / (M0 * (1 - sp)))
                    plr_ci <- exp(log(plr) + c(-1, 1) * z * se_log_plr)
                }

                nlr_ci <- none
                if (base_ok && se < 1 && sp > 0) {
                    nlr <- (1 - se) / sp
                    se_log_nlr <- sqrt(se / (M1 * (1 - se)) + (1 - sp) / (M0 * sp))
                    nlr_ci <- exp(log(nlr) + c(-1, 1) * z * se_log_nlr)
                }

                list(sensitivity = se_ci, specificity = sp_ci,
                     positive_lr = plr_ci, negative_lr = nlr_ci)
            }, error = function(e) NULL)

            if (is.null(res)) return(out)
            lapply(res, function(v) {
                if (length(v) != 2 || anyNA(v) || any(!is.finite(v))) none else v
            })
        },

        .calculateLikelihoodRatios = function(data, outcome_var, predictor_var, user_positive_outcome = NULL, user_positive_predictor = NULL, user_negative_outcome = NULL, user_negative_predictor = NULL) {
            # Ensure we have factor variables
            predictor <- factor(data[[predictor_var]])
            outcome <- factor(data[[outcome_var]])
            
            # Create contingency table
            cont_table <- table(predictor, outcome)
            
            # Ensure we have a 2x2 table for binary variables
            if (nrow(cont_table) != 2 || ncol(cont_table) != 2) {
                return(list(
                    positive_lr = NA,
                    negative_lr = NA,
                    sensitivity = NA,
                    specificity = NA,
                    diagnostic_info = .("Error: Non-binary variables detected"),
                    positive_outcome_used = NA,
                    positive_predictor_used = NA
                ))
            }
            
            # Get factor levels
            predictor_levels <- levels(predictor)
            outcome_levels <- levels(outcome)
            
            # Require user to specify positive outcome level
            if (is.null(user_positive_outcome) || !user_positive_outcome %in% outcome_levels) {
                return(list(
                    error = TRUE,
                    message = .fmt(
                        .("Please select the positive outcome level. Available levels: {levels}"),
                        levels = paste(outcome_levels, collapse = ", "))
                ))
            }
            
            # Use user-specified positive and negative outcome levels
            positive_outcome_level <- user_positive_outcome
            if (!is.null(user_negative_outcome)) {
                if (!(user_negative_outcome %in% outcome_levels)) {
                    return(list(
                        error = TRUE,
                        message = .fmt(
                            .("The selected negative outcome level '{level}' is not present among paired complete observations. Available levels: {levels}."),
                            level = user_negative_outcome,
                            levels = paste(outcome_levels, collapse = ", "))
                    ))
                }
                if (identical(as.character(user_negative_outcome), as.character(positive_outcome_level))) {
                    return(list(
                        error = TRUE,
                        message = .fmt(
                            .("Outcome positive and negative levels must be different (both set to '{level}')."),
                            level = positive_outcome_level)
                    ))
                }
                negative_outcome_level <- user_negative_outcome
            } else {
                negative_outcome_level <- setdiff(outcome_levels, positive_outcome_level)[1]
            }
            positive_outcome_idx <- which(outcome_levels == positive_outcome_level)
            negative_outcome_idx <- which(outcome_levels == negative_outcome_level)
            outcome_determination_method <- .("User-specified")
            
            # Positive predictor level: always the user's choice. .run() leaves
            # the metrics waiting when it is unset and never calls this then.
            if (length(user_positive_predictor) != 1 ||
                !(user_positive_predictor %in% predictor_levels)) {
                return(list(
                    error = TRUE,
                    message = .fmt(
                        .("The selected positive predictor level '{level}' is not present among paired complete observations. Available levels: {levels}."),
                        level = user_positive_predictor,
                        levels = paste(predictor_levels, collapse = ", ")
                    )
                ))
            }

            positive_predictor_level <- user_positive_predictor
            if (!is.null(user_negative_predictor)) {
                if (!(user_negative_predictor %in% predictor_levels)) {
                    return(list(
                        error = TRUE,
                        message = .fmt(
                            .("The selected negative predictor level '{level}' is not present among paired complete observations. Available levels: {levels}."),
                            level = user_negative_predictor,
                            levels = paste(predictor_levels, collapse = ", ")
                        )
                    ))
                }
                if (identical(as.character(user_negative_predictor), as.character(positive_predictor_level))) {
                    return(list(
                        error = TRUE,
                        message = .fmt(
                            .("Predictor positive and negative levels must be different (both set to '{level}')."),
                            level = positive_predictor_level
                        )
                    ))
                }
                negative_predictor_level <- user_negative_predictor
            } else {
                negative_predictor_level <- setdiff(predictor_levels, positive_predictor_level)[1]
            }
            predictor_determination_method <- .("User-specified")
            positive_predictor_idx <- which(predictor_levels == positive_predictor_level)
            negative_predictor_idx <- which(predictor_levels == negative_predictor_level)

            predictor_level_warning <- paste0(
                "<div style='background-color: rgba(33, 163, 188, 0.21); border-left: 4px solid #0c5460; padding: 15px; margin: 10px 0; border-radius: 4px; color: inherit;'>",
                "<b>", .("Predictor Level Modeling:"), "</b><br>",
                .fmt(
                    .("The level '{level}' is treated as a positive test result as specified (negative test result: '{neg}')."),
                    level = htmltools::htmlEscape(positive_predictor_level),
                    neg = htmltools::htmlEscape(negative_predictor_level)),
                "</div>"
            )

            # Calculate 2x2 table components explicitly by positive/negative index
            tp <- cont_table[positive_predictor_idx, positive_outcome_idx]
            fp <- cont_table[positive_predictor_idx, negative_outcome_idx]
            fn <- cont_table[negative_predictor_idx, positive_outcome_idx]
            tn <- cont_table[negative_predictor_idx, negative_outcome_idx]
            
            # Check statistical assumptions and provide recommendations
            assumption_check <- private$.checkStatisticalAssumptions(cont_table)
            
            # Add assumption warnings to diagnostic info if present
            diagnostic_warnings <- ""
            if (length(assumption_check$warnings) > 0) {
                diagnostic_warnings <- paste0(
                    "<div style='background-color: rgba(255, 202, 33, 0.23); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;'>",
                    "<b>", .("Statistical Assumptions Check:"), "</b><br>",
                    paste(assumption_check$warnings, collapse = "<br>"),
                    "</div>"
                )
            }
            
            # Add recommendations if any
            recommendation_text <- ""
            if (length(assumption_check$recommendations) > 0) {
                recommendations_list <- lapply(assumption_check$recommendations, function(rec) {
                    if (is.list(rec)) {
                        paste0("\u2022 <b>", rec$test, ":</b> ",
                               .fmt(.("{reason} (Use: {code})"), reason = rec$reason, code = rec$code))
                    } else {
                        paste0("\u2022 ", rec)
                    }
                })
                
                recommendation_text <- paste0(
                    "<div style='background-color: rgba(33, 162, 64, 0.19); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;'>",
                    "<b>", .("Statistical Recommendations:"), "</b><br>",
                    paste(recommendations_list, collapse = "<br>"),
                    "</div>"
                )
            }
            
            # Calculate sensitivity and specificity.
            # These are undefined when the 2x2 table has no actual positives
            # (tp + fn == 0) or no actual negatives (tn + fp == 0). Keep them NA
            # rather than silently coercing to 0, which would masquerade as real
            # (perfect-miss) diagnostic performance.
            sensitivity <- if ((tp + fn) == 0) NA_real_ else tp / (tp + fn)  # True Positive Rate
            specificity <- if ((tn + fp) == 0) NA_real_ else tn / (tn + fp)  # True Negative Rate

            # Likelihood ratios are undefined if either component metric is undefined.
            if (is.na(sensitivity) || is.na(specificity)) {
                positive_lr <- NA_real_
                negative_lr <- NA_real_
            } else {
                # Distinguish a diverging ratio from an indeterminate one.
                #
                # The old guards short-circuited on specificity alone, so they
                # fired regardless of the numerator. That reported Inf -- i.e.
                # infinitely strong evidence -- for the two genuinely 0/0 cases:
                # LR+ when the test flagged nobody (fp == 0 and tp == 0), and
                # LR- when it missed nobody (tn == 0 and fn == 0). Those are
                # undefined, not infinite.
                positive_lr <- if (specificity == 1) {
                    if (sensitivity == 0) NA_real_ else Inf
                } else sensitivity / (1 - specificity)

                negative_lr <- if (specificity == 0) {
                    if (sensitivity == 1) NA_real_ else Inf
                } else (1 - sensitivity) / specificity
            }
            
            # Confidence intervals for the diagnostic metrics.
            #
            # These were reported as bare point estimates. A sensitivity of 63.8%
            # from 20 patients and from 2000 are not the same claim, and the panel
            # gave a clinician no way to tell them apart -- uncertainty that is
            # simply absent reads as uncertainty that is small.
            #
            # Computed by .diagnosticCIs() below, which reproduces
            # epiR::epi.tests() exactly so that these intervals agree with the
            # sibling diagnostic analyses (decision, decisioncalculator,
            # decisioncompare, decisioncombine, digitalvalidation) that call it.
            ci <- private$.diagnosticCIs(tp = tp, fp = fp, fn = fn, tn = tn)

            # Create diagnostic information
            diagnostic_info <- .fmt(.("Positive outcome level: '{posOutcome}' ({outcomeMethod})\nPositive predictor level: '{posPred}' ({predMethod})\nContingency table:\n  {pred1} \u2192 {out1}: {c11} | {out2}: {c12}\n  {pred2} \u2192 {out1}: {c21} | {out2}: {c22}\nTrue Positives: {tp}, False Positives: {fp}, False Negatives: {fn}, True Negatives: {tn}"), posOutcome = positive_outcome_level,
                    outcomeMethod = outcome_determination_method,
                    posPred = positive_predictor_level,
                    predMethod = predictor_determination_method,
                    pred1 = predictor_levels[1], out1 = outcome_levels[1], c11 = cont_table[1,1],
                    out2 = outcome_levels[2], c12 = cont_table[1,2],
                    pred2 = predictor_levels[2], c21 = cont_table[2,1], c22 = cont_table[2,2],
                    tp = tp, fp = fp, fn = fn, tn = tn)

            # Present the 2x2 positive-first, the way a diagnostic table is
            # conventionally read: test-positive on top, outcome-positive on the
            # left, so the cells ARE tp/fp/fn/tn reading left-to-right and the
            # TP/FP/FN/TN line printed beneath the table lines up with it.
            # Previously the table came out in factor-level order, so with
            # Absent/Present against Alive/Dead the true positives sat in the
            # bottom-right and the reader had to map the corners by hand.
            #
            # Safe to reorder here: tp/fp/fn/tn were already extracted by index
            # above, and .checkStatisticalAssumptions() -- which has also already
            # run -- depends only on row/column totals, the minimum expected
            # count and any(== 0), all of which are permutation-invariant.
            display_table <- cont_table[
                c(positive_predictor_idx, negative_predictor_idx),
                c(positive_outcome_idx, negative_outcome_idx),
                drop = FALSE]
            names(dimnames(display_table)) <- names(dimnames(cont_table))

            # FIX: Include predictor level warning in the return
            return(list(
                positive_lr = positive_lr,
                negative_lr = negative_lr,
                sensitivity = sensitivity,
                specificity = specificity,
                diagnostic_info = diagnostic_info,
                predictor_level_warning = predictor_level_warning,  # Add warning to return value
                statistical_warnings = diagnostic_warnings,  # Add statistical warnings
                statistical_recommendations = recommendation_text,  # Add recommendations
                ci = ci,
                positive_outcome_used = positive_outcome_level,
                negative_outcome_used = negative_outcome_level,
                positive_predictor_used = positive_predictor_level,
                negative_predictor_used = negative_predictor_level,
                outcome_determination_method = outcome_determination_method,
                predictor_determination_method = predictor_determination_method,
                contingency_table = display_table,
                tp = tp, fp = fp, fn = fn, tn = tn
            ))
        },

        # Hosmer-Lemeshow goodness of fit on deciles of fitted risk, with
        # df = (groups actually formed) - 2. With few distinct fitted values the
        # decile breaks collapse (unique()), so fewer than 10 groups form;
        # finalfit:::metrics_hoslem kept df = 8 regardless, which reported
        # "Chi-sq(8) 0.32 (p=1.000)" where the correct test is df = 1, p = 0.57
        # (ResourceSelection::hoslem.test agrees). Empty intervals are dropped.
        # A model with one parameter per covariate pattern is saturated: observed
        # equals expected in every group by construction, which would print
        # Chi-sq 0.00 (p = 1.000) as if it were evidence of good fit.
        .hosmerLemeshow = function(y, yhat, saturated) {
            na_txt <- .("not applicable (saturated / <3 risk groups)")
            qq <- unique(stats::quantile(yhat, probs = seq(0, 1, 0.1), na.rm = TRUE))
            if (saturated || length(unique(yhat)) < 3L || length(qq) < 4L) return(na_txt)
            grp <- cut(yhat, breaks = qq, include.lowest = TRUE)
            n_g <- tabulate(grp, nbins = nlevels(grp))
            obs <- tapply(y, grp, sum)[n_g > 0]
            expd <- tapply(yhat, grp, sum)[n_g > 0]
            n_g <- n_g[n_g > 0]
            hl_df <- length(n_g) - 2L
            chisq <- sum((obs - expd)^2 / expd + (obs - expd)^2 / (n_g - expd))
            if (hl_df < 1L || !is.finite(chisq)) return(na_txt)
            p <- stats::pchisq(chisq, hl_df, lower.tail = FALSE)
            .fmt(.("Chi-sq({df}) {chisq} ({p})"),
                 df = as.character(hl_df), chisq = sprintf("%.2f", chisq), p = .pValueText(p))
        },

        # Terms of one glm fit with no finite maximum-likelihood estimate (Albert &
        # Anderson 1984, Biometrika 71:1). glm stops at an arbitrary coefficient, so
        # nothing about the printed number can show this: exp() of it rounds to
        # 0.00, or reads 0.69 (p = 0.997) on a marker in large units.
        #
        # Under (quasi-)separation the likelihood is maximized at infinity: some rows
        # are fitted exactly, and the rest (the overlap) determine only part of the
        # coefficient vector. So a term is separated when its coefficient is not
        # determined by the rows the fit did not get exactly right. Standardized
        # columns keep this free of the units, and se * sd(column) > 10 is a first
        # filter. That filter is not enough alone: a strong finite slope or one large
        # outlier passes it too, and the last IRLS steps cannot be relied on because
        # glm drops near-empty columns as the weights vanish.
        # Against the Konis linear program on 1,457 random fits (4,311 terms), 2026-10-30:
        # no separated term missed. The threshold alone falsely flagged 104 of 2,384
        # identified terms; this rule 5, all in fits where glm's own estimate had
        # drifted (SE 200+ times the column's SD).
        .separatedTerms = function(fit) {
            X <- stats::model.matrix(fit)
            se <- sqrt(diag(stats::vcov(fit)))
            suspect <- names(se)[!is.na(se) & names(se) != "(Intercept)"]
            suspect <- suspect[se[suspect] * apply(X[, suspect, drop = FALSE], 2, stats::sd) > 10]
            exact <- abs(fit$y - fit$fitted.values) < 1e-6
            if (length(suspect) == 0 || !any(exact)) return(character(0))
            # Out of iterations, the rows nearest the cut have not reached 0 or 1 yet.
            if (all(exact) || !fit$converged) return(suspect)

            overlap <- cbind(1, scale(X[, -1L, drop = FALSE]))[!exact, , drop = FALSE]
            decomp <- qr(t(overlap), tol = 1e-9)
            if (decomp$rank == ncol(X)) return(character(0))
            undetermined <- qr.Q(decomp, complete = TRUE)[, -seq_len(decomp$rank), drop = FALSE]
            suspect[sqrt(rowSums(undetermined^2))[match(suspect, colnames(X))] > 1e-6]
        },

        # Numeric predictors whose per-unit interval reads the same at two decimals
        # (platelets in cells/uL: 1.00 (1.00-1.00)), or is too large to print. The
        # OR per 1 SD is what such a row can honestly say. Coefficients on the log
        # scale, so a per-unit OR past 1e308 does not lose the estimate.
        .perSdNotes = function(terms, b, lower, upper, vars, data, all_labels, method = .("Wald")) {
            vars <- Filter(function(v) is.numeric(data[[v]]) && v %in% terms, vars)
            unlist(lapply(vars, function(v) {
                i <- match(v, terms)
                per_unit <- round(exp(c(lower[i], upper[i])), 2)
                if (isTRUE(per_unit[1] != per_unit[2]) && isTRUE(per_unit[2] < 1e12)) return(NULL)
                unit <- stats::sd(data[[v]])
                .fmt(
                    .("{variable}: the odds ratio per one unit is unreadable at two decimals because of the measurement scale. The odds ratio per 1 SD ({unit} units) is {or} ({method} 95% CI {lower} to {upper}). To show this in the table, rescale the variable."),
                    variable = private$.originalNames(v, all_labels), method = method,
                    unit = sprintf("%.3g", unit),
                    or = sprintf("%.3g", exp(b[i] * unit)),
                    lower = sprintf("%.3g", exp(lower[i] * unit)),
                    upper = sprintf("%.3g", exp(upper[i] * unit)))
            }))
        },

        # Replaces the cells of separated terms (`separated`: coefficient names per
        # OR column, matched to rows by `fit_ids`) with "not estimable". A printed
        # cell that cannot be read as an estimate, such as a tiny-unit slope whose
        # exp() overflows, says that instead: it is not separation, and a finite
        # estimate is not reported as a missing one. Applies to a Firth table too.
        .markNonEstimableOR = function(tbl, fit_ids = NULL, separated = NULL, tiny = NULL) {
            empty <- list(table = tbl, flagged = character(0), rows = list(),
                          var_col = character(0), extreme = character(0))
            if (is.null(tbl) || !is.data.frame(tbl) || nrow(tbl) == 0) return(empty)

            or_cols <- which(grepl("^OR", names(tbl)))
            if (length(or_cols) == 0) return(empty)

            # finalfit prints the variable name only on the first row of each
            # block, so forward-fill it to name the offending term in the notice.
            var_col <- as.character(tbl[[1]])
            var_col[is.na(var_col) | !nzchar(trimws(var_col))] <- NA_character_
            for (k in seq_along(var_col))
                if (is.na(var_col[k]) && k > 1) var_col[k] <- var_col[k - 1]

            flagged <- character(0)
            extreme <- character(0)
            rows <- list()
            for (j in or_cols) {
                cells <- as.character(tbl[[j]])
                terms <- separated[[names(tbl)[j]]]
                for (i in seq_along(cells)) {
                    cell <- cells[i]
                    if (is.na(cell) || !nzchar(cell) || identical(trimws(cell), "-")) next
                    if (i <= length(fit_ids) && fit_ids[i] %in% terms) {
                        cells[i] <- .("not estimable")
                        rows[[names(tbl)[j]]] <- c(rows[[names(tbl)[j]]], i)
                        if (!is.na(var_col[i])) flagged <- unique(c(flagged, var_col[i]))
                        next
                    }
                    # "<OR> (<lo>-<hi>, p=<p>)" -- handle optional scientific notation
                    num_re <- "[+-]?(?:[0-9.]+(?:[eE][+-]?[0-9]+)?|Inf|NA|NaN)"
                    m <- regmatches(cell, regexec(paste0("^(", num_re, ") \\((", num_re, ")-(", num_re, "),"), cell))[[1]]
                    if (length(m) != 4) next
                    shown <- suppressWarnings(as.numeric(m[2:4]))
                    if (!(i %in% tiny[[names(tbl)[j]]]) &&
                        all(is.finite(shown)) && all(shown < 1e12) &&
                        all(shown > 1e-12)) next
                    cells[i] <- .("too extreme to print")
                    rows[["extreme"]] <- c(rows[["extreme"]], if (grepl("multivariable", names(tbl)[j])) i)
                    if (!is.na(var_col[i])) extreme <- unique(c(extreme, var_col[i]))
                }
                tbl[[j]] <- cells
            }
            # rows: flagged row indices per OR column; var_col: forward-filled
            # variable name per row (used to caption the forest plot).
            list(table = tbl, flagged = flagged, rows = rows, var_col = var_col, extreme = extreme)
        },

        # Prepares data and fits logistic regression model for nomogram creation
        # Uses rms package to create datadist object and fit lrm model
        # Convention: both this helper and .fitFirthModel take RAW variable names and escape
        # them internally via jmvcore::composeTerm/composeTerms. Keep any new formula-building
        # helper consistent with this (pass raw names in, escape inside) so callers never have
        # to reason about whether a name is already escaped. (Verified equivalent to the former
        # constructFormula/composeTerms caller-side escaping across names with spaces/./()// .)
        .prepareRmsNomogram = function(data, dependent, explanatory) {
            # Outside the tryCatch: a jamovi restart arrives as an error with
            # code = "restart", and the catch-all handler below turned it into a
            # "nomogram could not be generated" warning while the stale run went on.
            private$.checkpoint()
            tryCatch({
                # First create datadist object
                dd <- rms::datadist(data[, explanatory, drop = FALSE])
                old_datadist <- getOption("datadist")
                on.exit(options(datadist = old_datadist), add = TRUE)
                options(datadist = dd)

                # Create formula for model
                formula_str <- jmvcore::constructFormula(dependent, as.list(explanatory))

                # Fit logistic regression model
                fit <-.quietly(rms::lrm(
                    formula = .asSurvivalFormula(formula_str),
                    data = data,
                    x = TRUE,
                    y = TRUE
                ))

                return(list(fit = fit, dd = dd))
            }, error = function(e) {
                detailed_error <- paste(
                    paste0(" ", .("Nomogram Preparation Error:")),
                    paste(.("Technical error:"), e$message),
                    "",
                    paste0(" ", .("Common causes and solutions:")),
                    paste0("\u2022 ", .("Perfect separation: Some variable levels perfectly predict the outcome")),
                    paste0("  \u2192 ", .("Try combining categories or removing problematic variables")),
                    paste0("\u2022 ", .("Convergence issues: Model failed to converge")),
                    paste0("  \u2192 ", .("Check for multicollinearity or try simpler model")),
                    paste0("\u2022 ", .("Insufficient data: Too few observations per variable")),
                    paste0("  \u2192 ", .("Increase sample size or reduce number of variables")),
                    paste0("\u2022 ", .("Missing values: Incomplete data after cleaning")),
                    paste0("  \u2192 ", .("Review data preprocessing steps")),
                    "",
                    paste0(" ", .("Suggested next steps:")),
                    paste0("\u2022 ", .("Check model summary for convergence warnings")),
                    paste0("\u2022 ", .("Review variable distributions for separation issues")),
                    paste0("\u2022 ", .("Consider using fewer explanatory variables")),
                    paste0("\u2022 ", .("Verify data quality and completeness")),
                    sep = "\n"
                )
                # jamovi shows R warnings only in the undifferentiated "Analysis
                # Notes" panel, mixed with third-party package chatter. Hand the
                # diagnostic back to the caller, which surfaces it as a notice plus
                # the nomogram Html output.
                return(list(fit = NULL, dd = NULL, error = detailed_error))
            })
        },

        # Restore the user's variable names on the nomogram's axes.
        #
        # The model is deliberately fitted on the janitor-CLEANED names: rms is
        # not merely fussy about non-syntactic names, it fails outright --
        # rms::lrm() on a frame whose columns are "New Test"/"Rater 1" dies with
        # "subscript out of bounds", so fitting on the original names would trade
        # a cosmetic axis label for no nomogram at all. Renaming the finished
        # nomogram object touches nothing the fit depends on: the returned object
        # is a list of per-predictor axis tables keyed by name, so the rename is
        # display-only and rms::plot.nomogram reads the names straight back out.
        # Verified to render for plain, spaced, and hyphenated names.
        .relabelNomogram = function(nom, all_labels) {
            if (is.null(nom) || is.null(all_labels) || !length(all_labels)) return(nom)
            mapping <- unlist(all_labels)
            nm <- names(nom)
            # Skip rms's own axes: a column cleaned to "lp" would rename the
            # linear-predictor axis, and plot.nomogram finds that axis by name.
            hit <- !is.na(nm) & nm %in% setdiff(names(mapping), c("lp", "total.points"))
            if (any(hit)) names(nom)[hit] <- unname(mapping[nm[hit]])
            nom
        },

        # Creates nomogram from fitted lrm model and generates HTML display
        .createNomogram = function(fit, dd, all_labels = NULL) {
            if (is.null(fit)) return(NULL)

            # Create nomogram
            nom <- try({
                .quietly(rms::nomogram(fit,
                              fun = stats::plogis,  # Convert from log odds to probability
                              funlabel = .("Predicted probability of the positive outcome level")
                ))
            }, silent = TRUE)

            if (!inherits(nom, "try-error")) {
                nom <- private$.relabelNomogram(nom, all_labels)
                private$.nom_object <- nom

                # Create HTML content for display
                html_content <- private$.createNomogramDisplay(nom)
                private$.setOddsPanel("nomogram", html_content)
            } else {
                private$.addNotice(jmvcore::NoticeType$WARNING, .fmt(
                    .("The nomogram could not be drawn: {reason}"),
                    reason = conditionMessage(attr(nom, "condition"))))
            }
        },

        # Plots the nomogram using base R graphics
        .plot_nomogram = function(image, ggtheme, theme, ...) {
            if (isTRUE(self$options$usePenalized)) {
                return(FALSE)
            }

            oldpar <- graphics::par(no.readonly = TRUE)
            on.exit(graphics::par(oldpar), add = TRUE)

            # Fast path: reuse the nomogram built during .run() when available.
            nom <- private$.nom_object

            # Fallback for serialization/reload: the private field is not persisted, so draw
            # the relabelled nomogram object saved in this image's state.
            # tested on private$.nom_object itself, not the local: that is the field whose
            # NULL-ness this branch exists to cover, and naming it here keeps the export-path
            # fallback visible to tools/release_gate.py check_render_private_state
            if (is.null(private$.nom_object) && inherits(image$state$nom, "nomogram")) {
                nom <- image$state$nom
            }

            if (is.null(nom)) {
                return(FALSE)
            }

            private$.checkpoint()

            graphics::par(mar = c(4, 4, 2, 2))
            graphics::plot(nom)
            return(TRUE)
        }

        # Creates forest plot for odds ratios using finalfit
        ,
        # Reconstruct the validated model frame from the current dataset on redraw.
        # requiresData is already true for this image; patient rows never enter state.
        .plotModelData = function(state) {
            labels <- state$originalNames
            columns <- unname(unlist(labels))
            if (is.null(self$data) || !length(columns) ||
                !all(columns %in% names(self$data))) return(NULL)
            dat <- jmvcore::select(self$data, columns)
            for (nm in names(dat)) {
                x <- dat[[nm]]
                if (is.factor(x) && anyNA(levels(x))) {
                    old_levels <- levels(x)
                    values <- attr(x, "values", exact = TRUE)
                    levels(x) <- old_levels
                    if (!is.null(values) && length(values) == length(old_levels)) {
                        attr(x, "values") <- values[!is.na(old_levels)]
                    }
                    dat[[nm]] <- x
                }
            }
            names(dat) <- names(labels)
            dat <- labelled::set_variable_labels(dat, .labels = labels)
            strip_bt <- function(x) gsub("^`|`$", "", as.character(x))
            dep <- strip_bt(state$formulaDependent)
            expl <- strip_bt(state$formulaExplanatory)
            levels_outcome <- c(self$options$outcomeNegativeLevel, self$options$outcomeLevel)
            raw <- as.character(dat[[dep]])
            dat <- dat[is.na(raw) | raw %in% levels_outcome, , drop = FALSE]
            dat[[dep]] <- factor(as.character(dat[[dep]]), levels = levels_outcome)
            for (nm in expl) {
                if (is.ordered(dat[[nm]])) dat[[nm]] <- factor(dat[[nm]], ordered = FALSE)
            }
            dat <- jmvcore::naOmit(dat[, unique(c(dep, expl)), drop = FALSE])
            for (nm in names(dat)) {
                if (is.factor(dat[[nm]])) dat[[nm]] <- droplevels(dat[[nm]])
            }
            for (nm in expl) {
                if (is.numeric(dat[[nm]]) && length(unique(dat[[nm]])) == 2L) {
                    dat[[nm]] <- factor(dat[[nm]])
                }
            }
            dat
        },

        .plot = function(image, ggtheme, theme, ...) {
            withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
          # - the plot function ----
                    # plotData <- image$state
                    if (is.null(self$options$explanatory) || is.null(self$options$outcome))
                return()
                    if (nrow(self$data) == 0)
                return(FALSE)
                    # render-route: data - the model is refitted from the dataset (requiresData);
                    #   the state holds column names and labels, no patient rows
                    plotList <- image$state

                    if (is.null(plotList))
                        return(FALSE)

                    # Remove patient rows from legacy saved plot states as well.
                    if (!is.null(plotList$plotData)) {
                        plotList$plotData <- NULL
                        plotList$stateVersion <- 2L
                        image$setState(plotList)
                    }
                    mydata <- private$.plotModelData(plotList)
                    if (is.null(mydata) || nrow(mydata) == 0L) return(FALSE)
                    formulaDependent <- plotList$formulaDependent
                    formulaExplanatory <- plotList$formulaExplanatory
                    originalNames <- plotList$originalNames

                    private$.checkpoint()

                    # finalfit::or_plot() fits its own unpenalized glm internally
                    # and has no way to accept a logistf object (there is no
                    # fit2df.logistf method). With Firth enabled the plot
                    # therefore drew maximum-likelihood odds ratios beside a
                    # table of penalized ones -- two different answers for the
                    # same model on the same page, which is exactly the case
                    # where they diverge most (sparse data and separation).
                    if (isTRUE(self$options$usePenalized) &&
                        requireNamespace("logistf", quietly = TRUE)) {
                        firth_plot <- private$.firthOrPlot(
                            .data         = mydata,
                            dependent     = formulaDependent,
                            explanatory   = formulaExplanatory,
                            outcome_label = plotList$originalOutcomeName,
                            all_labels    = originalNames
                        )

                        if (inherits(firth_plot, "grob")) {
                            grid::grid.newpage()
                            grid::grid.draw(firth_plot)
                            return(TRUE)
                        }
                        # Never fall back to unpenalized MLE when Firth is requested.
                        return(FALSE)
                    }

                    # finalfit::or_plot() both string-parses `dependent`/`explanatory`
                    # into a formula AND uses them as dplyr select() keys, so they
                    # must be the syntactic janitor-cleaned names: an original name
                    # containing a space fails to parse, and backtick-quoting it
                    # fails the column lookup. Display names come from the variable
                    # labels, which or_plot honours via ff_label -- re-attach them
                    # here because complete-case subsetting and droplevels() strip
                    # the label attribute set in .run().
                    for (nm in intersect(names(mydata), names(originalNames)))
                        labelled::var_label(mydata[[nm]]) <- originalNames[[nm]]

                    # Build the descriptive column ourselves so that cont_cut = 0
                    # applies to the PLOT as well as to the table.
                    #
                    # or_plot() has no cont_cut argument and does not forward its
                    # `...` to summary_factorlist -- it hardcodes
                    #   summary_factorlist(.data, dependent, explanatory,
                    #                      total_col = TRUE, fit_id = TRUE)
                    # at finalfit's default cont_cut = 5, and then joins that
                    # against its own glmmulti() fitted on the RAW column. For a
                    # numeric predictor with fewer than 5 distinct values the two
                    # sides disagree and the join finds nothing: the factorlist
                    # offers fit_id "Grade1"/"Grade2"/"Grade3" while the model term
                    # is plain "Grade". The rendered plot then showed three
                    # labelled rows with NO estimate and a fourth, unlabelled row
                    # carrying the only odds ratio. Precomputing the factorlist at
                    # cont_cut = 0 makes fit_id match the model term.
                    # A default factorlist can bring back excluded terms or
                    # recode a numeric predictor. Show a message in the image
                    # itself, also on resize or reopen, without adding notices.
                    forest_unavailable <- function() {
                        msg <- .("The odds ratio forest plot could not be drawn. Review the odds ratio table and any model warnings.")
                        grid::grid.newpage()
                        grid::grid.text(paste(strwrap(msg, width = 56), collapse = "\n"))
                        TRUE
                    }
                    or_factorlist <- tryCatch(
                        finalfit::summary_factorlist(
                            mydata, formulaDependent, formulaExplanatory,
                            cont_cut = 0, total_col = TRUE, fit_id = TRUE),
                        error = function(e) NULL)

                    # Drop the rows the table marks "not estimable" (.run()
                    # stores their model terms). or_plot left-joins the fit onto
                    # this factorlist, so a missing row is simply not drawn while
                    # the model still adjusts for it. A factor left with only its
                    # reference row is dropped too.
                    plot_opts <- list(
                        ggplot2::xlab("OR, 95% CI"),
                        ggplot2::theme(axis.title = ggplot2::element_text(size = 12)))
                    excluded <- plotList$excludedFitIds
                    if (is.null(or_factorlist)) return(forest_unavailable())
                    if (length(excluded) > 0) {
                        lab <- as.character(or_factorlist$label)
                        block <- cumsum(!is.na(lab) & nzchar(lab))
                        keep <- !(as.character(or_factorlist$fit_id) %in% excluded)
                        kept_n <- tapply(keep, block, sum)[as.character(block)]
                        orig_n <- tabulate(block)[block]
                        keep <- keep & !(kept_n == 1 & orig_n > 1)
                        or_factorlist <- or_factorlist[keep, , drop = FALSE]
                        not_shown <- c(
                            if (length(plotList$excludedLabels) > 0) .fmt(
                                .("Not shown (odds ratio not estimable): {terms}"),
                                terms = paste(plotList$excludedLabels, collapse = ", ")),
                            if (length(plotList$extremeLabels) > 0) .fmt(
                                .("Not shown (odds ratio too extreme to print): {terms}"),
                                terms = paste(plotList$extremeLabels, collapse = ", ")))
                        plot_opts <- c(plot_opts, list(ggplot2::labs(caption = paste(
                            strwrap(not_shown, 45), collapse = "\n"))))
                    }

                    if (nrow(or_factorlist) == 0L) return(forest_unavailable())
                    tryCatch({
                        plot <- finalfit::or_plot(
                            .data = mydata,
                            dependent = formulaDependent,
                            explanatory = formulaExplanatory,
                            factorlist = or_factorlist,
                            confint_type = plotList$confintType,
                            remove_ref = FALSE,
                            table_text_size = 4,
                            title_text_size = 14,
                            breaks = NULL,
                            column_space = c(-0.5, 0, 0.5),
                            dependent_label = plotList$originalOutcomeName,
                            prefix = "",
                            suffix = if (length(plotList$originalExplanatoryNames) > 1)
                                paste0(": ", .("multivariable OR (95% CI, p-value)")) else paste0(": ", .("OR (95% CI, p-value)")),
                            plot_opts = plot_opts
                        )
                        if (is.null(plot)) return(forest_unavailable())
                        print(plot)
                        TRUE
                    }, error = function(e) forest_unavailable())
        }




        # Nomogram Display ----
        ,
        .createNomogramDisplay = function(nom) {
            # Create HTML display for the nomogram information
            html_content <- '<div style="background-color: rgba(138, 155, 172, 0.06); padding: 15px; border-radius: 8px; margin: 10px 0; color: inherit;">'
            html_content <- paste0(html_content, paste0(
                '<h4 style="color: inherit; margin-top: 0;">',
                .("Nomogram Information"),
                "</h4>"))
            html_content <- paste0(html_content, paste0(
                "<p>",
                .("The nomogram plot above provides a visual tool for prediction based on the maximum-likelihood logistic regression model."),
                "</p>"))
            html_content <- paste0(html_content, paste0(
                "<p><strong>",
                .("Components:"),
                "</strong></p>"))
            html_content <- paste0(html_content, '<ul style="margin: 5px 0; padding-left: 20px;">')
            html_content <- paste0(html_content, paste0(
                "<li>",
                .("<strong>Points:</strong> Top scale showing point values for each predictor"),
                "</li>"))
            html_content <- paste0(html_content, paste0(
                "<li>",
                .("<strong>Predictor Scales:</strong> Individual scales for each variable in the model"),
                "</li>"))
            html_content <- paste0(html_content, paste0(
                "<li>",
                .("<strong>Total Points:</strong> Sum of all individual predictor points"),
                "</li>"))
            html_content <- paste0(html_content, paste0(
                "<li>",
                .("<strong>Predicted Probability:</strong> Bottom scale showing the predicted outcome probability"),
                "</li>"))
            html_content <- paste0(html_content, '</ul>')
            html_content <- paste0(html_content, paste0(
                "<p>",
                .("<strong>Validation note:</strong> This display does not establish calibration, discrimination, or external validity. Validate the fitted model before clinical use."),
                "</p>"))
            html_content <- paste0(html_content, paste0(
                "<p>",
                .("<strong>Sampling note:</strong> Predicted probabilities need a cohort sample with the real event rate. In a case-control sample the odds ratios hold but the predicted probabilities do not."),
                "</p>"))
            html_content <- paste0(html_content, '</div>')
            
            return(html_content)
        }
        
        # Educational Explanations ----
        ,
        .addExplanations = function() {
            # Odds Ratio Analysis Explanation
            tryCatch({
                self$results$oddsRatioExplanation$setContent(paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 149, 188, 0.1); border-left: 4px solid #17a2b8; color: inherit;"><h4 style="margin-top: 0; color: inherit;">',
                    .("Understanding Odds Ratio Analysis"),
                    "</h4><p>",
                    .("<strong>Odds Ratio (OR):</strong> Measures the strength of association between risk factors and binary outcomes."),
                    "</p><ul><li>",
                    .("<strong>Interpretation:</strong> OR > 1 indicates increased odds, OR < 1 indicates decreased odds"),
                    "</li><li>",
                    .("<strong>Magnitude:</strong> Distance from 1.0 indicates strength of association"),
                    "</li><li>",
                    .("<strong>Confidence Intervals:</strong> Quantify uncertainty around each estimated odds ratio"),
                    "</li><li>",
                    .("<strong>Case-Control Studies:</strong> Primary measure for retrospective study designs"),
                    "</li><li>",
                    .("<strong>Follow-up:</strong> Logistic regression needs the same outcome window for every patient. For a status taken from censored or unequal follow-up, use the survival analyses: the odds ratio would otherwise reflect follow-up length as well as risk."),
                    "</li></ul><p>",
                    .("<em>Clinical interpretation:</em> An OR of 2.0 means the odds of the outcome are twice as high in the exposed group."),
                    "</p></div>"))
            
            }, error = function(e) {
                # Silently ignore if result doesn't exist
            })
            
            # Odds Ratio vs Risk Ratio Explanation
            tryCatch({
                self$results$riskMeasuresExplanation$setContent(paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(33, 162, 64, 0.19); border-left: 4px solid #28a745; color: inherit;"><h4 style="margin-top: 0; color: inherit;">',
                    .("Understanding Odds Ratio vs Risk Ratio"),
                    "</h4><p>",
                    .("<strong>Odds Ratio (OR):</strong> The measure calculated by this analysis."),
                    "</p><ul><li>",
                    .("<strong>Definition:</strong> Ratio of the odds of outcome in exposed vs unexposed groups"),
                    "</li><li>",
                    .("<strong>Formula:</strong> OR = (a/b) / (c/d) where a,b,c,d are from 2\u00d72 contingency table"),
                    "</li><li>",
                    .("<strong>Interpretation:</strong> OR = 2.0 means the odds of outcome are twice as high in exposed group"),
                    "</li><li>",
                    .("<strong>Use case:</strong> Logistic regression, case-control studies, cross-sectional studies"),
                    "</li></ul><p><strong>",
                    .("Risk Ratio (RR) - NOT calculated by this function:"),
                    "</strong></p><ul><li>",
                    .("<strong>Definition:</strong> Ratio of risks (proportions) between exposed and unexposed groups"),
                    "</li><li>",
                    .("<strong>Use case:</strong> Cohort studies, randomized trials with follow-up data"),
                    "</li><li>",
                    .("<strong>Note:</strong> OR approaches RR as outcome risk becomes low; the degree of approximation also depends on baseline risk and effect size"),
                    "</li></ul><p>",
                    .("<em>Clinical note:</em> This analysis provides Odds Ratios from logistic regression. For Risk Ratios, use cohort analysis tools."),
                    "</p></div>"))

            }, error = function(e) {
                # Silently ignore if result doesn't exist
            })
            
            # Diagnostic Test Performance Explanation
            tryCatch({
                self$results$diagnosticTestExplanation$setContent(paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(255, 202, 33, 0.23); border-left: 4px solid #ffc107; color: inherit;"><h4 style="margin-top: 0; color: inherit;">',
                    .("Understanding Diagnostic Test Performance"),
                    "</h4><p>",
                    .("<strong>Diagnostic Metrics Calculated:</strong> This analysis evaluates how well a binary predictor distinguishes between outcome states."),
                    "</p><ul><li>",
                    .("<strong>Sensitivity (True Positive Rate):</strong> Proportion of actual positives correctly identified"),
                    '<ul style="margin-top: 5px;"><li>',
                    .("Formula: TP / (TP + FN)"),
                    "</li><li>",
                    .("Example: If sensitivity = 80%, the test detects 80% of cases with the outcome"),
                    "</li></ul></li><li>",
                    .("<strong>Specificity (True Negative Rate):</strong> Proportion of actual negatives correctly identified"),
                    '<ul style="margin-top: 5px;"><li>',
                    .("Formula: TN / (TN + FP)"),
                    "</li><li>",
                    .("Example: If specificity = 90%, the test correctly identifies 90% of cases without the outcome"),
                    "</li></ul></li><li>",
                    .("<strong>Positive Likelihood Ratio (LR+):</strong> How much a positive test increases the odds"),
                    '<ul style="margin-top: 5px;"><li>',
                    .("Formula: Sensitivity / (1 - Specificity)"),
                    "</li><li>",
                    .("LR+ > 10: Strong evidence for diagnosis"),
                    "</li><li>",
                    .("LR+ = 5-10: Moderate evidence"),
                    "</li><li>",
                    .("LR+ = 2-5: Weak evidence"),
                    "</li></ul></li><li>",
                    .("<strong>Negative Likelihood Ratio (LR-):</strong> How much a negative test decreases the odds"),
                    '<ul style="margin-top: 5px;"><li>',
                    .("Formula: (1 - Sensitivity) / Specificity"),
                    "</li><li>",
                    .("LR- < 0.1: Strong evidence against diagnosis"),
                    "</li><li>",
                    .("LR- = 0.1-0.2: Moderate evidence"),
                    "</li><li>",
                    .("LR- = 0.2-0.5: Weak evidence"),
                    "</li></ul></li></ul><p><small>",
                    .("The LR magnitude bands above are rough interpretive guides, not universal clinical decision thresholds."),
                    "</small></p><p>",
                    .("<strong>Note:</strong> PPV and NPV are NOT calculated by this function as they depend on disease prevalence in your specific population."),
                    "</p><p>",
                    .("<em>Clinical application:</em> These unadjusted metrics help evaluate a binary test or biomarker. The prediction nomogram is a separate multivariable model display and does not convert likelihood ratios into post-test probabilities."),
                    "</p></div>"))

            }, error = function(e) {
                # Silently ignore if result doesn't exist
            })
            
            # Nomogram Analysis Explanation
            tryCatch({
                self$results$nomogramAnalysisExplanation$setContent(paste0(
                    '<div style="margin-bottom: 20px; padding: 15px; background-color: rgba(216, 33, 50, 0.18); border-left: 4px solid #dc3545; color: inherit;"><h4 style="margin-top: 0; color: inherit;">',
                    .("Understanding Prediction and Diagnostic Outputs"),
                    "</h4><p>",
                    .("<strong>Prediction nomogram:</strong> The plotted nomogram assigns points to all explanatory variables in the maximum-likelihood logistic regression model and maps total points to predicted outcome probability. It is not a Fagan nomogram and does not display pre-test-to-post-test probability conversion."),
                    '</p><h5 style="color: inherit;">',
                    .("Prediction Nomogram Components:"),
                    "</h5><ul><li>",
                    .("<strong>Points:</strong> Contribution assigned to each predictor value"),
                    "</li><li>",
                    .("<strong>Total Points:</strong> Sum of predictor contributions"),
                    "</li><li>",
                    .("<strong>Predicted Probability:</strong> Model-based probability corresponding to total points"),
                    "</li></ul><p>",
                    .("<strong>Important:</strong> The plot is a visual representation of the fitted model, not evidence of calibration, discrimination, transportability, or clinical utility. Internal and external validation are required before clinical use. It is not generated when Firth regression is selected because that would mix different estimation methods. Predicted probabilities need a cohort sample with the real event rate: in a case-control sample the odds ratios hold but the predicted probabilities do not."),
                    '</p><hr style="margin: 15px 0; border: none; border-top: 1px solid #f5c6cb;"><h5 style="color: inherit; margin-top: 15px;">',
                    .("What is a Diagnostic Predictor?"),
                    "</h5><p><strong>",
                    .("The diagnostic predictor is the single binary variable you want to evaluate as a diagnostic test."),
                    '</strong></p><div style="background-color: rgba(255, 202, 33, 0.23); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;">',
                    .("<strong>Example:</strong> If you select \"LVI\" (Lymphovascular Invasion: Absent/Present) as the diagnostic predictor, the diagnostic table answers: <em>\"How well does LVI alone distinguish the selected outcome states?\"</em>"),
                    "</div><p><strong>",
                    .("Requirements:"),
                    "</strong></p><ul><li>",
                    .("Compares two explicitly selected levels (<strong>Predictor Positive Level</strong> vs <strong>Predictor Negative Level</strong>): e.g., Yes/No, Present/Absent, Positive/Negative"),
                    "</li><li>",
                    .("Examples: LVI (Absent/Present), an immunostain (Negative/Positive), a frozen-section call (Benign/Malignant)"),
                    "</li><li>",
                    .("Cannot use continuous variables: Age, Tumor Size (infinite possible values)"),
                    "</li><li>",
                    .("Multi-category variables (e.g., Grade 1/2/3): Only observations with the selected positive and negative levels are included in the 2\u00d72 diagnostic table; unselected levels are excluded with a warning"),
                    "</li></ul><p><strong>",
                    .("Why Two Selected Levels?"),
                    "</strong></p><p>",
                    .("Diagnostic test performance metrics (sensitivity, specificity, likelihood ratios) are calculated from a 2\u00d72 contingency table:"),
                    '</p><table style="border-collapse: collapse; margin: 10px 0; font-size: 0.9em;"><tr><th style="border: 1px solid #ddd; padding: 5px;"></th><th style="border: 1px solid #ddd; padding: 5px;">',
                    .("Outcome +"),
                    '</th><th style="border: 1px solid #ddd; padding: 5px;">',
                    .("Outcome -"),
                    '</th></tr><tr><td style="border: 1px solid #ddd; padding: 5px;">',
                    .("Test +"),
                    '</td><td style="border: 1px solid #ddd; padding: 5px;">',
                    .("True Positive"),
                    '</td><td style="border: 1px solid #ddd; padding: 5px;">',
                    .("False Positive"),
                    '</td></tr><tr><td style="border: 1px solid #ddd; padding: 5px;">',
                    .("Test -"),
                    '</td><td style="border: 1px solid #ddd; padding: 5px;">',
                    .("False Negative"),
                    '</td><td style="border: 1px solid #ddd; padding: 5px;">',
                    .("True Negative"),
                    "</td></tr></table><p><small><em>",
                    .("Sensitivity = TP/(TP+FN), Specificity = TN/(TN+FP), LR+ = Sensitivity/(1-Specificity)"),
                    "</em></small></p><p><strong>",
                    .("Selection Guidelines:"),
                    "</strong></p><ul><li>",
                    .("<strong>Not specified:</strong> Uses the first explanatory variable automatically (in the jamovi GUI, select the variable in the Diagnostic Predictor box to enable the Predictor Positive Level and Predictor Negative Level dropdowns)"),
                    "</li><li>",
                    .("<strong>In your regression model:</strong> Diagnostic metrics are still unadjusted and use only its paired 2\u00d72 table"),
                    "</li><li>",
                    .("<strong>Not in your model:</strong> Evaluates it independently using paired complete outcome/test observations"),
                    '</li></ul><div style="background-color: rgba(33, 163, 188, 0.21); padding: 10px; border-radius: 5px; margin: 10px 0; color: inherit;">',
                    .("<strong> Clinical Tip:</strong> If your first variable is continuous (e.g., Age), you must manually select a binary diagnostic predictor to obtain sensitivity, specificity, and likelihood ratios. The prediction nomogram can still be generated from the regression variables."),
                    "</div></div>"))

            }, error = function(e) {
                # Silently ignore if result doesn't exist
            })
        }

        # Helper function to restore original variable names in finalfit output table
        ,
        .restoreOriginalNamesInTable = function(table_data, all_labels) {
            if (is.null(table_data) || nrow(table_data) == 0) return(table_data)
            
            # Create a mapping from cleaned names to original names
            name_mapping <- setNames(unlist(all_labels), names(all_labels))

            # Restore the outcome's name in the first COLUMN HEADER.
            #
            # finalfit writes that header as paste0(dependent_label_prefix, <name>)
            # -- the prefix defaults to "Dependent: " -- from the janitor-cleaned
            # name, because the "label" attribute set in .run() does not survive
            # complete-case row subsetting. .fitFirthModel() reproduces the same
            # header shape for the Firth path, and both paths route through here,
            # so this one edit covers both. Only column 1 ever carries a variable
            # name: the remaining headers are outcome LEVELS and static OR labels.
            # Match on the trailing segment rather than hardcoding the prefix, and
            # try the longest cleaned name first so "age" cannot claim "stage".
            header <- names(table_data)[1]
            if (!is.na(header) && nzchar(header)) {
                for (clean_name in names(name_mapping)[order(-nchar(names(name_mapping)))]) {
                    if (base::endsWith(header, clean_name)) {
                        names(table_data)[1] <- paste0(
                            substr(header, 1L, nchar(header) - nchar(clean_name)),
                            name_mapping[[clean_name]])
                        break
                    }
                }
            }

            # Restore names in the first column (which typically contains variable names)
            if (ncol(table_data) > 0) {
                first_col <- table_data[[1]]
                ordered_clean <- names(name_mapping)[order(-nchar(names(name_mapping)))]
                
                # Process each row in the first column
                for (i in seq_along(first_col)) {
                    current_name <- first_col[i]
                    trimmed_name <- trimws(current_name)
                    
                    # Skip if it's not a string or is empty
                    if (is.na(trimmed_name) || trimmed_name == "" || !is.character(trimmed_name)) next
                    
                    # Handle different finalfit naming patterns:
                    # 0. Already an original name, and not also another column's cleaned
                    #    name ("Age" and "age" clean to "age" and "age_2": the text "age"
                    #    then means the first column, and rule 1 must translate it).
                    if (trimmed_name %in% unname(name_mapping) &&
                        !(trimmed_name %in% names(name_mapping))) {
                        first_col[i] <- trimmed_name
                    }
                    # 1. Direct variable name match
                    else if (trimmed_name %in% names(name_mapping)) {
                        first_col[i] <- name_mapping[trimmed_name]
                    }
                    # 2. Variable name with factor level (e.g., "variable_nameLevel1")
                    else {
                        # Try to find a matching cleaned name that's a prefix (longest first)
                        for (clean_name in ordered_clean) {
                            if (base::startsWith(trimmed_name, clean_name)) {
                                # Replace the cleaned prefix with original name
                                suffix <- substring(trimmed_name, nchar(clean_name) + 1)
                                suffix <- trimws(gsub("^[:=]", "", suffix))
                                first_col[i] <- paste0(name_mapping[clean_name], if (suffix != "") paste0(" ", suffix) else "")
                                break
                            }
                        }
                        # 3. For ordered/indented rows (leading spaces/dashes), try loose match
                        if (first_col[i] == current_name && grepl(" ", trimmed_name, fixed = TRUE)) {
                            for (clean_name in ordered_clean) {
                                # clean_name is a user column name, so it cannot go into a pattern
                                # (`Age (years)` would be read as a group). The word-boundary the
                                # old regex added is implied: the name is followed by its level.
                                if (startsWith(trimmed_name, clean_name)) {
                                    level_part <- trimws(.stripPrefix(trimmed_name, clean_name))
                                    first_col[i] <- paste0(name_mapping[clean_name], if (level_part != "") paste0(" ", level_part) else "")
                                    break
                                }
                            }
                        }
                    }
                }
                
                table_data[[1]] <- first_col
            }
            
            return(table_data)
        }

        # Helper function to check statistical assumptions and recommend alternatives
        ,
        .checkStatisticalAssumptions = function(cont_table) {
            assumptions_ok <- TRUE
            recommendations <- list()
            warnings <- list()
            expected_counts <- NULL
            
            # Check minimum expected cell counts for 2x2 diagnostic/contingency tables
            if (is.matrix(cont_table) && nrow(cont_table) == 2 && ncol(cont_table) == 2) {
                # Calculate expected counts under independence assumption
                row_totals <- rowSums(cont_table)
                col_totals <- colSums(cont_table)
                total_n <- sum(cont_table)
                
                expected_counts <- matrix(0, nrow = 2, ncol = 2)
                for (i in 1:2) {
                    for (j in 1:2) {
                        expected_counts[i, j] <- (row_totals[i] * col_totals[j]) / total_n
                    }
                }
                
                min_expected <- min(expected_counts)
                
                if (min_expected < 5) {
                    assumptions_ok <- FALSE
                    warnings <- c(warnings, .fmt(.("Small expected cell counts detected (minimum = {min}). Asymptotic 2x2 approximations and log-method likelihood-ratio intervals may be imprecise."), min = round(min_expected, 2)))
                    
                    # c(x, list(<record>)) appends one record. append(x, list(...))
                    # flattens the record into four separate elements, which made
                    # the structured branch of the consumer unreachable and printed
                    # four orphan bullets.
                    recommendations <- c(recommendations, list(list(
                        test = .("Fisher's exact test / Firth regression"),
                        reason = .("Sensitivity and specificity above already use exact Clopper-Pearson intervals; for 2x2 association testing or sparse-cell odds ratios, use exact or penalized methods"),
                        code = "fisher.test() / logistf::logistf()",
                        interpretation = .("Provides exact 2x2 p-values and finite penalized odds ratios in small samples")
                    )))
                }
                
                # Check for very small total sample size
                if (total_n < 20) {
                    warnings <- c(warnings, .fmt(.("Very small sample size (n = {n}). Results should be interpreted with extreme caution."), n = total_n))
                }
                
                # Check for zero cells
                if (any(cont_table == 0)) {
                    warnings <- append(warnings, 
                        .("Zero cells detected in the 2x2 table. Sensitivity or specificity may be exactly 0 or 1, a likelihood ratio may be undefined, and confidence intervals are less reliable.")
                    )
                }
            }
            
            return(list(
                assumptions_ok = assumptions_ok,
                warnings = warnings,
                recommendations = recommendations,
                expected_counts = expected_counts
            ))
        }



        ,
        # Forest plot drawn from the PENALIZED fit.
        #
        # finalfit::or_plot() cannot render a logistf object, so when Firth is
        # requested the plot is built here from the penalized coefficients and
        # their profile-likelihood intervals. Returns NULL on any failure, and
        # the caller then falls back to the unpenalized plot WITH a warning
        # rather than silently showing mismatched numbers.
        # finalfit's p-value convention: "p<0.001" below the threshold.
        .fmtP = function(p) {
            if (is.na(p)) return("p=NA")
            if (p < 0.001) "p<0.001" else sprintf("p=%.3f", p)
        }
        ,
        # Coefficients, profile-likelihood CIs and p-values from a logistf fit,
        # with the intercept dropped (an exponentiated intercept is not an odds
        # ratio for any predictor). Strip backticks added by logistf around
        # non-syntactic variable names so .firthRows() matches them cleanly.
        .firthEstimates = function(fit) {
            cf <- stats::coef(fit)
            est <- data.frame(
                term  = names(cf),
                or    = exp(unname(cf)),
                lower = exp(unname(fit$ci.lower)),
                upper = exp(unname(fit$ci.upper)),
                p     = unname(fit$prob),
                stringsAsFactors = FALSE)
            est[est$term != "(Intercept)", , drop = FALSE]
        }
        ,
        # Rebuilds the variable / level / count skeleton that finalfit prints,
        # for a Firth fit. Shared by the Firth OR table and the Firth forest
        # plot so the two can never drift apart.
        #
        # `est` is a .firthEstimates() frame; logistf names its coefficients
        # paste0(variable, level), which is how a row is matched to an estimate.
        # When `dependent` is supplied, one count column per outcome level is
        # built as well (row percentages for factors, mean (SD) for numerics),
        # matching finalfit's split count columns.
        #
        # Returns list(rows = <data.frame>, counts = <named list or NULL>).
        .firthRows = function(.data, explanatory, est, dependent = NULL) {
            n_total <- nrow(.data)
            outcome <- if (is.null(dependent)) NULL else as.factor(.data[[dependent]])
            olv     <- if (is.null(outcome)) character(0) else levels(outcome)

            mkRow <- function(variable, level, n_show, hit) data.frame(
                variable = variable, level = level, n_show = n_show,
                or      = if (is.null(hit)) NA_real_ else hit$or[1],
                lower   = if (is.null(hit)) NA_real_ else hit$lower[1],
                upper   = if (is.null(hit)) NA_real_ else hit$upper[1],
                or_text = if (is.null(hit)) "-" else paste0(
                    .ratioInterval(hit$or[1], hit$lower[1], hit$upper[1]),
                    ", ", private$.fmtP(hit$p[1]), ")"),
                stringsAsFactors = FALSE)

            rows <- list()
            cnts <- list()
            for (v in explanatory) {
                col <- .data[[v]]
                if (is.null(col)) next

                if (is.factor(col) || is.character(col) || is.logical(col)) {
                    col  <- as.factor(col)
                    lvls <- levels(col)
                    for (j in seq_along(lvls)) {
                        lv   <- lvls[j]
                        inlv <- !is.na(col) & col == lv
                        n_lv <- sum(inlv)
                        # The first level is the reference: no estimate, "-".
                        hit <- if (j == 1) NULL else est[est$term %in% c(paste0(v, lv), paste0(jmvcore::composeTerm(v), lv)), , drop = FALSE]
                        if (!is.null(hit) && nrow(hit) == 0) next
                        pct <- if (n_total > 0) 100 * n_lv / n_total else NA_real_
                        rows[[length(rows) + 1]] <- mkRow(
                            v, lv, sprintf("%d (%.1f)", n_lv, pct), hit)
                        cnts[[length(cnts) + 1]] <- vapply(olv, function(o) {
                            n_o <- sum(inlv & !is.na(outcome) & outcome == o)
                            sprintf("%d (%.1f)", n_o,
                                    if (n_lv > 0) 100 * n_o / n_lv else NA_real_)
                        }, character(1))
                    }
                } else {
                    hit <- est[est$term %in% c(v, jmvcore::composeTerm(v)), , drop = FALSE]
                    if (nrow(hit) == 0) next
                    num <- jmvcore::toNumeric(col)
                    rows[[length(rows) + 1]] <- mkRow(
                        v, "Mean (SD)",
                        sprintf("%.1f (%.1f)", mean(num, na.rm = TRUE),
                                stats::sd(num, na.rm = TRUE)), hit)
                    cnts[[length(cnts) + 1]] <- vapply(olv, function(o) {
                        x <- num[!is.na(outcome) & outcome == o]
                        sprintf("%.1f (%.1f)", mean(x, na.rm = TRUE), stats::sd(x, na.rm = TRUE))
                    }, character(1))
                }
            }
            if (length(rows) == 0)
                return(list(rows = mkRow("", "", "", NULL)[0, , drop = FALSE],
                            counts = NULL))

            counts <- NULL
            if (length(olv) > 0) {
                m <- do.call(rbind, cnts)
                counts <- stats::setNames(
                    lapply(seq_along(olv), function(k) m[, k]), olv)
            }
            list(rows = do.call(rbind, rows), counts = counts)
        }
        ,
        .firthOrPlot = function(.data, dependent, explanatory, outcome_label = NULL, all_labels = NULL) {
            tryCatch({
                fml <- .asSurvivalFormula(
                    jmvcore::constructFormula(dependent, as.list(explanatory)))
                fit <- suppressWarnings(logistf::logistf(
                    fml, data = .data,
                    control = logistf::logistf.control(maxit = 100L),
                    plcontrol = logistf::logistpl.control(maxit = 100L)
                ))

                est <- private$.firthEstimates(fit)
                if (nrow(est) == 0) return(NULL)

                # Variable/level/count skeleton, shared with the Firth OR table.
                rows <- private$.firthRows(.data, explanatory, est)
                if (nrow(rows$rows) == 0) return(NULL)
                df <- rows$rows

                # Map cleaned syntactic variable names back to display labels.
                if (!is.null(all_labels) && length(all_labels) > 0) {
                    df$variable <- private$.originalNames(df$variable, all_labels)
                }

                # Drop rows with non-estimable or extreme OR/CI (>= 1e12 or <= 1e-12) from the
                # forest plot: on a log axis a limit of 1e-20 squashes every other term just as
                # a 1e25 one does, so the filter is symmetric.
                is_ref <- is.na(df$or) & (df$or_text == "-")
                vals <- cbind(df$or, df$lower, df$upper)
                extreme_row <- !is_ref & rowSums(!is.finite(vals) | vals <= 1e-12 | vals >= 1e12) > 0
                omitted_vars <- unique(df$variable[extreme_row])
                if (any(extreme_row)) {
                    df <- df[!extreme_row, , drop = FALSE]
                    # Drop any factor block left with only its reference row (zero estimable levels).
                    keep_vars <- vapply(unique(df$variable), function(v) {
                        any(is.finite(df$or[df$variable == v]))
                    }, logical(1))
                    df <- df[df$variable %in% unique(df$variable)[keep_vars], , drop = FALSE]
                    if (nrow(df) == 0) return(NULL)
                }
                if (!any(is.finite(df$or) & is.finite(df$lower) & is.finite(df$upper))) {
                    return(NULL)
                }

                # Only the first row of each variable block carries its name, as
                # in the finalfit table.
                df$var_show <- ifelse(duplicated(df$variable), "", df$variable)

                # Top row first, like or_plot.
                df$y <- rev(seq_len(nrow(df)))
                ylim <- c(0.4, nrow(df) + 1.1)
                hdr  <- nrow(df) + 0.85

                # Leave space between level labels and right-aligned counts
                # at the default 600-pixel width, including "Mean (SD)" rows.
                sz <- 3.3
                t1 <- ggplot2::ggplot(df) +
                    ggplot2::geom_text(ggplot2::aes(x = 0,    y = y, label = var_show),
                                       hjust = 0, size = sz) +
                    ggplot2::geom_text(ggplot2::aes(x = 0.88, y = y, label = level),
                                       hjust = 0, size = sz) +
                    ggplot2::geom_text(ggplot2::aes(x = 2.45, y = y, label = n_show),
                                       hjust = 1, size = sz) +
                    ggplot2::geom_text(ggplot2::aes(x = 2.60, y = y, label = or_text),
                                       hjust = 0, size = sz) +
                    ggplot2::annotate("text", x = 0,    y = hdr, label = .("Variable"),
                                      hjust = 0, fontface = "bold", size = sz) +
                    ggplot2::annotate("text", x = 2.45, y = hdr, label = .("all"),
                                      hjust = 1, fontface = "bold", size = sz) +
                    ggplot2::annotate("text", x = 2.60, y = hdr,
                                      label = .("OR (95% CI, p-value)"),
                                      hjust = 0, fontface = "bold", size = sz) +
                    ggplot2::scale_x_continuous(limits = c(0, 4.3), expand = c(0, 0)) +
                    ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0)) +
                    ggplot2::labs(x = .("OR, 95% CI (Firth penalized)"), y = NULL) +
                    ggplot2::theme_classic() +
                    # The right-hand panel carries an x-axis, which consumes
                    # vertical space. theme_void() here would make this panel
                    # taller, and every row would then sit at a different height
                    # from its own confidence interval. Keeping the same axis
                    # furniture but drawing it in invisible ink makes the two
                    # panel bodies exactly the same height.
                    ggplot2::theme(
                        axis.title.x = ggplot2::element_text(size = 12, colour = NA),
                        axis.text.x  = ggplot2::element_text(colour = NA),
                        axis.ticks.x = ggplot2::element_line(colour = NA),
                        axis.line.x  = ggplot2::element_line(colour = NA),
                        axis.title.y = ggplot2::element_blank(),
                        axis.text.y  = ggplot2::element_blank(),
                        axis.ticks.y = ggplot2::element_blank(),
                        axis.line.y  = ggplot2::element_blank())

                fin <- is.finite(df$or) & is.finite(df$lower) & is.finite(df$upper)
                xr  <- range(c(df$lower[fin], df$upper[fin], 1), na.rm = TRUE)

                g1 <- ggplot2::ggplot(df[fin, , drop = FALSE]) +
                    ggplot2::geom_vline(xintercept = 1, linetype = "longdash",
                                        colour = "black") +
                    # geom_errorbarh() and its `height` argument were both
                    # deprecated in ggplot2 4.0.0; each emitted a lifecycle
                    # warning that jamovi surfaces to the user in Analysis Notes
                    # on every render of this plot.
                    ggplot2::geom_errorbar(
                        ggplot2::aes(x = or, y = y, xmin = lower, xmax = upper),
                        orientation = "y", width = 0.2, na.rm = TRUE) +
                    ggplot2::geom_point(ggplot2::aes(x = or, y = y),
                                        size = 2.4, shape = 22, fill = "black",
                                        na.rm = TRUE) +
                    ggplot2::scale_x_continuous(trans = "log10", limits = xr) +
                    ggplot2::scale_y_continuous(limits = ylim, expand = c(0, 0)) +
                    ggplot2::labs(x = .("OR, 95% CI (Firth penalized)"), y = NULL) +
                    ggplot2::theme_classic() +
                    ggplot2::theme(
                        axis.title.x = ggplot2::element_text(size = 12),
                        axis.text.y  = ggplot2::element_blank(),
                        axis.ticks.y = ggplot2::element_blank(),
                        axis.line.y  = ggplot2::element_blank())

                ttl <- if (!is.null(outcome_label))
                    grid::textGrob(.fmt(.("{outcome}: OR (95% CI, p-value)"), outcome = outcome_label),
                                   gp = grid::gpar(fontsize = 14)) else NULL

                bottom_txt <- if (length(omitted_vars) > 0L) {
                    .fmt(.("Firth penalized likelihood; profile-likelihood CIs. Extreme/non-plottable terms omitted: {vars}."),
                         vars = paste(omitted_vars, collapse = ", "))
                } else {
                    .("Firth penalized likelihood; profile-likelihood confidence intervals.")
                }

                gridExtra::arrangeGrob(
                    t1, g1, ncol = 2, widths = c(3, 2), top = ttl,
                    bottom = grid::textGrob(
                        bottom_txt,
                        gp = grid::gpar(fontsize = 9, col = "grey30")))
            # The error is returned, not swallowed: NULL means "nothing to plot", and the
            # caller must not report a failure as a property of the data.
            }, error = function(e) e)
        }
        ,
        .fitFirthModel = function(.data, dependent, explanatory, n_missing, all_labels) {
            # Construct formula. Convention (unified with .prepareRmsNomogram): callers pass
            # RAW variable names; this helper escapes them via jmvcore::composeTerm/composeTerms,
            # so names with spaces or special characters are handled safely and callers never
            # have to reason about whether a name is already escaped.
            f <- .asSurvivalFormula(
                jmvcore::constructFormula(dependent, as.list(explanatory)))
            
            # Fit Firth model using logistf with raised iteration limit and convergence checks
            firth_maxit <- 100L
            pl_maxit <- 100L
            fit <- tryCatch({
                suppressWarnings(logistf::logistf(
                    f, data = .data,
                    control = logistf::logistf.control(maxit = firth_maxit),
                    plcontrol = logistf::logistpl.control(maxit = pl_maxit)
                ))
            }, error = function(e) {
                jmvcore::reject(.fmt(
                    .("Error fitting Firth model: {message}"), message = conditionMessage(e)))
            })

            firth_nonconv <- (length(fit$iter) >= 1L && is.finite(fit$iter[1L]) && fit$iter[1L] >= firth_maxit) ||
                             (!is.null(fit$conv) && any(is.finite(fit$conv) & fit$conv > 1e-4))
            pl_nonconv <- !is.null(fit$pl.iter) && any(is.finite(fit$pl.iter) & fit$pl.iter >= pl_maxit)
            if (firth_nonconv) {
                private$.addNotice(
                    jmvcore::NoticeType$STRONG_WARNING,
                    .("Firth penalized logistic regression did not fully converge within the iteration limit. Reported odds ratios and p-values may be inaccurate; check predictor scaling (for example, rescale very small or very large continuous predictors) or extreme collinearity.")
                )
            } else if (pl_nonconv) {
                private$.addNotice(
                    jmvcore::NoticeType$STRONG_WARNING,
                    .("One or more Firth profile penalized-likelihood confidence limits did not converge within the iteration limit. Rescale predictors with very small or very large numerical ranges before interpreting those intervals.")
                )
            }
            
            # Estimates for the multivariable model.
            est_multi <- private$.firthEstimates(fit)

            # Univariable Firth fits, one per predictor -- the same column
            # finalfit reports, on the same complete cases.
            uni_failed <- character(0)
            uni_nonconv <- character(0)
            est_uni <- do.call(rbind, c(
                list(est_multi[0, , drop = FALSE]),
                lapply(explanatory, function(v) {
                    tryCatch({
                        uf <- suppressWarnings(logistf::logistf(
                            .asSurvivalFormula(
                                jmvcore::constructFormula(dependent, list(v))),
                            data = .data,
                            control = logistf::logistf.control(maxit = firth_maxit),
                            plcontrol = logistf::logistpl.control(maxit = pl_maxit)))
                        u_nc <- (length(uf$iter) >= 1L && is.finite(uf$iter[1L]) && uf$iter[1L] >= firth_maxit) ||
                                (!is.null(uf$conv) && any(is.finite(uf$conv) & uf$conv > 1e-4)) ||
                                (!is.null(uf$pl.iter) && any(is.finite(uf$pl.iter) & uf$pl.iter >= pl_maxit))
                        if (isTRUE(u_nc)) uni_nonconv <<- c(uni_nonconv, v)
                        private$.firthEstimates(uf)
                    }, error = function(e) { uni_failed <<- c(uni_failed, v); NULL })
                })))
            if (length(uni_nonconv) > 0)
                private$.addNotice(jmvcore::NoticeType$STRONG_WARNING, .fmt(
                    .("One or more univariable Firth fits did not fully converge for: {variables}. Check predictor scaling or separation before interpreting those estimates."),
                    variables = paste(private$.originalNames(uni_nonconv, all_labels), collapse = ", ")))
            # "-" is also what a reference level shows, so a failed fit is named.
            if (length(uni_failed) > 0)
                private$.addNotice(jmvcore::NoticeType$WARNING, .fmt(
                    .("The univariable Firth model could not be fitted for: {variables}. Their univariable cells show '-'."),
                    variables = paste(private$.originalNames(uni_failed, all_labels), collapse = ", ")))

            # Same variable/level/count skeleton the Firth forest plot uses.
            multi <- private$.firthRows(.data, explanatory, est_multi, dependent = dependent)
            uni   <- private$.firthRows(.data, explanatory, est_uni)
            rows  <- multi$rows

            uni_text <- rep("-", nrow(rows))
            if (nrow(rows) > 0 && nrow(uni$rows) > 0) {
                idx <- match(paste(rows$variable, rows$level, sep = "\r"),
                             paste(uni$rows$variable, uni$rows$level, sep = "\r"))
                uni_text <- ifelse(is.na(idx), "-", uni$rows$or_text[idx])
            }

            # Build the table with the same shape and headers finalfit uses:
            # variable | level | one count column per outcome level | ORs.
            # The variable name appears only on the first row of its block,
            # which is also what .restoreOriginalNamesInTable() expects.
            summary_table <- data.frame(
                ifelse(duplicated(rows$variable), "", rows$variable),
                rows$level,
                stringsAsFactors = FALSE, check.names = FALSE)
            names(summary_table) <- c(paste0("Dependent: ", dependent), "")
            for (lv in names(multi$counts))
                summary_table[[lv]] <- unname(multi$counts[[lv]])
            summary_table[["OR (univariable, Firth)"]]   <- uni_text
            summary_table[["OR (multivariable, Firth)"]] <- rows$or_text

            # Model metrics for tOdds[[2]].
            #
            # NOT stats::extractAIC(fit): logistf's extractAIC method returns
            # (likelihood-ratio statistic vs null) + 2*df, which for this model
            # is a single-digit number sitting next to finalfit's -2logL + 2p
            # AIC of several hundred. A clinician toggling the Firth checkbox
            # read that as a dramatic improvement in fit. The AIC below is on
            # the usual scale, and is labelled with the fact that it comes from
            # the penalized likelihood and so is not interchangeable with a
            # maximum-likelihood AIC.
            loglik_full <- unname(fit$loglik["full"])
            loglik_null <- unname(fit$loglik["null"])
            n_par       <- length(stats::coef(fit))
            lr_stat     <- 2 * (loglik_full - loglik_null)
            lr_df       <- unname(fit$df)
            lr_p        <- stats::pchisq(lr_stat, df = lr_df, lower.tail = FALSE)
            metrics <- list(
                .fmt(.("Observations: {n}"), n = nrow(.data)),
                .fmt(.("Missing: {n}"), n = n_missing),
                .fmt(.("Firth penalized log-likelihood: {val}"), val = round(loglik_full, 2)),
                # Keep the value immediately after the "AIC" label: a parenthetical
                # formula between the two makes the metrics line hard to read and
                # makes the figure ambiguous to anything parsing it.
                .fmt(.("Penalized AIC: {aic} (-2 x penalized log-likelihood + 2 x {nPar} parameters)."),
                                aic = sprintf("%.1f", -2 * loglik_full + 2 * n_par), nPar = n_par),
                .("This is a model-specific penalized-likelihood quantity that depends on predictor units and parameterisation. It is not suitable for comparing separately fitted Firth models or for comparison with maximum-likelihood AIC. For nested models, use a documented common-penalty likelihood-ratio comparison instead."),
                .fmt(.("Penalized likelihood-ratio test vs null model: chi-square = {stat} on {df} df, {p}."),
                                stat = round(lr_stat, 3), df = lr_df, p = private$.fmtP(lr_p))
            )

            coef_names <- gsub("`", "", names(stats::coef(fit)), fixed = TRUE)
            tiny <- list(
                "OR (multivariable, Firth)" = which(rows$or <= 1e-12 | rows$lower <= 1e-12),
                "OR (univariable, Firth)" = if (nrow(rows) && nrow(uni$rows))
                    which(uni$rows$or[idx] <= 1e-12 | uni$rows$lower[idx] <= 1e-12)
            )
            return(list(summary_table, metrics, NULL, NULL, tiny = tiny,
                        scale_notes = private$.perSdNotes(
                coef_names, unname(stats::coef(fit)), unname(fit$ci.lower), unname(fit$ci.upper),
                explanatory, .data, all_labels, method = .("profile penalized likelihood"))))
        },

        .formatContingencyGuide = function(outcome_levels, predictor_levels, cont_table) {
            values <- data.frame(predictor = predictor_levels,
                positive = as.numeric(cont_table[, 1]), negative = as.numeric(cont_table[, 2]))
            names(values) <- c(.("Predictor level"), paste0(outcome_levels[1], " (+)"),
                paste0(outcome_levels[2], " (\u2212)"))
            .populateSurvivalTable(self$results$diagnosticContingency, values,
                c("", "dp:0", "dp:0"))
            self$results$diagnosticContingency$setVisible(TRUE)
            ""
        }

        )
)
