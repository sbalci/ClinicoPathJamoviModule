#' @title Enhanced Outcome Organizer for Survival Analysis
#' @importFrom R6 R6Class
#'
#' @keywords internal
#' @return An \code{R6} class generator object for the \code{outcomeorganizerClass} backend; used internally by the jamovi analysis wrapper and not called directly.

outcomeorganizerClass <- if (requireNamespace('jmvcore')) R6::R6Class(
    "outcomeorganizerClass",
    inherit = outcomeorganizerBase,
    public = list(
        #' @description Initialize the analysis, guarding against an empty variable selection.
        #' @param noThrow Whether initialization errors are stored in the results.
        init = function(noThrow = FALSE) {
            # Guard against jmvcore::select(private$.data, character(0)) crashing
            # with "invalid 'row.names' length" when 0 Variable options are set.
            if (!is.null(private$.data) && length(self$options$varsRequired) == 0L) {
                private$.data <- data.frame()
            }
            super$init(noThrow = noThrow)
        }
    ),
    private = list(

        # Result of .defineEventIndicator(), kept so .run() can render the
        # recode disclosure without redoing the work.
        .eventRecode = NULL,
        # Censored/Event/Competing factor for the competing-risk output, so the
        # coding survives the hand-off to survival / multisurvival instead of
        # being silently binarised back to cause-specific.
        .causeFactor = NULL,

        # Truncated follow-up produced by administrative censoring, carried out of
        # .organizeOutcomes() so .run() can write it to its own output column.
        # NULL whenever the cut-off was not actually applied.
        .adminTime = NULL,

        # TRUE until .startResults() has run: messages are held back, because a refused
        # run must not show its warnings over the previous results.
        .checking = FALSE,
        .heldMessages = list(),

        # Notice management helpers ----
        # Notices render to dedicated Html outputs (errors / strongWarnings /
        # warnings / infoMessages) for multi-line rich HTML formatting.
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
            if (private$.checking) {
                private$.heldMessages[[length(private$.heldMessages) + 1L]] <- list(type, title, message)
                return(invisible(NULL))
            }
            # The switch below matched "strongWarning" while every caller in this file
            # wrote "strong_warning", so both of them -- the date-serial no-op and the
            # "this cut-off would delete every event" refusal, the two loudest things
            # this analysis can say -- fell through to the default and rendered as an
            # ordinary amber warning. switch() has no unmatched-value signal, so it was
            # silent. Normalise here rather than at the call sites: it is one place, and
            # it cannot drift back the next time someone writes the name from memory.
            type <- switch(gsub("[^a-z]", "", tolower(type)),
                "error" = "error",
                "strongwarning" = "strongWarning",
                "warning" = "warning",
                "info" = "info",
                "infomessage" = "info",
                "warning")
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

        .init = function() {
            # Multistate coding has four states and its own panel, not an event/censored recode.
            if (!identical(self$options$analysistype, "multistate"))
                .initEventRecodeTable(self$results$eventRecodeTable, self$options,
                                      if (!private$.statusFromRecurrence()) self$data)
            if (!private$.readyForRows()) return()
            # The rows follow from the options and the outcome's levels, so they are laid out here
            # and .publishOutcomeTables() fills them.
            if (self$options$outputTable)
                private$.layoutOutcomeCodes(private$.expectedCodes())
            if (self$options$diagnostics)
                private$.layoutDiagnostics(private$.expectedDiagnostics())
        },

        # Does the selection name an event? Without one .run() refuses it or shows the welcome text.
        .readyForRows = function() {
            o <- self$options
            chosen <- function(x) length(x) == 1L && nzchar(as.character(x))
            if (!chosen(o$outcome) || !o$outcome %in% names(self$data)) return(FALSE)
            if (o$analysistype == "ttp") return(chosen(o$recurrence))
            if (isTRUE(o$multievent))
                return(any(vapply(list(o$dod, o$dooc, o$awd, o$awod), chosen, logical(1))))
            o$analysistype != "multistate" &&
                (chosen(o$outcomeLevel) || !is.factor(self$data[[o$outcome]]))
        },

        # TTP with a recurrence variable never reads the outcome column.
        .statusFromRecurrence = function()
            identical(self$options$analysistype, "ttp") && !is.null(self$options$recurrence),

        # The outcome codes this selection can produce.
        .expectedCodes = function() {
            if (isTRUE(self$options$multievent) && identical(self$options$analysistype, "multistate"))
                return(c("0", "1", "2", "3"))
            competing <- !private$.statusFromRecurrence() && .competingDeclared(self$options, self$data)
            c("0", "1", if (competing) "2")
        },

        .layoutOutcomeCodes = function(codes) {
            .layoutRows(self$results$outputTable, codes, lapply(codes, function(code) list(
                outcome = code,
                label = private$.getOutcomeLabel(code, self$options$analysistype,
                                                 self$options$multievent, codes))))
        },

        # The checks .organizeOutcomes() reports for this selection, in its order.
        .expectedDiagnostics = function() {
            type <- self$options$analysistype
            composite <- type %in% c("rfs", "pfs", "dfs")
            several <- isTRUE(self$options$multievent) && !composite && type != "ttp"
            c(if (several) { if (type == "multistate") "multistate_coding" else "multievent_coding" }
              else if (!private$.statusFromRecurrence()) "binary_check",
              if (composite && !is.null(self$options$recurrence)) paste0(type, "_handling"),
              if (private$.statusFromRecurrence()) "ttp_handling",
              if (several && isTRUE(self$options$useHierarchy)) "hierarchy",
              if (isTRUE(self$options$intervalCensoring)) "interval_censoring",
              if (isTRUE(self$options$adminCensoring)) "admin_censoring")
        },

        .layoutDiagnostics = function(keys) {
            .layoutRows(self$results$diagnosticsTable, keys,
                        lapply(keys, function(key) list(check = private$.diagnosticLabel(key))))
        },

        # getData function to properly handle the data labels with robust mapping
        .getData = function() {
            # Get the data
            mydata <- self$data

            # Normalize any factor columns that include an explicit NA level (e.g. via addNA())
            # so is.na() and as.character() agree on missingness across validation and recoding.
            for (.col in names(mydata)) {
                .x <- mydata[[.col]]
                if (is.factor(.x) && (anyNA(levels(.x)) || any(is.na(as.character(.x)) & !is.na(.x)))) {
                    .lvls <- levels(.x)[!is.na(levels(.x))]
                    mydata[[.col]] <- factor(as.character(.x), levels = .lvls, ordered = is.ordered(.x))
                }
            }

            # Get original names from the dataframe passed by jamovi
            original_names <- names(mydata)
            
            # Create a mapping of original names to cleaned names using INDICES
            # This is robust because janitor::clean_names preserves column order
            
            # Clean names safely
            mydata_cleaned <- try({
                janitor::clean_names(mydata)
            }, silent = TRUE)

            if (inherits(mydata_cleaned, "try-error")) {
                jmvcore::reject(.("Error cleaning variable names. Please check column names."))
            }

            # Map original variables to cleaned variables by INDEX
            # This avoids ambiguity if multiple original vars map to similar clean names
            # or if labels are not unique
            
            get_cleaned_var <- function(original_var_name) {
                if (is.null(original_var_name)) return(NULL)
                
                # Find index of original variable
                idx <- which(original_names == original_var_name)
                
                if (length(idx) == 0) return(NULL)
                
                # Return cleaned variable name at same index
                return(names(mydata_cleaned)[idx])
            }
            
            # Map the specific option variables
            outcome_var <- get_cleaned_var(self$options$outcome)
            recurrence_var <- get_cleaned_var(self$options$recurrence)
            id_var <- get_cleaned_var(self$options$patientID)
            followup_var <- get_cleaned_var(self$options$followupTime)
            interval_start_var <- get_cleaned_var(self$options$intervalStart)
            interval_end_var <- get_cleaned_var(self$options$intervalEnd)
            admin_date_var <- get_cleaned_var(self$options$adminDate)

            # Apply labels using correct mapping
            # We use the original names as labels for the cleaned variables
            labels_list <- as.list(original_names)
            names(labels_list) <- names(mydata_cleaned)
            
            # Filter to only columns that exist (though they should all exist)
            valid_cols <- intersect(names(labels_list), names(mydata_cleaned))
            labels_list <- labels_list[valid_cols]
            
            mydata_labelled <- try({
                labelled::set_variable_labels(.data = mydata_cleaned, .labels = labels_list)
            }, silent = TRUE)

            if (inherits(mydata_labelled, "try-error")) {
                # Fallback if labelling fails
                mydata_labelled <- mydata_cleaned
            }

            return(list(
                "mydata_labelled" = mydata_labelled,
                "outcome_var" = outcome_var,
                "recurrence_var" = recurrence_var,
                "id_var" = id_var,
                "followup_var" = followup_var,
                "interval_start_var" = interval_start_var,
                "interval_end_var" = interval_end_var,
                "admin_date_var" = admin_date_var,
                "get_cleaned_var" = get_cleaned_var,
                "original_outcome" = self$options$outcome
            ))
        },

        # Enhanced input validation for outcome organization
        # Returns validation results with errors, warnings, and informational messages
        .validateInputs = function(mydata, outcome_var, recurrence_var = NULL, id_var = NULL, analysistype = "os", multievent = FALSE) {
            validation_results <- list(
                errors = character(0),
                strong_warnings = character(0),
                warnings = character(0),
                info = character(0),
                should_stop = FALSE
            )
            
            # 1. Check if required variables exist in data
            if (!is.null(outcome_var) && length(outcome_var) > 0 && !outcome_var %in% names(mydata)) {
                validation_results$errors <- c(validation_results$errors,
                    .fmt(.("Outcome variable '{var}' not found in dataset (possibly lost during name cleaning)."), var = outcome_var))
                validation_results$should_stop <- TRUE
            }
            
            # 2. Check recurrence variable if specified
            if (!is.null(recurrence_var) && length(recurrence_var) > 0 && !recurrence_var %in% names(mydata)) {
                validation_results$errors <- c(validation_results$errors,
                    .fmt(.("Recurrence variable '{var}' not found in dataset."), var = recurrence_var))
                validation_results$should_stop <- TRUE
            }
            
            # 3. Check patient ID variable if specified
            if (!is.null(id_var) && length(id_var) > 0 && !id_var %in% names(mydata)) {
                validation_results$errors <- c(validation_results$errors,
                    .fmt(.("Patient ID variable '{var}' not found in dataset."), var = id_var))
                validation_results$should_stop <- TRUE
            }
            
            # Stop here if variables don't exist
            if (validation_results$should_stop) {
                return(validation_results)
            }
            
            # 4. Validate outcome variable
            if (!is.null(outcome_var) && length(outcome_var) > 0 && outcome_var %in% names(mydata)) {
                outcome_data <- mydata[[outcome_var]]
                outcome_data_clean <- outcome_data[!is.na(outcome_data)]
                
                # Check for ordered factors
                if (is.ordered(outcome_data)) {
                    validation_results$info <- c(validation_results$info,
                        .("Outcome variable is an ordered factor. It will be treated as nominal (unordered) for analysis to avoid contrast issues."))
                }
                
                if (length(outcome_data_clean) == 0) {
                    validation_results$errors <- c(validation_results$errors,
                        .("Outcome variable contains no non-missing values."))
                    validation_results$should_stop <- TRUE
                } else {
                    # Check unique values
                    unique_outcomes <- unique(outcome_data_clean)
                    outcome_count <- length(unique_outcomes)

                    # Allow a single observed value when it is a legitimate 0-event or
                    # all-event cohort (a factor with >= 2 declared levels, a numeric 0/1
                    # vector, a logical vector, a matched outcomeLevel/multievent level,
                    # or an RFS/PFS/DFS/TTP composite with a recurrence variable).
                    single_val_ok <- (is.factor(outcome_data) && length(levels(outcome_data)) >= 2L) ||
                        (is.numeric(outcome_data) && all(unique_outcomes %in% c(0, 1))) ||
                        is.logical(outcome_data) ||
                        (!multievent && !is.null(self$options$outcomeLevel) &&
                            nzchar(as.character(self$options$outcomeLevel)) &&
                            as.character(self$options$outcomeLevel) %in% as.character(unique_outcomes)) ||
                        (multievent && any(as.character(unlist(list(
                            self$options$dod, self$options$dooc, self$options$awd, self$options$awod
                        ))) %in% as.character(unique_outcomes))) ||
                        (analysistype %in% c("rfs", "pfs", "dfs", "ttp") && !is.null(recurrence_var))

                    if (outcome_count < 2 && !single_val_ok) {
                        validation_results$errors <- c(validation_results$errors,
                            .("Outcome variable must have at least 2 different values."))
                        validation_results$should_stop <- TRUE
                    } else {
                        validation_results$info <- c(validation_results$info,
                            .fmt(.("Outcome variable has {count} unique values: {values}{more}"), 
                                count = outcome_count,
                                values = paste(head(unique_outcomes, 5), collapse = ", "),
                                more = if (outcome_count > 5) "..." else ""))
                    }
                }
            }
            
            # 5. Validate analysis type compatibility
            valid_analysis_types <- c("os", "cause", "compete", "rfs", "pfs", "dfs", "ttp", "multistate")
            if (!analysistype %in% valid_analysis_types) {
                validation_results$errors <- c(validation_results$errors,
                    .fmt(.("Invalid analysis type '{type}'. Must be one of: {valid}"), 
                        type = analysistype,
                        valid = paste(valid_analysis_types, collapse = ", ")))
                validation_results$should_stop <- TRUE
            }
            
            # 6. Check analysis type requirements - STRICTER NOW
            # DFS under Multiple Event Levels is exempt: its codes count Alive with Disease,
            # as survival's multi-event DFS does, so vital status alone can carry it.
            if (analysistype %in% c("rfs", "pfs", "dfs", "ttp") && is.null(recurrence_var) &&
                !(analysistype == "dfs" && multievent)) {
                # Refused, not warned: the exported column would hold the outcome level
                # alone under the endpoint's name, and warnings do not travel with a column.
                jmvcore::reject(.fmt(
                    .("{type} is built from a Recurrence/Progression variable, and none is selected. Without it the column would hold the outcome level alone under the {type} name. Select that variable and its Event Level, or choose Overall Survival."),
                    type = toupper(analysistype)))
            }

            if (analysistype == "multistate" && !multievent) {
                validation_results$errors <- c(validation_results$errors,
                    .("Multistate models require multiple event types. Please enable 'Multiple Event Levels' option."))
                validation_results$should_stop <- TRUE
            }
            
            if (analysistype == "compete" && !multievent) {
                validation_results$errors <- c(validation_results$errors,
                    .("Competing risks analysis requires multiple event types. Please enable 'Multiple Event Levels' option."))
                validation_results$should_stop <- TRUE
            }
            
            # 7. Combined data quality checks
            if (!validation_results$should_stop) {
                total_rows <- nrow(mydata)

                # Check for minimum sample size
                if (total_rows < 10) {
                    validation_results$strong_warnings <- c(validation_results$strong_warnings,
                        .fmt(.("Very small sample size: {n} observations. As a general rule of thumb (< 10 observations), results may be unreliable."), n = total_rows))
                } else if (total_rows < 30) {
                    validation_results$warnings <- c(validation_results$warnings,
                        .fmt(.("Small sample size: {n} observations. As a general rule of thumb (< 30 observations), consider a larger sample for more reliable estimates."), n = total_rows))
                }

                # Check for missing data patterns
                if (!is.null(outcome_var) && length(outcome_var) > 0 && outcome_var %in% names(mydata)) {
                    missing_outcome <- sum(is.na(mydata[[outcome_var]]))
                    missing_proportion <- missing_outcome / total_rows

                    if (missing_proportion > 0.1) {
                        validation_results$warnings <- c(validation_results$warnings,
                            .fmt(.("Large amount of missing outcome data: {pct}% ({missing} out of {total} rows). Complete-case analysis drops missing rows (general rule of thumb > 10% missing)."), 
                                pct = round(missing_proportion * 100, 1),
                                missing = missing_outcome,
                                total = total_rows))
                    } else if (missing_proportion > 0) {
                        validation_results$info <- c(validation_results$info,
                            .fmt(.("Missing outcome data: {pct}% ({missing} out of {total} rows)."), 
                                pct = round(missing_proportion * 100, 1),
                                missing = missing_outcome,
                                total = total_rows))
                    }
                }
            }

            # A selected recurrence variable only enters RFS, PFS, DFS and TTP.
            if (!is.null(recurrence_var) && length(recurrence_var) > 0 &&
                !(analysistype %in% c("rfs", "pfs", "dfs", "ttp"))) {
                validation_results$warnings <- c(validation_results$warnings,
                    .("The recurrence variable is not used for this Survival Analysis Type; it enters only recurrence-free, progression-free and disease-free survival and time to progression."))
            }

            # 8. Contextual warnings for potential misuse
            if (analysistype == "cause" && !multievent) {
                validation_results$warnings <- c(validation_results$warnings,
                    .("Cause-specific survival typically requires distinguishing between disease deaths and other deaths. Consider enabling 'Multiple Event Levels' or switch to 'Overall Survival'."))
            }
            
            return(validation_results)
        },

        .checkOutcomeTimes = function(data, labelled_data) {
            nonfinite <- function(variable) {
                if (!length(variable)) return(FALSE)
                x <- data[[variable[1L]]]
                if (is.factor(x)) x <- as.character(x)
                x <- suppressWarnings(as.numeric(x))
                # Ordinary NA values follow the existing missing-time rules.
                any(is.infinite(x) | is.nan(x))
            }
            message <- NULL
            if ((self$options$adminCensoring || self$options$useHierarchy) &&
                nonfinite(labelled_data$followup_var)) {
                message <- .("Follow-up Time must be finite. Correct infinite or NaN values in the source data before recoding outcomes.")
            } else if (self$options$adminCensoring && nonfinite(labelled_data$admin_date_var)) {
                message <- .("Administrative Censoring Time must be finite. Correct infinite or NaN cut-offs in the source data before recoding outcomes.")
            }
            if (!is.null(message)) {
                jmvcore::reject(message)
            }
        },

        # Main function to organize outcomes with enhanced functionality
        # Endpoint coding, hierarchy, interval preparation and administrative censoring have separate phases.
        .organizeOutcomes = function(labelled_data = NULL) {
            # Get data and variables. Reuse the labelled data already computed in
            # .run() when supplied, so janitor::clean_names + labelled::set_variable_labels
            # (the full name-clean/label pass) runs once per execution instead of twice.
            if (is.null(labelled_data)) {
                labelled_data <- private$.getData()
            }
            mydata <- labelled_data$mydata_labelled
            # Snapshot input columns and labels before writing mydata[["myoutcome"]],
            # so a user column named "myoutcome" (e.g. a recurrence column) is never
            # overwritten before it is read.
            input_mydata <- mydata
            all_labels_cache <- labelled::var_label(input_mydata)
            outcome_var <- labelled_data$outcome_var
            recurrence_var <- labelled_data$recurrence_var
            id_var <- labelled_data$id_var

            # Check if required variables exist
            if (length(outcome_var) == 0 && !is.null(self$options$outcome)) {
                jmvcore::reject(.("Could not find outcome variable"))
            }

            # Get parameters from UI options
            analysistype <- self$options$analysistype
            multievent <- self$options$multievent
            outcomeLevel <- self$options$outcomeLevel

            # Validation diagnostics - will be used if diagnostics are enabled
            diagnostics <- list()

            # Track whether the optional operations actually ran, so the Summary text
            # in .run() reports only what was truly applied (these silently skip when
            # a patient ID / interval / admin-date variable is missing or no duplicate
            # IDs exist). Prevents the report from overstating what was done.
            applied <- list(hierarchy = FALSE, interval = FALSE, admin = FALSE)
            private$.adminTime <- NULL   # per-run reset; only set when the cut-off truly applies
            private$.checkOutcomeTimes(input_mydata, labelled_data)

            if (!multievent || analysistype %in% c('rfs', 'pfs', 'dfs', 'ttp')) {
                state <- private$.codeBinaryOutcome(mydata, input_mydata, outcome_var,
                    recurrence_var, analysistype, multievent, outcomeLevel, diagnostics, applied)
            } else {
                state <- private$.codeMultipleOutcome(mydata, input_mydata, outcome_var,
                    id_var, labelled_data, analysistype, diagnostics, applied)
            }
            state <- private$.applyOutcomeIntervals(state$mydata, input_mydata,
                labelled_data, state$diagnostics, state$applied)
            state <- private$.applyOutcomeAdministration(state$mydata, input_mydata,
                labelled_data, analysistype, state$diagnostics, state$applied)
            private$.finishOrganizedOutcomes(state$mydata, state$diagnostics, state$applied)
        },

        .codeBinaryOutcome = function(mydata, input_mydata, outcome_var, recurrence_var, analysistype, multievent, outcomeLevel, diagnostics, applied) {
            # TTP takes its event indicator from the recurrence variable alone and
            # overwrites myoutcome below, so the outcome's Event Level is never read.
            # Coding the outcome anyway rejected a factor outcome with no Event Level
            # ("Event Level is not selected") for a selection TTP does not use, and
            # left a Censored/Event/Competing hand-off outcome's .causeFactor set, so
            # the 0/1 TTP status was exported under competing-risk labels.
            ttp_from_recurrence <- analysistype == 'ttp' && !is.null(recurrence_var)
            if (!ttp_from_recurrence) {
                # Delegated to the shared coder in utils-eventindicator.R so the five
                # analyses that build an event indicator agree on validation.
                # With Multiple Event Levels every death category is an event, so
                # the endpoint counts death from any cause. DFS from vital status
                # alone uses the shared coder's own codes, which count Alive with
                # Disease, so that column and survival's multi-event DFS agree. With
                # a recurrence variable, recurrence decides: vital status is coded
                # as for overall survival and disagreements are reported below.
                res <- .defineEventIndicator(
                    outcome      = input_mydata[[outcome_var]],
                    outcomeLevel = outcomeLevel,
                    multievent   = multievent,
                    analysistype = if (analysistype == 'dfs' && is.null(recurrence_var)) 'dfs' else 'overall',
                    dod = self$options$dod, dooc = self$options$dooc,
                    awd = self$options$awd, awod = self$options$awod,
                    outcome_name = self$options$outcome
                )

                if (!is.null(res$error))
                    jmvcore::reject(res$error)

                private$.eventRecode <- res
                mydata[["myoutcome"]] <- res$status
                # Ask the returned VECTOR, not the options branch. .defineEventIndicator()'s
                # hand-off path fires on a Censored/Event/Competing factor regardless of
                # `multievent`, so this branch can return 0/1/2 with a non-NULL status_factor.
                # Leaving .causeFactor NULL made the export at ~line 1271 write the raw
                # numeric, which jamovi returns as a nominal factor with levels "0"/"1"/"2";
                # round-tripping that with outcomeLevel = "1" turned every competing event
                # into a CENSORED observation. NULL for any ordinary binary outcome, so this
                # is a no-op everywhere else.
                private$.causeFactor <- res$status_factor

                diagnostics$binary_check <- sprintf(
                    .("Event level '%s' -> 1 (%d rows); %s -> 0 (%d rows); %d row(s) missing."),
                    res$event_label, res$n_event,
                    if (length(res$censored_labels)) paste(sprintf("'%s'", res$censored_labels), collapse = ", ") else .("no other level"),
                    res$n_censored, res$n_missing)
            }

            # Special handling for RFS/PFS/DFS if selected
            if (analysistype %in% c('rfs', 'pfs', 'dfs') && !is.null(recurrence_var)) {
                # For these analyses, also consider recurrence/progression as events
                # A hand-off column has a competing code, and these endpoints have none.
                if (!is.null(res$status_factor))
                    jmvcore::reject(.fmt(
                        .("A Censored/Event/Competing column cannot be the outcome of {analysis}, which has no competing code. Select the original vital status column instead."),
                        analysis = toupper(analysistype)))

                recurrence_outcome <- input_mydata[[recurrence_var]]
                recurrence_level <- self$options$recurrenceLevel

                # Guard: a recurrence/progression variable is selected but no event
                # level was chosen, or the chosen level is not a level of the
                # recurrence variable. Without this, `recurrence_outcome == NULL` yields
                # logical(0); ifelse -> length 0; pmax -> numeric(0); and an empty ""
                # or non-matching level silently evaluates to FALSE on every row.
                if (is.null(recurrence_level) || length(recurrence_level) == 0 ||
                    !nzchar(as.character(recurrence_level))) {
                    jmvcore::reject(.fmt(
                        .('A recurrence/progression variable is selected for {analysis} analysis, but no recurrence event level was chosen. Please select the level that indicates recurrence/progression in the "Event Level" option under the Recurrence/Progression Variable.'),
                        analysis = toupper(analysistype)))
                }
                rec_declared <- if (is.factor(recurrence_outcome)) {
                    levels(recurrence_outcome)
                } else {
                    unique(as.character(recurrence_outcome[!is.na(recurrence_outcome)]))
                }
                if (!as.character(recurrence_level) %in% as.character(rec_declared)) {
                    jmvcore::reject(.fmt(
                        .("Selected recurrence/progression event level '{level}' is not a level of '{var}'. Levels available: {levels}."),
                        level = as.character(recurrence_level),
                        var = self$options$recurrence,
                        levels = paste(rec_declared, collapse = ", ")))
                }

                recurrence_others <- private$.noteRecurrenceLevels(recurrence_outcome, recurrence_level)

                # Mark recurrences as events (1)
                recurrence_events <- ifelse(
                    test = recurrence_outcome == recurrence_level,
                    yes = 1,
                    no = 0
                )

                if (analysistype %in% c('dfs', 'rfs') && multievent)
                    private$.noteDiseaseConflicts(input_mydata[[outcome_var]], recurrence_events,
                                                  recurrence_level)

                # Combine with death events. RFS/PFS/DFS all take the event as
                # "recurrence OR death", so the composite is the elementwise max.
                #
                # `na.rm = TRUE` used to be passed here, and pmax(NA, 0, na.rm=TRUE)
                # is 0 -- so a patient with a MISSING vital status or a missing
                # recurrence status was silently recorded as event-free. That
                # fabricates censoring out of missing data. Without na.rm the NA
                # propagates and the row is dropped downstream, which is the
                # honest complete-case behaviour.
                #
                # One asymmetry is still worth keeping: if either component is a
                # known event, the composite is an event regardless of whether the
                # other component is missing.
                composite <- pmax(recurrence_events, mydata[["myoutcome"]])
                known_event <- (!is.na(recurrence_events) & recurrence_events == 1) |
                               (!is.na(mydata[["myoutcome"]]) & mydata[["myoutcome"]] == 1)
                composite[known_event] <- 1
                mydata[["myoutcome"]] <- composite

                diagnostics[[paste0(analysistype, "_handling")]] <- sprintf(
                    .("%s: events include recurrence/progression and death (%d events, %d censored, %d missing). This analysis produces the STATUS only - it has no recurrence-time variable and therefore cannot compute time to FIRST event."),
                    toupper(analysistype),
                    sum(composite == 1, na.rm = TRUE),
                    sum(composite == 0, na.rm = TRUE),
                    sum(is.na(composite)))

                # THE TIME IS THE USER'S PROBLEM, AND THEY HAVE TO BE TOLD.
                # A composite endpoint is time-to-FIRST-event, but this analysis
                # has only one time variable (followupTime, for censoring) and no
                # recurrence/progression date at all, so it cannot take the
                # minimum. It ORs the indicators and hands back a status. Pair
                # that status with the death/last-contact time -- the obvious
                # thing to do -- and a patient who recurred at 6 months and died
                # at 40 is recorded as having an event at 40. Recurrence-free
                # survival is then overstated for exactly the patients the
                # endpoint exists to count. Nothing on screen said so.
                n_composite <- sum(composite == 1, na.rm = TRUE)
                if (n_composite > 0) {
                    private$.addHtmlMessage(
                        "warning",
                        sprintf(.("%s status produced - pair it with time to FIRST event"),
                                toupper(analysistype)),
                        sprintf(.("The composite status marks %d patient(s) as having had recurrence/progression or death. This analysis writes the STATUS only: it has no recurrence or progression date, so it cannot work out which event came first or when. Pairing this status with a death or last-contact time overstates %s for every patient whose recurrence preceded their death or censoring - their event is recorded at the later time. Supply time to first event yourself, as the minimum of the recurrence date and the death/last-contact date."),
                            n_composite, toupper(analysistype)))
                }

                # The shared coder built the indicator from the outcome alone
                # and labelled it "overall survival". The composite is a
                # different estimand and now has different counts, so correct
                # both before the disclosure block reports them.
                if (!is.null(private$.eventRecode)) {
                    private$.eventRecode$estimand <- switch(analysistype,
                        rfs = "recurrence-free survival",
                        pfs = "progression-free survival",
                        dfs = "disease-free survival",
                        private$.eventRecode$estimand)
                    if (!multievent && length(res$censored_labels) >= 2L)
                        private$.eventRecode$estimand <- sprintf("%s (%s)",
                            switch(analysistype,
                                rfs = .("recurrence-free survival"),
                                pfs = .("progression-free survival"),
                                dfs = .("disease-free survival"),
                                private$.eventRecode$estimand),
                            .("one outcome level counted as death"))
                    # With a recurrence variable the recurrence decides and vital status
                    # is coded as for overall survival, so "Alive with Disease" is coded 0
                    # in the single-event AND the multi-event form. The flag stops the
                    # shared describer's DFS panel saying it is counted as an event.
                    private$.eventRecode$composite_endpoint <- TRUE
                    private$.eventRecode$recurrence_others <- recurrence_others
                    private$.eventRecode$n_event   <- sum(composite == 1, na.rm = TRUE)
                    private$.eventRecode$n_censored <- sum(composite == 0, na.rm = TRUE)
                    private$.eventRecode$n_missing  <- sum(is.na(composite))
                    # The outcome level alone, for the Summary's "coded as 1" lines.
                    private$.eventRecode$outcome_event_label <- private$.eventRecode$event_label
                    private$.eventRecode$event_label <- .pasteT(
                        .("{label} or recurrence/progression"), label = private$.eventRecode$event_label)
                }
            } else if (analysistype == 'ttp' && !is.null(recurrence_var)) {
                # Time to progression: only progression counts as event, deaths are censored
                recurrence_outcome <- input_mydata[[recurrence_var]]
                recurrence_level <- self$options$recurrenceLevel

                # Guard: recurrence variable selected but no progression event level
                # chosen or level not in recurrence_outcome -> reject instead of
                # silently censoring every patient.
                if (is.null(recurrence_level) || length(recurrence_level) == 0 ||
                    !nzchar(as.character(recurrence_level))) {
                    jmvcore::reject(.('A recurrence/progression variable is selected for TTP analysis, but no progression event level was chosen. Please select the level that indicates progression in the "Event Level" option under the Recurrence/Progression Variable.'))
                }
                rec_declared <- if (is.factor(recurrence_outcome)) {
                    levels(recurrence_outcome)
                } else {
                    unique(as.character(recurrence_outcome[!is.na(recurrence_outcome)]))
                }
                if (!as.character(recurrence_level) %in% as.character(rec_declared)) {
                    jmvcore::reject(.fmt(
                        .("Selected recurrence/progression event level '{level}' is not a level of '{var}'. Levels available: {levels}."),
                        level = as.character(recurrence_level),
                        var = self$options$recurrence,
                        levels = paste(rec_declared, collapse = ", ")))
                }

                private$.noteRecurrenceLevels(recurrence_outcome, recurrence_level)

                # Only progression counts as an event
                mydata[["myoutcome"]] <- ifelse(
                    test = recurrence_outcome == recurrence_level,
                    yes = 1,
                    no = 0
                )
                ttp <- mydata[["myoutcome"]]
                n_ttp <- sum(ttp == 1, na.rm = TRUE)
                diagnostics$ttp_handling <- sprintf(
                    .("TTP: Only progression events counted, deaths censored (%d events, %d censored, %d missing). This analysis produces the STATUS only - pair it with time to progression (or last disease assessment/death for censored rows), not overall survival time."),
                    n_ttp,
                    sum(ttp == 0, na.rm = TRUE),
                    sum(is.na(ttp)))

                if (n_ttp > 0) {
                    private$.addHtmlMessage(
                        "warning",
                        .("TTP status produced - pair it with time to progression"),
                        sprintf(
                            .("The TTP status marks %d patient(s) as having progressed, while deaths without progression are coded 0 (censored). This analysis writes the STATUS only: it has no progression date variable. Pairing this status with overall survival or death time overstates time to progression for every patient who progressed before dying or last contact - their progression event is recorded at the later death/contact time. Supply time to progression (or time to last tumor assessment/death for non-progressing patients) as the time variable in downstream survival analyses."),
                            n_ttp))
                }

                # TTP replaces the outcome-derived indicator entirely (the outcome
                # coder is skipped above), so the recode is described from the
                # recurrence variable: its event level -> 1, its other levels -> 0.
                rec_observed <- unique(as.character(recurrence_outcome[!is.na(recurrence_outcome)]))
                private$.eventRecode <- list(
                    status           = ttp,
                    status_factor    = NULL,
                    n_event          = n_ttp,
                    n_censored       = sum(ttp == 0, na.rm = TRUE),
                    n_competing      = 0L,
                    n_missing        = sum(is.na(ttp)),
                    event_label      = as.character(recurrence_level),
                    censored_labels  = setdiff(rec_observed, as.character(recurrence_level)),
                    competing_labels = character(0),
                    n_levels         = length(rec_observed),
                    has_competing    = FALSE,
                    estimand         = .("time to progression (deaths censored)"),
                    error            = NULL)
            }

            if (analysistype == 'dfs' && multievent && is.null(recurrence_var)) {
                private$.addHtmlMessage(
                    "warning",
                    .("DFS built from vital status alone"),
                    .("With no Recurrence/Progression variable, a patient who recurred and is now free of disease is coded as event-free. Select that variable if the data have it."))
            }

            # One Event Level cannot count two death categories, and labels cannot
            # say which of the other levels are deaths, so name them with counts.
            if (!multievent && analysistype %in% c('os', 'rfs', 'pfs', 'dfs') &&
                length(private$.eventRecode$censored_labels) >= 2L) {
                .coded0 <- which(res$status == 0)
                private$.addHtmlMessage(
                    "strong_warning",
                    .("Only one outcome level counts as death"),
                    .fmt(.("Only outcome level '{level}' counts as death here. The other levels with rows coded 0 are {levels}. A death in one of these levels is coded 0, not as an event. To count every death, turn on Multiple Event Levels and assign each level."),
                         level = private$.eventRecode$outcome_event_label %||% private$.eventRecode$event_label,
                         levels = private$.levelCounts(input_mydata[[outcome_var]][.coded0])))
            }

            # The event hierarchy is implemented only in the multi-event
            # branch below. Requesting it here used to be read and then
            # silently discarded, so the user got no hierarchy and no hint
            # that the option had been ignored.
            if (isTRUE(self$options$useHierarchy)) {
                private$.addHtmlMessage(
                    "warning",
                    .("Event hierarchy not applied"),
                    .("Event hierarchy is only available for overall, cause-specific and competing-risk coding with Multiple Event Levels enabled. It was requested but has been ignored for this analysis, and the outcome is unchanged."))
            }
            list(mydata = mydata, diagnostics = diagnostics, applied = applied)
        },

        .codeMultipleOutcome = function(mydata, input_mydata, outcome_var, id_var, labelled_data, analysistype, diagnostics, applied) {
            # Multiple event types
            outcome1 <- input_mydata[[outcome_var]]
            dod <- self$options$dod
            dooc <- self$options$dooc
            awd <- self$options$awd
            awod <- self$options$awod

            # Note: Validation of required level selections is now handled in .run()
            # with helpful notices instead of hard errors

            # os/cause/compete share their semantics with the four survival
            # analyses, so they go through the shared coder -- which is where
            # the "every observed level must be assigned" check lives. Without
            # it, an unassigned level became NA and jmvcore::naOmit() then
            # deleted those patients, shrinking the denominator silently.
            # multistate is unique to this analysis and stays local.
            if (analysistype %in% c('os', 'cause', 'compete')) {

                res <- .defineEventIndicator(
                    outcome      = outcome1,
                    multievent   = TRUE,
                    analysistype = switch(analysistype, os = "overall", analysistype),
                    dod = dod, dooc = dooc, awd = awd, awod = awod,
                    outcome_name = self$options$outcome
                )

                if (!is.null(res$error))
                    jmvcore::reject(res$error)

                private$.eventRecode <- res
                mydata[["myoutcome"]] <- res$status
                private$.causeFactor <- res$status_factor

                diagnostics$multievent_coding <- sprintf(
                    .("%s: %d event(s), %d censored, %d competing, %d missing."),
                    .estimandLabel(res$estimand), res$n_event, res$n_censored,
                    res$n_competing, res$n_missing)

            } else if (analysistype == 'multistate') {

                # DUPLICATE ASSIGNMENT. This is the only multi-event path that
                # does not go through .defineEventIndicator(), so it did not get
                # that function's duplicate check (R/utils-eventindicator.R). The four
                # writes below are sequential, so assigning one level to two state
                # slots silently lets the LAST write win and the patient lands in
                # the wrong state -- with the Summary then printing two
                # contradictory lines about the same level. `unmapped` cannot
                # catch it: a duplicated level IS mapped, just twice. The same
                # configuration under `compete` is correctly rejected.
                .slots <- list(awod = awod, awd = awd, dod = dod, dooc = dooc)
                .filled <- unlist(.slots[vapply(.slots,
                                   function(b) !is.null(b) && length(b) > 0, logical(1))],
                                  use.names = FALSE)
                .dupes <- unique(.filled[duplicated(.filled)])
                if (length(.dupes) > 0)
                    jmvcore::reject(.fmt(
                        .("Each outcome level may be assigned to only one state. Assigned to more than one: {levels}."),
                        levels = paste(.dupes, collapse = ", ")))

                unmapped <- setdiff(as.character(unique(outcome1[!is.na(outcome1)])),
                                    as.character(c(dod, dooc, awd, awod)))
                if (length(unmapped) > 0)
                    jmvcore::reject(.fmt(
                        .("Outcome level(s) not assigned to any state: {levels}. Assign every level to one of the four states; unassigned levels would otherwise be dropped from the analysis."),
                        levels = paste(unmapped, collapse = ", ")))

                # Multistate model: Different states given different codes
                mydata[["myoutcome"]] <- NA_integer_
                mydata[["myoutcome"]][!is.na(outcome1) & outcome1 == awod] <- 0  # Baseline state
                mydata[["myoutcome"]][!is.na(outcome1) & outcome1 == awd]  <- 1  # Disease state
                mydata[["myoutcome"]][!is.na(outcome1) & outcome1 == dod]  <- 2  # Death from disease
                mydata[["myoutcome"]][!is.na(outcome1) & outcome1 == dooc] <- 3  # Death from other causes

                diagnostics$multistate_coding <- .("Multistate: Healthy (0), Disease (1), Death-disease (2), Death-other (3)")

            }

            # FIX: Verify that recoding actually worked (not all NAs)
            # This catches cases where selected levels don't match any data values
            n_recoded <- sum(!is.na(mydata[["myoutcome"]]))
            if (n_recoded == 0) {
                jmvcore::reject(.fmt(
                    .('Outcome recoding failed: all values are NA. This usually means the selected outcome levels ("{dod}", "{dooc}", "{awd}", "{awod}") do not match the actual values in your data. Available values in outcome variable: {available}. Please verify your level selections are correct.'),
                    dod = dod, dooc = dooc, awd = awd, awod = awod,
                    available = paste(unique(outcome1[!is.na(outcome1)]), collapse = ", ")))
            } else if (n_recoded < length(outcome1) * 0.5) {
                # LOSING HALF THE COHORT NEEDS A NOTICE, NOT A warning().
                # An unrecoded row becomes NA and jmvcore::naOmit() then deletes
                # it, so the denominator shrinks without the numbers ever saying
                # so. The two places this was reported both fail the user: R
                # warnings land in the undifferentiated "Analysis Notes" panel
                # among package chatter, and `diagnostics$recoding_warning` goes
                # to a Diagnostics table that is OFF BY DEFAULT.
                pct_lost <- round((1 - n_recoded / length(outcome1)) * 100, 1)
                # Blaming the level selections here would be wrong: both
                # multi-event coders reject an unassigned level outright, so by
                # the time execution reaches this line every OBSERVED level is
                # mapped and the loss is missing data in the outcome column.
                private$.addHtmlMessage(
                    "strong_warning",
                    .("Most rows have no usable outcome"),
                    sprintf(
                        .("Only %d of %d row(s) (%.1f%%) have an outcome value; the other %.1f%% are missing in the outcome variable and are dropped from every number below, so the denominator is smaller than your dataset and any percentage is over the survivors of that filtering. The levels you assigned (%s) cover every value that IS present, so this is missing data rather than a mis-selected level. Check that the outcome column is complete before reporting these numbers."),
                        n_recoded, length(outcome1),
                        n_recoded / length(outcome1) * 100, pct_lost,
                        paste(unique(c(private$.lvlOrUnset(dod), private$.lvlOrUnset(dooc),
                                       private$.lvlOrUnset(awd), private$.lvlOrUnset(awod))),
                              collapse = ", ")))
                diagnostics$recoding_warning <- sprintf(.("Only %d/%d (%.1f%%) outcomes successfully recoded"),
                                                         n_recoded, length(outcome1),
                                                         n_recoded / length(outcome1) * 100)
            }


            state <- private$.applyOutcomeHierarchy(mydata, input_mydata, id_var,
                labelled_data, diagnostics, applied)
            mydata <- state$mydata
            diagnostics <- state$diagnostics
            applied <- state$applied
            list(mydata = mydata, diagnostics = diagnostics, applied = applied)
        },

        # A timed priority can resolve a tie only if every death time is observed.
        # Include the patient's other rows so no censored history survives alone.
        .conflictingDeathRows = function(keys, status, time) {
            both <- intersect(keys[status %in% 1L], keys[status %in% 2L])
            if (!length(both)) return(integer())
            deaths <- which(status %in% c(1L, 2L) & keys %in% both)
            first <- deaths[match(keys[deaths], keys[deaths])]
            conflict <- is.na(time[deaths]) | is.na(time[first]) | time[deaths] != time[first]
            affected <- unique(keys[deaths[conflict]])
            which(keys %in% affected)
        },

        .applyOutcomeHierarchy = function(mydata, input_mydata, id_var, labelled_data, diagnostics, applied) {
            # Apply event hierarchy if specified
            if (self$options$useHierarchy) {
                # If multiple events could be coded for the same patient, apply hierarchy
                highest_priority <- self$options$eventPriority
                # `min: 1` in the .a.yaml is enforced by the GUI and by the
                # generated wrapper, but NOT by Options$new(), so a programmatic
                # caller can still pass 0 -- which makes "censored" outrank every
                # event and erases them all. The .a.yaml text promises this is
                # impossible; make that true wherever the value arrives from.
                if (!is.null(highest_priority) && isTRUE(highest_priority < 1)) {
                    jmvcore::reject(.fmt(
                        .("Priority Event Type must be 1 or greater (it is {value}). Code 0 is the censored/baseline code, so giving it priority would make censoring outrank every event and remove them all."),
                        value = highest_priority))
                }
                if (is.null(id_var)) {
                    diagnostics$hierarchy <- .("Event hierarchy not applied: it needs a Patient ID to find a patient's repeated records, and none is selected. These results are identical to leaving it switched off.")
                    private$.addHtmlMessage("warning", .("Event hierarchy not applied"), diagnostics$hierarchy)
                }
                if (!is.null(id_var) && !is.null(highest_priority)) {
                    # The input ID may itself be named myoutcome, which the recode
                    # has already overwritten. Keep real and missing IDs disjoint.
                    .ids <- as.character(input_mydata[[id_var]])
                    .no_id <- is.na(.ids) | !nzchar(trimws(.ids))
                    .keys <- match(.ids, .ids)
                    .keys[.no_id] <- -which(.no_id)
                    mydata[[".hier_id"]] <- .keys

                    # Validate that there are actually duplicate IDs
                    duplicate_ids <- mydata %>%
                        dplyr::group_by(.data[[".hier_id"]]) %>%
                        dplyr::filter(dplyr::n() > 1) %>%
                        dplyr::ungroup()

                    if (nrow(duplicate_ids) == 0) {
                        # One row per patient -- which is the normal jamovi
                        # layout -- so the hierarchy has nothing to collapse
                        # and the outcome is left exactly as recoded. Stay
                        # quiet rather than implying something was applied.
                        diagnostics$hierarchy <- .("Event hierarchy not applied: each patient has a single record, so there is nothing to collapse. The outcome is unchanged.")
                    } else {
                        # Apply hierarchy
                        # `any()` returns a single value, so ifelse() returned a
                        # length-1 vector that dplyr then recycled across the whole
                        # group. For a patient with no priority event that meant
                        # every record inherited the FIRST record's code -- e.g.
                        # (2, 0) came out as (2, 2). if/else keeps `myoutcome`
                        # whole when the hierarchy does not apply.
                        # With a follow-up time supplied, keep the EARLIEST
                        # priority event per patient: mark that row and
                        # censor the patient's later rows. Without one we can
                        # only stamp every row, which back-propagates a later
                        # event onto earlier records -- the behaviour the
                        # warning below describes.
                        fu_var_h <- labelled_data$followup_var
                        has_time <- !is.null(fu_var_h) && length(fu_var_h) > 0 &&
                                    fu_var_h[1] %in% names(input_mydata)

                        # A priority code that the recode never produced makes the
                        # hierarchy a no-op -- every branch below falls through to
                        # "keep myoutcome" -- while the diagnostic still reported
                        # "Event hierarchy applied (priority: N)". Say so instead.
                        # The option is a free integer, so this is easy to hit:
                        # overall survival codes only 0/1, and a user who typed 2
                        # thinking of competing risks gets silence.
                        .mo_vals <- mydata[["myoutcome"]]
                        present_codes <- sort(unique(.mo_vals[!is.na(.mo_vals)]))

                        # THE SAME REFUSAL THE ADMIN-CENSORING PATH MAKES.
                        # The recode below writes literal 0 to every non-priority
                        # row (`TRUE ~ 0`). Under the multistate coding 0 is
                        # "Alive without disease" -- a clinical state, not a
                        # censoring indicator -- so a patient who was Alive WITH
                        # disease is silently rewritten as disease-free, and a
                        # competing event (2) recorded before the priority event
                        # is erased. Measured: rows (AWD, DOD) for one patient at
                        # priority 2 came out 0, 2 -- the disease state gone.
                        # The administrative-censoring block refuses exactly this
                        # a few hundred lines below; the hierarchy had no such
                        # guard, which is the inconsistency this closes.
                        if (identical(self$options$analysistype, "multistate")) {
                            diagnostics$hierarchy <- .("Event hierarchy NOT applied: the multistate coding has no censored code (0 means 'alive without disease', a state rather than a censoring indicator), so collapsing a patient's non-priority rows to 0 would relabel them into the baseline state rather than censor them. No record was changed.")
                            private$.addHtmlMessage(
                                "warning",
                                .("Event hierarchy not applied"),
                                .("The multistate coding has no censored code - 0 means 'alive without disease', a clinical state - so collapsing repeated records to 0 would erase real disease states rather than censor them. Nothing was changed. Reduce the data to one row per patient before this analysis, or use an analysis type whose 0 code means censored."))
                            applied$hierarchy <- FALSE
                        } else if (!(highest_priority %in% present_codes) &&
                                   length(present_codes) > 0) {
                            diagnostics$hierarchy <- sprintf(
                                .("Event hierarchy NOT applied: the priority event code %s does not occur in the recoded outcome, which contains only %s. No record was changed. Set Priority Event Type to one of the codes actually produced by this analysis type."),
                                highest_priority, paste(present_codes, collapse = ", "))
                            private$.addHtmlMessage(
                                "warning",
                                .("Event hierarchy not applied"),
                                sprintf(
                                    .("The priority event code %s does not occur in the recoded outcome (the codes produced here are %s), so the event hierarchy changed nothing. Set Priority Event Type to one of those codes."),
                                    highest_priority, paste(present_codes, collapse = ", ")))
                            applied$hierarchy <- FALSE
                        } else

                        if (has_time) {
                            mydata[[".hier_t"]] <- jmvcore::toNumeric(input_mydata[[fu_var_h[1]]])
                            if (identical(self$options$analysistype, "compete")) {
                                rows <- private$.conflictingDeathRows(
                                    .keys, .mo_vals, mydata[[".hier_t"]])
                                if (length(rows)) {
                                    ids <- unique(.keys[rows])
                                    mydata[["myoutcome"]][rows] <- NA_integer_
                                    applied$conflict_rows <- rows
                                    duplicate_ids <- duplicate_ids[
                                        !duplicate_ids[[".hier_id"]] %in% ids, , drop = FALSE]
                                    applied$conflict_note <- .fmt(
                                        .("Excluded all {rows} record(s) for {patients} patient(s) with different causes of death and unequal or missing follow-up times."),
                                        rows = length(rows), patients = length(ids))
                                    review <- .fmt(
                                        .("Affected rows (first 10 shown) include {rows}. Check patient IDs, causes of death and follow-up times against the source records before proceeding."),
                                        rows = paste(utils::head(private$.outcomeRowNumbers()[rows], 10L),
                                                     collapse = ", "))
                                    title <- .("Conflicting causes of death")
                                    detail <- paste(applied$conflict_note, review)
                                    # An empty cohort cannot support a zero-event estimate.
                                    if (all(is.na(mydata[["myoutcome"]])))
                                        jmvcore::reject(paste0(title, ". ", detail))
                                    private$.addHtmlMessage("strong_warning", title, detail)
                                }
                            }
                            mydata <- mydata %>%
                                dplyr::group_by(.data[[".hier_id"]]) %>%
                                dplyr::mutate(
                                    .has_pri = any(!is.na(myoutcome) & myoutcome == highest_priority),
                                    .first_pri = suppressWarnings(min(
                                        .hier_t[!is.na(myoutcome) & myoutcome == highest_priority], na.rm = TRUE)),
                                    .pri_idx = if (is.finite(.first_pri[1L]))
                                        which(!is.na(myoutcome) & myoutcome == highest_priority &
                                              !is.na(.hier_t) & .hier_t == .first_pri)[1L]
                                    else if (.has_pri[1L])
                                        which(!is.na(myoutcome) & myoutcome == highest_priority)[1L]
                                    else NA_integer_,
                                    myoutcome = dplyr::case_when(
                                        !.has_pri                               ~ myoutcome,
                                        dplyr::row_number() == .pri_idx         ~ highest_priority,
                                        is.na(myoutcome)                        ~ myoutcome,
                                        # When all priority records for a patient lack a time, keep the
                                        # first priority row and censor duplicate undated priority rows
                                        # so duplicate events are not left uncollapsed.
                                        !is.finite(.first_pri) & myoutcome == highest_priority ~ 0,
                                        !is.finite(.first_pri)                  ~ myoutcome,
                                        # `TRUE ~ 0` here overwrote EVERY other row,
                                        # earlier ones included -- so a competing
                                        # event (code 2) recorded BEFORE the priority
                                        # event was erased to censored, and under a
                                        # competing-risks coding that is a
                                        # substantive statistical error, not a
                                        # bookkeeping one. It also made the notice
                                        # below ("their later rows were censored")
                                        # false. Censor only tied or later rows (and
                                        # any undated duplicate priority-event row)
                                        # once the first priority record is retained;
                                        # leave strictly earlier records as coded.
                                        myoutcome == highest_priority & is.na(.hier_t) ~ 0,
                                        !is.na(.hier_t) & .hier_t >= .first_pri ~ 0,
                                        TRUE                                    ~ myoutcome
                                    )
                                ) %>%
                                dplyr::ungroup() %>%
                                dplyr::select(-".has_pri", -".first_pri", -".pri_idx", -".hier_t")
                        } else {
                            mydata <- mydata %>%
                                dplyr::group_by(.data[[".hier_id"]]) %>%
                                dplyr::mutate(
                                    myoutcome = if (any(myoutcome == highest_priority, na.rm = TRUE))
                                        ifelse(is.na(myoutcome), myoutcome, highest_priority)
                                    else
                                        myoutcome
                                ) %>%
                                dplyr::ungroup()
                        }

                        n_affected <- duplicate_ids %>%
                            dplyr::filter(!is.na(myoutcome) & myoutcome == highest_priority) %>%
                            dplyr::distinct(.data[[".hier_id"]]) %>%
                            nrow()

                        # The hierarchy stamps the priority code onto EVERY row
                        # belonging to a patient who has it on any row. It does
                        # not collapse the patient to one record and it cannot
                        # order the rows, because this analysis has no
                        # follow-up-time variable. So if a patient's rows are
                        # successive time points, an event occurring at the LAST
                        # one is written back onto the earlier ones -- which,
                        # fed into a survival model, would move the event
                        # earlier in time. Anyone using long-format data needs
                        # to know that before they trust the output.
                        # Only report success when the priority code actually
                        # exists; otherwise the guard above already explained why
                        # nothing happened, and this would overwrite it.
                        # BRACED deliberately: without the braces this guarded only
                        # the diagnostics assignment, and the two .addHtmlMessage()
                        # calls below still told the user the priority code "has
                        # been written to EVERY one of their rows" on a run where
                        # the hierarchy provably changed nothing.
                        hierarchy_ran <- !identical(self$options$analysistype, "multistate") &&
                                         highest_priority %in% present_codes
                        if (length(applied$conflict_rows) && !n_affected) {
                            diagnostics$hierarchy <- applied$conflict_note
                            hierarchy_ran <- FALSE
                        }
                        if (hierarchy_ran) {
                        diagnostics$hierarchy <- sprintf(
                            .("Event hierarchy applied (priority: %s) to %d patient(s) with multiple records."),
                            highest_priority, n_affected)
                        if (length(applied$conflict_rows))
                            diagnostics$hierarchy <- paste(diagnostics$hierarchy, applied$conflict_note)

                        # Duplicate IDs mean long-format data, which is the
                        # only situation where this option does anything --
                        # and the one where it can do harm. Say plainly what
                        # it did and what the consequence is, as a visible
                        # warning rather than a diagnostic the user may never
                        # open.
                        if (has_time) {
                            private$.addHtmlMessage(
                                "warning",
                                .("Event hierarchy applied using follow-up time"),
                                sprintf(
                                    .("%d patient(s) have more than one row. For each, the EARLIEST record carrying the priority outcome (%s) was kept as the event and their tied or later rows were censored, so the event is not moved earlier in time. However, this analysis does not collapse the dataset to one row per patient: passing multiple rows per patient into an unclustered survival analysis (Surv(time, status)) treats repeated rows as independent subjects and double-counts censored person-time. Reduce your data to one row per patient (or use a clustered/counting-process model) before running downstream survival analyses."),
                                    n_affected, highest_priority))
                        } else {
                            private$.addHtmlMessage(
                                "warning",
                                .("Event hierarchy applied to repeated patient records"),
                                sprintf(
                                    .("%d patient(s) have more than one row. For each of them the priority outcome (%s) has been written to EVERY one of their rows. Because this analysis has no follow-up-time variable it cannot order those rows, so if they are successive time points a later event is copied back onto the earlier ones - which in a survival model would place the event earlier than it happened, and count it once per row. Reduce your data to one row per patient (keeping the earliest priority event and its date) before using this option."),
                                    n_affected, highest_priority))
                        }
                        if (any(.no_id))
                            private$.addHtmlMessage(
                                "warning",
                                .("Rows without a patient ID"),
                                .fmt(.("{n} row(s) have no patient ID, so they were left out of the event hierarchy and kept as coded."),
                                     n = sum(.no_id)))
                        }
                        applied$hierarchy <- hierarchy_ran
                    }
                    mydata[[".hier_id"]] <- NULL
                }
            }
            list(mydata = mydata, diagnostics = diagnostics, applied = applied)
        },

        .applyOutcomeIntervals = function(mydata, input_mydata, labelled_data, diagnostics, applied) {
            # Apply interval censoring if specified
            # A ticked checkbox whose partner variable is missing produced output
            # byte-identical to leaving it unticked, with no notice and no diagnostic
            # row -- the guard sat on the whole block, so nothing ran at all.
            if (self$options$intervalCensoring &&
                (is.null(self$options$intervalStart) || is.null(self$options$intervalEnd))) {
                diagnostics$interval_censoring <- .("Interval censoring NOT applied: both an Interval Start and an Interval End variable are required, and at least one was not selected.")
                private$.addHtmlMessage(
                    "warning",
                    .("Interval censoring not applied"),
                    .("Interval censoring is switched on but needs BOTH an Interval Start and an Interval End variable; at least one is not selected, so nothing was done and these results are identical to leaving it switched off."))
            }

            if (self$options$intervalCensoring && !is.null(self$options$intervalStart) && !is.null(self$options$intervalEnd)) {
                # Get interval variables from cached labels
                start_var <- labelled_data$interval_start_var
                end_var <- labelled_data$interval_end_var

                if (length(start_var) > 0 && length(end_var) > 0) {
                    # Add interval variables to output for use with survival::Surv()
                    mydata[["interval_L"]] <- input_mydata[[start_var[1]]]
                    mydata[["interval_R"]] <- input_mydata[[end_var[1]]]

                    # An interval must run forwards. Surv(type="interval2") requires
                    # left <= right; hand it an inverted pair and it errors, or worse
                    # silently produces a nonsense interval. Nothing checked this, so
                    # a swapped pair of columns was reported as "Interval endpoints
                    # prepared" and the Summary claimed interval censoring was in use.
                    # `jmvcore::toNumeric()` alone made this check DEAD CODE for
                    # the columns most likely to be used here. intervalStart and
                    # intervalEnd carry no `permitted:`, so unlike followupTime they
                    # accept a date or a text column -- and toNumeric is a no-op on
                    # both, so `.il`/`.ir` came back all-NA, `.inv` was 0, and a
                    # swapped pair of date columns was reported as "Interval
                    # endpoints prepared" with no warning at all.
                    lower <- mydata[["interval_L"]]
                    upper <- mydata[["interval_R"]]
                    .l_s <- private$.intervalScale(lower)
                    .r_s <- private$.intervalScale(upper)
                    .il <- .l_s$v
                    .ir <- .r_s$v
                    .inv <- sum(!is.na(.il) & !is.na(.ir) & .il > .ir)
                    # An absent endpoint can encode one-sided censoring. A failed
                    # conversion must never be mistaken for an open endpoint.
                    invalid <- sum((!is.finite(.il) & !is.finite(.ir)) |
                        (is.na(.il) & !is.na(lower)) | (is.na(.ir) & !is.na(upper)) |
                        is.nan(.il) | is.nan(.ir) | .il %in% Inf | .ir %in% -Inf)
                    # A date start against a numeric end is not an interval, and
                    # comparing them says nothing -- the same cross-scale problem the
                    # administrative cut-off refuses on.
                    .kind_mismatch <- (!all(is.na(lower)) && !all(is.na(upper)) &&
                        !identical(.l_s$kind, .r_s$kind)) ||
                        (!all(is.na(lower)) && .l_s$kind == "unreadable") ||
                        (!all(is.na(upper)) && .r_s$kind == "unreadable")
                    # type = "interval2" takes exactly two endpoints and infers
                    # the censoring type from them (NA on the left = left-censored,
                    # NA on the right = right-censored, equal = exact). Passing a
                    # third event argument, as this guidance used to, fails with
                    # "Wrong number of args for this type of survival data".
                    #
                    # These two columns are computed here but NOT written to the
                    # spreadsheet: this analysis has a single Output slot and it
                    # carries the recoded outcome. Say so rather than implying a
                    # column the user will go looking for.
                    diagnostics$interval_censoring <- .("Interval endpoints prepared (not written to the spreadsheet - this analysis exports only the recoded outcome). In survival analysis use Surv(<start>, <end>, type='interval2') with your two interval columns; note interval2 takes two time arguments and no event argument.")
                    applied$interval <- TRUE

                    if (.kind_mismatch) {
                        diagnostics$interval_censoring <- sprintf(
                            .("Interval censoring NOT prepared: the interval start is a %s and the interval end is a %s, so they are not on the same scale and the interval cannot be checked or used. Supply both endpoints as the same kind of column, in the same units and from the same origin."),
                            .l_s$kind, .r_s$kind)
                        private$.addHtmlMessage(
                            "warning",
                            .("Interval endpoints not on the same scale"),
                            paste0(diagnostics$interval_censoring, " ",
                                   if ("unreadable" %in% c(.l_s$kind, .r_s$kind)) paste0(
                                       .("Text dates are read only when written year first (for example 2021-12-31)."), " "),
                                   .("These results are identical to leaving interval censoring switched off.")))
                        applied$interval <- FALSE
                    } else if (invalid > 0L) {
                        diagnostics$interval_censoring <- .fmt(
                            .("Interval censoring NOT prepared. Check {count} row(s) with unreadable bounds or no finite endpoint. Each row needs at least one observed bound. Leave only the open side missing for one-sided censoring."),
                            count = invalid)
                        private$.addHtmlMessage(
                            "warning", .("Invalid interval endpoints"), diagnostics$interval_censoring)
                        applied$interval <- FALSE
                    } else if (.inv > 0) {
                        diagnostics$interval_censoring <- sprintf(
                            .("Interval censoring: %d row(s) have a start later than their end, so the interval runs backwards. Surv(type='interval2') requires start <= end. Check that the two columns are the right way round."),
                            .inv)
                        private$.addHtmlMessage(
                            "warning",
                            .("Interval endpoints run backwards"),
                            sprintf(
                                .("%d row(s) have an interval start later than their interval end. An interval must run forwards - Surv(type='interval2') requires start <= end - so these rows cannot be used as they stand. Check that the Interval Start and Interval End variables are not swapped."),
                                .inv))
                        applied$interval <- FALSE
                    }
                } else {
                    diagnostics$interval_censoring <- .("Interval censoring: variables not found in dataset")
                }
            }
            list(mydata = mydata, diagnostics = diagnostics, applied = applied)
        },

        .applyOutcomeAdministration = function(mydata, input_mydata, labelled_data, analysistype, diagnostics, applied) {
            # Same silent no-op as interval censoring above.
            if (self$options$adminCensoring && is.null(self$options$adminDate)) {
                diagnostics$admin_censoring <- .("Administrative censoring was not applied. Select an Administrative Censoring Time variable.")
                private$.addHtmlMessage(
                    "warning",
                    .("Administrative censoring not applied"),
                    .("No Administrative Censoring Time variable is selected. Follow-up times and event statuses are unchanged. Select a cut-off time measured from the same origin and in the same units as Follow-up Time."))
            }

            # Handle administrative censoring if specified
            if (self$options$adminCensoring && !is.null(self$options$adminDate)) {
                # Get admin date variable using cached labels
                admin_date_var_name <- self$options$adminDate

                # Find the admin date variable in cached labels
                admin_date_var <- labelled_data$admin_date_var

                if (length(admin_date_var) > 0) {
                    mydata[["admin_censor_date"]] <- input_mydata[[admin_date_var[1]]]

                    # With a follow-up time supplied we can actually apply the
                    # cut-off: truncate follow-up at it and reset the status of
                    # anyone whose event falls after it. Without one this can only
                    # record the date, which is what it used to do while implying
                    # more.
                    fu_var <- labelled_data$followup_var

                    if (!is.null(fu_var) && length(fu_var) > 0 && fu_var[1] %in% names(input_mydata)) {
                        # as.numeric() explicitly, not jmvcore::toNumeric() alone:
                        # toNumeric is a NO-OP on a Date/character column (it only
                        # unwraps a `values` attribute), so `cut` stayed a Date here and
                        # every later arithmetic comparison silently coerced it to a day
                        # count. Coercing up front makes the scale explicit, which is
                        # what the mismatch guard below has to reason about.
                        # COMPARABLE SCALES, DECIDED BY TYPE -- NOT BY MAGNITUDE.
                        # `fu > cut` only means anything if both sides are on the same
                        # scale, and the two ways to get this wrong are both real:
                        # a DURATION against a DATE (a date as a number is a day count
                        # since 1970 -- 18992 for 2021-12-31 -- so "59 months > 18992"
                        # is never TRUE and the cut-off silently never fires), and a
                        # FACTOR column, where as.numeric() returns LEVEL INDICES
                        # (1, 2, 3...) rather than anything temporal, truncating every
                        # follow-up to a tiny integer.
                        #
                        # A magnitude heuristic cannot separate these. It was tried --
                        # "refuse when the cut-off is more than 10x the largest
                        # follow-up" -- and it fails in BOTH directions: follow-up in
                        # DAYS against a date is only a 5x ratio, so a real mismatch
                        # passed; while a surgical registry whose per-patient
                        # administrative window is legitimately in the same units was
                        # refused with a message telling the user to do what they had
                        # already done. Classify the columns instead.
                        fu_s  <- private$.timeScale(input_mydata[[fu_var[1]]])
                        # Withheld histories must not enter truncation counts or time exports.
                        excluded <- seq_along(fu_s$v) %in% applied$conflict_rows
                        fu_s$v[excluded] <- NA_real_
                        # A NEGATIVE FOLLOW-UP IS NOT A TIME.
                        # pmin() happily carries -5 through, and this analysis WRITES
                        # THAT COLUMN BACK, so the negative value lands in the
                        # spreadsheet ready to be handed to Surv() -- which rejects
                        # negative times outright. A zero survives Surv() but
                        # contributes no person-time and usually means a missing date
                        # was read as the origin rather than a same-day event.
                        # Nothing looked at this, so both passed silently.
                        .fu_raw <- fu_s$v
                        n_neg  <- sum(!is.na(.fu_raw) & .fu_raw < 0)
                        n_zero <- sum(!is.na(.fu_raw) & .fu_raw == 0)
                        if (n_neg > 0 || n_zero > 0)
                            private$.addHtmlMessage(
                                "warning",
                                .("Follow-up times are not all positive"),
                                paste0(
                                    if (n_neg > 0) paste0(sprintf(
                                        .("%d patient(s) have a NEGATIVE follow-up time, which cannot be a duration - survival functions reject it. This usually means the start and end dates are the wrong way round."),
                                        n_neg), " ") else "",
                                    if (n_zero > 0) paste0(sprintf(
                                        .("%d patient(s) have a follow-up time of zero, which contributes no person-time; check whether a missing date was read as the origin."),
                                        n_zero), " ") else "",
                                    .("These rows are truncated and written back unchanged in sign - fix them in the data before running a survival model.")))
                        cut_s <- private$.timeScale(mydata[["admin_censor_date"]])
                        fu    <- fu_s$v
                        cut   <- cut_s$v
                        keep  <- !is.na(fu) & !is.na(cut)
                        # A negative absolute date is possible; a duration before enrollment is not.
                        n_negative_cutoffs <- if (identical(cut_s$kind, "number"))
                            sum(keep & cut < 0) else 0L

                        scale_mismatch <- !identical(fu_s$kind, cut_s$kind) ||
                                          fu_s$kind == "unreadable"
                        # Nothing to compare is not success. With no row carrying both
                        # a follow-up and a cut-off, every guard below is vacuous and
                        # pmin() would leave the follow-up untouched while the analysis
                        # reported the cut-off as applied.
                        no_overlap <- sum(keep) == 0

                        # GUARD 2 -- A CENSORED CODE MUST EXIST.
                        # Censoring writes 0, but under the multistate coding 0 is
                        # "Alive without disease", a real clinical state, not censored.
                        # Applying it there RELABELS patients into the baseline state
                        # instead of censoring them, which is worse than not applying it.
                        multistate_coding <- identical(self$options$analysistype, "multistate")

                        if (scale_mismatch || no_overlap) {
                            diagnostics$admin_censoring <- if (fu_s$kind == "unreadable" || cut_s$kind == "unreadable")
                                sprintf(.("Administrative cut-off NOT applied: the %s column could not be read as a number or a date."),
                                       if (fu_s$kind == "unreadable") .("follow-up time") else .("cut-off"))
                            else if (!identical(fu_s$kind, cut_s$kind))
                                sprintf(
                                    .("Administrative cut-off NOT applied: the follow-up time is a %s and the cut-off is a %s, so they are not on the same scale and cannot be compared. The Follow-up Time field accepts numeric columns only, so express the cut-off the same way - as a duration in the same units and from the same origin as the follow-up time (for a date cut-off, that is the number of %s between each patient's start date and the cut-off date)."),
                                    fu_s$kind, cut_s$kind,
                                    if (identical(fu_s$kind, "number")) .("time units") else .("days"))
                            else
                                .("Administrative cut-off NOT applied: no row has both a follow-up time and a cut-off value, so there was nothing to compare.")
                            private$.addHtmlMessage(
                                "warning",
                                .("Administrative censoring not applied"),
                                paste0(diagnostics$admin_censoring, " ",
                                       .("These results are identical to leaving administrative censoring switched off.")))
                            applied$admin <- FALSE
                        } else if (multistate_coding) {
                            diagnostics$admin_censoring <- .("Administrative cut-off NOT applied: the multistate coding has no censored code (0 means 'alive without disease', a state rather than a censoring indicator), so censoring at the cut-off would relabel patients into the baseline state instead of censoring them. Apply the cut-off with an analysis type that has a censored code, or truncate follow-up before this analysis.")
                            private$.addHtmlMessage(
                                "warning",
                                .("Administrative censoring not applied"),
                                .("The multistate coding has no censored code - 0 means 'alive without disease', a clinical state rather than a censoring indicator - so censoring at the cut-off would relabel patients into the baseline state instead of censoring them. Nothing was changed. Use an analysis type that has a censored code, or truncate follow-up before this analysis."))
                            applied$admin <- FALSE
                        } else if (n_negative_cutoffs > 0L) {
                            diagnostics$admin_censoring <- .fmt(
                                .("Administrative censoring could not be applied because {n} row(s) have cut-off durations before the time origin. Check the input units and exclude patients whose follow-up began after the cut-off before rerunning."),
                                n = n_negative_cutoffs)
                            private$.addHtmlMessage(
                                "strong_warning",
                                .("Administrative censoring not applied"),
                                diagnostics$admin_censoring)
                            applied$admin <- FALSE
                        } else {
                            n_trunc <- sum(keep & fu > cut)
                            n_reset <- sum(keep & fu > cut & !is.na(mydata[["myoutcome"]]) &
                                           mydata[["myoutcome"]] > 0)
                            n_events_before <- sum(keep & !is.na(mydata[["myoutcome"]]) &
                                                   mydata[["myoutcome"]] > 0)
                            n_na_reset <- sum(keep & fu > cut & is.na(mydata[["myoutcome"]]))

                            # JUDGE BY CONSEQUENCE, BECAUSE UNITS CANNOT BE INFERRED.
                            # The type check above only separates a date from a number.
                            # It cannot help for the combination the GUI actually
                            # delivers: followupTime is `permitted: [numeric]`, so it
                            # is ALWAYS a number, and a numeric cut-off is a number
                            # too. Follow-up in days against a cut-off typed in months
                            # therefore passes every structural check while deleting
                            # every event -- measured: 25 deaths removed, 40 patients
                            # all truncated to 36, and a green "completed successfully"
                            # notice. A date serial imported as a number (44561) is the
                            # mirror case: nothing is truncated and the analysis still
                            # reports the cut-off as applied.
                            #
                            # No heuristic can recover the units, so refuse on the two
                            # outcomes that cannot be a real cut-off:
                            #   * it removes EVERY event -- a cut-off that leaves no
                            #     event is a unit error, not an analysis;
                            #   * it truncates EVERY patient -- the cut-off precedes
                            #     the whole cohort's follow-up.
                            # Anything short of that is applied, but never silently:
                            # the impact is stated in a visible notice, not only in a
                            # Diagnostics table that is off by default.
                            # ROWS THE CUT-OFF COULD NOT REACH ARE NOT "UNAFFECTED".
                            # `keep` drops any row missing a follow-up time or a
                            # cut-off, and those rows keep their full follow-up AND
                            # their event. That is a PARTIAL application of the cut-off:
                            # some patients are censored at it and some are not, which
                            # is exactly the immortal-time bias administrative censoring
                            # exists to remove. Every count below is over `keep` too, so
                            # the notice read "truncated for 3 of 37" and never
                            # mentioned the other 13 -- the user could not tell from any
                            # output that the cut-off had been applied to only part of
                            # the cohort.
                            n_exempt <- sum(!keep & !excluded)
                            exempt_note <- if (n_exempt > 0) paste0(" ", sprintf(
                                .("%d patient(s) were left untouched because they have no follow-up time or no cut-off value; they keep their full follow-up and their original event status, so the cut-off applies to only part of the cohort. Supply the missing values, or exclude those rows, before comparing groups."),
                                n_exempt)) else ""

                            med_fu_k <- stats::median(fu[keep], na.rm = TRUE)
                            med_cut_k <- stats::median(cut[keep], na.rm = TRUE)
                            unit_ratio_extreme <- !is.finite(med_cut_k) || med_cut_k <= 0 ||
                                (is.finite(med_fu_k) && med_fu_k / med_cut_k >= 10) ||
                                (med_cut_k > 10000 && max(fu[keep], na.rm = TRUE) < 1000)
                            wipes_all_events <- n_events_before > 0 && n_reset == n_events_before && unit_ratio_extreme
                            truncates_everyone <- sum(keep) > 0 && n_trunc == sum(keep) && unit_ratio_extreme
                            truncates_nobody <- sum(keep) > 0 && n_trunc == 0

                            if (truncates_nobody) {
                                looks_like_serial <- stats::median(cut[keep], na.rm = TRUE) > 10000 &&
                                                     max(fu[keep], na.rm = TRUE) < 1000
                                diagnostics$admin_censoring <- paste0(
                                    .("Administrative cut-off had no effect: no patient's follow-up extends beyond it, so nothing was truncated and no event status was reset."),
                                    if (looks_like_serial)
                                        paste0(" ", sprintf(.("The cut-off reads %s while follow-up reaches only %s - that is what a date looks like once it has been imported as a plain number, and it is almost certainly not in the same units as the follow-up time."),
                                                base::format(stats::median(cut[keep], na.rm = TRUE)),
                                                base::format(max(fu[keep], na.rm = TRUE))))
                                    else "")
                                private$.addHtmlMessage(
                                    if (looks_like_serial) "strong_warning" else "info",
                                    .("Administrative censoring had no effect"),
                                    paste0(diagnostics$admin_censoring, " ",
                                           .("No truncated follow-up column was written, because it would be identical to your original follow-up.")))
                                applied$admin <- FALSE
                            } else if (wipes_all_events || truncates_everyone) {
                                diagnostics$admin_censoring <- sprintf(
                                    .("Administrative cut-off NOT applied: at this cut-off %s, which cannot be right. The follow-up time and the cut-off are almost certainly in different units - follow-up runs from %s to %s and the cut-off is %s. Express the cut-off in the same units as the follow-up time, measured from the same origin."),
                                    if (wipes_all_events)
                                        sprintf(.("every one of the %d events would be reset to censored"), n_events_before)
                                    else sprintf(.("all %d patients would be truncated"), n_trunc),
                                    base::format(min(fu[keep], na.rm = TRUE)),
                                    base::format(max(fu[keep], na.rm = TRUE)),
                                    base::format(stats::median(cut[keep], na.rm = TRUE)))
                                private$.addHtmlMessage(
                                    "strong_warning",
                                    .("Administrative censoring not applied"),
                                    paste0(diagnostics$admin_censoring, " ",
                                           .("Nothing was changed; these results are identical to leaving administrative censoring switched off.")))
                                applied$admin <- FALSE
                            } else {

                            mydata[["admin_time"]] <- fu
                            mydata[["admin_time"]][keep] <- pmin(fu[keep], cut[keep])
                            # Preserve missing (NA) status: follow-up past the cut-off with missing
                            # status does not establish being event-free (especially for composite or
                            # cause-specific endpoints).
                            mydata[["myoutcome"]][keep & fu > cut & !is.na(mydata[["myoutcome"]])] <- 0
                            private$.adminTime <- mydata[["admin_time"]]

                            diagnostics$admin_censoring <- paste0(sprintf(
                                .("Administrative censoring applied at the supplied cut-off: follow-up truncated for %d patient(s); %d event(s) with a recorded time after the cut-off were reset to censored. Use the truncated follow-up time this analysis writes back, not the original follow-up column."),
                                n_trunc, n_reset), exempt_note)
                            # A recurrence-defined status has no date here, so `fu > cut` is
                            # the only test, and last-contact time erases earlier recurrences.
                            recurrence_status <- analysistype %in% c("rfs", "pfs", "dfs", "ttp")
                            private$.addHtmlMessage(
                                if (recurrence_status && n_reset > 0) "strong_warning" else "warning",
                                .("Administrative censoring applied"),
                                paste0(sprintf(
                                    .("Follow-up was truncated for %d of %d patient(s) and %d of %d event(s) with a recorded time after the cut-off were reset to censored. Check that the cut-off is in the same units as the follow-up time before using these numbers, and pair the recoded outcome with the truncated follow-up column this analysis writes back, not with your original follow-up column."),
                                    n_trunc, sum(keep), n_reset, n_events_before),
                                    if (recurrence_status) paste0(" ", .fmt(
                                        .("For {analysis}, Follow-up Time must be the time to that endpoint's event. This analysis has no recurrence date, so with a last-contact time a recurrence before the cut-off is erased when last contact falls after it."),
                                        analysis = toupper(analysistype))) else "",
                                    if (n_na_reset > 0) paste0(" ", .fmt(
                                        .("{n} row(s) with a missing status and follow-up past the cut-off were kept as missing rather than coded censored, because missing status does not establish being event-free at the cut-off."),
                                        n = n_na_reset)) else "",
                                    exempt_note))
                            applied$admin <- TRUE
                            }
                        }
                    } else {
                        diagnostics$admin_censoring <- .("Administrative Censoring Time was supplied but could not be applied without a Follow-up Time variable.")
                        private$.addHtmlMessage(
                            "warning",
                            .("Administrative censoring not applied"),
                            .("No Follow-up Time variable is selected. Follow-up times and event statuses are unchanged. Select a Follow-up Time variable measured from the same origin and in the same units as Administrative Censoring Time."))
                        applied$admin <- FALSE
                    }
                } else {
                    diagnostics$admin_censoring <- .("The selected Administrative Censoring Time variable was not found in the dataset.")
                }
            }
            list(mydata = mydata, diagnostics = diagnostics, applied = applied)
        },

        .finishOrganizedOutcomes = function(mydata, diagnostics, applied) {
            # Keep private$.eventRecode synchronized with the final recoded outcome
            # whenever event hierarchy or administrative censoring modified myoutcome,
            # so eventRecodeInfo matches outputTable, naturalSummary, and addOutcome.
            if ((isTRUE(applied$hierarchy) || isTRUE(applied$admin) ||
                 length(applied$conflict_rows)) && !is.null(private$.eventRecode)) {
                final_status <- mydata[["myoutcome"]]
                before <- private$.eventRecode
                private$.eventRecode$status     <- final_status
                private$.eventRecode$n_event    <- sum(final_status == 1, na.rm = TRUE)
                private$.eventRecode$n_censored <- sum(final_status == 0, na.rm = TRUE)
                if (isTRUE(private$.eventRecode$has_competing)) {
                    private$.eventRecode$n_competing <- sum(final_status == 2, na.rm = TRUE)
                }
                private$.eventRecode$n_missing  <- sum(is.na(final_status))
                # The coding row was written before these steps ran: state the
                # counts the analysis actually exports next to it.
                rc <- private$.eventRecode
                moved <- rc$n_censored - before$n_censored
                private$.eventRecode$n_moved_to_censored <- sum(
                    before$status %in% c(1L, 2L) & final_status == 0, na.rm = TRUE)
                # A priority event can replace a competing event without any censoring.
                if (moved != 0 || rc$n_event != before$n_event ||
                    rc$n_competing != before$n_competing || rc$n_missing != before$n_missing) {
                    final_counts <- if (isTRUE(rc$has_competing))
                        sprintf(.("Final counts after all recoding steps: %d event(s), %d censored, %d competing, %d missing."),
                                rc$n_event, rc$n_censored, rc$n_competing, rc$n_missing)
                    else
                        sprintf(.("Final counts after all recoding steps: %d event(s), %d censored, %d missing."),
                                rc$n_event, rc$n_censored, rc$n_missing)
                    # Every coding row, including the TTP and composite-endpoint rows,
                    # which otherwise keep their pre-cut-off counts.
                    coding_rows <- c("multievent_coding", "binary_check", "ttp_handling",
                                     "rfs_handling", "pfs_handling", "dfs_handling")
                    for (key in intersect(coding_rows, names(diagnostics)))
                        diagnostics[[key]] <- paste(diagnostics[[key]], final_counts)
                }
            }

            # Create a data frame with row names and recoded outcome
            df_outcome <- mydata %>% jmvcore::select("myoutcome")

            return(list(
                "df_outcome" = df_outcome,
                "mydata" = mydata,
                "diagnostics" = diagnostics,
                "applied" = applied
            ))
        },

        # `codes_present` is the set of values the recode ACTUALLY produced. It
        # decides the label width; the options only choose the wording.
        #
        # Was: the branch was chosen from the `multievent` and `analysistype`
        # OPTIONS alone. The Censored/Event/Competing hand-off path fires with
        # multievent = FALSE, so re-running this analysis on the very column it
        # exports fell into the 2-level branch and labelled every competing event
        # "Unknown (2)" -- while the Summary asserted "Alive (other levels): coded
        # as 0". The file already knows to do this: its own comment at the export
        # path says "ask the returned VECTOR, not the options branch". That fix
        # reached `private$.causeFactor` and never reached the display.
        # A TIME COLUMN'S SCALE, DECIDED BY TYPE -- NOT BY MAGNITUDE.
        # Two callers need this: administrative censoring (comparing a follow-up
        # against a cut-off) and the interval-censoring endpoint check. Both were
        # written with `jmvcore::toNumeric()`, which is a NO-OP on a Date, a factor
        # or a character column -- it only unwraps a `values` attribute -- so a date
        # column silently became a day count and a text column silently became all-NA,
        # which turned the interval "runs backwards" check into dead code.
        #
        # `as.numeric()` on a FACTOR is the mirror trap: it returns LEVEL INDICES
        # (1, 2, 3...), not anything temporal.
        #
        # A magnitude heuristic cannot separate these. It was tried -- "refuse when
        # the cut-off is more than 10x the largest follow-up" -- and it fails in BOTH
        # directions: follow-up in DAYS against a date is only a 5x ratio, so a real
        # mismatch passed; while a registry whose administrative window is legitimately
        # in the same units was refused with a message telling the user to do what they
        # had already done. Classify the column instead, and return the kind alongside
        # the values so the caller can refuse a comparison across two different kinds.
        # An unset Level option is NULL; naming it "not set" beats printing an
        # empty pair of quotes in a message whose whole job is to say which
        # selection is wrong.
        .lvlOrUnset = function(x) if (is.null(x) || !length(x) || !nzchar(x)) .("not set") else as.character(x),

        # "'Local' (3), 'Unknown' (6)": the levels present in x, with their row counts.
        .levelCounts = function(x) {
            n <- table(as.character(x))
            paste(sprintf("'%s' (%d)", names(n), as.integer(n)), collapse = ", ")
        },

        # The Level control takes one value and the test is `recurrence == level`, so a
        # third level (Local/Distant, Unknown) reaches the status as "no recurrence".
        # Which of them are recurrences cannot be guessed, so they are named instead.
        .noteRecurrenceLevels = function(recurrence, level) {
            others <- setdiff(unique(as.character(recurrence[!is.na(recurrence)])), as.character(level))
            if (length(others) > 1L)
                private$.addHtmlMessage(
                    "strong_warning",
                    .("Other recurrence levels coded as no recurrence"),
                    .fmt(.("Only recurrence/progression level '{level}' counts as an event. The other levels are {levels}, and all of them are coded as no recurrence/progression, so another kind of recurrence is not counted and an unknown status is treated as event-free. Merge the levels that are recurrences into one level and set unknown values to missing before this analysis."),
                         level = as.character(level),
                         levels = private$.levelCounts(recurrence[as.character(recurrence) %in% others])))
            others
        },

        # DFS with a recurrence variable: recurrence decides, so a patient Alive with
        # Disease and recorded without recurrence is event-free, and one Alive without
        # Disease with a recurrence is an event. Either is more often a coding error than
        # a clinical fact, so name the counts for the user to check.
        .noteDiseaseConflicts = function(outcome, recurrence_events, level) {
            oc <- as.character(outcome)
            awd <- self$options$awd
            awod <- self$options$awod
            n_awd <- if (is.null(awd)) 0L else
                sum(oc %in% as.character(awd) & recurrence_events %in% 0, na.rm = TRUE)
            n_awod <- if (is.null(awod)) 0L else
                sum(oc %in% as.character(awod) & recurrence_events %in% 1, na.rm = TRUE)
            if (n_awd + n_awod == 0L) return(invisible(NULL))
            private$.addHtmlMessage(
                "warning",
                .("Vital status and recurrence disagree - please check these patients"),
                .fmt(.("The recurrence variable decides the disease-free survival event. {nawd} patient(s) coded '{awd}' (Alive with Disease) have no recurrence recorded and are counted as event-free. {nawod} patient(s) coded '{awod}' (Alive without Disease) have recurrence level '{level}' and are counted as events. Check these rows for a coding error before reporting."),
                     nawd = n_awd, awd = if (is.null(awd)) "-" else as.character(awd),
                     nawod = n_awod, awod = if (is.null(awod)) "-" else as.character(awod),
                     level = as.character(level)))
        },

        # jamovi skips an empty Html update, so a blank panel is an empty div.
        .clearPanels = function() {
            for (panel in c("summary", "eventRecodeInfo", "naturalSummary"))
                self$results[[panel]]$setContent("<div></div>")
        },

        # Administrative cutoffs use civil dates. Interval ordering must also
        # preserve the clock, including offsets and fractional seconds.
        .intervalScale = function(x) {
            if (inherits(x, "POSIXt"))
                return(list(v = as.numeric(as.POSIXct(x)), kind = "timestamp"))
            if (!is.character(x) && !is.factor(x)) return(private$.timeScale(x))
            text <- trimws(as.character(x))
            date <- "^[0-9]{4}[-/][0-9]{1,2}[-/][0-9]{1,2}"
            clock <- grepl(paste0(date, "[ T][0-9]"), text)
            if (any(clock)) {
                # Use one explicit precision and a common origin for both bounds.
                value <- rep(NA_real_, length(x))
                pattern <- paste0(date, "[ T][0-9]{1,2}:[0-9]{2}",
                                  "(:[0-9]{2}(\\.[0-9]+)?)?(Z|[+-][0-9]{2}:?[0-9]{2})?$")
                fields <- .dateClockFields(text)
                for (fmt in c("ymd_hm", "ymd_hms")) {
                    n <- if (fmt == "ymd_hm") 2L else 3L
                    rows <- which(grepl(pattern, text) & fields == n)
                    if (length(rows))
                        value[rows] <- as.numeric(.parseDateText(text[rows], fmt, tz = "UTC"))
                }
                return(list(v = value, kind = "timestamp"))
            }
            scale <- private$.timeScale(text)
            if (scale$kind == "date") scale$v[!grepl(paste0(date, "$"), text)] <- NA_real_
            scale
        },

        .timeScale = function(x) {
            if (inherits(x, "Date"))
                return(list(v = as.numeric(x), kind = "date"))
            if (inherits(x, "POSIXct") || inherits(x, "POSIXlt")) {
                # as.Date() on a POSIXct defaults to tz = "UTC", NOT the timestamp's
                # own zone, so an evening timestamp west of Greenwich rolls forward a
                # day: 2021-12-31 23:00 New York becomes 2022-01-01. A cut-off off by
                # one day silently moves every patient recorded that evening across it.
                tz <- attr(x, "tzone")
                tz <- if (is.null(tz) || !nzchar(tz[1])) Sys.timezone() else tz[1]
                if (is.na(tz)) tz <- "UTC"
                return(list(v = as.numeric(as.Date(x, tz = tz)), kind = "date"))
            }
            if (is.factor(x)) x <- as.character(x)
            if (is.character(x)) {
                n <- suppressWarnings(as.numeric(x))
                year_first <- grepl("^\\s*[0-9]{4}[-/][0-9]{1,2}[-/][0-9]{1,2}", x)
                d <- rep(as.Date(NA), length(x))
                d[year_first] <- suppressWarnings(
                    as.Date(gsub("/", "-", trimws(x[year_first]), fixed = TRUE), format = "%Y-%m-%d"))
                n_num <- sum(!is.na(n))
                n_date <- sum(!is.na(d))
                # Compare parsed counts so a single stray numeric missing code (e.g., "999")
                # inside an ISO date column cannot reclassify all dates as numbers.
                if (n_date > 0L && n_date >= n_num) return(list(v = as.numeric(d), kind = "date"))
                if (n_num > 0L) return(list(v = n, kind = "number"))
                return(list(v = rep(NA_real_, length(x)), kind = "unreadable"))
            }
            list(v = suppressWarnings(as.numeric(jmvcore::toNumeric(x))), kind = "number")
        },

        .getOutcomeLabel = function(value, analysistype, multievent, codes_present = NULL) {
            val_str <- as.character(value)

            # A 2-level branch cannot describe a vector containing 2 or 3, or a
            # competing-risks hand-off whose competing events were censored away.
            if (!is.null(private$.causeFactor) && !analysistype %in% c('multistate', 'compete')) {
                multievent <- TRUE
                analysistype <- 'compete'
            }
            if (!is.null(codes_present)) {
                mx <- suppressWarnings(max(as.numeric(codes_present), na.rm = TRUE))
                if (is.finite(mx) && mx > 1) {
                    multievent <- TRUE
                    if (!analysistype %in% c('multistate', 'compete'))
                        analysistype <- if (mx >= 3) 'multistate' else 'compete'
                }
            }

            if (multievent && analysistype == 'multistate') {
                switch(val_str,
                       "0" = .("Disease-free (0)"),
                       "1" = .("Disease state (1)"),
                       "2" = .("Death from disease (2)"),
                       "3" = .("Death from other causes (3)"),
                       .fmt(.("Unknown ({value})"), value = value))
            } else if (multievent && analysistype == 'compete') {
                switch(val_str,
                       "0" = .("Censored (0)"),
                       "1" = .("Disease event (1)"),
                       "2" = .("Competing event (2)"),
                       .fmt(.("Unknown ({value})"), value = value))
            } else {
                switch(val_str,
                       "0" = .("Censored (0)"),
                       "1" = .("Event (1)"),
                       .fmt(.("Unknown ({value})"), value = value))
            }
        },

        .showGlossary = function() {
            glossary_html <- paste0(
                "<div style='background-color: rgba(155, 155, 155, 0.06); padding: 15px; border-radius: 8px; color: inherit;'><h4>",
                .("Survival Analysis Glossary"),
                "</h4><dl><dt><b>",
                .("Overall Survival (OS)"),
                "</b></dt><dd>",
                .("Time from diagnosis/treatment to death from any cause. Patients alive at last follow-up are censored."),
                "</dd><dt><b>",
                .("Cause-Specific Survival"),
                "</b></dt><dd>",
                .("Time to death from the disease of interest. Deaths from other causes are censored (treated as non-events)."),
                "</dd><dt><b>",
                .("Competing Risks"),
                "</b></dt><dd>",
                .("Analysis accounting for multiple types of events (e.g., disease death vs. other death). Competing events prevent the event of interest from occurring."),
                "</dd><dt><b>",
                .("Recurrence-Free Survival (RFS)"),
                "</b></dt><dd>",
                .("Time to disease recurrence or death. Used for cancers after curative treatment. Published definitions differ on which deaths count, so state yours. Here the selection decides: with one Event Level only that level counts as death; with Multiple Event Levels every death category counts."),
                "</dd><dt><b>",
                .("Progression-Free Survival (PFS)"),
                "</b></dt><dd>",
                .("Time to disease progression or death from any cause. Common endpoint in oncology trials. Use Multiple Event Levels when the outcome has more than one death category; with one Event Level only that level counts as death."),
                "</dd><dt><b>",
                .("Disease-Free Survival (DFS)"),
                "</b></dt><dd>",
                .("Time to recurrence or death from any cause. Use Multiple Event Levels when the outcome has more than one death category; with one Event Level only that level counts as death. Alive with Disease also counts as an event under Multiple Event Levels when no recurrence variable is selected; with one, the recurrence variable decides. A second primary cancer counts only if it is coded in the recurrence variable."),
                "</dd><dt><b>",
                .("Time to Progression (TTP)"),
                "</b></dt><dd>",
                .("Time to disease progression only. Deaths without progression are censored."),
                "</dd><dt><b>",
                .("Multistate Model"),
                "</b></dt><dd>",
                .("Assigns each patient a state code (disease-free, disease, death from disease, death from other causes). Fitting an actual multistate model additionally needs transition times and a subject identifier in long format, which this analysis does not produce."),
                "</dd><dt><b>",
                .("Censoring"),
                "</b></dt><dd>",
                .("Incomplete observation of survival time (patient still alive, lost to follow-up, or event not observed)."),
                "</dd><dt><b>",
                .("Event Hierarchy"),
                "</b></dt><dd>",
                .("When multiple events occur for the same patient, prioritize one event type over others."),
                "</dd></dl></div>")

            self$results$glossary$setContent(glossary_html)
        },

        .todo = function() {
            todo <- paste0(
                "<br>",
                .("Welcome to Enhanced Outcome Organizer"),
                " <br><br> ",
                .("This tool helps you prepare outcome variables for various types of survival analysis:"),
                " <br> <ul> <li>",
                .("<b>Overall Survival (OS):</b> All deaths are events"),
                "</li> <li>",
                .("<b>Cause-Specific Survival:</b> Only disease-related deaths are events"),
                "</li> <li>",
                .("<b>Competing Risks:</b> Different event types have different codes"),
                "</li> <li>",
                .("<b>Recurrence/Progression-Free Survival (RFS/PFS):</b> Events include disease recurrence and death"),
                "</li> <li>",
                .("<b>Disease-Free Survival (DFS):</b> Events include any disease-related event or death"),
                "</li> <li>",
                .("<b>Time to Progression (TTP):</b> Only disease progression events counted"),
                "</li> <li>",
                .("<b>Multistate Models:</b> Multiple outcome states coded separately"),
                "</li> </ul> <br> ",
                .("Advanced options allow for:"),
                " <br> <ul> <li>",
                .("Event hierarchies when multiple events occur"),
                paste0(
                    "</li><li>",
                    .("Interval censoring"),
                    "</li><li>",
                    .("Administrative censoring"),
                    "</li></ul><br>"),
                .("Select your outcome variables and analysis type to begin."))

            html <- self$results$todo
            html$setContent(todo)
        },

        .sourcifyOption = function(option) {
            # Before the string branch below: the data option's value is the string
            # "data", which was emitted as data = "data" and the copied call failed
            # with "Argument 'data' must be a data frame".
            if (identical(option$name, "data"))
                return(super$.sourcifyOption(option))
            if (!option$name %in% names(formals(outcomeorganizer)))
                return("")
            value <- option$value
            if (is.list(value))
                return("")
            if (is.character(value) && length(value) == 1L && !is.na(value) && !identical(value, option$default))
                return(paste0(option$name, " = ", encodeString(value, quote = '"')))
            super$.sourcifyOption(option)
        },

        # Remove the previous run's messages and welcome text, then show the messages held so far.
        .startResults = function() {
            private$.checking <- FALSE
            private$.resetNotices()
            self$results$todo$setContent("<div></div>")
            for (held in private$.heldMessages) do.call(private$.addHtmlMessage, held)
            private$.heldMessages <- list()
        },

        .prepareOutcomeRun = function() {
            # Every reject() comes before the first write, so a refused run leaves the previous results for
            # jamovi to grey.
            private$.checking <- TRUE
            private$.heldMessages <- list()

            # Reset the per-run recode state. .causeFactor persists on the R6
            # object between runs, so after a competing-risks run a switch to
            # binary or multistate mode would export the PREVIOUS run's
            # Censored/Event/Competing column instead of the current outcome.
            private$.causeFactor <- NULL
            private$.eventRecode <- NULL
            private$.adminTime <- NULL

            # Initial validation
            if (is.null(self$options$outcome)) {
                private$.startResults()
                private$.clearPanels()
                private$.todo()
                return()
            }

            if (nrow(self$data) == 0)
                jmvcore::reject(.("Data contains no (complete) rows"))

            # Create table if needed
            private$.checkpoint()

            # Perform input validation
            labelled_data <- private$.getData()
            mydata <- labelled_data$mydata_labelled
            outcome_var <- labelled_data$outcome_var
            recurrence_var <- labelled_data$recurrence_var
            id_var <- labelled_data$id_var

            validation_results <- private$.validateInputs(
                mydata, outcome_var, recurrence_var, id_var, self$options$analysistype, self$options$multievent
            )

            # Check multievent level selections if multievent is enabled. TTP reads the
            # recurrence variable alone, so it needs no outcome level assigned.
            if (self$options$multievent && self$options$analysistype != "ttp") {
                outcome1 <- mydata[[outcome_var]]
                unique_outcomes <- unique(outcome1[!is.na(outcome1)])

                # REQUIRE AT LEAST ONE ASSIGNMENT, NOT ALL FOUR.
                # This used to block the run unless all four slots were filled, which
                # is a UI-slot check rather than a data check: a perfectly ordinary
                # 3-state registry outcome (Alive / Dead of disease / Dead of other
                # causes) has no fourth level to assign, so competing-risks and
                # cause-specific survival could not be run on it at all without
                # inventing a category. The shared coder .defineEventIndicator()
                # (R/utils-eventindicator.R) already states the real contract --
                # at least one bucket filled, and every OBSERVED level assigned to
                # exactly one bucket -- and its own comment records that an empty
                # category "is perfectly normal and must not error". Defer to it:
                # it also produces the better message, naming the unmapped levels.
                assigned <- list(dod = self$options$dod, dooc = self$options$dooc,
                                 awd = self$options$awd, awod = self$options$awod)
                n_assigned <- sum(vapply(assigned,
                                         function(b) !is.null(b) && length(b) > 0, logical(1)))
                missing_levels <- character(0)
                if (n_assigned == 0)
                    missing_levels <- c(.("Dead of Disease"), .("Dead of Other Causes"),
                                        .("Alive with Disease"), .("Alive without Disease"))

                if (length(missing_levels) > 0) {
                    # Add informative notice about available levels
                    private$.addNotice(jmvcore::NoticeType$INFO,
                        .fmt(.("Outcome variable has {count} unique values: {values}"), 
                            count = length(unique_outcomes),
                            values = paste(unique_outcomes, collapse = ", ")))

                    # Add strong warning about missing selections
                    private$.addNotice(jmvcore::NoticeType$STRONG_WARNING,
                        .fmt(.("Multiple Event Levels is enabled but no outcome level has been assigned to a category. Assign each level of your outcome variable to one of: {categories}. A category with no patients in this cohort is fine and can be left empty - what matters is that every level present in the data is assigned somewhere."), 
                            categories = paste(missing_levels, collapse = ", ")))

                    # Add guidance notice
                    private$.addNotice(jmvcore::NoticeType$INFO,
                        .("Guide: Use the dropdown menus to map your outcome values to the four standard categories: Dead of Disease, Dead of Other Causes, Alive with Disease, and Alive without Disease."))

                    private$.startResults()
                    private$.clearPanels()
                    private$.insertNotices()
                    return()
                }
            }

            # Validation errors stop the run; jamovi shows them
            if (validation_results$should_stop)
                jmvcore::reject(paste(unique(validation_results$errors), collapse = " "))

            # Add validation strong warnings, then warnings
            for (sw_msg in validation_results$strong_warnings) {
                private$.addNotice(jmvcore::NoticeType$STRONG_WARNING, sw_msg)
            }
            if (length(validation_results$warnings) > 0) {
                for (warn_msg in validation_results$warnings) {
                    private$.addNotice(jmvcore::NoticeType$WARNING, warn_msg)
                }
            }

            # Add validation info
            if (length(validation_results$info) > 0) {
                for (info_msg in validation_results$info) {
                    private$.addNotice(jmvcore::NoticeType$INFO, info_msg)
                }
            }

            # Insert notices before main processing
            private$.insertNotices()

            # Organize outcomes (reuse labelled_data computed above to avoid a second
            # janitor::clean_names + labelled pass)
            results <- private$.organizeOutcomes(labelled_data)
            private$.startResults()
            df_outcome <- results$df_outcome
            mydata <- results$mydata
            diagnostics <- results$diagnostics
            applied <- results$applied

            # Post-recode few-events check: Kaplan-Meier / Cox estimates are unstable
            # below ~5 events. Checking the recoded `myoutcome` avoids false positives
            # when the censored group has < 5 rows on a numeric 0/1 outcome, and catches
            # < 5 events in multi-event modes as well.
            private$.describeOutcomeCoding(mydata, results, df_outcome, diagnostics, applied)
        },

        .describeOutcomeCoding = function(mydata, results, df_outcome, diagnostics, applied) {
            n_nonmissing_rec <- sum(!is.na(mydata[["myoutcome"]]))
            n_ev_rec <- sum(mydata[["myoutcome"]] == 1, na.rm = TRUE)
            if (!identical(self$options$analysistype, "multistate") &&
                n_nonmissing_rec > 0 && n_ev_rec > 0 && n_ev_rec < 5) {
                # The recode's own event label, not the outcomeLevel option: TTP and
                # RFS/PFS/DFS count recurrence/progression, which outcomeLevel does not name.
                rare_lvl <- if (!is.null(private$.eventRecode) &&
                           !is.null(private$.eventRecode$event_label) &&
                           nzchar(as.character(private$.eventRecode$event_label))) {
                    as.character(private$.eventRecode$event_label)
                } else if (self$options$multievent &&
                           !is.null(self$options$dod) &&
                           nzchar(as.character(self$options$dod))) {
                    as.character(self$options$dod)
                } else {
                    "1"
                }
                private$.addNotice(jmvcore::NoticeType$WARNING,
                    .fmt(.("Few events: only {nEv} of {nTotal} non-missing outcomes ({pct}%) are '{level}'. As a general rule of thumb (< 5 events), Kaplan-Meier and Cox estimates are unstable with fewer than 5 events."),
                        nEv = n_ev_rec,
                        nTotal = n_nonmissing_rec,
                        pct = round(100 * n_ev_rec / n_nonmissing_rec, 1),
                        level = rare_lvl))
            }

            # Create summary text describing the recoding
            analysistype <- self$options$analysistype

            # Generate appropriate summary text based on analysis type
            summary_text <- ""

            # Pre-escape OptionLevel factor labels (user-supplied via dropdown bound to a
            # column's factor levels) before HTML interpolation in the glue::glue blocks
            # below. glue does NOT HTML-escape interpolations.
            #
            # An unset Level option prints as "not set" via .lvlOrUnset(), never as an
            # empty "()": htmlEscape(NULL) is character(0), which would also collapse a
            # whole glue::glue block to character(0) (a blank summary).
            esc_dod <- htmltools::htmlEscape(private$.lvlOrUnset(self$options$dod))
            esc_dooc <- htmltools::htmlEscape(private$.lvlOrUnset(self$options$dooc))
            esc_awd <- htmltools::htmlEscape(private$.lvlOrUnset(self$options$awd))
            esc_awod <- htmltools::htmlEscape(private$.lvlOrUnset(self$options$awod))

            # Single-event mode: name what the recode actually put in code 1 and code
            # 0, from the recode itself (the same source as the Outcome Recode panel),
            # not from what the analysis type implies. With outcomeLevel = "DOD" on a
            # four-level outcome, DOOC deaths are coded 0; "Alive (other levels)" called
            # them alive.
            .quoteLevels <- function(x) if (length(x)) paste(sprintf("'%s'", htmltools::htmlEscape(as.character(x))), collapse = ", ") else .("none")
            rc <- private$.eventRecode
            esc_event <- .quoteLevels(if (!is.null(rc$outcome_event_label)) rc$outcome_event_label else rc$event_label)
            esc_censored <- .quoteLevels(rc$censored_labels)
            esc_competing <- .quoteLevels(rc$competing_labels)
            esc_recurrence <- .quoteLevels(self$options$recurrenceLevel)
            esc_rec_others <- .quoteLevels(rc$recurrence_others)

            # THE SUMMARY MUST FOLLOW THE CODING TOO.
            # `codes_present` reached the output table, the plot and the copy-ready
            # text, but not this pane -- which has no `visible:` gate and is therefore
            # the one every user sees. On the hand-off path (.defineEventIndicator
            # returns 0/1/2 for a Censored/Event/Competing column regardless of
            # analysistype) it asserted "Alive (other levels): coded as 0" for a
            # vector containing 2s, and recommended Kaplan-Meier and Cox for a status
            # those functions cannot take.
            #
            # Computed HERE, above the branch, for two reasons: the recommendations
            # block further down reads it on every path (defining it inside one branch
            # made every other path die with "object 'handoff_coded' not found"), and
            # `codes_present` is defined ~100 lines later, so borrowing that instead
            # parses cleanly and then fails at runtime the same way.
            .mo_here <- mydata[["myoutcome"]]
            .codes_here <- unique(.mo_here[!is.na(.mo_here)])
            handoff_coded <- !is.null(private$.causeFactor) ||
                isTRUE(private$.eventRecode$has_competing) ||
                (length(.codes_here) > 0 && any(!.codes_here %in% c(0, 1)))

            if (self$options$multievent && !analysistype %in% c('rfs', 'pfs', 'dfs', 'ttp')) {
                if (analysistype == 'os') {
                    summary_text <- paste0(
                        paste0(
                            "<br><b>",
                            .("Overall Survival Analysis"),
                            "</b><br>",
                            .("Recoded outcome:"),
                            "<br>"),
                        .pasteT(.("- Dead of disease ({escDod}): coded as 1"), escDod = esc_dod),
                        "<br> ",
                        .pasteT(.("- Dead of other causes ({escDooc}): coded as 1"), escDooc = esc_dooc),
                        "<br> ",
                        .pasteT(.("- Alive with disease ({escAwd}): coded as 0"), escAwd = esc_awd),
                        "<br> ",
                        .pasteT(.("- Alive without disease ({escAwod}): coded as 0"), escAwod = esc_awod),
                        "<br> <br> <i>",
                        .("This coding compares all deaths vs. alive status for standard Kaplan-Meier or Cox regression."),
                        "</i>")
                } else if (analysistype == 'cause') {
                    summary_text <- paste0(
                        paste0(
                            "<br><b>",
                            .("Cause-Specific Survival Analysis"),
                            "</b><br>",
                            .("Recoded outcome:"),
                            "<br>"),
                        .pasteT(.("- Dead of disease ({escDod}): coded as 1"), escDod = esc_dod),
                        "<br> ",
                        .pasteT(.("- Dead of other causes ({escDooc}): coded as 0"), escDooc = esc_dooc),
                        "<br> ",
                        .pasteT(.("- Alive with disease ({escAwd}): coded as 0"), escAwd = esc_awd),
                        "<br> ",
                        .pasteT(.("- Alive without disease ({escAwod}): coded as 0"), escAwod = esc_awod),
                        "<br> <br> <i>",
                        .("This coding compares disease-specific deaths vs. other outcomes for cause-specific analyses."),
                        "</i>")
                } else if (analysistype == 'compete') {
                    summary_text <- paste0(
                        "<br><b>",
                        .("Competing Risks Survival Analysis"),
                        "</b><br> ", .("Recoded outcome:"), "<br> ",
                        .pasteT(.("- Dead of disease ({escDod}): coded as 1"), escDod = esc_dod),
                        "<br> ",
                        .pasteT(.("- Dead of other causes ({escDooc}): coded as 2"), escDooc = esc_dooc),
                        "<br> ",
                        .pasteT(.("- Alive with disease ({escAwd}): coded as 0"), escAwd = esc_awd),
                        "<br> ",
                        .pasteT(.("- Alive without disease ({escAwod}): coded as 0"), escAwod = esc_awod),
                        "<br> <br> <i>",
                        .("This coding enables competing risk analysis between disease-specific deaths and other causes using cmprsk or other packages."),
                        "</i>")
                } else if (analysistype == 'multistate') {
                    summary_text <- paste0(
                        paste0(
                            "<br><b>",
                            .("Multistate Model Analysis"),
                            "</b><br>",
                            .("Recoded outcome:"),
                            "<br>"),
                        .pasteT(.("- Alive without disease ({escAwod}): coded as 0"), escAwod = esc_awod),
                        "<br> ",
                        .pasteT(.("- Alive with disease ({escAwd}): coded as 1"), escAwd = esc_awd),
                        "<br> ",
                        .pasteT(.("- Dead of disease ({escDod}): coded as 2"), escDod = esc_dod),
                        "<br> ",
                        .pasteT(.("- Dead of other causes ({escDooc}): coded as 3"), escDooc = esc_dooc),
                        "<br> <br> <i>",
                        .("This is a state code, one row per patient. Multistate models additionally require transition times and from/to states in long format (id, tstart, tstop, from, to), which are not produced here."),
                        "</i>")
                }
            } else {
                if (handoff_coded) {
                    summary_text <- paste0(
                        "<br><b>", .("Competing-Risks Coding Detected"), "</b><br>",
                        .("The outcome supplied is already a multi-state coding, so it was recoded to:"), "<br>",
                        "- ", .fmt(.("Censored ({levels}): coded as 0"), levels = esc_censored), "<br>",
                        "- ", .fmt(.("Event of interest ({levels}): coded as 1"), levels = esc_event), "<br>",
                        "- ", .fmt(.("Competing event ({levels}): coded as 2"), levels = esc_competing), "<br><br>",
                        "<i>", .("This is NOT a two-level survival indicator. Kaplan-Meier and Cox treat any non-zero status as the same event, so use a competing-risks method (cumulative incidence, Fine-Gray) instead."), "</i>")
                } else if (analysistype == 'os') {
                    summary_text <- paste0(
                        "<br><b>", .("Overall Survival (OS) Analysis"), "</b><br>",
                        .("Recoded outcome:"), "<br>",
                        "- ", .fmt(.("Event ({levels}): coded as 1"), levels = esc_event), "<br>",
                        "- ", .fmt(.("Censored ({levels}): coded as 0"), levels = esc_censored), "<br><br>",
                        "<i>", .fmt(.("Only {levels} is coded 1; every other level is coded 0 and treated as censored, including any other category of death (for example death from other causes). For overall survival, which counts death from any cause, enable Multiple Event Levels and assign each death category."), levels = esc_event), "</i>")
                } else if (analysistype %in% c('rfs', 'pfs', 'dfs') && !is.null(self$options$recurrence)) {
                    summary_text <- paste0(
                        "<br><b>", .fmt(.("{analysis} Analysis"), analysis = toupper(analysistype)), "</b><br>",
                        .("Recoded outcome:"), "<br>",
                        "- ", .fmt(.("Recurrence/Progression ({levels}): coded as 1"), levels = esc_recurrence), "<br>",
                        "- ", .fmt(.("Outcome level {levels}: coded as 1"), levels = esc_event), "<br>",
                        "- ", .fmt(.("Outcome level(s) {levels} without recurrence/progression: coded as 0"), levels = esc_censored), "<br>",
                        "- ", .fmt(.("Recurrence/progression level(s) {levels}: not counted as recurrence/progression"), levels = esc_rec_others), "<br><br>",
                        "<i>", if (self$options$multievent)
                            .fmt(.("Recurrence/progression and the outcome levels listed above count as events for {analysis} analysis; the other outcome levels are coded 0 unless recurrence/progression occurred."), analysis = toupper(analysistype))
                        else
                            .fmt(.("Recurrence/progression and the selected outcome level both count as events for {analysis} analysis; any other outcome level, including other categories of death, is coded 0 unless recurrence/progression occurred."), analysis = toupper(analysistype)), "</i>")
                } else if (analysistype == 'ttp' && !is.null(self$options$recurrence)) {
                    summary_text <- paste0(
                        "<br><b>", .("Time to Progression (TTP) Analysis"), "</b><br>",
                        .("Recoded outcome:"), "<br>",
                        "- ", .fmt(.("Progression ({levels}): coded as 1"), levels = esc_event), "<br>",
                        "- ", .fmt(.("No progression ({levels}), including deaths: coded as 0"), levels = esc_censored), "<br><br>",
                        "<i>", .("This coding only treats disease progression as events; deaths without progression are censored. The outcome variable and its Event Level are not used."), "</i>")
                } else if (analysistype == 'dfs') {
                    summary_text <- paste0(
                        "<br><b>", .("Disease-Free Survival (DFS) Analysis"), "</b><br>",
                        .("Recoded outcome:"), "<br>",
                        "- ", .fmt(.("Event ({levels}): coded as 1"), levels = esc_event), "<br>",
                        "- ", .fmt(.("Censored ({levels}): coded as 0"), levels = esc_censored), "<br><br>",
                        "<i>", .("This is standard coding for Cox regression and Kaplan-Meier analysis."), "</i>")
                } else {
                    summary_text <- paste0(
                        "<br><b>", .("Binary Outcome Coding"), "</b><br>",
                        .("Recoded outcome:"), "<br>",
                        "- ", .fmt(.("Event ({levels}): coded as 1"), levels = esc_event), "<br>",
                        "- ", .fmt(.("Censored ({levels}): coded as 0"), levels = esc_censored), "<br><br>",
                        "<i>", .("This is standard coding for Cox regression and Kaplan-Meier analysis."), "</i>")
                }
            }

            # Add information about special handling ONLY when it was actually applied.
            # These operations silently skip when their prerequisites are missing (no
            # patient ID / no duplicate IDs for hierarchy; interval/admin variables not
            # found), so gate the report text on the applied flags returned by
            # .organizeOutcomes() rather than on the checkbox alone.
            private$.publishOutcomeTables(mydata, results, df_outcome, diagnostics, applied, analysistype, summary_text, rc, esc_event, esc_censored, esc_recurrence, esc_rec_others, handoff_coded)
        },

        .outcomeRowNumbers = function() {
            .survivalRowIds(self$data)
        },

        .diagnosticLabel = function(key) {
            switch(key,
                binary_check = .("Binary check"),
                multievent_coding = .("Multievent coding"),
                multistate_coding = .("Multistate coding"),
                recoding_warning = .("Recoding warning"),
                hierarchy = .("Hierarchy"),
                interval_censoring = .("Interval censoring"),
                admin_censoring = .("Admin censoring"),
                ttp_handling = .("TTP handling"),
                rfs_handling = .("RFS handling"),
                pfs_handling = .("PFS handling"),
                dfs_handling = .("DFS handling"),
                .("Other"))
        },

        .publishOutcomeTables = function(mydata, results, df_outcome, diagnostics, applied, analysistype, summary_text, rc, esc_event, esc_censored, esc_recurrence, esc_rec_others, handoff_coded) {
            if (length(applied$conflict_rows)) {
                summary_text <- paste0(summary_text, "<br>", applied$conflict_note, "<br>")
            }
            if (isTRUE(applied$hierarchy)) {
                summary_text <- paste(summary_text, paste0(
                    "<br><b>", .("Event Hierarchy Applied:"), "</b> ",
                    .fmt(.("If multiple events occur, priority is given to type {type}."), type = self$options$eventPriority),
                    "<br>"
                ))
            }

            if (isTRUE(applied$interval)) {
                summary_text <- paste(summary_text, paste0(
                    "<br><b>", .("Interval Censoring:"), "</b> ",
                    .("Events are known to occur within time intervals rather than at exact times. Your two interval columns were checked but are <b>not</b> written back - this analysis exports only the recoded outcome - so build the response yourself with Surv(&lt;start&gt;, &lt;end&gt;, type='interval2') using your original interval columns."),
                    "<br>"
                ))
            }

            if (isTRUE(applied$admin)) {
                summary_text <- paste(summary_text, paste0(
                    "<br><b>", .("Administrative Censoring:"), "</b> ",
                    .("Follow-up extending beyond the Administrative Censoring Time is truncated at that time. Events after the cut-off are censored. Events at the cut-off still count."),
                    "<br>"
                ))
            }

            # Add recommendations for appropriate analyses
            summary_text <- paste(summary_text, paste0("<br><b>", .("Recommended Analysis Approaches:"), "</b><br>"))

            if (handoff_coded) {
                summary_text <- paste(summary_text, paste0(
                    .("- Cumulative incidence function (competing risks)"), "<br>",
                    .("- Fine-Gray subdistribution hazard model"), "<br>",
                    .("- Do NOT use Kaplan-Meier or Cox on this status: they treat every non-zero code as the same event, merging the competing events into the event of interest"), "<br>"
                ))
            } else if (analysistype == 'os') {
                summary_text <- paste(summary_text, paste0(
                    .("- Kaplan-Meier method for univariate analysis"), "<br>",
                    .("- Cox proportional hazards for multivariable analysis"), "<br>"
                ))
            } else if (analysistype == 'cause') {
                summary_text <- paste(summary_text, paste0(
                    .("- Cause-specific hazard models (standard Cox regression)"), "<br>",
                    .("- For cumulative incidence, recode with Competing Risks instead: here deaths from other causes are coded as censored"), "<br>"
                ))
            } else if (analysistype == 'compete') {
                summary_text <- paste(summary_text, paste0(
                    .("- Fine-Gray subdistribution hazard model"), "<br>",
                    .("- Cumulative incidence function accounting for competing risks"), "<br>"
                ))
            } else if (analysistype == 'multistate') {
                summary_text <- paste(summary_text, paste0(
                    .("- A per-patient state code (0 = disease-free, 1 = disease, 2 = death from disease, 3 = death from other causes)"), "<br>",
                    .("- Note: fitting a multistate or illness-death model requires transition times and a subject identifier in long format, which this analysis does not export"), "<br>"
                ))
            } else if (analysistype %in% c('rfs', 'pfs', 'dfs')) {
                summary_text <- paste(summary_text, paste0(
                    .("- Standard survival analysis (Kaplan-Meier, Cox)"), "<br>",
                    .("- Consider competing risks if appropriate"), "<br>"))
            } else if (analysistype == 'ttp') {
                summary_text <- paste(summary_text, paste0(
                    .("- Standard survival analysis with death as censoring"), "<br>",
                    .("- Consider sensitivity analysis treating death as competing risk"), "<br>"))
            }

            # Summary now only contains analysis description (validation moved to Notices)
            self$results$summary$setContent(summary_text)

            # Frequency table of recoded outcomes. Computed unconditionally
            # because both the output table and the visualization state consume
            # it; previously it was defined only inside the outputTable block,
            # so enabling the visualization without the table crashed with
            # "object 'outcome_counts' not found".
            outcome_counts <- table(mydata$myoutcome)
            # The codes the recode ACTUALLY produced. Every label and every
            # 'is this multi-state' decision below keys off this, not off the
            # options -- the two disagree whenever the hand-off path fires.
            codes_present <- names(outcome_counts)

            # Add data table if requested
            if (self$options$outputTable) {
                outcome_table <- self$results$outputTable
                # Cleared first, so a code of an earlier run cannot keep its count.
                .deleteTableRows(outcome_table)
                private$.layoutOutcomeCodes(private$.expectedCodes())

                # Add rows for each unique outcome value
                for (i in seq_along(outcome_counts)) {
                    value <- names(outcome_counts)[i]
                    count <- outcome_counts[i]
                    label <- private$.getOutcomeLabel(value, analysistype, self$options$multievent, codes_present)

                    .fillRow(outcome_table, value, list(
                        outcome = value,
                        label = label,
                        count = count,
                        percentage = as.numeric(count) / sum(outcome_counts)
                    ))
                }
                .blankOpenRows(outcome_table, "count", .("No record has this outcome code."))
            }

            # Add diagnostics table if requested
            if (self$options$diagnostics && length(diagnostics) > 0) {
                diagnostics_table <- self$results$diagnosticsTable
                # rows-in-run: diagnosticsTable the recoding warning appears only when most outcome
                # values are missing; the other checks follow from the options.
                private$.layoutDiagnostics(names(diagnostics))
                for (key in names(diagnostics)) {
                    diagnostics_table$setRow(rowKey = key, values = list(
                        # A readable name for the internal key ("pfs_handling"), and no tag
                        # opened by a level such as "<LOD" (the client parses a cell as HTML).
                        check = private$.diagnosticLabel(key),
                        result = .rocLabel(diagnostics[[key]], note = FALSE)
                    ))
                }
            }

            # Add visualization if requested
            if (self$options$visualization) {
                # Store outcome distribution data for the visualization
                image <- self$results$outcomeViz
                # codes_present travels with the state: the renderer decides its
                # labels from the codes the recode actually produced, exactly as the
                # table and the summary do. Without it the plot kept the old
                # options-driven labelling and disagreed with the table beside it.
                image$setState(list(
                    "table" = outcome_counts,
                    "analysis_type" = analysistype,
                    "multi_event" = self$options$multievent,
                    "codes_present" = codes_present
                ))
            }

            # Always disclose how the outcome was recoded. A silent recode is a
            # clinical-safety hazard: the reader cannot otherwise see which
            # levels were collapsed into "censored", nor which estimand the
            # downstream probability-scale outputs correspond to.
            private$.publishOutcomeExports(mydata, results, df_outcome, applied, analysistype, rc, esc_event, esc_censored, esc_recurrence, esc_rec_others, codes_present)
        },

        .publishOutcomeExports = function(mydata, results, df_outcome, applied, analysistype, rc, esc_event, esc_censored, esc_recurrence, esc_rec_others, codes_present) {
            if (!is.null(private$.eventRecode)) {
                # Time to progression is coded from the recurrence variable alone.
                self$results$eventRecodeInfo$setContent(
                    .describeEventIndicator(private$.eventRecode,
                        if (identical(analysistype, "ttp") && !is.null(self$options$recurrence))
                            self$options$recurrence else self$options$outcome,
                        followup = FALSE))
                .fillEventRecodeTable(self$results$eventRecodeTable, private$.eventRecode)
            } else if (identical(analysistype, "multistate")) {
                ms_counts <- table(factor(mydata[["myoutcome"]], levels = c(0, 1, 2, 3)), useNA = "no")
                self$results$eventRecodeInfo$setContent(paste0(
                    "<div style='padding:10px 12px;border-left:4px solid #2b6cb0;background-color:rgba(43,108,176,0.08);border-radius:4px;color:inherit;'>",
                    "<b>", .("Multi-State Outcome Coding:"), "</b> ",
                    htmltools::htmlEscape(self$options$outcome), "<br>",
                    "<small>",
                    "0 = ", htmltools::htmlEscape(as.character(self$options$awod %||% .("Alive without Disease"))), " (n = ", ms_counts[["0"]], "), ",
                    "1 = ", htmltools::htmlEscape(as.character(self$options$awd %||% .("Alive with Disease"))), " (n = ", ms_counts[["1"]], "), ",
                    "2 = ", htmltools::htmlEscape(as.character(self$options$dod %||% .("Dead of Disease"))), " (n = ", ms_counts[["2"]], "), ",
                    "3 = ", htmltools::htmlEscape(as.character(self$options$dooc %||% .("Dead of Other Causes"))), " (n = ", ms_counts[["3"]], ")",
                    "</small></div>"
                ))
            }

            # Add recoded outcome to data if requested.
            #
            # For competing risks the column is written as Censored/Event/Competing
            # rather than 0/1/2. The numeric form did not survive the hand-off: it
            # comes back as a nominal factor with levels "0"/"1"/"2", takes the
            # single-event-level branch in survival / multisurvival, and level "2"
            # silently becomes censored -- quietly turning a competing-risks
            # analysis back into a cause-specific one. The labelled form is the
            # representation those analyses already recognise ("Event" %in% levels).
            # The truncated follow-up time, written only when the cut-off actually
            # applied. Gated on isNotFilled() alone, never on self$options$addAdminTime:
            # an Output option is not an argument of the generated R wrapper, so it is
            # permanently FALSE from the R API and gating on it would make the column
            # unreachable headless. jamovi already gates delivery via Output$enabled.
            .rn_out <- private$.outcomeRowNumbers()
            if (!is.null(private$.adminTime) &&
                self$results$addAdminTime$isNotFilled()) {
                self$results$addAdminTime$setRowNums(.rn_out)
                self$results$addAdminTime$setValues(as.numeric(private$.adminTime))
            }

            # Same gate as addAdminTime above: isNotFilled() only, never
            # self$options$addOutcome (unreachable from the R wrapper).
            if (self$results$addOutcome$isNotFilled()) {
                # The .r.yaml varTitle is a STATIC string. It used to interpolate
                # `{analysistype}`, which substitutes the List option's raw KEY, so
                # the column landed in the user's spreadsheet called "Recoded Outcome
                # for os Survival Analysis". Name it properly here, where the human
                # label is available.
                #
                # With one Event Level on a multi-level outcome the column may miss
                # deaths, so it is named for what it holds, not for the endpoint.
                self$results$addOutcome$setTitle(sprintf(
                    .("Recoded Outcome (%s)"),
                    if (!is.null(private$.causeFactor)) .("competing risks")
                    else if (!self$options$multievent && analysistype %in% c('os', 'rfs', 'pfs', 'dfs') &&
                        length(rc$censored_labels) >= 2L) rc$event_label
                    else switch(analysistype,
                           os = .("overall survival"),
                           cause = .("cause-specific survival"),
                           compete = .("competing risks"),
                           rfs = .("recurrence-free survival"),
                           pfs = .("progression-free survival"),
                           dfs = .("disease-free survival"),
                           ttp = .("time to progression"),
                           multistate = .("multistate"),
                           analysistype)))
                self$results$addOutcome$setRowNums(.rn_out)
                # Rebuild the labels from the FINAL status vector.
                #
                # private$.causeFactor is a snapshot taken immediately after the
                # initial recode, before the event hierarchy and administrative
                # censoring mutate myoutcome. Exporting the snapshot meant the
                # spreadsheet column disagreed with the status this analysis had
                # itself just reported: a patient censored at the administrative
                # cut-off was written out as "Event". Downstream that is not
                # cosmetic -- survival and multisurvival re-decode the
                # Censored/Event/Competing hand-off and map "Event" to 1, so the
                # patient re-entered as an event, at untruncated follow-up,
                # silently inflating the event count.
                #
                # .causeFactor now serves only as the "this was a competing-risks
                # run" flag; both branches read the same post-mutation vector, so
                # they agree by construction.
                if (!is.null(private$.causeFactor)) {
                    .lbl <- c("Censored", "Event", "Competing")
                    .idx <- suppressWarnings(as.integer(df_outcome$myoutcome)) + 1L
                    .idx[is.na(.idx) | .idx < 1L | .idx > length(.lbl)] <- NA_integer_
                    # Export a FACTOR that DECLARES all three levels, not a bare
                    # character vector.
                    #
                    # jmvcore's Output$asProtoBuf() does `if (!is.factor(column))
                    # column <- as.factor(column)` and then serialises
                    # `levels(column)`. A character vector therefore reaches jamovi
                    # with only the levels that happen to OCCUR, so a competing-risks
                    # run on a cohort with no other-cause deaths shipped a column
                    # declaring just Censored/Event.
                    #
                    # That silently broke the hand-off. utils-eventindicator.R identifies
                    # this interchange format with
                    #     setequal(levels(outcome), c("Censored","Event","Competing"))
                    # and its comment states the intent explicitly: the outcome
                    # "remains a competing-risk outcome when its Competing level is
                    # declared but unused in this particular cohort". Only a declared
                    # factor can carry that. Without it the downstream analysis fell
                    # through to the ordinary single-event branch and stopped with
                    # "Event Level is not selected", or -- if the user then picked
                    # "Event" -- ran plain Kaplan-Meier with the competing-risk flag
                    # lost.
                    #
                    # Declaring the levels also fixes their ORDER: as.factor() sorts
                    # alphabetically (Censored, Competing, Event), which no longer
                    # matches the 0/1/2 status codes these labels stand for.
                    self$results$addOutcome$setValues(factor(.lbl[.idx], levels = .lbl))
                } else {
                    # Integer: jamovi forces a double column to continuous, whatever
                    # the declared nominal measure type says.
                    self$results$addOutcome$setValues(as.integer(df_outcome$myoutcome))
                }
            }

            # Natural language summary for reports (if requested)
            if (self$options$showNaturalSummary) {
                # Analysis type labels
                analysis_type_labels <- list(
                    os = .("Overall Survival"),
                    cause = .("Cause-Specific Survival"),
                    compete = .("Competing Risks"),
                    rfs = .("Recurrence-Free Survival"),
                    pfs = .("Progression-Free Survival"),
                    dfs = .("Disease-Free Survival"),
                    ttp = .("Time to Progression"),
                    multistate = .("Multistate Model")
                )

                composite_built <- analysistype %in% c("rfs", "pfs", "dfs", "ttp") &&
                                   !is.null(self$options$recurrence)
                multi_coded <- !is.null(private$.causeFactor) ||
                    isTRUE(private$.eventRecode$has_competing) ||
                    any(!codes_present %in% c("0", "1"))

                if (!self$options$multievent || composite_built || analysistype == "dfs") {
                    # Single-event mode codes ONE chosen level as 1 and every other level
                    # as 0, whatever the analysis type, so the text names those levels
                    # (from the recode, like the Summary) instead of asserting "death from
                    # any cause" / "alive" -- an other-cause death is coded 0 here.
                    if (analysistype == "ttp" && composite_built) {
                        event_desc <- .fmt(.("disease progression only (recurrence/progression level {levels})"), levels = esc_event)
                        censor_desc <- .fmt(.("all other patients (recurrence/progression level(s) {levels}), including those who died without progression"), levels = esc_censored)
                    } else if (composite_built) {
                        event_desc <- .fmt(.("recurrence/progression (level {rec}) or outcome level {levels}"), rec = esc_recurrence, levels = esc_event)
                        censor_desc <- .fmt(.("patients with outcome level(s) {levels} and recurrence/progression level(s) {others}"), levels = esc_censored, others = esc_rec_others)
                    } else if (multi_coded) {
                        event_desc <- .fmt(.("the event of interest ({levels}); this outcome also carries competing states, listed below"), levels = esc_event)
                        censor_desc <- .fmt(.("censored records ({levels})"), levels = esc_censored)
                    } else {
                        event_desc <- .fmt(.("outcome level {levels}"), levels = esc_event)
                        censor_desc <- .fmt(.("outcome level(s) {levels}, treated as censored"), levels = esc_censored)
                    }
                } else {
                    event_desc <- if (analysistype == "multistate")
                            .("transition to the disease state (1); this is a multistate coding with four states, not a single event indicator - the per-state breakdown below is the meaningful summary")
                        else if (analysistype == "os" && multi_coded)
                            .("the event of interest (coded 1); this outcome also carries competing states, listed below")
                        else if (analysistype == "os") .("death from any cause")
                        else if (analysistype == "cause") .("death from the disease of interest")
                        else if (analysistype == "compete") .("disease-specific death (competing events coded as 2)")
                        else .("the selected event type")

                    censor_desc <- if (analysistype == "cause")
                            .("patients who were alive at last contact or died of another cause (both censored for this endpoint)")
                        else if (analysistype == "compete")
                            .("patients alive at last contact; deaths from other causes are coded 2 as competing events, not censored")
                        else if (analysistype == "multistate")
                            .("patients in the baseline state (0), alive without disease")
                        else .("patients who remain alive or event-free")
                }

                n_events <- sum(mydata$myoutcome == 1, na.rm = TRUE)
                n_censored <- sum(mydata$myoutcome == 0, na.rm = TRUE)
                count_noun <- if (analysistype == "multistate")
                    .("patients in the disease state") else .("events")
                total_n <- sum(!is.na(mydata$myoutcome))
                event_pct <- if (total_n > 0) round(n_events / total_n * 100, 1) else 0
                censor_pct <- if (total_n > 0) round(n_censored / total_n * 100, 1) else 0

                state_breakdown <- ""
                if (analysistype %in% c("compete", "multistate") ||
                    any(!codes_present %in% c("0", "1"))) {
                    state_tab <- table(mydata$myoutcome)
                    state_lines <- vapply(names(state_tab), function(v) {
                        cnt <- as.integer(state_tab[[v]])
                        pct <- if (total_n > 0) round(cnt / total_n * 100, 1) else 0
                        sprintf("%s: %d (%.1f%%)",
                                htmltools::htmlEscape(private$.getOutcomeLabel(v, analysistype, self$options$multievent, codes_present)),
                                cnt, pct)
                    }, character(1))
                    state_breakdown <- paste0(" ", .fmt(.("Full state breakdown (of {total} coded records): {states}."), 
                        total = total_n,
                        states = paste(state_lines, collapse = "; ")))
                }

                natural_summary <- paste0(
                    "<div style='background-color: rgba(33, 144, 255, 0.11); padding: 15px; border-radius: 8px; margin: 10px 0; color: inherit;'>",
                    "<b> ", .("Copy-Ready Report Text:"), "</b><br><br>",
                    sprintf(
                        .("The outcome variable '<b>%s</b>' was recoded for <b>%s</b> analysis. Code 1 represents %s. Code 0 represents %s. The recoded variable contains <b>%d %s (%.1f%%)</b> and <b>%d coded 0 (%.1f%%)</b> out of %d coded records."),
                        htmltools::htmlEscape(
                            if (identical(analysistype, "ttp") && !is.null(self$options$recurrence))
                                self$options$recurrence else self$options$outcome),
                        analysis_type_labels[[analysistype]],
                        event_desc,
                        censor_desc,
                        n_events, count_noun, event_pct,
                        n_censored, censor_pct,
                        total_n
                    ),
                    state_breakdown,
                    if (length(applied$conflict_rows)) paste0(" ", applied$conflict_note) else "",
                    if (isTRUE(applied$hierarchy)) paste0(" ", .fmt(
                        .("An event hierarchy with priority code {code} was applied to repeated patient records."),
                        code = self$options$eventPriority)) else "",
                    if (isTRUE(applied$admin)) paste0(" ",
                        .("These counts are after censoring at an administrative cut-off.")) else "",
                    "</div>"
                )

                self$results$naturalSummary$setContent(natural_summary)
            }

            # Show glossary if requested
            private$.finishOutcomeRun()
        },

        .finishOutcomeRun = function() {
            if (self$options$showGlossary) {
                private$.showGlossary()
            }

            # Add completion notice
            private$.addNotice(jmvcore::NoticeType$INFO,
                .("Outcome recoding completed. Use Add Recoded Outcome to Data to write the status to a new column."))
        },

        .run = function() {
            # Static text, written first: the glossary is visible on its checkbox alone, so
            # it must not sit empty in the welcome state or after a refusal.
            if (isTRUE(self$options$showGlossary)) private$.showGlossary()
            private$.prepareOutcomeRun()
        },

        # Plot function for outcome distribution visualization
        .plotOutcome = function(image, ggtheme, theme, ...) {
            if (!self$options$visualization)
                return()

            plotData <- image$state

            if (is.null(plotData))
                return()

            plot_failed <- .("The outcome plot could not be drawn:")
            tryCatch({
                # Create data frame from outcome counts
                plot_df <- data.frame(
                    Outcome = names(plotData$table),
                    Count = as.numeric(plotData$table)
                )

                # Add proper labels based on analysis type using private method
                plot_df$Label <- vapply(plot_df$Outcome, function(val) {
                    private$.getOutcomeLabel(val, plotData$analysis_type, plotData$multi_event, plotData$codes_present)
                }, character(1))
                # Bars in code order (0, 1, 2, 3), not alphabetical by label.
                plot_df <- plot_df[order(suppressWarnings(as.numeric(plot_df$Outcome))), , drop = FALSE]
                plot_df$Label <- factor(plot_df$Label, levels = unique(plot_df$Label))

                # Color-blind safe palette
                cb_palette <- c("#0072B2", "#E69F00", "#009E73", "#F0E442", "#CC79A7", "#56B4E9")

                # Create the plot
                plot <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .data$Label, y = .data$Count, fill = .data$Label)) +
                    ggplot2::geom_bar(stat = "identity") +
                    ggplot2::geom_text(ggplot2::aes(label = .data$Count), vjust = -0.5, size = 5) +
                    ggplot2::labs(
                        title = .("Distribution of Recoded Outcome Values"),
                        x = .("Outcome Category"),
                        y = .("Count")
                    ) +
                    ggtheme +
                    ggplot2::scale_fill_manual(values = cb_palette) +
                    ggplot2::theme(
                        legend.position = "none",
                        axis.text = ggplot2::element_text(size = 12),
                        axis.title = ggplot2::element_text(size = 13, face = "bold"),
                        plot.title = ggplot2::element_text(size = 14, face = "bold")
                    )

                print(plot)
                TRUE
            }, error = function(e) {
                # jamovi shows a renderer's error on the image; a silent FALSE left it blank.
                stop(paste(plot_failed, conditionMessage(e)), call. = FALSE)
            })
        }
    )
)
