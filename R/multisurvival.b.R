# Internationalization note:
# jamovi's translation helper `.()` (jmvcore) resolves `self` from the CALLING
# frame, so it only works inside R6 analysis methods. The top-level helper
# functions in this file run without `self` in scope, so they MUST use plain
# string literals - calling `.()` there throws "object 'self' not found"
# (GitHub issue #122). Do not call jmvcore's `.()` from file-level helpers; the one
# exception, .eventIndicator(), shadows `.` with a caller-frame lookup of `self`.
# (The previous `if (!exists(".")) . <- function(x) x` guard was dead code:
# jmvcore::`.` is imported into the namespace, so `exists(".")` is always TRUE.)

# Note: `.escapeVariableNames` lives in R/utils.R as the canonical definition.



# Helper function for comprehensive data validation
.validateSurvivalData <- function(data, time_var = "mytime", outcome_var = "myoutcome",
                                  event_level = NULL, multievent = FALSE,
                                  analysistype = "overall",
                                  dod = NULL, dooc = NULL, awd = NULL, awod = NULL) {
  . <- .callerTranslator(parent.frame())   # jmvcore's .() needs `self`; a file-level helper has none
  issues <- list()
  warnings <- list()
  event_indicator <- NULL

  # DEBUG: show the incoming time variable class/summary when needed
  if (isTRUE(getOption("multisurvival.debug"))) {
    message("[multisurvival.debug] validate: time_var class = ", paste(class(data[[time_var]]), collapse = "/"))
  }

  # Check for negative survival times
  if (length(time_var) == 1L && !is.na(time_var) && time_var %in% names(data)) {
    time_vec <- data[[time_var]]

    # Handle jamovi survival variables that arrive as Surv objects or matrices
    if (survival::is.Surv(time_vec)) {
      time_vec <- as.numeric(time_vec[, "time"])
    } else if (is.matrix(time_vec) && ncol(time_vec) >= 1) {
      time_vec <- as.numeric(time_vec[, 1])
    }

    # Replace in data copy so downstream checks work on numeric values
    data[[time_var]] <- time_vec

    if (isTRUE(getOption("multisurvival.debug"))) {
      message("[multisurvival.debug] validate: time_var summary = ", paste(utils::head(time_vec, 5), collapse = ", "))
    }

    negative_times <- sum(time_vec < 0, na.rm = TRUE)
    if (negative_times > 0) {
      issues <- append(issues, .pasteT(.("Negative survival times detected: {negativeTimes} observations"), negativeTimes = negative_times))
    }

    # Check for zero survival times
    zero_times <- sum(time_vec == 0, na.rm = TRUE)
    if (zero_times > 0) {
      warnings <- append(
        warnings,
        .pasteT(.("Zero survival times detected: {zeroTimes} observations. Verify the time origin and same-time event convention; do not add an arbitrary constant solely to change these observations."), zeroTimes = zero_times)
      )
    }
  }

  # Check outcome coding
  if (length(outcome_var) == 1L && !is.na(outcome_var) && outcome_var %in% names(data)) {
    outcome_vec <- data[[outcome_var]]

    # In multi-event mode the four-level clinical outcome (e.g. DOD / DOOC /
    # AWD / AWOD) is mapped by dod/dooc/awd/awod, not by event_level, and the
    # mapping happens later in .definemyoutcome(). Validating the RAW outcome
    # here with .eventIndicator() rejected exactly the input this mode exists to
    # accept: "Outcome Factor Has Unsupported Levels ... AWD, AWOD, DOD, DOOC",
    # which made the whole Fine-Gray pathway unreachable from its normal
    # clinical input. Use the same shared coder the analysis will use.
    if (isTRUE(multievent)) {
      res <- .defineEventIndicator(outcome_vec, multievent = TRUE,
                                   analysistype = analysistype,
                                   dod = dod, dooc = dooc, awd = awd, awod = awod)
      # A mapping problem is reported by .definemyoutcome() with a far better
      # message than this validator can give, so only the derived indicator is
      # taken here.
      event_indicator <- if (is.null(res$error)) res$status == 1 else NULL

    } else {
      # Validate with the SAME coder the analysis uses (.definemyoutcome() calls
      # .defineEventIndicator() with these arguments), so this check can never
      # refuse an outcome the analysis would accept. The old rule rejected every
      # numeric outcome outside 0/1 even when the Event Level named the event
      # value (a 1/2 registry column such as survival::lung), and its `>= 1`
      # counter read every row of a 1/2 column as an event. The coder accepts
      # numeric 0/1 as-is and any other coding only once the event value is
      # chosen: it never guesses, because 1/2 means "2 = event" in some datasets
      # and "1 = event" in others.
      res <- .defineEventIndicator(outcome_vec, outcomeLevel = event_level,
                                   multievent = FALSE, analysistype = analysistype,
                                   outcome_name = outcome_var)
      if (!is.null(res$error)) {
        issues <- append(issues, res$error)
      } else {
        event_indicator <- res$status == 1
      }
      if (is.factor(outcome_vec) && length(levels(outcome_vec)) > 2) {
        warnings <- append(warnings, .("Outcome has multiple levels; analysis will treat non-event levels as censored where applicable."))
      }
    }

    # Check event rate when we have a usable indicator
    if (!is.null(event_indicator) && !all(is.na(event_indicator))) {
      event_rate <- mean(event_indicator, na.rm = TRUE)
      if (!is.na(event_rate) && event_rate < 0.05) {
        warnings <- append(warnings, .pasteT(.("Low event rate: {v1} %.  Consider longer follow-up or different endpoint."), v1 = round(event_rate * 100, 1)))
      }
    }
  }

  # Event-count adequacy is reported once, after the fit, by the graded
  # events-per-variable notice in .cox_model_impl(); a second pre-fit warning
  # here duplicated it for every dataset with fewer than 10 events.

  return(list(issues = issues, warnings = warnings))
}

# Helper to derive a consistent event indicator (TRUE/FALSE) from various encodings
#
# `event_level` is the user's Event Level selection. Passing it matters: this
# helper used to reject any factor whose levels were neither "Event" nor
# numeric-coercible, which killed the whole analysis for an ordinary
# "Alive"/"Dead" outcome -- the exact case the Event Level option exists to
# handle. It is reached from .validateSurvivalData() and ten other call sites,
# so the rejection was not a corner case.
.eventIndicator <- function(outcome_vec, event_level = NULL) {
  # Translate the reject() messages below when called from an analysis method,
  # where `self` is visible in the caller's frame. jmvcore's own `.()` looks for
  # `self` in THIS frame and throws "object 'self' not found" from a file-level
  # helper (issue #122), so it is shadowed here; file-level callers get English.
  # get0(), not eval(): the module keeps no code-execution calls (library audit).
  caller <- parent.frame()
  . <- function(text) {
    translate <- tryCatch(get0("self", envir = caller)$options$translate,
                          error = function(e) NULL)
    if (is.function(translate)) translate(text) else text
  }
  if (is.null(outcome_vec)) {
    return(NULL)
  }

  # Factor handling: competing risk encoding uses an "Event" level
  if (is.factor(outcome_vec) || is.character(outcome_vec)) {
    if ("Event" %in% levels(outcome_vec)) {
      return(outcome_vec == "Event")
    }
    # An explicitly selected event level wins over any guessing below.
    if (!is.null(event_level) && length(event_level) > 0 &&
        as.character(event_level) %in% as.character(outcome_vec)) {
      return(as.character(outcome_vec) == as.character(event_level))
    }
    # Try to coerce factor levels to numeric (e.g., "0"/"1")
    suppressWarnings(num_levels <- as.numeric(as.character(outcome_vec)))
    if (!all(is.na(num_levels))) {
      return(num_levels >= 1)
    }
    jmvcore::reject(paste(
      .fmt(.("Outcome Factor Has Unsupported Levels: the outcome variable has non-numeric levels that cannot be interpreted as events: {levels}."),
                      # levels() is NULL for a character outcome, which printed "events: ."
                      levels = paste(if (is.factor(outcome_vec)) levels(outcome_vec)
                                     else {
                                       .ov <- as.character(outcome_vec)
                                       sort(unique(.ov[!is.na(.ov)]))
                                     },
                                     collapse = ", ")),
      .("To fix: select the level that represents the event with the Event Level option, or recode the outcome as numeric (0 = censored, 1 = event) or logical (FALSE/TRUE). For competing risks, use a factor with the levels 'Censored', 'Event' and 'Competing'."),
      sep = "\n\n"))
  }

  if (is.logical(outcome_vec) || is.numeric(outcome_vec)) {
    return(outcome_vec >= 1)
  }

  # IMPROVEMENT: Throw error for unsupported types instead of returning NA
  jmvcore::reject(paste(
    .fmt(.("Outcome Variable Type Not Supported: the outcome variable has type '{type}', which cannot be used for survival analysis."),
                    type = class(outcome_vec)[1]),
    .("Supported types: numeric 0 (censored) and 1 (event); logical FALSE (censored) and TRUE (event); or a factor with numeric levels ('0'/'1') or competing-risk levels ('Censored'/'Event'/'Competing')."),
    .("To fix: check that the correct outcome variable is selected, verify its type under Data > Setup, and convert a text variable to a numeric or factor outcome, for example with Transform > Compute."),
    sep = "\n\n"))
}

# Helper function for generating clinical interpretation summaries
.generateClinicalSummary <- function(results, analysis_type = "cox", n_vars = 0, n_events = 0,
                                     term_map = NULL, self = NULL, not_ranked = integer(0)) {
  # jmvcore's `.()` looks up `self` in the calling frame; the analysis passes
  # its own so the summary is translated. Direct (test) calls leave it NULL and
  # get the untranslated text through this stub.
  if (is.null(self)) self <- list(options = list(translate = function(text, n = 1) text))
  # `term_map` is coxph's $assign: a named list mapping each model TERM to the
  # coefficient indices it owns. Without it this function counted significant
  # coefficient ROWS and printed the total as a count of VARIABLES, so a single
  # three-level factor with two significant contrasts announced "2 out of 1
  # factors showed statistically significant associations" -- more significant
  # factors than factors examined.
  # `not_ranked`: coefficient rows that cannot be the "strongest predictor" because
  # they belong to an interaction, so their hazard ratio is not one number.

  # Extract key statistics based on analysis type
  if (analysis_type %in% c("cox", "finegray") && !is.null(results)) {
    model_name <- if (identical(analysis_type, "finegray"))
      .("Fine-Gray subdistribution hazards") else .("Cox proportional hazards")
    effect_name <- if (identical(analysis_type, "finegray"))
      .("subdistribution hazard ratio") else .("hazard ratio")

    # Count significant variables if results is a table/data.frame
    sig_count <- 0
    strongest_var <- NULL
    strongest_hr <- 1
    strongest_effect <- NULL

    tryCatch({
      # `results` is summary(coxph)$coefficients, which is a MATRIX, not a data
      # frame -- so `is.data.frame(results)` was FALSE on every single run and
      # sig_count stayed hard-wired at 0. The Clinical Summary therefore always
      # declared "No statistically significant associations were identified",
      # printed directly above hazard ratios with p < 1e-15. A false negative
      # inside a box labelled "Clinical Summary" is about the worst place for
      # one, so accept a matrix and locate the p column by its actual name
      # (coxph calls it "Pr(>|z|)", or "Pr(>|z|)" with a robust variance).
      res_df <- if (is.matrix(results)) as.data.frame(results, stringsAsFactors = FALSE)
                else results

      p_col <- NULL
      if (is.data.frame(res_df)) {
        cand <- c("p", "Pr(>|z|)", "Pr(>|t|)", "p.value", "pvalue")
        hit  <- intersect(cand, names(res_df))
        if (length(hit) > 0) p_col <- hit[1]
        # Fall back to any column whose name starts with "Pr(".
        if (is.null(p_col)) {
          pr <- grep("^Pr\\(", names(res_df), value = TRUE)
          if (length(pr) > 0) p_col <- pr[1]
        }
      }

      if (is.data.frame(res_df) && !is.null(p_col)) {
        results <- res_df
        p_values <- suppressWarnings(as.numeric(res_df[[p_col]]))
        # Judged at the three decimals the table prints (finalfit), so this count and the
        # one read from the table text (.summariseCoxSignificance) cannot disagree at 0.0496.
        sig_indices <- which(round(p_values, 3) < 0.05 & !is.na(p_values))

        # Count VARIABLES, not coefficient rows. A term counts once if any of
        # its contrasts is significant; without the map fall back to rows but
        # never report more of them than there are variables.
        if (!is.null(term_map)) {
          sig_count <- sum(vapply(term_map, function(idx) {
            idx <- idx[idx >= 1 & idx <= length(p_values)]
            any(idx %in% sig_indices)      # the rounded rule above, not the raw p
          }, logical(1)))
        } else {
          sig_count <- min(length(sig_indices), if (n_vars > 0) n_vars else length(sig_indices))
        }

        if (sig_count > 0) {
          # Find strongest effect (furthest from HR = 1)
          if ("HR (95% CI, p-value)" %in% names(results)) {
            hr_column <- results[["HR (95% CI, p-value)"]]
            for (i in setdiff(sig_indices, not_ranked)) {
              hr_text <- hr_column[i]
              hr_match <- regmatches(hr_text, regexpr("[0-9]+\\.?[0-9]*", hr_text))
              if (length(hr_match) > 0) {
                hr_val <- as.numeric(hr_match[1])
                if (!is.na(hr_val) && abs(log(hr_val)) > abs(log(strongest_hr))) {
                  strongest_hr <- hr_val
                  strongest_var <- results[i, 1]  # First column usually contains variable names
                  strongest_effect <- if (hr_val > 1) .("a higher fitted hazard") else .("a lower fitted hazard")
                }
              }
            }
          } else if ("exp(coef)" %in% names(results)) {
            for (i in setdiff(sig_indices, not_ranked)) {
              hr_val <- suppressWarnings(as.numeric(results[["exp(coef)"]][i]))
              if (!is.na(hr_val) && is.finite(hr_val) && hr_val > 0 &&
                  abs(log(hr_val)) > abs(log(strongest_hr))) {
                strongest_hr <- hr_val
                strongest_var <- rownames(results)[i]
                strongest_effect <- if (hr_val > 1) .("a higher fitted hazard") else .("a lower fitted hazard")
              }
            }
          }
        }
      }
    }, error = function(e) {
      # Silent error handling for robust operation
    })

    # Generate clinical summary
    summary_parts <- list()
    one_factor <- identical(n_vars, 1L) || identical(n_vars, 1)

    # Analysis overview
    summary_parts$overview <- if (one_factor)
      .fmt(.("This multivariable {model} analysis examined 1 potential risk factor in patients with {events} events observed during follow-up."),
           model = model_name, events = n_events)
    else
      .fmt(.("This multivariable {model} analysis examined {n} potential risk factors in patients with {events} events observed during follow-up."),
           model = model_name, n = n_vars, events = n_events)

    # Key findings: the count covers only the terms in term_map (variables in an
    # interaction are left out by the caller), so the denominator must too.
    n_counted <- if (!is.null(term_map)) length(term_map) else n_vars
    one_factor <- identical(as.integer(n_counted), 1L)
    if (n_counted == 0) {
      # Every variable is in an interaction; nothing to count.
    } else if (sig_count > 0) {
      summary_parts$findings <- if (one_factor)
        .fmt(.("Key Finding: {sig} out of 1 factor showed a statistically significant association with the outcome (p < 0.05)."), sig = sig_count)
      else
        .fmt(.("Key Finding: {sig} out of {n} factors showed statistically significant associations with the outcome (p < 0.05)."), sig = sig_count, n = n_counted)
      # No "strongest predictor" sentence: a per-unit hazard ratio (age per year) and a
      # categorical one cannot be ranked on one scale, so the ranking followed the units.
    } else {
      summary_parts$findings <- paste0(
        if (one_factor)
          .("No statistically significant association was identified for the 1 factor examined (p-value \u2265 0.05).")
        else
          .fmt(.("No statistically significant associations were identified among the {n} factors examined (all p-values \u2265 0.05)."), n = n_counted),
        " ", .("This does not establish that no association exists; the analysis may lack power to detect one.")
      )
    }
    if (length(not_ranked) > 0)
      summary_parts$not_ranked <- .("Variables in an interaction are not counted in this summary: their hazard ratios and p-values apply only at the values stated under the table.")

    # Clinical interpretation
    if (sig_count > 0 && !is.null(strongest_hr)) {
      summary_parts$interpretation <- .fmt(
        .("Clinical importance cannot be assigned from the {measure} magnitude or p-value alone. Interpret the estimate with its confidence interval, outcome definition, predictor scale, study design, and external evidence. This is an association observed in these data."),
        measure = effect_name)
    }

    # Combine all parts
    full_summary <- paste(summary_parts, collapse = " ")

    return(list(
      summary = full_summary,
      sig_count = sig_count,
      strongest_var = strongest_var,
      strongest_hr = strongest_hr
    ))
  }

  # Default return for other analysis types
  return(list(
    summary = .("Analysis completed. Review detailed results below."),
    sig_count = 0,
    strongest_var = NULL,
    strongest_hr = 1
  ))
}

# .buildSurvivalFormula() moved to R/utils.R (alongside its siblings
# .asSurvivalFormula and .escapeVariableNames) so it is unit-testable via
# source("R/utils.R") without loading the full jamovi/R6 harness. It is
# still a package-level function called from this file (below) at runtime.

#' @title Multivariable Survival Analysis Implementation
#' @description
#' Backend implementation class for comprehensive multivariable survival analysis.
#' This R6 class provides the core functionality for the multisurvival jamovi module,
#' handling Cox proportional hazards regression, Fine-Gray competing-risks models,
#' risk stratification, adjusted survival curves and nomograms.
#'
#' @details
#' The multisurvivalClass implements a modular architecture with the following components:
#'
#' \strong{Core Analysis Engine:}
#' - Input validation and data preparation
#' - Cox proportional hazards modeling
#' - Competing risks (Fine-Gray) and cause-specific survival
#' - Landmark analysis and date-derived follow-up time
#'
#' \strong{Advanced Methods:}
#' - Stratified analysis for non-proportional hazards
#' - Interaction (effect-modification) terms with within-subgroup hazard ratios
#' - Single-term-deletion covariate contribution tests
#'
#' \strong{Risk Assessment:}
#' - Prognostic risk score calculation
#' - Risk group stratification
#' - Nomogram generation
#' - Optimism-corrected C-index, IPCW Brier score and time-dependent AUC
#'
#' \strong{Visualization & Output:}
#' - Forest plots and survival curves
#' - Person-time analysis
#' - Natural language summaries
#' - Educational explanations
#'
#' @seealso \code{\link{multisurvival}} for the main user interface function
#' @importFrom R6 R6Class
#' @importFrom riskRegression Score
#' @keywords internal
#' @return An \code{R6} class generator object for the \code{multisurvivalClass} backend; used internally by the jamovi analysis wrapper and not called directly.

multisurvivalClass <- if (requireNamespace('jmvcore'))
  R6::R6Class(
    "multisurvivalClass",
    inherit = multisurvivalBase,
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
        # Saved files can supply undeclared names and values of any option type.
        if (!option$name %in% names(formals(multisurvival))) return("")
        if (identical(option$name, "data")) return(super$.sourcifyOption(option))

        value <- option$value
        if (identical(value, option$default)) return("")
        plain <- function(x) {
          typeof(x) %in% c("NULL", "logical", "integer", "double", "character") &&
            length(setdiff(names(attributes(x)), "names")) == 0L
        }
        if (is.list(value)) {
          # Terms legitimately contain character vectors; their names are not syntax.
          if (!identical(option$name, "interactions") ||
              !all(vapply(value, function(x) is.character(x) && plain(x), logical(1))))
            return("")
          value <- unname(lapply(value, unname))
        } else if (!plain(value)) {
          return("")
        }

        # Only unnamed primitive literals reach deparse(), never saved list names.
        literal <- paste(deparse(unname(value), width.cutoff = 500L), collapse = "\n")
        paste0(option$name, " = ", literal)
      },

      # Constants for plot sizing
      PLOT_WIDTH_FACTOR = 400,
      PLOT_HEIGHT_FACTOR = 300,

      # Per-run compute caches. .cleandata() is invoked ~25x and .cox_model()
      # ~15x within a single .run(); each .cox_model() call re-fits Cox (and,
      # for competing risks, re-expands the dataset via survival::finegray).
      # These caches ensure each heavy computation runs at most once per run.
      # They are reset at the top of .run() via .resetComputeCaches() so a
      # re-run with changed options recomputes rather than serving stale results.
      .dataCache = NULL,
      # Result of .defineEventIndicator(), kept so .run() can render the
      # recode disclosure without redoing the work.
      .eventRecode = NULL,
      .dataComputed = FALSE,
      # Number of rows dropped by the landmark filter, so the landmark
      # disclosure can state how many patients were excluded.
      .landmarkExcluded = NULL,
      .landmarkMissing = NULL,
      .coxCache = NULL,
      .coxComputed = FALSE,
      # TRUE from .startResults() until the first fit of the run has filled the interaction tables.
      .interactionsOpen = FALSE,
      # TRUE until .startResults() has run: messages are held back, because a refused
      # run must not show its warnings over the previous results.
      .checking = FALSE,
      .heldMessages = list(),

      # R6 locks the private environment, so a field must be DECLARED here before
      # anything may assign to it. These were only ever assigned (in .init() and
      # friends), which threw "cannot add bindings to a locked environment" and
      # aborted the analysis during init - before any result was produced.
      .perf_timers = NULL,
      .nom_object = NULL,
      # Timepoints the nomogram actually used (after validation), so the
      # summary text describes the axes that were drawn.
      .nom_times = NULL,
      .validation_time = NULL,
      .analysis_times = NULL,


      # HTML notice helper (replaces self$results$insert(N, jmvcore::Notice))
      # See R/survivalcont.b.R:700-743 for canonical pattern.
      # Dedicated Html outputs support the module's multi-line notice layout.
      # library-audit 2026-11-20 jsurvival [LOW] DEFERRED: Html message panels kept by maintainer
      #   decision; revisit when these messages have been tried as jmvcore::Notice in the jamovi app
      # Plot window in the output time unit: the factory 60 / 12 mean five years / one year
      # (.plotWindow() in utils-survivaldata.R), any other value is used as entered.
      .plotEndTime = function() .plotWindow(self$options$endplot, self$options$byplot, self$options$timetypeoutput)$end,
      .plotBy = function() .plotWindow(self$options$endplot, self$options$byplot, self$options$timetypeoutput)$by,

      .addHtmlMessage = function(type, title, message) {
          # render-state: .checking - FALSE outside .run(), so a plot redrawn from a saved file never holds
          if (private$.checking) {
              private$.heldMessages[[length(private$.heldMessages) + 1L]] <- list(type, title, message)
              return(invisible(NULL))
          }
          output_name <- switch(type,
              "error" = "errors",
              "strongWarning" = "strongWarnings",
              "warning" = "warnings",
              "info" = "infoMessages",
              "warnings"
          )
          css_class <- switch(type,
              "error" = "error-message",
              "strongWarning" = "strong-warning-message",
              "warning" = "warning-message",
              "info" = "info-message",
              "warning-message"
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
              '<div class="%s" style="margin: 10px 0; padding: 10px; border-left: 4px solid %s; background-color: rgba(138, 155, 172, 0.06); color: inherit;"><strong>%s:</strong> %s</div>',
              css_class,
              border_color,
              htmltools::htmlEscape(title),
              htmltools::htmlEscape(message)
          )
          # Deduplicate notices: the central Cox model (.cox_model) is re-fit by
          # many downstream consumers within a single run, and each call may emit
          # the same EPV / event-count / proportional-hazards notice. Append only
          # if this exact notice is not already shown.
          if (!grepl(new_message, current_content, fixed = TRUE)) {
              self$results[[output_name]]$setContent(paste0(current_content, new_message))
          }
          self$results[[output_name]]$setVisible(TRUE)
      },

      # Landmark analyses drop everyone whose follow-up ended before the
      # landmark AND reset the clock to the landmark, so every time below is
      # measured from the landmark and is conditional on surviving to it. A bare
      # "Landmark time used as: 12 months" did not say either of those things.
      .landmarkDisclosure = function(landmark) {
          n_excluded <- private$.landmarkExcluded
          excl <- if (is.null(n_excluded) || is.na(n_excluded) || n_excluded <= 0) ""
              else paste0(" ", .fmt(.("Patients whose follow-up ended at or before the landmark were excluded (n = {n} removed)."), n = n_excluded))
          n_missing <- private$.landmarkMissing
          if (!is.null(n_missing) && !is.na(n_missing) && n_missing > 0)
              excl <- paste0(excl, " ", .fmt(.("Patients with no follow-up time could not be assessed at the landmark and were also excluded (n = {n})."), n = n_missing))
          paste0(
              "<br><b>", .fmt(.("Landmark analysis at {time} {unit}."), time = format(landmark), unit = .timeUnitWord(self$options$timetypeoutput)), "</b>",
              excl, " ",
              .("All times reported here are measured FROM the landmark, not from study entry, and all estimates are conditional on being event-free at the landmark. They are not comparable with unlandmarked survival times.")
          )
      },

      # The landmark in force, or NULL. A landmark at 0 keeps the clock where it was.
      .landmarkOffset = function() {
          if (!isTRUE(self$options$uselandmark)) return(NULL)
          offset <- jmvcore::toNumeric(self$options$landmark)
          if (length(offset) != 1L || !is.finite(offset) || offset <= 0) return(NULL)
          offset
      },

      # Same sentence as survivalcont: every time-based table says what its clock is.
      .landmarkNote = function(tbl) {
          offset <- private$.landmarkOffset()
          if (is.null(offset)) return(invisible(NULL))
          tbl$setNote("landmark", .fmt(.("Times are measured from the landmark at {offset} {unit}, not from diagnosis; add {offset} to express a time as time from diagnosis."), offset = round(offset, 2), unit = .timeUnitWord(self$options$timetypeoutput)))
          invisible(NULL)
      },

      # The output unit for a sentence or a table cell that names a time.
      .timeUnitLabel = function() {
          unit <- .timeUnitWord(self$options$timetypeoutput)   # translated word, not the option token
          if (is.null(private$.landmarkOffset())) unit
          else .fmt(.("{unit} from the landmark"), unit = unit)
      },

      .timeAxisLabel = function() {
          unit <- .timeUnitWord(self$options$timetypeoutput)
          if (is.null(private$.landmarkOffset())) .pasteT(.("Time ({unit})"), unit = unit)
          else .pasteT(.("Time ({unit}) from landmark"), unit = unit)
      },

      # Reset the per-run compute caches so a re-run recomputes cleaned data and
      # the Cox model with the current options. Called at the top of .run().
      .resetComputeCaches = function() {
          private$.dataCache <- NULL
          private$.dataComputed <- FALSE
          private$.landmarkExcluded <- NULL
          private$.landmarkMissing <- NULL
          private$.coxCache <- NULL
          private$.coxComputed <- FALSE
          private$.nom_object <- NULL
          private$.nom_times <- NULL
      },

      # Clear the four HTML notice outputs at the start of each run. .addHtmlMessage
      # appends to existing content, and these items have no clearWith in .r.yaml,
      # so without this reset a notice that no longer applies (e.g. a low-event
      # warning after the user adds data) would persist stale across re-runs.
      .initializeMessageOutputs = function() {
          for (nm in c("errors", "strongWarnings", "warnings", "infoMessages")) {
              self$results[[nm]]$setContent("<div></div>")
              self$results[[nm]]$setVisible(FALSE)
          }
          self$results$eventRecodeInfo$setContent("<div></div>")
      },

      # An early return leaves the previous model's text on screen: jamovi restores an
      # Html item's content even when clearWith matched, and its view ignores `stale`
      # and skips an empty string, so the old sentences would sit beside empty tables.
      # The walk covers a panel added later. Kept: the notices and the welcome text,
      # and the static explanations .init() fills once the inputs are complete.
      .blankHtmlPanels = function() {
          keep <- c("todo", "errors", "strongWarnings", "warnings", "infoMessages")
          if (private$.validateSurvivalInputs()$valid)
              keep <- c(keep, "glossaryPanel", "assumptionsPanel", "multivariableCoxExplanation",
                        "adjustedSurvivalExplanation", "riskScoreExplanation", "nomogramExplanation",
                        "personTimeExplanation", "stratifiedAnalysisExplanation",
                        "survivalPlotsExplanation")
          for (item in self$results$items)
              if (inherits(item, "Html") && !(item$name %in% keep))
                  item$setContent("<div></div>")
          invisible(NULL)
      },

      # An adjusted table that cannot be filled keeps its laid-out rows (or gets one blank row) and says why;
      # the client can keep the previous cells of a table that comes back without rows.
      .blankAdjustedTables = function(note, keys = c("adjustedSurvTable", "adjustedMedianTable",
                                                     "adjustedCoxTable", "adjustedCoxPHTable")) {
          if (!isTRUE(self$options$ac) || !isTRUE(self$options$ac_summary))
              return(invisible(NULL))
          if (!isTRUE(self$options$ph_cox)) keys <- setdiff(keys, "adjustedCoxPHTable")
          for (key in keys) {
              table <- self$results[[key]]
              if (table$rowCount > 0L) {
                  # Laid out and never filled: a filled row has a value in this column.
                  col <- c(adjustedSurvTable = "surv", adjustedMedianTable = "records",
                           adjustedCoxTable = "HR", adjustedCoxPHTable = "chisq")[[key]]
                  if (is.null(table$getCell(rowNo = 1, col = col)$value)) {
                      .blankOpenRows(table, col, NULL)
                      table$setNote("unavailable", note)
                  }
                  next
              }
              cells <- names(table$columns)
              table$addRow(rowKey = "unavailable",
                           values = stats::setNames(rep(list(""), length(cells)), cells))
              table$setNote("unavailable", note)
          }
          invisible(NULL)
      },

      # No model: the messages give the cause, the laid-out tables say they are not filled.
      .explainWithheldTables = function() {
          private$.blankAdjustedTables(.("Adjusted curves unavailable"))
          if (isTRUE(self$options$person_time))
              self$results$personTimeTable$setNote("unavailable", .("Person-time unavailable"))
          if (self$results$fittedTable$rowCount > 0L && is.null(self$results$fittedTable$notes$convergence))
              self$results$fittedTable$setNote("unavailable", private$.noResultNote())
          private$.blankUnfilledTables()
      },

      .noResultNote = function() .("Not calculated. The messages above the tables give the reason."),

      # The end of a run: a row that no step filled is blank and says so.
      .blankUnfilledTables = function() {
          cols <- c(interactionTest = "hr", subgroupHR = "hr", survMetricsTable = "value",
                    cox_phTable = "chisq", riskScoreTable = "n_patients", nomogramPoints = "points",
                    modelContributionTable = "lrt")
          for (name in names(cols))
              .blankOpenRows(self$results[[name]], cols[[name]], private$.noResultNote())
      },

      # The levels of each explanatory variable, one row each in the person-time table. `.init()`
      # reads them from the column; the values of a column that is not a factor are known only
      # from the analyzed rows (`analyzed`, with its column names in `columns`).
      .personTimeGroups = function(analyzed = NULL, columns = NULL) {
          groups <- list()
          for (k in seq_along(self$options$explanatory)) {
              name <- self$options$explanatory[[k]]
              found <- levels(self$data[[name]])
              if (is.null(found) && !is.null(analyzed)) {
                  x <- analyzed[[columns[k]]]
                  found <- if (is.factor(x)) levels(droplevels(x)) else unique(x)
              }
              # A declared NA level is a missing value, as in the model.
              for (level in as.character(found[!is.na(found)]))
                  groups[[length(groups) + 1L]] <- list(
                      key = paste0("grp_", length(groups) + 2L), column = columns[k], level = level,
                      label = .rocLabel(paste0(name, ": ", level), note = FALSE))
          }
          groups
      },

      # The overall row, one row per level and one per interval between two cutpoints are laid out before the
      # calculation; a level without patients and an interval without follow-up keep their row.
      .layoutPersonTime = function(groups) {
          blank <- list(events = "", person_time = "", rate = "", rate_ci_lower = "", rate_ci_upper = "")
          cuts <- private$.positiveTimes(self$options$time_intervals)
          intervals <- private$.intervalLabel(utils::head(c(0, cuts), -1L), cuts)
          .layoutRows(
              self$results$personTimeTable,
              c(list(1), lapply(groups, function(g) g$key), as.list(private$.intervalKey(seq_along(cuts)))),
              lapply(c(.("Overall (0-max)"), vapply(groups, function(g) g$label, character(1)), intervals),
                     function(label) c(list(interval = label), blank)))
      },

      .intervalKey = function(i) if (length(i)) paste0("int_", i + 1L) else character(0),

      .intervalLabel = function(from, to)
          vapply(seq_along(to), function(i) paste0(.fmtTimeLabel(from[i]), "-", .fmtTimeLabel(to[i])),
                 character(1)),

      # The usable entries of a list of times; the steps that read the list report the others.
      .positiveTimes = function(text) {
          times <- suppressWarnings(as.numeric(trimws(unlist(strsplit(text, ",")))))
          sort(unique(times[is.finite(times) & times > 0]))
      },

      # The model the selected variables and their declared levels describe, known before any row is
      # read: the parts of a coxph that name its coefficients. In the run `used` is the fitted
      # model's $xlevels, so that the reference is the first level with patients. NULL when a
      # predictor has no declared levels (text), or more than the row limit: then the rows come
      # from the fitted model.
      .expectedModel = function(used = NULL) {
          if (!is.data.frame(self$data)) return(NULL)
          withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
          data <- self$data[0, , drop = FALSE]
          labels <- stats::setNames(names(data), private$.cleanNames(data))
          names(data) <- names(labels)
          cleaned <- function(x) names(labels)[match(unlist(x), labels)]
          factors <- cleaned(self$options$explanatory)
          numbers <- cleaned(self$options$contexpl)
          strata <- if (isTRUE(self$options$use_stratify)) cleaned(self$options$stratvar)
          interactions <- .mapInteractionTerms(self$options$interactions, as.list(labels), strict = TRUE)
          if (anyNA(c(factors, numbers, strata, unlist(interactions)))) return(NULL)
          interactions <- .expandHierarchicalInteractions(interactions)$terms

          declared <- list()
          for (v in union(factors, strata)) {
              lv <- levels(data[[v]])
              declared[[v]] <- lv[!is.na(lv)]
              if (length(declared[[v]]) < 2L || length(declared[[v]]) > 200L) return(NULL)
              data[[v]] <- factor(character(0), levels = union(used[[v]][1L], declared[[v]]))
          }
          for (v in numbers) data[[v]] <- numeric(0)

          covariates <- setdiff(c(factors, numbers), strata)
          if (!length(covariates) && !length(interactions)) return(NULL)
          tt <- stats::delete.response(stats::terms(.buildSurvivalFormula("mytime", "myoutcome",
              predictors = covariates, interaction_terms = .interactionTermsForFormula(interactions))))
          frame <- stats::model.frame(tt, data)
          design <- stats::model.matrix(tt, frame)
          term_no <- attr(design, "assign")
          keep <- term_no > 0L
          fit <- list(
              coefficients = stats::setNames(rep(NA_real_, sum(keep)), colnames(design)[keep]),
              assign = split(seq_len(sum(keep)),
                             factor(attr(tt, "term.labels")[term_no[keep]], attr(tt, "term.labels"))),
              contrasts = attr(design, "contrasts"), xlevels = stats::.getXlevels(tt, frame), terms = tt)
          list(fit = fit, data = data, labels = labels, levels = declared, factors = factors,
               numbers = numbers, strata = strata, interactions = interactions)
      },

      # Row labels of the coefficients in the Cox and Fine-Gray tables.
      .coefLabels = function(cox_model, data, display) {
          cond <- suppressWarnings(.coefConditions(cox_model, data, display))$coef
          terms <- private$.coefTerms(cox_model, display)
          vapply(seq_along(terms), function(i) private$.termLabel(terms[[i]], cond[i]), character(1))
      },

      # The main table before the run: `ids` identify the rows ("<variable>|<level>", or the
      # coefficient), the value cells are blank. A level keeps the place it has in the variable.
      .expectedMainTable = function(model) {
          if (is.null(model)) return(NULL)
          coefs <- names(stats::coef(model$fit))
          if (.competingDeclared(self$options, self$data)) {
              table <- data.frame(private$.coefLabels(model$fit, model$data, model$labels), "", "")
              names(table) <- c(.("Variable"), .("sHR (95% CI)"), .("p-value"))
              return(list(ids = coefs, table = table))
          }
          crossed <- sort(coefs[unlist(model$fit$assign[.interactionTermNames(model$fit)])])
          # A crossed term keeps its coefficient name unless a variable had to be renamed.
          display <- model$labels[c(model$factors, model$numbers)]
          if (!any(names(display) != display)) display <- NULL
          rows <- c(
              lapply(model$factors, function(v) {
                  lv <- model$levels[[v]]
                  data.frame(id = paste0(model$labels[[v]], "|", lv),
                             label = c(model$labels[[v]], rep("", length(lv) - 1L)), level = lv)
              }),
              lapply(model$numbers, function(v)
                  data.frame(id = paste0(model$labels[[v]], "|Mean (SD)"), label = model$labels[[v]],
                             level = "Mean (SD)")),
              if (length(crossed))
                  list(data.frame(id = paste0(crossed, "|Interaction"),
                                  label = .displayTerm(crossed, display), level = "Interaction")))
          rows <- do.call(rbind, rows)
          table <- data.frame(rows$label, rows$level, "", "", "")
          names(table) <- c(sprintf("Dependent: Surv(%s, %s)", private$.endpointNames()[1L],
                                    private$.endpointNames()[2L]),
                            " ", "all", "HR (univariable)", "HR (multivariable)")
          list(ids = rows$id, table = table)
      },

      .endpointNames = function()
          c(if (isTRUE(self$options$tint)) .("Calculated time") else self$options$elapsedtime,
            if (isTRUE(self$options$multievent)) .("Redefined outcome") else self$options$outcome),

      .layoutMainTable = function() {
          expected <- if (private$.validateSurvivalInputs()$valid)
              private$.expectedMainTable(private$.expectedModel())
          .populateSurvivalTable(self$results$fittedTable,
                                 if (length(expected$ids) <= 200L) expected$table else data.frame())
      },

      # The fitted rows, with a blank row for every level that no patient has.
      .fillMainTable = function(shown, ids, cox_model) {
          full <- private$.expectedMainTable(private$.expectedModel(cox_model$xlevels))
          at <- match(ids, full$ids)
          if (anyNA(at) || is.unsorted(at) || length(full$ids) > 200L) {
              .populateSurvivalTable(self$results$fittedTable, shown)
              return(invisible(NULL))
          }
          values <- seq(ncol(shown) - (if (ncol(shown) == 3L) 1L else 2L), ncol(shown))
          full$table[at, values] <- shown[values]
          .populateSurvivalTable(self$results$fittedTable, full$table)
          for (row in setdiff(seq_along(full$ids), at))
              self$results$fittedTable$addFootnote(rowKey = as.character(row),
                  col = paste0("column", values[1L]),
                  note = .("No patients remain in this group after exclusions."))
      },

      # Keys and label cells of the rows that the options, the variables and their levels decide.
      # `groups`: the groups of the adjusted curves.
      .expectedRows = function(name, model, groups = private$.adjustedGroups()) {
          rows <- function(keys, ...) {
              cells <- list(...)
              list(keys = as.list(keys),
                   labels = lapply(seq_along(keys), function(i) lapply(cells, function(x) x[[i]])))
          }
          cell <- function(x) .rocLabel(x, note = FALSE)
          stratified <- isTRUE(self$options$use_stratify) && length(self$options$stratvar) > 0L
          competing <- .competingDeclared(self$options, self$data)
          coefs <- names(stats::coef(model$fit))
          switch(name,
              adjustedSurvTable = {
                  times <- private$.adjustedTimes()
                  rows(private$.adjustedKey(rep(groups, each = length(times)), rep(times, length(groups))),
                       strata = cell(rep(groups, each = length(times))), time = rep(times, length(groups)))
              },
              adjustedMedianTable = rows(groups, factor = cell(groups)),
              riskScoreTable = if (!stratified) {
                  codes <- private$.riskGroupCodes(private$.riskGroupCount())
                  rows(codes, group = unname(private$.riskGroupLabels()[codes]))
              },
              survMetricsTable = if (!competing) {
                  labels <- private$.metricLabels(
                      if (!stratified) private$.positiveTimes(self$options$survmetrics_timepoints))
                  rows(names(labels), metric = unname(labels))
              },
              adjustedCoxTable = if (!is.null(model))
                  rows(coefs, Variable = cell(private$.coefLabels(model$fit, model$data, model$labels))),
              cox_phTable = , adjustedCoxPHTable = if (!is.null(model)) {
                  terms <- c(.displayTerm(names(model$fit$assign), model$labels), "GLOBAL")
                  rows(seq_along(terms), term = cell(terms))
              },
              modelContributionTable = if (!is.null(model) && !competing) {
                  terms <- .deletionTerms(model$fit$terms)
                  if (length(terms$covariates) + length(model$strata) >= 2L)
                      rows(terms$droppable, term = cell(.displayTerm(terms$droppable, model$labels)))
              },
              interactionTest = if (length(model$interactions)) {
                  crossed <- coefs[sort(unlist(model$fit$assign[.interactionTermNames(model$fit)]))]
                  rows(crossed, term = cell(.displayTerm(crossed, model$labels)))
              },
              subgroupHR = if (!competing) private$.expectedSubgroupRows(model, rows),
              # Interactions give one scale per combination of values, which rms chooses.
              nomogramPoints = if (!is.null(model) && !length(model$interactions) && !stratified) {
                  shown <- private$.nomogramCell(rep(model$labels[model$factors],
                                                     lengths(model$levels[model$factors])))
                  values <- private$.nomogramCell(unlist(model$levels[model$factors]))
                  rows(private$.nomogramKey(shown, values), variable = shown, value = values)
              })
      },

      # One row per level of the moderator and effect of the focal variable, for each two-way
      # interaction with a categorical moderator.
      .expectedSubgroupRows = function(model, rows) {
          grid <- do.call(rbind, lapply(model$interactions, function(term) {
              info <- .interactionModeratorInfo(term, model$data)
              # A stratified focal variable has no coefficient of its own to read the effect from.
              if (!info$twoway || !info$categorical_moderator || info$focal %in% model$strata)
                  return(NULL)
              effects <- levels(model$data[[info$focal]])[-1L]
              held <- private$.heldText(model$fit, info, model$data, model$labels)
              cells <- expand.grid(
                  effect = if (length(effects)) effects else info$focal,
                  level = model$levels[[info$moderator]], stringsAsFactors = FALSE)
              cells$key <- private$.subgroupKey(info, cells$level, cells$effect)
              if (nzchar(held)) cells$level <- paste0(cells$level, " (at ", held, ")")
              if (!length(effects)) cells$effect <- .displayTerm(info$focal, model$labels)
              cells$term <- paste(.displayTerm(c(info$focal, info$moderator), model$labels),
                                  collapse = " * ")
              cells
          }))
          if (is.null(grid)) return(NULL)
          rows(grid$key, interaction = .rocLabel(grid$term, note = FALSE),
               moderator_level = .rocLabel(grid$level, note = FALSE),
               focal_effect = .rocLabel(grid$effect, note = FALSE))
      },

      .subgroupKey = function(info, level, effect)
          paste(info$focal, info$moderator, level, effect, sep = "|"),

      # A second interaction on the focal variable: the row holds that variable at its reference
      # or 0, so the row label has to say so. "" when there is none.
      .heldText = function(cox_model, info, data, display)
          paste(.conditionLabels(
              setdiff(.termPartners(cox_model, .escapeVariableNames(info$focal)), info$moderator),
              cox_model, data, display), collapse = ", "),

      # The rows of every table that .init() can know. .startResults() lays them out again after
      # clearing the tables, and .run() fills them by key.
      .layoutTables = function() {
          if (!private$.validateSurvivalInputs()$valid) return(invisible(NULL))
          if (isTRUE(self$options$person_time))
              private$.layoutPersonTime(private$.personTimeGroups())
          names <- c("interactionTest", "subgroupHR", "survMetricsTable", "cox_phTable",
                     "riskScoreTable", "nomogramPoints", "modelContributionTable", "adjustedSurvTable",
                     "adjustedMedianTable", "adjustedCoxTable", "adjustedCoxPHTable")
          group <- self$options$adjexplanatory
          if (length(group) && !group %in% c(self$options$explanatory, self$options$stratvar)) {
              names <- grep("^adjusted", names, value = TRUE, invert = TRUE)
              private$.blankAdjustedTables(.("Adjustment variable is not in the model"))
          }
          names <- Filter(function(name) isTRUE(self$results[[name]]$visible), names)
          if (!length(names)) return(invisible(NULL))
          model <- private$.expectedModel()
          for (name in names) {
              rows <- private$.expectedRows(name, model)
              if (length(rows$keys) <= 200L)
                  .layoutRows(self$results[[name]], rows$keys, rows$labels)
          }
          invisible(NULL)
      },

      # The same rows once the model is fitted: the reference can be another level than before the
      # run. `keys` are the rows the run has; if one was not expected, or there are more rows than
      # the limit, all come from the run.
      .layoutFitted = function(name, cox_model, keys, ...) {
          rows <- private$.expectedRows(name, private$.expectedModel(cox_model$xlevels), ...)
          .deleteTableRows(self$results[[name]])
          if (length(rows$keys) <= 200L && all(keys %in% unlist(rows$keys)))
              .layoutRows(self$results[[name]], rows$keys, rows$labels)
      },

      # The groups of the adjusted curves, in the order of the curves.
      .adjustedGroups = function() {
          if (identical(self$options$ac_method, "single")) return(.("Overall"))
          group <- self$options$adjexplanatory
          sort(levels(if (length(group)) self$data[[group]]))
      },

      .adjustedTimes = function() {
          times <- private$.positiveTimes(self$options$cutp)
          if (length(times)) times else private$.getDefaultCutpoints()
      },

      .adjustedKey = function(group, time) paste(group, time, sep = "|"),

      .riskGroupCount = function() switch(self$options$numRiskGroups, four = 4, three = 3, two = 2),

      .riskGroupCodes = function(n)
          if (n == 2) c("Low Risk", "High Risk")
          else if (n == 3) c("Low Risk", "Intermediate Risk", "High Risk")
          else c("Low Risk", "Intermediate-Low Risk", "Intermediate-High Risk", "High Risk"),

      .metricLabels = function(times) {
          unit <- private$.timeUnitLabel()
          out <- c(c = .("Concordance index (Harrell's C)"))
          for (t in times) {
              out[paste0("brier|", t)] <- .fmt(.("Brier score (t = {t} {unit})"), t = t, unit = unit)
              out[paste0("auc|", t)] <- .fmt(.("Time-dependent AUC (t = {t} {unit})"), t = t, unit = unit)
          }
          if (length(times))
              out["ibs"] <- .fmt(.("Integrated Brier Score (0 to {t} {unit})"), t = max(times), unit = unit)
          out
      },

      .nomogramCell = function(x)
          gsub("<(?=[A-Za-z/!?])", "< ", trimws(as.character(x)), perl = TRUE),

      .nomogramKey = function(variable, value) paste(variable, value, sep = "|"),

      .clearUnavailableModelOutputs = function() {
          for (nm in c("interactionTest", "subgroupHR", "survMetricsTable",
                       "personTimeTable", "cox_phTable", "riskScoreTable",
                       "nomogramPoints", "nomogramRisk", "adjustedSurvTable",
                       "adjustedMedianTable", "adjustedCoxTable", "adjustedCoxPHTable",
                       "modelContributionTable")) {
              tbl <- self$results[[nm]]
              .deleteTableRows(tbl)
              for (key in names(tbl$notes)) tbl$setNote(key, NULL)
          }
          for (nm in c("plot", "plot3", "plot8", "plotKM", "plot_adj",
                       "riskGroupPlot", "plot_nomogram", "survMetricsPlot"))
              self$results[[nm]]$setState(NULL)
          # Shown only by a failed test, see .cox_ph() and .adjustedCox().
          for (nm in c("cox_ph", "adjustedCoxPH")) {
              self$results[[nm]]$setContent("")
              self$results[[nm]]$setVisible(FALSE)
          }
          private$.layoutTables()
      },

      # The only place that empties the results: the first call of a run clears them and
      # shows the messages held so far, later calls do nothing. .cox_model_impl() calls it
      # once the model is fitted, .run() when it ends without one.
      # Every reject() comes before the first write, so a refused run leaves the previous results for jamovi to
      # grey.
      .startResults = function() {
          if (!private$.checking) return(invisible(NULL))
          private$.checking <- FALSE
          private$.interactionsOpen <- TRUE
          private$.layoutMainTable()
          private$.initializeMessageOutputs()
          private$.blankHtmlPanels()
          private$.clearUnavailableModelOutputs()
          # The scaffolded C-index rows can hold values jamovi copied back from
          # the previous run.
          private$.blankCIndexValidationRows()
          for (held in private$.heldMessages) do.call(private$.addHtmlMessage, held)
          private$.heldMessages <- list()
          invisible(NULL)
      },

      # Columns in the user's data sheet, which jamovi does not grey under an error:
      # replace prior patient values on every run, also when it is refused.
      .resetRiskOutputs = function() {
          if (is.null(self$data)) return()
          if (!isTRUE(self$options$calculateRiskScore) &&
              !isTRUE(self$results$addRiskScore$enabled) &&
              !isTRUE(self$results$addRiskGroup$enabled)) return()
          rows <- private$.sourceRowIds(self$data)
          self$results$addRiskScore$setRowNums(rows)
          self$results$addRiskScore$setValues(rep(NA_real_, length(rows)))
          self$results$addRiskGroup$setRowNums(rows)
          self$results$addRiskGroup$setValues(rep(NA_integer_, length(rows)))
      },

      # A sentence for every coefficient that holds an interacting variable at a fixed
      # value: which value, and whether that value is one any patient has. `cond` is
      # .coefConditions(). NULL when no term is conditioned.
      .conditioningNote = function(cond) {
          if (length(cond$terms) == 0) return(NULL)
          terms <- vapply(seq_along(cond$terms), function(i) {
              .fmt(.("{effect}: at {conditions}"),
                   effect = names(cond$terms)[i], conditions = cond$terms[[i]])
          }, character(1))
          note <- .fmt(.("These rows are not overall effects, because the variables are in an interaction. {terms}. At other values the hazard ratio differs and can change direction."),
                       terms = paste(terms, collapse = "; "))
          for (i in seq_len(nrow(cond$outside)))
              note <- paste(note, .fmt(.("{var} = 0 is outside the observed range ({low} to {high}), so that row describes no actual patient. To read the effect at a clinical value, subtract that value from {var} in the data and refit."),
                                       var = cond$outside$var[i],
                                       low = base::format(cond$outside$low[i], digits = 4, trim = TRUE),
                                       high = base::format(cond$outside$high[i], digits = 4, trim = TRUE)))
          note
      },

      # Keep model estimability (on the log scale) separate from the
      # representable range of exp(beta) and the display precision of tables.
      .hrRangeNote = function() {
        .("A hazard ratio or confidence limit is outside the numeric range. Choose a meaningful predictor unit and refit. The p-value tests the coefficient on the log hazard scale.")
      },

      .hrOutside = function(value) {
        !is.na(value) & (!is.finite(value) | value <= 0)
      },

      .hrWarn = function() {
        private$.addHtmlMessage("warning", .("Hazard ratio scale"), private$.hrRangeNote())
      },

      .hrText = function(value) {
        text <- rep(.("Not estimable"), length(value))
        valid <- is.finite(value) & value > 0
        scientific <- valid & (value < .005 | value >= 1e6)
        text[scientific] <- sprintf("%.2e", value[scientific])
        text[valid & !scientific] <- sprintf("%.2f", value[valid & !scientific])
        # exp() only gives 0 or +Inf beyond these conservative bounds.
        text[which(value == 0)] <- "<1e-323"
        text[which(value == Inf)] <- ">1e+308"
        text
      },

      .hrInterval = function(hr, lower, upper, suffix = "") {
        if (any(private$.hrOutside(c(hr, lower, upper)))) private$.hrWarn()
        # Separate the interval dash from signed exponents and bounds.
        lo <- private$.hrText(lower)
        hi <- private$.hrText(upper)
        sep <- ifelse(grepl("e[+-]", lo) | grepl("e[+-]", hi), " \u2013 ", "-")
        sprintf("%s (%s%s%s%s)", private$.hrText(hr), lo, sep, hi, suffix)
      },

      # Numeric result columns cannot carry a text bound. Footnote only the
      # affected cells, preserving the remaining estimates and finite p-values.
      .addHrRow = function(table, key, vals, missing_note) {
        cells <- c("hr", "ci_lower", "ci_upper")
        outside <- cells[private$.hrOutside(unlist(vals[cells], use.names = FALSE))]
        if (length(outside)) {
          private$.hrWarn()
          vals[outside] <- list("")  # A numeric NA renders as NaN in jamovi.
        }
        .fillRow(table, key, vals)
        .footnoteMissingCells(table, key, vals[setdiff(names(vals), outside)], missing_note)
        for (cell in outside)
          table$addFootnote(rowKey = key, col = cell, note = private$.hrRangeNote())
      },

      # Populate the interaction (effect-modification) test table and the
      # within-subgroup hazard-ratio table from a fitted Cox model. Called from
      # .run() only when interaction terms are requested. Pure numeric helpers
      # live in R/multisurvival-interactions.R.
      .populateInteractionTables = function(cox_model, cox_formula, data,
                                            real_interactions, conf_level,
                                            is_finegray) {
        # --- In-app explanatory panel (rendered once per run) ---
        # Base explanation (always shown). The continuous-variable caveat is
        # appended AFTER the subgroup loop, and only when the within-subgroup
        # table actually comes out empty (see below), so it does not clutter the
        # panel when subgroup HRs are present.
        interaction_expl_base <- paste0(
          "<div style='font-size:13px;line-height:1.55;max-width:100%;overflow-wrap:anywhere;'>",
          "<p><b>", .("Interaction (Effect-Modification) Test."), "</b> ",
          .("Each coefficient row tests an interaction contrast. For a term spanning several coefficients, read the joint test to assess overall effect modification. HR = 1 means no modification on that contrast."), " ",
          .("A treatment-by-biomarker interaction supports a predictive-biomarker claim only in an appropriate treatment-comparison design with pre-specified validation."), "</p>",
          "<p><b>", .("Within-Subgroup Hazard Ratios."), "</b> ",
          .("For each two-way interaction with a categorical moderator, these are conditional effects implied by the single full interaction model. The moderator is releveled and the same model is refitted; its focal coefficient and covariance give the subgroup HR, CI and p-value."), " ",
          .("If only one variable is categorical, that variable defines the subgroups. Continuous-by-continuous and higher-order interactions do not have discrete subgroup HRs here."), "</p>",
          "<p><b>", .("Comparison with separate subgroup fits."), "</b> ",
          .("The interaction model shares a baseline hazard and the non-interacting covariate effects across moderator levels, within any selected strata. Separate subgroup models estimate these independently. Their HRs, confidence intervals and p-values can differ substantially; neither closer estimates nor narrower intervals are guaranteed."), " ",
          .("Compare models on the same complete-case rows and choose the model assumptions to match the study question."), "</p>",
          "<p>", .("Subgroup p-values are exploratory and are not adjusted for multiple comparisons. Significance in one subgroup but not another does not establish effect modification; use the interaction test."), "</p></div>")
        self$results$interactionExplanation$setContent(interaction_expl_base)

        # --- Interaction (effect-modification) test table ---
        itab <- tryCatch(
          .interactionTestTable(cox_model, conf_level = conf_level),
          error = function(e) NULL
        )
        no_patients <- .("No patients remain in this group after exclusions.")
        keys <- itab$term
        display_names <- private$.displayNames(private$.cleandata())
        if (!is.null(itab) && nrow(itab) > 0)
          itab$term <- .displayTerm(itab$term, display_names)
        if (!is.null(itab) && nrow(itab) > 0) {
          itbl <- self$results$interactionTest
          if (private$.isCompetingRisk()) itbl$getColumn("hr")$setTitle("sHR")
          private$.layoutFitted("interactionTest", cox_model, keys)
          for (i in seq_len(nrow(itab))) {
            vals <- list(
              term     = .rocLabel(itab$term[i], note = FALSE),
              hr       = itab$hr[i],
              ci_lower = itab$ci_lower[i],
              ci_upper = itab$ci_upper[i],
              p        = itab$p[i]
            )
            private$.addHrRow(itbl, keys[i], vals,
              .("Not estimable: this interaction coefficient is aliased (a combination of levels with no observations, or redundant with other terms)."))
          }
          .blankOpenRows(itbl, "hr", no_patients)
          itbl$setNote("emkey",
            .("Each row tests whether the focal effect differs across the moderator (effect modification). A significant p indicates the effect is modified."))
          cond_note <- private$.conditioningNote(
            .coefConditions(cox_model, data, display_names))
          if (!is.null(cond_note)) itbl$setNote("conditioning", .rocLabel(cond_note, note = TRUE))

          # A term spanning several coefficients needs a JOINT test.
          #
          # Each row above is a 1-df Wald test on one interaction coefficient.
          # For a 3-level x 2-level interaction that is two rows, and neither
          # answers "is the effect modified by this variable at all?" -- the rows
          # can read as borderline evidence (p = 0.077) while the joint 2-df test
          # over the same model is clearly null (p = 0.154). Report the joint
          # test so the overall question is answered explicitly.
          jt <- tryCatch(.interactionJointTests(cox_model), error = function(e) NULL)
          if (!is.null(jt) && nrow(jt) > 0) {
            jt_terms <- .rocLabel(.displayTerm(jt$term, display_names), note = TRUE)
            itbl$setNote("joint", .fmt(
              .("Joint test of effect modification (all coefficients of the term at once), which is the test to read when a term spans more than one coefficient: {tests}. Individual rows are single-coefficient tests and can look more extreme than the joint test."),
              tests = paste(sprintf("%s: chi-square = %.2f, df = %d, %s",
                                    jt_terms, jt$chisq, jt$df,
                                    vapply(jt$p, .pValueText, character(1))),
                            collapse = "; ")))
          }
        }

        # --- Within-subgroup hazard ratios ---
        sg <- self$results$subgroupHR
        if (isTRUE(is_finegray)) {
          sg$setNote("fg",
            .("Within-subgroup hazard ratios are disabled in competing-risks (Fine-Gray) mode; interpret the interaction coefficient above instead."))
          return(invisible(NULL))
        }

        rowKey <- 0
        subs <- list()
        skipped_continuous <- FALSE
        skipped_highorder <- FALSE
        any_swapped <- FALSE
        nonconverged <- character(0)
        held_fixed <- character(0)
        for (term in real_interactions) {
          info <- .interactionModeratorInfo(term, data)
          if (!isTRUE(info$twoway)) {
            skipped_highorder <- TRUE
            next
          }
          if (!isTRUE(info$categorical_moderator)) {
            skipped_continuous <- TRUE
            next
          }
          if (isTRUE(info$swapped)) any_swapped <- TRUE
          sub <- tryCatch(
            .computeSubgroupHRs(cox_formula, data,
                                focal = info$focal, moderator = info$moderator,
                                conf_level = conf_level),
            error = function(e) NULL
          )
          if (is.null(sub)) next
          sub$key <- private$.subgroupKey(info, sub$moderator_level, sub$focal_effect)
          held <- private$.heldText(cox_model, info, data, display_names)
          if (nzchar(held)) {
            sub$moderator_level <- paste0(sub$moderator_level, " (at ", held, ")")
            held_fixed <- c(held_fixed, held)
          }
          subs[[length(subs) + 1L]] <- list(info = info, rows = sub)
        }
        private$.layoutFitted("subgroupHR", cox_model, unlist(lapply(subs, function(s) s$rows$key)))
        for (s in subs) {
          info <- s$info
          sub <- s$rows
          for (i in seq_len(nrow(sub))) {
            rowKey <- rowKey + 1
            conv <- is.null(sub$converged) || isTRUE(sub$converged[i])
            focal_disp <- if (identical(as.character(sub$focal_effect[i]), info$focal)) {
              .displayTerm(info$focal, display_names)
            } else {
              as.character(sub$focal_effect[i])
            }
            vals <- list(
              interaction     = .rocLabel(paste(.displayTerm(c(info$focal, info$moderator),
                                      display_names), collapse = " * "), note = FALSE),
              moderator_level = .rocLabel(if (conv) sub$moderator_level[i] else paste0(sub$moderator_level[i], " *"), note = FALSE),
              focal_effect    = .rocLabel(focal_disp, note = FALSE),
              hr              = sub$hr[i],
              ci_lower        = sub$ci_lower[i],
              ci_upper        = sub$ci_upper[i],
              p               = sub$p[i]
            )
            private$.addHrRow(sg, sub$key[i], vals, .("Not estimable in this subgroup."))
            if (!conv)
              nonconverged <- c(nonconverged, paste0(.displayTerm(sub$interaction[i], display_names), " (", sub$moderator_level[i], ")"))
          }
        }
        # A level without patients has no subgroup; a fit that failed has no estimate.
        observed <- unlist(lapply(real_interactions, function(term) {
          info <- .interactionModeratorInfo(term, data)
          if (!info$twoway) return(NULL)
          outer(unique(as.character(data[[info$moderator]])),
                if (is.numeric(data[[info$focal]])) info$focal else unique(as.character(data[[info$focal]])),
                function(level, effect) private$.subgroupKey(info, level, effect))
        }))
        .blankOpenRows(sg, "hr", .("Not estimable in this subgroup."), intersect(unlist(sg$rowKeys), observed))
        .blankOpenRows(sg, "hr", no_patients)
        # Subgroup HRs invite the classic misreading "significant in one subgroup,
        # not in the other, so the effect differs" -- say what they are, on the
        # table itself, whenever subgroup rows are shown.
        if (rowKey > 0)
          sg$setNote("exploratory",
            .("Within-subgroup hazard ratios are exploratory: their p-values are not adjusted for multiple comparisons, and a significant result in one subgroup but not in another is not evidence that the effect differs. Use the interaction test above to judge effect modification."))
        # Explain WHY the within-subgroup table is empty, in the explanation
        # panel, ONLY when it actually came out empty (rowKey == 0) for a known
        # structural reason (continuous moderator or higher-order term). When
        # subgroup HRs ARE shown this would be misleading, so it is suppressed.
        if (rowKey == 0 && (isTRUE(skipped_continuous) || isTRUE(skipped_highorder))) {
          self$results$interactionExplanation$setContent(paste0(
            interaction_expl_base,
            "<div style='font-size:13px;line-height:1.55;'>",
            "<p><b>", .("Why is this table empty?"), "</b> ",
            .("The interaction is read as <i>focal : moderator</i>: the first variable is the focal effect and the second is the moderator that defines the subgroups (if only the first variable is categorical, the two are swapped so the categorical variable becomes the moderator)."), " ",
            .("Subgroup HRs are computed only when the term is <b>2-way</b> and the moderator is <b>categorical</b>."), " ",
            .("Here both variables are continuous, or the term is higher-order, so no discrete subgroups can be formed; only the interaction coefficient in the table above is reported."), " ",
            .("Include a categorical variable in a 2-way interaction to see subgroup HRs."), "</p></div>"))
        }

        notes <- character(0)
        if (length(held_fixed) > 0)
          notes <- c(notes, .fmt(.("The focal variable is in a second interaction, so a row labelled at a value applies only at that value ({values}). At other values of that variable the hazard ratio differs."),
                                 values = paste(unique(held_fixed), collapse = "; ")))
        if (length(nonconverged) > 0)
          notes <- c(notes, .fmt(.("* Model did not converge for: {fits} (likely small-sample separation); interpret these HRs with extreme caution."),
                                 fits = paste(unique(nonconverged), collapse = "; ")))
        # Non-empty table but a continuous-moderator term was skipped: note it as
        # a footnote. The fully-empty case is covered by the panel caveat above,
        # so we do not repeat it here.
        if (isTRUE(skipped_continuous) && rowKey > 0)
          notes <- c(notes, .("Interactions with a continuous moderator are shown as a coefficient in the table above; per-subgroup HRs require a categorical moderator. If both variables in a term are continuous, no subgroups can be formed."))
        if (any_swapped)
          notes <- c(notes, .("Subgroups were defined by the categorical variable in each term."))
        if (isTRUE(skipped_highorder) && rowKey > 0)
          notes <- c(notes, .("Within-subgroup HRs are computed for 2-way interactions only."))
        if (length(notes) > 0)
          sg$setNote("sgnote", .rocLabel(paste(notes, collapse = " "), note = TRUE))
        invisible(NULL)
      },

      # Validation Helper Functions ----

      # Comprehensive Survival Analysis Input Validation
      #
      # Validates all required inputs for survival analysis including outcome variables,
      # time variables, and predictor variables. This is the main validation function
      # that orchestrates all validation checks.
      #
      # Returns a list containing:
      #   - valid: Boolean indicating if all inputs are valid
      #   - has_outcome: Boolean indicating if outcome variable is specified
      #   - has_time: Boolean indicating if time variables are properly specified
      #   - has_predictors: Boolean indicating if predictor variables are specified
      #
      # This function performs comprehensive validation by checking:
      # - Outcome variable presence
      # - Time variable configuration (either direct elapsed time or date-based calculation)
      # - Predictor variable specification (categorical or continuous explanatory variables)
      .validateSurvivalInputs = function() {
        has_outcome <- !is.null(self$options$outcome)
        has_time <- private$.validateTimeInputs()
        has_predictors <- private$.validatePredictorInputs()

        return(list(
          valid = has_outcome && has_time && has_predictors,
          has_outcome = has_outcome,
          has_time = has_time,
          has_predictors = has_predictors
        ))
      },

      # Time Variable Validation
      #
      # Validates time variable configuration for survival analysis. Supports both
      # direct elapsed time input and automatic calculation from diagnosis/follow-up dates.
      #
      # Returns: Boolean indicating if time variables are properly configured
      #
      # Checks two possible time configuration scenarios:
      # 1. Calculated time (tint = TRUE): Requires both dxdate and fudate
      # 2. Direct time (tint = FALSE): Requires elapsedtime variable
      .validateTimeInputs = function() {
        has_time_calc <- self$options$tint && !is.null(self$options$dxdate) && !is.null(self$options$fudate)
        has_time_direct <- !self$options$tint && !is.null(self$options$elapsedtime)
        return(has_time_calc || has_time_direct)
      },

      # Predictor Variable Validation
      #
      # Validates that at least one predictor variable is specified for the Cox model.
      # Accepts either categorical explanatory variables or continuous explanatory variables.
      #
      # Returns: Boolean indicating if predictor variables are specified
      #
      # Checks for the presence of either:
      # - Categorical explanatory variables (explanatory option)
      # - Continuous explanatory variables (contexpl option)
      # At least one type must be specified for multivariable analysis.
      .validatePredictorInputs = function() {
        return(length(self$options$explanatory) > 0 || length(self$options$contexpl) > 0)
      },

      # Performance Monitoring - Start Timer
      #
      # Starts a performance timer for a specific operation to measure execution time.
      # Used for monitoring long-running operations and optimizing performance bottlenecks.
      #
      # Parameters:
      #   operation_name - String identifier for the operation being timed
      #
      # Note: Stores the start time in private$.perf_timers list for later retrieval
      .startPerformanceTimer = function(operation_name) {
        private$.perf_timers <- list()
        private$.perf_timers[[operation_name]] <- Sys.time()
      },

      # Performance Monitoring - Stop Timer
      #
      # Stops a performance timer and calculates elapsed time for the operation.
      # Returns the execution time in seconds for performance analysis.
      #
      # Parameters:
      #   operation_name - String identifier for the operation being timed
      #
      # Returns: Numeric value representing elapsed time in seconds, or NULL if timer not found
      .stopPerformanceTimer = function(operation_name) {
        if (is.null(private$.perf_timers) || is.null(private$.perf_timers[[operation_name]])) {
          return(NULL)
        }

        elapsed <- difftime(Sys.time(), private$.perf_timers[[operation_name]], units = "secs")
        private$.perf_timers[[operation_name]] <- NULL

        return(as.numeric(elapsed))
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
        state_data <- if (is.data.frame(state)) state else
          if (is.list(state)) state$cleanData else NULL
        state_outcome <- if (!is.null(state_data)) state_data[["myoutcome"]] else NULL
        state_has_competing <- is.factor(state_outcome) &&
          all(c("Censored", "Event", "Competing") %in% levels(state_outcome))
        state_flag <- if (is.list(state)) isTRUE(state$has_competing) else FALSE

        state_flag ||
            state_has_competing ||
            isTRUE(private$.eventRecode$has_competing) ||
            (isTRUE(self$options$multievent) &&
                 identical(self$options$analysistype, "compete"))
      },

      .getDefaultCutpoints = function() {
        # Get default time cutpoints based on selected time unit
        # This ensures cutpoints are appropriate for the time scale
        #
        # Returns:
        #   Numeric vector of default cutpoints (1, 3, 5 year equivalents)

        time_unit <- self$options$timetypeoutput
        switch(time_unit,
               "days" = c(365, 1095, 1825),
               "weeks" = c(52, 156, 260),
               "months" = c(12, 36, 60),
               "years" = c(1, 3, 5),
               c(12, 36, 60)  # default to months
        )
      },

      # init ----
      .init = function() {
        .initEventRecodeTable(self$results$eventRecodeTable, self$options, self$data)
        # Initialize mutable private fields
        private$.nom_object <- NULL
        private$.perf_timers <- NULL
        private$.validation_time <- NULL
        private$.analysis_times <- NULL

        # Validate inputs using helper functions
        validation <- private$.validateSurvivalInputs()

        # Early exit if essential variables are missing - show welcome message
        # Visibility is declared in multisurvival.r.yaml (`visible:` on every
        # option-dependent item), so nothing is toggled here except the
        # welcome/instructions panel, shown until the required variables are
        # assigned. Plots stay blank until then: their renderers return FALSE
        # while the inputs are incomplete.
        self$results$todo$setVisible(!validation$valid)
        if (!validation$valid) {
          .clearIncompleteHtml(self$results)
          return()
        }
        group <- self$options$adjexplanatory
        if (isTRUE(self$options$ac) &&
            (!length(group) || !group %in% c(self$options$explanatory, self$options$stratvar))) {
          .clearIncompleteHtml(self$results, c("adjustedSurvTableSummary", "adjustedMedianSummary",
            "adjustedCoxSummary", "adjustedCoxText", "adjustedEstimandPanel"))
        }
        private$.layoutMainTable()
        private$.layoutTables()

        if (isTRUE(self$options$ci_optimism)) {
          cindex_labels <- private$.cindexValidationLabels()
          for (key in names(cindex_labels))
            self$results$cindexValidation$addRow(rowKey = key,
              values = list(metric = unname(cindex_labels[[key]])))
        }

        # Static explanatory content; display is gated by the declarative
        # `visible: (... && showExplanations)` expressions.
        if (self$options$showExplanations) {
          box <- function(bg, border, heading, body) paste0(
            "<div style='padding: 15px; background-color: ", bg, "; border-left: 4px solid ", border,
            "; border-radius: 5px; margin: 10px 0; color: inherit;'>",
            "<h4 style='color: inherit; margin-top: 0;'>", heading, "</h4>", body, "</div>")
          para <- function(...) paste0("<p style='line-height: 1.6;'>", paste0(...), "</p>")
          ul   <- function(...) paste0("<ul style='line-height: 1.6;'>", paste0("<li>", c(...), "</li>", collapse = ""), "</ul>")
          ol   <- function(...) paste0("<ol style='line-height: 1.6;'>", paste0("<li>", c(...), "</li>", collapse = ""), "</ol>")
          dt   <- function(term, def) paste0("<dt><b>", term, "</b></dt><dd style='margin-bottom: 10px;'>", def, "</dd>")

          self$results$glossaryPanel$setContent(box(
            "rgba(138, 155, 172, 0.06)", "#007bff", .("Statistical Terms Glossary"), paste0(
              "<dl style='line-height: 1.6;'>",
              dt(.("Hazard Ratio (HR)"), .("Relative instantaneous event rate under a proportional-hazards model. HR &gt; 1 indicates a higher fitted hazard and HR &lt; 1 a lower fitted hazard. It is not a cumulative-risk ratio or a causal effect by itself.")),
              dt(.("C-index (Concordance Index)"), .("Measures rank discrimination among comparable patient pairs. 0.5 indicates chance ordering and 1.0 perfect ordering. There are no universal clinical cut-offs; adequacy depends on the intended use, outcome, case mix, and external validation.")),
              dt(.("EPV (Events Per Variable)"), .("Number of events divided by estimated model coefficients. Ten EPV is a conventional diagnostic rule, not a mathematical minimum or guarantee; lower EPV increases concern about instability, small-sample bias, and optimistic performance.")),
              dt(.("Proportional Hazards (PH) Assumption"), .("Core assumption of Cox regression that the hazard ratio stays constant over time. Tested using cox.zph; p &gt; 0.05 means no departure was detected, which is not the same as the assumption holding. If violated, consider time-varying effects or stratification.")),
              dt(.("Fine-Gray Model (Competing Risks)"), .("Extension of Cox regression for competing risks that models subdistribution hazards. Appropriate when interested in cumulative incidence functions. Hazard ratios are not directly comparable to cause-specific Cox models.")),
              dt(.("Censoring"), .("Observation where the event of interest has not occurred before follow-up ends. Standard analyses assume censoring is non-informative, conditional on the model and study design.")),
              dt(.("Person-Time"), .("Sum of time each individual is observed (at risk) in the study. Used to calculate incidence rates; accounts for varying follow-up durations across participants.")),
              "</dl>")))

          self$results$assumptionsPanel$setContent(box(
            "rgba(255, 202, 33, 0.23)", "#ffc107", .("Cox Model Assumptions and Caveats"), paste0(
              para("<b>", .("Before interpreting results, verify these assumptions:"), "</b>"),
              ul(paste0("<b>", .("Proportional Hazards:"), "</b> ", .("Hazard ratios remain constant over time. Check using the PH diagnostic test (cox.zph). If p &lt; 0.05 for any variable, consider time-varying effects or stratification.")),
                 paste0("<b>", .("Independent Censoring:"), "</b> ", .("Censoring is unrelated to the event risk. Verify through study design (for example, administrative censoring is typically safe; loss to follow-up may be informative).")),
                 paste0("<b>", .("Linear Relationships:"), "</b> ", .("Continuous predictors have linear effects on the log hazard. Check using martingale residuals or categorize continuous variables.")),
                 paste0("<b>", .("Adequate Information:"), "</b> ", .("Review events per estimated coefficient, confidence intervals, separation, and validation. Ten EPV is a conventional warning threshold, not a hard validity boundary.")),
                 paste0("<b>", .("No Influential Outliers:"), "</b> ", .("Extreme observations can distort estimates. Check deviance residuals and dfbeta plots.")),
                 paste0("<b>", .("Correct Time Origin:"), "</b> ", .("All subjects enter at time zero (or use left truncation for delayed entry)."))),
              para("<b>", .("Common Pitfalls:"), "</b>"),
              ul(.("Too many predictors relative to events (low EPV) leads to overfitting"),
                 .("Ignoring PH violations can bias hazard ratio estimates"),
                 .("Mixing cause-specific and subdistribution hazards in competing risks"),
                 .("Extrapolating beyond observed follow-up times")))))

          self$results$multivariableCoxExplanation$setContent(box(
            "rgba(33, 144, 255, 0.11)", "#2196F3", .("Understanding Multivariable Cox Regression"), paste0(
              para(.("This analysis adjusts for multiple variables simultaneously, providing <b>conditional associations</b> for each term given the others in the fitted model.")),
              ul(paste0("<b>", .("Hazard Ratio (HR) &gt; 1:"), "</b> ", .("Higher fitted instantaneous event rate")),
                 paste0("<b>", .("Hazard Ratio (HR) &lt; 1:"), "</b> ", .("Lower fitted instantaneous event rate")),
                 paste0("<b>", .("Hazard Ratio (HR) = 1:"), "</b> ", .("No fitted hazard-rate association on that contrast"))),
              para("<i>", .("Example:"), "</i> ", .("HR = 2.0 means the hazard is doubled; HR = 0.5 means the hazard is halved compared to the reference group.")))))

          if (self$options$ac) {
            self$results$adjustedSurvivalExplanation$setContent(box(
              "rgba(255, 169, 33, 0.14)", "#ff9800", .("Understanding Adjusted Survival Curves"), paste0(
                para(.("Adjusted curves are model-based survival or cumulative-incidence predictions under the selected standardization.")),
                para("<b>", .("Key Points:"), "</b>"),
                ul(.("The standardized option averages predictions over all observed patients; the reference-profile option uses one mean/mode profile"),
                   .("Useful for model-based comparisons conditional on the measured covariates included in the model"),
                   .("Does not remove bias from unmeasured confounding or model misspecification")))))
          }
          if (self$options$calculateRiskScore) {
            self$results$riskScoreExplanation$setContent(box(
              "rgba(153, 33, 170, 0.12)", "#9c27b0", .("Understanding Risk Score Analysis"), paste0(
                para(.("The displayed score is exp(centered linear predictor), a relative Cox risk score rather than an absolute event probability.")),
                para("<b>", .("How It Works:"), "</b>"),
                ul(paste0("<b>", .("Calculation:"), "</b> ", .("Exponentiated, centered coefficient-weighted linear predictor")),
                   paste0("<b>", .("Higher scores"), "</b> ", .("indicate a higher fitted hazard relative to the centering reference")),
                   paste0("<b>", .("Risk groups"), "</b> ", .("are created by dividing patients into quantiles (tertiles, quartiles, etc.)"))),
                para("<b>", .("Clinical caution:"), "</b> ", .("These are apparent, data-derived groups. Do not use them to allocate treatment or resources without calibration, external validation, and an independently justified clinical decision rule.")))))
          }
          if (self$options$showNomogram) {
            self$results$nomogramExplanation$setContent(box(
              "rgba(33, 159, 43, 0.1)", "#4caf50", .("Understanding Nomograms"), paste0(
                para(.("A nomogram is a <b>graphical representation</b> of predictions from the fitted regression model.")),
                para("<b>", .("How to Use:"), "</b>"),
                ol(.("Find each predictor's value on its scale"),
                   .("Draw a line straight up to the <b>Points</b> axis to get points for that variable"),
                   .("Add up all points to get the <b>Total Points</b>"),
                   .("Find the total on the <b>Total Points</b> axis"),
                   .("Draw a line down to read the predicted <b>event probability</b> at each timepoint")),
                para("<i>", .("Clinical caution:"), "</i> ", .("This nomogram is derived and evaluated in the same data. It is not a point-of-care decision tool without calibration, internal validation, and external validation in the intended population.")))))
          }
          if (self$options$person_time) {
            self$results$personTimeExplanation$setContent(box(
              "rgba(230, 33, 99, 0.12)", "#e91e63", .("Understanding Person-Time Analysis"), paste0(
                para(.("Person-time measures the <b>total time individuals are at risk</b> in your study, accounting for different follow-up durations.")),
                para("<b>", .("Key Concepts:"), "</b>"),
                ul(paste0("<b>", .("Person-time units:"), "</b> ", .("Sum of follow-up time for all individuals (for example, person-years)")),
                   paste0("<b>", .("Incidence rate:"), "</b> ", .("Number of events \u00f7 person-time (for example, events per 1000 person-years)")),
                   paste0("<b>", .("Why it matters:"), "</b> ", .("Properly accounts for varying observation periods and censoring"))),
                para("<i>", .("Example:"), "</i> ", .("If 10 people are followed for 5 years each (50 person-years) and 2 events occur, the incidence rate is 2/50 = 0.04 events per person-year, or 40 per 1000 person-years.")))))
          }
          if (self$options$use_stratify) {
            self$results$stratifiedAnalysisExplanation$setContent(box(
              "rgba(255, 203, 33, 0.14)", "#ffc107", .("Understanding Stratified Cox Regression"), paste0(
                para(.("Stratification is used when a variable <b>violates the proportional hazards assumption</b> but you still want to control for its effect.")),
                para("<b>", .("What It Does:"), "</b>"),
                ul(.("Creates <b>separate baseline hazards</b> for each stratum (level of the stratification variable)"),
                   .("Allows different hazard shapes over time for each stratum"),
                   .("Still estimates effects of other variables while controlling for the stratification variable")),
                para("<b>", .("When to Use:"), "</b> ", .("When proportional hazards testing (cox.zph) shows a violation for a variable, or when you know hazards cross over time.")))))
          }
          if (self$options$ac || self$options$hr || self$options$km) {
            self$results$survivalPlotsExplanation$setContent(box(
              "rgba(33, 162, 155, 0.14)", "#009688", .("Understanding Survival Curves and Plots"), paste0(
                para(.("Survival curves visualize the <b>probability of surviving</b> (not experiencing the event) over time.")),
                para("<b>", .("Reading the Plot:"), "</b>"),
                ul(paste0("<b>", .("Y-axis:"), "</b> ", .("Survival probability (0 = all had the event, 1 = none had the event)")),
                   paste0("<b>", .("X-axis:"), "</b> ", .("Time since study entry")),
                   paste0("<b>", .("Steps down:"), "</b> ", .("Occur when events happen")),
                   paste0("<b>", .("Tick marks:"), "</b> ", .("Indicate censored observations (lost to follow-up)")),
                   paste0("<b>", .("Shaded area:"), "</b> ", .("95% confidence interval (uncertainty in the estimate)"))),
                para("<b>", .("Types:"), "</b> ", .("Kaplan-Meier curves show <i>unadjusted</i> survival; adjusted curves account for covariates; forest plots show hazard ratios with confidence intervals.")))))
          }
        }

        # Handle plot sizing (existing logic preserved)
        explanatory_len <- length(self$options$explanatory)
        contexpl_len <- length(self$options$contexpl)

        if (explanatory_len > 0 || contexpl_len > 0) {
          self$results$plot8$setSize((explanatory_len + contexpl_len) * private$PLOT_WIDTH_FACTOR,
                                     (explanatory_len + contexpl_len) * private$PLOT_HEIGHT_FACTOR)
        }

        # Note: Main analysis outputs (text, text2, plots) will be set visible in .run() after validation
      }

      # getData ----
      ,
      .sourceRowIds = function(mydata) {
        as.character(.survivalRowIds(mydata))
      },

      # The name each column gets in the analysis.
      .cleanNames = function(mydata) {
        original_names <- names(mydata)
        mydata <- janitor::clean_names(mydata)
        # Protect source variables whose cleaned names match temporary columns.
        # Otherwise mytime/myoutcome collide in the joins, row_names becomes an
        # accidental patient-ID predictor, and fgid is overwritten by finegray.
        reserved <- c("row_names", "mytime", "myoutcome", "fgid",
                      "fgstart", "fgstop", "fgstatus", "fgwt",
                      "if", "else", "repeat", "while", "function", "for", "in",
                      "next", "break", "true", "false", "null", "inf", "nan", "na")
        names(mydata) <- make.unique(
          c(reserved, names(mydata)), sep = "_"
        )[-seq_along(reserved)]
        predictors <- which(original_names %in% c(self$options$explanatory, self$options$contexpl))
        .coxPredictorNames(mydata, predictors)
      },

      .getData = function() {
        # Check if data exists and has content
        if (is.null(self$data) || nrow(self$data) == 0) {
          jmvcore::reject(.("Data contains no (complete) rows"))
        }

        # Get the data
        mydata <- self$data


        # Check if data has names
        if (is.null(names(mydata))) {
          jmvcore::reject(.("Data must have column names"))
        }

        # Preserve spreadsheet identity before creating any internal columns.
        # A user predictor called row_names must not be replaced by these IDs.
        row_ids <- private$.sourceRowIds(mydata)

        # Get original names
        original_names <- names(mydata)

        # An NA factor level survives naOmit(). Restore genuine missing codes
        # before fitting or stratifying, preserving the literal label "NA".
        factors <- c(self$options$explanatory,
                     if (isTRUE(self$options$ac)) self$options$adjexplanatory,
                     if (isTRUE(self$options$use_stratify)) self$options$stratvar)
        for (v in intersect(factors, original_names)) {
          x <- mydata[[v]]
          if (is.factor(x) && anyNA(levels(x))) {
            old_levels <- levels(x)
            values <- attr(x, "values", exact = TRUE)
            levels(x) <- old_levels
            if (!is.null(values) && length(values) == length(old_levels))
              attr(x, "values") <- values[!is.na(old_levels)]
            mydata[[v]] <- x
          }
        }

        # Check if original names exist
        if (length(original_names) == 0) {
          jmvcore::reject(paste0(
            .("Data must have column names."), "\n\n",
            .("Possible solutions:"), "\n",
            "\u2022 ", .("Ensure your dataset has proper column headers"), "\n",
            "\u2022 ", .("Check that the data was imported correctly"), "\n",
            "\u2022 ", .("Verify the data is not empty"), "\n",
            "\u2022 ", .("Column names should describe your variables (e.g., 'Age', 'Survival_Time', 'Event_Status')")
          ))
        }

        # Create labels vector
        labels <- stats::setNames(original_names, original_names)

        # Clean names safely
        mydata_cleaned <- try({
          stats::setNames(mydata, private$.cleanNames(mydata))
        }, silent = TRUE)

        # mydata <- mydata %>% janitor::clean_names()


        if (inherits(mydata_cleaned, "try-error")) {
          jmvcore::reject(paste0(
            .("Error cleaning variable names."), "\n\n",
            .("Possible solutions:"), "\n",
            "\u2022 ", .("Check for special characters or spaces in column names"), "\n",
            "\u2022 ", .("Ensure column names don't start with numbers"), "\n",
            "\u2022 ", .("Remove any duplicate column names"), "\n",
            "\u2022 ", .("Avoid reserved R keywords as column names (e.g., 'if', 'else', 'for')")
          ))
        }


        mydata_cleaned$row_names <- row_ids
        original_names <- c(original_names, "row_names")

        # Create corrected labels
        corrected_labels <- stats::setNames(original_names, names(mydata_cleaned))

        # Apply labels
        mydata_labelled <- try({
          labelled::set_variable_labels(.data = mydata_cleaned, .labels = corrected_labels)
        }, silent = TRUE)

        # mydata <- labelled::set_variable_labels(
        #     .data = mydata,
        #     .labels = corrected_labels
        # )


        if (inherits(mydata_labelled, "try-error")) {
          jmvcore::reject(paste0(
            .("Error setting variable labels."), "\n\n",
            .("Possible solutions:"), "\n",
            "\u2022 ", .("Check that all variables have valid names after cleaning"), "\n",
            "\u2022 ", .("Ensure no variables have completely missing data"), "\n",
            "\u2022 ", .("Verify the dataset is not corrupted"), "\n",
            "\u2022 ", .("Try reloading your data file")
          ))
        }


        # Only source columns can be selected. The internal row ID also
        # has the label "row_names", which can be a real source name.
        all_labels <- labelled::var_label(mydata_labelled)
        all_labels[["row_names"]] <- NULL

        # all_labels <- labelled::var_label(mydata)


        # Get variable names from labels
        mytime <- try({
          names(all_labels)[all_labels == self$options$elapsedtime]
        }, silent = TRUE)

        # mytime <-
        #     names(all_labels)[all_labels == self$options$elapsedtime]

        myoutcome <- try({
          names(all_labels)[all_labels == self$options$outcome]
        }, silent = TRUE)

        # myoutcome <-
        #     names(all_labels)[all_labels == self$options$outcome]


        mydxdate <- try({
          names(all_labels)[all_labels == self$options$dxdate]
        }, silent = TRUE)

        # mydxdate <-
        #     names(all_labels)[all_labels == self$options$dxdate]


        myfudate <- try({
          names(all_labels)[all_labels == self$options$fudate]
        }, silent = TRUE)

        # myfudate <-
        #     names(all_labels)[all_labels == self$options$fudate]



        labels_explanatory <- self$options$explanatory

        myexplanatory <-
          names(all_labels)[match(labels_explanatory, all_labels)]

        labels_contexpl <- self$options$contexpl

        mycontexpl <-
          names(all_labels)[match(labels_contexpl, all_labels)]


        # Get adjexplanatory only if it exists and ac option is TRUE
        adjexplanatory <- NULL
        if (!is.null(self$options$adjexplanatory) &&
            self$options$ac) {
          adjexplanatory <- names(all_labels)[all_labels == self$options$adjexplanatory]
        }


        mystratvar_labelled <- NULL


        if (self$options$use_stratify && !is.null(self$options$stratvar)) {
        # Add this to get stratification variables
        labels_stratvar <- self$options$stratvar
        mystratvar_labelled <- names(all_labels)[match(labels_stratvar, all_labels)]
        }


        # Check if required variables were found with helpful error messages
        if (length(mytime) == 0 && !is.null(self$options$elapsedtime)) {
          jmvcore::reject(paste0(
            .("Could not find the elapsed time variable."), "\n\n",
            .("Possible solutions:"), "\n",
            "\u2022 ", .("Check that the variable name is correct in your dataset"), "\n",
            "\u2022 ", .("Ensure the variable contains numeric time values (days, months, years)"), "\n",
            "\u2022 ", .("Verify there are no special characters in the variable name"), "\n",
            "\u2022 ", .("The time variable should represent time from study entry to event or last follow-up")
          ))
        }
        if (length(myoutcome) == 0 && !is.null(self$options$outcome)) {
          jmvcore::reject(paste0(
            .("Could not find the outcome variable."), "\n\n",
            .("Possible solutions:"), "\n",
            "\u2022 ", .("Check that the variable name is correct in your dataset"), "\n",
            "\u2022 ", .("Ensure the variable is coded as 0/1 or FALSE/TRUE (0=censored, 1=event)"), "\n",
            "\u2022 ", .("Verify there are no missing values in the outcome variable"), "\n",
            "\u2022 ", .("The outcome should indicate whether the event of interest occurred")
          ))
        }

        # Perform comprehensive data validation
        # With time taken from dates, a column still sitting in Time Elapsed is not the
        # time: checking it stopped the run for a negative value the model never reads.
        validation_results <- .validateSurvivalData(
          mydata_labelled, if (isTRUE(self$options$tint)) character(0) else mytime, myoutcome,
          event_level  = self$options$outcomeLevel,
          multievent   = self$options$multievent,
          analysistype = self$options$analysistype,
          dod = self$options$dod, dooc = self$options$dooc,
          awd = self$options$awd, awod = self$options$awod)

        # Handle validation issues and warnings
        if (length(validation_results$issues) > 0) {
          # jmvcore::reject() displays plain text, so use the newline-and-bullet
          # layout of the other rejections in this file rather than HTML markup.
          issue_message <- paste0(
            .("Data Validation Issues"), "\n\n",
            paste0("\u2022 ", unlist(validation_results$issues), collapse = "\n"), "\n\n",
            .("Please correct these issues before proceeding with analysis.")
          )
          jmvcore::reject(issue_message)
        }

        # Display warnings if any
        if (length(validation_results$warnings) > 0) {
          private$.addHtmlMessage(
            "warning",
            .("Data validation warnings"),
            paste(unlist(validation_results$warnings), collapse = " ")
          )
        }

        # Return results
        return(
          list(
            "mydata_labelled" = mydata_labelled,
            "mytime_labelled" = mytime,
            "myoutcome_labelled" = myoutcome,
            "mydxdate_labelled" = mydxdate,
            "myfudate_labelled" = myfudate,
            "mycontexpl_labelled" = mycontexpl,
            "myexplanatory_labelled" = myexplanatory,
            "adjexplanatory_labelled" = adjexplanatory,
            "mystratvar_labelled" = mystratvar_labelled

          )
        )



      }

      # todo ----
      ,
      .todo = function() {
        todo <- paste0(
          "<br>", .("Welcome to ClinicoPath"), "<br><br>",
          .("This tool will help you perform a multivariable survival analysis."), "<br><br>",
          .("Explanatory variables can be categorical (ordinal or nominal) or continuous."), "<br><br>",
          .("Select the event level from the Outcome variable: the level meaning that the patient died or that the event (for example recurrence) occurred. Advanced outcome options are available for outcomes with several event levels."), "<br><br>",
          .("Numeric outcomes: a column coded 0/1 is read as 0 = censored and 1 = event. Any other coding, such as 1/2, is never guessed: choose the event value in Event Level (set the column to Nominal in Data > Setup if its values are not listed). Every other value is treated as censored."), "<br><br>",
          .("Survival time should be numeric and continuous in one consistent unit (days, weeks, months or years; select it under Time Type in Output). You may also use dates to calculate survival time in the advanced elapsed-time options."), "<br><br>",
          .("Stratification variables: use these when the proportional hazards assumption is violated for certain variables. The model creates a separate baseline hazard for each level of the stratification variables but does not estimate their direct effects."), "<br><br>",
          .("Consider stratification when a variable fails the proportional hazards test, when you need to control for a variable without estimating its hazard ratio, or when baseline risk differs naturally across groups."), "<br><br>",
          .("This function uses the finalfit, survival, survminer, rms and riskRegression packages. Please cite jamovi and the packages as given below."), "<br><br>"
        )
        self$results$todo$setContent(todo)
        return()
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

        if (isTRUE(getOption("multisurvival.debug"))) {
          message("[multisurvival.debug] definemytime: tint = ", tint,
                  ", mytime_labelled = ", mytime_labelled)
        }


        if (!tint) {
          ### Precalculated Time ----

          # Check if time variable is selected
          if (is.null(mytime_labelled) || length(mytime_labelled) == 0) {
            # Return empty data frame with proper structure
            return(data.frame(row_names = character(0), mytime = numeric(0)))
          }

          private$.addHtmlMessage(
            "info",
            .("Time unit"),
            sprintf(.('Pre-calculated elapsed time is used exactly as supplied; no unit conversion is performed. The analysis assumes "%s" is the unit "%s" is already recorded in. Typed time points (cut-off times, intervals) are read in that same unit and are not rescaled automatically. If that is not the unit of your data, change "Time type in output".'),
                    .timeUnitWord(self$options$timetypeoutput), self$options$elapsedtime))

          mydata[["mytime"]] <-
            jmvcore::toNumeric(mydata[[mytime_labelled]])

          if (isTRUE(getOption("multisurvival.debug"))) {
            message("[multisurvival.debug] definemytime: mytime after toNumeric class = ",
                    paste(class(mydata[["mytime"]]), collapse = "/"))
          }

          # If a jamovi survival/time variable was passed (Surv object), keep only its time column
          if (survival::is.Surv(mydata[["mytime"]])) {
            mydata[["mytime"]] <- as.numeric(mydata[["mytime"]][, "time"])
          } else if (is.matrix(mydata[["mytime"]]) && ncol(mydata[["mytime"]]) >= 1) {
            # Defensive: handle matrices coming from special column types
            mydata[["mytime"]] <- as.numeric(mydata[["mytime"]][, 1])
          }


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
              # Epoch seconds from DateTime Converter, and nothing else: a day count
              # read as seconds gives times 86400 too small and a normal-looking table.
              for (i in 1:2) {
                  shape <- .classifyNumericDates(mydata[[c(dxdate, fudate)[i]]])
                  if (!shape$accepted && !identical(shape$code, "empty"))
                      jmvcore::reject(.fmt(
                          .("{var} contains numbers that cannot be read as dates (for example {example}). Numeric date columns must hold seconds since 1970. Convert the column with Date-Time Converter, or store the dates as text such as 2021-03-15."),
                          var = c(self$options$dxdate, self$options$fudate)[i],
                          example = base::format(shape$example, scientific = FALSE, trim = TRUE)))
              }
              start_date <- as.POSIXct(mydata[[dxdate]], origin = "1970-01-01", tz = "UTC")
              end_date <- as.POSIXct(mydata[[fudate]], origin = "1970-01-01", tz = "UTC")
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
                  # The shape guard, not the bare parser: lubridate reads text of the wrong
                  # shape at 100% (ymd_hms("15/01/2020 14:30") is 2015-01-20).
                  date_read <- .readSurvivalDates(mydata[[dxdate]], mydata[[fudate]], timetypedata)
                  date_notes <- .survivalDateNotes(date_read)
                  start_date <- date_read$start
                  end_date <- date_read$end
                  if (!is.null(date_notes$two_digit))
                    private$.addHtmlMessage("strongWarning", .("Two-digit years"), date_notes$two_digit)
              } else {
                  jmvcore::reject(.fmt(
                      .("Unsupported time type format: {format}. Supported formats are: {supported}"),
                      format = timetypedata,
                      supported = paste(names(lubridate_functions), collapse = ", ")))
              }
          } else {
              # Mixed types error
              jmvcore::reject(.("Diagnosis date and follow-up date must be in the same format (both numeric or both text)"))
          }


          if (all(is.na(start_date)) || all(is.na(end_date))) {
            jmvcore::reject(trimws(paste(.fmt(
              .("Time difference cannot be calculated. Make sure that time type in variables are correct. Currently it is: {format}"),
              format = self$options$timetypedata
            ), date_notes$shape)))
          }

          fail_dx <- .countDateParseFailures(mydata[[dxdate]], start_date)
          fail_fu <- .countDateParseFailures(mydata[[fudate]], end_date)
          if (fail_dx$n_failed + fail_fu$n_failed > 0)
            private$.addHtmlMessage(
              "warning",
              .("Dates could not be read"),
              trimws(paste(.fmt(.("{nfailed} of {ninputs} dates could not be read, so those patients were excluded. Check the date format."),
                   nfailed = fail_dx$n_failed + fail_fu$n_failed,
                   ninputs = fail_dx$n_inputs + fail_fu$n_inputs), date_notes$shape)))

          for (i in 1:2) {
            implausible <- .checkDatePlausibility(if (i == 1L) start_date else end_date)
            if (implausible$n_implausible > 0)
              jmvcore::reject(.fmt(
                .("{n} dates in {var} fall outside a plausible range (for example {example}). Replace placeholder dates before analyzing; a follow-up date such as 2199-01-01 is not a censoring date."),
                n = implausible$n_implausible, var = c(self$options$dxdate, self$options$fudate)[i],
                example = implausible$examples[1]))
          }

          # Local date vectors keep source names such as "start" and
          # "timetypeoutput" from changing the interval or its unit.
          interval <- lubridate::interval(start_date, end_date)
          mydata[["mytime"]] <- lubridate::time_length(interval, self$options$timetypeoutput)

        }

        # Missing follow-up is excluded later; an infinite value is a data error.
        if (any(!is.na(mydata$mytime) & !is.finite(mydata$mytime))) {
          jmvcore::reject(.("Use finite follow-up times. Infinite time values cannot be analyzed; check the elapsed-time column or the selected dates."))
        }

        ### Early validation: Check for negative times immediately after calculation ----
        # This prevents wasted computation in downstream cleaning and model fitting
        if (any(mydata$mytime < 0, na.rm = TRUE)) {
          n_negative <- sum(mydata$mytime < 0, na.rm = TRUE)
          # Accumulate structured HTML error message for the errors panel
          error_msg <- paste0(
              .fmt(.("Negative Survival Times Detected: {count} observation(s) have negative time values."), count = n_negative), "\n",
              .("This typically indicates:"), "\n",
              "\u2022 ", .("Follow-up date occurs before diagnosis date"), "\n",
              "\u2022 ", .("Incorrect date variable selection (dates reversed)"), "\n",
              "\u2022 ", .("Data entry errors in date fields"), "\n\n",
              .("To fix:"), "\n",
              "1. ", .("Verify that 'Diagnosis Date' and 'Follow-up Date' are correctly assigned"), "\n",
              "2. ", .("Check that diagnosis always precedes follow-up"), "\n",
              "3. ", .("Review date formats and ensure consistency"), "\n",
              "4. ", .("Examine observations with negative times for data errors")
          )
          
          # Stop the analysis with the tailored message. Returning NULL here would
          # feed NULL into .cleandata_impl's dplyr::left_join(), which throws a
          # cryptic error. reject() carries error_msg through as conditionMessage(),
          # so the guidance reaches jamovi's error box. (error_msg is a pre-formatted
          # literal with no '%', so it is safe as a reject format.)
          jmvcore::reject(error_msg)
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


        # Delegated to the shared coder in utils-eventindicator.R. Note the two
        # behaviour changes here: the numeric check used sum(unique(x)) == 1,
        # which accepted nonsense pairs such as {-1, 2}; and the competing-risk
        # branch pre-filled the vector with "Censored", so patients with unknown
        # vital status silently entered the Fine-Gray model as event-free.
        # .defineEventIndicator() preserves NA in both cases.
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

        # Fine-Gray needs the labelled factor; everything else wants 0/1.
        mydata[["myoutcome"]] <- if (!is.null(res$status_factor))
          res$status_factor else res$status

        df_outcome <- mydata %>% jmvcore::select(c("row_names", "myoutcome"))

        return(df_outcome)

      }


      # Define Factor ----
      ,

      .definemyfactor = function() {
        labelled_data <- private$.getData()

        mydata_labelled <- labelled_data$mydata_labelled
        myexplanatory_labelled <- labelled_data$myexplanatory_labelled
        mycontexpl_labelled <- labelled_data$mycontexpl_labelled
        adjexplanatory_labelled <- labelled_data$adjexplanatory_labelled

        mydata <- mydata_labelled

        # The stratification variable has to be carried into the analysis frame
        # too. It was omitted here, so the Cox formula asked for strata(<var>) on
        # a column that did not exist in cleanData: the fit failed and every
        # stratified output came back blank, with no error -- while the module's
        # own proportional-hazards note actively recommends stratifying.
        mystratvar_labelled <- labelled_data$mystratvar_labelled

        df_factor <- mydata %>%
          jmvcore::select(unique(
            c(
              "row_names",
              myexplanatory_labelled,
              adjexplanatory_labelled,
              mycontexpl_labelled,
              mystratvar_labelled
            )
          ))

        return(df_factor)

      }

      # Clean Data ----
      ,
      .cleandata = function() {
        # Cached wrapper: compute the cleaned/labelled data once per run.
        # All ~25 call sites hit this; the heavy work lives in .cleandata_impl().
        if (!private$.dataComputed) {
          private$.dataCache <- private$.cleandata_impl()
          private$.dataComputed <- TRUE
        }
        private$.dataCache
      }
      ,
      .cleandata_impl = function() {
        ## Common Definitions ----

        contin <- c("integer", "numeric", "double")

        ## Read Data ----

        labelled_data <- private$.getData()

        mydata_labelled        <- labelled_data$mydata_labelled
        mytime_labelled        <- labelled_data$mytime_labelled
        myoutcome_labelled     <- labelled_data$myoutcome_labelled
        mydxdate_labelled      <- labelled_data$mydxdate_labelled
        myfudate_labelled      <- labelled_data$myfudate_labelled
        myexplanatory_labelled <- labelled_data$myexplanatory_labelled
        mycontexpl_labelled    <- labelled_data$mycontexpl_labelled
        adjexplanatory_labelled <- labelled_data$adjexplanatory_labelled
        mystratvar_labelled <- labelled_data$mystratvar_labelled

        # Resolve once, before fitting. No formula, table or renderer should
        # interpret an unknown component as an internal outcome, time or ID.
        selected <- c(myexplanatory_labelled, mycontexpl_labelled)
        source_labels <- labelled::var_label(mydata_labelled)[selected]
        interactions <- .mapInteractionTerms(self$options$interactions, source_labels, strict = TRUE)
        if (anyNA(unlist(interactions, use.names = FALSE))) {
          jmvcore::reject(.("Every interaction must use selected explanatory variables. Remove or rebuild invalid terms."))
        }

        time <- private$.definemytime()
        outcome <- private$.definemyoutcome()
        factor <- private$.definemyfactor()

        ## Clean Data ----
        cleanData <- dplyr::left_join(time, outcome, by = "row_names") %>%
          dplyr::left_join(factor, by = "row_names")

        cleanData_pre <- cleanData
        has_outcome_pre <- !is.na(cleanData_pre$myoutcome)
        ev_pre <- .eventIndicator(cleanData_pre$myoutcome)
        is_pre_landmark <- rep(FALSE, nrow(cleanData_pre))

        ## Landmark ----

        # https://www.emilyzabor.com/tutorials/survival_analysis_in_r_tutorial.html#landmark_method

        if (self$options$uselandmark) {
          landmark <- jmvcore::toNumeric(self$options$landmark)
          after_landmark <- .applyLandmark(cleanData$mytime, landmark)
          if (!after_landmark$valid)
            jmvcore::reject(.("Landmark time must be a finite, non-negative value."))
          is_pre_landmark <- !is.na(cleanData_pre$mytime) & cleanData_pre$mytime <= landmark

          # A blank time cell or an unreadable date is not pre-landmark follow-up,
          # so it is counted apart from the patients the landmark excluded.
          n_missing_time <- after_landmark$n_missing
          # dplyr::filter(), not `[`: it keeps the variable labels. !! because a
          # user column may be called anything, and a data mask would find it first.
          cleanData$mytime <- after_landmark$time
          cleanData <- dplyr::filter(cleanData, !!after_landmark$keep)
          private$.landmarkExcluded <- after_landmark$n_excluded
          private$.landmarkMissing <- n_missing_time
        }

        ## Names cleanData ----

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

        name3expl <- NULL

        if (!is.null(self$options$explanatory)) {
          name3expl <- myexplanatory_labelled
        }


        name3contexpl <- NULL

        if (!is.null(self$options$contexpl)) {
          name3contexpl <- mycontexpl_labelled
        }

        # Add adjexplanatory name if present
        adjexplanatory_name <- NULL
        if (!is.null(adjexplanatory_labelled)) {
          adjexplanatory_name <- adjexplanatory_labelled
        }


        # naOmit ----
        # Only drop rows with missing values in variables that enter the model
        # (time, outcome, explanatory, continuous explanatory, stratification).
        # An auxiliary adjexplanatory variable that is not in the model must not
        # shrink the main Cox regression sample size when ac = TRUE.
        model_cols <- intersect(
          unique(c("row_names", "mytime", "myoutcome",
                   myexplanatory_labelled, mycontexpl_labelled, mystratvar_labelled)),
          names(cleanData)
        )
        extra_cols <- setdiff(names(cleanData), model_cols)
        clean_model <- jmvcore::naOmit(cleanData[, model_cols, drop = FALSE])
        n_omitted_model <- attr(clean_model, "nRowsOmitted")
        if (is.null(n_omitted_model) || is.na(n_omitted_model)) n_omitted_model <- 0L
        n_missing_rows <- as.integer(
          (if (isTRUE(self$options$uselandmark)) n_missing_time else 0L) + n_omitted_model
        )
        if (length(extra_cols) > 0) {
          idx <- match(clean_model$row_names, cleanData$row_names)
          for (ec in extra_cols) {
            clean_model[[ec]] <- cleanData[[ec]][idx]
            base::attributes(clean_model[[ec]]) <- base::attributes(cleanData[[ec]])
          }
        }
        cleanData <- clean_model

        # An Ordinal column would get contr.poly (.L/.Q rows finalfit cannot match to
        # levels), and a level left empty by the exclusions above would make coxph
        # compare two other levels under the reference's name, with no warning.
        factor_vars <- unique(c(myexplanatory_labelled, adjexplanatory_labelled, mystratvar_labelled))
        cleanData <- .unorderFactors(cleanData, factor_vars)
        # A contrast attached directly to a factor overrides the session option.
        for (v in intersect(factor_vars, names(cleanData)))
          if (is.factor(cleanData[[v]])) attr(cleanData[[v]], "contrasts") <- NULL
        level_check <- .dropEmptyLevels(cleanData, factor_vars)
        cleanData <- level_check$data
        all_labels <- labelled::var_label(mydata_labelled)
        for (v in setdiff(names(level_check$dropped)[lengths(level_check$dropped) > 0],
                          level_check$too_few)) {
          label <- if (is.null(all_labels[[v]])) v else all_labels[[v]]
          lost <- paste(level_check$dropped[[v]], collapse = ", ")
          if (level_check$reference_changed[[v]])
            private$.addHtmlMessage(
              "warning",
              .("Reference level changed"),
              .fmt(.("{var}: no analyzed patient has {levels}, so that level was dropped. Hazard ratios are compared with {reference}, not with {old}."),
                   var = label, levels = lost, reference = level_check$new_reference[[v]],
                   old = level_check$old_reference[[v]]))
          else
            private$.addHtmlMessage(
              "info",
              .("Empty level dropped"),
              .fmt(.("{var}: no analyzed patient has {levels}, so that level was dropped."),
                   var = label, levels = lost))
        }

        in_final_model <- cleanData_pre$row_names %in% cleanData$row_names
        dropped_cov_time_mask <- has_outcome_pre & !is_pre_landmark & !in_final_model
        n_missing_cov_time <- as.integer(sum(dropped_cov_time_mask))
        n_missing_cov_time_events <- as.integer(sum(ev_pre[dropped_cov_time_mask], na.rm = TRUE))



        ## Add Calculated Time to Data ----

        if (self$options$tint &&
            self$results$calculatedtime$isNotFilled()) {
          # Every row's unshifted time: the saved column is the interval the dates
          # describe, whatever landmark or covariates this model uses.
          self$results$calculatedtime$setRowNums(time$row_names)
          self$results$calculatedtime$setValues(time$mytime)
        }



        ## Add Redefined Outcome to Data ----

        if (self$options$multievent &&
            self$results$outcomeredefined$isNotFilled()) {
          self$results$outcomeredefined$setRowNums(outcome$row_names)
          self$results$outcomeredefined$setValues(outcome$myoutcome)
        }



        # Return Data ----

        return(
          list(
            "name1time" = name1time,
            "name2outcome" = name2outcome,
            "name3contexpl" = name3contexpl,
            "name3expl" = name3expl,
            "adjexplanatory_name" = adjexplanatory_name,

            "cleanData" = cleanData,
            "interactions" = interactions,
            "n_missing_rows" = n_missing_rows,
            "n_landmark_excluded" = as.integer(sum(is_pre_landmark)),
            "n_missing_cov_time" = n_missing_cov_time,
            "n_missing_cov_time_events" = n_missing_cov_time_events,
            "mydata_labelled" = mydata_labelled,
            "mytime_labelled" = mytime_labelled,
            "myoutcome_labelled" = myoutcome_labelled,
            "mydxdate_labelled" = mydxdate_labelled,
            "myfudate_labelled" = myfudate_labelled,
            "myexplanatory_labelled" = myexplanatory_labelled,
            "mycontexpl_labelled" = mycontexpl_labelled,
            "adjexplanatory_labelled" = adjexplanatory_labelled,
            "mystratvar_labelled" = mystratvar_labelled

          )
        )

      }



      # run  ----
      ,
      # Modular Run Function Components ----

      # Input Validation and UI Preparation
      #
      # Validates all user inputs and prepares the jamovi interface for analysis.
      # Displays appropriate error messages or welcome content based on validation results.
      #
      # Returns: TRUE if all inputs are valid and analysis can proceed, FALSE otherwise
      #
      # Validation Steps:
      # - Check for required outcome, time, and predictor variables
      # - Validate multievent configuration if selected
      # - Display helpful error messages with suggestions
      # - Show/hide appropriate UI elements
      # - Performance monitoring for validation time
      .validateAndPrepare = function() {
        # Start performance timer
        private$.startPerformanceTimer("validation")

        # Validate inputs using our helper functions
        validation <- private$.validateSurvivalInputs()

        if (!validation$valid) {
          private$.todo()
          self$results$todo$setVisible(TRUE)
          return(FALSE)
        }

        # Only active fields define the endpoint. In date mode the diagnosis
        # date is known at baseline, whereas the follow-up date is not.
        if (isTRUE(self$options$tint)) {
          if (identical(self$options$dxdate, self$options$fudate))
            jmvcore::reject(
              .("Diagnosis/start date and follow-up/end date must be different variables."))
          if (self$options$outcome %in% c(self$options$dxdate, self$options$fudate))
            jmvcore::reject(.("The outcome variable must be different from both date variables."))
          follow_up <- self$options$fudate
        } else {
          if (identical(self$options$elapsedtime, self$options$outcome))
            jmvcore::reject(.("Elapsed time and outcome must be different variables."))
          follow_up <- self$options$elapsedtime
        }
        covariates <- c(self$options$explanatory, self$options$contexpl,
                        if (isTRUE(self$options$use_stratify)) self$options$stratvar)
        overlap <- intersect(c(self$options$outcome, follow_up), covariates)
        if (length(overlap)) {
          jmvcore::reject(.fmt(
            .("The outcome and follow-up cannot also be predictors or strata. Remove {variables} from those fields."),
            variables = paste(overlap, collapse = ", ")))
        }

        # An unfinished mapping is configuration, not a model failure. Do not
        # require a death category: DFS can contain recurrence events only.
        # The shared coder checks all observed levels once mapping has begun.
        if (self$options$multievent) {
          mappings <- list(self$options$dod, self$options$dooc,
                           self$options$awd, self$options$awod)
          if (all(vapply(mappings, is.null, logical(1)))) {
            private$.addHtmlMessage(
              "info",
              .("Assign outcome levels"),
              .("Assign every observed outcome level under Multiple Event Levels to continue. Categories absent from the cohort may remain unselected."))
            self$results$todo$setVisible(FALSE)
            return(FALSE)
          }
        }

        self$results$todo$setVisible(FALSE)

        validation_time <- private$.stopPerformanceTimer("validation")
        private$.validation_time <- validation_time

        return(TRUE)
      }

      # Main Analysis Execution
      #
      # Executes the complete survival analysis with performance monitoring.
      # Orchestrates data preparation, survival modeling, and timing collection.
      #
      # Returns: the survival-analysis results, or NULL when the Cox model could
      # not be fitted. Validation failures raise jmvcore::reject() and reach jamovi.
      #
      # Features:
      # - Performance monitoring for each analysis phase
      # - Data preparation and validation
      # - Main survival analysis execution
      # - Timing collection for optimization
      ,.executeAnalysis = function() {
        # Start performance timer for main analysis
        private$.startPerformanceTimer("analysis")

        # No tryCatch here. A catch-all used to turn every jmvcore::reject() raised
        # while preparing the data (14 of them: no complete rows, time and outcome
        # coding, ...) into a generic "Survival Analysis Error" box and return early,
        # so jamovi never showed its own error state -- the defect the 2026-09-15
        # library audit raised against lassocox (library review guide section 16).
        # Optional sub-analyses guard their own third-party calls.

        # Data preparation
        private$.startPerformanceTimer("data_prep")
        cleaneddata <- private$.cleandata()
        data_prep_time <- private$.stopPerformanceTimer("data_prep")

        # With no row left, every variable below has "only one value"; name the real cause first.
        if (is.null(cleaneddata$cleanData) || nrow(cleaneddata$cleanData) == 0)
          jmvcore::reject(.("No complete records remain after applying the selected variables and landmark restriction."))

        # A one-valued explanatory variable used to reach coxph()/finalfit and fail
        # there as "contrasts can be applied only to factors with 2 or more levels".
        for (v in unique(c(cleaneddata$name3expl, cleaneddata$mystratvar_labelled))) {
          x <- cleaneddata$cleanData[[v]]
          if (!is.null(x) && length(unique(x[!is.na(x)])) < 2) {
            label <- labelled::var_label(x)
            jmvcore::reject(trimws(paste(
              .fmt(
                .("The explanatory variable '{var}' has only one value in the analyzed rows, so no effect can be estimated for it. Remove it, or check the data filter and missing values."),
                var = if (is.null(label)) v else label),
              if (isTRUE(self$options$uselandmark))
                .("Landmark analysis is on: rows with follow-up ending at or before the landmark time were excluded before this check.")
              else "")))
          }
        }

        # Main survival analysis
        private$.startPerformanceTimer("survival_analysis")
        analysis_results <- private$.performSurvivalAnalysis(cleaneddata)
        survival_time <- private$.stopPerformanceTimer("survival_analysis")

        if (is.null(analysis_results)) {
          return(NULL)
        }

        ml_time <- 0

        # Optimism-corrected discrimination (bootstrap C-index), if requested
        private$.calculateOptimismCIndex()

        # Generate clinical interpretation summary
        # Honour the option. This ran unconditionally, so unticking
        # "Show summaries" left the Clinical Summary panel on the page.
        if (isTRUE(self$options$showSummaries))
          private$.generateAndDisplayClinicalSummary(cleaneddata)

        # Store timing information
        private$.analysis_times <- list(
          data_prep = data_prep_time,
          survival_analysis = survival_time,
          ml_analysis = ml_time,
          validation = private$.validation_time
        )

        return(analysis_results)
      },

      # Core Survival Analysis Implementation
      #
      # Performs the main survival analysis including Cox regression and all
      # optional analysis modules based on user selections.
      #
      # Parameters:
      #   cleaneddata - Processed and validated dataset
      #
      # Returns: TRUE if analysis completes successfully
      #
      # Analysis Components:
      # - Core Cox proportional hazards modeling
      # - Person-time analysis (if requested)
      # - Risk score calculation and stratification (if requested)
      # - Adjusted survival curves (if requested)
      # - Nomogram generation (if requested)
      # - Decision tree analysis (if requested)
      #
      # Each component is conditionally executed based on user options
      .performSurvivalAnalysis = function(cleaneddata) {

        # Fit central Cox model once for downstream plots
        cox_model <- private$.cox_model()

        if (isTRUE(getOption("multisurvival.debug"))) {
          message("[multisurvival.debug] performSurvivalAnalysis: cox_model fitted = ", !is.null(cox_model))
        }

        # Short-circuit if model fails
        if (is.null(cox_model)) {
          return(NULL)
        }

        # Set stratification explanation
        if (self$options$use_stratify && !is.null(self$options$stratvar)) {
          strat_vars_display <- htmltools::htmlEscape(paste(self$options$stratvar, collapse = ", "))
          self$results$stratificationExplanation$setContent(paste0(
            "<p><strong>", .("Stratification Variables:"), "</strong> ", strat_vars_display, "</p>",
            "<p>", .("The Cox model is stratified by these variables, allowing for different baseline hazards in each stratum while estimating common covariate effects."), "</p>"
          ))
        }

        # Image state is serialised into the .omv, so it carries only what a
        # renderer cannot rebuild -- never the cleaned dataset or the coxph fit
        # (2026-09-15 library audit). plot/plot3/plotKM declare requiresData and
        # rebuild data and model from self$data. They retain the competing-risk flag
        # and aggregate caption-layout dimensions for redraws without .run().
        # plot_adj has no requiresData, so it stores its curve frame.
        plot_flag <- list(has_competing = private$.isCompetingRisk(cleaneddata))
        if (self$options$hr) {
          # Caption height stays fixed when the coefficient panel is resized.
          if (private$.useCoefficientForest(cox_model)) {
            caption <- private$.interactionForestCaption(cox_model, cleaneddata)
            fixed_height <- 90 + 14 * length(strwrap(caption, width = 95))
            plot_flag$forest_size <- c(900, max(280, 48 * length(stats::coef(cox_model))),
                                       0, fixed_height)
            for (im in list(self$results$plot, self$results$plot3))
              do.call(im$setSize2, as.list(plot_flag$forest_size))
          } else {
            self$results$plot$setSize2(600, 450)
            self$results$plot3$setSize2(800, 600)
          }
          self$results$plot$setState(plot_flag)
          self$results$plot3$setState(plot_flag)
        }
        if (self$options$km) {
          self$results$plotKM$setState(plot_flag)
        }
        if (self$options$ac) {
          self$results$plot_adj$setState(private$.plotAdjState(cleaneddata, cox_model))
        }

        # A plot horizon shorter than the follow-up truncates the Kaplan-Meier and
        # adjusted curves with nothing on the plot saying so. Say so, quoting the
        # window in force (.plotEndTime(): the factory 60 means five years in the
        # selected unit).
        if ((isTRUE(self$options$km) || isTRUE(self$options$ac)) &&
            is.finite(private$.plotEndTime())) {
          max_t <- suppressWarnings(max(cleaneddata$cleanData$mytime, na.rm = TRUE))
          if (is.finite(max_t) && private$.plotEndTime() < max_t)
            private$.addHtmlMessage(
              "info",
              .("Plot horizon shorter than follow-up"),
              .fmt(.("Survival plots stop at the Plot End Time ({end} {unit}) although follow-up extends to {max} {unit}. Increase Plot End Time under Plot Options to show the full curves; the tables are not affected."),
                   end = private$.plotEndTime(), unit = .timeUnitWord(self$options$timetypeoutput),
                   max = sprintf("%.1f", max_t)))
        }

        # Execute the main analysis components
        private$.checkpoint()
        private$.final_fit2()

        # Proportional hazards assumption diagnostics (drives plot8 state)
        if (self$options$ph_cox) {
          tryCatch(
            private$.cox_ph(cox_model),
            error = function(e) {
              # .cox_ph() checkpoints; a restart (an error with code "restart") must
              # reach jamovi, not become "diagnostics unavailable" (check-module 2026-11-28).
              if (identical(e$code, "restart")) stop(e)
              private$.addHtmlMessage(
                "warning",
                .("Proportional hazards diagnostics unavailable"),
                .fmt(.("The Schoenfeld-residual test could not be computed: {message}"),
                     message = conditionMessage(e)))
              NULL
            }
          )
        }

        # Additional analysis modules
        if (self$options$person_time) {
          private$.personTimeAnalysis()
        }

        if (self$options$calculateRiskScore) {
          private$.calculateRiskScoreWrapper()
        }

        if (self$options$ac) {
          private$.calculateAdjustedStats()
        }

        if (self$options$showNomogram) {
          private$.calculate_nomogram()
        }

        # Model performance metrics (C-index, IPCW Brier / AUC, IBS via riskRegression)
        if (self$options$show_survmetrics) {
          private$.calculate_survmetrics()
        }

        # Covariate contribution (single-term deletion LRT / AIC)
        if (self$options$compare_models) {
          private$.compare_models()
        }

        # Return success indicator
        return(TRUE)
      },

      # Lightweight wrapper to calculate risk scores using the current Cox model
      .calculateRiskScoreWrapper = function() {
        cox_model <- private$.cox_model()
        if (is.null(cox_model)) {
          return()
        }

        cleaneddata <- private$.cleandata()
        if (is.null(cleaneddata$cleanData)) {
          return()
        }

        private$.calculateRiskScore(cox_model, cleaneddata$cleanData)
        .blankOpenRows(self$results$riskScoreTable, "n_patients", .("Risk groups could not be formed"))
      },

      # Image dimensions are not restored by jmvcore with the drawing state.
      # Keep the aggregate layout metadata so redraw/export reserves the caption.
      .postInit = function() {
        for (im in list(self$results$plot, self$results$plot3)) {
          size <- im$state$forest_size
          if (is.numeric(size) && length(size) == 4L && all(is.finite(size)) &&
              all(size >= 0) && all(size <= 20000) && all(size[1:2] > 0))
            do.call(im$setSize2, as.list(size))
        }
      },

      .discloseEventRecode = function() {
          # Always disclose how the outcome was recoded. A silent recode is a
          # clinical-safety hazard: the reader of a survival curve cannot otherwise
          # see which levels were collapsed into "censored", nor which estimand
          # the probability-scale outputs actually correspond to.
          if (!is.null(private$.eventRecode)) {
            recode_html <- .describeEventIndicator(private$.eventRecode, self$options$outcome)
            raw_outcome <- self$data[[self$options$outcome]]
            # A numeric outcome is the easiest to misread: 1/2 means "2 = event" in
            # some exports and "1 = event" in others. Say exactly how it was read.
            if (is.numeric(raw_outcome) && !isTRUE(self$options$multievent) &&
                nzchar(recode_html)) {
              recode_html <- paste0(recode_html, "<p style='margin-top:8px'>", .fmt(
                .("How this numeric outcome was read: the value {event} is the event and every other value ({censored}) is treated as censored. Values are matched exactly, not by size, so for a column coded 1/2 the Event Level decides which value is the event."),
                event = htmltools::htmlEscape(private$.eventRecode$event_label),
                censored = htmltools::htmlEscape(paste(private$.eventRecode$censored_labels, collapse = ", "))),
                "</p>")
            }
            self$results$eventRecodeInfo$setContent(recode_html)
            .fillEventRecodeTable(self$results$eventRecodeTable, private$.eventRecode)
          }
      },

      .run = function() {
        # Tables and separately rendered forests compare levels to the first
        # level. Sum contrasts can silently match the wrong numeric labels.
        withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
        private$.resetComputeCaches()
        private$.checking <- TRUE
        on.exit(private$.checking <- FALSE, add = TRUE)   # refused: a later redraw must not clear
        private$.heldMessages <- list()
        private$.resetRiskOutputs()
        # Modular execution using helper functions
        if (!private$.validateAndPrepare()) {
          private$.startResults()
          private$.explainWithheldTables()
          return()
        }

        # Execute main analysis
        analysis_results <- private$.executeAnalysis()
        if (is.null(analysis_results)) {
          private$.startResults()
          private$.clearUnavailableModelOutputs()
          private$.explainWithheldTables()
          private$.blankHtmlPanels()
          # The outcome coding does not depend on the withheld model: keep it visible.
          private$.discloseEventRecode()
          return()
        }

        private$.blankUnfilledTables()
        private$.discloseEventRecode()

        if (isTRUE(self$options$multievent) && identical(self$options$analysistype, "dfs")) {
          private$.addHtmlMessage(
            "info",
            .("Disease-free endpoint timing"),
            .("For disease-free survival, follow-up must end at the first qualifying recurrence or death, or at censoring if neither occurred. Disease status at the last visit alone cannot establish the time of the first event."))
        }

        # Generate analysis completion summary notice
        # This provides confidence that analysis completed and summarizes key metrics
        tryCatch({
          cleaneddata <- private$.cleandata()
          mydata <- cleaneddata$cleanData
          event_indicator <- .eventIndicator(mydata$myoutcome)
          n_obs <- nrow(mydata)
          n_events <- sum(event_indicator, na.rm = TRUE)
          event_rate <- (n_events / n_obs) * 100
          # Median FOLLOW-UP by reverse Kaplan-Meier (Schemper & Smith): the
          # censoring indicator becomes the "event", so the estimate answers
          # "how long was this cohort actually watched". median(mytime) is the
          # median time to event-or-censoring, which in a high-event cohort is
          # close to the median SURVIVAL and understates the observation window.
          # Only a patient known alive at last contact is censored for follow-up. An
          # other-cause death is status 0 under Cause Specific and a competing event
          # under Fine-Gray; counting either as still observed understates follow-up.
          # `alive` runs along the source rows, so it is matched on row_names. The
          # estimator itself is shared -- .medianFollowUp() in R/utils-followup.R.
          cens <- as.integer(private$.eventRecode$alive[
            match(mydata$row_names, cleaneddata$mydata_labelled$row_names)])
          mfu <- .medianFollowUp(mydata$mytime, cens)
          median_followup <- mfu$value
          followup_is_reverse_km <- isTRUE(mfu$reverse)
          # Under a landmark mytime is measured from the landmark; the unit says so.
          time_unit <- private$.timeUnitLabel()

          # Reconcile against the recode disclosure shown just above.
          #
          # That panel counts the OUTCOME column only, so it reports every row
          # whose outcome was readable. The model additionally drops rows with a
          # missing follow-up time or a missing covariate. A report could
          # therefore state "Event level 1: 149" directly above "140 events" with
          # nothing accounting for the 9, which reads as a contradiction.
          recode_note <- ""
          rc <- private$.eventRecode
          if (!is.null(rc)) {
            dropped <- cleaneddata$n_missing_cov_time
            dropped_ev <- cleaneddata$n_missing_cov_time_events
            if (!is.null(dropped) && !is.na(dropped) && dropped > 0)
              recode_note <- paste0(" ", .fmt(
                .("A further {rows} row(s){events} were excluded from the model because the follow-up time or at least one selected covariate was missing; the outcome recode shown above counts the outcome column alone."),
                rows = dropped,
                events = if (!is.null(dropped_ev) && !is.na(dropped_ev) && dropped_ev > 0)
                  paste0(" ", .fmt(.("({count} of them events)"), count = dropped_ev)) else ""
              ))
          }

          private$.addHtmlMessage(
            "info",
            .("Analysis complete"),
            paste0(sprintf(
              if (followup_is_reverse_km)
                .("Analysis completed using %d observations with %d events (%.1f%% event rate) over a median follow-up of %.1f %s (reverse Kaplan-Meier).")
              else
                .("Analysis completed using %d observations with %d events (%.1f%% event rate). Median follow-up could not be estimated by reverse Kaplan-Meier; the median observed time (to event or censoring) was %.1f %s, which is not the same quantity."),
              n_obs, n_events, event_rate, median_followup, time_unit
            ), recode_note)
          )
          # How the follow-up figure above was arrived at, and why it is not
          # median(observed time). It is markup, and .addHtmlMessage() escapes its
          # message, so it is appended to the panel instead of passed through it.
          if (isTRUE(self$options$showExplanations))
            self$results$infoMessages$setContent(paste0(
              self$results$infoMessages$content, .medianFollowUpExplanation(mfu, time_unit)))
        }, error = function(e) {
          # Notice Disabled
          # notice <- jmvcore::Notice$new(...)
          
          # self$results$add(notice)
        })

        # Analysis completed successfully
        return(TRUE)
      }

      # cox model  ----
      ,
      .cox_model = function() {
        # Cached wrapper: fit the Cox model once per run. Side effects (clinical
        # notices, interaction-table population) therefore emit exactly once.
        # The heavy fit (incl. Fine-Gray dataset expansion) lives in
        # .cox_model_impl(). NULL (validation failure) is also cached so the
        # failure path and its notices are not re-emitted within a run.
        if (!private$.coxComputed) {
          private$.coxCache <- private$.cox_model_impl()
          private$.coxComputed <- TRUE
        }
        private$.coxCache
      }
      ,
      .cox_model_impl = function() {
        cleaneddata <- private$.cleandata()

        name1time <- cleaneddata$name1time
        name2outcome <- cleaneddata$name2outcome
        name3contexpl <- cleaneddata$name3contexpl
        name3expl <- cleaneddata$name3expl
        adjexplanatory_name <- cleaneddata$adjexplanatory_name

        mydata <- cleanData <- cleaneddata$cleanData
        # Basic time/outcome validation
        if (any(is.na(mydata$mytime) | is.na(mydata$myoutcome))) {
          dropped <- sum(!complete.cases(mydata[, c("mytime", "myoutcome")]))
          private$.addHtmlMessage(
            "warning",
            .("Missing time/outcome values"),
            sprintf(.("Missing time/outcome values detected; %d row(s) may be excluded from the Cox model."), dropped)
          )
        }
        # Safety check: Negative times should already be caught in .definemytime()
        # This is defensive programming in case time is provided directly (not calculated)
        if (any(mydata$mytime < 0, na.rm = TRUE)) {
          n_negative <- sum(mydata$mytime < 0, na.rm = TRUE)
          private$.addHtmlMessage(
            "error",
            .("Negative survival times detected"),
            sprintf(
              .("%d observation(s) have negative time values. To fix: (1) if using 'Elapsed Time' directly, verify all values are positive; (2) if calculating from dates, check diagnosis date precedes follow-up date; (3) review data for entry errors; (4) consider excluding problematic observations."),
              n_negative
            )
          )
          return(NULL)
        }

        # Clinical validation: Check event count and EPV ratio
        # These thresholds are critical for survival analysis validity
        event_indicator <- .eventIndicator(mydata$myoutcome)
        n_events <- sum(event_indicator, na.rm = TRUE)

        # With no events the partial likelihood contains no information about
        # covariate effects, so a Cox model cannot be estimated. A small but
        # non-zero event count is not a mathematical prohibition: fit it, but
        # surface a strong warning about instability instead of enforcing the
        # old, unsupported hard threshold of ten events.
        if (n_events == 0) {
          private$.addHtmlMessage(
            "error",
            .("No events observed"),
            .("No events of interest remain after complete-case filtering, so Cox regression cannot estimate covariate effects. Check the selected event level and missing-data exclusions, or use descriptive follow-up summaries.")
          )
          return(NULL)
        }

        # Small-sample notices are issued ONCE, after the fit, from the
        # events-per-coefficient ratio (see the EPV block below). The three
        # pre-fit notices that used to live here overlapped with it, so one
        # dataset could raise four warnings about the same problem.

        mytime_labelled <- cleaneddata$mytime_labelled
        myoutcome_labelled <- cleaneddata$myoutcome_labelled
        mydxdate_labelled <- cleaneddata$mydxdate_labelled
        myfudate_labelled <- cleaneddata$myfudate_labelled
        myexplanatory_labelled <- cleaneddata$myexplanatory_labelled
        mycontexpl_labelled <- cleaneddata$mycontexpl_labelled
        adjexplanatory_labelled <- cleaneddata$adjexplanatory_labelled
        mystratvar_labelled <- cleaneddata$mystratvar_labelled



        # Add stratification variables
        mystratvar <- NULL
        if (self$options$use_stratify && !is.null(self$options$stratvar)) {
          mystratvar <- as.vector(cleaneddata$mystratvar_labelled)
          if (length(mystratvar) == 0) {
            mystratvar <- NULL
          }
        }



        myexplanatory <- NULL
        if (!is.null(self$options$explanatory)) {
          myexplanatory <- as.vector(myexplanatory_labelled)
        }

        mycontexpl <- NULL
        if (!is.null(self$options$contexpl)) {
          mycontexpl <- as.vector(mycontexpl_labelled)
        }

        # Get all labels for variable name mapping (needed to map interactions
        # before building the Cox formula).
        mydata_labelled <- cleaneddata$mydata_labelled
        all_labels <- labelled::var_label(mydata_labelled)

        # Say out loud how a few-valued continuous predictor is being modelled.
        #
        # jmvcore rejects a genuine factor in `contexpl` before .run() is
        # reached ("Argument 'contexpl' requires a numeric variable"), so there
        # is no factor to coerce. The silent path was the reverse one:
        # finalfit auto-factorised any numeric covariate with < 5 distinct
        # values (see cont_cut in .final_fit2), so an ordinal score was fitted
        # as a factor in the main table and as a linear trend everywhere else.
        # That coercion is now off; this notice states the consequence, so the
        # linear-trend assumption is a documented choice and not a silent one.
        if (length(mycontexpl) > 0) {
          .ndist <- vapply(mycontexpl, function(v) {
            x <- mydata[[v]]
            if (is.numeric(x)) length(unique(x[!is.na(x)])) else NA_integer_
          }, integer(1))
          .few <- mycontexpl[!is.na(.ndist) & .ndist < 5L]
          if (length(.few) > 0) {
            .shown <- vapply(.few, function(v) {
              lbl <- all_labels[[v]]
              if (is.null(lbl)) v else as.character(lbl)
            }, character(1))
            private$.addHtmlMessage(
              "info",
              .("Continuous predictor with few distinct values"),
              paste0(
                .fmt(.("Entered as continuous: {variables}."),
                     variables = paste(sprintf(.("%s (%d distinct values)"), .shown, .ndist[.few]), collapse = "; ")), " ",
                .("The hazard ratio is the effect per one-unit increase, assuming a constant step in log hazard between consecutive values. If the categories are not equally spaced, move the variable to Explanatory Variables to estimate a separate hazard ratio for each level.")
              )
            )
          }
        }

        # Build formula parts (exclude strata from covariates)
        #
        # The comment above was aspirational: strata variables were left in the
        # predictor list AND passed separately as strata_vars below, so the
        # formula became `... + treatment + strata(treatment)`. coxph then
        # returns a singular NA coefficient for the duplicated term, which in
        # turn inflates the coefficient count used for the events-per-variable
        # check and can trip a spurious "too few events" warning.
        formula_parts <- c(myexplanatory, mycontexpl)
        if (length(mystratvar) > 0)
          formula_parts <- setdiff(formula_parts, mystratvar)

        # Map interaction terms (display labels -> real names), enforce marginality
        # so higher-order interactions include constituent lower-order terms, and build
        # the escaped, colon-joined terms for the Cox formula RHS.
        hier_res <- .expandHierarchicalInteractions(cleaneddata$interactions)
        real_interactions <- hier_res$terms
        if (length(hier_res$added) > 0) {
          added_lbls <- vapply(hier_res$added, function(v) {
            paste(.displayTerm(v, all_labels), collapse = " \u00d7 ")
          }, character(1))
          private$.addHtmlMessage(
            "info",
            .("Lower-order interaction terms added"),
            .fmt(.("To preserve standard reference-level coding and valid conditioning labels, lower-order interaction term(s) were included automatically: {terms}."),
                 terms = paste(added_lbls, collapse = ", "))
          )
        }
        interaction_terms_cox <- .interactionTermsForFormula(real_interactions)

        # If every selected predictor is also in stratvar (and no interaction terms
        # remain), coxph(Surv ~ strata(v)) fits a 0-coefficient null model that crashes
        # downstream summary / Fine-Gray / adjusted Cox formatters.
        if (length(formula_parts) == 0L && length(interaction_terms_cox) == 0L) {
          private$.addHtmlMessage(
            "warning",
            .("No covariates left to estimate"),
            .("Every selected predictor is also used as a stratification variable, leaving no covariate in the model to estimate hazard ratios. Remove a variable from Stratification Variables or add another explanatory variable.")
          )
          return(NULL)
        }

        # Build Cox regression formula using consolidated function with proper strata
        coxformula <- .buildSurvivalFormula(
          time_var = "mytime",
          outcome_var = "myoutcome",
          predictors = formula_parts,
          survival_type = "standard",
          strata_vars = mystratvar,
          interaction_terms = interaction_terms_cox
        )


        # Remove any rows with NA in stratification variables
        # if (self$options$use_stratify && !is.null(self$options$stratvar)) {
        #   complete_cases <- complete.cases(mydata[, mystratvar])
        #   mydata <- mydata[complete_cases, ]
        # }



        # Add checkpoint before the expensive Cox model fitting
        private$.checkpoint()

        # (mydata_labelled / all_labels are defined above, before the formula build)

        # Check for competing risks analysis.
        #
        # .isCompetingRisk(), not `multievent && analysistype == "compete"`: an
        # outcomeorganizer hand-off arrives already coded 0/1/2 with multievent
        # unset, so the option pair sent it down the STANDARD Cox branch below
        # with a three-level status. .definemyoutcome() hands Fine-Gray the
        # Censored/Event/Competing factor, which is exactly what finegray()
        # needs, so the hand-off belongs in this branch.
        # Capture fitter warnings (monotone likelihood / "coefficient may be
        # infinite", ran out of iterations, singular X) so they reach the
        # results pane as a notice instead of only the Analysis Notes.
        warn_env <- new.env(parent = emptyenv())
        warn_env$msgs <- character(0)
        .capture_fit <- function(expr) {
          withCallingHandlers(expr, warning = function(w) {
            warn_env$msgs <- c(warn_env$msgs, conditionMessage(w))
            invokeRestart("muffleWarning")
          })
        }

        if (private$.isCompetingRisk()) {
            # Use Fine-Gray model
            # Create Fine-Gray dataset (outcome is factor from .definemyoutcome)
            if (is.factor(mydata$myoutcome) && !"Event" %in% levels(mydata$myoutcome)) {
              private$.addHtmlMessage(
                "error",
                .("Invalid competing-risk coding"),
                .("Competing risk mode requires an event level named 'Event' in the outcome variable. Adjust coding before running Fine-Gray.")
              )
              return(NULL)
            }

            # id = keeps a subject identifier on the expanded rows so the fit
            # below can cluster on it.
            mydata$fgid <- seq_len(nrow(mydata))
            # finegray() keeps only the variables named in the formula, so the
            # subject id has to be carried on the right-hand side for it to
            # survive into the expanded data. It is dropped again from the
            # modelling formula below, which is rebuilt from the original.
            # Bind survival::strata in a child env so finegray()'s model.frame()
            # resolves strata() even when survival is not attached (jamovi / --vanilla).
            fg_formula_in <- update(coxformula, . ~ . + fgid)
            fg_env <- new.env(parent = environment(coxformula))
            fg_env$strata <- survival::strata
            environment(fg_formula_in) <- fg_env
            fg_data <- survival::finegray(fg_formula_in,
                                          data = mydata, etype = "Event", id = fgid)
            # finegray() uses strata() for the censoring weights and then drops the
            # column, which the stratified fit below needs.
            for (v in mystratvar) fg_data[[v]] <- mydata[[v]][fg_data$fgid]

            # Update formula to use Fine-Gray variables
            fg_formula <- update(coxformula, survival::Surv(fgstart, fgstop, fgstatus) ~ .)

            # Fit Cox model on expanded data with weights.
            #
            # finegray() splits one subject into several rows, so those rows are
            # not independent. Without clustering, the naive weighted-likelihood
            # variance treats them as independent observations and understates
            # the standard errors -- making the subdistribution CIs too narrow
            # and the p-values too small. survival::finegray's documentation
            # calls for a robust variance on the expanded data.
            cox_model <- .capture_fit(survival::coxph(
              fg_formula,
              data = fg_data,
              weights = fgwt,
              cluster = fgid,
              x = TRUE,
              y = TRUE,
              model = TRUE
            ))
        } else {
            # Standard Cox model
            cox_model <- .capture_fit(survival::coxph(
              coxformula,
              data = mydata,
              x = TRUE,
              y = TRUE,
              model = TRUE
            ))
        }

        # Every check has passed and the model exists: from here on results are written.
        private$.startResults()

        failed_fit <- .coxConvergenceFailures(warn_env$msgs)
        if (length(failed_fit)) {
          self$results$fittedTable$setNote("convergence",
            .("Model estimates are withheld because the Cox model did not yield a reliable fit."))
          private$.addHtmlMessage(
            "strongWarning",
            .("Cox model convergence problem"),
            .fmt(.("Model estimates are withheld because the Cox model did not yield a reliable fit. The model fitter reported: {message}"),
                 message = paste(unique(failed_fit), collapse = " "))
          )
          return(NULL)
        }

        if (length(warn_env$msgs) > 0) {
          msgs <- unique(trimws(warn_env$msgs))
          # coxph names the offending column(s) by index ("... before
          # variable  2,3 ; ..."); map them back to original display names.
          coef_names <- names(stats::coef(cox_model))
          idx <- suppressWarnings(as.integer(unlist(strsplit(gsub("[^0-9,]", "", msgs), ","))))
          idx <- idx[!is.na(idx) & idx >= 1 & idx <= length(coef_names)]
          affected <- if (length(idx) > 0) paste(unique(.displayTerm(coef_names[idx], private$.displayNames(cleaneddata))), collapse = ", ")
                      else .("not identified by the fitter")
          private$.addHtmlMessage(
            "strongWarning",
            .("Cox model convergence problem"),
            .fmt(.("The model fitter reported: {msg} Affected term(s): {terms}. This usually means a covariate or factor level perfectly predicts the outcome (monotone likelihood / separation), so its hazard ratio is not estimable: expect an extreme HR with a confidence interval from 0 to infinity. Combine or drop sparse levels, or use Firth-penalised Cox (coxphf)."),
                 msg = paste(msgs, collapse = " "), terms = affected))
        }

        # Populate interaction / effect-modification output.
        # .cox_model() is a shared fitter invoked many times within a single
        # run (survival analysis, clinical summary, plots, nomogram, risk score).
        # Only the first fit after .startResults() fills the tables: no repeated
        # subgroup refits, and nothing is written when a plot is redrawn.
        if (length(self$options$interactions) > 0 && private$.interactionsOpen) {
          private$.interactionsOpen <- FALSE
          private$.populateInteractionTables(
            cox_model = cox_model,
            cox_formula = coxformula,
            data = mydata,
            real_interactions = real_interactions,
            conf_level = 0.95,
            is_finegray = private$.isCompetingRisk()
          )
        }

        if (private$.isCompetingRisk()) {
          private$.addHtmlMessage(
            "info",
            .("Competing-risk model"),
            .("Competing-risk mode fits a Fine-Gray subdistribution model; HRs reflect subdistribution hazards and are not directly comparable to cause-specific Cox HRs.")
          )
        }

        # Events-per-variable (EPV) diagnostic. Low EPV increases concern about
        # instability, small-sample bias, and optimistic performance, but 10 EPV
        # is a conventional warning threshold rather than a hard minimum. See
        # Vittinghoff & McCulloch (2007) Am J Epidemiol 165:710-8.
        epv_info <- tryCatch({
          n_events <- if (!is.null(cox_model$nevent)) cox_model$nevent
                      else if (!is.null(cox_model$y)) sum(cox_model$y[, "status"] == 1)
                      else NA_integer_
          n_coef <- length(stats::coef(cox_model))
          list(events = n_events, coefficients = n_coef,
               epv = if (n_coef > 0 && !is.na(n_events)) n_events / n_coef else NA_real_)
        }, error = function(e) list(events = NA, coefficients = NA, epv = NA))

        .ev <- epv_info$events
        .k <- epv_info$coefficients
        .epv <- epv_info$epv
        if (!is.na(.ev) && !is.na(.k) && .k > 0 &&
            (.ev < 50 || (!is.na(.epv) && .epv < 10))) {
          # One notice, graded by severity: fewer than 20 events or fewer than
          # 5 events per coefficient is a strong warning; up to 49 events or
          # fewer than 10 per coefficient is a warning.
          .low_epv <- !is.na(.epv) && .epv < 10
          .severe <- .ev < 20 || (!is.na(.epv) && .epv < 5)
          .epv_txt <- if (is.na(.epv)) "?" else sprintf("%.1f", .epv)
          private$.addHtmlMessage(
            if (.severe) "strongWarning" else "warning",
            if (.ev < 20) .("Low event count") else if (.low_epv) .("Low events per variable") else .("Moderate event count"),
            if (.ev < 20 || .low_epv)
              .fmt(.("This model fits {k} coefficient(s) on {events} event(s), that is {epv} events per variable (EPV); 10 EPV is the conventional warning threshold, not a hard minimum. Hazard-ratio estimates and confidence intervals may be unstable and small-sample bias is likely. Interpret cautiously and report exact p-values; consider fewer covariates, Firth-penalised Cox (coxphf), penalised Cox (lassocox / adaptivelasso) or bootstrap optimism correction, and validate externally."),
                   k = .k, events = .ev, epv = .epv_txt)
            else
              .fmt(.("This model has {events} event(s) for {k} coefficient(s) ({epv} events per variable). Statistical power may be limited for detecting small effects and confidence intervals will be wide; interpret cautiously and report exact p-values."),
                   k = .k, events = .ev, epv = .epv_txt))
        }

        # Proportional hazards diagnostic
        ph_diag <- try(survival::cox.zph(cox_model), silent = TRUE)
        if (!inherits(ph_diag, "try-error")) {
          ph_p <- ph_diag$table[, "p"]
          sig <- names(ph_p)[!is.na(ph_p) & ph_p < 0.05]
          # Name the violating terms; fall back to GLOBAL only when no single
          # term is flagged on its own.
          viol <- setdiff(sig, "GLOBAL")
          if (length(viol) == 0 && "GLOBAL" %in% sig) viol <- "GLOBAL"
          if (length(viol) > 0) {
            viol_disp <- .displayTerm(viol, private$.displayNames(cleaneddata))
            viol_txt <- paste0(viol_disp, " (",
                               ifelse(ph_p[viol] < 0.001, "p < 0.001",
                                      sprintf("p = %.3f", ph_p[viol])), ")",
                               collapse = ", ")
            private$.addHtmlMessage(
              "strongWarning",
              .("Proportional hazards violation"),
              .fmt(.("The proportional hazards test (cox.zph) is significant for: {terms}. The hazard ratio of such a term is a time-average of an effect that changes over follow-up and may misrepresent it at any particular time. Consider entering the variable as a stratification variable, modeling a time-varying effect, or reporting hazard ratios within time windows."),
                   terms = viol_txt)
            )
          }
        }


        return(cox_model)

      }



      ,
      # Person-Time Analysis Function ----
      .personTimeAnalysis = function() {
        # Check if person_time option is enabled
        if (!self$options$person_time) {
          return()
        }


        cleaneddata <- private$.cleandata()


        # Extract data
        # mytime <- cleaneddata$mytime_labelled
        # myoutcome <- cleaneddata$myoutcome_labelled
        mydata <- cleaneddata$cleanData

        # Ensure time is numeric
        mydata[["mytime"]] <- jmvcore::toNumeric(mydata[["mytime"]])

        # Build a robust event indicator (TRUE for event of interest)
        event_indicator <- .eventIndicator(mydata[["myoutcome"]])

        # For competing risks, explicitly note the counting strategy
        if (is.factor(mydata[["myoutcome"]]) && "Competing" %in% levels(mydata[["myoutcome"]])) {
          private$.addHtmlMessage(
            "info",
            .("Person-time counting strategy"),
            .("Person-time rates count only the event-of-interest level ('Event'); competing events are treated as censored for rate calculations.")
          )
        }

        # Replace NA indicators with FALSE to keep counts deterministic
        if (all(is.na(event_indicator))) {
          event_indicator <- rep(FALSE, length(event_indicator))
        } else {
          event_indicator[is.na(event_indicator)] <- FALSE
        }

        # Get total observed time
        total_time <- sum(mydata[["mytime"]], na.rm = TRUE)

        table <- self$results$personTimeTable
        groups <- private$.personTimeGroups(mydata, cleaneddata$myexplanatory_labelled)
        private$.layoutPersonTime(groups)
        zero_time <- .("Total observed follow-up is zero, so an incidence rate cannot be calculated. Check the time variable and its units.")

        if (!is.finite(total_time) || total_time <= 0) {
          private$.addHtmlMessage("warning", .("Person-time unavailable"), zero_time)
          table$setNote("unavailable", zero_time)
          return(invisible(NULL))
        }

        # Get total events
        total_events <- sum(event_indicator, na.rm = TRUE)

        # Get time unit
        time_unit <- .timeUnitWord(self$options$timetypeoutput)   # only ever printed

        # Get rate multiplier
        rate_multiplier <- self$options$rate_multiplier

        # Calculate overall incidence rate
        overall_rate <- (total_events / total_time) * rate_multiplier

        # Calculate confidence intervals using Poisson exact method
        ci_lower <- (stats::qchisq(0.025, 2*total_events) / 2) / total_time * rate_multiplier
        ci_upper <- (stats::qchisq(0.975, 2*(total_events + 1)) / 2) / total_time * rate_multiplier



        # Exact (Garwood) bounds: a row with almost no accrued person-time
        # genuinely cannot rule out a very high rate. Correct, but it looks
        # like a bug without a footnote saying so. Do not cap it.
        table$setNote(
          "ci",
          .("Exact (Garwood) Poisson 95% CI. Rows with 0 events give a one-sided 97.5% upper bound; intervals with very little accrued person-time yield correspondingly wide bounds."))
        table$setNote(
          "rate", .fmt(.("Rates are per {m} person-{unit}."), m = rate_multiplier, unit = time_unit))
        private$.landmarkNote(table)

        # First the overall row
        table$setRow(rowKey=1, values=list(
          interval=.("Overall (0-max)"),
          events=total_events,
          person_time=round(total_time, 2),
          rate=overall_rate,
          rate_ci_lower=ci_lower,
          rate_ci_upper=ci_upper
        ))

        # Then the levels of each categorical explanatory variable
        for (group in groups) {
          in_group <- mydata[[group$column]] == group$level
          group_time <- sum(mydata[["mytime"]][in_group], na.rm = TRUE)
          group_events_count <- sum(event_indicator[in_group], na.rm = TRUE)
          if (group_time <= 0) {
            .blankRow(table, group$key, list(interval = group$label), "events",
                      if (any(in_group)) zero_time else .("No patients remain in this group after exclusions."))
            next
          }

          # Calculate confidence intervals using Poisson exact method
          if (group_events_count > 0) {
            group_ci_lower <- (stats::qchisq(0.025, 2*group_events_count) / 2) / group_time * rate_multiplier
            group_ci_upper <- (stats::qchisq(0.975, 2*(group_events_count + 1)) / 2) / group_time * rate_multiplier
          } else {
            group_ci_lower <- 0
            group_ci_upper <- (stats::qchisq(0.975, 2) / 2) / group_time * rate_multiplier
          }

          table$setRow(rowKey=group$key, values=list(
            interval=group$label,
            events=group_events_count,
            person_time=round(group_time, 2),
            rate=(group_events_count / group_time) * rate_multiplier,
            rate_ci_lower=group_ci_lower,
            rate_ci_upper=group_ci_upper
          ))
        }

        # Parse time intervals for stratified analysis
        interval_tokens <- trimws(unlist(strsplit(self$options$time_intervals, ",")))
        time_intervals <- suppressWarnings(as.numeric(interval_tokens))
        max_followup <- max(mydata[["mytime"]], na.rm = TRUE)
        # A token that is not a positive number is a typo and gets a warning; a
        # cutpoint at or beyond the observed follow-up is simply not estimable
        # in this cohort (the default "12, 36, 60" does this whenever follow-up
        # is shorter than 60), so it is reported as information instead.
        usable <- is.finite(time_intervals) & time_intervals > 0
        beyond <- usable & time_intervals >= max_followup
        if (any(!usable)) {
          private$.addHtmlMessage(
            "warning",
            .("Invalid person-time cutpoints ignored"),
            .("Person-time cutpoints must be numeric and greater than zero. Invalid entries were ignored."))
        }
        if (any(beyond)) {
          private$.addHtmlMessage(
            "info",
            .("Person-time cutpoints beyond follow-up not used"),
            .fmt(.("Cutpoint(s) {dropped} lie at or beyond the observed maximum follow-up ({max} {unit}) and were not used."),
                 dropped = paste(time_intervals[beyond], collapse = ", "),
                 max = sprintf("%.2f", max_followup), unit = .timeUnitWord(self$options$timetypeoutput)))
        }
        valid_intervals <- usable & !beyond
        time_intervals <- sort(unique(time_intervals[valid_intervals]))

        laid_out <- grep("^int_", unlist(table$rowKeys), value = TRUE)
        filled <- character(0)
        if (length(time_intervals) > 0) {
          # Create time intervals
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
              interval_events <- event_indicator
              # But truncate follow-up time to the interval end
              follow_up_times <- pmin(mydata[["mytime"]], end_time)
              # Count only events that occurred within this interval
              events_in_interval <- sum(interval_events & mydata[["mytime"]] <= end_time, na.rm = TRUE)
            } else {
              # For later intervals, include only patients who survived past the previous cutpoint
              survivors <- mydata[["mytime"]] > start_time
              interval_data <- mydata[survivors, ]
              interval_events <- event_indicator[survivors]

              if (nrow(interval_data) == 0) {
                # Skip if no patients in this interval
                next
              }

              # Adjust entry time and follow-up time
              adjusted_entry_time <- rep(start_time, nrow(interval_data))
              adjusted_exit_time <- pmin(interval_data[["mytime"]], end_time)
              follow_up_times <- adjusted_exit_time - adjusted_entry_time

              # Count only events that occurred within this interval
              events_in_interval <- sum(interval_events &
                                          interval_data[["mytime"]] <= end_time &
                                          interval_data[["mytime"]] > start_time, na.rm = TRUE)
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

              # rows-in-run: personTimeTable the interval after the last cutpoint ends at the longest observed follow-up
              key <- private$.intervalKey(i)
              filled <- c(filled, key)
              .fillRow(table, key, list(
                # The final interval's upper bound is the observed maximum
                # follow-up, a raw double, so the label read "60-134.449661066093".
                interval=private$.intervalLabel(start_time, end_time),
                events=events_in_interval,
                person_time=round(person_time_in_interval, 2),
                rate=interval_rate,
                rate_ci_lower=interval_ci_lower,
                rate_ci_upper=interval_ci_upper
              ))
            }
          }
        }

        for (key in setdiff(laid_out, filled))
          table$addFootnote(rowKey = key, col = "events",
            note = .("Not calculated: the observed follow-up does not cover this interval."))

        # signif, not round: a rate per 1 person-day is 0.0008, which round(, 2) calls 0.
        rate_text <- function(x) base::format(signif(x, 3), scientific = FALSE, trim = TRUE)

        # Create summary text with interpretation
        summary_html <- paste0(
          "<h4>", .("Person-Time Analysis Summary"), "</h4>",
          "<p>", .fmt(.("Total follow-up time: <b>{time} person-{unit}</b>"), time = round(total_time, 2), unit = time_unit), "</p>",
          "<p>", .fmt(.("Number of events: <b>{events}</b>"), events = total_events), "</p>",
          "<p>", .fmt(.("Overall incidence rate: <b>{rate}</b> per {multiplier} person-{unit} (95% CI {lower} to {upper})"),
                      rate = rate_text(overall_rate), multiplier = rate_multiplier, unit = time_unit,
                      lower = rate_text(ci_lower), upper = rate_text(ci_upper)), "</p>",
          "<p>", .("This represents the rate at which events occurred in your study population. The incidence rate is calculated as the number of events divided by the total person-time at risk."), "</p>",
          if (!is.null(private$.landmarkOffset()))
            paste0("<p>", .fmt(.("Person-time is counted from the landmark at {offset} {unit}."),
                               offset = round(private$.landmarkOffset(), 2), unit = time_unit), "</p>"))

        self$results$personTimeSummary$setContent(summary_html)
      }

      ,
      # SurvMetrics - Model Performance Metrics ----
      # DISABLED: Options commented out in .a.yaml and .u.yaml
      # Function call commented out in .run() (line ~1919)
      .calculate_survmetrics = function() {
        if (!self$options$show_survmetrics) {
          return()
        }

        private$.checkpoint()

        # Performance metrics are defined for standard (single-event) survival
        # models. Competing-risks / Fine-Gray fits use a different prediction
        # target, so skip with an explanatory note rather than report a wrong number.
        if (private$.isCompetingRisk()) {
          self$results$survMetricsTable$setNote(
            "compete",
            .("Model performance metrics (Brier score, IBS, time-dependent AUC) are computed for standard survival models and are not shown for competing-risks / Fine-Gray analyses.")
          )
          self$results$survMetricsSummary$setContent(
            paste0("<p>", .("Model performance metrics (Brier score, IBS, time-dependent AUC) are computed for standard survival models and are not shown for competing-risks / Fine-Gray analyses."), "</p>")
          )
          return()
        }

        if (!requireNamespace("riskRegression", quietly = TRUE)) {
          self$results$survMetricsSummary$setContent(
            paste0("<h4>", .("riskRegression package required"), "</h4><p>", .("Install it with <code>install.packages('riskRegression')</code> to compute the Brier score, IBS and time-dependent AUC."), "</p>")
          )
          return()
        }

        cox_model <- private$.cox_model()
        if (is.null(cox_model)) {
          return()
        }

        private$.checkpoint()

        cleaneddata <- private$.cleandata()
        mydata <- cleaneddata$cleanData

        # Brier curves for survMetricsPlot are computed here, in .run(): the image
        # has no requiresData, so its renderer cannot refit from self$data.
        if (isTRUE(self$options$survmetrics_show_plots)) {
          private$.checkpoint()
          self$results$survMetricsPlot$setState(private$.survMetricsPlotData(cox_model, mydata))
        }

        tryCatch({
          tbl <- self$results$survMetricsTable
          # These rows are written with "" (a numeric NA would show as "NaN").
          tbl$setNote("no_ci", .("Confidence intervals are computed for the concordance index only; the Brier score, time-dependent AUC and integrated Brier score are reported without intervals."))
          private$.landmarkNote(tbl)
          max_time <- max(mydata$mytime, na.rm = TRUE)

          # ---- 1. Discrimination: Harrell's concordance (C-index) from the Cox fit ----
          conc   <- summary(cox_model)$concordance
          c_index <- unname(conc[1])
          c_se    <- if (length(conc) >= 2) unname(conc[2]) else NA_real_
          .fillRow(tbl, "c", list(
            metric   = unname(private$.metricLabels(NULL)),
            value    = c_index,
            ci_lower = if (is.na(c_se)) "" else max(0, c_index - stats::qnorm(0.975) * c_se),
            ci_upper = if (is.na(c_se)) "" else min(1, c_index + stats::qnorm(0.975) * c_se),
            # No verdict word: the glossary states there is no universal C-index
            # cut-off, and a fixed label contradicted it within the same report.
            interpretation = .("Rank discrimination; 0.5 = chance, 1.0 = perfect ordering, no universal cut-off")
          ))

          private$.checkpoint()

          # ---- 2. Time-point metrics: IPCW Brier, time-dependent AUC, and IBS ----
          # via riskRegression::Score (Kaplan-Meier censoring weights). Refit the
          # model locally with x/y = TRUE so Score can generate predictions.
          tps_typed <- trimws(unlist(strsplit(self$options$survmetrics_timepoints, ",")))
          tps <- suppressWarnings(as.numeric(tps_typed))
          tps_dropped <- tps_typed[nzchar(tps_typed) & (is.na(tps) | tps <= 0 | tps >= max_time)]
          if (length(tps_dropped) > 0)
            self$results$survMetricsTable$setNote("dropped", .fmt(
              .("Time points not used: {values}. Each must be a positive number below the longest follow-up ({max})."),
              values = paste(tps_dropped, collapse = ", "), max = base::format(signif(max_time, 6), trim = TRUE)))
          tps <- sort(unique(tps[!is.na(tps) & tps > 0 & tps < max_time]))
          metric_label <- private$.metricLabels(tps)
          expected <- names(private$.metricLabels(
            private$.positiveTimes(self$options$survmetrics_timepoints)))
          .blankOpenRows(tbl, "value", .("Beyond the observed follow-up."),
                         setdiff(intersect(unlist(tbl$rowKeys), expected), names(metric_label)))

          if (length(tps) > 0) {
            # Refitting needs every variable the model formula names, including
            # the stratification variables. cleanData does not always carry
            # them, so the refit died with a bare "object 'stage' not found"
            # that surfaced to the clinician as a raw R error. Pull anything
            # missing from the labelled frame, matched on row_names.
            .need <- all.vars(stats::formula(cox_model))
            .miss <- setdiff(.need, names(mydata))
            if (length(.miss) > 0) {
              .src <- cleaneddata$mydata_labelled
              if (!is.null(.src) && all(.miss %in% names(.src)) &&
                  !is.null(mydata[["row_names"]]) && !is.null(.src[["row_names"]])) {
                .idx <- match(mydata[["row_names"]], .src[["row_names"]])
                for (.v in .miss) mydata[[.v]] <- .src[[.v]][.idx]
                .miss <- setdiff(.need, names(mydata))
              }
            }
            # riskRegression's Brier/AUC scoring does not reliably support a
            # stratified Cox model: predictCox rebuilds the strata from the
            # prediction data and rejects the result ("New data has a strata not
            # found in the original model") even when the fit and the prediction
            # data are the same rows. Harrell's C above is computed directly
            # from the fit and is unaffected, so it is kept. Say plainly that
            # the time-dependent metrics are unavailable rather than surfacing a
            # raw R error the reader cannot act on.
            if (length(attr(stats::terms(stats::formula(cox_model)), "term.labels")) > 0 &&
                any(grepl("^strata\\(", attr(stats::terms(stats::formula(cox_model)), "term.labels")))) {
              private$.addHtmlMessage(
                "info",
                .("Time-dependent metrics unavailable for a stratified model"),
                .("Harrell's C-index above is reported as usual. The Brier score, integrated Brier score and time-dependent AUC are not computed for stratified Cox models, because each stratum has its own baseline hazard and the scoring routine cannot form a single absolute-risk prediction across strata. To obtain these metrics, re-run without stratification, or fit the stratification variable as an ordinary covariate."))
              return(invisible(NULL))
            }

            .refit <- private$.coxRefitForScore(cox_model, mydata)
            if (inherits(.refit, "multisurvival_refit_error")) {
              private$.addHtmlMessage(
                "warning",
                .("Model performance metrics unavailable"),
                sprintf(.("Performance metrics could not be computed because the analysis dataset does not carry: %s. This usually happens when a stratification variable is not retained alongside the model covariates."),
                        paste(.refit$missing, collapse = ", ")))
              return(invisible(NULL))
            }
            cox_local <- .refit$fit
            # Score must see the SAME frame the model was fitted on, including
            # the dropped factor levels.
            mydata    <- .refit$data
            # riskRegression's response parser does not accept a
            # namespace-qualified `survival::Surv(...)` on the left-hand side --
            # it fails with "Cannot assign response type", which was swallowed
            # into a generic notice, leaving only Harrell's C in the table.
            # Its documented interface takes a bare `Surv(...)`, which
            # .asSurvivalFormula() already allow-lists.
            score_formula <- .asSurvivalFormula("Surv(mytime, myoutcome) ~ 1")

            # riskRegression refuses a model carrying NA coefficients, and its
            # message ("One or several parameters ... have no value") does not
            # say why. NA coefficients mean a term is aliased -- a covariate
            # that is constant, or collinear with another, after listwise
            # deletion. Name the offending terms instead of surfacing a generic
            # "performance metric error".
            na_coefs <- names(stats::coef(cox_local))[is.na(stats::coef(cox_local))]
            if (length(na_coefs) > 0) {
              self$results$survMetricsTable$setNote("unavailable", paste(.("Performance metrics unavailable."), .fmt(.("The model could not estimate a coefficient for: <i>{terms}</i>."), terms = .rocLabel(paste(na_coefs, collapse = ", ")))))
              self$results$survMetricsSummary$setContent(paste0(
                "<p><b>", .("Performance metrics unavailable."), "</b> ",
                .fmt(.("The model could not estimate a coefficient for: <i>{terms}</i>."), terms = htmltools::htmlEscape(paste(na_coefs, collapse = ", "))), " ",
                .("This happens when a covariate is constant, or is collinear with another covariate, in the rows remaining after missing values are dropped."), " ",
                .("Brier score, time-dependent AUC and IBS require a fully identified model; remove or combine the affected term(s) and re-run."), "</p>"))
              return(invisible(NULL))
            }

            # Integrate the Brier score over a DENSE grid, not just the handful
            # of timepoints the user typed. IBS is an integral: evaluating it at
            # 3-4 points materially misstates it (on the bundled data a 4-point
            # IBS read 0.144 against 0.166 over a dense grid through the same
            # horizon). Per-timepoint rows below still report only the requested
            # timepoints.
            dense <- unique(sort(c(tps, seq(0, max(tps), length.out = 100))))
            dense <- dense[dense > 0 & dense <= max(tps)]

            # null.model = TRUE gives the Kaplan-Meier (covariate-free) reference.
            # Without it there is nothing to judge a Brier score against except a
            # fixed cut-off, and 0.25 is the non-informative benchmark only when
            # the event probability happens to be 50%.
            sc <- riskRegression::Score(
              list(Cox = cox_local),
              formula   = score_formula,
              data      = mydata,
              times     = dense,
              metrics   = c("brier", "auc"),
              summary   = "ibs",
              se.fit    = FALSE,
              conf.int  = FALSE,
              null.model = TRUE
            )
            br_all <- as.data.frame(sc$Brier$score)
            br     <- br_all[br_all$model == "Cox", , drop = FALSE]
            br_ref <- br_all[br_all$model != "Cox", , drop = FALSE]
            au <- as.data.frame(sc$AUC$score);   au <- au[au$model == "Cox", , drop = FALSE]

            for (t in tps) {
              bval <- br$Brier[br$times == t]
              if (length(bval) == 1 && !is.na(bval)) {
                .fillRow(tbl, paste0("brier|", t), list(
                  metric   = metric_label[[paste0("brier|", t)]],
                  value    = bval, ci_lower = "", ci_upper = "",
                  # Judged against the Kaplan-Meier reference at the same
                  # timepoint (IPA = 1 - Brier_model / Brier_null), not against a
                  # universal cut-off. IPA <= 0 means the model predicts no better
                  # than ignoring the covariates entirely.
                  interpretation = {
                    rval <- br_ref$Brier[br_ref$times == t]
                    if (length(rval) == 1 && !is.na(rval) && rval > 0) {
                      ipa <- 1 - bval / rval
                      paste0(.fmt(.("Index of prediction accuracy {ipa}: relative reduction in Brier score from the Kaplan-Meier reference ({reference}); higher is better"), ipa = sprintf("%.1f%%", ipa * 100), reference = sprintf("%.3f", rval)),
                             if (ipa <= 0) paste0(" - ", .("no better than ignoring covariates")) else "")
                    } else .("no reference available")
                  }
                ))
              }
              aval <- au$AUC[au$times == t]
              if (length(aval) == 1 && !is.na(aval)) {
                .fillRow(tbl, paste0("auc|", t), list(
                  metric   = metric_label[[paste0("auc|", t)]],
                  value    = aval, ci_lower = "", ci_upper = "",
                  interpretation = .("Rank discrimination at this horizon; 0.5 = chance, 1.0 = perfect ordering")
                ))
              }
            }

            # Integrated Brier Score over 0..max(timepoints) (cumulative IBS row)
            if (!is.null(br$IBS)) {
              ibs <- utils::tail(br$IBS[!is.na(br$IBS)], 1)
              if (length(ibs) == 1) {
                .fillRow(tbl, "ibs", list(
                  metric   = metric_label[["ibs"]],
                  value    = ibs, ci_lower = "", ci_upper = "",
                  interpretation = {
                    rref <- utils::tail(br_ref$IBS[!is.na(br_ref$IBS)], 1)
                    if (length(rref) == 1 && rref > 0) {
                      ipa <- 1 - ibs / rref
                      paste0(.fmt(.("Index of prediction accuracy {ipa}: relative reduction in Brier score from the Kaplan-Meier reference ({reference}); higher is better"), ipa = sprintf("%.1f%%", ipa * 100), reference = sprintf("%.3f", rref)),
                             if (ipa <= 0) paste0(" - ", .("no better than ignoring covariates")) else "")
                    } else .("no reference available")
                  }
                ))
              }
            }
          }

          if (self$options$showSummaries) {
            time_metrics_html <- if (length(tps) > 0L) paste0(
              " <b>", .("Time-dependent AUC"), "</b> ", .("extends this to each timepoint."), "</p>",
              "<p><b>", .("Brier score"), "</b> ",
              .("is the inverse-probability-of-censoring-weighted mean squared error between predicted survival and observed status at a timepoint (lower is better)."), " ",
              .("It is reported against the Kaplan-Meier model fitted to the same data, because a fixed cut-off such as 0.25 is the non-informative benchmark only when the event probability is 50%."), " ",
              "<b>", .("The Integrated Brier Score"), "</b> ", .("integrates it over a dense grid across the follow-up."), "</p>"
            ) else "</p>"
            footer_html <- if (length(tps) > 0L) paste0(
              "<p style='color: inherit;font-size:0.9em;'><i>", .("Brier / AUC / IBS computed with riskRegression using Kaplan-Meier censoring weights."), "</i></p>"
            ) else ""
            self$results$survMetricsSummary$setContent(paste0(
              "<h4>", .("Model Performance Summary"), "</h4>",
              "<p><b>", .("Discrimination"), "</b> ",
              .fmt(.("(Harrell's C = {cindex}): the probability that, for a random comparable pair of subjects, the one predicted higher-risk experiences the event first. 0.5 is chance."), cindex = round(c_index, 3)),
              time_metrics_html,
              "<p style='background-color: rgba(255, 161, 33, 0.12);border-left:4px solid #e67e22;padding:8px;margin:10px 0; color: inherit;'>",
              "<b>", .("These are apparent (in-sample) estimates."), "</b> ",
              .("The model was fitted and evaluated on the same observations, with no bootstrap correction, cross-validation or held-out set, so every value here is optimistic, typically substantially so with many covariates or few events."), " ",
              .("Discrimination may be overstated and prediction error understated. These estimates are not bounds on performance in new patients; use internal validation and external validation in the intended population."), "</p>",
              footer_html
            ))
          }

        }, error = function(e) {
          if (identical(e$code, "restart")) stop(e)  # the loop above checkpoints
          self$results$survMetricsTable$setNote("unavailable", paste0(.("Performance metric error"), ": ", .rocLabel(conditionMessage(e))))
          self$results$survMetricsSummary$setContent(paste0(
            "<h4>", .("Performance metric error"), "</h4><p>", htmltools::htmlEscape(conditionMessage(e)), "</p>",
            "<p>", .("These metrics require a standard Cox model with sufficient events and follow-up."), "</p>"
          ))
        })
      }

      ,
      # Brier-score curves for survMetricsPlot (live: see multisurvival.r.yaml)
      .survMetricsPlotData = function(cox_model, mydata) {
        tryCatch({
          max_time <- max(mydata$mytime, na.rm = TRUE)
          # Grid of timepoints strictly inside the observed follow-up
          grid <- seq(max_time / 50, max_time * 0.98, length.out = 40)
          # Same limitation as the metrics table: no Brier curve for a
          # stratified model; the table explains why.
          .tl <- attr(stats::terms(stats::formula(cox_model)), "term.labels")
          if (length(.tl) > 0 && any(grepl("^strata\\(", .tl))) return(NULL)

          .refit <- private$.coxRefitForScore(cox_model, mydata)
          if (inherits(.refit, "multisurvival_refit_error")) return(NULL)
          sc <- riskRegression::Score(
            list(Cox = .refit$fit),
            # Bare Surv(): riskRegression's response parser rejects a
            # namespace-qualified survival::Surv() with "Cannot assign response
            # type". null.model = TRUE supplies the real reference curve.
            formula = .asSurvivalFormula("Surv(mytime, myoutcome) ~ 1"),
            data = .refit$data, times = grid, metrics = "brier",
            se.fit = FALSE, conf.int = FALSE, null.model = TRUE
          )
          br_all <- as.data.frame(sc$Brier$score)
          br  <- br_all[br_all$model == "Cox" & !is.na(br_all$Brier), c("times", "Brier")]
          ref <- br_all[br_all$model != "Cox" & !is.na(br_all$Brier), c("times", "Brier")]
          if (nrow(br) == 0) return(NULL)
          list(br = as.data.frame(br), ref = as.data.frame(ref))
        }, error = function(e) NULL)
      },

      .plotSurvMetrics = function(image, ggtheme, theme, ...) {
        if (!self$options$show_survmetrics || !self$options$survmetrics_show_plots) {
          return(FALSE)
        }
        # Draw only. The curves come from .survMetricsPlotData() during .run(); this
        # image has no requiresData, so refitting here from self$data failed on
        # resize, .omv reopen and export (2026-09-15 library audit).
        st <- image$state
        if (is.null(st) || is.null(st$br) || nrow(st$br) == 0) return(FALSE)
        br  <- st$br
        ref <- st$ref

        # The old flat line at 0.25 was labelled the "random-prediction
        # reference". That is only true when the event probability is 50%; at
        # any other prevalence it is meaningless. The honest reference is the
        # Kaplan-Meier (covariate-free) Brier curve, which varies with time.
        g <- ggplot2::ggplot(br, ggplot2::aes(x = times, y = Brier)) +
          ggplot2::geom_line(linewidth = 1.1, colour = "#2E8B57")
        if (!is.null(ref) && nrow(ref) > 0)
          g <- g + ggplot2::geom_line(data = ref, linetype = "dashed",
                                      colour = "#B22222", alpha = 0.8)
        p <- g + ggplot2::labs(
            title = .("Brier Score Over Time"),
            x = private$.timeAxisLabel(),
            y = .("Brier score (IPCW)"),
            caption = .("Lower is better. Solid = model; dashed = Kaplan-Meier (no covariates). Apparent, in-sample estimates.")
          ) +
          ggtheme
        print(p)
        TRUE
      }

      ,
      # Covariate contribution: single-term deletion LRT / AIC (base R drop1)
      .compare_models = function() {
        if (!self$options$compare_models) return()

        full <- private$.cox_model()
        if (is.null(full)) return()

        # Single-term deletion is defined for standard Cox models.
        if (private$.isCompetingRisk()) {
          self$results$modelContributionTable$setNote(
            "compete",
            .("Covariate contribution (single-term deletion) is shown for standard Cox models and is not available for competing-risks / Fine-Gray analyses.")
          )
          self$results$modelContributionSummary$setContent(
            paste0("<p>", .("Covariate contribution (single-term deletion) is shown for standard Cox models and is not available for competing-risks / Fine-Gray analyses."), "</p>")
          )
          return()
        }

        mydata <- private$.cleandata()$cleanData

        tryCatch({
          full_formula <- stats::formula(full)
          full_local  <- survival::coxph(full_formula, data = mydata, x = TRUE, y = TRUE)
          term_labels <- attr(stats::terms(full_local), "term.labels")
          if (length(term_labels) < 2) {
            self$results$modelContributionTable$setNote("unavailable", .("Add at least two covariates to compare their individual contributions."))
            self$results$modelContributionSummary$setContent(
              paste0("<p>", .("Add at least two covariates to compare their individual contributions."), "</p>")
            )
            return()
          }

          full_aic <- stats::AIC(full_local)
          full_ll  <- as.numeric(stats::logLik(full_local))

          tbl <- self$results$modelContributionTable

          # Refit each reduced model explicitly rather than calling stats::drop1().
          #
          # drop1() refits by re-evaluating the model's stored call via update(),
          # and it does so in the environment of the model's formula rather than
          # here. That environment does not hold `mydata`, so every refit failed
          # with "object 'mydata' not found" -- swallowed by the tryCatch below,
          # leaving an empty table and a blank summary with no indication that
          # anything had gone wrong. Building each reduced formula and fitting it
          # directly sidesteps the environment question entirely.
          # Respect marginality, as stats::drop1() does: a main effect that
          # appears inside a higher-order term cannot be dropped on its own.
          # Dropping `age` while keeping `sex:age` leaves a model that is not
          # nested in any meaningful way -- it came back with df = 0 and "not
          # estimable" rather than being skipped.
          deletion   <- .deletionTerms(stats::terms(full_local))

          # strata()/cluster()/frailty() are not covariates and must never enter
          # a single-term-deletion table. Dropping strata() replaces a set of
          # separate baseline hazards with one pooled baseline, which changes the
          # likelihood enormously while contributing no coefficients -- so the
          # row came out as a huge LRT (660.9) on df = 0 with p = NaN, labelled
          # "not estimable (term is aliased)". It is not aliased; it simply is
          # not the kind of term this test applies to.
          if (length(deletion$covariates) == 0) {
            self$results$modelContributionTable$setNote("unavailable", .("No covariates are available for single-term deletion; the model contains only stratification or clustering terms."))
            self$results$modelContributionSummary$setContent(
              paste0("<p>", .("No covariates are available for single-term deletion; the model contains only stratification or clustering terms."), "</p>"))
            return()
          }
          # The special terms must still be carried in every reduced formula --
          # a model stratified on treatment stays stratified when `age` is
          # dropped -- so keep them separately rather than discarding them.
          carry_terms <- deletion$special
          term_labels <- deletion$covariates
          droppable   <- deletion$droppable

          if (length(droppable) == 0) {
            self$results$modelContributionTable$setNote("unavailable", .("No term can be dropped while preserving model hierarchy."))
            self$results$modelContributionSummary$setContent(
              paste0("<p>", .("No term can be dropped while preserving model hierarchy."), "</p>"))
            return()
          }

          skipped <- setdiff(term_labels, droppable)

          term_display <- private$.displayNames(private$.cleandata())
          for (term in droppable) {
            # carry_terms keeps strata()/cluster() in every reduced model, so
            # each LRT compares like with like: the same stratification, one
            # covariate fewer. Omitting them would compare a stratified model
            # against an unstratified one and attribute the whole difference in
            # baseline hazard to the dropped covariate.
            reduced_terms <- c(setdiff(term_labels, term), carry_terms)
            rhs <- if (length(reduced_terms)) paste(reduced_terms, collapse = " + ") else "1"
            lhs <- deparse(full_formula[[2]])

            fit_red <- try(survival::coxph(
              .asSurvivalFormula(paste(lhs, "~", rhs)), data = mydata), silent = TRUE)
            if (inherits(fit_red, "try-error")) next

            red_ll  <- as.numeric(stats::logLik(fit_red))
            lrt     <- 2 * (full_ll - red_ll)
            df_diff <- sum(!is.na(stats::coef(full_local))) - sum(!is.na(stats::coef(fit_red)))
            pval    <- if (df_diff > 0) stats::pchisq(lrt, df_diff, lower.tail = FALSE) else NA_real_

            vals <- list(
              term   = .rocLabel(.displayTerm(term, term_display), note = FALSE),
              df     = df_diff,
              aic    = stats::AIC(fit_red),
              lrt    = lrt,
              pvalue = pval,
              interpretation = if (isTRUE(pval < 0.05)) .("Significant contribution to fit")
                               else if (is.na(pval)) .("Not estimable (term is aliased)")
                               else .("No detected improvement in fit (p >= 0.05)")
            )
            .fillRow(tbl, term, vals)
            .footnoteMissingCells(tbl, term, vals,
              .("Not estimable: dropping this term removes no estimable coefficient (it is aliased)."))
          }

          .blankOpenRows(tbl, "lrt", .("Not estimable"))
          # The explanatory paragraph below appears only with Show Summaries on;
          # the table itself must say what its p-values are.
          if (tbl$rowCount > 0L)
            tbl$setNote("multiplicity",
              .("Each row is a separate likelihood-ratio test for that covariate given all the others; the p-values are not adjusted for multiple comparisons."))

          if (self$options$showSummaries) {
            self$results$modelContributionSummary$setContent(paste0(
              "<p>", .("Each row is a likelihood-ratio test comparing the full model against the model with that single covariate removed (all others retained)."), " ",
              .("A small p-value indicates the covariate significantly improves fit."), " ",
              .fmt(.("An <b>AIC if dropped</b> below the full-model AIC ({aic}) indicates the covariate could be removed without penalising fit."), aic = round(full_aic, 1)), "</p>",
              if (length(skipped))
                paste0("<p>", .fmt(.("Not tested, because each appears inside a higher-order term and dropping it alone would break model hierarchy: <i>{terms}</i>."), terms = htmltools::htmlEscape(paste(.displayTerm(skipped, term_display), collapse = ", "))), " ",
                       .("Remove the interaction first if you want to test the main effect."), "</p>") else ""
            ))
          }
        }, error = function(e) {
          self$results$modelContributionTable$setNote("unavailable", paste0(.("Covariate contribution error"), ": ", .rocLabel(conditionMessage(e))))
          self$results$modelContributionSummary$setContent(paste0(
            "<h4>", .("Covariate contribution error"), "</h4><p>", htmltools::htmlEscape(conditionMessage(e)), "</p>"
          ))
        })
      }



      ,
      # Nomogram ----

      .nomogram = function(cox_model) {

        if (!self$options$showNomogram) {
          return()
        }

        private$.checkpoint()

        # Get cleaned data
        cleaneddata <- private$.cleandata()
        mydata <- cleaneddata$cleanData
        myexplanatory_labelled <- cleaneddata$myexplanatory_labelled
        mycontexpl_labelled <- cleaneddata$mycontexpl_labelled
        mystratvar_labelled <- cleaneddata$mystratvar_labelled

        # Combine variables
        var_names <- c(myexplanatory_labelled, mycontexpl_labelled)

        # Remove stratification variables if needed
        if (self$options$use_stratify && !is.null(self$options$stratvar)) {
          var_names <- var_names[!var_names %in% mystratvar_labelled]
        }

        strata_vars <- if (self$options$use_stratify && !is.null(self$options$stratvar)) mystratvar_labelled else NULL

        # First create datadist object
        # drop = FALSE: with a single predictor `mydata[, var_names]` collapses to
        # a bare vector, datadist() then has no variable name, and the nomogram
        # failed silently inside try() ("variable x does not have limits").
        dd <- rms::datadist(mydata[, var_names, drop = FALSE])

        # Set datadist globally; restore on exit so rms datadist state does not
        # leak into the user's session and affect later rms-based analyses.
        old_datadist <- options(datadist = dd)
        on.exit(options(old_datadist), add = TRUE)

        # Get baseline Cox model (to check for Fine-Gray)
        cox_model <- private$.cox_model()

        # A stratified model has no single nomogram.
        #
        # rms::cph needs rms's own strat(), not survival::strata(), so the fit
        # failed outright -- but even if it fitted, a nomogram converts a total
        # point score into ONE absolute risk, and a stratified model has a
        # different baseline hazard per stratum. There is no single risk scale
        # to print. The previous code silently took the FIRST stratum's baseline
        # survival and labelled it as the model's, which would have given every
        # patient outside that stratum a wrong absolute risk. Refusing is the
        # safe behaviour; the summary panel explains it.
        if (isTRUE(self$options$use_stratify) && length(strata_vars) > 0) {
          strata_disp <- .displayTerm(strata_vars, private$.displayNames(cleaneddata))
          private$.addHtmlMessage(
            "info",
            .("Nomogram not available for a stratified model"),
            sprintf(.("The model is stratified by %s. A nomogram maps a total point score onto a single absolute-risk scale, but a stratified model has a separate baseline hazard for each stratum, so no single scale applies to all patients. Remove the stratification, or enter these variables as ordinary covariates, to obtain a nomogram."),
                    paste(strata_disp, collapse = ", ")))

          # The plot, scoring guide and tables are hidden by `visible:` in the .r.yaml.
          # .calculate_nomogram() explains the refusal in nomogramSummary.
          return(FALSE)
        }

        is_finegray <- !is.null(cox_model$weights) && private$.isCompetingRisk()

        interaction_terms_nom <- character(0)
        interact_list <- list()
        if (length(self$options$interactions) > 0) {
          .mapped_nom <- .expandHierarchicalInteractions(cleaneddata$interactions)$terms
          interaction_terms_nom <- .interactionTermsForFormula(.mapped_nom)
          for (.it in .mapped_nom) {
            .cont_in_it <- intersect(.it, mycontexpl_labelled)
            if (length(.cont_in_it) >= 2) {
              for (.cv in .cont_in_it[-1]) {
                interact_list[[.cv]] <- unique(signif(
                  stats::quantile(mydata[[.cv]], c(0.25, 0.5, 0.75), na.rm = TRUE), 3
                ))
              }
            }
          }
        }

        base_formula <- .buildSurvivalFormula(
          time_var = "mytime",
          outcome_var = "myoutcome",
          predictors = var_names,
          survival_type = "standard",
          strata_vars = strata_vars,
          interaction_terms = interaction_terms_nom
        )

        # Fit the model using rms::cph
        if (is_finegray) {
             # Re-create Fine-Gray data (bind strata for --vanilla / jamovi)
             fg_formula_obj <- base_formula
             fg_env_nom <- new.env(parent = environment(base_formula))
             fg_env_nom$strata <- survival::strata
             environment(fg_formula_obj) <- fg_env_nom
             fg_data <- survival::finegray(fg_formula_obj, data = mydata, etype = "Event")
             
             # Keep the patient-level datadist (dd, set above from mydata[, var_names]):
             # computing datadist on expanded fg_data pseudo-rows weights competing-event
             # patients by how many later risk sets they appear in, biasing covariate
             # medians, quantiles, and axis limits.
             
             # Update formula for Fine-Gray structure
             # Note: cph uses its own formula parsing, variables must be in data
             fg_cph_formula <- update(fg_formula_obj, survival::Surv(fgstart, fgstop, fgstatus) ~ .)
             
             f <- .quietly(rms::cph(formula = fg_cph_formula,
                          data = fg_data,
                          weights = fgwt,  # Use Fine-Gray weights
                          x = TRUE,
                          y = TRUE,
                          surv = TRUE))
        } else {
             # Standard Cox
             # Create formula and fit model using consolidated function
             coxformula <- base_formula
             
             f <- .quietly(rms::cph(formula = coxformula,
                          data = mydata,
                          x = TRUE,
                          y = TRUE,
                          surv = TRUE))
        }

        # Get prediction timepoints
        pred_tokens <- trimws(unlist(strsplit(self$options$cutp, ",")))
        pred_times <- suppressWarnings(as.numeric(pred_tokens))
        max_followup <- max(mydata$mytime, na.rm = TRUE)
        usable_pred <- is.finite(pred_times) & pred_times > 0
        beyond_pred <- usable_pred & pred_times > max_followup
        if (any(!usable_pred)) {
          private$.addHtmlMessage(
            "warning",
            .("Invalid nomogram timepoints ignored"),
            .("Nomogram timepoints must be numeric and greater than zero. Invalid entries were ignored."))
        }
        if (any(beyond_pred)) {
          private$.addHtmlMessage(
            "info",
            .("Nomogram timepoints beyond follow-up not used"),
            .fmt(.("Timepoint(s) {dropped} lie beyond the observed maximum follow-up ({max} {unit}) and were not used."),
                 dropped = paste(pred_times[beyond_pred], collapse = ", "),
                 max = sprintf("%.2f", max_followup), unit = .timeUnitWord(self$options$timetypeoutput)))
        }
        valid_pred <- usable_pred & !beyond_pred
        pred_times <- sort(unique(pred_times[valid_pred]))
        if (length(pred_times) == 0) {
          pred_times <- stats::median(mydata$mytime[mydata$mytime > 0], na.rm = TRUE)
          pred_times <- signif(pred_times, 3)
          private$.addHtmlMessage(
            "info",
            .("Nomogram timepoint selected from follow-up"),
            sprintf(.("No requested timepoint was estimable; the nomogram uses the median observed follow-up (%.2f %s)."),
                    pred_times, .timeUnitWord(self$options$timetypeoutput)))
        }

        # Add checkpoint before creating nomogram
        private$.checkpoint()

        # Create nomogram (silent: degenerate models are handled below via the
        # try-error check, so the raw error should not print to the console)
        nom <- try({
          # Use survfit on the cph object f which handles weights
          base_surv <- survival::survfit(f)
          # One risk axis per requested timepoint (the option promises
          # "timepoints", plural; only the first used to be drawn).
          s0 <- vapply(pred_times, function(tp) {
            v <- summary(base_surv, times = tp)$surv
            if (length(v) >= 1) v[1] else NA_real_
          }, numeric(1))
          keep <- is.finite(s0) & s0 > 0 & s0 < 1
          if (!any(keep)) stop(.("no estimable baseline survival at the requested timepoints"))
          pred_times <- pred_times[keep]; s0 <- s0[keep]
          mean_lp <- mean(f$linear.predictors)
          lp_patient <- f$linear.predictors
          lp_c <- lp_patient - mean_lp

          # Label each risk axis only where the model can actually reach. A
          # fixed 0.1..0.9 grid left rms nothing to place when the predicted
          # risk spans a narrow band (one weak predictor), and plot.nomogram
          # then failed with "no locations are finite" at render time.
          risk_funs <- lapply(seq_along(pred_times), function(i) {
            s <- s0[i]; force(s)
            function(lp) 1 - s^exp(lp - mean_lp)
          })
          risk_ats <- lapply(seq_along(pred_times), function(i) {
            span <- stats::quantile(1 - s0[i]^exp(lp_c), c(0.02, 0.98), na.rm = TRUE)
            at <- seq(0.1, 0.9, by = 0.1)
            at <- at[at > span[1] & at < span[2]]
            if (length(at) < 2) at <- unique(signif(seq(span[1], span[2], length.out = 5), 2))
            at
          })
          private$.nom_times <- pred_times

          nom_args <- list(
            f,
            fun = risk_funs,
            funlabel = .pasteT(.("Predicted {predTimes} {v1} risk"), predTimes = pred_times, v1 = private$.timeUnitLabel()),
            fun.at = risk_ats
          )
          if (length(interact_list) > 0) {
            nom_args$interact <- interact_list
          }
          .quietly(do.call(rms::nomogram, nom_args))
        }, silent = TRUE)


        # private$.nom_object <- nom

        # Store results
        if (!inherits(nom, "try-error")) {
          # rms titles each axis with the cleaned column name, and an interaction
          # axis as "var (other=value)"; show the user's names. Exact matches on the
          # model's own predictors only: another dataset column cleaned to "lp" or
          # "Points" would otherwise rename rms's scale axes and break their detection.
          display <- private$.displayNames(cleaneddata)
          relabel <- function(x) {
            d <- if (!is.null(display) && x %in% intersect(names(display), var_names)) display[[x]] else NA_character_
            if (is.na(d) || !nzchar(d)) x else d
          }
          ia <- regmatches(names(nom), regexec("^(.+) \\((.+)=(.*)\\)$", names(nom)))
          names(nom) <- vapply(seq_along(nom), function(i) {
            p <- ia[[i]]
            if (length(p) == 4) paste0(relabel(p[2]), " (", relabel(p[3]), "=", p[4], ")")
            else relabel(names(nom)[i])
          }, character(1))
          private$.nom_object <- nom

          # Create the nomogram points table
          html_display <- private$.create_nomogram_display(nom)

          self$results$nomogram_display$setContent(html_display)

          } else {
            nom_reason <- conditionMessage(attr(nom, "condition"))
            self$results$nomogramPoints$setNote("unavailable", .fmt(
              .("Nomogram calculation error: {message}"), message = .rocLabel(nom_reason)))
            private$.addHtmlMessage("warning", .("Nomogram unavailable"), nom_reason)
          }



        }



      ,
      # Plotting function
      .plot_nomogram = function(image, ggtheme, theme, ...) {
        withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
        oldpar <- graphics::par(no.readonly = TRUE)
        on.exit(graphics::par(oldpar), add = TRUE)

        # jamovi re-renders images on resize and on .omv reopen without calling
        # .run(), so the nomogram built there can be gone. Rebuild it the same
        # way .run() does instead of returning a blank image.
        if (is.null(private$.nom_object) && isTRUE(self$options$showNomogram) &&
            private$.validateSurvivalInputs()$valid) {
          cm <- tryCatch(private$.cox_model(), error = function(e) NULL)
          if (!is.null(cm)) try(private$.nomogram(cm), silent = TRUE)
        }

        if (is.null(private$.nom_object)) {
          return(FALSE)
        }

        par(mar = c(4, 4, 2, 2))
        drawn <- tryCatch({ plot(private$.nom_object); TRUE }, error = function(e) e)
        if (inherits(drawn, "error")) {
          # Say why instead of surfacing a raw R error in the image frame.
          graphics::plot.new()
          graphics::text(0.5, 0.5, cex = 0.9,
                         paste0(.("The nomogram could not be drawn:"), "\n", conditionMessage(drawn)))
        }
        return(TRUE)
      }


      ,

      .create_nomogram_display = function(nom) {
        if(is.null(private$.nom_object)) {
          return(FALSE)
        }

        # Per-variable points and points-to-risk
        # values are rows of nomogramPoints / nomogramRisk, read from the nomogram object the way
        # rms:::print.nomogram reads it; printed text is never parsed or shown
        cell <- private$.nomogramCell
        pointsTable <- self$results$nomogramPoints
        riskTable <- self$results$nomogramRisk
        .deleteTableRows(riskTable)
        scales <- which(names(nom) %in% c("total.points", "lp", "abbrev"))
        first_scale <- if (length(scales) > 0) min(scales) else length(nom) + 1L
        for (i in setdiff(seq_along(nom), scales)) {
          axis <- nom[[i]]
          if (i < first_scale) {
            values <- cell(base::format(axis[[1]]))
            for (j in seq_along(axis$points))
              # rows-in-run: nomogramPoints the values shown on the scale of a numeric variable
              .fillRow(pointsTable, private$.nomogramKey(cell(names(nom)[i]), values[j]), list(
                variable = cell(names(nom)[i]), value = values[j], points = unname(axis$points[j])))
          } else {
            # rows-in-run: nomogramRisk the risks marked on an axis follow from the fitted model
            for (j in seq_along(axis$x))
              riskTable$addRow(rowKey = paste(i, j), values = list(
                axis = cell(names(nom)[i]), points = axis$x[j], risk = axis$x.real[j]))
          }
        }

        .blankOpenRows(pointsTable, "points", .("No patients remain in this group after exclusions."))

        tech_details <- c()
        if (!is.null(nom$lp)) {
          per_unit <- diff(range(nom$lp$x)) / diff(range(nom$lp$x.real))
          tech_details <- c(
            .fmt(.("Points per unit of linear predictor: {value}"), value = base::format(per_unit)),
            .fmt(.("Linear predictor units per point: {value}"), value = base::format(1 / per_unit)))
        }
        if (length(self$options$interactions) > 0) {
          int_str <- paste(vapply(self$options$interactions, function(x) paste(x, collapse = " * "), character(1)), collapse = ", ")
          tech_details <- c(tech_details, .fmt(.("Interactions in model: {terms}"), terms = int_str))
        }

        # Create HTML content
        html_content <- paste0('
    <style>
        .nomogram-container {
            font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif;
            max-width: 800px;
            box-sizing: border-box;
            overflow-wrap: anywhere;
            margin: 20px auto;
            padding: 20px;
            background-color: rgba(255, 255, 255, 0.06); color: inherit;
            box-shadow: 0 2px 4px rgba(0,0,0,0.1);
            border-radius: 8px;
        }
        .tech-details {
            font-family: "Roboto Mono", monospace;
            background-color: rgba(138, 155, 172, 0.06); color: inherit;
            padding: 15px;
            border-radius: 4px;
            margin: 15px 0;
        }
        .instructions {
            background-color: rgba(33, 159, 43, 0.1); color: inherit;
            padding: 20px;
            margin: 20px 0;
            border-radius: 8px;
        }
        .notes {
            background-color: rgba(255, 237, 33, 0.11); color: inherit;
            padding: 15px;
            margin-top: 20px;
            border-radius: 4px;
        }
    </style>
    <div class="nomogram-container">
        <h2>', .("Nomogram Scoring Guide"), '</h2>

        <div class="tech-details">
            ', paste(htmltools::htmlEscape(tech_details), collapse="<br>"), '
        </div>

        <div class="instructions">
            <h3>', .("How to Use This Nomogram:"), '</h3>
            <ol>
                <li>', .("For each variable below, find your patient's value"), '</li>
                <li>', .("Read across to the Points scale to determine points for that variable"), '</li>
                <li>', .("Add up total points from all variables"), '</li>
                <li>', .("Use total points to find the predicted risk in the Risk Prediction section"), '</li>
            </ol>
        </div>

')

        html_content <- paste0(html_content, '
        <div class="notes">
            <h3>', .("Important Notes:"), '</h3>
            <ul>
                <li>', .("For continuous variables, interpolate between the given values"), '</li>
                <li>', .("For categorical variables, use the exact points shown"), '</li>
                <li>', .("The predicted risk is based on the total points from all variables"), '</li>
                <li>', .("Risk predictions are estimates and should be used in conjunction with clinical judgment"), '</li>
            </ul>
        </div>
    </div>')

        return(html_content)
      }


      # cindexValidation has a fixed
      # row set, so .init() scaffolds the rows and .run() fills them with setRow()
      ,
      .cindexValidationLabels = function() {
        c(apparent = .("Apparent C-index"),
          optimism = .("Optimism (bootstrap)"),
          corrected = .("Optimism-corrected C-index"))
      }

      # Blank the value cells of the scaffolded rows. Called by .startResults():
      # on reload jamovi copies the previous run's cells into every row with the
      # same key unless a changed option is in this table's clearWith, so a run
      # that ends early (multievent without any level assigned) would otherwise
      # keep the old C-index values. Only rows .init() laid down are touched;
      # setRow() on a missing rowKey errors.
      ,
      .blankCIndexValidationRows = function() {
        tbl <- self$results$cindexValidation
        present <- unlist(tbl$rowKeys, use.names = FALSE)
        for (key in intersect(names(private$.cindexValidationLabels()), present))
          tbl$setRow(rowKey = key, values = list(value = NA, detail = NA))
      }

      # Bootstrap optimism-corrected Harrell's C-index (discrimination). Delegates
      # the numeric work to the pure .multisurvivalOptimismCIndex() helper in
      # R/multisurvival-metrics.R. Skipped for competing-risks (Fine-Gray)
      # models, where a naive bootstrap of the weighted expanded data is not a
      # standard optimism correction.
      ,
      .calculateOptimismCIndex = function() {
        if (!isTRUE(self$options$ci_optimism)) return()

        tbl <- self$results$cindexValidation
        # The apparent/optimism/corrected rows are scaffolded in .init() and
        # blanked by .startResults() (.blankCIndexValidationRows()), so a
        # competing-risks, failed or early-returning run shows no old numbers.

        is_cr <- private$.isCompetingRisk()
        if (is_cr) {
          tbl$setNote("cr", .("Optimism-corrected C-index is not computed for competing-risks (Fine-Gray) models."))
          return()
        }

        cox_model <- private$.cox_model()
        if (is.null(cox_model)) return()

        res <- tryCatch({
          cleaneddata <- private$.cleandata()
          mydata <- cleaneddata$cleanData
          status <- .eventIndicator(mydata$myoutcome)
          B <- self$options$ci_optimism_boot
          if (is.null(B) || is.na(B)) B <- 150L
          seed <- self$options$seed
          if (is.null(seed) || is.na(seed)) seed <- 1234L
          .multisurvivalOptimismCIndex(cox_model, mydata, status, B = B, seed = seed)
        }, error = function(e) NULL)

        if (is.null(res)) {
          tbl$setNote("na", .("Optimism-corrected C-index could not be computed (too few events or unstable bootstrap fits)."))
          return()
        }

        tbl$setNote("seed", .fmt(.("Random seed: {seed}"),
          seed = if (is.null(self$options$seed) || is.na(self$options$seed)) 1234L else self$options$seed))
        tbl$setRow(rowKey = "apparent", values = list(
          value = res$apparent,
          detail = .("In-sample (optimistic)")
        ))
        tbl$setRow(rowKey = "optimism", values = list(
          value = res$optimism,
          detail = .fmt(.("Mean over {b} of {total} resamples"), b = res$n_boot, total = res$B)
        ))
        if (res$n_excluded > 0)
          tbl$setNote("excluded", paste0(.fmt(
            .("{k} of {total} bootstrap resamples were excluded because the Cox refit failed or gave a non-estimable coefficient or concordance (for example, a factor level absent from the resample). Resamples whose refit only warned (such as monotone likelihood) are included."),
            k = res$n_excluded, total = res$B),
            # Above ~10% the kept resamples are no longer a random sample (typically
            # only those containing a rare level's patients), so the correction is biased.
            if (res$n_excluded > 0.1 * res$B) paste0(" ", .("Because more than 10% of resamples were excluded, the remaining ones are not a random sample and the corrected C-index may be biased; collapse sparse factor levels and rerun.")) else ""))
        tbl$setRow(rowKey = "corrected", values = list(
          value = res$corrected,
          detail = .("Bias-corrected estimate")
        ))
        tbl$setNote(
          "method",
          .("Harrell's bootstrap optimism correction; corrected C = apparent C minus mean bootstrap optimism.")
        )
      }


      # coxph Proportional Hazards Assumption  ----
      ,
      # Refit a Cox model so that riskRegression can score it.
      #
      # riskRegression re-evaluates the model's terms when it predicts, and it
      # does so in the environment of the model's FORMULA. .asSurvivalFormula()
      # leaves that environment pointing at the frame it was built in, which no
      # longer holds the analysis data -- so a model containing strata(stage)
      # failed with a bare "object 'stage' not found" that surfaced to the
      # clinician as a raw R error. Binding the data into the formula's
      # environment makes every later lookup resolve. Same class of defect as
      # the one that used to stop cox.zph re-finding its data.
      .coxRefitForScore = function(cox_model, mydata) {
        fml <- stats::formula(cox_model)
        need <- all.vars(fml)
        miss <- setdiff(need, names(mydata))
        if (length(miss) > 0) return(structure(list(missing = miss),
                                               class = "multisurvival_refit_error"))
        # Drop factor levels that no longer occur.
        #
        # Rows are removed upstream (listwise deletion on the covariates), but
        # the factor columns keep their original level sets. coxph silently
        # ignores an empty stratum while riskRegression's predictCox compares
        # the level sets and rejects the mismatch with "New data has a strata
        # not found in the original model". Dropping the empty levels first
        # makes the fitted model and the prediction data agree.
        for (v in intersect(need, names(mydata)))
          if (is.factor(mydata[[v]])) mydata[[v]] <- droplevels(mydata[[v]])

        environment(fml) <- list2env(as.list(mydata), parent = environment(fml))
        list(fit = survival::coxph(fml, data = mydata, x = TRUE, y = TRUE),
             data = mydata)
      }
      ,
      .cox_ph = function(cox_model) {
        # cleaneddata <- private$.cleandata()
        #
        # name1time <- cleaneddata$name1time
        # name2outcome <- cleaneddata$name2outcome
        # name3contexpl <- cleaneddata$name3contexpl
        # name3expl <- cleaneddata$name3expl
        # adjexplanatory_name <- cleaneddata$adjexplanatory_name
        #
        # mydata <- cleanData <- cleaneddata$cleanData
        #
        # mytime_labelled <- cleaneddata$mytime_labelled
        # myoutcome_labelled <- cleaneddata$myoutcome_labelled
        # mydxdate_labelled <- cleaneddata$mydxdate_labelled
        # myfudate_labelled <- cleaneddata$myfudate_labelled
        # myexplanatory_labelled <- cleaneddata$myexplanatory_labelled
        # mycontexpl_labelled <- cleaneddata$mycontexpl_labelled
        # adjexplanatory_labelled <- cleaneddata$adjexplanatory_labelled
        #
        #
        # cox_model <- private$.cox_model()

        private$.checkpoint()

        zph <- tryCatch(
          survival::cox.zph(cox_model),
          error = function(e) {
            structure(list(error = e$message), class = "multisurvival_ph_error")
          }
        )



        # The cox.zph result is rendered as a proper jamovi table rather than a
        # console dump. The Preformatted element is kept for the failure case
        # only; .clearUnavailableModelOutputs() has hidden it for this run.
        # hidden-result: cox_ph holds only the message of a failed test, known after the calculation
        phTable <- self$results$cox_phTable
        if (private$.isCompetingRisk())
          phTable$setTitle(.("Proportional Subdistribution Hazards Assumption"))

        if (inherits(zph, "multisurvival_ph_error")) {
          self$results$cox_ph$setVisible(TRUE)
          self$results$cox_ph$setContent(paste0(
            .("Unable to compute proportional hazards diagnostics (cox.zph):"), "\n",
            zph$error
          ))
        } else {
          zph_table <- zph$table

          if (!is.null(zph_table) && nrow(zph_table) > 0) {
            display <- private$.displayNames(private$.cleandata())
            violating <- .fillCoxZphTable(phTable, zph, display)
            # ggcoxzph takes its axis labels directly from the residual matrix.
            if (!is.null(colnames(zph$y)))
              colnames(zph$y) <- .displayTerm(colnames(zph$y), display)
            if (length(violating) > 0) {
              phTable$setNote("ph", paste0(
                .fmt(.("The proportional hazards assumption appears to be violated for: {terms}. Consider using these as stratification variables instead of covariates."),
                     terms = paste(.rocLabel(violating, note = TRUE), collapse = ", ")), "\n\n",
                .("A non-significant test is <i>no evidence of a violation</i>, which is not the same as confirming the assumption holds.")))
            } else {
              phTable$setNote("ph",
                .("A non-significant test is <i>no evidence of a violation</i>, which is not the same as confirming proportional hazards holds. GLOBAL is the joint test across all terms."))
            }
          }
        }



        # Always set state so the renderer can show a diagnostic message if needed
        # (returning FALSE from an Image render function yields a blank image in jamovi).
        image8 <- self$results$plot8
        # state-payload: survminer::ggcoxzph() needs the cox.zph itself, and the residual matrix
        # it carries IS what the plot draws - extracting x/y/table/transform saves only 20%
        # (measured with length(serialize(x, NULL)): 465 KB vs 372 KB at n = 20,000, 5.4 KB vs
        # 4.3 KB at n = 200). Unlike a coxph fit, a cox.zph carries no model frame or call.
        image8$setState(zph)

      }



      # hr_plot ----
      ,
      .plot = function(image, ggtheme, theme, ...) {
        withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
        if (!self$options$hr) {
          return(FALSE)
        }

        if (!(self$options$sty == "t1")) {
          return(FALSE)
        }
        if (!private$.validateSurvivalInputs()$valid) return(FALSE)

        # State holds only the competing-risk flag; data comes from self$data
        # (requiresData: true), not from a copy serialised into the .omv.
        plotData <- private$.cleandata()
        if (is.null(plotData$cleanData)) return(FALSE)

        name1time <- plotData$name1time
        name2outcome <- plotData$name2outcome
        name3contexpl <- plotData$name3contexpl
        name3expl <- plotData$name3expl

        mydata <- cleanData <- plotData$cleanData

        mytime_labelled <- plotData$mytime_labelled
        myoutcome_labelled <- plotData$myoutcome_labelled
        mydxdate_labelled <- plotData$mydxdate_labelled
        myfudate_labelled <- plotData$myfudate_labelled
        myexplanatory_labelled <- plotData$myexplanatory_labelled
        mycontexpl_labelled <- plotData$mycontexpl_labelled
        mystratvar_labelled <- plotData$mystratvar_labelled

        # Debug output disabled



        ### prepare formula ----

        myexplanatory <- NULL
        if (!is.null(self$options$explanatory)) {
          myexplanatory <- as.vector(myexplanatory_labelled)
        }

        mycontexpl <- NULL
        if (!is.null(self$options$contexpl)) {
          mycontexpl <- as.vector(mycontexpl_labelled)
        }

        formula2 <- c(myexplanatory, mycontexpl)


        # Remove stratification variables from the finalfit output
        if (self$options$use_stratify && !is.null(self$options$stratvar)) {
          # Remove stratified variables from the display
          formula2 <- formula2[!formula2 %in% mystratvar_labelled]
        }

        # append interaction terms so the HR forest plot shows them
        if (length(self$options$interactions) > 0) {
          formula2 <- c(
            formula2,
            .interactionTermsForFinalfit(plotData$interactions)
          )
        }



        myformula <-
          paste0('Surv( ', .escapeVariableNames("mytime"), ', ', .escapeVariableNames("myoutcome"), ' )')


        # hr_plot ----
        # https://finalfit.org/reference/hr_plot.html

        # Same memoised fit as the tables (.cox_model() fits once per run).
        cox_model <- private$.cox_model()

        if (length(formula2) == 0 || is.null(cox_model)) {
          grid::grid.newpage()
          grid::grid.text(.("Hazard ratio plot requires at least one explanatory variable and a fitted Cox model."), 0.5, 0.5)
          return(TRUE)
        }

        # Competing risks: the shared model is Fine-Gray, so its estimates are
        # SUBdistribution hazard ratios. Drawing them on an axis labelled
        # "HR, 95% CI" beside a report whose main table is suppressed for exactly
        # this reason (see .final_fit2) would reintroduce the two-estimands-in-one
        # -report problem from a different direction.
        if (private$.isCompetingRisk(plotData)) {
          grid::grid.newpage()
          grid::grid.text(
            .("Hazard-ratio forest plot is not shown for competing risks.\nThe model is Fine-Gray, whose estimates are subdistribution\nhazard ratios and must not be read as ordinary hazard ratios."),
            x = 0.05, y = 0.95, just = c("left", "top"),
            gp = grid::gpar(fontsize = 11))
          return(TRUE)
        }

        if (private$.useCoefficientForest(cox_model)) {
          print(private$.interactionForestPlot(cox_model, plotData, ggtheme, theme))
          return(TRUE)
        }

        # Build the descriptive column ourselves so that cont_cut = 0 applies.
        #
        # hr_plot() has no cont_cut argument and does NOT forward its `...` to
        # summary_factorlist -- it calls summary_factorlist(.data, dependent,
        # explanatory, fit_id = TRUE) with finalfit's default cont_cut = 5, which
        # silently splits any numeric predictor having fewer than 5 distinct
        # values into factor levels. The two Cox tables were pinned to
        # cont_cut = 0 for precisely this reason, so leaving the plot on the
        # default let it describe a variable as categorical while both tables
        # described it as continuous. Falls back to hr_plot's own default if
        # this fails, rather than losing the plot entirely.
        hr_factorlist <- tryCatch(
          finalfit::summary_factorlist(mydata, myformula, formula2,
                                       cont_cut = 0, fit_id = TRUE),
          error = function(e) NULL)

        plot <- tryCatch({
          .quietly(finalfit::hr_plot(
            .data = mydata,
            dependent = myformula,
            explanatory = formula2,
            # Reuse the ALREADY-FITTED model. Left NULL, hr_plot runs
            # `coxphmulti(.data, dependent, explanatory)` internally -- a third
            # fit of the same data, on top of .cox_model() and the finalfit
            # table. That refit is built from raw columns, so it silently loses
            # stratification: a stratified analysis drew its forest plot from an
            # UNSTRATIFIED model, which is the defect that opened this whole
            # review (MS-03), reappearing in the plot layer.
            coxfit = cox_model,
            factorlist = hr_factorlist,
            dependent_label = "Survival",
            table_text_size = 4,
            title_text_size = 14,
            plot_opts = list(
              ggplot2::xlab("HR, 95% CI"),
              ggplot2::theme(axis.title =
                               ggplot2::element_text(size = 12))
            )
          ))
        }, error = function(e) {
          grid::grid.newpage()
          grid::grid.text(
            .pasteT(.("Unable to draw hazard ratio plot: {message}"), message = e$message),
            x = 0.05, y = 0.95, just = c("left", "top"),
            gp = grid::gpar(fontsize = 11)
          )
          return(NULL)
        })


        # print plot ----

        if (!is.null(plot)) {
          .quietly(print(plot))
          TRUE
        } else {
          TRUE
        }

      }



      # Forest plot ----
      ,
      .plot3 = function(image3, ggtheme, theme, ...) {
        withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
        if (!self$options$hr) {
          return(FALSE)
        }

        if (!(self$options$sty == "t3")) {
          return(FALSE)
        }
        if (!private$.validateSurvivalInputs()$valid) return(FALSE)

        # State holds only the competing-risk flag; data comes from self$data
        # (requiresData: true), not from a copy serialised into the .omv.
        plotData <- private$.cleandata()
        if (is.null(plotData$cleanData)) return(FALSE)

        name1time <- plotData$name1time
        name2outcome <- plotData$name2outcome
        name3contexpl <- plotData$name3contexpl
        name3expl <- plotData$name3expl

        mydata <- cleanData <- plotData$cleanData

        mytime_labelled <- plotData$mytime_labelled
        myoutcome_labelled <- plotData$myoutcome_labelled
        mydxdate_labelled <- plotData$mydxdate_labelled
        myfudate_labelled <- plotData$myfudate_labelled
        myexplanatory_labelled <- plotData$myexplanatory_labelled
        mycontexpl_labelled <- plotData$mycontexpl_labelled
        mystratvar_labelled <- plotData$mystratvar_labelled


        ### prepare formula ----

        myexplanatory <- NULL
        if (!is.null(self$options$explanatory)) {
          myexplanatory <- as.vector(myexplanatory_labelled)
        }

        mycontexpl <- NULL
        if (!is.null(self$options$contexpl)) {
          mycontexpl <- as.vector(mycontexpl_labelled)
        }

        formula2 <- c(myexplanatory, mycontexpl)


        # Remove stratification variables from the finalfit output
        if (self$options$use_stratify && !is.null(self$options$stratvar)) {
          # Remove stratified variables from the display
          formula2 <- formula2[!formula2 %in% mystratvar_labelled]
        }


        # ggforest ----

        # Same memoised fit as the tables (.cox_model() fits once per run).
        cox_model <- private$.cox_model()

        if (is.null(cox_model)) {
          grid::grid.newpage()
          grid::grid.text(
            .("Forest plot unavailable: Cox model could not be estimated."),
            x = 0.05, y = 0.95, just = c("left", "top"),
            gp = grid::gpar(fontsize = 11)
          )
          return(TRUE)
        }

        # Check if it is a Fine-Gray model
        is_finegray <- !is.null(cox_model$weights) && private$.isCompetingRisk(plotData)

        if (is_finegray) {
          grid::grid.newpage()
          grid::grid.text(
            .("Forest plot is not shown for competing risks.\nThe fitted effects are Fine-Gray subdistribution hazard ratios;\nuse the adjusted cumulative-incidence output for probability-scale interpretation."),
            x = 0.05, y = 0.95, just = c("left", "top"),
            gp = grid::gpar(fontsize = 11))
          return(TRUE)
        }
        
        if (private$.useCoefficientForest(cox_model)) {
          print(private$.interactionForestPlot(cox_model, plotData, ggtheme, theme))
          return(TRUE)
        }

        plot3 <- tryCatch({
          if (any(grepl("strata(", attr(stats::terms(cox_model), "term.labels"), fixed = TRUE)))
            stop(.("the survminer style cannot draw a stratified model; choose the finalfit plot style"), call. = FALSE)
          .quietly(survminer::ggforest(model = cox_model, data = mydata))
        }, error = function(e) {
          grid::grid.newpage()
          grid::grid.text(
            .pasteT(.("Forest plot not available: {message}"), message = e$message),
            x = 0.05, y = 0.95, just = c("left", "top"),
            gp = grid::gpar(fontsize = 11)
          )
          return(NULL)
        })


        # print plot ----

        if (!is.null(plot3)) {
            .quietly(print(plot3))
            TRUE
        } else {
            TRUE
        }

      }


      # cox.zph plot8 ----
      ,
      .plot8 = function(image8, ggtheme, theme, ...) {
        if (!self$options$ph_cox)
          return(FALSE)

        zph_state <- image8$state

        if (is.null(zph_state)) {
          grid::grid.newpage()
          grid::grid.text(
            .("PH plot is unavailable because diagnostics were not computed. Re-run the analysis."),
            x = 0.05, y = 0.95, just = c("left", "top"),
            gp = grid::gpar(fontsize = 11)
          )
          return(TRUE)
        }

        zph <- zph_state
        if (inherits(zph_state, "multisurvival_ph_error")) {
          grid::grid.newpage()
          grid::grid.text(
            .fmt(.("Unable to compute PH diagnostics (cox.zph): {error}"), error = zph_state$error),
            x = 0.05, y = 0.95, just = c("left", "top"),
            gp = grid::gpar(fontsize = 11)
          )
          return(TRUE)
        }

        # Check if there are variables to plot
        if (is.null(zph$y)) {
          grid::grid.newpage()
          grid::grid.text(
            .("PH plot is unavailable (the cox.zph object has no plottable residuals)."),
            x = 0.05, y = 0.95, just = c("left", "top"),
            gp = grid::gpar(fontsize = 11)
          )
          return(TRUE)
        }

        # Create plot using survminer
        plot8 <- tryCatch(
          .quietly(survminer::ggcoxzph(zph)),
          error = function(e) {
            grid::grid.newpage()
            grid::grid.text(
              .fmt(.("Unable to draw the PH plot (ggcoxzph): {error}"), error = conditionMessage(e)),
              x = 0.05, y = 0.95, just = c("left", "top"),
              gp = grid::gpar(fontsize = 11)
            )
            NULL
          }
        )

        if (!is.null(plot8)) {
          .quietly(print(plot8))
        }

        TRUE

      }


      # Kaplan-Meier ----
      ,


      .plotKM = function(imageKM, ggtheme, theme, ...) {
        # render-route: data - the curve is rebuilt from the dataset (requiresData); the state is a
        #   flag list with no patient rows
        if (!private$.validateSurvivalInputs()$valid) return(FALSE)

        # Kaplan-Meier is not an absolute-risk estimator in the presence of a
        # competing terminal event. Direct users to the Fine-Gray/Aalen-Johansen
        # outputs instead of letting a standard survival plot silently censor
        # competing events.
        if (private$.isCompetingRisk(imageKM$state)) {
          grid::grid.newpage()
          grid::grid.text(
            paste0(.("Kaplan-Meier is not shown for competing-risk outcomes."), "\n",
                   .("Use the adjusted cumulative-incidence or risk-group cumulative-incidence plot; those account for competing events.")),
            x = 0.05, y = 0.95, just = c("left", "top"),
            gp = grid::gpar(fontsize = 11))
          return(TRUE)
        }

        # Check conditions and show message if not met
        if (length(self$options$explanatory) > 2) {
          text_warning <- paste0(.("Kaplan-Meier plot accepts one or two categorical explanatory variables."), "\n", .("You have selected more than two variables."))
          # grid::grid.newpage()
          # grid::grid.text(text_warning, 0.5, 0.5)


        # Create a new page
        grid::grid.newpage()

        # Create a viewport with margins for better readability
        vp <- grid::viewport(
          width = 0.9,    # Wider viewport for left-aligned text
          height = 0.9,   # Keep reasonable margins
          x = 0.5,        # Center the viewport
          y = 0.5         # Center the viewport
        )
        grid::pushViewport(vp)

        # Add the text with left alignment
        grid::grid.text(
          text_warning,
          x = 0.05,           # Move text to the left (5% margin)
          y = 0.95,           # Start from top (5% margin)
          just = c("left", "top"),  # Left align and top justify
          gp = grid::gpar(
            fontsize = 11,        # Maintain readable size
            fontface = "plain",   # Regular font
            lineheight = 1.3      # Slightly increased line spacing for readability
          )
        )

        # Reset viewport
        grid::popViewport()

          return(TRUE)
        }



        if (length(self$options$contexpl) > 0) {
          text_warning <- .("Kaplan-Meier plot cannot be created with continuous explanatory variables. Please select only categorical variables.")
          grid::grid.newpage()
          grid::grid.text(text_warning, 0.5, 0.5)
          return(TRUE)
        }

        if (length(self$options$explanatory) < 1) {
          text_warning <- .("Please select one or two categorical explanatory variables to create the Kaplan-Meier plot.")
          grid::grid.newpage()
          grid::grid.text(text_warning, 0.5, 0.5)
          return(TRUE)
        }


        # if (length(self$options$explanatory) > 2)
        #     jmvcore::reject("Kaplan-Meier function allows maximum of 2 explanatory variables")
        #
        # if (!is.null(self$options$contexpl))
        #     jmvcore::reject("Kaplan-Meier function does not use continuous explanatory variables.")



        # State holds only the competing-risk flag; data comes from self$data
        # (requiresData: true), not from a copy serialised into the .omv.
        plotData <- private$.cleandata()
        if (is.null(plotData$cleanData)) return(FALSE)

        name1time <- plotData$name1time
        name2outcome <- plotData$name2outcome
        name3contexpl <- plotData$name3contexpl
        name3expl <- plotData$name3expl

        mydata <- cleanData <- plotData$cleanData

        mytime_labelled <- plotData$mytime_labelled
        myoutcome_labelled <- plotData$myoutcome_labelled
        mydxdate_labelled <- plotData$mydxdate_labelled
        myfudate_labelled <- plotData$myfudate_labelled
        myexplanatory_labelled <- plotData$myexplanatory_labelled
        mycontexpl_labelled <- plotData$mycontexpl_labelled


        ### prepare formula ----

        myexplanatory <- NULL
        if (!is.null(self$options$explanatory)) {
          myexplanatory <- as.vector(myexplanatory_labelled)
        }


        # myformula <-
        #     paste("survival::Surv(mytime, myoutcome) ~ ",
        #           paste(myexplanatory, collapse = " + "))
        #
        #
        # myformula <- .asSurvivalFormula(myformula)
        #


        thefactor <- jmvcore::constructFormula(terms = myexplanatory)


        title2 <- paste(.displayTerm(myexplanatory, private$.displayNames(plotData)), collapse = " + ")

        plotKM <- .quietly(mydata %>%
          finalfit::surv_plot(
            .data = .,
            dependent = paste0('survival::Surv(', .escapeVariableNames("mytime"), ', ', .escapeVariableNames("myoutcome"), ')'),
            explanatory = thefactor,
            xlab = private$.timeAxisLabel(),
            pval = self$options$pplot,
            pval.method	= self$options$pplot,
            legend = 'top',
            break.time.by = private$.plotBy(),
            xlim = c(0, private$.plotEndTime()),
            title = .fmt(.("Survival curves for {variables}"), variables = title2),
            subtitle = .("Based on Kaplan-Meier estimates"),
            risk.table = self$options$risktable,
            conf.int = self$options$ci95,
            censor = self$options$censored,
            surv.median.line = self$options$medianline

          ))

        # plot <- plot + ggtheme

        .quietly(print(plotKM))
        TRUE



      }



      ,
      # Risk Score Methods ----

      # Keep output codes and saved plot state stable across language changes.
      .riskGroupLabels = function() {
        c("Low Risk" = .("Low Risk"), "High Risk" = .("High Risk"),
          "Intermediate Risk" = .("Intermediate Risk"),
          "Intermediate-Low Risk" = .("Intermediate-Low Risk"),
          "Intermediate-High Risk" = .("Intermediate-High Risk"))
      },

      ## Calculate Risk Score ----

      .calculateRiskScore = function(cox_model, mydata) {

        # Refuse pooled cross-stratum risk scores/groups for stratified Cox/Fine-Gray models.
        # In a stratified model each stratum has its own unestimated baseline hazard h_0s(t),
        # so exp(lp) compares patients ONLY within the same stratum. Pooling exp(lp) across
        # strata into global quantiles can invert risk groups (placing high-baseline-hazard
        # stratum patients in "Low Risk") while printing within-stratum Harrell's C alongside.
        term_labs <- tryCatch(attr(stats::terms(stats::formula(cox_model)), "term.labels"),
                              error = function(e) character(0))
        if (isTRUE(self$options$use_stratify) &&
            length(self$options$stratvar) > 0L &&
            any(grepl("^strata\\(", term_labs))) {
          self$results$riskGroupPlot$setState(NULL)
          strat_msg <- .fmt(
            .("Pooled risk scores and risk groups are not produced for a model stratified by {strata}. Each stratum has its own baseline hazard that is not included in the linear predictor, so pooling scores across strata can invert risk ordering. Remove stratification, or enter these variables as ordinary covariates, to construct a single cross-cohort risk score."),
            strata = paste(self$options$stratvar, collapse = ", ")
          )
          private$.addHtmlMessage(
            "info",
            .("Risk score not available for a stratified model"),
            strat_msg
          )
          self$results$riskScoreMetrics$setContent(paste0("<p>", htmltools::htmlEscape(strat_msg), "</p>"))
          self$results$risk_score_analysis2$setContent(paste0("<p>", htmltools::htmlEscape(strat_msg), "</p>"))
          if (isTRUE(self$options$showSummaries)) {
            self$results$riskScoreSummary$setContent(paste0("<p>", htmltools::htmlEscape(strat_msg), "</p>"))
          }
          return(invisible(NULL))
        }

        ### Calculate risk scores ----
        #
        # In competing-risks mode cox_model is a Fine-Gray fit on the EXPANDED
        # data (finegray() splits one subject into several rows), so predict()
        # returns one value per expanded row -- more than nrow(mydata). Assigning
        # that back aborted the entire analysis with a replacement-length error,
        # for the entirely reasonable combination of competing risks plus a risk
        # score. Recompute the linear predictor on the unexpanded frame instead.
        risk_scores <- tryCatch(
            predict(cox_model, type = "risk", reference = "sample"),
            error = function(e) predict(cox_model, type = "risk"))

        if (length(risk_scores) != nrow(mydata)) {
            risk_scores <- tryCatch(
                predict(cox_model, newdata = mydata, type = "risk", reference = "sample"),
                error = function(e) tryCatch(
                    predict(cox_model, newdata = mydata, type = "risk"),
                    error = function(e2) NULL))
        }

        if (is.null(risk_scores) || length(risk_scores) != nrow(mydata)) {
            private$.addHtmlMessage(
                "warning",
                .("Risk score unavailable for this model"),
                .("A per-patient risk score could not be produced for this fit (the competing-risks model is fitted on an expanded dataset with more rows than patients). All other results are unaffected."))
            return(invisible(NULL))
        }

        ### Add risk scores to data ----
        mydata$risk_score <- risk_scores


        ### Add risk scores to output if requested ----
        self$results$addRiskScore$setRowNums(mydata$row_names)
        self$results$addRiskScore$setValues(mydata$risk_score)


        # # Create risk groups using quantiles
        # mydata$risk_group <- cut(
        #   mydata$risk_score,
        #   breaks = quantile(mydata$risk_score, probs = seq(0, 1, by = 0.25)),
        #   labels = c(
        #     "Low Risk",
        #     "Intermediate-Low Risk",
        #     "Intermediate-High Risk",
        #     "High Risk"
        #   ),
        #   include.lowest = TRUE
        # )

        ### Check variance in risk scores before attempting quantile grouping ----
        risk_variance <- var(mydata$risk_score, na.rm = TRUE)
        if (is.na(risk_variance) || risk_variance < 1e-10) {
          private$.addHtmlMessage(
            "warning",
            .("Insufficient risk score variation"),
            sprintf(
              .("All patients have nearly identical risk scores (variance = %.2e). This occurs when covariate patterns are very similar across patients, model coefficients are very small, or predictors carry limited prognostic information. Recommendations: review predictor selection for discriminative variables, consider simpler risk stratification approaches, or interpret C-index instead of risk groups."),
              risk_variance
            )
          )
          return(NULL)
        }

        ### Function to try creating risk groups ----
        # A failed size is not an error for the user: the loop below tries fewer groups.
        # This used to signal it with jmvcore::reject() inside a catch-all tryCatch,
        # borrowing jamovi's error mechanism for control flow (gate reject_swallowed,
        # check-module 2026-11-28). Only cut() can fail - duplicate quantile breaks.
        createRiskGroups <- function(n_groups) {
            probs <- if (n_groups == 3) c(0, 1/3, 2/3, 1) else seq(0, 1, by = 1 / n_groups)
            labels <- private$.riskGroupCodes(n_groups)

            groups <- tryCatch(
              cut(mydata$risk_score,
                  breaks = quantile(mydata$risk_score, probs = probs),
                  labels = labels,
                  include.lowest = TRUE),
              error = function(e) NULL)

            #### At least one observation per group ----
            if (is.null(groups) || any(table(groups) == 0))
              return(list(success = FALSE))

            list(success = TRUE, groups = groups)
        }

        #### Try to create requested number of groups with fallback ----
        desired_groups <- private$.riskGroupCount()

        result <- NULL
        warning_message <- NULL

        while(desired_groups >= 2 && is.null(result)) {
          attempt <- createRiskGroups(desired_groups)
          if(attempt$success) {
            result <- attempt$groups
            if(desired_groups < private$.riskGroupCount()) {
              warning_message <- .fmt(.("Could not create {requested} groups. Fell back to {actual} groups."),
                                      requested = self$options$numRiskGroups, actual = desired_groups)
            }
          } else {
            desired_groups <- desired_groups - 1
          }
        }


        # If no grouping could be formed at any size, `result` is NULL -- and
        # `mydata$risk_group <- NULL` DELETES the column rather than creating an
        # empty one. Everything below then ran against a missing column, and
        # tapply(event_indicator, NULL, ...) aborted the ENTIRE analysis with
        # "arguments must have same length". This is not rare: a single two-level
        # predictor gives the linear predictor only two distinct values, so the
        # quantile break points collapse and every group size fails.
        if (is.null(result)) {
            private$.addHtmlMessage(
                "warning",
                .("Risk groups could not be formed"),
                .("The risk score takes too few distinct values to be split into groups; this happens when the model contains only categorical predictors with few levels. The risk score itself is unaffected, and all other results below are unchanged. Add a continuous predictor if you want risk groups."))
            return(invisible(NULL))
        }

        mydata$risk_group <- result

        ### Add risk group to output if requested ----
        self$results$addRiskGroup$setRowNums(mydata$row_names)
        self$results$addRiskGroup$setValues(mydata$risk_group)

        ### Store state for the risk-group survival plot ----
        # .plotRiskGroups reads image$state (mytime, myoutcome, risk_group);
        # without this the plot renderer returns early and stays blank.
        if (self$options$plotRiskGroups && !is.null(result)) {
          self$results$riskGroupPlot$setState(data.frame(
            mytime     = mydata$mytime,
            myoutcome  = mydata$myoutcome,
            risk_group = mydata$risk_group,
            stringsAsFactors = FALSE
          ))
        }

        ### Calculate summary statistics ----
        event_indicator <- .eventIndicator(mydata$myoutcome)
        if (is.null(event_indicator)) {
          event_indicator <- rep(NA_real_, nrow(mydata))
        }

        risk_summary <- data.frame(
          group = unname(private$.riskGroupLabels()[levels(mydata$risk_group)]),
          n_patients = as.numeric(table(mydata$risk_group)),
          events = tapply(event_indicator, mydata$risk_group, function(x) sum(x, na.rm = TRUE)),
          median_score = tapply(mydata$risk_score, mydata$risk_group, median, na.rm = TRUE)
        )

        risk_summary$percent <- risk_summary$n_patients / sum(risk_summary$n_patients)

        ### Fill risk score table ----
        riskScoreTable <- self$results$riskScoreTable
        # rows-in-run: riskScoreTable fewer groups than requested when the scores have many ties
        if (nrow(risk_summary) != private$.riskGroupCount()) .deleteTableRows(riskScoreTable)

        for (i in seq_len(nrow(risk_summary))) {
          .fillRow(
            riskScoreTable, levels(mydata$risk_group)[i],
            list(
              group = risk_summary$group[i],
              n_patients = risk_summary$n_patients[i],
              percent = risk_summary$percent[i],
              # median_score = risk_summary$median_score[i],
              median_score = round(risk_summary$median_score[i], 3),  # Round to 3 decimals
              events = risk_summary$events[i]
            )
          )
        }

        ### Create metrics summary ----
        # Harrell's concordance is not a competing-risks statistic.
        #
        # Under competing risks cox_model is the Fine-Gray fit, whose rows are
        # finegray()-expanded pseudo-observations rather than patients, so
        # concordance() ranks pseudo-rows and reports the result as a patient
        # discrimination index. Report nothing rather than a number that cannot
        # be interpreted; a cause- and horizon-specific measure would be needed.
        .cr_mode <- private$.isCompetingRisk()

        c_index <- if (.cr_mode) NA_real_ else
                     survival::concordance(cox_model)$concordance

        c_index_formatted <- if (is.na(c_index))
          .("not reported for competing risks") else sprintf("%.3f", c_index)


        metrics_html <- paste0(
          "<br><b>", .("Risk Score Model Performance:"), "</b><br>",
          .fmt(.("Harrell's C-index (apparent, in-sample): {cindex}"), cindex = c_index_formatted), "<br><i>",
          if (is.na(c_index))
            .("Harrell's C assumes a single event type. Under competing risks it would be computed from expanded pseudo-observations rather than patients, so it is not reported here.")
          # The validation table is shown only when the bootstrap is on; point to
          # it then, and otherwise to the option that turns it on.
          else if (isTRUE(self$options$ci_optimism))
            .("This apparent concordance is optimistic; see the Optimism-Corrected Discrimination (Harrell's C-index) table for an optimism-corrected estimate.")
          else
            .("This apparent concordance is optimistic. For an optimism-corrected estimate, turn on 'Optimism-corrected C-index (bootstrap)' under Risk Score Grouping > Model Discrimination."),
          "</i><br><br>")

        self$results$riskScoreMetrics$setContent(metrics_html)


        percentile_text <- switch(
          as.character(length(levels(mydata$risk_group))),
          "2" = .("Scores at or below the median are Low Risk. Scores above the median are High Risk."),
          "3" = .("The tertiles define Low Risk, Intermediate Risk and High Risk in ascending order. Scores equal to a cutpoint belong to the lower group."),
          "4" = .("The quartiles define Low Risk, Intermediate-Low Risk, Intermediate-High Risk and High Risk in ascending order. Scores equal to a cutpoint belong to the lower group.")
        )

        score_description <- if (.cr_mode) {
          .("The displayed score is the Fine-Gray relative subdistribution-hazard score, exp(centered linear predictor), calculated from all model coefficients (centered at factor reference levels and Fine-Gray risk-set covariate means; rank order and fold ratios are unaffected by centering). It is a ranking score, not an absolute event probability; a higher score indicates a higher fitted subdistribution hazard for the event of interest.")
        } else {
          .("The displayed score is the Cox relative-risk score, exp(centered linear predictor), calculated from all model coefficients. It is a ranking score, not an absolute event probability; a higher score indicates a higher fitted hazard.")
        }

        message_risk_score_analysis <- paste0(
          "<b>", .("Risk Scores Were Calculated As Follows:"), "</b><br>",
          score_description, "<br><br>",
          .fmt(.("Patients were then divided at empirical quantile cutpoints into {groups} groups based on these scores (ties can make group sizes unequal):"),
               groups = as.character(length(levels(mydata$risk_group)))), "<br>",
          percentile_text, "<br><br>",
          if (is.na(c_index))
            .("Discrimination is not summarized by Harrell's C here: it assumes a single event type, and under competing risks it would rank expanded pseudo-observations rather than patients.")
          else
            .fmt(.("The apparent Harrell's C-index is {cindex}. It measures rank discrimination in these same data and may be optimistic; 0.5 indicates chance ordering and 1.0 perfect ordering."), cindex = c_index_formatted),
          "<br><br>")


        if(is.null(result)) {
          message_risk_score_analysis <- .("Unable to create risk groups. Check if risk scores have enough variation.")
        }


        self$results$risk_score_analysis2$setContent(message_risk_score_analysis)

        # Generate narrative summary if showSummaries is enabled
        if (self$options$showSummaries && !is.null(result)) {
          tryCatch({
            # Find highest risk group
            highest_risk_idx <- which.max(risk_summary$median_score)
            highest_risk_group <- as.character(risk_summary$group[highest_risk_idx])
            highest_median_score <- risk_summary$median_score[highest_risk_idx]
            highest_events <- risk_summary$events[highest_risk_idx]

            # Find lowest risk group
            lowest_risk_idx <- which.min(risk_summary$median_score)
            lowest_risk_group <- as.character(risk_summary$group[lowest_risk_idx])
            lowest_events <- risk_summary$events[lowest_risk_idx]

            # Calculate fold difference
            fold_diff <- highest_median_score / risk_summary$median_score[lowest_risk_idx]

            summary_html <- paste0(
              "<div style='background-color: rgba(153, 33, 170, 0.12); padding: 15px; border-radius: 5px; margin: 10px 0; border-left: 4px solid #9c27b0; color: inherit;'>",
              "<p style='margin: 0; line-height: 1.8;'>",
              .fmt(
                if (.cr_mode)
                  .("Risk stratification identified <b>{groups} distinct risk groups</b> from the Fine-Gray model.")
                else
                  .("Risk stratification identified <b>{groups} distinct risk groups</b> from the Cox model."),
                groups = nrow(risk_summary)), " ",
              .fmt(.("The <b>{highest}</b> group showed the highest median risk score ({score}) with <b>{events} events</b> observed, while the <b>{lowest}</b> group had <b>{lowestevents} events</b>."),
                   highest = highest_risk_group, score = sprintf("%.2f", highest_median_score), events = highest_events,
                   lowest = lowest_risk_group, lowestevents = lowest_events),
              "<br><br>",
              .fmt(.("The risk scores show a <b>{fold}-fold difference</b> between the highest and lowest risk groups."), fold = sprintf("%.1f", fold_diff)), " ",
              if (is.na(c_index))
                .("Harrell's C-index is not reported for this competing-risk fit.")
              else
                .fmt(.("The apparent C-index is <b>{cindex}</b>. It measures rank discrimination in these same data; there are no universal clinical cut-offs, and external performance may be lower."), cindex = sprintf("%.3f", c_index)),
              ifelse(!is.null(warning_message),
                     paste0("<br><br><i style='color: inherit;'>", warning_message, "</i>"), ""),
              "</p>",
              "</div>"
            )


            self$results$riskScoreSummary$setContent(summary_html)

          }, error = function(e) {
            # Fail gracefully
            self$results$riskScoreSummary$setContent(
              paste0("<p style='color: inherit;'>", .("Summary generation encountered an issue. See detailed results above."), "</p>")
            )
          })
        }

        return(mydata)
      }

      ## Plot Risk Groups ----
      ,
      .plotRiskGroups = function(image_riskGroupPlot, ggtheme, theme, ...) {
        # Check if risk score calculation is enabled
        if (!self$options$calculateRiskScore ||
            !self$options$plotRiskGroups) {
          return()
        }

        # Get data from image state
        riskData <- image_riskGroupPlot$state
        if (is.null(riskData)) {
          return()
        }

        # Localize only the plot copy. The exported column keeps stable codes.
        group <- factor(riskData$risk_group)
        labels <- private$.riskGroupLabels()
        if (all(levels(group) %in% names(labels)))
          levels(group) <- unname(labels[levels(group)])
        plotData <- data.frame(
          time = riskData$mytime,
          status = .eventIndicator(riskData$myoutcome),
          group = group
        )

        if (is.null(plotData$status) || all(is.na(plotData$status))) {
          return()
        }
        plotData$status[is.na(plotData$status)] <- FALSE

        # Competing risks: plot cumulative incidence, not 1 - Kaplan-Meier.
        #
        # `.eventIndicator()` above maps the 0/1/2 outcome to a binary flag, so
        # a competing event became a CENSORING. Kaplan-Meier then treats those
        # patients as though they remained at risk of the event of interest,
        # which they no longer are, and the resulting curve overstates
        # event-free probability -- the more competing events, the larger the
        # overstatement. survfit() on the multi-state factor gives the
        # Aalen-Johansen cumulative incidence, which accounts for them.
        is_cr <- is.factor(riskData$myoutcome) &&
                 "Competing" %in% levels(riskData$myoutcome)

        if (is_cr) {
          cr_df <- data.frame(time = riskData$mytime,
                              st   = riskData$myoutcome,
                              group = plotData$group)
          cr_df <- cr_df[!is.na(cr_df$time) & !is.na(cr_df$st) & !is.na(cr_df$group), , drop = FALSE]
          present_events <- intersect(c("Event", "Competing"), unique(as.character(cr_df$st)))
          cr_df$st <- factor(cr_df$st, levels = c("Censored", present_events))

          aj <- try(survival::survfit(survival::Surv(time, st) ~ group, data = cr_df),
                    silent = TRUE)
          if (inherits(aj, "try-error")) return(FALSE)

          # pstate carries one column per state; take the event-of-interest one.
          st_names <- colnames(aj$pstate)
          ev_col <- if ("Event" %in% st_names) which(st_names == "Event")[1] else 2L
          grp <- rep(names(aj$strata), aj$strata)
          cif_lower <- if (!is.null(aj$lower) && ncol(aj$lower) >= ev_col) aj$lower[, ev_col] else rep(NA_real_, length(aj$time))
          cif_upper <- if (!is.null(aj$upper) && ncol(aj$upper) >= ev_col) aj$upper[, ev_col] else rep(NA_real_, length(aj$time))
          cif <- data.frame(time  = aj$time,
                            cif   = aj$pstate[, ev_col],
                            lower = cif_lower,
                            upper = cif_upper,
                            group = factor(sub("^group=", "", grp),
                                           levels = levels(plotData$group)),
                            stringsAsFactors = FALSE)

          if (!is.null(private$.plotEndTime()) && is.finite(private$.plotEndTime()) &&
              private$.plotEndTime() > 0) {
            cif <- cif[cif$time <= private$.plotEndTime(), , drop = FALSE]
          }

          p <- ggplot2::ggplot(cif, ggplot2::aes(x = time, y = cif, colour = group)) +
            ggplot2::geom_step(linewidth = 0.8, na.rm = TRUE) +
            ggplot2::scale_y_continuous(limits = c(0, 1)) +
            ggplot2::labs(
              x = private$.timeAxisLabel(),
              y = .("Cumulative incidence"),
              colour = .("Risk group"),
              title = .("Cumulative Incidence by Risk Group"),
              subtitle = .("Aalen-Johansen estimator"),
              caption = .("Competing events are accounted for; this is not 1 - Kaplan-Meier.")) +
            ggplot2::theme_bw() +
            ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0, size = 8))

          if (isTRUE(self$options$ci95) && !all(is.na(cif$lower))) {
            p <- p + ggplot2::geom_ribbon(
              ggplot2::aes(ymin = lower, ymax = upper, fill = group),
              alpha = 0.15, colour = NA, show.legend = FALSE, na.rm = TRUE)
          }

          if (!is.null(private$.plotBy()) && is.finite(private$.plotBy()) &&
              private$.plotBy() > 0 && nrow(cif) > 0)
            p <- p + ggplot2::scale_x_continuous(
              breaks = seq(0, max(cif$time, na.rm = TRUE), by = private$.plotBy()))

          print(p)
          return(TRUE)
        }

        # Create survival object and fit
        fit <- survival::survfit(survival::Surv(time, status) ~ group, data = plotData)

        # Create plot
        plot <- .quietly(survminer::ggsurvplot(
          fit = fit,
          data = plotData,
          risk.table.height = 0.3,
          risk.table.y.text.col = TRUE,
          risk.table.y.text = FALSE,
          ncensor.plot = TRUE,
          ncensor.plot.height = 0.25,
          xlab = private$.timeAxisLabel(),
          ylab = .("Survival probability"),

          pval = self$options$pplot,
          pval.method	= self$options$pplot,
          break.time.by = private$.plotBy(),
          xlim = c(0, private$.plotEndTime()),
          risk.table = self$options$risktable,
          conf.int = self$options$ci95,
          censor = self$options$censored,
          surv.median.line = self$options$medianline,



          title = .("Survival by Risk Group"),
          subtitle = if (isTRUE(self$options$pplot))
            .("Groups defined by empirical quantiles of the Cox relative-risk score; the p-value compares groups formed from these same outcomes and is not an independent test")
          else .("Groups defined by empirical quantiles of the Cox relative-risk score"),
          legend.title = .("Risk Group"),
          legend.labs = levels(plotData$group),
          palette = "Set2",
          ggtheme = ggplot2::theme_bw() +
            ggplot2::theme(
              plot.title = ggplot2::element_text(size = 14, face = "bold"),
              plot.subtitle = ggplot2::element_text(size = 12),
              axis.title = ggplot2::element_text(size = 12),
              axis.text = ggplot2::element_text(size = 10),
              legend.text = ggplot2::element_text(size = 10)
            )
        ))

        .quietly(print(plot))
        TRUE
      }



      # Adjusted ----


      ,
    ## calculate Adjusted Stats ----
      .calculateAdjustedStats = function() {
        # Skip if adjusted curves not requested
        if (!self$options$ac) return(NULL)


        # Get cleaned data and check requirements
        cleaneddata <- private$.cleandata()
        if (is.null(cleaneddata)) return(NULL)

        data <- cleaneddata$cleanData
        adj_var <- cleaneddata$adjexplanatory_name

        # Require an adjustment variable
        if (is.null(adj_var) || length(adj_var) == 0 || !(adj_var %in% names(data))) {
          private$.addHtmlMessage(
            "warning",
            .("Adjustment variable required"),
            .("Adjusted survival curves require selecting an adjustment variable; no curves were produced.")
          )
          return(NULL)
        }

        # Varying a column that is absent from the fitted formula produces
        # identical predictions while looking like an adjusted group contrast.
        # Require the requested variable to enter the model either as a regular
        # categorical covariate or as a stratification variable.
        model_vars <- unique(c(cleaneddata$myexplanatory_labelled,
                               cleaneddata$mystratvar_labelled))
        if (!(adj_var %in% model_vars)) {
          private$.addHtmlMessage(
            "warning",
            .("Adjustment variable is not in the model"),
            .("The variable selected for adjusted curves must also be selected under Explanatory Variables or Stratification Variables. No curve was produced because changing a variable absent from the fitted model cannot change its predictions.")
          )
          private$.blankAdjustedTables(.("Adjustment variable is not in the model"))
          return(NULL)
        }

        # Add checkpoint before calculations
        private$.checkpoint()

        # Get baseline Cox model
        cox_model <- private$.cox_model()
        if (is.null(cox_model)) {
          return(NULL)
        }

        if (private$.isCompetingRisk()) {
          private$.addHtmlMessage(
            "info",
            .("Adjusted curves use Fine-Gray"),
            .("Adjusted curves are based on the Fine-Gray subdistribution model and display cumulative incidence of the event of interest, not cause-specific survival.")
          )
        }

        # Get unique levels and validate
        levels <- sort(unique(data[[adj_var]]))
        if (length(levels) < 2) {
          private$.addHtmlMessage(
            "warning",
            .("Adjustment variable needs \u22652 levels"),
            .("Adjustment variable must have at least two levels to compute adjusted survival curves.")
          )
          private$.blankAdjustedTables(.("Adjustment variable needs \u22652 levels"))
          return(NULL)
        }

        # State the estimand before anything is drawn. Rendered here rather than
        # inside the ac_summary block because it explains the CURVE as much as
        # the tables, and the curve is shown even when the tables are not.
        private$.renderAdjustedEstimandPanel(data, adj_var, self$options$ac_method)

        # Numeric adjusted-survival tables (opt-in via ac_summary): adjusted
        # survival at the cutpoint timepoints, adjusted median survival, and the
        # adjusted Cox hazard-ratio table. Each backend populates its own result
        # slots. The adjusted survival curve itself is drawn by .plot_adj().
        if (self$options$ac_summary) {
          private$.checkpoint()
          # One estimator for both tables (and, in .plot_adj, for the curve).
          # Computed once here because the g-computation branch predicts every
          # patient under every level and is the expensive part of this run.
          curves <- private$.adjustedCurveData(cox_model, data, adj_var,
                                               self$options$ac_method)
          private$.adjustedSurvTable(cleaneddata, cox_model, curves)
          private$.adjustedMedianSurv(cleaneddata, cox_model, curves)
          private$.adjustedCox(cleaneddata, cox_model)
          # The reason is in the Warnings panel, or already a note ("beyond the follow-up").
          private$.blankAdjustedTables(if (is.null(curves)) .("Adjusted curves unavailable"),
                                       c("adjustedSurvTable", "adjustedMedianTable"))
          private$.blankAdjustedTables(.("Proportional hazards diagnostics unavailable"),
                                       "adjustedCoxPHTable")
        }

        return(invisible(NULL))
    }

      ,
    ## Shared adjusted-curve estimator ----
    # CR-3. `ac_method` used to be read in exactly ONE place: the `method=`
    # argument of survminer::ggadjustedcurves() in .plot_adj(). The adjusted
    # survival table, the adjusted median table and both narratives ignored it
    # and built their own prediction instead -- survfit() on a single mean/mode
    # covariate profile per level. Switching between "average" and "conditional"
    # therefore redrew the plot while leaving the tables byte-identical, so one
    # report could show a curve and a table answering two different questions.
    # Every adjusted output now comes from this one function; plot and tables
    # cannot disagree by construction.
    #
    # Naming: survminer's option names do not mean what a survival analyst
    # expects. Its "conditional" is the g-computation curve (each patient set to
    # every level in turn, then averaged) and its "average" averages patients
    # only within their OWN observed level. This module's UI has always read
    # "Average" / "Conditional Mean", so the names below follow the usual
    # marginal-versus-conditional distinction instead: `average` = standardised
    # over the observed patients, `conditional` = one curve at the mean/mode
    # covariate profile. The estimand is printed under every table and on the
    # plot, so the reader never has to infer which question was answered.
    #
    # Returns a tidy data frame (time, surv, lower, upper, group) or NULL. NULL
    # means the method was refused and a notice has already been emitted -- it
    # must never be turned into a fallback to another method.
    .adjustedCurveData = function(cox_model, mydata, adj_var, method) {
      if (is.null(cox_model) || is.null(mydata) || is.null(adj_var)) return(NULL)
      if (!(adj_var %in% names(mydata)) || nrow(mydata) == 0) return(NULL)

      # sort(unique(x)) keeps a factor a factor with its original level set, so
      # assigning one element back into the column below cannot drop levels and
      # cannot turn the column into the NA-producing character/factor mismatch
      # that the old table code risked.
      lv <- sort(unique(mydata[[adj_var]]))

      # Guard against g-computation silently substituting 0 for aliased (NA)
      # interaction coefficients in unobserved cross-cells.
      has_aliased_exposure <- function(nd) {
        cf <- stats::coef(cox_model)
        na_cols <- which(is.na(cf))
        if (length(na_cols) == 0L) return(FALSE)
        tt_nd <- stats::delete.response(stats::terms(cox_model))
        mm_nd <- tryCatch(
          stats::model.matrix(tt_nd, data = nd, xlev = cox_model$xlevels),
          error = function(e) NULL
        )
        if (is.null(mm_nd)) return(FALSE)
        # Drop intercept / strata columns if present to align with coef(cox_model)
        mm_names <- intersect(names(cf)[na_cols], colnames(mm_nd))
        if (length(mm_names) == 0L) return(FALSE)
        any(abs(mm_nd[, mm_names, drop = FALSE]) > 0)
      }

      # Standardised (g-computation) curve for one target population: predict
      # every row of `nd` and average the predicted survival across rows. This
      # is the same shape as the Fine-Gray CIF branch of .plot_adj().
      standardised <- function(nd, label) {
        if (has_aliased_exposure(nd)) {
          stop("aliased_interaction_cell")
        }
        sf <- survival::survfit(cox_model, newdata = nd)
        cm <- private$.survfitCurveMatrix(sf)
        data.frame(time  = c(0, cm$time),
                   surv  = c(1, rowMeans(cm$surv, na.rm = TRUE)),
                   lower = NA_real_,
                   upper = NA_real_,
                   group = label,
                   stringsAsFactors = FALSE)
      }

      out <- tryCatch({
        if (identical(method, "single")) {
          # survminer's "single": the cohort's own expected survival with every
          # patient at their observed covariates; the adjustment variable is not
          # varied, so there is one curve. Identical to survexp(~ 1, ratetable).
          standardised(mydata, .("Overall"))

        } else if (identical(method, "average")) {
          do.call(rbind, lapply(seq_along(lv), function(k) {
            nd <- mydata
            nd[[adj_var]] <- lv[k]
            standardised(nd, as.character(lv[k]))
          }))

        } else if (identical(method, "conditional")) {
          ref <- private$.adjustedReferenceProfile(mydata, adj_var)
          do.call(rbind, lapply(seq_along(lv), function(k) {
            nd <- ref
            nd[[adj_var]] <- lv[k]
            sf <- survival::survfit(cox_model, newdata = nd)
            cm <- private$.survfitCurveMatrix(sf)
            col <- function(x) if (is.null(x)) rep(NA_real_, length(cm$time)) else as.numeric(x[, 1])
            data.frame(time  = c(0, cm$time),
                       surv  = c(1, as.numeric(cm$surv[, 1])),
                       lower = c(1, col(cm$lower)),
                       upper = c(1, col(cm$upper)),
                       group = as.character(lv[k]),
                       stringsAsFactors = FALSE)
          }))

        } else {
          # No "marginal" (IPTW) estimator: survminer's implementation breaks
          # whenever the adjustment variable is also a model covariate, and it
          # is no longer an option value.
          NULL
        }
      }, error = function(e) e)

      if (inherits(out, "error") || !is.data.frame(out) || nrow(out) == 0) {
        # Refuse explicitly. The old .plot_adj() silently retried "marginal" as
        # "average" and printed the result under the requested name; that kind
        # of silent substitution is how this whole defect stayed invisible.
        err_txt <- if (inherits(out, "error")) conditionMessage(out) else ""
        aliased_cell <- grepl("aliased_interaction_cell", err_txt, fixed = TRUE)
        strata_interaction <- isTRUE(self$options$use_stratify) &&
          grepl("interaction without the lower order effect", err_txt, fixed = TRUE)
        detail <- if (aliased_cell) {
          .("Standardized adjusted curves (g-computation) are withheld because the model contains an aliased (unobserved) interaction cell. Evaluating counterfactuals for that cell would silently substitute zero effect modification.")
        } else if (strata_interaction) {
          .("Adjusted survival curves cannot be evaluated by survfit() when a stratification variable also enters an interaction term (the lower-order main effect is absorbed into strata).")
        } else {
          .("The model could not be evaluated under this adjustment method.")
        }
        advice <- if (aliased_cell) {
          .("Remove the interaction term with empty cross-cells, collapse sparse categories, or choose 'At reference covariate profile' if the reference cell is observed.")
        } else if (strata_interaction) {
          .("No adjusted curve or table is shown. Remove the stratification variable from the interaction term, or enter it as an ordinary covariate instead of stratifying on it.")
        } else {
          .("No adjusted curve or table is shown; nothing was substituted for it. Choose 'Standardized over cohort (g-computation)' or 'At reference covariate profile' instead.")
        }
        private$.addHtmlMessage(
          "warning",
          .("Adjusted curves unavailable"),
          paste(.fmt(.("Adjustment method: {method}."), method = method), detail, advice)
        )
        return(NULL)
      }

      out[order(out$group, out$time), , drop = FALSE]
    }

      ,
    # survfit() returns two different shapes and averaging the wrong one is
    # silent nonsense. Unstratified: $surv is a times-by-subjects matrix on one
    # common grid. Stratified (use_stratify): the per-subject curves are
    # concatenated, each on its own stratum's time grid, with $strata holding the
    # block lengths -- rowMeans() on that would average unrelated time points.
    # Re-evaluating on the union grid gives one matrix in both cases.
    .survfitCurveMatrix = function(sf) {
      as_matrix <- function(x, nr) {
        if (is.null(x)) return(NULL)
        if (is.null(dim(x))) matrix(x, nrow = nr) else x
      }
      if (is.null(sf$strata)) {
        return(list(time  = sf$time,
                    surv  = as_matrix(sf$surv,  length(sf$time)),
                    lower = as_matrix(sf$lower, length(sf$time)),
                    upper = as_matrix(sf$upper, length(sf$time))))
      }
      # Stop at the shortest stratum. Past a stratum's last follow-up summary() carries
      # its last value flat, so the average would keep a stale survival in it.
      last_seen <- tapply(sf$time, rep(seq_along(sf$strata), sf$strata), max)
      grid <- sort(unique(sf$time))
      grid <- grid[grid <= min(last_seen)]
      sm <- summary(sf, times = grid, extend = TRUE)
      list(time  = grid,
           surv  = as_matrix(sm$surv,  length(grid)),
           lower = as_matrix(sm$lower, length(grid)),
           upper = as_matrix(sm$upper, length(grid)))
    }

      ,
    # The mean/mode covariate profile the adjusted tables have always used; it is
    # now the `conditional` branch only. Factor levels are preserved on purpose:
    # assigning the bare mode string into a factor column yields NA and survfit()
    # then predicts for a patient who does not exist.
    .adjustedReferenceProfile = function(mydata, adj_var) {
      ref <- mydata[1, , drop = FALSE]
      for (var in names(mydata)) {
        if (var %in% c("mytime", "myoutcome", "row_names", adj_var)) next
        v <- mydata[[var]]
        if (is.numeric(v)) {
          ref[[var]] <- mean(v, na.rm = TRUE)
        } else if (is.factor(v)) {
          ref[[var]] <- factor(names(which.max(table(v))), levels = levels(v))
        }
      }
      ref
    }

      ,
    # Read the step function the plot draws: the estimate in force at time t is
    # the last one at or before t. Tables read the curve through this, so a
    # tabulated number is exactly the height of the plotted curve at that time.
    # Beyond the last observed time nothing is estimable, so the row is dropped
    # rather than carried forward (the plotted curve stops there too).
    .adjustedCurveAt = function(g, t) {
      idx <- which(g$time <= t)
      if (length(idx) == 0 || t > max(g$time, na.rm = TRUE)) return(NULL)
      g[max(idx), , drop = FALSE]
    }

      ,
    # A stratified standardized curve stops at the shortest stratum it averages over
    # (.survfitCurveMatrix), which can be well before the end of follow-up. Say so,
    # or the rows it drops and a median "not reached" look like a property of the data.
    .adjustedCurveEndNote = function(tbl, curves, mydata) {
      if (!isTRUE(self$options$use_stratify) || identical(self$options$ac_method, "conditional"))
        return(invisible(NULL))
      max_obs <- max(mydata[["mytime"]], na.rm = TRUE)
      group_ends <- tapply(curves$time, curves$group, max)
      if (length(group_ends) > 1L && any(abs(group_ends - max(group_ends)) > 1e-8)) {
        shorter <- group_ends[group_ends < max_obs - 1e-8]
        if (length(shorter) > 0L) {
          parts <- vapply(names(shorter), function(g) {
            sprintf("%s (%s %s)", .rocLabel(g, note = TRUE), round(shorter[[g]], 2), private$.timeUnitLabel())
          }, character(1))
          tbl$setNote("stratum_end", .fmt(
            .("Group curves end at each stratum's own observed follow-up; shorter follow-up ended earlier for: {groups}."),
            groups = paste(parts, collapse = "; ")))
        }
      } else {
        curve_end <- min(group_ends)
        if (curve_end < max_obs)
          tbl$setNote("stratum_end", .fmt(
            .("Standardized curves end at {end} {unit}, the shortest follow-up among the strata they average over; a stratum has no estimate after its own follow-up ends."),
            end = round(curve_end, 2), unit = private$.timeUnitLabel()))
      }
      invisible(NULL)
    }

      ,
    # One sentence naming the estimand, attached to every adjusted table. Without
    # it "Adjusted Survival" is ambiguous between a standardised whole-cohort
    # quantity and a single reference patient, which is what let CR-3 hide.
    # Up-front, plain-language statement of the estimand.
    #
    # The methods answer different questions, and until now the only place that
    # said so was a footnote under the tables -- read, if at all, after the
    # reader had already interpreted the curve. Naming the actual variable, its
    # levels and the cohort size makes it concrete rather than generic.
    .renderAdjustedEstimandPanel = function(mydata, adj_var, method) {
      item <- try(self$results$adjustedEstimandPanel, silent = TRUE)
      if (inherits(item, "try-error") || is.null(item)) return(invisible(NULL))

      esc <- function(x) htmltools::htmlEscape(as.character(x))
      var_show <- esc(if (!is.null(self$options$adjexplanatory))
                        self$options$adjexplanatory else adj_var)

      lv <- tryCatch({
        col <- mydata[[adj_var]]
        if (is.null(col)) character(0) else levels(droplevels(as.factor(col)))
      }, error = function(e) character(0))
      n_pat <- tryCatch(nrow(mydata), error = function(e) NA_integer_)

      lv_txt <- if (length(lv) > 0)
        paste0(" (", paste(esc(lv), collapse = ", "), ")") else ""

      body <- switch(
        method,
        "average" = paste0(
          "<p><b>", .("Standardized over cohort (g-computation)"), "</b></p>",
          "<p>", sprintf(.("Every one of the %s patients is set to <i>%s</i> = each level in turn%s, a survival curve is predicted for each patient from the fitted model, and those curves are averaged. The procedure repeats for every level."),
                         esc(n_pat), var_show, lv_txt), "</p>",
          # Do NOT name example covariates here: the text is generic and the
          # model may not contain them. An earlier draft said "the age, grade and
          # treatment mix", which asserted three variables that were absent from
          # the fitted model on the very first dataset it was run against.
          "<p>", .("Because the same patients underlie every curve, the curves differ <i>only</i> by the adjustment variable - the distribution of every other covariate in the model is identical across them. This is what most published papers mean by an adjusted survival curve."), "</p>",
          "<p>", .("Confidence intervals for standardized curves are not implemented here and are left blank. Appropriate uncertainty estimation, such as patient-level bootstrapping, is required."), "</p>"),
        "conditional" = paste0(
          "<p><b>", .("At reference covariate profile"), "</b></p>",
          "<p>", sprintf(.("One curve is predicted per level of <i>%s</i>%s for a single reference patient: the mean of every numeric covariate and the most common level of every categorical covariate."),
                         var_show, lv_txt), "</p>",
          "<p>", .("This describes one hypothetical patient, not your cohort. If your covariates are skewed, that reference patient may resemble nobody in the data. Choose \"Standardized over cohort\" if you want a curve that represents the patients you actually have."), "</p>",
          "<p>", .("Confidence intervals are those of that single prediction."), "</p>"),
        "single" = paste0(
          "<p><b>", .("Whole-cohort expected survival"), "</b></p>",
          "<p>", sprintf(.("One curve is produced for the whole cohort, each patient at their own observed covariate values. <i>%s</i> is <b>not</b> varied, so this output does <b>not</b> compare its levels."),
                         var_show), "</p>",
          "<p>", .("Use this to see the model's overall fitted survival. If you selected an adjustment variable expecting to compare groups, choose \"Standardized over cohort\" instead."), "</p>",
          "<p>", .("Confidence intervals require bootstrapping and are left blank."), "</p>"),
        paste0("<p>", .("Model-based adjusted survival."), "</p>")
      )

      caveat <- paste0(
        "<p style='margin-top:10px;'><i>",
        .("These are model-based predictions. They rely on the Cox model being correctly specified and on proportional hazards holding, and they adjust only for variables in the model - not for anything unmeasured."),
        "</i></p>")

      if (private$.isCompetingRisk())
        caveat <- paste0(
          "<p style='margin-top:10px;'><b>", .("Competing risks:"), "</b> ",
          .("the fitted model is Fine-Gray, so the quantity plotted is cumulative incidence of the event of interest, which accounts for competing events. It is not 1 minus Kaplan-Meier."),
          "</p>", caveat)

      item$setContent(paste0(
        "<div style='font-family: -apple-system, BlinkMacSystemFont, \"Segoe UI\", Roboto, sans-serif; ",
        "line-height:1.55; max-width:820px; background: rgba(88, 138, 205, 0.06); color: inherit; border-left:4px solid #0056b3; ",
        "padding:12px 16px;'>", body, caveat, "</div>"))

      invisible(NULL)
    }
    ,
    # `has_competing` is supplied by the caller, never looked up here. .plot_adj() runs on the
    # export path where .run() never executed, so private$.eventRecode is NULL and
    # .isCompetingRisk() would fall through to the options-only test that the comment above it
    # warns against - silently mislabelling a Fine-Gray curve as cause-specific survival.
    # In .run() the caller passes the live value; in a renderer it comes off image$state.
    .adjustedEstimandNote = function(method, has_competing = FALSE) {
      base <- switch(
        method,
        "average" = .("Estimand: survival standardized over the observed patients - every patient is set to the stated level in turn and the model-predicted curves are averaged (g-computation). Confidence intervals require bootstrapping and are left blank."),
        "conditional" = .("Estimand: the model-predicted curve for one reference patient - the mean of every numeric covariate and the most common level of every categorical covariate. Confidence intervals are those of that single prediction."),
        "single" = .("Estimand: one curve for the whole cohort with each patient at their own covariate values; the adjustment variable is not varied. Confidence intervals require bootstrapping and are left blank."),
        .("Estimand: model-based adjusted survival.")
      )
      if (isTRUE(has_competing)) {
        base <- paste(
          base,
          .("The fitted model is Fine-Gray; the displayed probability is cumulative incidence (1 minus subdistribution survival), not cause-specific survival."))
      }
      base
    }



      ,
    ## Adjusted Survival Table ----
    .adjustedSurvTable = function(results, cox_model, curves = NULL) {
      adj_var <- results$adjexplanatory_name
      mydata <- results$cleanData

      # Input validation
      if (is.null(mydata) || is.null(cox_model)) {
        return(NULL)
      }

      method <- self$options$ac_method
      if (is.null(curves)) {
        curves <- private$.adjustedCurveData(cox_model, mydata, adj_var, method)
      }
      if (is.null(curves)) {
        # The method was refused. The rows are still blank from .startResults();
        # .blankAdjustedTables() says why.
        self$results$adjustedSurvTableSummary$setContent("<div></div>")
        return(NULL)
      }

      # Get timepoints
      timepoints <- private$.adjustedTimes()
      pts <- suppressWarnings(as.numeric(trimws(unlist(strsplit(self$options$cutp, ",")))))
      if (any(!is.finite(pts) | pts <= 0))
        private$.addHtmlMessage(
          "warning",
          .("Invalid adjusted-curve timepoints ignored"),
          .("Adjusted-curve timepoints must be numeric and greater than zero. Invalid entries were ignored."))

      # Observed follow-up, used only for the observed counts below.
      obs_time <- mydata[["mytime"]]
      obs_event <- .eventIndicator(mydata[["myoutcome"]])
      if (is.null(obs_event)) obs_event <- rep(NA_real_, nrow(mydata))
      obs_group <- as.character(mydata[[adj_var]])

      is_cr <- private$.isCompetingRisk()
      estimate_label <- if (is_cr) .("adjusted cumulative incidence") else .("adjusted survival")
      pct <- function(x) if (is.na(x)) "" else scales::percent(x, accuracy = 0.1)

      all_results <- list()
      for (grp in unique(curves$group)) {
        g <- curves[curves$group == grp, , drop = FALSE]

        # n.risk / n.event used to be lifted from the model's common risk set,
        # so every group showed the SAME numbers while carrying a group label.
        # These are genuine observed counts: patients whose observed level is
        # this one ("single" has no level, so the whole cohort). They describe
        # the data, not the standardised curve -- the column titles and the
        # table note say so.
        in_grp <- if (identical(method, "single")) rep(TRUE, nrow(mydata)) else obs_group == grp

        for (tp in timepoints) {
          row <- private$.adjustedCurveAt(g, tp)
          if (is.null(row)) next
          all_results[[private$.adjustedKey(grp, tp)]] <- list(
            strata = .rocLabel(grp, note = FALSE),
            time   = tp,
            atrisk = sum(in_grp & obs_time >= tp, na.rm = TRUE),
            events = sum(in_grp & obs_time <= tp & obs_event == 1, na.rm = TRUE),
            # A Fine-Gray fit predicts subdistribution survival. The clinically
            # interpretable probability is its complement, cumulative
            # incidence. CI endpoints reverse under 1 - S.
            surv   = pct(if (is_cr) 1 - row$surv else row$surv),
            lower  = pct(if (is_cr) 1 - row$upper else row$lower),
            upper  = pct(if (is_cr) 1 - row$lower else row$upper)
          )
        }
      }

      unit_now <- self$options$timetypeoutput
      cutp_trim <- gsub("\\s+", "", self$options$cutp %||% "")
      if (!identical(unit_now, "months") && identical(cutp_trim, "12,36,60")) {
        self$results$adjustedSurvTable$setNote(
          "unit_default",
          .fmt(.("The default time points (12, 36, 60) are read as {unit}, not months. For 1, 3, and 5 years in days enter 365, 1095, 1825; in weeks 52, 156, 260; in years 1, 3, 5."),
               unit = unit_now)
        )
      } else {
        self$results$adjustedSurvTable$setNote("unit_default", NULL)
      }

      # One row per group and time point; without an estimate it is blank and says why.
      survTable <- self$results$adjustedSurvTable
      groups <- union(private$.adjustedGroups(), unique(curves$group))
      private$.layoutFitted("adjustedSurvTable", cox_model, names(all_results), groups)
      for (key in names(all_results)) .fillRow(survTable, key, all_results[[key]])
      .blankOpenRows(survTable, "surv", .("Beyond the observed follow-up of this group."),
                     intersect(unlist(survTable$rowKeys),
                               outer(unique(curves$group), timepoints, private$.adjustedKey)))
      .blankOpenRows(survTable, "surv", .("No patients remain in this group after exclusions."))

      if (length(all_results) > 0) {

        # Generate natural language interpretations
        summaries <- sapply(all_results, function(row) {
          ci <- if (nzchar(row$lower) && nzchar(row$upper))
            paste0(" ", .fmt(.("(95% CI {lower} to {upper})"), lower = row$lower, upper = row$upper)) else ""
          paste0(
            .fmt(.("For {level} at {time} {unit}, {estimate} is {value}{ci}."),
                 level = htmltools::htmlEscape(row$strata), time = row$time, unit = private$.timeUnitLabel(),
                 estimate = estimate_label, value = row$surv, ci = ci), " ",
            .fmt(.("In the observed group, {atrisk} patients were still at risk at that time and {events} events had occurred by that time."),
                 atrisk = row$atrisk, events = row$events)
          )
        })

        self$results$adjustedSurvTableSummary$setContent(
          paste(c(summaries, private$.adjustedEstimandNote(method, private$.isCompetingRisk())),
                collapse = "<br><br>"))
      } else {
        self$results$adjustedSurvTableSummary$setContent("<div></div>")
      }

      self$results$adjustedSurvTable$setNote("estimand",
        private$.adjustedEstimandNote(method, private$.isCompetingRisk()))
      self$results$adjustedSurvTable$setNote(
        "counts",
        .("Observed at risk and observed events are counts in the data, not properties of the adjusted curve."))
      # A requested time point past the end of every adjusted curve has no row. The
      # factory 12, 36, 60 are months, so with years or days selected the table could
      # come back empty with nothing to say why.
      reported <- vapply(all_results, function(row) as.numeric(row$time), numeric(1))
      unreported <- setdiff(timepoints, reported)
      self$results$adjustedSurvTable$setNote("beyond", if (length(unreported)) .fmt(
        .("No estimate at {times} {unit}: beyond the follow-up the adjusted curve covers. Time points are read in the selected time unit."),
        times = paste(unreported, collapse = ", "), unit = private$.timeUnitLabel()) else NULL)
      private$.landmarkNote(self$results$adjustedSurvTable)
      private$.adjustedCurveEndNote(self$results$adjustedSurvTable, curves, mydata)

      return(all_results)
    }



      ,
    ## Adjusted Survival Plot ----
      .plotAdjState = function(cleaneddata, cox_model) {
        # Everything .plot_adj() draws is computed here, during .run(). The image
        # has no requiresData: jmvcore nulls self$data once .run() returns, and the
        # renderer used to refit the Cox model there, failing with "Data contains
        # no (complete) rows" on resize, .omv reopen and export (2026-09-15 library
        # audit). Only the small curve frame is serialised.
        adj_name <- cleaneddata$adjexplanatory_name
        if (is.null(adj_name)) return(list(message = "no_variable"))
        model_vars <- unique(c(cleaneddata$myexplanatory_labelled,
                               cleaneddata$mystratvar_labelled))
        if (!(adj_name %in% model_vars)) return(list(message = "not_in_model"))

        is_finegray <- !is.null(cox_model$weights) &&
          private$.isCompetingRisk(cleaneddata)
        # carried in the state so .plot_adj() can label the estimand on the export path,
        # where private$.eventRecode is NULL
        has_competing <- private$.isCompetingRisk(cleaneddata)
        # The SAME estimator object the adjusted tables use, so the curve moves with
        # ac_method; for Fine-Gray the renderer turns it into cumulative incidence.
        curves <- private$.adjustedCurveData(cox_model, cleaneddata$cleanData,
                                             adj_name, self$options$ac_method)
        if (is.null(curves) || nrow(curves) == 0) {
          if (is_finegray)
            private$.addHtmlMessage(
              "warning",
              .("Adjusted competing-risks curve unavailable"),
              .("The adjusted cumulative-incidence curve could not be computed from the Fine-Gray model."))
          return(NULL)   # standard branch: refused, notice already emitted
        }
        list(curves = as.data.frame(curves), finegray = is_finegray,
             has_competing = has_competing)
      },

      # ggplot does not wrap titles/subtitles at the image boundary. Account for
      # the current width, including long labels without whitespace.
      .wrapPlotText = function(text, image, max_chars = 76L) {
        width <- image$width
        chars <- if (length(width) == 1L && is.finite(width))
          max(24L, min(max_chars, floor(width / 8))) else max_chars
        lines <- strwrap(as.character(text), width = chars)
        if (length(lines) == 0L) return("")
        paste(vapply(lines, function(line) {
          starts <- seq.int(1L, max(1L, nchar(line)), by = chars)
          paste(substring(line, starts, starts + chars - 1L), collapse = "\n")
        }, character(1)), collapse = "\n")
      },

      .plot_adj = function(image_plot_adj, ggtheme, theme, ...) {

        if (!self$options$ac) return(FALSE)
        if (!private$.validateSurvivalInputs()$valid) return(FALSE)

        # Draw only: the curves were computed in .run() by .plotAdjState().
        plotData <- image_plot_adj$state
        if (is.null(plotData)) return(FALSE)

        if (identical(plotData$message, "no_variable")) {
          text_warning <- .("Please select a variable for adjusted curves.")
          grid::grid.newpage()
          grid::grid.text(text_warning, 0.5, 0.5)
          return(TRUE)
        }

        if (identical(plotData$message, "not_in_model")) {
          grid::grid.newpage()
          grid::grid.text(
            .("Adjusted curves require the selected variable to be part of the fitted model. Add it under Explanatory Variables or Stratification Variables."),
            0.5, 0.5)
          return(TRUE)
        }

        if (isTRUE(plotData$finegray)) {
          cif_df <- plotData$curves

          cif_df$cif <- 1 - cif_df$surv
          cif_df$cif_lower <- 1 - cif_df$upper
          cif_df$cif_upper <- 1 - cif_df$lower

          if (!is.null(private$.plotEndTime()) && is.finite(private$.plotEndTime()))
            cif_df <- cif_df[cif_df$time <= private$.plotEndTime(), , drop = FALSE]

          p <- ggplot2::ggplot(cif_df,
                 ggplot2::aes(x = time, y = cif, colour = group))
          if (isTRUE(self$options$ci95) &&
              any(is.finite(cif_df$cif_lower) & is.finite(cif_df$cif_upper))) {
            p <- p + ggplot2::geom_ribbon(
              ggplot2::aes(ymin = cif_lower, ymax = cif_upper, fill = group),
              colour = NA, alpha = 0.18, show.legend = FALSE)
          }
          p <- p +
            ggplot2::geom_step(linewidth = 0.8, na.rm = TRUE) +
            ggplot2::scale_y_continuous(limits = c(0, 1)) +
            ggplot2::labs(
              x = private$.timeAxisLabel(),
              y = .("Cumulative incidence"),
              colour = self$options$adjexplanatory,
              title = private$.wrapPlotText(
                .fmt(.("Adjusted Cumulative Incidence for {variable}"),
                     variable = self$options$adjexplanatory), image_plot_adj),
              subtitle = private$.wrapPlotText(
                private$.adjustedEstimandNote(self$options$ac_method,
                                             isTRUE(plotData$has_competing)), image_plot_adj),
              caption = private$.wrapPlotText(
                .("Cumulative incidence, not 1 - Kaplan-Meier: competing events are accounted for."),
                image_plot_adj)) +
            ggtheme +
            ggplot2::theme(plot.subtitle = ggplot2::element_text(size = 8),
                           plot.caption = ggplot2::element_text(hjust = 0, size = 8))

          # Honour the Time Interval option here as the standard branch does.
          if (nrow(cif_df) > 0 && !is.null(private$.plotBy()) &&
              is.finite(private$.plotBy()) && private$.plotBy() > 0)
            p <- p + ggplot2::scale_x_continuous(
              breaks = seq(0, max(cif_df$time, na.rm = TRUE), by = private$.plotBy()))

          print(p)
          return(TRUE)
        }

        method <- self$options$ac_method

        # Draw the SAME object the adjusted tables are built from. This used to
        # call survminer::ggadjustedcurves() directly, which made the plot the
        # only consumer of ac_method in the whole analysis; the tables computed
        # their own curve and never moved when the method changed. It also fell
        # back from "marginal" to "average" on error while keeping the requested
        # name in the title, so a failed run looked like a successful one.
        curves <- plotData$curves

        if (!is.null(private$.plotEndTime()) && is.finite(private$.plotEndTime()))
          curves <- curves[curves$time <= private$.plotEndTime(), , drop = FALSE]
        if (nrow(curves) == 0) return(FALSE)

        plot <- ggplot2::ggplot(curves,
                 ggplot2::aes(x = time, y = surv, colour = group)) +
          ggplot2::geom_step(linewidth = 0.8, na.rm = TRUE) +
          ggplot2::scale_y_continuous(limits = c(0, 1)) +
          ggplot2::labs(
            x = private$.timeAxisLabel(),
            y = .("Adjusted survival"),
            colour = self$options$adjexplanatory,
            fill = self$options$adjexplanatory,
            title = private$.wrapPlotText(
              .fmt(.("Adjusted Survival Curves for {variable}"),
                   variable = self$options$adjexplanatory), image_plot_adj),
            subtitle = private$.wrapPlotText(
              private$.adjustedEstimandNote(method,
                                           isTRUE(plotData$has_competing)), image_plot_adj)) +
          ggtheme +
          ggplot2::theme(plot.subtitle = ggplot2::element_text(size = 8),
                         plot.caption = ggplot2::element_text(hjust = 0, size = 8))

        # Only `conditional` carries a confidence band; the standardised methods
        # return NA limits rather than borrowing someone else's interval.
        if (isTRUE(self$options$ci95) && any(is.finite(curves$lower)))
          plot <- plot + ggplot2::geom_ribbon(
            ggplot2::aes(ymin = lower, ymax = upper, fill = group),
            alpha = 0.15, colour = NA, na.rm = TRUE)

        if (!is.null(private$.plotBy()) && is.finite(private$.plotBy()) &&
            private$.plotBy() > 0)
          plot <- plot + ggplot2::scale_x_continuous(
            breaks = seq(0, max(curves$time, na.rm = TRUE), by = private$.plotBy()))



        # # Prepare plot parameters
        # plot_params <- list(
        #   fit = cox_model,
        #   data = mydata,
        #   variable = adjexplanatory_name,
        #   method = self$options$ac_method,
        #   conf.int = self$options$ci95,
        #   risk.table = self$options$risktable,
        #   xlab = paste0('Time (', self$options$timetypeoutput, ')'),
        #   title = paste0("Adjusted Survival Curves for ",
        #                  self$options$adjexplanatory,
        #                  " (", self$options$ac_method, " adjustment)"),
        #   pval = self$options$pplot,
        #   pval.method = self$options$pplot,
        #   legend = "none",
        #   break.time.by = private$.plotBy(),
        #   xlim = c(0, private$.plotEndTime()),
        #   censor = self$options$censored,
        #   surv.median.line = self$options$medianline,
        #   risk.table.height = 0.25,  # Added for better risk table sizing
        #   risk.table.y.text.col = TRUE,  # Color code risk table text
        #   ncensor.plot = FALSE,  # Turn off censor plot by default
        #   fontsize = 3.5  # Adjust font size
        # )
        # # Try to create plot with specified method
        # plot <- tryCatch({
        #   do.call(survminer::ggadjustedcurves, plot_params)
        # }, error = function(e) {
        #   # If marginal method fails, try average method instead
        #   if (self$options$ac_method == "marginal") {
        #     warning("Marginal method failed, falling back to average method")
        #     plot_params$method <- "average"
        #     plot_params$title <- paste0("Adjusted Survival Curves for ",
        #                                 self$options$adjexplanatory,
        #                                 " (average adjustment - marginal failed)")
        #     do.call(survminer::ggadjustedcurves, plot_params)
        #   } else {
        #     jmvcore::reject(paste("Error creating adjusted curves:", e$message))
        #   }
        # })
        # # Add additional theme elements if needed
        # plot <- plot +
        #   ggplot2::theme(
        #     plot.title = ggplot2::element_text(size = 14, face = "bold"),
        #     plot.subtitle = ggplot2::element_text(size = 12),
        #     axis.title = ggplot2::element_text(size = 12),
        #     axis.text = ggplot2::element_text(size = 10),
        #     legend.text = ggplot2::element_text(size = 10)
        #   )



        print(plot)
        TRUE
      }



      ,
    ## Adjusted Median Survival ----
    .adjustedMedianSurv = function(results, cox_model, curves = NULL) {
      # cleanData carries the standardized survival columns "mytime"/"myoutcome"
      # (see .definemytime/.definemyoutcome); results$name* hold the *display
      # labels*, which are not column names.
      adj_var <- results$adjexplanatory_name
      mydata <- results$cleanData
      medianTable <- self$results$adjustedMedianTable

      method <- self$options$ac_method
      is_cr <- private$.isCompetingRisk()
      if (is.null(curves)) {
        curves <- private$.adjustedCurveData(cox_model, mydata, adj_var, method)
      }
      if (is.null(curves)) {
        self$results$adjustedMedianSummary$setContent("<div></div>")
        return(invisible(NULL))
      }

      event_indicator <- .eventIndicator(mydata[["myoutcome"]])
      if (is.null(event_indicator)) {
        event_indicator <- rep(NA, nrow(mydata))
      }
      obs_group <- as.character(mydata[[adj_var]])

      # The median is read off the SAME curve the plot draws: the first time the
      # adjusted survival is at or below 0.5. The confidence limits come from the
      # confidence band -- the lower band crosses 0.5 first, so it gives the
      # LOWER limit of the median. Deriving them here instead of from a private
      # survfit() is the point of CR-3: the median can no longer describe a
      # different estimand from the curve above it.
      crossing <- function(x, tm) {
        if (is.null(x) || all(is.na(x))) return(NA_real_)
        i <- which(!is.na(x) & x <= 0.5)
        if (length(i) == 0) NA_real_ else tm[min(i)]
      }

      rows <- list()
      for (grp in unique(curves$group)) {
        g <- curves[curves$group == grp, , drop = FALSE]
        in_grp <- if (identical(method, "single")) rep(TRUE, nrow(mydata)) else obs_group == grp
        rows[[length(rows) + 1]] <- list(
          factor   = grp,
          records  = sum(in_grp & !is.na(mydata[["mytime"]])),
          events   = sum(event_indicator[in_grp] == 1, na.rm = TRUE),
          median   = crossing(g$surv,  g$time),
          x0_95lcl = crossing(g$lower, g$time),
          x0_95ucl = crossing(g$upper, g$time)
        )
      }

      private$.layoutFitted("adjustedMedianTable", cox_model, unique(curves$group),
                            union(private$.adjustedGroups(), unique(curves$group)))
      for (r in rows) {
        # Omit the CI cells entirely when there is no interval, rather than
        # setting them to NA. R's NA_real_ carries a NaN bit pattern, so a
        # `type: number` column rendered it as the literal string "NaN" -- in a
        # table whose own note says the intervals are "left blank". An unset
        # cell renders blank, which is what the note promises.
        vals <- list(
          factor  = .rocLabel(r$factor, note = FALSE),
          records = r$records,
          events  = r$events,
          median  = if (is.finite(r$median)) round(r$median, 1) else NULL
        )
        if (!is.na(r$x0_95lcl)) vals$x0_95lcl <- round(r$x0_95lcl, 1)
        if (!is.na(r$x0_95ucl)) vals$x0_95ucl <- round(r$x0_95ucl, 1)
        .fillRow(medianTable, r$factor, vals)
      }
      .blankOpenRows(medianTable, "records", .("No patients remain in this group after exclusions."),
                     setdiff(unlist(medianTable$rowKeys), unique(curves$group)))

      adj_var_display <- if (!is.null(self$options$adjexplanatory) && nzchar(self$options$adjexplanatory)) {
        self$options$adjexplanatory
      } else {
        adj_var
      }

      # Create natural language summaries
      summaries <- lapply(rows, function(r) {
        ci <- if (is.na(r$x0_95lcl) && is.na(r$x0_95ucl)) "" else
          paste0(" ", .fmt(.("(95% CI {lower} to {upper})"),
            lower = if (is.finite(r$x0_95lcl)) round(r$x0_95lcl, 1) else .("not estimable"),
            upper = if (is.finite(r$x0_95ucl)) round(r$x0_95ucl, 1) else .("not estimable")))
        quantity <- if (is_cr) .("adjusted median time to the event of interest") else .("adjusted median survival")
        description <- if (is.finite(r$median))
          .fmt(.("For {variable} = {level}, {quantity} is {median}{ci} {unit}."),
               variable = htmltools::htmlEscape(adj_var_display), level = htmltools::htmlEscape(r$factor), quantity = quantity,
               median = round(r$median, 1), ci = ci, unit = private$.timeUnitLabel())
        else
          .fmt(.("For {variable} = {level}, {quantity} is not reached{ci}; times are in {unit}."),
               variable = htmltools::htmlEscape(adj_var_display), level = htmltools::htmlEscape(r$factor), quantity = quantity,
               ci = ci, unit = private$.timeUnitLabel())
        if (is.na(r$median)) {
          description <- paste0(description, "\n", .("Note:"), " ",
            if (is_cr)
              .("The adjusted cumulative-incidence curve for this group does not reach 1/2 during the observation period, so this median is undefined.")
            else
              .("The adjusted survival curve for this group does not drop below 1/2 during the observation period, so this median is undefined."))
        }
        description
      })

      # Add general interpretation
      medianSummary <- c(
        unlist(summaries),
        if (is_cr)
          .("This median is the time when the adjusted cumulative incidence of the event of interest reaches 50%.")
        else
          .("The median survival time is when adjusted survival reaches 50%."),
        private$.adjustedEstimandNote(method, private$.isCompetingRisk())
      )

      self$results$adjustedMedianSummary$setContent(paste(medianSummary, collapse = "<br><br>"))
      medianTable$setNote("estimand", private$.adjustedEstimandNote(method, private$.isCompetingRisk()))
      medianTable$setNote(
        "counts",
        .("Records and observed events are counts in the data, not properties of the adjusted curve."))
      if (identical(method, "conditional"))
        medianTable$setNote(
          "ci_method",
          .("Confidence intervals use the log transformation (conf.type='log'); the median CI is the Brookmeyer-Crowley inversion of that pointwise band."))
      private$.landmarkNote(medianTable)
      private$.adjustedCurveEndNote(medianTable, curves, mydata)
      invisible(NULL)
    }


      ,
    # Cleaned column name -> the name the clinician gave the column.
    .displayNames = function(cleaneddata) {
      tryCatch({
        lb <- labelled::var_label(cleaneddata$mydata_labelled)
        lb <- lb[!vapply(lb, is.null, logical(1))]
        stats::setNames(as.character(unlist(lb)), names(lb))
      }, error = function(e) NULL)
    }

      ,
    # .conditioningNote() under the main table, which is a kable and has no setNote().
    .mainTableNote = function(cox_model, cleaneddata) {
      note <- private$.conditioningNote(.coefConditions(
        cox_model, cleaneddata$cleanData, private$.displayNames(cleaneddata)))
      if (is.null(note)) return("")
      paste0("<p>", htmltools::htmlEscape(note), "</p>")
    }

      ,
    # Rows of the finalfit table that are not a variable's single hazard ratio: the
    # variables an interaction conditions, and the interaction rows themselves.
    .interactionRowLabels = function(cox_model, cleaneddata) {
      cond <- .coefConditions(cox_model, cleaneddata$cleanData,
                              private$.displayNames(cleaneddata))
      c(names(cond$terms), cond$interaction_labels)
    }

      ,
    # R2 release repair: annotations and every design-matrix row travel inside
    # the exported image, including conditional main effects and interaction ratios.
    # Third-party forests round tiny effects to zero or cannot scale a
    # nonfinite interval. Reuse our labelled plot in those cases.
    .useCoefficientForest = function(model) {
      if (length(.interactionTermNames(model)) > 0) return(TRUE)
      # ggforest prints raw design names, including collision-safe aliases.
      if (identical(self$options$sty, "t3") &&
          any(startsWith(names(model$assign), "coxTerm"))) return(TRUE)
      private$.forestNeedsScientific(model)
    }
      ,
    .forestNeedsScientific = function(model) {
      ci <- summary(model)$conf.int
      if (is.null(ci)) return(FALSE)
      limits <- ci[, c(1L, 3L, 4L), drop = FALSE]
      any(limits < .005 | limits >= 1e6, na.rm = TRUE)
    }
      ,
    .interactionForestCaption = function(model, cleaneddata) {
      if (!length(.interactionTermNames(model))) {
        if (!private$.forestNeedsScientific(model)) return("")
        return(.("Very small or large hazard ratios and confidence limits are shown in scientific notation. Intervals outside the numeric range cannot be plotted."))
      }
      cond <- .coefConditions(model, cleaneddata$cleanData,
                              private$.displayNames(cleaneddata))
      paste(private$.conditioningNote(cond),
        .("Interaction rows show ratios of hazard ratios, not subgroup hazard ratios. Main-effect rows are conditional on the values shown."))
    }
      ,
    .interactionForestPlot = function(model, cleaneddata, ggtheme, theme) {
      sm <- summary(model)$coefficients
      beta <- sm[, "coef"]
      se <- sm[, if ("robust se" %in% colnames(sm)) "robust se" else "se(coef)"]
      z <- stats::qnorm(.975)
      display <- private$.displayNames(cleaneddata)
      terms <- private$.coefTerms(model, display)
      cond <- .coefConditions(model, cleaneddata$cleanData, display)
      label <- vapply(seq_along(terms), function(i) {
        tt <- terms[[i]]
        text <- switch(tt$kind,
          level = .fmt(.("{variable}: {level} (vs {reference})"),
            variable = tt$var, level = tt$level, reference = tt$ref),
          continuous = .fmt(.("{variable} (per 1-unit increase)"), variable = tt$var),
          contrast = .fmt(.("{variable} ({contrast} contrast)"),
            variable = tt$var, contrast = tt$suffix),
          interaction = .fmt(.("{variable} (ratio of hazard ratios)"), variable = tt$var),
          tt$var)
        if (nzchar(cond$coef[i]))
          text <- .fmt(.("{effect}, at {conditions}"), effect = text, conditions = cond$coef[i])
        paste(strwrap(text, width = 60), collapse = "\n")
      }, character(1))
      df <- data.frame(term = rownames(sm), estimate = unname(exp(beta)),
        lower = unname(exp(beta - z * se)), upper = unname(exp(beta + z * se)),
        label = label, stringsAsFactors = FALSE)
      df$estimable <- is.finite(beta) & is.finite(se)
      df$drawable <- df$estimable & !private$.hrOutside(df$estimate) &
        !private$.hrOutside(df$lower) & !private$.hrOutside(df$upper)
      df$reason <- ifelse(df$estimable, .("Outside plotting range"), .("Not estimable"))
      df$row <- factor(df$term, levels = rev(df$term))
      df$effect <- vapply(terms, function(tt) if (tt$kind == "interaction")
        .("Ratio of hazard ratios") else .("Hazard ratio"), character(1))
      plot_label <- function(value) {
        text <- private$.hrText(value)
        ordinary <- is.finite(value) & value >= .005 & value < 1e6
        text[ordinary] <- sprintf("%.3g", value[ordinary])
        text
      }
      values <- ifelse(df$estimable, sprintf("%s [%s, %s]",
        plot_label(df$estimate), plot_label(df$lower), plot_label(df$upper)),
        .("Not estimable"))
      labels <- stats::setNames(paste(df$label, values, sep = "\n"), df$term)
      p <- ggplot2::ggplot(df, ggplot2::aes(x = estimate, y = row, colour = effect)) +
        ggplot2::geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
        ggplot2::geom_segment(data = df[df$drawable, , drop = FALSE],
          ggplot2::aes(x = lower, xend = upper, yend = row)) +
        ggplot2::geom_point(data = df[df$drawable, , drop = FALSE], size = 2) +
        ggplot2::geom_text(data = df[!df$drawable, , drop = FALSE],
          ggplot2::aes(x = 1, label = reason), hjust = "inward", show.legend = FALSE) +
        ggplot2::scale_x_log10() +
        ggplot2::scale_y_discrete(labels = labels, drop = FALSE) +
        ggtheme + ggplot2::labs(y = NULL, colour = NULL,
          title = .("Cox model coefficients"),
          x = .("Exponentiated coefficient (95% CI, log scale)"),
          caption = paste(strwrap(private$.interactionForestCaption(model, cleaneddata),
                                  width = 95), collapse = "\n")) +
        ggplot2::theme(plot.caption = ggplot2::element_text(size = 8, hjust = 0),
                       plot.caption.position = "plot", legend.position = "bottom")
      if (!is.null(theme$palette))
        p <- p + ggplot2::scale_colour_manual(values = jmvcore::colorPalette(
          length(unique(df$effect)), theme$palette))
      p
    }
      ,
    # The row label of one coefficient in the Cox and Fine-Gray tables, as whole
    # translatable phrases (the sprintf/paste0 fragments left "vs", "contrast",
    # "(interaction)" and ", at" in English).
    .termLabel = function(tt, condition = "") {
      text <- switch(tt$kind,
        level = .fmt(.("{variable}: {level} (vs {reference})"),
          variable = tt$var, level = tt$level, reference = tt$ref),
        continuous = .fmt(.("{variable} (per 1-unit increase)"), variable = tt$var),
        contrast = .fmt(.("{variable} ({contrast} contrast)"),
          variable = tt$var, contrast = tt$suffix),
        interaction = .fmt(.("{variable} (interaction)"), variable = tt$var),
        tt$var)
      if (nzchar(condition)) .fmt(.("{effect}, at {conditions}"), effect = text, conditions = condition)
      else text
    }
      ,
    # Recover variable / level / reference for each coefficient of a coxph.
    #
    # The rows of summary(coxph)$coefficients are DESIGN-MATRIX columns, not
    # variables: "stageIV" is level IV of `stage` measured against `stage`'s
    # reference level, and janitor::clean_names() has already renamed the column
    # the clinician actually chose. Printing that string raw produced
    # "For stageIV ... 653.4 % increase in hazard for each unit increase in
    # stageIV" -- a per-unit slope claim about a contrast that has no units,
    # attached to a comparison that was never named.
    #
    # The string cannot be split back apart, because a level may repeat the term
    # name ("treatmentTreatment A"). The fitted object carries the answer:
    #   $assign     named list, term -> coefficient indices
    #   $contrasts  named only for terms that got one; ABSENT => continuous
    #               (a logical predictor has an entry here but none in $xlevels)
    #   $xlevels    the levels; [1] is the reference under treatment contrasts
    # coxph is fitted with x/y/model = TRUE, and the Fine-Gray branch is still a
    # coxph, so all three are always present.
    .coefTerms = function(cox_model, display = NULL) {
      nms  <- names(stats::coef(cox_model))
      amap <- cox_model$assign
      ctr  <- cox_model$contrasts
      xl   <- cox_model$xlevels

      # $assign carries the term as written in the formula, i.e. BACKTICKED for
      # a non-syntactic name (`my stage`), while $contrasts / $xlevels are keyed
      # on the bare name. Without this the lookup returns NULL and every level
      # silently degrades to the unnamed-contrast branch.
      bare  <- function(t) gsub("^`|`$", "", t)
      shown <- function(t) {
        t <- bare(t)
        if (!is.null(display) && t %in% names(display)) unname(display[[t]]) else t
      }

      term_of <- rep(NA_character_, length(nms))
      pos_in  <- rep(NA_integer_, length(nms))
      if (is.list(amap)) {
        for (tm in names(amap)) {
          idx <- amap[[tm]]
          idx <- idx[idx >= 1L & idx <= length(nms)]
          term_of[idx] <- tm
          pos_in[idx]  <- seq_along(idx)
        }
      }

      lapply(seq_along(nms), function(i) {
        tm <- term_of[i]
        if (is.na(tm))
          return(list(kind = "unknown", var = nms[i]))
        if (grepl(":", tm, fixed = TRUE)) {
          # Name the LEVEL of each crossed component. A 3-level factor crossed
          # with a 2-level one contributes two coefficients that share the same
          # term, so a term-only label prints the same string twice with
          # different hazard ratios beside it. Coefficient names are
          # paste0(term, level) joined by ":", and a level can itself contain a
          # colon, so the name is matched against every combination of levels
          # instead of being split; fall back to the bare terms on no match.
          comps <- strsplit(tm, ":", fixed = TRUE)[[1]]
          combos <- expand.grid(
            lapply(comps, function(cmp) { lv <- xl[[bare(cmp)]]; if (is.null(lv)) "" else lv }),
            stringsAsFactors = FALSE)
          hit <- match(nms[i], do.call(paste, c(unname(Map(paste0, comps, combos)), sep = ":")))
          lab <- if (!is.na(hit)) {
            vapply(seq_along(comps), function(k) {
              lv <- combos[hit, k]
              if (nzchar(lv)) sprintf("%s: %s", shown(comps[k]), lv) else shown(comps[k])
            }, character(1))
          } else {
            vapply(comps, shown, character(1))
          }
          return(list(kind = "interaction", var = paste(lab, collapse = " \u00D7 ")))
        }
        u <- bare(tm)
        if (!(u %in% names(ctr)))
          return(list(kind = "continuous", var = shown(tm)))
        lv <- xl[[u]]
        # Gate on treatment contrasts. An ORDERED factor gets contr.poly, whose
        # coefficients are .L/.Q polynomial trends -- still nlevels-1 of them,
        # so a positional level lookup would confidently print the WRONG
        # reference level. Obviously wrong beats subtly wrong; keep the gate.
        if (identical(unname(ctr[[u]]), "contr.treatment") &&
            !is.null(lv) && length(amap[[tm]]) == length(lv) - 1L)
          return(list(kind = "level", var = shown(tm),
                      level = lv[pos_in[i] + 1L], ref = lv[1L]))
        # Coefficient names are paste0(term, suffix), so substring is safe where
        # sub("^term", ...) would treat a term containing regex metacharacters
        # as a pattern.
        if (is.null(lv))   # logical predictor: contrast, but no levels recorded
          return(list(kind = "level", var = shown(tm),
                      level = substring(nms[i], nchar(tm) + 1L), ref = "FALSE"))
        list(kind = "contrast", var = shown(tm),
             suffix = substring(nms[i], nchar(tm) + 1L))
      })
    }
      ,
    ## Adjusted Cox ----
    .adjustedCox = function(results, cox_model) {
      mydata <- results$cleanData
      adj_var <- results$adjexplanatory_name

      # Get Cox model summary
      cox_summary <- summary(cox_model)
      is_cr <- private$.isCompetingRisk()
      effect_name <- if (is_cr) .("subdistribution hazard ratio") else .("hazard ratio")

      # Create metrics summary
      concordance_line <- if (is_cr) {
        paste0(.("Concordance is not reported for the Fine-Gray pseudo-row fit; use a cause- and horizon-specific validation measure."), "<br>")
      } else {
        paste0(.fmt(.("Concordance: {value} (SE = {se})"), value = round(cox_summary$concordance[1], 3), se = round(cox_summary$concordance[2], 3)), "<br>")
      }
      if (is.null(cox_summary$coefficients) || nrow(cox_summary$coefficients) == 0L) {
        return(invisible(NULL))
      }

      test_lines <- if (is_cr) {
        robust_score <- if (!is.null(cox_summary$robscore))
          paste0(.fmt(.("Robust score test = {stat}, df = {df}, p = {p}"), stat = round(cox_summary$robscore[1], 2), df = cox_summary$robscore[2], p = format.pval(cox_summary$robscore[3], digits = 3)), "<br>")
        else ""
        paste0(
          .fmt(.("Robust Wald test = {stat}, df = {df}, p = {p}"), stat = round(cox_summary$waldtest[1], 2), df = cox_summary$waldtest[2], p = format.pval(cox_summary$waldtest[3], digits = 3)), "<br>",
          robust_score,
          .("Likelihood-ratio and ordinary score tests are omitted because Fine-Gray expansion creates correlated pseudo-rows."), "<br>")
      } else {
        paste0(
          .fmt(.("Likelihood ratio test = {stat}, df = {df}, p = {p}"), stat = round(cox_summary$logtest[1], 2), df = cox_summary$logtest[2], p = format.pval(cox_summary$logtest[3], digits = 3)), "<br>",
          .fmt(.("Wald test = {stat}, df = {df}, p = {p}"), stat = round(cox_summary$waldtest[1], 2), df = cox_summary$waldtest[2], p = format.pval(cox_summary$waldtest[3], digits = 3)), "<br>",
          .fmt(.("Score test = {stat}, df = {df}, p = {p}"), stat = round(cox_summary$sctest[1], 2), df = cox_summary$sctest[2], p = format.pval(cox_summary$sctest[3], digits = 3)), "<br>")
      }
      tCoxtext2 <- paste0("<br><b>", .("Model Metrics:"), "</b><br>", concordance_line, test_lines)

      if (self$options$uselandmark) {
        landmark <- jmvcore::toNumeric(self$options$landmark)
        tCoxtext2 <- paste0(tCoxtext2, private$.landmarkDisclosure(landmark))
      }

      self$results$adjustedCoxText$setContent(tCoxtext2)

      # Extract hazard ratios and CIs BY COLUMN NAME, never by position.
      #
      # summary(coxph)$coefficients has 5 columns for an ordinary fit
      #   coef | exp(coef) | se(coef) | z | Pr(>|z|)
      # but SIX for a clustered/robust fit (as used for Fine-Gray):
      #   coef | exp(coef) | se(coef) | robust se | z | Pr(>|z|)
      #
      # Indexing positionally therefore silently reported the Z STATISTIC as the
      # p-value whenever clustering was in play -- which is how a "p-value" of
      # -11.5 reaches the screen -- and built the confidence interval from the
      # NAIVE standard error, ignoring the robust one the model was fitted to
      # produce, so the intervals were too narrow as well.
      cf <- cox_summary$coefficients
      cn <- colnames(cf)

      col_coef <- if ("coef" %in% cn) "coef" else 1L
      # Prefer the robust SE when the model carries one.
      col_se   <- if ("robust se" %in% cn) "robust se" else
                  if ("se(coef)" %in% cn) "se(coef)" else 3L
      col_p    <- if ("Pr(>|z|)" %in% cn) "Pr(>|z|)" else
                  if ("Pr(>|t|)" %in% cn) "Pr(>|t|)" else ncol(cf)

      .beta <- cf[, col_coef]
      .se   <- cf[, col_se]
      .p    <- cf[, col_p]

      # qnorm(0.975), not 1.96: finalfit builds the main table's intervals with
      # the exact quantile, and this table is now required to agree with it.
      .z <- stats::qnorm(0.975)
      coef_matrix <- cbind(
        exp(.beta),                       # HR
        exp(.beta - .z * .se),            # Lower CI
        exp(.beta + .z * .se),            # Upper CI
        .p                                # p-value
      )

      # Render variable + level from the fitted object, never the raw
      # coefficient string. mydata_labelled carries janitor's cleaned name ->
      # the clinician's original column name for EVERY column, so strata and
      # interaction components are covered too.
      display <- private$.displayNames(results)
      terms <- private$.coefTerms(cox_model, display)
      # What each coefficient is conditional on, when it belongs to an interaction.
      cond <- .coefConditions(cox_model, mydata, display)

      # Create Cox table
      coxTable <- self$results$adjustedCoxTable
      private$.layoutFitted("adjustedCoxTable", cox_model, rownames(cf))
      coxTable$setNote(
        "effect",
        if (is_cr)
          .("Effects are Fine-Gray subdistribution hazard ratios for the event of interest; they are not cause-specific hazard ratios or cumulative-risk ratios.")
        else
          .("Effects are Cox proportional-hazards ratios."))
      cond_note <- private$.conditioningNote(cond)
      if (!is.null(cond_note)) coxTable$setNote("conditioning", .rocLabel(cond_note, note = TRUE))

      estimable <- is.finite(.beta) & is.finite(.se)
      intervals <- private$.hrInterval(coef_matrix[, 1], coef_matrix[, 2], coef_matrix[, 3])
      for (i in seq_len(nrow(coef_matrix))) {
        tt <- terms[[i]]
        var_label <- private$.termLabel(tt, cond$coef[i])
        est_ok <- estimable[i]
        vals <- list(
          Variable = .rocLabel(var_label, note = FALSE),
          HR = if (est_ok) intervals[i] else "",
          Pvalue = if (is.finite(.p[i])) .p[i] else NA_real_
        )
        key <- rownames(cf)[i]
        .fillRow(coxTable, key, vals)
        if (!est_ok) {
          .footnoteMissingCells(
            coxTable, key, list(HR = NA_real_, Pvalue = vals$Pvalue),
            if (is.na(.beta[i]))
              .("Not estimable: this coefficient is aliased (redundant or an empty combination of levels).")
            else .("Not estimable")
          )
        } else if (any(private$.hrOutside(coef_matrix[i, 1:3]))) {
          coxTable$addFootnote(rowKey = key, col = "HR", note = private$.hrRangeNote())
        }
      }
      .blankOpenRows(coxTable, "HR", .("No patients remain in this group after exclusions."))

      # Interpretive summary. adjustedCoxSummary is type: Html, i.e. a raw-HTML
      # sink, and variable names and factor levels come from imported .csv/.omv
      # data -- escape both.
      .esc <- function(x) htmltools::htmlEscape(as.character(x))
      .ci <- function(i) {
        if (!estimable[i]) return(.("Not estimable"))
        .esc(sub("[)]$", ", 95% CI)", intervals[i]))
      }

      coxSummary <- vapply(seq_len(nrow(coef_matrix)), function(i) {
        tt <- terms[[i]]
        v  <- .esc(tt$var)
        at <- .esc(cond$coef[i])
        # An interaction partner cannot be "held constant" away: the HR depends on
        # its value, so the sentence states the value this HR belongs to.
        if (nzchar(at)) return(switch(
          tt$kind,
          level = .fmt(
            .("For {variable} = {level} compared with {variable} = {reference}, the adjusted {effect} is {estimate} at {conditions}, with the other covariates in the model held constant. This is not an overall effect, because {variable} is in an interaction."),
            variable = v, level = .esc(tt$level), reference = .esc(tt$ref), effect = effect_name, estimate = .ci(i), conditions = at),
          continuous = .fmt(
            .("For {variable}, the adjusted {effect} is {estimate} per 1-unit increase in {variable} at {conditions}, with the other covariates in the model held constant. This is not an overall effect, because {variable} is in an interaction."),
            variable = v, effect = effect_name, estimate = .ci(i), conditions = at),
          interaction = .fmt(
            .("For the interaction {variable}, the adjusted {effect} is {estimate} at {conditions}. This is a ratio of hazard ratios (how one variable's effect differs across the other), not the effect for any single group."),
            variable = v, effect = effect_name, estimate = .ci(i), conditions = at),
          .fmt(.("For {variable}, the adjusted {effect} is {estimate} at {conditions}."),
               variable = v, effect = effect_name, estimate = .ci(i), conditions = at)
        ))
        switch(
          tt$kind,
          level = .fmt(
            .("For {variable} = {level} compared with {variable} = {reference}, the adjusted {effect} is {estimate}, holding the other covariates in the model constant."),
            variable = v, level = .esc(tt$level), reference = .esc(tt$ref), effect = effect_name, estimate = .ci(i)),
          continuous = .fmt(
            .("For {variable}, the adjusted {effect} is {estimate} per 1-unit increase in {variable}, holding the other covariates in the model constant."),
            variable = v, effect = effect_name, estimate = .ci(i)),
          contrast = .fmt(
            .("For the {variable} {contrast} contrast, the adjusted {effect} is {estimate}. {variable} is an ordered factor, so this is a polynomial trend across its levels, not a comparison with one reference level."),
            variable = v, contrast = .esc(tt$suffix), effect = effect_name, estimate = .ci(i)),
          interaction = .fmt(
            .("For the interaction {variable}, the adjusted {effect} is {estimate}. This is a ratio of hazard ratios (how one variable's effect differs across the other), not the effect for any single group."),
            variable = v, effect = effect_name, estimate = .ci(i)),
          # Term not resolvable from the model: state the estimate and claim
          # nothing about what a change in it would mean.
          .fmt(.("For {variable}, the adjusted {effect} is {estimate}."), variable = v, effect = effect_name, estimate = .ci(i))
        )
      }, character(1))

      # The old closing line quoted "(hr-1)*100 % increase in hazard" per row.
      # It is only defensible for a continuous per-unit slope, it turned HR 7.53
      # into "653.4 % increase", and the HR with its CI already carries the
      # magnitude on the scale the model estimated. Deleted, not reworded.
      coxSummary <- c(
        coxSummary,
        if (is_cr)
          .("A subdistribution hazard ratio above 1 corresponds to greater cumulative incidence over follow-up under the Fine-Gray model. It is not a cause-specific event-rate ratio or a cumulative-risk ratio.")
        else
          .("A hazard ratio above 1 means a higher instantaneous event rate and below 1 a lower one. It is a rate ratio, not a ratio of cumulative risks and not a difference in survival time."),
        .("All estimates are mutually adjusted for the other variables in this model. These are associations observed in these data.")
      )

      self$results$adjustedCoxSummary$setContent(paste(coxSummary, collapse = "<br><br>"))

      # Proportional hazards check if requested. The test is rows of adjustedCoxPHTable;
      # the Preformatted adjustedCoxPH is kept for the failure message only.
      # hidden-result: adjustedCoxPH holds only the message of a failed test, known after the calculation
      if (self$options$ph_cox) {
        if (is_cr)
          self$results$adjustedCoxPHTable$setTitle(.("Proportional Subdistribution Hazards Assumption"))
        zph <- tryCatch(survival::cox.zph(cox_model), error = function(e) e)
        if (inherits(zph, "error")) {
          self$results$adjustedCoxPH$setVisible(TRUE)
          self$results$adjustedCoxPH$setContent(
            .fmt(.("Proportional hazards test could not be computed: {msg}"), msg = zph$message)
          )
        } else {
          .fillCoxZphTable(self$results$adjustedCoxPHTable, zph, private$.displayNames(private$.cleandata()))
          self$results$adjustedCoxPHTable$setNote("ph",
            .("A non-significant test is <i>no evidence of a violation</i>, which is not the same as confirming proportional hazards holds. GLOBAL is the joint test across all terms."))
        }
      }
    }



,
    ## Final Fit ----
.final_fit2 = function() {

  # Never print a second, different model in competing-risks mode.
  #
  # The central model here is Fine-Gray (subdistribution hazards, fitted on
  # finegray()-expanded data with subject-clustered robust variance). This
  # function, however, collapses "Competing" to 0 below and hands the result to
  # finalfit, which fits an ordinary CAUSE-SPECIFIC Cox model -- a different
  # estimand answering a different question. Both were then displayed in the
  # same panel: the Fine-Gray clinical narrative was prepended onto a
  # cause-specific hazard-ratio table, and the model-metrics line underneath
  # carried the Fine-Gray concordance. On simulated data where a covariate
  # raises only the competing hazard this printed sHR 0.29 as HR 0.90.
  #
  # There is no way to label this out of trouble: two estimands in one table is
  # a reader trap. The Fine-Gray results above are the competing-risks answer.
  if (private$.isCompetingRisk()) {
    private$.addHtmlMessage(
      "info",
      .("Fine-Gray subdistribution model"),
      .("Competing-risks mode reports subdistribution hazard ratios (sHRs). They describe association with the cumulative incidence of the event of interest and are not cause-specific hazard ratios. To obtain cause-specific hazard ratios, set the survival type to cause-specific.")
    )

    # Report the central Fine-Gray fit directly. The previous safety guard
    # correctly suppressed finalfit's second, cause-specific Cox refit, but it
    # also returned without rendering ANY coefficient table unless the user
    # happened to request adjusted-survival summaries. A default competing-risk
    # analysis therefore fitted a model and showed no model estimates.
    fg_model <- private$.cox_model()
    if (is.null(fg_model)) return(invisible(NULL))

    sm <- summary(fg_model)
    cf <- sm$coefficients
    if (is.null(cf) || nrow(cf) == 0L) return(invisible(NULL))
    cn <- colnames(cf)
    coef_col <- if ("coef" %in% cn) "coef" else 1L
    se_col <- if ("robust se" %in% cn) "robust se" else
              if ("se(coef)" %in% cn) "se(coef)" else 3L
    p_col <- if ("Pr(>|z|)" %in% cn) "Pr(>|z|)" else ncol(cf)
    z <- stats::qnorm(0.975)

    cleaneddata <- private$.cleandata()
    display <- private$.displayNames(cleaneddata)
    term_labels <- private$.coefLabels(fg_model, cleaneddata$cleanData, display)

    beta <- cf[, coef_col]
    se <- cf[, se_col]
    p_vals <- cf[, p_col]
    ok_fg <- is.finite(beta) & is.finite(se)
    shr_col <- ifelse(ok_fg, private$.hrInterval(exp(beta), exp(beta - z * se),
                                                exp(beta + z * se)), "")
    p_str <- ifelse(ok_fg & is.finite(p_vals), format.pval(p_vals, digits = 3, eps = 0.001), "")
    fg_table <- data.frame(
      term_labels,
      shr_col,
      p_str,
      stringsAsFactors = FALSE
    )
    names(fg_table) <- c(.("Variable"), .("sHR (95% CI)"), .("p-value"))
    private$.fillMainTable(fg_table, rownames(cf), fg_model)
    self$results$fittedTable$setNote(
      "fg_aliased",
      if (any(!ok_fg)) .("Blank rows are aliased (redundant or empty combinations of levels) and are not estimable.")
    )
    self$results$text$setContent(private$.mainTableNote(fg_model, cleaneddata))
    self$results$text2$setContent(paste0(
      "<p><b>", .("Fine-Gray subdistribution hazards model."), "</b> ",
      .("Confidence intervals and p-values use the subject-clustered robust variance."), " ",
      .("An sHR is not a risk ratio and does not quantify a cause-specific hazard."), "</p>",
      if (isTRUE(self$options$uselandmark)) private$.landmarkDisclosure(self$options$landmark) else ""))
    return(invisible(NULL))
  }

  # Retrieve cleaned data and variable information
  cleaneddata <- private$.cleandata()

  # Extract necessary data components
  mydata <- cleaneddata$cleanData

  # Ensure outcome is numeric for finalfit compatibility
  if (is.factor(mydata$myoutcome)) {
    if ("Event" %in% levels(mydata$myoutcome)) {
      mydata$myoutcome <- as.numeric(mydata$myoutcome == "Event")
    } else if (nlevels(mydata$myoutcome) == 2) {
      mydata$myoutcome <- as.numeric(mydata$myoutcome == levels(mydata$myoutcome)[2])
    } else {
      private$.addHtmlMessage(
        "warning",
        .("Model selection requires binary outcome"),
        .("Model selection requires a binary outcome; no selection performed. Consider using cause-specific coding for competing risks.")
      )
      return(NULL)
    }
  }

  # Extract variable names
  myexplanatory <- NULL
  if (!is.null(self$options$explanatory)) {
    myexplanatory <- as.vector(cleaneddata$myexplanatory_labelled)
  }

  mycontexpl <- NULL
  if (!is.null(self$options$contexpl)) {
    mycontexpl <- as.vector(cleaneddata$mycontexpl_labelled)
  }

  # Combine all explanatory variables (+ interaction terms)
  explanatory_formula <- c(myexplanatory, mycontexpl)

  # Carry stratification into the *displayed* model.
  #
  # This table used to be fitted with no strata term whatever the user chose,
  # while cox.zph and the footer below described a stratified fit. A single
  # report then claimed the model was stratified by, say, treatment and stage
  # and simultaneously printed hazard ratios *for* treatment and stage --
  # impossible, since a stratified variable is absorbed into the baseline
  # hazard and has no coefficient. The give-away was the likelihood ratio df,
  # which counted the strata as covariates.
  strata_ff <- NULL
  if (isTRUE(self$options$use_stratify) && !is.null(self$options$stratvar)) {
    strata_ff <- as.vector(cleaneddata$mystratvar_labelled)
    strata_ff <- strata_ff[!is.na(strata_ff) & nzchar(strata_ff)]
    if (length(strata_ff) == 0) strata_ff <- NULL
    # `explanatory_formula` is deliberately left intact: a stratified variable
    # still has a meaningful UNIVARIABLE hazard ratio, and dropping it from the
    # table altogether would hide information the unstratified report showed.
    # It is excluded from the multivariable fit only, at the call below.
  }

  # Interaction terms go to the MULTIVARIABLE model only. In `explanatory`
  # finalfit would also fit each one on its own -- Surv ~ A:B with no main
  # effects -- and print those non-hierarchical cell-vs-cell contrasts in the
  # "HR (univariable)" column as if they were interpretable next to the
  # adjusted estimates. finalfit_merge() keeps rows that exist only in the
  # multivariable fit, so the interaction row still appears, with "-" in the
  # univariable column.
  interaction_ff <- character(0)
  if (length(self$options$interactions) > 0) {
    interaction_ff <- .interactionTermsForFinalfit(cleaneddata$interactions)
  }

  # Prepare the dependent variable formula
  dependent_formula <- "Surv(mytime, myoutcome)"

  private$.checkpoint()


  # Use finalfit to generate nicely formatted Cox regression table
  filled <- FALSE
  tryCatch({
    # `explanatory_multi` keeps the strata out of the univariable column: a
    # univariable fit of `Surv(...) ~ strata(v)` has no covariate at all and
    # would come back empty.
    #
    # cont_cut = 0 stops finalfit re-specifying the model behind our back.
    #
    # finalfit::finalfit() runs
    #   cont_distinct = select(contains(explanatory)) %>% summarise_if(is.numeric, n_distinct) %>% keep(~ .x < cont_cut)
    #   .data = mutate_at(.data, cont_distinct, as.factor)
    # with cont_cut = 5 by default, then fits ITS OWN coxph on the mutated
    # frame. Any numeric covariate with fewer than 5 distinct values -- an
    # ordinal score such as performance status 0/1/2 -- was therefore silently
    # promoted to a factor here while .cox_model() kept it numeric. One report
    # then carried two different models: this table showed two rows for
    # performance_status with LR df = 7, the Adjusted Cox table showed one row
    # with df = 6, and because the adjustment sets differed every SHARED
    # coefficient moved too (gradePoor p .129 vs .127). cont_cut = 0 makes
    # keep(~ .x < 0) match nothing, so finalfit fits exactly the specification
    # the user declared -- the same one .cox_model() fits.
    #
    # It also neutralises the substring match in that select(contains(...)):
    # a column merely CONTAINING an explanatory name could be dragged in and
    # factorised. Do not "tidy away" this argument.
    if (is.null(strata_ff)) {
      .quietly(.finalfitTable(
        .data = mydata,
        dependent = dependent_formula,
        explanatory = explanatory_formula,
        explanatory_multi = c(explanatory_formula, interaction_ff),
        cont_cut = 0,
        condense = FALSE,
        metrics = TRUE
      )) -> tCox
    } else {
      covars_multi <- explanatory_formula[!explanatory_formula %in% strata_ff]

      # Every selected covariate is also a stratification variable, so the
      # multivariable model has nothing left to estimate. finalfit would fail
      # with a formula parser error shown verbatim to the clinician.
      if (length(covars_multi) == 0) {
        private$.addHtmlMessage(
          "warning",
          .("No covariates left to estimate"),
          .("Every selected explanatory variable is also a stratification variable. A stratified variable is absorbed into the baseline hazard and has no hazard ratio, so no multivariable model can be fitted. Remove at least one variable from the stratification list, or add a covariate that is not stratified.")
        )
        return(invisible(NULL))
      }

      .quietly(.finalfitTable(
        .data = mydata,
        dependent = dependent_formula,
        explanatory = explanatory_formula,
        explanatory_multi = c(covars_multi, interaction_ff, paste0("strata(", strata_ff, ")")),
        cont_cut = 0,
        condense = FALSE,
        metrics = TRUE
      )) -> tCox
    }
    # finalfit's condensed cells lose small HRs and limits to "0.00".
    # Format both sets of unrounded estimates, retaining finalfit's p display
    # and the original three descriptive columns, including their labels.
    raw <- tCox[[1]]
    format_hr <- function(start) {
      hr <- suppressWarnings(as.numeric(raw[[start]]))  # "-" for reference levels
      p <- raw[[start + 3L]]
      suffix <- ifelse(is.finite(p), paste0(", p", finalfit::p_tidy(p, 3)), "")
      label <- private$.hrInterval(hr, raw[[start + 1L]], raw[[start + 2L]], suffix)
      ifelse(is.na(hr), "-", label)
    }
    tCox[[1]] <- raw[1:3]
    tCox[[1]][["HR (univariable)"]] <- format_hr(4L)
    tCox[[1]][["HR (multivariable)"]] <- format_hr(8L)

    # Rows present only in the multivariable fit (interactions) carry NA in
    # the count and univariable cells; print them as finalfit's own "-".
    if (is.list(tCox) && is.data.frame(tCox[[1]]))
      tCox[[1]][is.na(tCox[[1]])] <- "-"

    endpoint <- private$.endpointNames()
    names(tCox[[1]]) <- sub("Surv(mytime, myoutcome)",
      sprintf("Surv(%s, %s)", endpoint[1L], endpoint[2L]), names(tCox[[1]]), fixed = TRUE)
    # Unlike main effects, finalfit's interaction rows retain internal
    # coefficient names. Translate the display copy only. The significance
    # summary below still matches the original model coefficient IDs.
    shown <- tCox[[1]]
    crossed <- which(raw[[2]] == "Interaction" & is.na(raw[[3]]))
    if (length(crossed)) {
      display <- private$.displayNames(cleaneddata)[explanatory_formula]
      if (any(names(display) != display, na.rm = TRUE))
        shown[[1]][crossed] <- .displayTerm(shown[[1]][crossed], display)
    }
    # finalfit prints the variable on its first row only.
    first <- !is.na(raw[[1]]) & nzchar(trimws(raw[[1]]))
    private$.fillMainTable(shown, paste0(raw[[1]][first][cumsum(first)], "|", raw[[2]]),
                           private$.cox_model())
    filled <- TRUE
    self$results$text$setContent(private$.mainTableNote(private$.cox_model(), cleaneddata))

    # Extract and format model metrics from finalfit
    metrics_text <- .tidyFinalfitMetrics(unlist(tCox[[2]]))

    # finalfit runs on cleanData after naOmit(), so its own header always reads
    # "Number in dataframe = <N_complete>, Number in model = <N_complete>, Missing = 0".
    # Restore the actual pre-naOmit count and missing count when rows were dropped.
    n_miss <- cleaneddata$n_missing_rows
    n_lm_excl <- cleaneddata$n_landmark_excluded %||% 0L
    if (!is.null(n_miss) && !is.na(n_miss) && (n_miss > 0L || n_lm_excl > 0L)) {
      n_mod <- nrow(mydata)
      n_df  <- n_mod + (if (is.na(n_miss)) 0L else n_miss) + n_lm_excl
      lm_part <- if (n_lm_excl > 0L) sprintf(", Excluded by landmark = %d", n_lm_excl) else ""
      metrics_text <- sub(
        "Number in dataframe = [0-9]+, Number in model = [0-9]+, Missing = [0-9]+",
        sprintf("Number in dataframe = %d, Number in model = %d, Missing = %d%s",
                n_df, n_mod, if (is.na(n_miss)) 0L else n_miss, lm_part),
        metrics_text
      )
    }

    # One C-index per report.
    #
    # finalfit computes its own concordance from its own fit, which differed
    # from the value every other panel shows (Model Performance Metrics, the
    # risk-score summary and the nomogram summary all read
    # summary(.cox_model())$concordance). A single report therefore stated
    # C = 0.591 here and C = 0.572 three panels later, leaving no way to tell
    # which to cite. The .cox_model() fit is the one the rest of the analysis is
    # built on, so its concordance wins and finalfit's is overwritten here.
    conc_model <- tryCatch({
      cm <- private$.cox_model()
      if (is.null(cm)) NULL else summary(cm)$concordance
    }, error = function(e) NULL)

    if (!is.null(conc_model) && length(conc_model) >= 1 && is.finite(conc_model[1])) {
      conc_txt <- if (length(conc_model) >= 2 && is.finite(conc_model[2]))
        sprintf("Concordance = %.3f (SE = %.3f)", conc_model[1], conc_model[2])
      else
        sprintf("Concordance = %.3f", conc_model[1])

      metrics_text <- sub("Concordance = [0-9.]+( \\(SE = [0-9.]+\\))?",
                          conc_txt, metrics_text)
    }

    metrics_text <- .coxMetricsText(metrics_text)

    # Create the model metrics text for text2
    text2_html <- paste0("<br><b>", .("Model Metrics:"), "</b><br>", paste(metrics_text, collapse = "<br>"), "<br>")

    # Add landmark information if used
    if (self$options$uselandmark) {
      landmark <- jmvcore::toNumeric(self$options$landmark)
      text2_html <- paste0(text2_html, private$.landmarkDisclosure(landmark))
    }

    # Set the content for the model metrics
    self$results$text2$setContent(text2_html)

    # Generate natural language summary for multivariable Cox if showSummaries is enabled
    if (self$options$showSummaries) {
      tryCatch({
        # Extract data from finalfit table for summary generation
        cox_table <- tCox[[1]]

        # Significance counting is shared with the clinical summary so the two
        # can no longer report different numbers for the same model. This path
        # counted significant coefficient ROWS but printed the total as a count
        # of VARIABLES, so a model with 3 significant variables across 5 level
        # rows was announced as "5 out of 8 factors".
        .sig <- private$.summariseCoxSignificance(
          cox_table, private$.interactionRowLabels(private$.cox_model(), cleaneddata))
        sig_count       <- .sig$n_sig_vars
        sig_rows        <- .sig$n_sig_rows

        # Count total variables analyzed, as actually carried into the table,
        # less those in an interaction (disclosed separately).
        n_vars <- if (.sig$n_total_vars > 0 || .sig$n_not_ranked > 0) .sig$n_total_vars
                  else length(c(self$options$explanatory, self$options$contexpl))

        # Count events from the data
        cleaneddata <- private$.cleandata()
        mydata <- cleaneddata$cleanData
        n_events <- sum(.eventIndicator(mydata$myoutcome), na.rm = TRUE)

        # Generate summary text
        summary_parts <- list()

        # Overview (exclude stratification variables so count agrees with findings & Clinical Summary)
        non_strata_expl <- if (isTRUE(self$options$use_stratify) && !is.null(self$options$stratvar)) {
          setdiff(self$options$explanatory, self$options$stratvar)
        } else {
          self$options$explanatory
        }
        summary_parts$overview <- .fmt(
          .("This multivariable Cox regression analysis examined {nvars} potential risk factors in patients with {events} events observed during follow-up."),
          nvars = length(c(non_strata_expl, self$options$contexpl)), events = n_events)

        # Key findings
        if (n_vars == 0) {
          # Every variable is in an interaction; nothing to count.
        } else if (sig_count > 0) {
          summary_parts$findings <- paste0(
            "<br><br><b>", .("Key Finding:"), "</b> ",
            if (!is.null(sig_rows) && sig_rows > sig_count)
              .fmt(.("{sig} out of {total} factors showed statistically significant associations with the outcome (p < 0.05), across {rows} coefficient levels."),
                   sig = sig_count, total = n_vars, rows = sig_rows)
            else
              .fmt(.("{sig} out of {total} factors showed statistically significant associations with the outcome (p < 0.05)."),
                   sig = sig_count, total = n_vars)
          )

          # No "strongest predictor" sentence here either; see the clinical summary helper.
          summary_parts$interpretation <- paste0(
            "<br><br><b>", .("Clinical interpretation:"), "</b> ",
            .("Clinical importance cannot be assigned from the hazard-ratio magnitude or p-value alone. Interpret the estimate with its confidence interval, outcome definition, predictor scale, study design, and external evidence. This is an association observed in these data.")
          )
        } else {
          summary_parts$findings <- paste0(
            "<br><br><b>", .("Key Finding:"), "</b> ",
            .fmt(.("No statistically significant associations were identified among the {total} factors examined (all p-values \u2265 0.05)."), total = n_vars), " ",
            .("This does not establish that no association exists; the analysis may lack power to detect one.")
          )
        }
        if (.sig$n_not_ranked > 0)
          summary_parts$not_ranked <- paste0(
            "<br><br>", .("Variables in an interaction are not counted in this summary: their hazard ratios and p-values apply only at the values stated under the table."))

        # Combine all parts into HTML
        full_summary <- paste0(
          "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 15px; border-radius: 5px; margin: 10px 0; border-left: 4px solid #007bff; color: inherit;'>",
          "<p style='margin: 0; line-height: 1.8;'>",
          paste(unlist(summary_parts), collapse = ""),
          "</p>",
          "</div>"
        )

        self$results$multivariableCoxSummary$setContent(full_summary)

      }, error = function(e) {
        # Fail gracefully - summary is optional
        self$results$multivariableCoxSummary$setContent(
          paste0("<p style='color: inherit;'>", .("Summary generation encountered an issue. See detailed results above."), "</p>")
        )
      })
    }

  }, error = function(e) {
    # Fallback error handling if finalfit fails
    error_msg <- paste0(
      "<p style='color: inherit;'><b>", .("Error generating Cox regression table:"), "</b> ",
      htmltools::htmlEscape(conditionMessage(e)),
      "</p><p>", .("Please check your data and variable selections."), "</p>"
    )
    self$results$text$setContent(error_msg)
    if (!filled) self$results$fittedTable$setNote("unavailable", paste(
      .("Error generating Cox regression table:"), .rocLabel(conditionMessage(e), note = TRUE)))
  })
}

        # Natural Language Summary Generation ----
        # Helper Functions for Summary Generation ----
        ,

        # Single source of truth for "how many predictors were significant".
        #
        # Two summaries used to answer this question separately and disagree in
        # the same report -- one said "1 out of 8", the other "5 out of 8", for a
        # model with 3 significant variables spread over 5 coefficient rows. The
        # first read a column named "p" that a finalfit table does not have (the
        # p-value is embedded in the HR string); the second counted coefficient
        # ROWS but printed them against a count of VARIABLES. Both now call this.
        .summariseCoxSignificance = function(cox_table, not_ranked = character(0)) {
            out <- list(n_sig_vars = 0, n_total_vars = 0, n_sig_rows = 0, n_not_ranked = 0,
                        strongest_label = NULL, strongest_hr = NA_real_,
                        strongest_effect = "")
            if (is.null(cox_table) || !is.data.frame(cox_table) || nrow(cox_table) == 0)
                return(out)

            hr_name <- if ("HR (multivariable)" %in% names(cox_table)) "HR (multivariable)"
                       else if ("HR (univariable)" %in% names(cox_table)) "HR (univariable)"
                       else return(out)

            # finalfit prints the variable name on the FIRST row of each block
            # only, so a level row carries "". Reading column 1 directly is why
            # the strongest predictor rendered as an empty name whenever it was
            # not the reference level -- "stage IV" arrived as "".
            var_col <- as.character(cox_table[[1]])
            var_col[is.na(var_col) | !nzchar(trimws(var_col))] <- NA_character_
            for (k in seq_along(var_col))
                if (is.na(var_col[k]) && k > 1) var_col[k] <- var_col[k - 1]

            lvl_col <- if (ncol(cox_table) >= 2) as.character(cox_table[[2]])
                       else rep("", nrow(cox_table))
            hr_txt <- as.character(cox_table[[hr_name]])

            tested_vars <- unique(var_col[!is.na(var_col) & !is.na(hr_txt) &
                                          nzchar(trimws(hr_txt)) & trimws(hr_txt) != "-"])
            # Interaction rows (ratios of HRs) and main effects conditional on an
            # interaction partner are not counted as "factors"; they are disclosed.
            out$n_not_ranked <- length(intersect(tested_vars, not_ranked))
            tested_vars <- setdiff(tested_vars, not_ranked)
            out$n_total_vars <- length(tested_vars)
            sig_vars <- character(0)
            best <- 0

            for (i in seq_along(hr_txt)) {
                txt <- hr_txt[i]
                if (is.na(txt) || !nzchar(trimws(txt)) || identical(trimws(txt), "-")) next
                hr_m <- regmatches(trimws(txt), regexpr(
                  "^[<>]?[0-9]+[.]?[0-9]*([eE][+-]?[0-9]+)?", trimws(txt)))
                p_m  <- regmatches(txt, regexpr("p[=<][0-9.]+", txt))
                if (length(hr_m) == 0 || length(p_m) == 0) next
                hr_val <- suppressWarnings(as.numeric(sub("^[<>]", "", hr_m[1])))
                p_val  <- suppressWarnings(as.numeric(sub("p[=<]", "", p_m[1])))
                if (is.na(hr_val) || is.na(p_val) || p_val >= 0.05) next

                # A variable in an interaction has no single hazard ratio to count or rank.
                if (var_col[i] %in% not_ranked) next
                out$n_sig_rows <- out$n_sig_rows + 1
                if (!is.na(var_col[i])) sig_vars <- c(sig_vars, var_col[i])

                if (hr_val > 0 && abs(log(hr_val)) > best) {
                    best <- abs(log(hr_val))
                    # var_col[i] is still NA when the very first row carried a
                    # blank label (nothing earlier to forward-fill from), which
                    # would render the literal string "NA (level)".
                    lbl <- if (is.na(var_col[i])) trimws(lvl_col[i]) else var_col[i]
                    if (!is.na(var_col[i]) && !is.na(lvl_col[i]) &&
                        nzchar(trimws(lvl_col[i])) &&
                        !grepl("^Mean|^Median", trimws(lvl_col[i])))
                        lbl <- paste0(lbl, " (", trimws(lvl_col[i]), ")")
                    if (!nzchar(lbl)) next
                    out$strongest_label  <- lbl
                    out$strongest_hr     <- hr_val
                    out$strongest_effect <- if (hr_val > 1) .("increased hazard")
                                            else .("decreased hazard")
                }
            }
            out$n_sig_vars <- length(unique(sig_vars))
            out
        }

        ,
        .calculate_nomogram = function() {
            # Builds the rms nomogram (points table + plot) and a plain-language
            # summary of the underlying Cox model for the "Natural Language
            # Summary" output.
            tryCatch({
                if (!requireNamespace("rms", quietly = TRUE)) {
                    self$results$nomogramSummary$setContent(paste0("
                        <p><strong>", .("Nomogram Analysis"), "</strong></p>
                        <p>", .("The 'rms' package is required for nomogram generation but is not available."), "</p>
                        <p>", .("Please install it using:"), " <code>install.packages('rms')</code></p>
                        <p>", .("Nomograms provide visual tools for calculating individual risk predictions from multivariable models."), "</p>
                    "))
                    return()
                }

                # Central Cox model (same model the rest of the analysis uses)
                cox_model <- private$.cox_model()

                if (is.null(cox_model)) {
                    self$results$nomogramSummary$setContent(
                        .("Unable to generate nomogram: the Cox model could not be fitted. See the warnings above (for example, too few events or invalid survival times)."))
                    return()
                }

                # Construct the actual nomogram (populates the scoring guide and
                # the nomogram plot via private$.nom_object). Degrade gracefully
                # if rms cannot build a nomogram for this particular model.
                nomogram_ok <- tryCatch({
                    private$.nomogram(cox_model)
                    !is.null(private$.nom_object)
                }, error = function(e) {
                    if (identical(e$code, "restart")) stop(e)  # .nomogram() checkpoints
                    FALSE
                })

                # Assemble a model-specific natural-language summary. Predictor
                # display names come from user data labels, so they are HTML-
                # escaped before being placed into this type:Html output.
                cleaneddata <- private$.cleandata()
                nom_display <- private$.displayNames(cleaneddata)
                predictors <- c(cleaneddata$myexplanatory_labelled,
                                cleaneddata$mycontexpl_labelled)
                predictors <- predictors[!is.na(predictors) & nzchar(predictors)]

                # Stratification variables are NOT predictors of this nomogram.
                # They are absorbed into separate baseline hazards and carry no
                # coefficient, so listing them told the reader to look for point
                # scales the nomogram does not and cannot have.
                strat_nom <- if (isTRUE(self$options$use_stratify))
                    cleaneddata$mystratvar_labelled else NULL
                strat_nom <- strat_nom[!is.na(strat_nom) & nzchar(strat_nom)]
                if (length(strat_nom) > 0)
                    predictors <- setdiff(predictors, strat_nom)

                pred_labels <- .displayTerm(predictors, nom_display)
                strat_labels <- .displayTerm(strat_nom, nom_display)

                pred_html <- if (length(pred_labels))
                    paste0("<li>", htmltools::htmlEscape(pred_labels), "</li>", collapse = "")
                else
                    paste0("<li>", .("(none specified)"), "</li>")

                # No point-to-risk scale is drawn for a stratified model (avail_html
                # says why), so "applies within a stratum" would contradict it.
                strat_html <- if (length(strat_labels) > 0 && length(strat_nom) == 0)
                    paste0("<p><b>", .("Stratification variables (not shown on the nomogram):"),
                           "</b> ", htmltools::htmlEscape(paste(strat_labels, collapse = ", ")),
                           ". ", .("These define separate baseline hazards and have no point scale, so the nomogram applies within a stratum."), "</p>")
                else ""

                # Fine-Gray's n counts expanded pseudo-rows, not patients.
                # Its ordinary Cox concordance is not patient discrimination.
                is_cr <- private$.isCompetingRisk()
                n_patients <- nrow(cleaneddata$cleanData)
                n_events <- sum(.eventIndicator(cleaneddata$cleanData$myoutcome), na.rm = TRUE)
                cidx <- if (is_cr) NA_real_ else tryCatch(
                  unname(summary(cox_model)$concordance[1]), error = function(e) NA_real_)
                cidx_html <- if (is.na(cidx)) .("not available") else sprintf("%.2f", cidx)

                nom_times <- private$.nom_times
                horizon_txt <- if (length(nom_times))
                    paste(paste(nom_times, private$.timeUnitLabel()), collapse = ", ")
                else .("the requested timepoints")

                avail_html <- if (nomogram_ok)
                    paste0("<p style='color: inherit;'>", .("The point-scoring guide and the nomogram plot are shown below."), "</p>")
                else if (length(strat_nom) > 0)
                    # Deliberately withheld, not a failure -- distinguish the two
                    # so the reader does not go looking for a plot that should
                    # never appear for this model.
                    paste0("<p style='color: inherit;'>", .("No nomogram is drawn for a stratified model: each stratum has its own baseline hazard, so a single point-to-risk scale would be wrong for patients outside whichever stratum it was drawn from."), "</p>")
                else
                    paste0("<p style='color: inherit;'>", .("The nomogram plot could not be constructed for this model; the summary above still describes the fitted model."), "</p>")

                summary_html <- paste0(
                    "<div style='font-family: -apple-system, BlinkMacSystemFont, \"Segoe UI\", Roboto, sans-serif; line-height: 1.6; max-width: 820px;'>",
                    "<p>", sprintf(
                      if (is_cr)
                        .("This nomogram is derived from a multivariable Fine-Gray subdistribution-hazards model fitted on <b>%s patients</b> with <b>%s events of interest</b>. Its risk scales describe cumulative incidence of the event of interest while accounting for competing events.")
                      else
                        .("This nomogram is a visual calculator derived from a multivariable Cox proportional-hazards model fitted on <b>%s patients</b> with <b>%s events</b>. It turns the model into a point-scoring tool so an individual patient's risk can be read off directly."),
                                   base::format(n_patients), base::format(n_events)), "</p>",
                    "<p><b>", .("Predictors included:"), "</b></p><ul>", pred_html, "</ul>",
                    strat_html,
                    "<p>", .fmt(
                      if (is_cr)
                        .("The nomogram estimates cumulative incidence by <b>{timepoints}</b> of follow-up, one risk scale per timepoint. Harrell's C-index is not reported for the expanded Fine-Gray fit; validation requires a cause- and horizon-specific measure.")
                      else
                        .("The nomogram estimates the probability of the event by <b>{timepoints}</b> of follow-up, one risk scale per timepoint. Apparent (in-sample) discrimination, Harrell's C-index, is <b>{cindex}</b>, where 0.5 is no better than chance and 1.0 is perfect separation; it is optimistic for new patients (see the optimism-corrected C-index when requested)."),
                                timepoints = horizon_txt, cindex = cidx_html), "</p>",
                    "<p><b>", .("How to read the nomogram:"), "</b></p><ol>",
                    "<li>", .("For each predictor, draw a vertical line up to the <i>Points</i> axis to read its score."), "</li>",
                    "<li>", .("Add the points from all predictors to obtain the <i>Total Points</i>."), "</li>",
                    "<li>", .("Find the Total Points on the bottom axis and read down to the predicted-risk scale."), "</li></ol>",
                    avail_html,
                    "<p style='font-size: 0.9em; color: inherit;'><i>", .("Caution: these estimates reflect the development cohort only and require external validation before clinical use. The nomogram assumes proportional hazards and (for continuous predictors) linear effects."), "</i></p>",
                    "</div>")

                self$results$nomogramSummary$setContent(summary_html)

            }, error = function(e) {
                if (identical(e$code, "restart")) stop(e)  # .nomogram() checkpoints
                error_msg <- .fmt(
                    .("Nomogram calculation error: {message}"),
                    message = htmltools::htmlEscape(conditionMessage(e)))
                self$results$nomogramPoints$setNote("unavailable", .fmt(.("Nomogram calculation error: {message}"), message = .rocLabel(conditionMessage(e))))
                self$results$nomogramSummary$setContent(error_msg)
            })
        }

        ,
        .generateAndDisplayClinicalSummary = function(cleaneddata) {
          # Generate clinical interpretation summary for display
          tryCatch({
            # Get basic data information
            mydata <- cleaneddata$cleanData
            n_total <- nrow(mydata)
            n_events <- sum(.eventIndicator(mydata$myoutcome), na.rm = TRUE)
            strat_vars <- if (isTRUE(self$options$use_stratify)) cleaneddata$mystratvar_labelled else NULL
            all_expl_vars <- setdiff(
              c(cleaneddata$myexplanatory_labelled, cleaneddata$mycontexpl_labelled),
              strat_vars
            )
            n_vars <- length(all_expl_vars)

            # Try to get Cox regression results for summary
            cox_results <- NULL
            not_ranked <- integer(0)
            tryCatch({
              cox_model <- private$.cox_model()
              if (!is.null(cox_model)) {
                cox_summary <- summary(cox_model)
                cox_results <- cox_summary$coefficients
                if (!is.null(cox_results) && is.matrix(cox_results) && nrow(cox_results) > 0) {
                  # Combine first: setNames(NULL, ...) errors when no continuous variable is chosen.
                  display <- stats::setNames(
                    c(self$options$explanatory, self$options$contexpl),
                    c(cleaneddata$myexplanatory_labelled, cleaneddata$mycontexpl_labelled))
                  # .coefTerms() returns one list (kind/var/level/ref) per coefficient, not a
                  # data frame: nrow() on it was NULL, the `if` errored inside the silent
                  # tryCatch, and the summary printed raw names such as "gradeG3".
                  term_info <- tryCatch(private$.coefTerms(cox_model, display), error = function(e) NULL)
                  if (length(term_info) == nrow(cox_results)) {
                    rownames(cox_results) <- vapply(term_info, function(tt)
                      if (identical(tt$kind, "level")) .fmt(.("{variable}: {level} (vs {reference})"), variable = tt$var, level = tt$level, reference = tt$ref)
                      else tt$var, character(1))
                    is_interaction <- vapply(term_info, function(tt) identical(tt$kind, "interaction"), logical(1))
                    not_ranked <- which(is_interaction | nzchar(.coefConditions(cox_model, mydata, display)$coef))
                  }
                }
              }
            }, error = function(e) {
              # Silent error handling
            })

            # Generate clinical summary
            # coxph's $assign maps each term to the coefficients it owns, which
            # is what lets the summary count variables rather than contrasts.
            .tmap <- tryCatch({
              a <- cox_model$assign
              if (is.list(a) && length(a) > 0) a else NULL
            }, error = function(e) NULL)
            # Count distinct model covariates, not interaction terms, as "risk factors"
            if (!is.null(.tmap) && n_vars == 0L) {
              main_terms <- names(.tmap)[!grepl(":", names(.tmap), fixed = TRUE)]
              n_vars <- length(main_terms)
            }
            # An interaction coefficient is a ratio of HRs and a main effect in an
            # interaction is conditional on its partner's value (often 0, outside the
            # data), so neither is a "significant risk factor": count only the rest.
            if (!is.null(.tmap)) {
              .conditional <- grepl(":", names(.tmap), fixed = TRUE) |
                vapply(.tmap, function(idx) any(idx %in% not_ranked), logical(1))
              .tmap <- .tmap[!.conditional]
            }

            clinical_summary <- .generateClinicalSummary(
              results = cox_results,
              analysis_type = if (private$.isCompetingRisk()) "finegray" else "cox",
              n_vars = n_vars,
              n_events = n_events,
              term_map = .tmap,
              self = self,
              not_ranked = not_ranked
            )

            # Format for display
            summary_html <- paste0(
              "<div style='background-color: rgba(33, 144, 255, 0.11); border: 1px solid #b3d9ff; padding: 20px; border-radius: 8px; margin: 15px 0; color: inherit;'>",
              "<h3 style='color: inherit; margin-top: 0; margin-bottom: 15px;'> ", .("Clinical Summary"), "</h3>",
              "<div style='background-color: rgba(255, 255, 255, 0.06); color: inherit; padding: 15px; border-radius: 5px; border-left: 4px solid #0056b3;'>",
              "<p style='font-size: 16px; line-height: 1.6; margin: 0;'>", clinical_summary$summary, "</p>",
              "</div>"
            )

            # Add study details
            if (n_vars > 0) {
              summary_html <- paste0(summary_html,
                "<div style='margin-top: 15px; padding: 10px; background-color: rgba(138, 155, 172, 0.06); border-radius: 5px; color: inherit;'>",
                "<p style='margin: 5px 0; font-size: 14px;'><strong>", .("Study Details:"), "</strong></p>",
                "<ul style='margin: 5px 0; padding-left: 20px; font-size: 14px;'>",
                # n_total is the complete-case analysis set, not the dataset size:
                # rows with a missing time or covariate were already excluded.
                "<li>", .("Patients in the model:"), " ", n_total, "</li>",
                "<li>", .("Events observed:"), " ", n_events, " (", round(n_events/n_total*100, 1), "%)</li>",
                "<li>", .("Variables analyzed:"), " ", n_vars, "</li>",
                "</ul>",
                "</div>"
              )
            }

            # Add recommendations if there are issues
            if (n_events < 10) {
              summary_html <- paste0(summary_html,
                "<div style='margin-top: 15px; padding: 10px; background-color: rgba(255, 202, 33, 0.23); border: 1px solid #ffeaa7; border-radius: 5px; color: inherit;'>",
                "<p style='margin: 0; color: inherit;'><strong> ", .("Recommendation:"), "</strong> ",
                .("With fewer than 10 events, results should be interpreted cautiously. Consider longer follow-up or pooled analysis."),
                "</p>",
                "</div>"
              )
            }

            summary_html <- paste0(summary_html, "</div>")

            # Display in a dedicated result area (prepend to existing text if possible)
            if (!is.null(self$results$text)) {
              current_content <- ""
              tryCatch({
                # Try to get existing content
                current_content <- self$results$text$content
                if (is.null(current_content)) current_content <- ""
              }, error = function(e) {
                current_content <- ""
              })

              # Prepend clinical summary
              new_content <- paste0(summary_html, current_content)
              self$results$text$setContent(new_content)
            }

          }, error = function(e) {
            # Keep the analysis alive, but say so in the results pane: an R
            # warning() never reaches the jamovi output.
            private$.addHtmlMessage(
              "warning",
              .("Clinical summary unavailable"),
              .fmt(.("The clinical summary could not be generated ({message}); the numeric results above are unaffected."),
                   message = conditionMessage(e)))
          })
        }

    ) # End of private list
    
)
