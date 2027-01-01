# ============================================================================
# EVENT INDICATOR: raw outcome column -> 0/1 (or 0/1/2) event coding
# ============================================================================
# Shared by survival, singlearm, survivalcont, multisurvival and outcomeorganizer.

#' Build the survival event indicator from a raw outcome column
#'
#' Single source of truth for turning a user's outcome variable into the 0/1
#' (or 0/1/2 competing-risk) status vector consumed by `survival::Surv()`.
#' Replaces five near-identical `.definemyoutcome()` blocks that had drifted
#' apart in their validation.
#'
#' Semantics, stated explicitly because they are easy to get wrong:
#' \itemize{
#'   \item On the single-event-level path every level that is *not* the selected
#'     event level becomes 0 (right-censored). Labels alone cannot establish
#'     whether this is ordinary censoring or a competing terminal event. In the
#'     latter case Kaplan-Meier outputs describe net/cause-specific survival,
#'     not absolute event risk. The caller is expected to surface `estimand` and
#'     `censored_labels` to the user.
#'   \item `NA` is never converted to a value. It stays `NA` and the row is
#'     dropped downstream by `jmvcore::naOmit()` (complete-case analysis).
#'     Coding it 0 would fabricate censoring.
#'   \item In `multievent` mode every observed level must be assigned to one of
#'     the four categories. An unmapped level is an error, never a silent `NA`
#'     that later gets deleted along with the patient.
#' }
#'
#' @param outcome The raw outcome vector (factor, character, numeric or logical).
#' @param outcomeLevel The level representing the event, for the single-event
#'   path. Honoured for numeric outcomes too, not only factors.
#' @param multievent Logical. Use the four-category mapping.
#' @param analysistype One of `"overall"`, `"cause"`, `"dfs"`, `"compete"`.
#' @param dod,dooc,awd,awod Level labels for Dead of Disease, Dead of Other
#'   Causes, Alive with Disease, Alive without Disease.
#' @param outcome_name Display name of the outcome variable, used in messages.
#' @return A list with `status` (0/1 or 0/1/2, `NA` preserved), `status_factor`
#'   (Censored/Event/Competing, only when competing), `alive` (see below), the
#'   counts `n_event`, `n_censored`, `n_competing`, `n_missing`, `n_awd` (Alive
#'   with Disease rows, `NA` outside multievent), the labels `event_label` and
#'   `censored_labels`, `competing_labels`, `n_levels`, `has_competing`,
#'   `estimand`, and `error`
#'   (`NULL`, or a ready-to-display message the caller should reject with).
#'
#'   `alive` is the censoring indicator for [.medianFollowUp()]: TRUE where the
#'   subject was alive at last contact, `NA` where the outcome is missing. It
#'   differs from `status == 0` in one case: Cause Specific codes Dead of Other
#'   Causes as 0 for the event, but that patient was not still under observation.
#'   A single-level recode cannot tell a death from any other level, so there
#'   every status 0 counts as alive and `.describeEventIndicator()` says so.
#' @keywords internal
.defineEventIndicator <- function(outcome,
                                  outcomeLevel = NULL,
                                  multievent = FALSE,
                                  analysistype = "overall",
                                  dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
                                  outcome_name = "outcome") {
    . <- .callerTranslator(parent.frame())   # jmvcore's .() needs `self`; a file-level helper has none
    # i18n-exempt: every message is translated; what is left are estimand identifiers and option
    #   titles that the code compares or lists in English

    fail <- function(msg) list(status = NULL, error = msg)

    ok <- function(status, event_label, censored_labels, estimand,
                   n_levels, status_factor = NULL,
                   competing_labels = character(0), competing_mode = NULL,
                   alive = status == 0L, n_awd = NA_integer_) {
        list(
            status          = status,
            status_factor   = status_factor,
            alive           = alive,
            n_event         = sum(status == 1, na.rm = TRUE),
            n_censored      = sum(status == 0, na.rm = TRUE),
            n_competing     = sum(status == 2, na.rm = TRUE),
            n_missing       = sum(is.na(status)),
            n_awd           = n_awd,
            event_label     = event_label,
            censored_labels = censored_labels,
            competing_labels = competing_labels,
            n_levels        = n_levels,
            # This flag means that competing-risk METHODS are required. It must
            # remain TRUE when a competing state is declared but happens to have
            # zero observations in the current cohort; otherwise the same
            # outcome silently changes from Aalen-Johansen/CIF to Kaplan-Meier
            # merely because one state is absent in a subset.
            has_competing   = if (is.null(competing_mode))
                any(status == 2, na.rm = TRUE) else isTRUE(competing_mode),
            estimand        = estimand,
            error           = NULL
        )
    }

    if (is.null(outcome) || length(outcome) == 0)
        return(fail(.("No outcome variable available. Please select an outcome variable.")))

    # Normalize factors with an explicit NA level (e.g. from addNA()) so is.na(x)
    # and as.character(x) agree on missingness across all paths.
    if (is.factor(outcome) && (anyNA(levels(outcome)) || any(is.na(as.character(outcome)) & !is.na(outcome)))) {
        lvls <- levels(outcome)[!is.na(levels(outcome))]
        outcome <- factor(as.character(outcome), levels = lvls, ordered = is.ordered(outcome))
    }

    # Ordered factors compare awkwardly against a plain level string.
    if (is.ordered(outcome)) outcome <- factor(outcome, ordered = FALSE)

    observed <- unique(outcome[!is.na(outcome)])
    observed_chr <- as.character(observed)

    if (length(observed) == 0)
        return(fail(sprintf(
            .("Outcome variable '%s' contains only missing values."), outcome_name)))

    # ---- multievent: four-category mapping -------------------------------
    if (isTRUE(multievent)) {

        buckets <- list(dod = dod, dooc = dooc, awd = awd, awod = awod)
        titles  <- c(dod  = .("Dead of Disease"),   dooc = .("Dead of Other Causes"),
                     awd  = .("Alive with Disease"), awod = .("Alive without Disease"))
        filled  <- vapply(buckets, function(b) !is.null(b) && length(b) > 0, logical(1))

        if (!any(filled))
            return(fail(.pasteT(.("Multiple Event Levels is enabled but no outcome levels have been assigned. Assign each level of '{outcomeName}' to one of: {titles}."), outcomeName = outcome_name, titles = paste(titles, collapse = ", "))))

        selected <- unlist(buckets[filled], use.names = FALSE)

        # Distinguish "you reused a level" from "you left one blank" -- these
        # used to share one misleading message.
        dupes <- unique(selected[duplicated(selected)])
        if (length(dupes) > 0)
            return(fail(.pasteT(.("Each outcome level may be assigned to only one category. Assigned to more than one: {dupes}."), dupes = paste(dupes, collapse = ", "))))

        # Note the asymmetry with the single-event path below: a category with no
        # patients (nobody Alive with Disease in this cohort) is perfectly normal
        # and must not error. The resulting count shows up in the disclosure block.
        # It is the other direction -- a level in the data with no category --
        # that is a real problem.
        #
        # Every observed level must be assigned. Leaving one out used to make it
        # NA, and naOmit then deleted those patients -- silently shrinking the
        # denominator and inflating the event rate.
        unmapped <- setdiff(observed_chr, as.character(selected))
        if (length(unmapped) > 0) {
            if (any(!filled)) {
                return(fail(.pasteT(.("Outcome level(s) not assigned to any category: {unmapped}. Assign every level of '{outcomeName}' to one of: {titles}. Unassigned levels would otherwise be dropped from the analysis."),
                    unmapped = paste(unmapped, collapse = ", "),
                    outcomeName = outcome_name,
                    titles = paste(titles[!filled], collapse = ", "))))
            }
            return(fail(.pasteT(.("Outcome level(s) not assigned to any category: {unmapped}. All four event categories are already assigned; recode or filter extra levels of '{outcomeName}' before running a multi-event survival analysis."),
                unmapped = paste(unmapped, collapse = ", "),
                outcomeName = outcome_name)))
        }

        # Codes per analysis type. "dfs" is the only one in which Alive with
        # Disease counts as an event -- which is what disease-free survival means.
        codes <- switch(analysistype,
            overall = c(awd = 0, awod = 0, dod = 1, dooc = 1),
            cause   = c(awd = 0, awod = 0, dod = 1, dooc = 0),
            dfs     = c(awd = 1, awod = 0, dod = 1, dooc = 1),
            compete = c(awd = 0, awod = 0, dod = 1, dooc = 2),
            NULL)

        if (is.null(codes))
            return(fail(paste0("Unknown survival type '", analysistype, "'.")))

        status <- rep(NA_integer_, length(outcome))
        for (b in names(buckets)[filled])
            status[!is.na(outcome) & as.character(outcome) == as.character(buckets[[b]])] <-
                as.integer(codes[[b]])

        alive <- status == 0L
        alive[as.character(outcome) %in% as.character(dooc)] <- FALSE

        estimand <- switch(analysistype,
            overall = "overall survival",
            cause   = "cause-specific survival",
            dfs     = "disease-free survival",
            compete = "competing risks")

        status_factor <- NULL
        if (identical(analysistype, "compete"))
            status_factor <- factor(
                c("Censored", "Event", "Competing")[status + 1L],
                levels = c("Censored", "Event", "Competing"))

        event_labels <- unlist(buckets[filled][codes[names(buckets)[filled]] == 1])
        cens_labels  <- unlist(buckets[filled][codes[names(buckets)[filled]] == 0])
        comp_labels  <- unlist(buckets[filled][codes[names(buckets)[filled]] == 2])

        return(ok(status,
                  event_label     = paste(event_labels, collapse = ", "),
                  censored_labels = as.character(cens_labels),
                  estimand        = estimand,
                  n_levels        = length(observed),
                  status_factor   = status_factor,
                  competing_labels = as.character(comp_labels),
                  competing_mode  = identical(analysistype, "compete"),
                  alive           = alive,
                  n_awd           = sum(as.character(outcome) %in% as.character(awd))))
    }

    # ---- labelled cause factor handed over from outcomeorganizer ----------
    # outcomeorganizer emits Censored/Event/Competing so the competing-risk
    # coding survives the hand-off instead of being silently binarised.
    #
    # The test has to be strict. Matching on `"Event" %in% levels(outcome)` alone
    # hijacked ordinary user data: a perfectly normal outcome with levels
    # "Event"/"No event" was read as a hand-off, so choosing "No event" as the
    # event level silently selected "Event" instead AND mapped every "No event"
    # row to NA -- deleting those patients and reporting a 100% event rate.
    # Require the complete DECLARED level set, not merely a subset of the names
    # among observed rows. A user-created binary factor with levels
    # Censored/Event is an ordinary outcome; conversely, an outcomeorganizer
    # hand-off remains a competing-risk outcome when its Competing level is
    # declared but unused in this particular cohort.
    cause_levels <- c("Censored", "Event", "Competing")
    looks_like_handoff <- is.factor(outcome) &&
        setequal(levels(outcome), cause_levels) &&
        all(observed_chr %in% cause_levels) &&
        (is.null(outcomeLevel) || length(outcomeLevel) == 0 ||
         identical(as.character(outcomeLevel), "") ||
         as.character(outcomeLevel) %in% cause_levels)

    if (looks_like_handoff) {
        # "Censored" has an explicit structural meaning in this interchange
        # format. Treating it as the event would turn both actual event states
        # into censoring and produce a clinically meaningless analysis that
        # nevertheless looks valid. Refuse the configuration instead.
        if (!is.null(outcomeLevel) && length(outcomeLevel) > 0 &&
            identical(as.character(outcomeLevel), "Censored"))
            return(fail(.("'Censored' cannot be selected as the event level for a Censored/Event/Competing outcome. Select 'Event' or 'Competing'.")))

        # An explicit choice of "Competing" as the event refocuses the
        # competing-risk analysis: it becomes code 1 and the original Event
        # becomes code 2. Previously the selection was ignored and Event was
        # always coded 1.
        focus_competing <- !is.null(outcomeLevel) && length(outcomeLevel) > 0 &&
                           identical(as.character(outcomeLevel), "Competing")

        status <- rep(NA_integer_, length(outcome))
        status[!is.na(outcome) & outcome == "Censored"]  <- 0L
        if (focus_competing) {
            status[!is.na(outcome) & outcome == "Competing"] <- 1L
            status[!is.na(outcome) & outcome == "Event"]     <- 2L
        } else {
            status[!is.na(outcome) & outcome == "Event"]     <- 1L
            status[!is.na(outcome) & outcome == "Competing"] <- 2L
        }
        return(ok(status,
                  event_label     = if (focus_competing) "Competing" else "Event",
                  censored_labels = "Censored",
                  competing_labels = if (focus_competing) "Event" else "Competing",
                  estimand        = "competing risks",
                  n_levels        = length(observed),
                  status_factor   = factor(
                      c("Censored", "Event", "Competing")[status + 1L],
                      levels = c("Censored", "Event", "Competing")),
                  competing_mode  = TRUE))
    }

    # ---- single event level ----------------------------------------------
    if (is.logical(outcome)) {
        # Honour an explicitly selected level. TRUE is the event by default, but
        # selecting FALSE used to be read and then ignored, silently inverting
        # the analysis.
        lvl <- if (!is.null(outcomeLevel) && length(outcomeLevel) > 0)
            toupper(as.character(outcomeLevel)) else "TRUE"
        if (!lvl %in% c("TRUE", "FALSE"))
            return(fail(.pasteT(.("Selected Event Level '{outcomeLevel}' is invalid for logical outcome '{outcomeName}'. Select TRUE or FALSE."), outcomeLevel = outcomeLevel, outcomeName = outcome_name)))
        if (identical(lvl, "FALSE"))
            return(ok(as.integer(!outcome), "FALSE", "TRUE",
                      "Kaplan-Meier survival for the coded event", 2L))
        return(ok(as.integer(outcome), "TRUE", "FALSE",
                  "Kaplan-Meier survival for the coded event", 2L))
    }

    if (is.factor(outcome) || is.character(outcome)) {

        if (is.null(outcomeLevel) || length(outcomeLevel) == 0 ||
            identical(as.character(outcomeLevel), ""))
            return(fail(.pasteT(.("Event Level is not selected. Outcome variable '{outcomeName}' has levels: {observedChr}. Select the level that represents the event (e.g. death, recurrence)."), outcomeName = outcome_name, observedChr = paste(observed_chr, collapse = ", "))))

        # A DECLARED level with zero observations is a legitimate cohort, not an
        # error. Everyone is censored: S(t) = 1 throughout, the median is not
        # reached, the number at risk and the follow-up are reportable. Refusing
        # it threw a valid analysis away -- and did so inconsistently, since an
        # all-zero NUMERIC outcome was accepted a few dozen lines below.
        #
        # What remains unusable is a level the variable does not have AT ALL
        # (a stale selection left behind when the outcome variable changed, or a
        # typo): nothing can be coded from it, so that still fails.
        #
        # WHAT THIS COSTS: picking the WRONG event level now produces a silent
        # all-censored analysis where it used to error. `.describeEventIndicator()`
        # therefore flags any zero-event recode prominently -- if that block is
        # ever removed, restore the rejection with it.
        declared <- if (is.factor(outcome)) levels(outcome) else observed_chr
        if (!as.character(outcomeLevel) %in% declared)
            return(fail(.pasteT(.("Selected Event Level '{outcomeLevel}' is not a level of '{outcomeName}'. Levels available: {declared}."), outcomeLevel = outcomeLevel, outcomeName = outcome_name, declared = paste(declared, collapse = ", "))))

        status <- ifelse(as.character(outcome) == as.character(outcomeLevel), 1L, 0L)
        cens   <- setdiff(observed_chr, as.character(outcomeLevel))

        return(ok(status,
                  event_label     = as.character(outcomeLevel),
                  censored_labels = cens,
                  # Labels alone cannot establish that the selected event is
                  # death from any cause. Calling every binary factor "overall
                  # survival" silently turns recurrence, discharge, toxicity,
                  # or one of two causes of death into OS.
                  estimand        = "Kaplan-Meier survival for the selected event",
                  n_levels        = length(observed)))
    }

    if (is.numeric(outcome)) {

        # Honour an explicitly chosen event level for numeric outcomes too.
        # Previously outcomeLevel was read and then ignored here, so a
        # 0 = dead / 1 = alive registry column ran inverted without warning.
        if (!is.null(outcomeLevel) && length(outcomeLevel) > 0 &&
            !identical(as.character(outcomeLevel), "")) {

            lvl <- suppressWarnings(as.numeric(as.character(outcomeLevel)))
            if (is.na(lvl))
                return(fail(.pasteT(.("Selected Event Level '{outcomeLevel}' is not numeric for '{outcomeName}'. Values found: {v1}."), outcomeLevel = outcomeLevel, outcomeName = outcome_name, v1 = paste(sort(observed), collapse = ", "))))
            # Accept an explicit 0 or 1 event level on a 0/1 numeric column even
            # when no event occurred (matching outcomeLevel = NULL and factors).
            if (!any(observed == lvl) && !(lvl %in% c(0, 1) && all(observed %in% c(0, 1))))
                return(fail(.pasteT(.("Selected Event Level '{outcomeLevel}' does not occur in the data. Values found in '{outcomeName}': {v1}."), outcomeLevel = outcomeLevel, outcomeName = outcome_name, v1 = paste(sort(observed), collapse = ", "))))

            status <- ifelse(outcome == lvl, 1L, 0L)
            return(ok(status,
                      event_label     = as.character(lvl),
                      censored_labels = as.character(sort(setdiff(unique(c(observed, if (lvl %in% c(0, 1) && all(observed %in% c(0, 1))) c(0, 1))), lvl))),
                      estimand        = "Kaplan-Meier survival for the selected event",
                      n_levels        = length(observed)))
        }

        # No level chosen: accept only genuine 0/1 coding. A single distinct
        # value is legitimate (a cohort in which everyone had the event, or
        # nobody did) and used to be rejected. `sum(unique(x)) == 1` was the old
        # test in three of the five copies and wrongly accepted e.g. {-1, 2}.
        if (all(observed %in% c(0, 1)))
            return(ok(as.integer(outcome), "1", "0",
                      "Kaplan-Meier survival for the coded event",
                      length(observed)))

        return(fail(.pasteT(.("Outcome variable '{outcomeName}' is numeric but not coded 0/1. Values found: {v1}. The analysis does not guess which value is the event, because a coding such as 1/2 means 2 = event in some datasets and 1 = event in others. Either recode it as 0 = censored / 1 = event, or choose the value that represents the event in Event Level (in jamovi, first set the column's measure type to Nominal in Data > Setup so its values are listed); every other value is then treated as censored."), outcomeName = outcome_name, v1 = paste(sort(observed), collapse = ", "))))
    }

    fail(.pasteT(.("Outcome variable '{outcomeName}' has an unsupported type ({outcome}). It must be a factor, character, logical, or numeric 0/1 variable."), outcomeName = outcome_name, outcome = class(outcome)[1]))
}

#' Describe an event recode for display to the user
#'
#' Turns the result of `.defineEventIndicator()` into the HTML caveats shown by every
#' analysis that builds an event indicator (the counts are in `eventRecodeTable`). A silent recode is a
#' clinical-safety hazard: the reader of a survival curve cannot otherwise see
#' which levels were collapsed into "censored".
#'
#' @param res The list returned by `.defineEventIndicator()`.
#' @param outcome_name Display name of the outcome variable.
#' @return A character string of HTML.
#' @keywords internal
.describeEventIndicator <- function(res, outcome_name = "outcome", followup = TRUE) {

    if (is.null(res) || !is.null(res$error)) return("")

    # Each sentence below goes whole through the
    # caller's translator, values as {placeholders}; estimands stay English identifiers in the code
    . <- .callerTranslator(parent.frame())
    esc <- function(x) as.character(htmltools::htmlEscape(as.character(x)))
    event_label <- esc(res$event_label)
    outcome_name <- esc(outcome_name)
    censored_labels <- esc(res$censored_labels)

    cens <- if (length(res$censored_labels) > 0)
        paste(sprintf('"%s"', censored_labels), collapse = ", ") else .("(none)")
    # A composite RFS/PFS/DFS status codes these levels 0 only when the recurrence
    # variable also says no recurrence/progression; an "Alive" patient who progressed is 1.
    if (isTRUE(res$composite_endpoint) && length(res$censored_labels) > 0)
        cens <- .fmt(.("{levels} (only without recurrence/progression)"), levels = cens)

    warn <- ""
    # Every Kaplan-Meier or cumulative-incidence analysis relies on an
    # independent/non-informative right-censoring assumption. Previously this
    # disclosure appeared only for two selected-event estimands, so an overall,
    # disease-free, logical, numeric, or competing-risk analysis could be shown
    # without stating its central identifying assumption.
    if (length(res$censored_labels) > 0) {
        collapsed_terminal <- res$estimand %in% c(
            "cause-specific survival",
            "Kaplan-Meier survival for the selected event",
            "Kaplan-Meier survival for the coded event") &&
            res$n_competing == 0
        warn <- paste0(
            "<p style='margin-top:8px'>",
            .fmt(.("<b>Censoring assumption.</b> Level(s) {levels} are being treated as <i>right-censored</i>. The estimates require censoring to be independent/non-informative for the endpoint, conditional on the analysis."),
                 levels = cens),
            " ",
            if (collapsed_terminal)
                .("If a collapsed level is a competing terminal event (for example death from another cause), Kaplan-Meier estimates net/cause-specific survival rather than real-world cumulative incidence: 1 - KM overstates the absolute risk (cumulative incidence) of the event, while KM overstates the probability of surviving free of both the target event and competing death. Use Multiple Event Levels with survival type Competing Risks to estimate cumulative incidence.")
            else
                .("This assumption cannot be verified from the displayed summaries."),
            if (followup && length(res$censored_labels) >= 2L &&
                !res$estimand %in% c("overall survival", "cause-specific survival",
                                     "disease-free survival", "competing risks")) paste0(
                " ",
                .("Median follow-up also counts these levels as alive at last contact, which understates it if any of them is a death.")),
            "</p>")
    }

    # A zero-event cohort is now ACCEPTED rather than rejected (see the declared-
    # level check in .defineEventIndicator). That is the right call statistically
    # -- a fully censored series is analysable -- but it means a mis-selected
    # event level no longer announces itself as an error, so it has to announce
    # itself here instead. This block is the safety net for that change and must
    # stay as loud as the error it replaced.
    zero <- ""
    if (isTRUE(res$n_event == 0)) {
        zero <- paste0(
            "<p style='margin-top:8px;padding:8px;border-left:4px solid #c0392b;",
            "background-color: rgba(234, 54, 33, 0.09); color: inherit'>",
            .("<b>No events: check the event level.</b>"),
            " ",
            .fmt(.("The event level ({level}) occurs in <b>0</b> of the {n} rows with a non-missing '{name}' value."),
                 level = event_label, name = outcome_name,
                 n = base::format(res$n_event + res$n_censored + res$n_competing, scientific = FALSE)),
            " ",
            if (isTRUE(res$has_competing))
                .fmt(.("{n} competing event(s) did occur; these are a separate terminal state, not censoring, and the target-event cumulative incidence is estimated as 0 throughout. The median time to the target event is not reached, and the numbers at risk and the follow-up duration are still reportable."),
                     n = base::format(res$n_competing, scientific = FALSE))
            else
                .("This is a fully censored analysis cohort: every subject is treated as censored and the Kaplan-Meier point estimate is 100% throughout. This boundary estimate does not prove 100% population survival. The Kaplan-Meier median time-to-event is not reached, and the numbers at risk and the follow-up duration are still reportable."),
            " ",
            .("<b>But if you expected events, the wrong event level is selected</b>: check the level named above against your data before using any of the results below."),
            "</p>")
    }

    # Disease-free survival makes a timing assumption that nothing in the data
    # can verify, so it has to be stated wherever the user chooses DFS. Alive
    # with Disease is coded as an EVENT at whatever time the time variable holds
    # for that subject; if that time is diagnosis-to-last-follow-up (what a
    # follow-up date normally means, and what the UI suggests) the recurrence is
    # recorded later than it happened and DFS is biased upward. This is a silent
    # bias, not a detectable error -- there is no signature in the data to test.
    #
    # Only the multi-event coding has an "Alive with Disease" category. A caller
    # that builds DFS some other way (outcomeorganizer's single-event composite:
    # outcome level OR a recurrence variable) flags it with composite_endpoint,
    # and carries its own time-to-first-event warning.
    dfs <- ""
    if (identical(res$estimand, "disease-free survival") &&
        !isTRUE(res$composite_endpoint)) {
        dfs <- paste0(
            "<p style='margin-top:8px;padding:8px;border-left:4px solid #d68910;",
            "background-color: rgba(246, 163, 33, 0.11); color: inherit'>",
            .("<b>Disease-free survival requires a time to the DFS event.</b> \"Alive with Disease\" is counted as an event, and it is placed at whatever time the time variable gives for that subject. These results are correct only if that time is the time to recurrence or progression. If it is instead the time from diagnosis to the LAST FOLLOW-UP, every recurrence is dated later than it occurred and disease-free survival is over-estimated. For subjects with disease, supply the date of recurrence as the follow-up date (or an elapsed time measured to recurrence)."),
            "</p>",
            if (isTRUE(res$n_awd == 0L)) paste0(
                "<p style='margin-top:8px'>",
                .("<b>No Alive with Disease rows.</b> No recurrence is counted, so every event here is a death and these results equal overall survival, whatever the title says."),
                "</p>"))
    }

    # The recode counts are rows of the
    # eventRecodeTable Table (.fillEventRecodeTable below); the caveat paragraphs stay in this
    # panel and are decided with the same report's [LOW] notice finding
    paste0("<div>", warn, zero, dfs, "</div>")
}

# `.()` for a file-level helper called from an analysis method: jmvcore's own `.()` looks for
# `self` in the helper's frame and fails, so take the translator from the caller's `self`.
.callerTranslator <- function(caller) {
    function(text) {
        translate <- tryCatch(get0("self", envir = caller)$options$translate,
                              error = function(e) NULL)
        if (is.function(translate)) return(translate(text))
        # A helper called by another helper: use the translator that one took from its own caller.
        outer <- get0(".", envir = caller, inherits = FALSE)
        if (is.function(outer)) outer(text) else text
    }
}

# Is this a competing-risk outcome, as far as the options and the levels of the outcome column tell?
# A Censored/Event/Competing column is one without Multiple Event Levels (see the hand-off rule in
# .defineEventIndicator()). `.init()` can ask: its data have no rows but keep their levels.
.competingDeclared <- function(options, data = NULL) {
    opt <- function(name) tryCatch(options[[name]], error = function(e) NULL)
    if (isTRUE(opt("multievent"))) return(identical(opt("analysistype"), "compete"))
    outcome <- opt("outcome")
    if (length(outcome) != 1L || !outcome %in% names(data)) return(FALSE)
    states <- c("Censored", "Event", "Competing")
    level <- as.character(opt("outcomeLevel"))
    setequal(stats::na.omit(levels(data[[outcome]])), states) &&
        (!length(level) || !nzchar(level) || level %in% states)
}

# Scaffold the outcome recode table (`eventRecodeTable`) in `.init()`. The row set follows from
# the options (a competing-event row only for a competing-risk analysis), so the rows exist
# before `.run()` and the table never restructures.
.initEventRecodeTable <- function(table, options, data = NULL) {
    . <- .callerTranslator(parent.frame())
    competing <- .competingDeclared(options, data)
    labels <- c(event = .("Event level"), censored = .("Censored"),
                if (competing) c(competing = .("Competing event")),
                excluded = .("Excluded (missing outcome)"))
    for (key in names(labels))
        table$addRow(rowKey = key, values = list(category = labels[[key]], levels = "", n = ""))
    invisible(table)
}

# `estimand` is an English key (callers compare it with identical()); translate it only
# for display, with the caller's translator.
.estimandLabel <- function(estimand) {
    . <- .callerTranslator(parent.frame())
    switch(as.character(estimand)[1],
        "overall survival" = .("overall survival"),
        "cause-specific survival" = .("cause-specific survival"),
        "disease-free survival" = .("disease-free survival"),
        "recurrence-free survival" = .("recurrence-free survival"),
        "progression-free survival" = .("progression-free survival"),
        "competing risks" = .("competing risks"),
        "Kaplan-Meier survival for the selected event" = .("Kaplan-Meier survival for the selected event"),
        "Kaplan-Meier survival for the coded event" = .("Kaplan-Meier survival for the coded event"),
        estimand)
}

# Fill the outcome recode table from the result of `.defineEventIndicator()`.
.fillEventRecodeTable <- function(table, res) {
    if (is.null(res) || !is.null(res$error)) return(invisible(table))
    . <- .callerTranslator(parent.frame())
    # A cell is parsed as HTML by the client: a level named "<LOD" would render blank.
    quoted <- function(x, none) if (length(x) == 0) none else
        paste(sprintf('"%s"', gsub("<(?=[A-Za-z/!?])", "< ", x, perl = TRUE)), collapse = ", ")
    competing <- isTRUE(res$has_competing) || "competing" %in% table$rowKeys
    rows <- list(
        event = list(category = .("Event level"),
                     levels = quoted(res$event_label, ""), n = res$n_event),
        censored = list(category = .("Censored"),
                        levels = if (isTRUE(res$composite_endpoint) && length(res$censored_labels))
                            .fmt(.("{levels} (only without recurrence/progression)"),
                                 levels = quoted(res$censored_labels, ""))
                        else quoted(res$censored_labels, .("(none)")), n = res$n_censored),
        competing = if (competing) list(
            category = .("Competing event"),
            levels = quoted(res$competing_labels, .("(not labelled)")), n = res$n_competing),
        excluded = list(category = .("Excluded (missing outcome)"),
                        levels = "", n = res$n_missing))
    for (key in names(rows))
        if (!is.null(rows[[key]])) .fillRow(table, key, rows[[key]])
    estimand <- .estimandLabel(res$estimand)
    table$setNote("estimand", paste0(
        .("Estimand:"), " ", estimand, ". ",
        .("Counts are taken before analysis-specific row exclusions.")))
    moved <- res$n_moved_to_censored %||% 0L
    table$setNote("moved_to_censored", if (moved > 0) sprintf(
        .("Censored includes %d record(s) whose event was reset by the event hierarchy or the administrative cut-off; their outcome levels are listed in the other rows."),
        moved))
    invisible(table)
}

# The welcome panel is also what a user sees with Multiple Event Levels on and no level assigned
# yet. This line says that is what is missing; "" in every other state.
.multiEventPending <- function(options) {
    . <- .callerTranslator(parent.frame())
    if (!isTRUE(options$multievent) || is.null(options$outcome)) return("")
    filled <- vapply(list(options$dod, options$dooc, options$awd, options$awod),
                     function(m) !is.null(m) && length(m) > 0, logical(1))
    if (any(filled)) return("")
    paste0("<p style='padding:8px 10px;border-left:4px solid #2b6cb0;background-color:rgba(43,108,176,0.08);color:inherit;'>",
           .("Multiple Event Levels is on, and no outcome level has been assigned yet. Assign the levels of the outcome to Dead of Disease, Dead of Other Causes, Alive with Disease or Alive without Disease to continue."),
           "</p>")
}
