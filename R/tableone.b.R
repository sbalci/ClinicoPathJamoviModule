#' @title Table One
#'
#' @description This function creates a "Table One" - a descriptive summary table commonly used in clinicopathological research.
#' It offers several output styles using different packages (tableone, gtsummary, arsenal, and janitor).
#'
#' @return A results object; see the Value section of the generated tableone() documentation.
#'
#' @importFrom R6 R6Class
#' @importFrom jmvcore . select naOmit
#' @importFrom tableone CreateTableOne
#' @importFrom gtsummary tbl_summary as_kable_extra
#' @importFrom arsenal tableby
#' @importFrom janitor tabyl adorn_totals adorn_pct_formatting
#' @importFrom kableExtra kable kable_styling
#' @importFrom rlang sym call2 new_formula

#'
tableoneClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "tableoneClass",
    inherit = tableoneBase,
    private = list(
        # One-line warnings and errors, rendered as native jmvcore::Notice
        # banners when .run() ends without refusing the input.
        .notices = list(),
        .addNotice = function(type, content)
            private$.notices[[length(private$.notices) + 1L]] <- list(type = type, content = content),

        .categoryLabels = function(data) {
            unlist(lapply(data, function(value) {
                if (is.factor(value)) levels(value)
                else if (is.character(value)) value
                else character()
            }), use.names = FALSE)
        },

        # The categories of one variable as the frequency table names them, then the missing row (if any)
        # and the total. A name never repeats a recorded category.
        .frequencyLabels = function(categories, missing) {
            for (i in which(!nzchar(trimws(categories))))
                categories[i] <- private$.uniqueSummaryLabel(.("Recorded blank"), categories)
            # "Missing", not "NA": in a pathology table NA also reads as "not applicable".
            if (missing)
                categories <- c(categories, if (.("Missing") %in% categories)
                    private$.uniqueSummaryLabel(.("Missing (NA)"), categories) else .("Missing"))
            c(categories, if (.("Total") %in% categories)
                private$.uniqueSummaryLabel(.("Total (all cases)"), categories) else .("Total"))
        },

        # Each style fills a table of its own; `styledTable` adds the layout of its package below it.
        .nativeTable = function() switch(self$options$sty,
            t1 = self$results$standardTable,
            t2 = self$results$publicationTable,
            t3 = self$results$comprehensiveTable,
            t4 = self$results$frequencyTable),

        # What a style shows for a measurement, one row each.
        .statLabels = function() switch(self$options$sty,
            t1 = if (isTRUE(self$options$nonnormal)) .("Median (Q1, Q3)") else .("Mean (SD)"),
            t2 = .("Median (Q1, Q3)"),
            t3 = c(.("Mean (SD)"), .("Range"))),

        # The categories of one variable as the tables name them (a blank one is named).
        .categoryNames = function(categories)
            utils::head(private$.frequencyLabels(as.character(categories), FALSE), -1L),

        # One row of a native table. Its key is the variable and level, so a restored row never lands
        # on another one.
        .tableRow = function(variable, level, ..., note = NULL)
            list(key = paste(variable, level, sep = "\n"),
                 values = list(variable = private$.cellText(variable), level = private$.cellText(level), ...),
                 note = note),

        # The first row of the t1, t2 and t3 tables.
        .casesRow = function(n = "")
            list(private$.tableRow(.("Number of cases"), "", overall = as.character(n), missing = "", missingPercent = "")),

        # The rows of one variable: `levels` are its statistics or categories, `cells` what the style shows
        # for each. The missing values are counted once, on the first row.
        .variableRows = function(variable, value, levels, cells) {
            # An engine prints "5.0 (NA)" for a single recorded value.
            no_sd <- grepl(" \\((NA|NaN)\\)$", cells)
            cells <- sub(" \\((NA|NaN)\\)$", "", cells)
            lapply(seq_along(levels), function(i) private$.tableRow(
                variable, levels[i], overall = cells[i],
                missing = if (i == 1L) sum(is.na(value)) else "",
                missingPercent = if (i == 1L) mean(is.na(value)) else "",
                note = if (no_sd[i]) .("The standard deviation cannot be computed from these values.")))
        },

        # Lays out the rows that the factor levels tell; any other variable starts as a measurement. The run
        # lays them out again only where the values change them.
        .init = function() {
            is_freq <- identical(self$options$sty, "t4")
            rows <- if (!is_freq && length(self$options$vars)) private$.casesRow()
            for (v in unique(self$options$vars)) {
                lv <- levels(self$data[[v]])
                lv <- lv[!is.na(lv)]
                shown <- if (is_freq) {
                    # Text has no categories before the run.
                    if (length(lv) >= 1L && length(lv) <= 20L) private$.frequencyLabels(lv, FALSE)
                } else if (length(lv)) {
                    # A single row there, for the second category or for "yes".
                    if (identical(self$options$sty, "t1") && length(lv) == 2L) lv <- lv[2L]
                    if (identical(self$options$sty, "t2") && setequal(toupper(lv), c("NO", "YES")))
                        lv <- lv[toupper(lv) == "YES"]
                    private$.categoryNames(lv)
                } else {
                    private$.statLabels()
                }
                rows <- c(rows, lapply(shown, function(x) private$.tableRow(v, x)))
            }
            if (length(rows) <= 200L)
                .layoutRows(private$.nativeTable(), lapply(rows, `[[`, "key"), lapply(rows, `[[`, "values"))
        },

        # rows-in-run: standardTable text and logical categories and variables left out are found in the data
        # rows-in-run: publicationTable the same, and numbers shown as categories
        # rows-in-run: comprehensiveTable text and logical categories and variables left out are found in the data
        # rows-in-run: frequencyTable missing values, text categories and variables left out are found in the data
        .fillTable = function(rows, notes) {
            table <- private$.nativeTable()
            .layoutRows(table, lapply(rows, `[[`, "key"), vector("list", length(rows)))
            for (i in seq_along(rows)) {
                table$setRow(rowNo = i, values = rows[[i]]$values)
                if (!is.null(rows[[i]]$note))
                    table$addFootnote(rowNo = i, col = "overall", rows[[i]]$note)
            }
            for (key in names(notes)) table$setNote(key, notes[[key]], init = FALSE)
        },

        .uniqueSummaryLabel = function(label, existing) {
            candidate <- label
            suffix <- 1L
            while (candidate %in% existing) {
                candidate <- paste0(label, " (", suffix, ")")
                suffix <- suffix + 1L
            }
            candidate
        },

        # Format a proportion as a plain-text percentage without rounding nonzero
        # small rates down to 0% or incomplete rates up to 100%.
        .formatPctPlain = function(count, total) {
            if (is.na(total) || total <= 0L)
                return("0%")
            if (count <= 0L)
                return("0%")
            if (count >= total)
                return("100%")
            pct <- 100 * count / total
            if (pct < 0.1)
                return("<0.1%")
            if (round(pct, 1) >= 100)
                return(">99.9%")
            sprintf("%.1f%%", pct)
        },

        .formatPctHtml = function(count, total) {
            htmltools::htmlEscape(private$.formatPctPlain(count, total))
        },

        # Characteristic scale for one numeric column based on its displayed
        # dispersion (SD or Type-7 IQR) and, for one-sided non-negative or
        # non-positive measurements, its location magnitude.
        .columnScale = function(col, nonnormal = FALSE) {
            if (!is.numeric(col))
                return(NA_real_)
            vals <- col[is.finite(col)]
            if (length(vals) == 0L)
                return(NA_real_)
            if (isTRUE(nonnormal)) {
                qs <- stats::quantile(vals, probs = c(0.25, 0.5, 0.75),
                                      names = FALSE, type = 7)
                disp <- qs[3L] - qs[1L]
                # As for the mean below: a one-sided measurement whose quartiles
                # sit far below their spread (VAF 0.004 [0.001, 0.02]) needs the
                # decimals of its smallest nonzero quartile.
                nz <- abs(qs)[abs(qs) > 0]
                candidates <- c(if (is.finite(disp) && disp > 0) disp,
                                if ((all(vals >= 0) || all(vals <= 0)) && length(nz)) min(nz))
                if (length(candidates) > 0L)
                    return(min(candidates))
                loc <- max(abs(qs))
                if (is.finite(loc) && loc > 0)
                    return(loc)
                return(max(abs(vals)))
            }
            disp <- if (length(vals) >= 2L) stats::sd(vals) else NA_real_
            loc <- abs(mean(vals))
            one_sided <- all(vals >= 0) || all(vals <= 0)
            candidates <- numeric()
            if (is.finite(disp) && disp > 0)
                candidates <- c(candidates, disp)
            if (one_sided && is.finite(loc) && loc > 0)
                candidates <- c(candidates, loc)
            if (length(candidates) > 0L)
                return(min(candidates))
            if (is.finite(loc) && loc > 0)
                return(loc)
            max(abs(vals))
        },

        # Choose continuous display decimals so small-scale clinical biomarkers
        # (even with high outliers) and small-spread measurements around a
        # nonzero baseline do not silently round to 0.0 (0.0) or SD = 0.0,
        # while keeping default_digits unchanged for ordinary scales.
        .adaptiveContDigits = function(data, default_digits = 2L, max_digits = 6L,
                                       nonnormal = FALSE) {
            scales <- vapply(data, private$.columnScale, numeric(1),
                             nonnormal = nonnormal)
            scales <- scales[!is.na(scales) & scales > 0]
            if (length(scales) == 0L)
                return(default_digits)
            min_scale <- min(scales)
            # Values round to 0 at default_digits when scale < 0.5 * 10^(-default_digits)
            threshold <- 0.5 * 10^(-default_digits)
            if (min_scale >= threshold)
                return(default_digits)
            needed <- as.integer(ceiling(-log10(min_scale))) + 1L
            as.integer(max(default_digits, min(max_digits, needed)))
        },

        # gtsummary's built-in adaptive formatter caps continuous precision at 4
        # decimals (half-step 5e-5), silently printing 0.0000 (0.0000, 0.0000)
        # for variables in [1e-6, 5e-5), and one significant figure of the spread
        # just above that ("0.0002 (0.0002, 0.0002)" for Q1 0.000174, Q3 0.000234).
        # Override digits per continuous column only when its Type-2 quartile
        # scale falls below 5e-4, up to 6 decimals so t2 matches t1/t3 and the
        # 1e-6 data-quality warning threshold.
        .gtsummarySmallDigits = function(data, max_digits = 6L) {
            rules <- list()
            for (nm in names(data)) {
                col <- data[[nm]]
                if (!is.numeric(col))
                    next
                vals <- col[is.finite(col)]
                if (length(unique(vals)) < 10L)
                    next
                qs <- stats::quantile(vals, probs = c(0.25, 0.5, 0.75),
                                      names = FALSE, type = 2)
                disp <- qs[3L] - qs[1L]
                loc <- max(abs(qs))
                nz <- abs(qs)[abs(qs) > 0]
                candidates <- c(if (is.finite(disp) && disp > 0) disp,
                                if ((all(vals >= 0) || all(vals <= 0)) && length(nz)) min(nz))
                scale_val <- if (length(candidates) > 0L) {
                    min(candidates)
                } else if (is.finite(loc) && loc > 0) {
                    loc
                } else {
                    max(abs(vals))
                }
                # gtsummary's own guess reads the spread only, so a median or
                # quartile below its two decimals printed as 0.00.
                if (is.finite(scale_val) && scale_val > 0 && scale_val < 0.005) {
                    needed <- as.integer(ceiling(-log10(scale_val))) + 1L
                    dig <- as.integer(min(max_digits, needed))
                    rules[[length(rules) + 1L]] <- rlang::new_formula(
                        rlang::call2("all_of", nm), dig)
                }
            }
            if (length(rules) == 0L) NULL else rules
        },

        .formatText = function(template, ...) {
            # Substitute only template tokens, never braces/backslashes in user
            # values: jmvcore::format recursively scans inserted values.
            values <- list(...)
            matches <- gregexpr("\\{[A-Za-z][A-Za-z0-9]*\\}", template)[[1]]
            if (matches[1] == -1L)
                return(template)
            widths <- attr(matches, "match.length")
            pieces <- character()
            start <- 1L
            for (i in seq_along(matches)) {
                end <- matches[i] + widths[i] - 1L
                key <- substr(template, matches[i] + 1L, end - 1L)
                # A translated msgstr that renames a placeholder ({N} for {n})
                # must not abort the whole analysis. The msgid is not available
                # here, so keep the unknown token literal: the sentence still
                # reads, and the stray {N} points at the catalogue line to fix.
                replacement <- if (key %in% names(values))
                    paste(as.character(values[[key]]), collapse = ", ")
                else
                    substr(template, matches[i], end)
                pieces <- c(pieces, substr(template, start, matches[i] - 1L),
                            replacement)
                start <- end + 1L
            }
            paste0(c(pieces, substring(template, start)), collapse = "")
        },

        .htmlSafeTableData = function(data) {
            escape <- function(value) {
                as.character(htmltools::htmlEscape(as.character(value)))
            }

            for (i in seq_along(data)) {
                value <- data[[i]]
                if (is.factor(value)) {
                    # Escaping must not change codes or missingness (levels<-
                    # removes actual NA levels, unlike attribute assignment).
                    attr(value, "levels") <- escape(levels(value))
                } else if (is.character(value)) {
                    value[] <- escape(value)
                }

                label <- attr(value, "label", exact = TRUE)
                if (is.null(label))
                    label <- names(data)[i]
                attr(value, "label") <- escape(label)

                units <- attr(value, "units", exact = TRUE)
                if (is.character(units))
                    attr(value, "units") <- escape(units)

                value_labels <- attr(value, "labels", exact = TRUE)
                if (!is.null(value_labels) && !is.null(names(value_labels))) {
                    names(value_labels) <- escape(names(value_labels))
                    attr(value, "labels") <- value_labels
                }

                data[[i]] <- value
            }

            data
        },

        # jmvcore::reject() routes its first argument through jmvcore's
        # {}-substitution formatter, which replaces any {token} it does not
        # recognise with a horizontal ellipsis. A column literally named
        # "Ki67 {%}", or a third-party error message containing braces, would
        # therefore reach the user as "..." with the content lost. Escaping is not
        # available - the formatter re-scans substituted values - so neutralise the
        # braces before handing the message over.
        .rejectPlain = function(message) {
            jmvcore::reject(gsub("}", ")", gsub("{", "(", message, fixed = TRUE), fixed = TRUE))
        },

        .run = function() {
            private$.notices <- list()

            # If no variables are selected, show a welcome/instructions message.
            if (length(self$options$vars) == 0L) {
                private$.startRun()
                .renderNativeNotices(self, private$.notices)
                self$results$todo$setContent(private$.buildWelcomeMessage())
                return(invisible(NULL))  # Stop further processing until variables are selected.
            }

            # Every reject() comes before the first write, so a refused run leaves the previous results
            # for jamovi to grey.

            # A loaded dataset with no rows is a row filter that excludes everything.
            if (is.null(self$data) || nrow(self$data) == 0) {
                jmvcore::reject(.("The data has no rows to summarize. If a row filter is active, it excludes every row; widen or remove it."),
                                code = "no_rows")
            }

            private$.checkpoint()
            selection <- private$.prepareVariables(self$options$vars)
            if (is.null(selection))
                return(invisible(NULL))
            cohort <- private$.prepareCohort(selection$vars)
            if (is.null(cohort))
                return(invisible(NULL))

            # Only publish reports after the selected engine renders successfully.
            if (private$.renderTable(cohort$data, selection$vars,
                                     selection$frequency_skipped)) {
                private$.populateReports(cohort, selection$vars)
            }
            .renderNativeNotices(self, private$.notices)
        },

        .prepareVariables = function(selected_vars) {
            selected_vars <- unique(selected_vars)
            # Normalize actual NA factor levels before any engine or exclusion.
            # levels<- removes the NA level and marks its entries as missing;
            # literal text levels "NA"/"Unknown" and unused levels are preserved.
            normalized_vars <- Filter(function(v) {
                value <- self$data[[v]]
                is.factor(value) && anyNA(levels(value))
            }, selected_vars)
            for (v in normalized_vars) {
                value <- self$data[[v]]
                levels(value) <- levels(value)
                private$.data[[v]] <- value
            }
            if (length(normalized_vars) > 0L)
                private$.addNotice("INFO", private$.formatText(
                    .("Actual NA factor levels were treated as missing before exclusion and tabulation: {variables}. Literal text categories such as NA or Unknown are unchanged."),
                    variables = paste(normalized_vars, collapse = "; ")))
            # A variable that is entirely NA is dropped before it ever reaches the
            # table, and the only trace was an R console warning that a jamovi user
            # never sees: they selected 8 variables, got 7 rows, and nothing said
            # why. Table One row counts get transcribed into manuscripts, so an
            # absent row has to be accounted for. Check the source column directly
            # rather than diffing names against the post-select frame, because
            # jmvcore::select may also rename columns.
            all_na_vars <- Filter(function(v) {
                col <- self$data[[v]]
                !is.null(col) && length(col) > 0L && all(is.na(col))
            }, selected_vars)

            if (length(all_na_vars) > 0) {
                # Drop them here, not just report them. The claim made below - that
                # the variable does not appear in the table - was only true for the
                # tableone style: gtsummary rendered a row of NAs, arsenal rendered
                # "N-Miss" with a blank mean, and janitor had nothing to count and
                # aborted the whole analysis. Dropping first makes the sentence true
                # for every style, and stops one never-collected lab value from
                # wiping out every other row via listwise deletion below.
                selected_vars <- setdiff(selected_vars, all_na_vars)
                private$.addNotice("WARNING", private$.formatText(
                    if (length(all_na_vars) == 1L)
                        .("Not included: {variables}. Every value of this variable is missing, so it cannot be summarized and does not appear in the table.")
                    else
                        .("Not included: {variables}. Every value of these variables is missing, so they cannot be summarized and do not appear in the table."),
                    variables = paste(all_na_vars, collapse = "; ")))
            }

            # Validate storage classes before exclusion. Dates/time durations and
            # custom storage classes have incompatible meanings across engines.
            supported_classes <- c("numeric", "integer", "factor", "ordered",
                                   "character", "logical")
            unsupported_vars <- Filter(function(v) {
                value <- self$data[[v]]
                !is.null(dim(value)) || !all(class(value) %in% supported_classes)
            }, selected_vars)
            if (length(unsupported_vars) > 0L) {
                selected_vars <- setdiff(selected_vars, unsupported_vars)
                details <- vapply(unsupported_vars, function(v) {
                    paste0(v, " (", paste(class(self$data[[v]]), collapse = "/"), ")")
                }, character(1))
                private$.addNotice("WARNING", private$.formatText(
                    .("Not included because of an unsupported storage type: {variables}. Use numeric measurements, factors (including ordered factors), text or logical variables. Convert dates or time intervals to explicitly defined measurements before analysis. Omitted variables do not enter missing-value exclusion or supplementary summaries."),
                    variables = paste(details, collapse = "; ")))
            }

            if (length(selected_vars) == 0) {
                jmvcore::reject(.("Nothing to summarize: no selected variable has recorded values in a supported storage type. Select at least one numeric, categorical, text or logical variable with recorded values."),
                                code = "no_usable_variables")
            }

            # Decide which variables can be tabulated BEFORE listwise deletion and
            # supplementary reporting. Missingness in an omitted measurement must
            # not remove cases from a categorical frequency table.
            frequency_skipped <- list()
            if (identical(self$options$sty, "t4")) {
                frequency_vars <- character()
                for (var in selected_vars) {
                    value <- self$data[[var]]
                    n_distinct <- length(unique(value[!is.na(value)]))
                    reason <- if (!is.factor(value) && !is.character(value) &&
                                  !is.logical(value)) {
                        .("not categorical; set category codes to Nominal or Ordinal, or use factor() in R")
                    } else if (n_distinct > 20) {
                        private$.formatText(.("{n} distinct values; maximum 20 categories"), n = n_distinct)
                    } else {
                        NULL
                    }
                    if (is.null(reason)) {
                        frequency_vars <- c(frequency_vars, var)
                    } else {
                        frequency_skipped[[length(frequency_skipped) + 1L]] <-
                            sprintf("%s (%s)", htmltools::htmlEscape(var),
                                    htmltools::htmlEscape(reason))
                    }
                }
                selected_vars <- frequency_vars
                if (length(selected_vars) == 0L)
                    jmvcore::reject(private$.noFrequencyVariables(), code = "no_frequency_variables")
            }

            list(vars = selected_vars, frequency_skipped = frequency_skipped)
        },

        .prepareCohort = function(selected_vars) {
            # jmvcore::select() restores the original column names on the way out
            # (colnames(data) <- names(out)) and jamovi has already validated every
            # entry of `vars` against the dataset, so names(data) is exactly
            # selected_vars - no separate "actual" name vector is needed.
            data <- jmvcore::select(self$data, selected_vars)

            # Capture original data stats BEFORE naOmit so the summary reports
            # actual missingness rather than post-exclusion stats.
            original_data <- data
            original_n <- nrow(original_data)
            original_complete <- sum(complete.cases(original_data))

            # Optionally exclude rows with missing values.
            excluded_n <- 0
            if (isTRUE(self$options$excl)) {
                data <- jmvcore::naOmit(data)
                excluded_n <- original_n - nrow(data)
            }

            if (nrow(data) == 0L) {
                jmvcore::reject(
                    .("Missing-value exclusion left no cases (0 of {} retained). Disable exclusion or select fewer variables."),
                    code = "no_complete_cases", original_n)
            }

            list(data = data, original_data = original_data,
                 original_complete = original_complete, excluded_n = excluded_n)
        },

        # jmvcore expands integer frequencies before .run() and retains the
        # original weight vector. Its length is the source row count.
        .frequencyDescription = function(n) {
            weights <- attr(self$data, "jmv-weights", exact = TRUE)
            if (is.null(weights)) return("")
            private$.formatText(
                if (length(weights) == 1L)
                    .("Applying frequency weights to 1 source row gives a total of {n} before exclusions.")
                else
                    .("Applying frequency weights to {rows} source rows gives a total of {n} before exclusions."),
                rows = length(weights), n = n)
        },

        .populateReports = function(cohort, selected_vars) {
            data <- cohort$data
            original_data <- cohort$original_data
            original_complete <- cohort$original_complete
            excluded_n <- cohort$excluded_n
            frequency <- private$.frequencyDescription(nrow(original_data))
            if (nzchar(frequency))
                private$.addNotice("INFO", frequency)
            # Visibility of summary / about / reportSentence is declared in
            # jamovi/tableone.r.yaml as visible: (showSummary) etc. Calling
            # setVisible() here would overwrite that expression with a literal
            # TRUE/FALSE for the lifetime of the analysis instance, so the panel
            # would stop following its own checkbox after any early return.

            # Generate clinical summaries and data quality checks.
            # Only populate if shown (saves computation).
            if (isTRUE(self$options$showSummary)) {
                private$.generateSummary(data, selected_vars, original_data, excluded_n, original_complete)
            }

            if (isTRUE(self$options$showReportSentence)) {
                private$.setReportSentence(data, selected_vars, original_data, excluded_n, original_complete)
            }

            private$.checkDataQuality(data, selected_vars, original_data, original_complete)
        },

        # Called once a run is accepted or when no variable is chosen. Restored Html content
        # survives clearWith invalidation, so it is cleared explicitly, optional outputs included.
        .startRun = function() {
            private$.clearOutputs()
            private$.setAboutContent()
        },

        .clearOutputs = function() {
            for (name in c("todo", "tablestyle1", "tablestyle2", "tablestyle3", "tablestyle4",
                           "reportSentence", "summary", "about",
                           "assumptions")) {
                self$results[[name]]$setContent(if (name == "tablestyle1") "" else "<div></div>")
            }
            for (name in c("standardTable", "publicationTable", "comprehensiveTable", "frequencyTable")) {
                table <- self$results[[name]]
                .deleteTableRows(table)
                for (key in names(table$notes)) table$setNote(key, NULL)
            }
        },

        # Computes the table of the chosen style and writes it. Every rejection comes before the first write.
        # FALSE when a frequency table could not be produced.
        .renderTable = function(data, selected_vars, frequency_skipped) {
            private$.checkpoint()
            built <- switch(self$options$sty,
                t1 = private$.tableStandard(data),
                t2 = private$.tablePublication(data),
                t3 = private$.tableComprehensive(data, selected_vars),
                t4 = private$.tableFrequency(data, selected_vars, frequency_skipped),
                private$.rejectPlain(.("Invalid table style selected. Choose t1 (Standard medical format), t2 (Publication-ready descriptives), t3 (Comprehensive descriptive table), or t4 (Simple frequency tables).")))
            private$.checkpoint()

            private$.startRun()
            private$.fillTable(built$rows, built$notes)
            if (isTRUE(self$options$styledTable)) switch(self$options$sty,
                t1 = self$results$tablestyle1$setContent(built$styled),
                t2 = self$results$tablestyle2$setContent(built$styled),
                t3 = self$results$tablestyle3$setContent(built$styled),
                t4 = self$results$tablestyle4$setContent(built$styled))
            if (isTRUE(built$incomplete)) {
                if (isTRUE(self$options$showDataQuality))
                    self$results$assumptions$setContent(paste0(
                        "<p><b>", .("Data quality check not performed"), ":</b> ",
                        .("The data quality check was withheld because some frequency tables could not be produced; the Frequency Tables panel below explains why."),
                        "</p>"))
                private$.addNotice("WARNING",
                    .("Some frequency tables could not be produced. Review the Not tabulated details below. Supplementary summaries and copy-ready text are withheld because the output is incomplete."))
                return(FALSE)
            }
            TRUE
        },

        # The missing-value note of the t1, t2 and t3 tables.
        .missingNote = function()
            .("Missing counts the cases without a recorded value, as a number and as a percentage of all cases in the table."),

        # The numbers of the Standard medical format come from the TableOne object, unrounded, and are
        # formatted here with the decimals its print method would use.
        .tableStandard = function(data) {
            mytable <- tryCatch({
                tableone::CreateTableOne(data = data)
            }, error = function(e) {
                if (grepl("insufficient", tolower(e$message))) {
                    private$.rejectPlain(.("Insufficient data for Table One analysis. Check for missing values. Try selecting different variables or disabling missing-value exclusion."))
                } else {
                    private$.rejectPlain(private$.formatText(
                        .("Error creating Table One: {error}. Check that variables have valid data and appropriate types. Categorical variables should be factors. Numeric variables should contain valid numbers."),
                        error = sub("\\.+$", "", conditionMessage(e))))
                }
            })

            nonnormal <- isTRUE(self$options$nonnormal)
            rows <- private$.casesRow(nrow(data))
            two_levels <- FALSE
            for (v in names(data)) {
                if (is.numeric(data[[v]])) {
                    x <- mytable$ContTable$Overall[v, ]
                    dp <- private$.adaptiveContDigits(data[v], nonnormal = nonnormal)
                    f <- function(name) sprintf("%.*f", dp, x[[name]])
                    levels <- private$.statLabels()
                    cells <- if (nonnormal) sprintf("%s (%s, %s)", f("median"), f("p25"), f("p75"))
                             else sprintf("%s (%s)", f("mean"), f("sd"))
                } else {
                    x <- mytable$CatTable$Overall[[v]]
                    levels <- private$.categoryNames(x$level)
                    cells <- sprintf("%d (%.1f)", as.integer(x$freq), as.numeric(x$percent))
                    if (length(levels) == 2L) {
                        two_levels <- TRUE
                        levels <- levels[2L]
                        cells <- cells[2L]
                    }
                }
                rows <- c(rows, private$.variableRows(v, data[[v]], levels, cells))
            }
            list(rows = rows,
                 notes = list(
                     legend = private$.standardLegend(),
                     two_levels = if (two_levels) .("A variable with two categories is shown by its second category only."),
                     missing = private$.missingNote()),
                 styled = if (isTRUE(self$options$styledTable)) private$.printedStandard(mytable, data))
        },

        .standardLegend = function() {
            if (isTRUE(self$options$nonnormal))
                .("Continuous variables are shown as median (Q1, Q3) using R type-7 quartiles; categorical variables as N (percent of cases with a recorded value for that variable).")
            else
                .("Continuous variables are shown as mean (SD); categorical variables as N (percent of cases with a recorded value for that variable).")
        },

        # printed-output: .printedStandard the printed layout of the package, beside standardTable
        .printedStandard = function(mytable, data) {
            # print.TableOne defaults to mean (SD) for every continuous
            # variable. Ki-67 index, tumour size and CA-125 are right-skewed,
            # so offer the median [Q1, Q3] form the option description promises
            # (print.TableOne labels that row "median [IQR]" but the brackets
            # hold the two quartiles, verified on tableone 0.13.2).
            # Names that are not continuous are ignored by print.TableOne.
            nonnormal_vars <- if (isTRUE(self$options$nonnormal)) names(data) else NULL
            cont_digits <- private$.adaptiveContDigits(
                data, default_digits = 2L,
                nonnormal = isTRUE(self$options$nonnormal))

            render_state <- new.env(parent = emptyenv())
            render_state$error <- NULL
            rendered_mat <- tryCatch(
                print(mytable, printToggle = FALSE, quote = FALSE,
                      noSpaces = TRUE, missing = TRUE,
                      contDigits = cont_digits,
                      nonnormal = nonnormal_vars),
                error = function(e) {
                    render_state$error <- conditionMessage(e)
                    NULL
                }
            )

            # The old fallback handed the raw TableOne LIST to a Preformatted
            # output, which renders as garbage. Say what failed instead.
            if (is.null(rendered_mat))
                private$.rejectPlain(private$.formatText(
                    .("The Table One summary was computed but could not be formatted for display: {error}. Try another table style, or deselect variables with unusual storage types."),
                    error = sub("\\.+$", "", render_state$error)))

            # print.TableOne accepts a single precision. Reuse its own rounded
            # rows at each required precision, mapped by the Missing column
            # so prefix collisions and multi-row factors cannot shift values.
            if (cont_digits > 2L && "Missing" %in% colnames(rendered_mat)) {
                head_rows <- which(nzchar(trimws(rendered_mat[, "Missing"])))
                digits <- vapply(data, function(x) {
                    if (!is.numeric(x)) return(NA_integer_)
                    private$.adaptiveContDigits(list(x), nonnormal = isTRUE(self$options$nonnormal))
                }, integer(1))
                if (length(head_rows) == length(digits)) {
                    for (dp in unique(digits[!is.na(digits) & digits < cont_digits])) {
                        formatted <- print(mytable, printToggle = FALSE, quote = FALSE,
                                           noSpaces = TRUE, missing = TRUE, contDigits = dp,
                                           nonnormal = nonnormal_vars)
                        idx <- head_rows[which(digits == dp)]
                        rendered_mat[idx, ] <- formatted[idx, , drop = FALSE]
                    }
                }
            }

            # Do not display "0.0" in the Missing column when a variable has
            # rare nonzero missingness (<0.05%, e.g., 1/10000). Map variable
            # header rows positionally via the Missing column rather than by
            # label prefix so columns like "Age" and "Age Group" never collide.
            if (is.matrix(rendered_mat) && "Missing" %in% colnames(rendered_mat) &&
                nrow(data) > 0L) {
                miss_rows <- which(nzchar(trimws(rendered_mat[, "Missing"])))
                if (length(miss_rows) == ncol(data)) {
                    for (k in seq_len(ncol(data))) {
                        n_m <- sum(is.na(data[[k]]))
                        if (n_m > 0L && (100 * n_m / nrow(data)) < 0.05 &&
                            identical(trimws(rendered_mat[miss_rows[k], "Missing"]), "0.0")) {
                            rendered_mat[miss_rows[k], "Missing"] <- "<0.1"
                        }
                    }
                }
            }
            # print() wraps at getOption("width"): a long label pushed the
            # Missing column into a second block below the first.
            old_width <- options(width = 10000L)
            on.exit(options(old_width), add = TRUE)
            rendered_lines <- tryCatch(
                utils::capture.output(print(rendered_mat, quote = FALSE)),
                error = function(e) {
                    render_state$error <- conditionMessage(e)
                    NULL
                }
            )
            if (is.null(rendered_lines))
                private$.rejectPlain(private$.formatText(
                    .("The Table One summary was computed but could not be formatted for display: {error}. Try another table style, or deselect variables with unusual storage types."),
                    error = sub("\\.+$", "", render_state$error)))
            rendered <- paste(rendered_lines, collapse = "\n")

            # The "Missing" column that missing = TRUE adds holds PERCENTAGES,
            # not counts, and carries no unit on screen. Preformatted has no
            # setNote(), so the legend has to be part of the content. No square
            # brackets in it: jmvcore's Translator reads a trailing " [...]" as a
            # gettext msgctxt marker and drops it.
            paste0(
                rendered, "\n\n",
                .("Missing = percentage of cases with a missing value for that variable."), "\n",
                private$.standardLegend(),
                if (isTRUE(self$options$nonnormal))
                    paste0("\n", .("The label IQR in the printed table stands for Q1 and Q3.")))
        },

        # The cells of the Publication-ready style are the formatted statistics in gtsummary's table body.
        .tablePublication = function(data) {
            tryCatch({
                categories <- private$.categoryLabels(data)
                unknown_label <- .("Unknown")
                missing_label <- if (unknown_label %in% categories)
                    private$.uniqueSummaryLabel(.("Missing (NA)"), categories)
                else unknown_label
                t2_digits <- private$.gtsummarySmallDigits(data)
                tbl <- gtsummary::tbl_summary(data = data, digits = t2_digits,
                                              missing_text = missing_label)
                body <- tbl$table_body
                rows <- private$.casesRow(nrow(data))
                for (v in names(data)) {
                    part <- body[body$variable == v & body$row_type != "missing", ]
                    type <- part$var_type[1L]
                    if (identical(type, "categorical")) part <- part[part$row_type == "level", ]
                    levels <- switch(type,
                        categorical = private$.categoryNames(part$label),
                        # The single row of a yes/no variable names the level it counts.
                        dichotomous = as.character(tbl$inputs$value[[v]]),
                        private$.statLabels())
                    rows <- c(rows, private$.variableRows(v, data[[v]], levels, part$stat_0))
                }
                list(rows = rows,
                     notes = list(
                         legend = .("Continuous variables are shown as median (Q1, Q3) using type-2 quartiles; categorical variables as N (percent of cases with a recorded value for that variable)."),
                         yes_no = if (any(body$var_type == "dichotomous"))
                             .("A yes/no variable is one row, which counts the category it names."),
                         missing = private$.missingNote()),
                     styled = if (isTRUE(self$options$styledTable)) private$.styledPublication(tbl))
            }, error = function(e) {
                private$.rejectPlain(private$.formatText(
                    .("Error creating the Publication-ready descriptives table: {error}. Check that variables have valid data and appropriate types."),
                    error = conditionMessage(e)))
            })
        },

        # styled-html: .styledPublication the gtsummary layout, beside publicationTable
        .styledPublication = function(tbl) {
            # Single-row dichotomous summaries must name the counted
            # level, including TRUE when every observed value is FALSE.
            counted <- tbl$inputs$value
            tbl <- gtsummary::modify_table_body(tbl, function(body) {
                rows <- which(body$var_type == "dichotomous" & body$row_type == "label")
                for (i in rows)
                    body$label[i] <- paste0(body$label[i], " = ", as.character(counted[[body$variable[i]]]))
                body
            })
            # gtsummary only Suggests kableExtra and jamovi installs Imports alone,
            # so the dependency is declared here, where it is used. If the package
            # is missing, as_kable_extra() stops with gtsummary's own message.
            requireNamespace("kableExtra", quietly = TRUE)
            gtsummary::as_kable_extra(tbl)
        },

        # The cells of the Comprehensive style are arsenal's own data frame of formatted statistics.
        .tableComprehensive = function(data, selected_vars) {
            # One small-scale measurement must not force its decimals on
            # every other variable ("Age 57.462963 (8.311649)"): when the
            # table needs more than the default, each numeric variable
            # carries its own digits (arsenal reads them from the term).
            # At least two decimals, as in the standard style: with one, an
            # INR SD of 0.12 printed as 0.1. More when a scale below 0.05
            # would keep only one significant figure (troponin 0.024 (0.014)).
            t3_digits <- function(d) max(2L, private$.adaptiveContDigits(d, default_digits = 1L))
            arsenal_digits <- t3_digits(data)
            formula_terms <- vapply(selected_vars, function(v) {
                term <- jmvcore::composeTerm(v)
                if (arsenal_digits > 2L && is.numeric(data[[v]]))
                    sprintf("anova(%s, digits = %d)", term, t3_digits(data[v]))
                else term
            }, character(1))
            formula_obj <- jmvcore::asFormula(
                paste("~", paste(formula_terms, collapse = " + ")),
                additional_allowed_functions = "anova")
            safe_data <- if (isTRUE(self$options$styledTable)) private$.htmlSafeTableData(data)
            if (!is.null(safe_data) && !identical(is.na(safe_data), is.na(data)))
                private$.rejectPlain(.("Formatting changed missing values; no table or report was produced."))
            tabulate <- function(d, ...) arsenal::tableby(
                formula = formula_obj, data = d, total = TRUE,
                digits = arsenal_digits, digits.count = 0, digits.pct = 1, ...)
            tryCatch({
                tab <- tabulate(data)
                raw <- as.data.frame(tab)
                shown <- as.data.frame(summary(tab, text = NULL))
                rows <- private$.casesRow(nrow(data))
                for (v in selected_vars) {
                    # The first row of a variable is its heading.
                    lines <- which(raw$variable == v & raw$term != "Nmiss")[-1L]
                    levels <- if (is.numeric(data[[v]])) private$.statLabels()
                              else private$.categoryNames(raw$label[lines])
                    rows <- c(rows, private$.variableRows(v, data[[v]], levels, shown[[2L]][lines]))
                }
                list(rows = rows,
                     notes = list(
                         legend = .("Continuous variables are shown as mean (SD) and range; categorical variables as N (percent of cases with a recorded value for that variable)."),
                         missing = private$.missingNote()),
                     styled = if (!is.null(safe_data)) private$.styledComprehensive(data, safe_data, tabulate))
            }, error = function(e) {
                private$.rejectPlain(private$.formatText(
                    .("Error creating the Comprehensive descriptive table: {error}. Check that categorical variables are factors and numeric variables contain valid numbers."),
                    error = conditionMessage(e)))
            })
        },

        # styled-html: .styledComprehensive the arsenal layout, beside comprehensiveTable
        # printed-output: .styledComprehensive arsenal has no other way to give its markup
        .styledComprehensive = function(data, safe_data, tabulate) {
            categories <- private$.categoryLabels(data)
            nmiss_label <- .("N-Miss")
            stats_labels <- list(Nmiss = if (nmiss_label %in% categories)
                private$.uniqueSummaryLabel(.("Missing (NA)"), categories)
            else nmiss_label)
            tab_summary <- summary(tabulate(safe_data, stats.labels = stats_labels),
                                   text = "html", pfootnote = "html")
            private$.normalizeArsenalHtml(paste(capture.output(tab_summary), collapse = "\n"))
        },

        # Frequency tables as rows of one native table. For each variable in turn: a row per category,
        # the missing row if there is one, then a Total row.
        .tableFrequency = function(data, selected_vars, frequency_skipped) {
            freq_state <- new.env(parent = emptyenv())
            freq_state$first_error <- NULL
            freq_state$skipped <- frequency_skipped
            freq_rows <- list()
            styled <- list()
            tryCatch({
                for (var in selected_vars) {
                    # Checkpoint for each variable processing (for incremental results)
                    private$.checkpoint(flush = FALSE)

                    freq <- tryCatch({
                        # Do NOT strip the NA rows before tabulating. Doing so was
                        # equivalent to show_na = FALSE: janitor::tabyl() normally
                        # emits an <NA> row AND a valid_percent column, and the
                        # pre-filter removed both, so a Ki-67 category with 30%
                        # missing rendered as "45 (75.0%)" with its denominator
                        # nowhere on screen. This was the only one of the four
                        # styles that hid it (t1 has a Missing column, t2 an
                        # "Unknown" row, t3 an "N-Miss" row). Passing the whole
                        # frame also retires the old drop = FALSE trap, since
                        # `data` is never subset down to a vector.
                        recorded <- !is.na(data[[var]])

                        # One useless column used to abort the ENTIRE analysis.
                        # Skip the variable and say so instead.
                        if (!any(recorded)) {
                            freq_state$skipped[[length(freq_state$skipped) + 1L]] <-
                                sprintf("%s (%s)", htmltools::htmlEscape(var),
                                        .("no recorded values"))
                            NULL
                        } else {
                            # Tabulate through an internal column name so reserved
                            # tabyl column names (n, percent, valid_percent) never
                            # collide when missing values add valid_percent.
                            tabyl_input <- data.frame(.tableone_var = data[[var]],
                                                      stringsAsFactors = FALSE)
                            tab <- janitor::tabyl(tabyl_input, !!rlang::sym(".tableone_var"),
                                                  show_missing_levels = nlevels(data[[var]]) <= 20L)

                            # Keep recorded blanks in the valid denominator, with
                            # distinct labels for distinct whitespace categories.
                            tab[[1]] <- as.character(tab[[1]])
                            missing <- is.na(tab[[1]])
                            labels <- private$.frequencyLabels(tab[[1]][!missing], any(missing))
                            tab[[1]][!missing] <- labels[seq_len(sum(!missing))]
                            tab[[1]][missing] <- labels[length(labels) - 1L]
                            # janitor adds valid_percent only when the variable has a
                            # missing value. Without one the two percentages share a
                            # denominator, so the column is filled with the same value
                            # rather than left blank beside variables that have it.
                            if (is.null(tab[["valid_percent"]]))
                                tab[["valid_percent"]] <- tab[["percent"]]
                            as.data.frame(janitor::adorn_totals(tab, "row", name = utils::tail(labels, 1L)))
                        }
                    }, error = function(e) {
                        if (identical(e$code, "restart")) stop(e)
                        if (is.null(freq_state$first_error))
                            freq_state$first_error <- conditionMessage(e)
                        # Record the failure and carry on with the other variables
                        # rather than aborting the whole analysis. The reason is
                        # reported in the "Not tabulated" note under the table.
                        freq_state$skipped[[length(freq_state$skipped) + 1L]] <-
                            sprintf("%s (%s: %s)", htmltools::htmlEscape(var),
                                    class(data[[var]])[1],
                                    htmltools::htmlEscape(conditionMessage(e)))
                        NULL
                    })
                    if (is.null(freq))
                        next
                    if (isTRUE(self$options$styledTable))
                        styled[[length(styled) + 1L]] <- private$.styledFrequency(var, freq)

                    for (i in seq_len(nrow(freq))) {
                        valid <- freq[["valid_percent"]][i]
                        freq_rows[[length(freq_rows) + 1L]] <- private$.tableRow(
                            var, freq[[1]][i],
                            n = freq[["n"]][i],
                            percent = freq[["percent"]][i],
                            # the missing row has no valid percent: blank, not NaN
                            validPercent = if (is.na(valid)) "" else valid)
                    }
                }
            }, error = function(e) {
                if (identical(e$code, "restart")) stop(e)
                private$.rejectPlain(private$.formatText(
                    .("Error creating the Simple frequency tables: {error}. Check that categorical variables have valid data."),
                    error = conditionMessage(e)))
            })

            if (!is.null(freq_state$first_error) && length(freq_rows) == 0L)
                private$.rejectPlain(private$.formatText(
                    .("Error creating the Simple frequency tables: {error}. Check that categorical variables have valid data."),
                    error = freq_state$first_error))

            list(rows = freq_rows,
                 notes = private$.frequencyNotes(freq_state$skipped, has_rows = length(freq_rows) > 0L),
                 styled = paste(unlist(styled), collapse = ""),
                 incomplete = !is.null(freq_state$first_error))
        },

        # styled-html: .styledFrequency one striped grid per variable, beside frequencyTable
        .styledFrequency = function(var, freq) {
            # Valid Percent only for a variable with missing values, as janitor does.
            valid <- anyNA(freq$valid_percent)
            freq <- janitor::adorn_pct_formatting(freq, , , , "percent", "valid_percent")
            freq <- freq[seq_len(if (valid) 4L else 3L)]
            names(freq) <- c(var, .("N"), .("Percent"), if (valid) .("Valid Percent"))
            paste0("<h4 style='margin-top:20px;'>",
                   private$.formatText(.("Frequency Table for '{variable}'"), variable = htmltools::htmlEscape(var)),
                   "</h4>",
                   kableExtra::kable_styling(
                       kableExtra::kable(freq, format = "html", row.names = FALSE, escape = TRUE,
                                         align = c("l", rep("c", ncol(freq) - 1L))),
                       bootstrap_options = c("striped", "hover"), full_width = FALSE,
                       font_size = 14, position = "center"))
        },

        .normalizeArsenalHtml = function(html) {
            # Replace only renderer-generated whitespace; never decode &lt; or
            # &amp;, which protect user-provided labels. Plain cell tags also
            # let jmvcore's text exporter recognise arsenal's table cells.
            # Assemble an input-only entity pattern; never emit a named entity.
            html <- gsub(paste0("&", "nbsp;"), "\u00a0", html, fixed = TRUE)
            gsub("<(td|th)\\s[^>]*>", "<\\1>", html, perl = TRUE)
        },

        # ========================================================================
        # HTML Builder Helper Functions
        # ========================================================================
        # Extract HTML panel builders for readability and dark-theme consistency.

        # A user's level label reaches a table cell as HTML: break a "<" that
        # would open a tag instead of escaping it (an entity would print as typed).
        .cellText = function(x) gsub("<(?=[A-Za-z/!?])", "< ", as.character(x), perl = TRUE),

        .noFrequencyVariables = function()
            .("No selected categorical variable could be tabulated. Choose Standard medical format, Publication-ready descriptives, or Comprehensive descriptive table for numeric measurements."),

        # The notes under the Frequency Tables table.
        .frequencyNotes = function(skipped_vars, has_rows) list(
            legend = if (has_rows)
                .("N and Percent count all cases, including the missing (NA) row. Valid Percent counts only the cases with a recorded value, so it equals Percent for a variable with no missing values."),
            none = if (!has_rows) private$.noFrequencyVariables(),
            skipped = if (length(skipped_vars) > 0L) paste0(
                "<b>", .("Not tabulated"), ":</b> ",
                chartr("[]", "()", paste(unlist(skipped_vars), collapse = "; ")), ". ",
                .("Simple frequency tables tabulate categorical, ordinal, text and logical variables with at most 20 recorded categories. Numeric measurements are not converted to categories automatically. Use another style for measurements; set numeric category codes to Nominal or Ordinal in jamovi, or convert them with factor() in R. Omitted variables do not enter missing-value exclusion or the analysis summary."))),

        .buildWelcomeMessage = function() {
            paste0(
                "<br><strong>", .("Welcome to the Table One Generator"),
                "</strong><br><br><strong>", .("Instructions"), "</strong><p>",
                .("This analysis describes the overall cohort only. It does not compare groups or compute p-values, confidence intervals or standardized mean differences."),
                "</p><ul><li>",
                .("Select numeric, ordinal, categorical, text or logical variables to include in Table One."),
                "</li><li>", .("Choose a table style for the output format."),
                "</li><li>", .("If needed, enable missing-value exclusion (NA). Exclusion may remove entire cases."),
                "</li></ul><p>", .("Please cite the packages and jamovi as referenced below."),
                "</p>")
        },

        # General advice and the all-clear. What the user must know to read the table is a native banner,
        # raised in .checkDataQuality() whether or not this panel is shown.
        .buildDataQualityHtml = function(codes, unique_text, crossed, n_final, n_complete, n_original) {
            recommendations <- c(
                if (length(codes)) paste(
                    if (isTRUE(self$options$nonnormal))
                        .("Median (Q1, Q3) for continuous variables is on: the Standard medical format style reports numeric measurements as median (Q1, Q3).")
                    else
                        .("Median (Q1, Q3) for continuous variables is off: the Standard medical format style reports numeric measurements as mean (SD)."),
                    .("The Comprehensive descriptive table style reports mean (SD), and the Publication-ready descriptives style may report N (percent) per level. Convert the variable to nominal or ordinal if the numbers are category codes rather than measurements.")),
                vapply(unique_text, function(v) private$.formatText(
                    .("Variable '{variable}' has many unique text values. Consider grouping categories."),
                    variable = htmltools::htmlEscape(v)), character(1), USE.NAMES = FALSE))
            if (!crossed && length(recommendations) == 0L)
                return(private$.buildDataQualityOkHtml(n_final, n_complete, n_original))
            paste0(
                if (length(recommendations))
                    paste0("<p><strong>", .("Recommendations"), ":</strong></p><ul>",
                           paste0("<li>", recommendations, "</li>", collapse = ""), "</ul>")
                else
                    paste0("<p>", .("No data quality recommendation beyond the warnings at the top of the results."), "</p>"),
                "<p><em>",
                .("These are descriptive screening heuristics, not validated clinical cutoffs or tests of statistical assumptions."),
                "</em></p>")
        },

        .buildDataQualityOkHtml = function(n_final, n_complete_original, n_original) {
            # Build HTML for successful data quality check
            complete_pct_html <- private$.formatPctHtml(n_complete_original, n_original)
            complete_label <- if (nzchar(private$.frequencyDescription(n_original)))
                .("Weighted complete cases before exclusion") else .("Complete cases in the source data")
            paste0(
                "<h4>", .("Data Quality Check"), "</h4><p><strong>",
                .("Cases in the table"), ":</strong> ",
                private$.formatText(.("N = {n}"), n = n_final), "</p>",
                "<p><strong>", complete_label, ":</strong> ",
                complete_pct_html, "</p>",
                "<p><em>",
                .("None of the sample-size, missing-data or case-loss thresholds this analysis checks was crossed. These are descriptive screening heuristics, not validated clinical cutoffs or tests of statistical assumptions."),
                "</em></p>"
            )
        },

        .setAboutContent = function() {
            if (!isTRUE(self$options$showAbout))
                return(invisible(NULL))
            about_text <- paste0(
                "<div style='background-color: rgba(138, 155, 172, 0.06); padding:15px; color:inherit;'>",
                "<h4>", .("About Table One"), "</h4><p>",
                .("Table One summarizes characteristics of the overall cohort, such as demographics, tumor grade and laboratory measurements. It does not stratify by group or compute p-values, confidence intervals or standardized mean differences."),
                "</p><p>", .("A row is treated as one case. Repeated records are not deduplicated. Frequency weights, when supplied, represent replicated rows, not verified unique patients or a complex survey design."),
                "</p><h5>", .("Output styles"), "</h5><ul><li>",
                .("Standard medical format: continuous variables as mean (SD), or median (Q1, Q3) using R type-7 quartiles when requested; categorical variables as N (percent). Only the second level of a binary factor is displayed, with that level named."),
                "</li><li>",
                .("Publication-ready descriptives: continuous variables as median (Q1, Q3) using type-2 quartiles and adaptive precision; categorical variables as N (percent). A yes/no variable is one row, which names the counted level, such as TRUE, 1 or yes. The Standard medical format uses type-7 quartiles, so small-sample quartiles can differ slightly between the two styles."),
                "</li><li>",
                .("Comprehensive descriptive table: continuous variables as mean (SD) with the range; categorical variables as N (percent)."),
                "</li><li>",
                .("These three styles give the number and percentage of missing values of each variable in columns of their own."),
                "</li><li>",
                .("Simple frequency tables: counts and percentages for categorical, ordinal, text and logical variables with at most 20 recorded categories. A category without observations is listed with a count of 0. Numeric measurements are skipped; convert numeric category codes to factors explicitly. Percent uses all cases; Valid Percent uses recorded cases."),
                "</li></ul><h5>", .("Example interpretation"), "</h5><p>",
                .("If 50 of 100 values are missing and 15 recorded values are category A, the Standard medical format, Publication-ready descriptives and Comprehensive descriptive table styles report A as 15 (30%). Simple frequency tables report Percent as 15% and Valid Percent as 30%. Missingness is reported separately."),
                "</p><p>",
                .("In the Publication-ready descriptives style, a row for TRUE with 0 (0%) means no recorded value was TRUE; it does not mean there were no observations. Check which category the row label names before interpreting a percentage."),
                "</p><h5>", .("Input and missing-data policy"), "</h5><p>",
                .("Actual NA factor levels are treated as missing before exclusion and tabulation. Literal text categories such as NA and Unknown remain categories. Listwise deletion uses only included variables; no imputation is performed."),
                "</p><p>",
                .("When a summary label conflicts with a recorded category, the summary row uses Missing (NA) or Total (all cases), with a numeric suffix if needed. Recorded category labels and counts are unchanged."),
                "</p><p>",
                .("Date, date-time, duration and custom scalar storage classes are omitted before exclusion. Matrix, array and list columns are rejected before R data selection. Convert unsupported inputs to explicitly defined scalar measurements or categories first."),
                "</p><p>",
                .("Numeric variables with fewer than 10 distinct values may be reported as categories by the Publication-ready descriptives style but as measurements by the Standard medical format and Comprehensive descriptive table styles. Set category codes to Nominal or Ordinal in jamovi, or factor() in R."),
                "</p></div>")
            self$results$about$setContent(about_text)
        },
        
        .generateSummary = function(data, vars, original_data, excluded_n, n_complete = NULL) {
            # Report statistics from the ORIGINAL data so true missingness is shown.
            n_original <- nrow(original_data)
            n_final <- nrow(data)
            n_vars <- length(vars)

            # Calculate missing data from ORIGINAL dataset. The complete-case count is
            # computed once in .run() and passed in to avoid recomputing complete.cases().
            if (is.null(n_complete)) n_complete <- sum(complete.cases(original_data))
            n_complete_original <- n_complete
            n_incomplete_original <- n_original - n_complete_original
            # Base the missing-data branch on the raw count, not the rounded percent,
            # so tiny-but-nonzero missingness is not reported as complete data.
            has_missing <- n_incomplete_original > 0L
            complete_pct_html <- private$.formatPctHtml(n_complete_original, n_original)
            missing_pct_html <- private$.formatPctHtml(n_incomplete_original, n_original)
            excluded_pct_html <- private$.formatPctHtml(excluded_n, n_original)

            # Variable type analysis (on final data for consistency)
            var_types <- sapply(data, function(x) {
                if (is.numeric(x)) .("Numeric")
                else if (is.factor(x) || is.character(x)) .("Categorical")
                else if (is.logical(x)) .("Logical")
                else .("Other")
            })
            type_summary <- table(var_types)
            type_text <- paste0(names(type_summary), ": ", type_summary, collapse = "; ")

            # Per-variable missing counts (from ORIGINAL data)
            var_missing <- sapply(vars, function(v) sum(is.na(original_data[[v]])))
            high_missing_vars <- vars[var_missing > n_original * 0.2]  # >20% missing
            # Escape variable names for safe HTML display
            high_missing_vars_safe <- sapply(high_missing_vars, htmltools::htmlEscape)

            # Build summary text with transparent reporting
            orig_template <- if (n_original == 1L && n_vars == 1L) {
                .("{n} case with {variables} summarized variable")
            } else if (n_original == 1L) {
                .("{n} case with {variables} summarized variables")
            } else if (n_vars == 1L) {
                .("{n} cases with {variables} summarized variable")
            } else {
                .("{n} cases with {variables} summarized variables")
            }

            frequency <- private$.frequencyDescription(n_original)
            weighted <- nzchar(frequency)
            sample_label <- if (weighted) .("Frequency-weighted sample") else .("Original dataset")
            complete_label <- if (weighted) .("Weighted complete cases before exclusion") else .("Complete cases (original)")
            missing_label <- if (weighted) .("Weighted missing data before exclusion") else .("Missing data (original)")
            summary_text <- paste0(
                "<div style='background-color: rgba(33, 149, 236, 0.1); padding: 15px; border-left: 4px solid #007bff; margin: 10px 0; color: inherit;'>",
                "<h4>", .("Analysis Summary"), "</h4>",

                # Original dataset info
                if (weighted) paste0("<p>", frequency, "</p>"),
                "<p><strong>", sample_label, ":</strong> ",
                private$.formatText(orig_template, n = n_original, variables = n_vars), "</p>",
                "<p><strong>", complete_label, ":</strong> ", n_complete_original, " (",
                complete_pct_html, ")</p>",

                # Missing data transparency
                if (has_missing) {
                    paste0("<p><strong>", missing_label, ":</strong> ",
                           private$.formatText(.("{percent} of cases have at least one missing value"),
                                               percent = missing_pct_html),
                           if (length(high_missing_vars_safe) > 0) {
                               paste0(" <br><em>", private$.formatText(
                                   .("Variables with >20% missing: {variables}"),
                                   variables = paste(high_missing_vars_safe, collapse = ", ")),
                                   "</em>")
                           } else {
                               ""
                           },
                           "</p>")
                } else {
                    ""
                },

                # Exclusion warning if applicable
                if (excluded_n > 0) {
                    excl_template <- if (excluded_n == 1L) {
                        .("{n} case ({percent}) excluded due to missing values. Final N = {retained}")
                    } else {
                        .("{n} cases ({percent}) excluded due to missing values. Final N = {retained}")
                    }
                    note_template <- if (n_final == 1L) {
                        .("Note: Listwise deletion was applied. The table above shows statistics for the {n} complete case only. All displayed variables use the same complete-case denominator.")
                    } else {
                        .("Note: Listwise deletion was applied. The table above shows statistics for the {n} complete cases only. All displayed variables use the same complete-case denominator.")
                    }
                    paste0("<p><strong>", .("Case exclusion"), ":</strong> ",
                           private$.formatText(excl_template,
                                               n = excluded_n, percent = excluded_pct_html,
                                               retained = n_final), "</p>",
                           "<p><em>", private$.formatText(note_template, n = n_final), "</em></p>")
                } else {
                    sample_template <- if (n_final == 1L) {
                        .("{n} case (no exclusions applied)")
                    } else {
                        .("{n} cases (no exclusions applied)")
                    }
                    paste0("<p><strong>", .("Analysis sample"), ":</strong> ",
                           private$.formatText(sample_template, n = n_final),
                           "</p>",
                           if (has_missing) {
                               paste0("<p><em>",
                                   if (identical(self$options$sty, "t1"))
                                .("Each variable is summarized using its recorded values. Denominators can differ by variable. The Missing column shows the missing percentage for each variable.")
                            else
                                .("Note: Missing values are present but not excluded, so each variable is summarized on its own recorded values and the denominators in the table above can differ by variable. The missing count of each variable is reported in the table."),
                                   "</em></p>")
                           } else {
                               ""
                           })
                },

                "<p><strong>", .("Variable types"), ":</strong> ", type_text, "</p>",
                "<p><em>", .("This Table One summarizes baseline characteristics commonly reported in clinical research manuscripts."), "</em></p>",
                "</div>"
            )
            self$results$summary$setContent(summary_text)
        },
        
        # Every crossed sample-size, missing-data or case-loss threshold is a native notice; the panel keeps
        # the advice on variable storage.
        .checkDataQuality = function(data, vars, original_data, n_complete = NULL) {
            # Descriptive screening heuristics, not validated clinical cutoffs:
            # - Warning thresholds: N < 10, missing > 50%, exclusion > 30%
            # - Caution thresholds: N < 30, missing > 20%, exclusion > 10%

            # Check sample size on FINAL data (after exclusions)
            n_final <- nrow(data)
            n_original <- nrow(original_data)

            warnings <- c()
            cautions <- c()

            # Check sample size (descriptive thresholds)
            if (n_final < 10) {
                # STRONG_WARNING: Very small sample
                warnings <- c(warnings, private$.formatText(.("Very small final sample size (N = {n}). With fewer than 10 cases, one case represents more than 10 percentage points of the total. Summaries can be sensitive to individual observations. Report counts and consider the risk of identifying individuals. This analysis is descriptive only; no test or confidence interval is computed."), n = n_final))
            } else if (n_final < 30) {
                # WARNING: Small sample
                cautions <- c(cautions, private$.formatText(.("Small final sample size (N = {n}). Each case represents more than 3 percentage points of the total. Percentages in sparse categories can be unstable and individual cases may be identifiable. Report counts alongside percentages."), n = n_final))
            }

            # Check missing data from ORIGINAL dataset. The complete-case count is
            # computed once in .run() and passed in to avoid recomputing complete.cases().
            if (is.null(n_complete)) n_complete <- sum(complete.cases(original_data))
            n_incomplete <- n_original - n_complete
            # Same one-decimal percentage as the summary above these messages.
            missing_label <- sprintf("%s (%d/%d)", private$.formatPctPlain(n_incomplete, n_original),
                                     n_incomplete, n_original)
            weighted <- nzchar(private$.frequencyDescription(n_original))
            if (n_incomplete > n_original * 0.5) {
                # STRONG_WARNING: High missing data
                template <- if (weighted)
                    .("High missing data rate after applying frequency weights. Before exclusions, {missing} weighted cases have at least one missing value. Results may not represent the full sample. Report missing-data patterns and review the missing-data strategy.")
                else
                    .("High missing data rate in original dataset: {missing} cases have at least one missing value. More than half of cases are incomplete. Results may not represent the full sample. Report missing-data patterns and review the missing-data strategy; this analysis does not impute values.")
                warnings <- c(warnings, private$.formatText(template, missing = missing_label))
            } else if (n_incomplete > n_original * 0.2) {
                # WARNING: Moderate missing data
                template <- if (weighted)
                    .("Moderate missing data after applying frequency weights. Before exclusions, {missing} weighted cases have at least one missing value. Report missing-data patterns and compare complete with incomplete cases.")
                else
                    .("Moderate missing data in original dataset: {missing} cases have at least one missing value. Report missing-data patterns and compare complete with incomplete cases. This analysis does not impute values.")
                cautions <- c(cautions, private$.formatText(template, missing = missing_label))
            }

            # Warn if large proportion excluded
            if (n_original > n_final) {
                n_excluded <- n_original - n_final
                excluded_label <- sprintf("%s (%d/%d)", private$.formatPctPlain(n_excluded, n_original),
                                          n_excluded, n_original)
                if (n_excluded > n_original * 0.3) {
                    # STRONG_WARNING: Large exclusion
                    warnings <- c(warnings, private$.formatText(.("Large case loss due to missing data: {excluded} cases excluded; {n} retained. Results may not represent the full sample. Review the missing-data strategy and consider a sensitivity analysis."), excluded = excluded_label, n = n_final))
                } else if (n_excluded > n_original * 0.1) {
                    # WARNING: Notable exclusion
                    cautions <- c(cautions, private$.formatText(.("Notable case loss: {excluded} cases excluded; {n} retained. Compare excluded with included cases to assess potential bias."), excluded = excluded_label, n = n_final))
                }
            }

            # Storage types that change how the table must be read. Threshold of `codes`: gtsummary's own
            # numeric/categorical cut-off, measured on gtsummary 2.5.1/2.6.1: <10 distinct values -> n (%)
            # per level, also in a small case series, so t2 always warns and the others above 10 values.
            codes <- tiny <- unique_text <- character()
            # Numbers never get here in t4, which leaves them out and names them under its table.
            is_t2 <- identical(self$options$sty, "t2")
            for (var in intersect(vars, names(data))) {
                value <- data[[var]][!is.na(data[[var]])]
                n_unique <- length(unique(value))
                if (is.numeric(value) && length(value) > 0L) {
                    if (n_unique < 10 && (is_t2 || length(value) > 10))
                        codes <- c(codes, var)
                    max_abs <- max(abs(value))
                    if (is.finite(max_abs) && max_abs > 0 && max_abs < 1e-6)
                        tiny <- c(tiny, var)
                } else if (!is.logical(value) && n_unique > 10 && n_unique > length(value) * 0.8) {
                    unique_text <- c(unique_text, var)
                }
            }
            if (length(codes))
                cautions <- c(cautions, private$.formatText(
                    if (is_t2)
                        .("Stored as numbers but with fewer than 10 distinct values: {variables}. This table style shows them as categories, with N (percent). If they are measurements, choose another table style.")
                    else
                        .("Stored as numbers but with fewer than 10 distinct values: {variables}. The table treats them as measurements. If the numbers are category codes, set the variables to Nominal or Ordinal in jamovi, or use factor() in R."),
                    variables = paste(codes, collapse = "; ")))
            if (length(tiny))
                cautions <- c(cautions, private$.formatText(
                    .("All values are below 0.000001 in size: {variables}. They can read as 0 in the table. Consider rescaling the units before summarizing."),
                    variables = paste(tiny, collapse = "; ")))

            for (w in warnings) private$.addNotice("STRONG_WARNING", w)
            for (w in cautions) private$.addNotice("WARNING", w)
            if (isTRUE(self$options$showDataQuality))
                self$results$assumptions$setContent(private$.buildDataQualityHtml(
                    codes, unique_text, crossed = length(warnings) + length(cautions) > 0,
                    n_final, n_complete, n_original))
        },

        # jmvcore's own sourcifier writes `vars = vars(Ki-67 (%))` - unquoted and
        # unbackticked - and quotes other character values without escaping while
        # emitting undeclared option names and list/env keys verbatim. Filter to
        # declared options, emit bare `data = data` only for jmvcore's synthetic
        # data entry, encode every character literal with encodeString(), and drop
        # unexpected container types so restored .omv/.omt options cannot inject
        # syntax.
        .sourcifyOption = function(option) {
            if (!option$name %in% names(formals(tableone))) {
                return("")
            }
            if (identical(option$name, "data")) {
                if (is.list(option) && !inherits(option, "Option")) {
                    return("data = data")
                }
                return("")
            }
            value <- option$value
            if (is.list(value) || is.environment(value)) {
                return("")
            }
            if (identical(option$name, "vars")) {
                if (!is.character(value) || length(value) == 0L || anyNA(value)) {
                    return("")
                }
                return(paste0(
                    "vars = c(",
                    paste(encodeString(value, quote = '"'), collapse = ", "),
                    ")"))
            }
            if (is.character(value)) {
                if (length(value) != 1L || is.na(value) || identical(value, option$default)) {
                    return("")
                }
                return(paste0(option$name, " = ", encodeString(value, quote = '"')))
            }
            if (is.logical(value) || is.numeric(value)) {
                return(super$.sourcifyOption(option))
            }
            ""
        },

        .setReportSentence = function(data, vars, original_data, excluded_n, n_complete = NULL) {
            n_final <- nrow(data)
            n_original <- nrow(original_data)
            n_vars <- length(vars)

            # Complete-case count computed once in .run(); recompute only as a fallback.
            if (is.null(n_complete)) n_complete <- sum(complete.cases(original_data))
            # Base the completeness branch on the raw count, not the rounded percent,
            # so tiny-but-nonzero missingness is not reported as complete data.
            n_incomplete <- n_original - n_complete
            has_missing <- n_incomplete > 0L
            missing_pct_str <- private$.formatPctPlain(n_incomplete, n_original)

            # Build variable list description
            var_list <- if (n_vars <= 3) {
                paste(vars, collapse = ", ")
            } else {
                private$.formatText(
                    if (n_vars == 4L) .("{variables}, and {n} other variable")
                    else .("{variables}, and {n} other variables"),
                    variables = paste(head(vars, 3), collapse = ", "), n = n_vars - 3L)
            }

            # Build factual missing-data clause (avoid unsourced severity bands
            # that could conflict with the Data Quality panel or displayed rounding).
            missing_clause <- if (!has_missing) {
                .("Complete data were available for all cases.")
            } else if (n_incomplete == 1L) {
                private$.formatText(
                    .("Missing values were present in 1 of {total} cases ({percent})."),
                    total = n_original, percent = missing_pct_str)
            } else {
                private$.formatText(
                    .("Missing values were present in {n} of {total} cases ({percent})."),
                    n = n_incomplete, total = n_original, percent = missing_pct_str)
            }

            # This text is designed to be selected and pasted, and the leading
            # clause is a self-contained sentence a user can copy on its own. When
            # rows were dropped by listwise deletion it therefore has to name the
            # ANALYSED cohort, not the screened one, or it reports a number the
            # table below does not show.
            frequency <- private$.frequencyDescription(n_original)
            report_text <- if (nzchar(frequency)) {
                private$.formatText(
                    if (excluded_n > 0)
                        .("Table One summarizes baseline characteristics for a complete-case frequency-weighted sample of {n}. {frequency} Variables included {variables}. {missing}")
                    else
                        .("Table One summarizes baseline characteristics for a frequency-weighted sample of {n}. {frequency} Variables included {variables}. {missing}"),
                    n = n_final, frequency = frequency, variables = var_list, missing = missing_clause)
            } else if (excluded_n > 0) {
                private$.formatText(
                    if (n_final == 1L)
                        .("Table One summarizes baseline characteristics of the {n} case with complete data for all listed variables (of {screened} cases in the data). Variables included {variables}. {missing}")
                    else
                        .("Table One summarizes baseline characteristics of the {n} cases with complete data for all listed variables (of {screened} cases in the data). Variables included {variables}. {missing}"),
                    n = n_final, screened = n_original, variables = var_list, missing = missing_clause)
            } else {
                private$.formatText(
                    if (n_original == 1L)
                        .("Table One summarizes baseline characteristics of {n} case. Variables included {variables}. {missing}")
                    else
                        .("Table One summarizes baseline characteristics of {n} cases. Variables included {variables}. {missing}"),
                    n = n_original, variables = var_list, missing = missing_clause)
            }

            # Format with copy button styling
            html_output <- paste0(
                "<div style='background-color: rgba(33, 152, 255, 0.07); border: 2px solid #4682b4; border-radius: 5px; padding: 15px; margin: 10px 0; color: inherit;'>",
                "<h4 style='margin-top: 0;'>", .("Copy-Ready Report Sentence"), "</h4>",
                "<p style='font-family: Georgia, serif; font-size: 14px; line-height: 1.6;'>",
                htmltools::htmlEscape(report_text),
                "</p>",
                "<p style='margin-bottom: 0; font-size: 12px; opacity: 0.8;'>",
                "<em>",
                if (nzchar(frequency))
                    .("Counts represent replicated observations under frequency weights. Check the unit of observation before interpreting totals as patient counts.")
                else
                    .("Select and copy the text above for your manuscript. Counts refer to rows, not verified unique patients; repeated records are not deduplicated. Edit as needed for your specific reporting requirements."),
                "</em>",
                "</p>",
                "</div>"
            )

            self$results$reportSentence$setContent(html_output)
        }
  ), # End of private list.
  public = list(
        #' @description Initialize the analysis, validating original R column shapes and empty selections.
        #' @param noThrow Whether initialization errors are stored in the results.
        init = function(noThrow = FALSE) {
            # Validate original columns before jmvcore::select() can flatten a
            # matrix/list and silently reinterpret its first component.
            if (is.data.frame(private$.data) && private$.status == "none") {
                selected <- intersect(self$options$vars, names(private$.data))
                shaped <- Filter(function(v) {
                    value <- private$.data[[v]]
                    !is.null(dim(value)) || is.list(value)
                }, selected)
                if (length(shaped) > 0L) {
                    message <- private$.formatText(
                        .("Unsupported non-scalar columns: {variables}. Matrix, array and list columns cannot be summarized. Select scalar columns or explicitly extract the intended measurements first."),
                        variables = paste(shaped, collapse = "; "))
                    if (isTRUE(noThrow)) {
                        self$setError(message)
                        return(invisible(NULL))
                    }
                    private$.rejectPlain(message)
                }
                # Restore the original frame after the initial selection and validation.
                if (!length(selected)) {
                    source_data <- private$.data
                    private$.data <- .descriptivesInput(source_data, self$options)
                    on.exit(private$.data <- source_data, add = TRUE)
                }
            }
            .descriptivesWithWeights(private, super$init(noThrow))
        },
        #' @description Retain the unexpanded input when reusing a weighted analysis.
        #' @param noThrow Whether run errors are stored in the results.
        run = function(noThrow = FALSE) {
            .descriptivesWithWeights(private, super$run(noThrow), self$options)
        },
        #' @description
        #' Generate R source code for Table One analysis
        #' @return Character string with R syntax for reproducible analysis
        asSource = function() {
            if (length(self$options$vars) == 0)
                return("")

            # .asArgs() already walks every option (data and vars included) and
            # calls .sourcifyOption() on each, so nothing may be emitted by hand
            # here: doing so produced `vars = ...` twice and the pasted snippet
            # died with 'formal argument "vars" matched by multiple actual
            # arguments'.
            pkg_name <- utils::packageName()
            if (is.null(pkg_name)) pkg_name <- "ClinicoPath"  # fallback

            paste0(pkg_name, "::tableone(", private$.asArgs(incData = TRUE), ")")
        }
  ) # End of public list.
) # End of R6Class definition.
