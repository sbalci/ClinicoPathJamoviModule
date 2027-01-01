#' @title Segmented Total Bar Charts
#' @description
#' Create segmented total bar charts (100% stacked bars) that show proportional
#' breakdowns within categories. Perfect for displaying composition data where
#' each bar represents 100% and segments show relative proportions.
#'
#' @details
#' This module creates segmented total bar charts using ggplot2, where:
#' - Each bar represents 100% of the total for that category
#' - Segments within bars show relative proportions
#' - Colors distinguish different segments
#' - Labels can show percentages and/or raw counts
#'
#' The visualization approach is inspired by the ggsegmentedtotalbar package
#' (https://github.com/ozancanozdemir/ggsegmentedtotalbar) by Ozancan Ozdemir.
#' This implementation uses a clean ggplot2-based approach optimized for
#' clinical research workflows within the jamovi environment
#'
#' @importFrom R6 R6Class
#' @importFrom jmvcore .
#' @importFrom magrittr %>%
#' @importFrom ggplot2 ggplot aes geom_col position_dodge coord_flip
#' @importFrom ggplot2 theme_minimal theme_classic theme_bw labs scale_fill_brewer
#' @importFrom ggplot2 scale_fill_viridis_d geom_text element_text element_blank theme element_rect
#' @importFrom ggplot2 element_line margin scale_y_continuous scale_fill_manual expansion unit
#' @importFrom ggplot2 facet_wrap vars
#' @importFrom dplyr group_by summarise mutate arrange desc count ungroup filter if_else n
#' @importFrom stats chisq.test fisher.test mantelhaen.test xtabs sd qnorm
#' @importFrom grDevices colorRampPalette
#' @importFrom scales percent
#' @importFrom stringr str_to_title
#' @importFrom rlang sym .data
#' @return An \code{R6} class generator object for the \code{jjsegmentedtotalbarClass} backend; used internally by the jamovi analysis wrapper and not called directly.

jjsegmentedtotalbarClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "jjsegmentedtotalbarClass",
    inherit = jjsegmentedtotalbarBase,
    private = list(

        # Internal data storage (computed on-demand for better memory management)
        .processed_data = NULL,
        .composition_data = NULL,
        .preset_config = NULL,
        .var_labels = NULL,
        # The preset and variable labels .displayOpt() / .varLabel() resolve against.
        # .run() sets them; .plot() overwrites them from image$state for the duration of one
        # render, because on the export path .run() never ran and every private$ field
        # holds its initial value.
        .renderPreset = NULL,
        .renderVarLabels = NULL,
        # Rows actually analysed, after missing-value handling. This is the only
        # defensible "N" - the summed Value Variable is a quantity, not a count of
        # cases, unless the input happens to be pre-aggregated frequencies.
        .n_rows_analysed = NULL,
        # Category levels in data order, before Sort Categories re-levels them for display. The
        # tests use this order so a display option cannot invert the Fisher odds ratio
        # (release review 2026-12-21).
        .x_levels_orig = NULL,
        # The '(Missing)' labels added when Exclude missing values is off, by role. Those rows are
        # drawn and tabulated, but never enter a hypothesis test (release review 2026-12-21).
        .missing_levels = list(),
        # Main test or panel-only flag for the clinical summary. NULL when no test ran.
        .mainTest = NULL,

        # Initialize notice collection list
        .noticeList = list(),

        .sourcifyOption = function(option) {
            declared_opts <- c("data", setdiff(names(formals(self$options$initialize)), "..."))
            if (!option$name %in% declared_opts)
                return("")
            if (identical(option$name, "data"))
                return(super$.sourcifyOption(option))
            value <- option$value
            if (is.list(value) || length(value) > 1L)
                return("")
            if (inherits(option, "OptionVariable")) {
                if (is.null(value) || !is.character(value) || length(value) != 1L || is.na(value) || !nzchar(value))
                    return("")
                if (make.names(value) == value && !grepl("^\\.\\.[0-9]+$", value))
                    return(super$.sourcifyOption(option))
                return(paste0(option$name, " = ", encodeString(value, quote = '"')))
            }
            if (is.character(value)) {
                if (length(value) != 1L || is.na(value) || identical(value, option$default))
                    return("")
                return(paste0(option$name, " = ", encodeString(value, quote = '"')))
            }
            super$.sourcifyOption(option)
        },

        # Sanitize user-supplied variable/level labels placed in table footnotes or
        # text cells: jamovi parses both as HTML (so break "<tag" openers without
        # entity-encoding), and Table$setNote() re-translates and cuts at " [" (so
        # map [] to () for notes while preserving real names in cells).
        .safeLabel = function(x, note = TRUE) {
            x <- as.character(x)
            x[!is.na(x) & !nzchar(trimws(x))] <- .("blank")
            if (note) x <- chartr("[]", "()", x)
            gsub("<([A-Za-z/!?])", "< \\1", x)
        },

        # Extract human-readable variable labels (e.g. haven / labelled "label" attributes)
        .extractVarLabels = function(raw_data, vars) {
            out <- list()
            if (is.null(raw_data)) return(out)
            for (v in unique(vars[!is.na(vars) & nzchar(vars)])) {
                if (v %in% names(raw_data)) {
                    lbl <- attr(raw_data[[v]], "label", exact = TRUE)
                    if (is.character(lbl) && length(lbl) == 1L && nzchar(trimws(lbl))) {
                        out[[v]] <- trimws(lbl)
                    }
                }
            }
            out
        },

        .varLabel = function(var_name) {
            if (is.null(var_name) || !nzchar(var_name)) return("")
            lbls <- private$.renderVarLabels
            if (!is.null(lbls) && !is.null(lbls[[var_name]]) && nzchar(lbls[[var_name]])) {
                return(lbls[[var_name]])
            }
            var_name
        },

        .metricName = function(df = NULL, metric = "value") {
            # Deterministic names also resolve correctly after state serialization.
            roles <- c(self$options$x_var, self$options$fill_var, self$options$facet_var)
            internal_nm <- paste0("..", metric)
            while (internal_nm %in% roles) internal_nm <- paste0(internal_nm, "_")
            if (is.null(df) || internal_nm %in% names(df)) internal_nm else metric
        },

        .metricVec = function(df, metric = "value") {
            df[[private$.metricName(df, metric)]]
        },

        # Retain extra decimal places only when rounding would imply absence or unanimity.
        .fmtShare = function(x, digits = 1L, trim = FALSE) {
            if (!is.finite(x)) return("NA")
            for (k in seq.int(digits, 15L)) {
                label <- sprintf("%.*f", k, x)
                if ((x > 0 && as.numeric(label) == 0) ||
                    (x < 100 && as.numeric(label) == 100)) next
                if (trim && k == digits) return(as.character(as.numeric(label)))
                return(label)
            }
            sprintf("%.17g", x)
        },

        # The Value Variable is `permitted: [numeric]` and `suggested: [continuous]`,
        # so a category total is very often NOT a whole number. Formatting one with
        # sprintf("%d") is a hard R error ("invalid format '%d'"), which took down
        # the whole analysis for every continuous input; as.integer() instead
        # silently truncated 1547.8 to "1547". Print whole totals as integers and
        # fractional totals to one decimal, retaining precision below one.
        .fmtTotal = function(x) {
            if (length(x) != 1 || !is.finite(x))
                return("NA")
            if (x > 0 && x < 1)
                return(base::format(x, digits = 4L, trim = TRUE, scientific = FALSE))
            if (abs(x - round(x)) < 1e-9)
                formatC(round(x), format = "f", digits = 0, big.mark = "")
            else
                formatC(x, format = "f", digits = 1, big.mark = "")
        },

        # TRUE when every category total is a non-negative whole number, i.e. the
        # Value Variable behaves like a frequency. Chi-square is only defined on
        # counts, and the wording of the summaries depends on this too.
        .isCountData = function() {
            d <- private$.processed_data
            if (is.null(d) || !nrow(d))
                return(FALSE)
            cnts <- private$.metricVec(d, "count")
            all(is.finite(cnts)) &&
                all(abs(cnts - round(cnts)) < 1e-9) &&
                all(cnts >= 0)
        },

        # Read an option that may not exist in the compiled R/<fn>.h.R yet.
        # jmvcore's `$` ERRORS on an undeclared option ("options$x does not
        # exist") rather than returning NULL, so a .a.yaml addition that has not
        # been through jmvtools::prepare() takes down the whole analysis. Falling
        # back here means a stale header degrades to "the test did not run" - the
        # safe direction - instead of a crash.
        # Why a laid-out test has no result, by row key.
        .emptyTests = character(0),
        .testNoteKeys = c("count_assumption", "stdres_note", "missing_excluded", "panel_holm", "statistic_col"),

        .optionOr = function(name, default) {
            tryCatch(self$options[[name]], error = function(e) default)
        },

        # Declared defaults, mirrored from jamovi/jjsegmentedtotalbar.a.yaml. Used
        # only to tell "the user left this alone" from "the user chose this".
        .presetDefaults = list(
            color_palette = "clinical", chart_style = "clinical",
            show_percentages = FALSE,   percentage_format = "integer"
        ),

        # Resolve a display option, honouring the selected Clinical Analysis Preset.
        #
        # The preset used to be stored in .preset_config and then read by nothing
        # except the guidance panel, so every preset produced a byte-identical
        # plot while its description promised a "predefined configuration".
        # self$options is read-only in jamovi, so the preset cannot be written
        # back into the options - it has to be applied where the value is read.
        # An explicit user choice always wins; the preset only fills in a control
        # the user has left at its default. These four options are purely
        # cosmetic, so this cannot change any reported number.
        .displayOpt = function(name) {
            user_value <- self$options[[name]]
            cfg <- private$.renderPreset
            if (is.null(cfg) || is.null(cfg[[name]]))
                return(user_value)
            if (identical(user_value, private$.presetDefaults[[name]]))
                return(cfg[[name]])
            user_value
        },

        # Collect notices into a single pre-declared `type: Html` item (`warnings`) so
        # Emit notices via shared native jmvcore::Notice helper
        .addNotice = function(type, title, content) {
          private$.noticeList[[length(private$.noticeList) + 1]] <- list(
            type = type,
            title = title,
            content = content
          )
        },

        .renderNotices = function() {
          .renderNativeNotices(self, private$.noticeList)
        },

        .instructionsHtml = function() {
            has_x <- !is.null(self$options$x_var) && nzchar(self$options$x_var)
            has_y <- !is.null(self$options$y_var) && nzchar(self$options$y_var)
            has_fill <- !is.null(self$options$fill_var) && nzchar(self$options$fill_var)
            has_facet <- !is.null(self$options$facet_var) && nzchar(self$options$facet_var)

            chk <- function(ok, lbl, detail) {
                mark <- if (ok) "[x]" else "[ ]"
                val <- if (ok) paste0(" <em>(", htmltools::htmlEscape(detail), ")</em>") else ""
                paste0("<li style='margin: 4px 0;'><code>", mark, "</code> <strong>", lbl, "</strong>", val, "</li>")
            }

            paste0(
                "<div style='font-family: sans-serif; max-width: 780px; line-height: 1.5; color: inherit;'>",
                "<div style='background-color: rgba(88, 88, 88, 0.06); border-left: 4px solid #2563eb; padding: 16px; border-radius: 6px; margin-bottom: 12px; color: inherit;'>",
                "<h3 style='margin: 0 0 6px 0; color: inherit;'>", .("Segmented Total Bar Charts"), "</h3>",
                "<p style='margin: 0; color: inherit;'>",
                .("Compare proportional compositions across categories using 100% stacked bars or Flerlage segmented total bars."),
                "</p>",
                "</div>",
                "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 14px; border-radius: 6px; color: inherit;'>",
                "<h4 style='margin: 0 0 8px 0; color: inherit;'>", .("Setup Progress"), "</h4>",
                "<ul style='list-style: none; padding-left: 4px; margin: 0 0 10px 0;'>",
                chk(has_x, .("Category Variable (X-axis):"), self$options$x_var),
                chk(has_y, .("Value Variable (Y-axis):"), self$options$y_var),
                chk(has_fill, .("Segment Variable (Fill):"), self$options$fill_var),
                chk(has_facet, .("Panel Variable (Optional):"), self$options$facet_var),
                "</ul>",
                "<p style='margin: 0; font-size: 13px; color: inherit;'>",
                .("Select the three required variables in the left panel to compute composition tables and clinical summaries; tick 'Plot' to render the chart."),
                "</p>",
                "</div>",
                "</div>"
            )
        },

        # Every Statistical Tests row goes through here, so a statistic that is not computed (Fisher's Cramer's
        # V; its statistic on a table larger than 2x2; a failed test) is a blank cell (""), not a double NA,
        # which jamovi prints as "NaN". $asDF still reads it back as NA.
        .addTestRow = function(rowKey, values) {
            # module audit 2026-12-07 [LOW] (C4): blank every missing non-character cell
            # (the error row's NA_integer_ df rendered "."), not only doubles.
            values <- lapply(values, function(v) if (length(v) == 1L && !is.character(v) && is.na(v)) "" else v)
            .fillRow(self$results$statistical_tests, rowKey = rowKey, values = values)
        },

        # The tests that will be run, one row each, named by row key. A text panel variable has no
        # categories before the run, so its rows are added then.
        .layoutTests = function() {
            private$.emptyTests <- character(0)
            .deleteTableRows(self$results$statistical_tests)
            opts <- self$options
            if (is.null(opts$x_var) || is.null(opts$y_var) || is.null(opts$fill_var) ||
                !isTRUE(opts$show_statistical_tests) || !isTRUE(private$.optionOr("y_is_count", FALSE)))
                return(invisible(NULL))
            labels <- c()
            facet_var <- opts$facet_var
            fisher <- isTRUE(private$.optionOr("fisher_exact", FALSE))
            if (is.null(facet_var) || !nzchar(facet_var)) {
                labels <- c(chisq = .("Pearson's Chi-square"), if (fisher) c(fisher = .("Fisher's Exact Test")))
            } else {
                panels <- levels(self$data[[facet_var]])
                panels <- panels[!is.na(panels)]
                if (length(panels) >= 2L) labels <- c(cmh = .("Cochran-Mantel-Haenszel"))
                for (p in panels) {
                    p_lbl <- private$.safeLabel(p, note = FALSE)
                    labels[paste0("chisq:", p)] <- .fmt(.("Pearson's Chi-square ({panel})"), panel = p_lbl)
                    if (fisher) labels[paste0("fisher:", p)] <- .fmt(.("Fisher's Exact Test ({panel})"), panel = p_lbl)
                }
            }
            if (length(labels) <= 200L)
                .layoutRows(self$results$statistical_tests, names(labels),
                            lapply(unname(labels), function(x) list(test_name = x)))
        },

        .emptyTestKeys = function() {
            table <- self$results$statistical_tests
            Filter(function(key) {
                said <- table$getCell(rowKey = key, "interpretation")$value
                is.null(said) || is.na(said) || !nzchar(said)
            }, as.character(unlist(table$rowKeys)))
        },

        # A test without a result keeps its row, with blank cells and the reason.
        .explainEmptyTests = function() {
            table <- self$results$statistical_tests
            for (key in private$.emptyTestKeys()) {
                why <- private$.emptyTests[key]
                .blankRow(table, key, list(test_name = table$getCell(rowKey = key, "test_name")$value), "test_name",
                    if (is.na(why)) .("This test has no result; a message above the results says why.") else unname(why))
            }
        },

        # jmvcore has no public way to clear a table's row names (deleteRows() leaves them
        # stale), so the one private write lives in the shared .deleteTableRows() (R/utils.R).
        .clearTableRows = function(table) {
            if (is.null(table)) return(invisible(NULL))
            .deleteTableRows(table)
        },

        .syncPlotSize = function() {
            width_px <- self$options$plot_width * 72
            height_px <- self$options$plot_height * 72
            if (!is.null(self$results$plot) && is.function(self$results$plot$setSize)) {
                self$results$plot$setSize(width = width_px, height = height_px)
            }
        },

        # Clear all data-derived results of a reused R6 instance. .run() calls this only
        # once the inputs are accepted (or no variables are chosen).
        .resetResults = function() {
            if (!is.null(self$results$plot)) {
                self$results$plot$setState(NULL)
            }

            if (!is.null(self$results$summary)) {
                self$results$summary$setRow(
                    rowNo = 1,
                    values = list(
                        categories = NA_integer_,
                        segments = NA_integer_,
                        rows_analysed = NA_integer_,
                        total_observations = "",  # blank: a double NA prints "NaN" (library-audit 2026-12-05 [HIGH] follow-up)
                        chart_type = NA_character_
                    )
                )
                self$results$summary$setNote("summed_value", NULL)
            }

            private$.clearTableRows(self$results$composition_table)
            self$results$composition_table$setNote("summed_value", NULL)

            for (key in names(private$.detailedStatsLabels())) {
                self$results$detailed_stats$setRow(
                    rowKey = key,
                    values = list(count = "", value = "", percentage = "", details = "")
                )
            }

            if (!is.null(self$results$statistical_tests)) {
                private$.layoutTests()
                for (key in private$.testNoteKeys)
                    self$results$statistical_tests$setNote(key, NULL)
            }

            # module audit 2026-12-07 [LOW] (C2): "" is skipped by the client, so a panel left ticked
            # kept the previous text; "<div></div>" actually clears it.
            if (!is.null(self$results$interpretation)) {
                self$results$interpretation$setContent("<div></div>")
            }
            if (!is.null(self$results$clinical_summary)) {
                self$results$clinical_summary$setContent("<div></div>")
            }
            if (!is.null(self$results$explanations) && !isTRUE(self$options$showExplanations)) {
                self$results$explanations$setContent("<div></div>")
            }
        },

        # detailed_stats has a fixed row set, so .init()
        # scaffolds the rows and .run() fills them with setRow()
        .detailedStatsLabels = function() {
            c(categories    = .("Total Categories"),
              segments      = .("Total Segments"),
              total         = .("Total Summed Value"),
              min_pct       = .("Min Percentage"),
              max_pct       = .("Max Percentage"),
              most_variable = .("Most Variable Segment"))
        },

        .init = function() {
            labels <- private$.detailedStatsLabels()
            for (key in names(labels))
                self$results$detailed_stats$addRow(rowKey = key,
                    values = list(measure = unname(labels[[key]])))
            self$results$detailed_stats$setNote(
                "most_variable_def",
                .("Most Variable Segment uses the standard deviation (SD) of segment percentages across all non-empty bars, including 0% cells. With panels this includes differences between panels. Fewer than two non-empty bars give N/A."),
                init = TRUE
            )

            needs_vars <- is.null(self$options$x_var) ||
                is.null(self$options$y_var) ||
                is.null(self$options$fill_var)
            if (needs_vars) {
                self$results$instructions$setContent(private$.instructionsHtml())
                self$results$instructions$setVisible(TRUE)
            }

            private$.layoutTests()

            # Set plot size based on user options
            private$.syncPlotSize()

            # Apply clinical presets if selected (visibility is declarative in .r.yaml)
            private$.applyPresetConfiguration()
            if (self$options$analysis_preset != "custom") {
                private$.updatePresetGuidance()
            }
        },

        .run = function() {
            private$.noticeList <- list()
            private$.processed_data <- NULL
            private$.composition_data <- NULL
            private$.var_labels <- NULL
            private$.renderVarLabels <- NULL
            private$.n_rows_analysed <- NULL
            private$.x_levels_orig <- NULL
            private$.missing_levels <- list()
            private$.mainTest <- NULL

            # Get data
            data <- self$data

            # Extract variable names
            x_var <- self$options$x_var
            y_var <- self$options$y_var
            fill_var <- self$options$fill_var
            facet_var <- self$options$facet_var
            if (is.null(facet_var) || identical(facet_var, "") || length(facet_var) == 0) {
                facet_var <- NULL
            }

            # Check if required variables are specified
            configured <- !is.null(x_var) && !is.null(y_var) && !is.null(fill_var)
            # Every reject() comes before the first write, so a refused run leaves the previous results for
            # jamovi to grey.
            if (configured) {
                # Validate data
                if (nrow(data) == 0) {
                    jmvcore::reject(.("No data available for analysis. Check the active row filters and selected variables."))
                }

                # Prepare data
                private$.var_labels <- private$.extractVarLabels(data, c(x_var, y_var, fill_var, facet_var))
                private$.renderVarLabels <- private$.var_labels
                private$.processData(data, x_var, y_var, fill_var, facet_var)
            }

            # Sync plot dimensions and preset configuration on every run (jamovi may reuse R6 instance)
            private$.syncPlotSize()
            private$.applyPresetConfiguration()
            if (self$options$analysis_preset != "custom") {
                private$.updatePresetGuidance()
            } else if (!is.null(self$results$preset_guidance)) {
                self$results$preset_guidance$setContent("")
            }

            private$.resetResults()

            if (!configured) {
                self$results$instructions$setContent(private$.instructionsHtml())
                self$results$instructions$setVisible(TRUE)
                private$.renderNotices()
                return()
            }

            # Hide onboarding instructions once active data processing begins
            self$results$instructions$setVisible(FALSE)

            # Serialize processed data into the plot state so the plot re-renders
            # on option changes and survives reopening a saved .omv (which renders
            # without re-running .run(), leaving private$.processed_data NULL).
            if (!is.null(private$.processed_data)) {
                # The preset and variable labels have to TRAVEL WITH THE STATE too.
                # .displayOpt() / .varLabel() read fields that only .run() fills, so on the
                # export path preset-driven display options and variable labels would revert
                # without carrying them in image$state.
                self$results$plot$setState(list(
                    data = as.data.frame(private$.processed_data),
                    preset = private$.preset_config,
                    var_labels = private$.var_labels))

                # Update summary, composition, detailed stats, and opt-in narrative panels
                private$.updateSummary()
                private$.updateComposition()
                private$.updateDetailedStats()
                if (isTRUE(private$.optionOr("showInterpretation", FALSE))) {
                    private$.createInterpretation()
                }
            }

            # Perform statistical tests if requested.
            #
            # Two gates, because they catch different things. The data check
            # rejects what is demonstrably not a frequency (fractional or negative
            # totals). The user affirmation covers what no check can see: a
            # whole-number MEASUREMENT is indistinguishable from a count in the
            # data, and running chi-square on one manufactures significance
            # (chi2 = 277.5 on random costs in dollars, 27750.5 on the same money
            # in cents). The GUI disables the test until y_is_count is ticked;
            # this branch also covers callers coming in through the R wrapper.
            # module audit 2026-12-07 [LOW]: variable names in notices are htmlEscape()d so the
            # notice sink's tag stripper cannot remove a tag-like name such as "<Age>".
            if (self$options$show_statistical_tests) {
                if (!isTRUE(private$.optionOr("y_is_count", FALSE))) {
                    private$.addNotice("STRONG_WARNING", .("Chi-square not run"),
                        .fmt(
                            .("The chi-square test needs the summed values to be frequencies. Tick 'Value Variable counts cases' to confirm that '{var}' counts cases, not a measurement such as cost, size or score. The test manufactures significance on a measurement because its value depends on the unit you measured in."),
                            var = htmltools::htmlEscape(self$options$y_var)
                        ))
                } else if (!private$.isCountData()) {
                    private$.addNotice("STRONG_WARNING", .("Chi-square not run"),
                        .fmt(
                            .("'{var}' was declared to be a count, but its category totals are fractional or negative, so they cannot be frequencies. The chi-square test was skipped."),
                            var = htmltools::htmlEscape(self$options$y_var)
                        ))
                } else {
                    if (identical(self$options$analysis_preset, "temporal")) {
                        private$.addNotice("STRONG_WARNING", .("Repeated-measures caution"),
                            .("Temporal template selected with statistical testing enabled: Pearson's chi-square and Cochran-Mantel-Haenszel tests require independent observations across time points. If the same patients are measured at multiple visits, p-values are invalid due to within-subject correlation; use repeated-measures models (e.g., McNemar/Bowker, GEE, or mixed-effects regression)."))
                    }
                    private$.performStatisticalTests(facet_var = facet_var)
                }
                private$.explainEmptyTests()
            }

            # The clinical summary quotes the test result, so it is written after the tests run.
            if (!is.null(private$.processed_data) && isTRUE(private$.optionOr("showSummary", FALSE))) {
                private$.createClinicalSummary()
            }

            # Generate explanations if requested
            if (self$options$showExplanations) {
                private$.generateExplanations()
            }

            # Add completion info notice
            if (!is.null(private$.processed_data) && nrow(private$.processed_data) > 0) {
                n_total <- sum(private$.metricVec(private$.processed_data, "count"), na.rm = TRUE)
                n_categories <- length(unique(private$.processed_data[[self$options$x_var]]))
                n_segments <- length(unique(private$.processed_data[[self$options$fill_var]]))
                n_rows_val <- if (is.null(private$.n_rows_analysed)) NA_real_ else private$.n_rows_analysed

                private$.addNotice("INFO", .("Analysis Info"),
                    .fmt(
                        .("Analyzed {rows} rows across {cats} categories and {segs} segments. The bars total {tot} of '{var}' - a summed quantity, which is the sample size only if that variable counts cases."),
                        rows = private$.fmtTotal(n_rows_val),
                        cats = n_categories,
                        segs = n_segments,
                        tot = private$.fmtTotal(n_total),
                        var = htmltools::htmlEscape(self$options$y_var)
                    ))
            }

            # Render all collected notices as HTML (errors, warnings, info).
            private$.renderNotices()
        },

        .generateExplanations = function() {
            self$results$explanations$setContent(paste0(
                "<div style='color: inherit; line-height: 1.5;'>",
                "<h3>", .("Explanations"), "</h3>",
                "<p><strong>", .("Proportional Composition:"), "</strong> ",
                .("A traditional segmented total bar chart (100% stacked bar) scales each category bar to 100% so segment heights represent within-category proportions, whether the Value Variable holds case counts or non-negative continuous quantities. The Flerlage variant plots raw segment totals side-by-side inside a background box showing each category's overall total."),
                "</p>",
                "<p><strong>", .("Contingency Testing Assumptions:"), "</strong> ",
                .("Pearson's chi-square test of independence (or the Cochran-Mantel-Haenszel test when a Panel Variable stratifies the data) is valid only when the summed Value Variable represents independent case counts (affirmed via Value variable counts cases). Applying chi-square to continuous measurements scales the test statistic with the measurement unit, and applying it to repeated longitudinal observations of the same patients violates independence."),
                "</p>",
                "<p><strong>", .("Post-Hoc Haberman Adjusted Residuals:"), "</strong> ",
                .("Without a Panel Variable, for significant tables larger than 2\u00d72, the Standardized Residuals row reports the cell with the largest magnitude Haberman (1973) adjusted standardized residual (chisq.test()$stdres). Unlike raw Pearson components, adjusted residuals account for row and column marginal totals and follow a standard normal N(0, 1) distribution asymptotically under independence. While |z| > 1.96 corresponds to unadjusted two-sided p < 0.05 for a single cell, screening across K \u00d7 S cells warrants a Bonferroni-adjusted threshold (qnorm(1 - alpha / (2 * K * S)))."),
                "</p>",
                "</div>"
            ))
        },

        # Normalize true NA factor codes on a local copy; literal "NA" remains observed.
        # Keep ordered levels, labels and level-aligned jamovi values metadata intact.
        .normalizeFactorNA = function(x, drop = FALSE) {
            if (!is.factor(x)) return(x)
            old_levels <- levels(x)
            metadata <- attributes(x)
            if (drop) x <- droplevels(x)
            levels(x) <- levels(x)
            class(x) <- metadata$class
            for (name in setdiff(names(metadata), c("levels", "class", "values", "names")))
                attr(x, name) <- metadata[[name]]
            if (!is.null(metadata$values)) {
                attr(x, "values") <- if (length(metadata$values) == length(old_levels))
                    metadata$values[match(levels(x), old_levels)] else metadata$values
            }
            x
        },

        .prepFactor = function(x, exclude_missing = TRUE) {
            x <- private$.normalizeFactorNA(x)
            # Decode haven_labelled / labelled value labels while preserving label definition order
            val_labels <- attr(x, "labels", exact = TRUE)
            if (!is.factor(x) && !is.null(val_labels) && length(val_labels) > 0 && !is.null(names(val_labels))) {
                raw_vals <- unclass(x)
                raw_chr <- as.character(raw_vals)
                lbl_map <- stats::setNames(names(val_labels), as.character(unclass(val_labels)))
                mapped <- unname(lbl_map[raw_chr])
                mapped[is.na(mapped)] <- raw_chr[is.na(mapped)]
                mapped[is.na(raw_vals)] <- NA_character_
                obs_non_na <- unique(mapped[!is.na(mapped)])
                ord_lvls <- c(intersect(names(val_labels), obs_non_na), setdiff(obs_non_na, names(val_labels)))
                f <- factor(mapped, levels = ord_lvls)
            } else {
                f <- as.factor(x)
            }
            present_lvls <- levels(droplevels(f))
            if (!exclude_missing && anyNA(f)) {
                missing_lbl <- "(Missing)"
                while (missing_lbl %in% present_lvls) {
                    missing_lbl <- paste0(missing_lbl, "_")
                }
                chr <- as.character(f)
                chr[is.na(chr)] <- missing_lbl
                out <- factor(chr, levels = c(present_lvls, missing_lbl), ordered = is.ordered(f))
                class(out) <- class(f)
                for (name in c("label", "labels"))
                    if (!is.null(attr(f, name, exact = TRUE)))
                        attr(out, name) <- attr(f, name, exact = TRUE)
                values <- attr(f, "values", exact = TRUE)
                if (!is.null(values)) {
                    attr(out, "values") <- if (length(values) == length(levels(f)))
                        c(values[match(present_lvls, levels(f))], NA) else values
                }
                attr(out, "..missing_label") <- missing_lbl
                return(out)
            }
            private$.normalizeFactorNA(f, drop = TRUE)
        },

        .processData = function(data, x_var, y_var, fill_var, facet_var) {

            # Validate variables exist in data
            required_vars <- c(x_var, y_var, fill_var)
            missing_vars <- setdiff(required_vars, names(data))
            if (length(missing_vars) > 0) {
                jmvcore::reject(.fmt(.("Missing variables in data: {vars}"), vars = paste(missing_vars, collapse = ", ")))
                return()
            }

            if (!is.null(facet_var) && !facet_var %in% names(data)) {
                jmvcore::reject(.fmt(.("Facet variable {var} not found in data"), var = facet_var))
                return()
            }

            # Reject duplicate role assignments before grouping
            role_vars <- c(x_var, y_var, fill_var, facet_var)
            if (anyDuplicated(role_vars) > 0L) {
                jmvcore::reject(.("Selected variables must be distinct across Category, Value, Segment, and Panel roles."))
                return()
            }

            # Check if y_var is numeric before subsetting rows
            if (!is.numeric(data[[y_var]])) {
                jmvcore::reject(.fmt(.("{var} must be a numeric variable"), var = y_var))
                return()
            }

            # Check for NA values in categorical grouping variables (including facet_var)
            cat_vars <- unique(c(x_var, fill_var, facet_var))
            for (cv in cat_vars) {
                data[[cv]] <- private$.normalizeFactorNA(data[[cv]])
                na_count <- sum(is.na(data[[cv]]))
                if (na_count > 0) {
                    if (isTRUE(self$options$exclude_missing)) {
                        private$.addNotice("WARNING", .("Missing Data"),
                            .fmt(.("Found {n} NA values in {var} - these will be removed"), n = na_count, var = htmltools::htmlEscape(cv)))
                        data <- data[!is.na(data[[cv]]), , drop = FALSE]
                    } else {
                        private$.addNotice("INFO", .("Missing Data Present"),
                            .fmt(.("Found {n} NA values in {var} - these will be included as '(Missing)'"), n = na_count, var = htmltools::htmlEscape(cv)))
                    }
                }
            }

            if (!nrow(data)) {
                jmvcore::reject(.("No valid data after removing missing categorical values."))
                return()
            }

            # Convert variables to factors if needed.
            #
            # NOTE: a "numeric variable used as a category" warning cannot live
            # here. Both slots are `permitted: [factor]`, so the value is already
            # a factor by the time .processData runs - jamovi refuses a continuous
            # variable in the GUI outright, and the R wrapper coerces it upstream.
            # Verified 2026-08-13: is.numeric() on either column is FALSE for
            # every path a user can actually take. The many-levels consequence is
            # still caught downstream by the "Too Many Categories" notice.
            invalid_values <- !is.finite(data[[y_var]])
            if (any(invalid_values)) {
                private$.addNotice("WARNING", .("Missing or non-finite values excluded"),
                    .fmt(.("{n} rows lack a finite Value Variable and were excluded; missing values are not zero counts."), n = sum(invalid_values)))
                data <- data[!invalid_values, , drop = FALSE]
            }
            if (!nrow(data)) {
                jmvcore::reject(.("No valid data after excluding missing or non-finite values."))
                return()
            }
            if (any(data[[y_var]] < 0)) {
                jmvcore::reject(.("Composition charts require non-negative values on every row."))
                return()
            }
            if (isTRUE(private$.optionOr("y_is_count", FALSE)) &&
                any(abs(data[[y_var]] - round(data[[y_var]])) > 1e-9)) {
                jmvcore::reject(.("Case frequencies must be whole numbers on every row; fractional values cannot be made valid by summing them."))
                return()
            }

            excl_na <- isTRUE(self$options$exclude_missing)
            data[[x_var]] <- private$.prepFactor(data[[x_var]], excl_na)
            data[[fill_var]] <- private$.prepFactor(data[[fill_var]], excl_na)
            if (!is.null(facet_var)) {
                data[[facet_var]] <- private$.prepFactor(data[[facet_var]], excl_na)
            }
            private$.missing_levels <- list()
            for (role in c("x", "fill", "facet")) {
                v <- switch(role, x = x_var, fill = fill_var, facet = facet_var)
                if (is.null(v)) next
                lbl <- attr(data[[v]], "..missing_label", exact = TRUE)
                if (!is.null(lbl)) {
                    private$.missing_levels[[role]] <- lbl
                    attr(data[[v]], "..missing_label") <- NULL
                }
            }
            private$.x_levels_orig <- levels(data[[x_var]])

            # Check for sufficient levels
            if (length(levels(data[[x_var]])) < 1) {
                jmvcore::reject(.fmt(.("{var} must have at least one category"), var = x_var))
                return()
            }

            if (length(levels(data[[fill_var]])) < 1) {
                jmvcore::reject(.fmt(.("{var} must have at least one segment"), var = fill_var))
                return()
            }

            if (!is.null(facet_var) && length(levels(data[[facet_var]])) < 1) {
                jmvcore::reject(.fmt(.("{var} must have at least one panel level"), var = facet_var))
                return()
            }

            private$.n_rows_analysed <- nrow(data)

            # Aggregate on collision-proof internal columns (..x, ..fill[, ..facet], ..y)
            # so user columns named 'count', 'value', 'percentage', 'total', etc., or
            # containing spaces/operators/Unicode never collide with summary column names.
            if (!is.null(facet_var)) {
                work_df <- data.frame(
                    ..x = data[[x_var]],
                    ..fill = data[[fill_var]],
                    ..facet = data[[facet_var]],
                    ..y = jmvcore::toNumeric(data[[y_var]]),
                    stringsAsFactors = FALSE
                )
                agg <- work_df %>%
                    dplyr::group_by(.data$..x, .data$..fill, .data$..facet, .drop = FALSE) %>%
                    dplyr::summarise(
                        ..value = sum(.data$..y, na.rm = TRUE),
                        ..count = sum(.data$..y, na.rm = TRUE),
                        .n_obs = dplyr::n(),
                        .groups = "drop"
                    )
            } else {
                work_df <- data.frame(
                    ..x = data[[x_var]],
                    ..fill = data[[fill_var]],
                    ..y = jmvcore::toNumeric(data[[y_var]]),
                    stringsAsFactors = FALSE
                )
                agg <- work_df %>%
                    dplyr::group_by(.data$..x, .data$..fill, .drop = FALSE) %>%
                    dplyr::summarise(
                        ..value = sum(.data$..y, na.rm = TRUE),
                        ..count = sum(.data$..y, na.rm = TRUE),
                        .n_obs = dplyr::n(),
                        .groups = "drop"
                    )
            }

            unobserved_cells <- sum(agg$.n_obs == 0L)

            # Guard against negative summed values.
            if (any(agg$..value < 0, na.rm = TRUE)) {
                jmvcore::reject(.("Value Variable produced negative category totals. Segmented total bar charts require non-negative values because each bar represents a 100% composition. Please check your data."))
                return()
            }

            # Calculate percentages within each category, guarding zero-total bars against 0/0 NaN
            grand_total <- sum(agg$..value, na.rm = TRUE)
            if (!is.null(facet_var)) {
                agg <- agg %>%
                    dplyr::group_by(.data$..x, .data$..facet) %>%
                    dplyr::mutate(
                        ..total_in_category = sum(.data$..value, na.rm = TRUE),
                        ..percentage = dplyr::if_else(.data$..total_in_category > 0, .data$..value / .data$..total_in_category * 100, NA_real_)
                    ) %>%
                    dplyr::ungroup() %>%
                    dplyr::mutate(
                        ..overall_percentage = if (grand_total > 0) .data$..value / grand_total * 100 else NA_real_
                    )
            } else {
                agg <- agg %>%
                    dplyr::group_by(.data$..x) %>%
                    dplyr::mutate(
                        ..total_in_category = sum(.data$..value, na.rm = TRUE),
                        ..percentage = dplyr::if_else(.data$..total_in_category > 0, .data$..value / .data$..total_in_category * 100, NA_real_)
                    ) %>%
                    dplyr::ungroup() %>%
                    dplyr::mutate(
                        ..overall_percentage = if (grand_total > 0) .data$..value / grand_total * 100 else NA_real_
                    )
            }

            # Check for empty groups
            if (nrow(agg) == 0) {
                jmvcore::reject(.("No valid data after processing. Please check your input variables."))
                return()
            }

            # Assemble processed_data with user variable names plus internal ..* metrics
            # (and standard value/count/percentage aliases whenever non-colliding).
            processed_data <- data.frame(row.names = seq_len(nrow(agg)))
            processed_data[[x_var]] <- agg$..x
            processed_data[[fill_var]] <- agg$..fill
            if (!is.null(facet_var)) {
                processed_data[[facet_var]] <- agg$..facet
            }
            metrics <- c("value", "count", "percentage", "overall_percentage", "total_in_category")
            for (metric in metrics)
                processed_data[[private$.metricName(metric = metric)]] <- agg[[paste0("..", metric)]]
            processed_data[[private$.metricName(metric = "n_obs")]] <- agg$.n_obs

            user_cols <- c(x_var, fill_var, facet_var)
            for (alias in c("value", "count", "percentage", "overall_percentage", "total_in_category")) {
                if (!alias %in% user_cols) {
                    processed_data[[alias]] <- private$.metricVec(processed_data, alias)
                }
            }

            # Check for zero totals
            if (!is.null(facet_var)) {
                zero_totals <- agg %>%
                    dplyr::group_by(.data$..x, .data$..facet) %>%
                    dplyr::summarise(..tot = sum(.data$..value, na.rm = TRUE), .groups = "drop") %>%
                    dplyr::filter(.data$..tot == 0)
                if (nrow(zero_totals) > 0) {
                    zero_labels <- paste0(as.character(zero_totals$..x), " (", as.character(zero_totals$..facet), ")")
                    private$.addNotice("WARNING", .("Zero Total Categories"),
                        .fmt(
                            .("Category-panel bars with zero totals found: {bars}. Their percentages are undefined and left blank."),
                            bars = paste(zero_labels, collapse = ", ")
                        ))
                }
            } else {
                zero_totals <- agg %>%
                    dplyr::group_by(.data$..x) %>%
                    dplyr::summarise(..tot = sum(.data$..value, na.rm = TRUE), .groups = "drop") %>%
                    dplyr::filter(.data$..tot == 0)
                if (nrow(zero_totals) > 0) {
                    private$.addNotice("WARNING", .("Zero Total Categories"),
                        .fmt(
                            .("Categories with zero totals found: {cats}. Their percentages are undefined and left blank."),
                            cats = paste(zero_totals$..x, collapse = ", ")
                        ))
                }
            }

            # Apply sorting if requested
            if (self$options$sort_categories != "none") {
                processed_data <- private$.applySorting(processed_data, x_var, fill_var, facet_var)
            }

            # Perform clinical data validation
            private$.validateClinicalData(processed_data, x_var, fill_var, facet_var, unobserved_cells)

            private$.processed_data <- processed_data

            # Create composition data for table without risking column-name collisions
            cat_chr <- as.character(processed_data[[x_var]])
            if (!is.null(facet_var)) {
                cat_chr <- paste0(cat_chr, " [", as.character(processed_data[[facet_var]]), "]")
            }
            composition_data <- data.frame(
                category = cat_chr,
                segment = as.character(processed_data[[fill_var]]),
                count = private$.metricVec(processed_data, "count"),
                percentage = private$.metricVec(processed_data, "percentage"),
                overall_percentage = private$.metricVec(processed_data, "overall_percentage"),
                total_in_category = private$.metricVec(processed_data, "total_in_category"),
                stringsAsFactors = FALSE
            )
            private$.composition_data <- composition_data
        },

        .applySorting = function(data, x_var, fill_var, facet_var) {

            sort_type <- self$options$sort_categories
            work <- data.frame(category = data[[x_var]], segment = data[[fill_var]],
                               value = private$.metricVec(data, "value"))

            if (sort_type == "total") {
                category_totals <- work %>%
                    dplyr::group_by(.data$category) %>%
                    dplyr::summarise(..tot = sum(.data$value, na.rm = TRUE), .groups = "drop") %>%
                    dplyr::arrange(dplyr::desc(.data$..tot))

                unique_levels <- unique(as.character(category_totals$category))
                data[[x_var]] <- factor(data[[x_var]], levels = unique_levels)

            } else if (sort_type == "largest_segment") {
                # Sort categories by largest within-category segment percentage (pooled across panels if faceted)
                largest_segments <- work %>%
                    dplyr::group_by(.data$category, .data$segment) %>%
                    dplyr::summarise(..seg_val = sum(.data$value, na.rm = TRUE), .groups = "drop") %>%
                    dplyr::group_by(.data$category) %>%
                    dplyr::mutate(
                        ..cat_tot = sum(.data$..seg_val, na.rm = TRUE),
                        ..seg_pct = dplyr::if_else(.data$..cat_tot > 0, .data$..seg_val / .data$..cat_tot * 100, 0)
                    ) %>%
                    dplyr::summarise(..max_seg_pct = max(.data$..seg_pct, na.rm = TRUE), .groups = "drop") %>%
                    dplyr::arrange(dplyr::desc(.data$..max_seg_pct))

                unique_levels <- unique(as.character(largest_segments$category))
                data[[x_var]] <- factor(data[[x_var]], levels = unique_levels)

            } else if (sort_type == "alpha") {
                current_levels <- unique(as.character(data[[x_var]]))
                sorted_levels <- sort(current_levels)
                data[[x_var]] <- factor(data[[x_var]], levels = sorted_levels)
            }

            # Reorder rows so composition_table reflects the selected category sort order
            if (!is.null(facet_var)) {
                data <- data %>%
                    dplyr::arrange(!!rlang::sym(x_var), !!rlang::sym(fill_var), !!rlang::sym(facet_var))
            } else {
                data <- data %>%
                    dplyr::arrange(!!rlang::sym(x_var), !!rlang::sym(fill_var))
            }

            return(data)
        },

        .validateClinicalData = function(data, x_var, fill_var, facet_var = NULL, unobserved_cells = 0L) {

            # Selected names never share a data mask with fixed summary names.
            work <- data.frame(..x = data[[x_var]], ..fill = data[[fill_var]],
                ..count = private$.metricVec(data, "count"),
                ..percentage = private$.metricVec(data, "percentage"),
                ..total_in_category = private$.metricVec(data, "total_in_category"),
                ..n_obs = private$.metricVec(data, "n_obs"))
            if (!is.null(facet_var)) work$..facet <- data[[facet_var]]
            data <- work
            x_var <- "..x"
            fill_var <- "..fill"
            if (!is.null(facet_var)) facet_var <- "..facet"
            count_input <- isTRUE(private$.optionOr("y_is_count", FALSE))
            data$..sample_n <- if (count_input) data$..count else data$..n_obs

            # A measurement total is not a sample size; use its source rows instead.
            if (!is.null(facet_var)) {
                category_counts <- data %>%
                    dplyr::group_by(!!rlang::sym(x_var), !!rlang::sym(facet_var)) %>%
                    dplyr::summarise(..tot_cnt = sum(.data$..sample_n, na.rm = TRUE), .groups = "drop")
                small_categories <- category_counts %>%
                    dplyr::filter(.data$..tot_cnt < 5)
                if (nrow(small_categories) > 0) {
                    small_labels <- paste0(as.character(small_categories[[x_var]]), " (", as.character(small_categories[[facet_var]]), ")")
                    private$.addNotice("STRONG_WARNING", .("Small Sample Size"),
                        .fmt(
                            .("Some categories have fewer than 5 observations. Results may be unreliable for small groups: {groups}"),
                            groups = paste(small_labels, collapse = ", ")
                        ))
                }
            } else {
                category_counts <- data %>%
                    dplyr::group_by(!!rlang::sym(x_var)) %>%
                    dplyr::summarise(..tot_cnt = sum(.data$..sample_n, na.rm = TRUE), .groups = "drop")
                small_categories <- category_counts %>%
                    dplyr::filter(.data$..tot_cnt < 5)
                if (nrow(small_categories) > 0) {
                    private$.addNotice("STRONG_WARNING", .("Small Sample Size"),
                        .fmt(
                            .("Some categories have fewer than 5 observations. Results may be unreliable for small groups: {groups}"),
                            groups = paste(small_categories[[x_var]], collapse = ", ")
                        ))
                }
            }

            # Check for extreme proportions that may indicate data quality issues
            extreme_segments <- data %>%
                dplyr::filter(.data$..total_in_category > 0 & .data$..percentage > 95)

            # A 100% response or marker-positive rate is a legitimate result, not a data error.
            if (nrow(extreme_segments) > 0) {
                private$.addNotice("INFO", .("Dominant Segments"),
                    .("In some categories one segment makes up more than 95% of the bar, so the remaining segments may be too thin to see. Their values are listed in the Composition Analysis table."))
            }

            # Check for very small non-zero segments
            tiny_segments <- data %>%
                dplyr::filter(.data$..count > 0 & .data$..percentage < 1 & .data$..sample_n < 3)

            if (nrow(tiny_segments) > 0) {
                private$.addNotice("WARNING", .("Tiny Segments"),
                    if (count_input)
                        .("Some segments represent <1% with very small case counts. Rare events can still be clinically important; report their counts and interpret precision cautiously.")
                    else
                        .("Some segments represent <1% and are based on fewer than 3 source observations. Measurement totals are not case counts; interpret these small segments cautiously."))
            }

            # Check for reasonable number of categories for visualization
            n_categories <- length(unique(data[[x_var]]))
            if (n_categories > 10) {
                private$.addNotice("WARNING", .("Too Many Categories"),
                    .fmt(
                        .("Large number of categories ({n}) may make the chart difficult to interpret. Consider grouping similar categories."),
                        n = n_categories
                    ))
            }

            # Check for reasonable number of segments
            n_segments <- length(unique(data[[fill_var]]))
            if (n_segments > 8) {
                private$.addNotice("WARNING", .("Too Many Segments"),
                    .fmt(
                        .("Large number of segments ({n}) may make colors difficult to distinguish. Consider grouping similar segments."),
                        n = n_segments
                    ))
            }

            # Check for missing combinations (unobserved cells in the category x segment [x facet] grid)
            if (unobserved_cells > 0L) {
                private$.addNotice("WARNING", .("Missing Data Combinations"),
                    .fmt(
                        .("Missing data combinations detected: {n} empty category-segment pairs. This may indicate sparse data."),
                        n = unobserved_cells
                    ))
            }
        },

        # Centralized color palette definitions
        .getColorPalette = function(palette_name, n_colors) {

            palettes <- list(
                clinical = c("#2E86AB", "#A23B72", "#F18F01", "#C73E1D", "#6A994E", "#7209B7", "#F72585", "#4361EE"),
                colorblind = c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7", "#000000"),
                bbc_multi = c("#1380A1", "#FAAB18", "#990000", "#588300", "#990099", "#FF6600", "#809900", "#bcc4c1"),
                prism_colorblind_safe = c("#0000FF", "#FF0000", "#00BF00", "#FF00FF", "#FFFF00", "#00FFFF", "#800080", "#FFA500"),
                nature = c("#E64B35", "#4DBBD5", "#00A087", "#3C5488", "#F39B7F", "#8491B4", "#91D1C2", "#DC0000"),
                science = c("#0C5BB0", "#FFA042", "#15983D", "#EC0000", "#8b7355", "#149EF3", "#FA6B09", "#A149FA")
            )

            if (palette_name %in% names(palettes)) {
                colors <- palettes[[palette_name]]
                if (n_colors <= length(colors)) {
                    return(colors[seq_len(n_colors)])
                }
                return(grDevices::colorRampPalette(colors)(n_colors))
            }

            return(NULL)
        },

        .applyColorPalette = function(p, data, fill_var, theme = NULL) {

            palette <- private$.displayOpt("color_palette")
            n_colors <- max(1L, length(unique(data[[fill_var]])))

            if (identical(palette, "jamovi")) {
                pal_name <- if (!is.null(theme) && !is.null(theme$palette) && nzchar(theme$palette)) theme$palette else "jmv"
                p <- p + ggplot2::scale_fill_manual(
                    values = jmvcore::colorPalette(n = n_colors, pal = pal_name, type = "fill")
                )
            } else if (identical(palette, "default")) {
                # Retain ggplot2's default hue discrete scale
                return(p)
            } else if (palette == "viridis") {
                p <- p + ggplot2::scale_fill_viridis_d()
            } else if (palette %in% c("set1", "dark2", "paired")) {
                # scale_fill_brewer() runs out at 9/8/12 colours and draws every further
                # segment in the same NA grey; interpolate beyond the palette instead.
                brewer_name <- c(set1 = "Set1", dark2 = "Dark2", paired = "Paired")[[palette]]
                brewer_max <- c(set1 = 9L, dark2 = 8L, paired = 12L)[[palette]]
                base_cols <- scales::brewer_pal(type = "qual", palette = brewer_name)(brewer_max)
                p <- p + ggplot2::scale_fill_manual(values = if (n_colors <= brewer_max)
                    base_cols[seq_len(n_colors)] else grDevices::colorRampPalette(base_cols)(n_colors))
            } else {
                custom_colors <- private$.getColorPalette(palette, n_colors)
                if (!is.null(custom_colors)) {
                    p <- p + ggplot2::scale_fill_manual(values = custom_colors)
                } else {
                    p <- p + ggplot2::scale_fill_viridis_d()
                }
            }

            return(p)
        },

        .applyTheme = function(p, ggtheme = NULL) {
            # Delegate to the single theme factory (.getChartTheme) to avoid
            # duplicated theme definitions.
            return(p + private$.getChartTheme(private$.displayOpt("chart_style"), ggtheme = ggtheme))
        },

        .getChartTheme = function(style, ggtheme = NULL) {
            # Returns a ggplot2 theme object based on chart style

            if (identical(style, "jamovi")) {
                return(.extractThemeOnly(ggtheme, fallback = ggplot2::theme_minimal()))
            } else if (style == "clean") {
                return(ggplot2::theme_minimal() +
                    ggplot2::theme(
                        panel.grid.major.x = ggplot2::element_blank(),
                        panel.grid.minor = ggplot2::element_blank(),
                        text = ggplot2::element_text(size = 11),
                        axis.title = ggplot2::element_text(size = 12, face = "bold"),
                        plot.title = ggplot2::element_text(size = 14, face = "bold", hjust = 0.5)
                    ))
            } else if (style == "publication") {
                return(ggplot2::theme_classic() +
                    ggplot2::theme(
                        text = ggplot2::element_text(size = 10),
                        axis.title = ggplot2::element_text(size = 11, face = "bold"),
                        plot.title = ggplot2::element_text(size = 12, face = "bold", hjust = 0.5),
                        legend.text = ggplot2::element_text(size = 9),
                        axis.line = ggplot2::element_line(color = "black", linewidth = 0.5)
                    ))
            } else if (style == "presentation") {
                return(ggplot2::theme_minimal() +
                    ggplot2::theme(
                        text = ggplot2::element_text(size = 14),
                        axis.title = ggplot2::element_text(size = 16, face = "bold"),
                        plot.title = ggplot2::element_text(size = 18, face = "bold", hjust = 0.5),
                        legend.text = ggplot2::element_text(size = 12),
                        panel.grid.major.x = ggplot2::element_blank(),
                        panel.grid.minor = ggplot2::element_blank()
                    ))
            } else if (style == "clinical") {
                return(ggplot2::theme_bw() +
                    ggplot2::theme(
                        text = ggplot2::element_text(size = 11),
                        axis.title = ggplot2::element_text(size = 12, face = "bold"),
                        plot.title = ggplot2::element_text(size = 14, face = "bold", hjust = 0.5),
                        panel.grid.major.x = ggplot2::element_blank(),
                        panel.grid.minor = ggplot2::element_blank(),
                        legend.position = "right",
                        legend.background = ggplot2::element_rect(fill = "white", color = "gray80"),
                        panel.border = ggplot2::element_rect(color = "black", fill = NA, linewidth = 1)
                    ))
            } else if (style == "bbc_style") {
                return(ggplot2::theme_minimal() +
                    ggplot2::theme(
                        text = ggplot2::element_text(size = 11),
                        plot.title = ggplot2::element_text(size = 18, face = "bold", hjust = 0),
                        plot.subtitle = ggplot2::element_text(size = 14, hjust = 0),
                        axis.title = ggplot2::element_blank(),
                        axis.text = ggplot2::element_text(size = 10),
                        panel.grid.major.x = ggplot2::element_blank(),
                        panel.grid.minor = ggplot2::element_blank(),
                        panel.background = ggplot2::element_blank(),
                        legend.position = "top",
                        legend.justification = "left",
                        legend.text = ggplot2::element_text(size = 10),
                        legend.title = ggplot2::element_blank()
                    ))
            } else if (style == "prism_style") {
                return(ggplot2::theme_classic() +
                    ggplot2::theme(
                        text = ggplot2::element_text(size = 10),
                        axis.title = ggplot2::element_text(size = 11),
                        plot.title = ggplot2::element_text(size = 12, face = "bold", hjust = 0.5),
                        axis.line = ggplot2::element_line(color = "black", linewidth = 0.5),
                        axis.ticks = ggplot2::element_line(color = "black", linewidth = 0.5),
                        legend.text = ggplot2::element_text(size = 9),
                        legend.key.size = ggplot2::unit(0.8, "cm"),
                        panel.background = ggplot2::element_rect(fill = "white")
                    ))
            }

            # Default to minimal theme if unknown style
            return(ggplot2::theme_minimal())
        },

        .updateSummary = function() {

            data <- private$.processed_data

            if (is.null(data)) {
                return()
            }

            n_categories <- length(unique(data[[self$options$x_var]]))
            n_segments <- length(unique(data[[self$options$fill_var]]))
            total_obs <- sum(private$.metricVec(data, "count"), na.rm = TRUE)
            n_rows_int <- if (is.null(private$.n_rows_analysed)) NA_integer_ else as.integer(private$.n_rows_analysed)
            chart_label <- if (identical(self$options$plot_type, "flerlage")) {
                .("Flerlage Segmented Total Bar")
            } else {
                .("Segmented Total Bar (100% Stacked)")
            }

            # The column formerly titled "Total Observations" held sum(y_var), which
            # is a summed quantity - 26678 "observations" for 90 patients when y was
            # a cost. Report the row count separately and title the sum honestly.
            summary_row <- list(
                categories = n_categories,
                segments = n_segments,
                rows_analysed = n_rows_int,
                total_observations = total_obs,
                chart_type = chart_label
            )

            self$results$summary$setRow(rowNo = 1, values = summary_row)
            self$results$summary$setNote(
                "summed_value",
                .fmt(
                    .("Summed Value is the total of '{var}' across all bars. It equals the number of cases only when that variable counts cases."),
                    var = private$.safeLabel(self$options$y_var, note = TRUE)
                ),
                init = FALSE
            )
        },

        # rows-in-run: composition_table which category, segment and panel combinations occur, and their
        #   order after sorting by total, is known only from the data
        .updateComposition = function() {

            data <- private$.composition_data

            if (is.null(data)) {
                return()
            }

            # release review 2026-12-06 [LOW]: the column was titled "Count" while a measurement
            #   Value Variable fills it with sums (58.97 "Count"); title and note now say what it holds.
            tbl <- self$results$composition_table
            if (isTRUE(private$.optionOr("y_is_count", FALSE))) {
                tbl$getColumn("count")$setTitle(.("Count"))
                tbl$setNote("summed_value", NULL)
            } else {
                tbl$getColumn("count")$setTitle(.("Summed Value"))
                tbl$setNote(
                    "summed_value",
                    .fmt(
                        # module audit 2026-12-07 [LOW]: the box defaults to unticked, so frequency
                        # data must not be told it is "not numbers of cases"; hedge as the summary note does.
                        .("Summed Value and Category Total are sums of '{var}'. They equal numbers of cases only when that variable counts cases; if it does, tick 'Value Variable counts cases'."),
                        var = private$.safeLabel(self$options$y_var, note = TRUE)
                    ),
                    init = FALSE
                )
            }

            for (i in seq_len(nrow(data))) {
                row <- list(
                    category = private$.safeLabel(data$category[i], note = FALSE),
                    segment = private$.safeLabel(data$segment[i], note = FALSE),
                    count = data$count[i],
                    # A numeric NA renders as NaN in jamovi. A blank cell is NA in $asDF.
                    percentage = if (is.finite(data$percentage[i]))
                        data$percentage[i] / 100 else "",
                    overall_percentage = if (is.finite(data$overall_percentage[i]))
                        data$overall_percentage[i] / 100 else "",
                    total_in_category = data$total_in_category[i]
                )

                self$results$composition_table$addRow(rowKey = i, values = row)
            }
        },

        .createInterpretation = function() {

            data <- private$.processed_data
            composition_data <- private$.composition_data

            if (is.null(data) || is.null(composition_data)) {
                return()
            }

            n_categories <- length(unique(data[[self$options$x_var]]))
            n_segments <- length(unique(data[[self$options$fill_var]]))

            active_comp <- composition_data[composition_data$total_in_category > 0, , drop = FALSE]
            if (nrow(active_comp) == 0L) {
                self$results$interpretation$setContent(paste0("<p>",
                    .("All bars have zero totals. Segment percentages are undefined and no comparison is possible."),
                    "</p>"))
                return()
            }

            n_rows_val <- if (is.null(private$.n_rows_analysed)) NA_real_ else private$.n_rows_analysed
            n_rows_str <- private$.fmtTotal(n_rows_val)
            total_val_str <- private$.fmtTotal(sum(composition_data$count, na.rm = TRUE))
            y_var_safe <- htmltools::htmlEscape(self$options$y_var)

            total_li <- if (isTRUE(private$.optionOr("y_is_count", FALSE)) && private$.isCountData()) {
                paste0("<li>", .fmt(.("Total cases ({yvar}): {tot}"), yvar = y_var_safe, tot = total_val_str), "</li>")
            } else {
                paste0("<li>", .fmt(.("Summed value ({yvar}): {tot}"), yvar = y_var_safe, tot = total_val_str), "</li>")
            }

            max_p <- max(active_comp$percentage, na.rm = TRUE)
            min_p <- min(active_comp$percentage, na.rm = TRUE)
            if (!is.finite(max_p) || abs(max_p - min_p) < 1e-9) {
                largest_li <- paste0("<li><strong>", .("Segment distribution:"), "</strong> ",
                                     .fmt(.("Uniform across all segments ({pct}% each)"), pct = private$.fmtShare(max_p, trim = TRUE)), "</li>")
            } else {
                top_rows <- active_comp[abs(active_comp$percentage - max_p) < 1e-9, , drop = FALSE]
                if (nrow(top_rows) == 1L) {
                    largest_li <- paste0(
                        "<li><strong>", .("Largest segment:"), "</strong> ",
                        .fmt(.("{seg} in {cat} ({pct}%)"),
                             seg = htmltools::htmlEscape(as.character(top_rows$segment[1])),
                             cat = htmltools::htmlEscape(as.character(top_rows$category[1])),
                             pct = private$.fmtShare(max_p, trim = TRUE)),
                        "</li>"
                    )
                } else {
                    in_tpl <- .("{seg} in {cat}")
                    pairs_str <- paste(
                        mapply(function(sg, ct) .fmt(in_tpl, seg = sg, cat = ct),
                               htmltools::htmlEscape(as.character(top_rows$segment)),
                               htmltools::htmlEscape(as.character(top_rows$category)),
                               USE.NAMES = FALSE),
                        collapse = "; "
                    )
                    largest_li <- paste0("<li><strong>", .("Largest segments (tied):"), "</strong> ",
                                         pairs_str, " (", private$.fmtShare(max_p, trim = TRUE), "%)</li>")
                }
            }

            cat_bal <- active_comp %>%
                dplyr::group_by(.data$category) %>%
                dplyr::summarise(
                    cv = dplyr::if_else(
                        dplyr::n() >= 2L & mean(.data$percentage, na.rm = TRUE) > 0,
                        stats::sd(.data$percentage, na.rm = TRUE) / mean(.data$percentage, na.rm = TRUE),
                        0
                    ),
                    .groups = "drop"
                )
            min_cv <- min(cat_bal$cv, na.rm = TRUE)
            bal_cats <- cat_bal$category[is.finite(cat_bal$cv) & abs(cat_bal$cv - min_cv) < 1e-9]
            if (length(bal_cats) == nrow(cat_bal) && nrow(cat_bal) > 1L) {
                balanced_li <- paste0("<li><strong>", .("Category balance:"), "</strong> ",
                                      .("All categories show equally balanced distributions across segments"), "</li>")
            } else {
                bal_names <- paste(htmltools::htmlEscape(as.character(bal_cats)), collapse = ", ")
                balanced_li <- paste0("<li><strong>", .("Most balanced category:"), "</strong> ",
                                      .fmt(.("{cats} shows the most even distribution across segments"), cats = bal_names),
                                      "</li>")
            }

            interpretation_html <- paste(
                "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 15px; border-radius: 6px; margin: 10px 0; color: inherit;'>",
                paste0("<h4 style='color: inherit; margin-top: 0;'>", .("Chart Interpretation"), "</h4>"),
                paste0("<p><strong>", .("Data Overview:"), "</strong></p>"),
                "<ul>",
                paste0("<li>", .fmt(.("{ncat} categories with {nseg} segments each"), ncat = n_categories, nseg = n_segments), "</li>"),
                paste0("<li>", .fmt(.("Rows analyzed: {n}"), n = n_rows_str), "</li>"),
                total_li,
                "</ul>",
                paste0("<p><strong>", .("Key Findings:"), "</strong></p>"),
                "<ul>",
                largest_li,
                balanced_li,
                "</ul>",
                "</div>"
            )

            self$results$interpretation$setContent(interpretation_html)
        },

        .updateDetailedStats = function() {

            data <- private$.processed_data
            composition_data <- private$.composition_data

            if (is.null(data) || is.null(composition_data)) {
                return()
            }

            # Calculate detailed statistics
            n_categories <- length(unique(data[[self$options$x_var]]))
            n_segments <- length(unique(data[[self$options$fill_var]]))
            total_obs <- sum(private$.metricVec(data, "count"), na.rm = TRUE)

            active_comp <- composition_data[composition_data$total_in_category > 0, , drop = FALSE]

            # Pass raw integer counts, raw numeric total, unrounded proportions (format: pc), and text details
            # rather than R-formatted text cells.
            num_or_blank <- function(x) {
                if (length(x) == 1L && is.numeric(x) && is.finite(x)) as.numeric(x) else ""
            }
            int_or_blank <- function(x) {
                if (length(x) == 1L && is.numeric(x) && is.finite(x)) as.integer(x) else ""
            }

            # Unrounded proportions (0..1) for jamovi format: pc, including 0% cells in non-empty bars
            pct_vals <- active_comp$percentage[is.finite(active_comp$percentage)]
            min_prop <- if (length(pct_vals) > 0L) min(pct_vals) / 100 else NA_real_
            max_prop <- if (length(pct_vals) > 0L) max(pct_vals) / 100 else NA_real_
            # No "Mean Percentage" row: every non-empty bar holds all S segments summing to 100%,
            # so that mean is always 100/S and says nothing about the data (release review 2026-12-21).

            # Calculate segment with highest cross-category variation (SD of percentages;
            # avoids CV saturating at sqrt(k) on rare single-category 0%/0%/1% segments)
            n_active_cats <- length(unique(active_comp$category))
            if (n_active_cats < 2L) {
                most_var_str <- "N/A"
            } else {
                seg_var <- active_comp %>%
                    dplyr::group_by(.data$segment) %>%
                    dplyr::summarise(
                        pct_sd = stats::sd(.data$percentage, na.rm = TRUE),
                        .groups = "drop"
                    )
                max_sd <- max(seg_var$pct_sd, na.rm = TRUE)
                if (!is.finite(max_sd) || max_sd < 1e-9) {
                    most_var_str <- .("None (uniform across categories)")
                } else {
                    top_segs <- seg_var$segment[is.finite(seg_var$pct_sd) & abs(seg_var$pct_sd - max_sd) < 1e-9]
                    most_var_str <- paste(private$.safeLabel(top_segs, note = FALSE), collapse = ", ")
                }
            }

            # Fill the rows .init() scaffolded (keys and labels: .detailedStatsLabels())
            rows <- list(
                categories    = list(count = int_or_blank(n_categories), value = "", percentage = "", details = ""),
                segments      = list(count = int_or_blank(n_segments), value = "", percentage = "", details = ""),
                total         = list(count = "", value = num_or_blank(total_obs), percentage = "", details = ""),
                min_pct       = list(count = "", value = "", percentage = num_or_blank(min_prop), details = ""),
                max_pct       = list(count = "", value = "", percentage = num_or_blank(max_prop), details = ""),
                most_variable = list(count = "", value = "", percentage = "", details = most_var_str)
            )

            for (key in names(rows)) {
                self$results$detailed_stats$setRow(rowKey = key, values = rows[[key]])
            }
        },

        .plot = function(image, ggtheme, theme, ...) {

            # Plot builder supporting both traditional stacked bars and Flerlage-style plots

            # Check if this plot should be shown
            if (!self$options$show_plot) {
                return(FALSE)
            }

            # Validate required options
            if (is.null(self$options$x_var) ||
                is.null(self$options$y_var) ||
                is.null(self$options$fill_var)) {
                return(FALSE)
            }

            # State first, and state only: it is the one source that exists on the export
            # path, where .run() never ran and every private$ field holds its initial value.
            # Older .omv files stored a bare data.frame here, so accept both shapes.
            st <- image$state
            if (is.null(st)) {
                return(FALSE)
            }
            df <- if (is.data.frame(st)) st else if (is.list(st)) st$data else NULL
            if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
                return(FALSE)
            }
            # hand the renderer's preset and variable labels to .displayOpt() / .varLabel()
            prev_preset <- private$.renderPreset
            prev_var_labels <- private$.renderVarLabels
            if (is.list(st) && !is.data.frame(st)) {
                if ("preset" %in% names(st)) private$.renderPreset <- st$preset
                if ("var_labels" %in% names(st)) private$.renderVarLabels <- st$var_labels
            }
            on.exit({
                private$.renderPreset <- prev_preset
                private$.renderVarLabels <- prev_var_labels
            }, add = TRUE)

            # Route to appropriate plot type
            private$.checkpoint(flush = FALSE)
            if (self$options$plot_type == "flerlage") {
                p <- private$.plotFlerlage(df, image, ggtheme, theme)
            } else {
                p <- private$.plotTraditional(df, image, ggtheme, theme)
            }

            # Print plot
            print(p)
            TRUE
        },

        .plotTraditional = function(df, image, ggtheme, theme, ...) {
            # Traditional 100% stacked bar chart implementation

            x_var <- self$options$x_var
            fill_var <- self$options$fill_var
            facet_col <- self$options$facet_var
            if (is.null(facet_col) || !nzchar(facet_col) || !facet_col %in% names(df)) {
                facet_col <- NULL
            }
            val_col <- private$.metricName(df, "value")

            # Ensure canonical factor-level row order within each bar so bar_layer,
            # label_data, and outline_layer share identical stacking order.
            df[[x_var]] <- as.factor(df[[x_var]])
            df[[fill_var]] <- as.factor(df[[fill_var]])
            if (!is.null(facet_col)) {
                df[[facet_col]] <- as.factor(df[[facet_col]])
                df <- df[order(as.integer(df[[facet_col]]), as.integer(df[[x_var]]), as.integer(df[[fill_var]])), , drop = FALSE]
            } else {
                df <- df[order(as.integer(df[[x_var]]), as.integer(df[[fill_var]])), , drop = FALSE]
            }

            # Basic stacked-to-100% bar chart with percent y-axis labels
            p <- ggplot2::ggplot(
                df,
                ggplot2::aes(
                    x = !!rlang::sym(x_var),
                    y = !!rlang::sym(val_col),
                    fill = !!rlang::sym(fill_var)
                )
            ) +
                ggplot2::geom_col(position = "fill", width = self$options$bar_width) +
                ggplot2::scale_y_continuous(labels = scales::percent)

            # Orientation & faceting: in ggplot2, facet_wrap(scales = ...) refers to
            # pre-flip aesthetics (x = category, y = numeric), so always free x to
            # keep the 0-100% value axis fixed across panels even under coord_flip().
            is_horiz <- identical(self$options$orientation, "horizontal")
            if (is_horiz)
                p <- p + ggplot2::coord_flip()

            if (!is.null(facet_col)) {
                p <- p + ggplot2::facet_wrap(
                    ggplot2::vars(!!rlang::sym(facet_col)),
                    scales = "free_x"
                )
            }

            # Percentage and/or count labels computed on exact pre-filter stacked coordinates
            want_pct <- isTRUE(private$.displayOpt("show_percentages"))
            want_cnt <- isTRUE(self$options$show_counts)
            if (want_pct || want_cnt) {
                if (!is.null(facet_col)) {
                    label_data <- df %>%
                        dplyr::group_by(!!rlang::sym(x_var), !!rlang::sym(facet_col))
                } else {
                    label_data <- df %>%
                        dplyr::group_by(!!rlang::sym(x_var))
                }

                label_data <- label_data %>%
                    dplyr::mutate(
                        ..bar_sum = sum(!!rlang::sym(val_col), na.rm = TRUE),
                        ..prop = dplyr::if_else(.data$..bar_sum > 0, (!!rlang::sym(val_col)) / .data$..bar_sum, 0),
                        ..ymax = rev(cumsum(rev(.data$..prop))),
                        ..ymin = .data$..ymax - .data$..prop,
                        ..y_mid = (.data$..ymin + .data$..ymax) / 2,
                        ..pct = .data$..prop * 100
                    ) %>%
                    dplyr::ungroup() %>%
                    dplyr::filter(
                        .data$..bar_sum > 0 &
                        .data$..pct > 0 &
                        .data$..pct >= self$options$label_threshold
                    )

                if (nrow(label_data) > 0) {
                    pct_digits <- switch(private$.displayOpt("percentage_format"),
                        "decimal1" = 1L, "decimal2" = 2L, 0L)
                    fmt <- function(z) paste0(
                        vapply(z, private$.fmtShare, character(1), digits = pct_digits), "%")
                    raw_vals <- label_data[[val_col]]
                    cnt_str <- vapply(raw_vals, private$.fmtTotal, character(1))
                    cnt_tag <- if (isTRUE(private$.optionOr("y_is_count", FALSE))) {
                        paste0("n=", cnt_str)
                    } else {
                        cnt_str
                    }

                    if (want_pct && want_cnt) {
                        label_data$..lab <- paste0(fmt(label_data$..pct), "\n(", cnt_tag, ")")
                    } else if (want_pct) {
                        label_data$..lab <- fmt(label_data$..pct)
                    } else {
                        label_data$..lab <- cnt_tag
                    }

                    p <- p + ggplot2::geom_text(
                        data = label_data,
                        ggplot2::aes(
                            x = !!rlang::sym(x_var),
                            y = .data$..y_mid,
                            label = .data$..lab
                        ),
                        size = 3, color = "white", fontface = "bold",
                        inherit.aes = FALSE
                    )
                }
            }

            # Segment outlines (grouped by fill_var so borders match every segment rectangle)
            if (isTRUE(self$options$add_outline) && !identical(self$options$outline_color, "none")) {
                outline_col <- switch(
                    self$options$outline_color,
                    black = "black",
                    gray = "gray60",
                    white = "white",
                    "white"
                )
                p <- p + ggplot2::geom_col(
                    ggplot2::aes(group = !!rlang::sym(fill_var)),
                    position = "fill",
                    width = self$options$bar_width,
                    color = outline_col,
                    fill = NA,
                    linewidth = 0.2
                )
            }

            # Titles and legend (falling back to variable labels when custom titles are blank)
            plot_title <- if (nzchar(self$options$plot_title)) self$options$plot_title else .("Segmented Total Bar Chart")
            x_title <- if (nzchar(self$options$x_title)) self$options$x_title else private$.varLabel(x_var)
            y_title <- if (nzchar(self$options$y_title)) self$options$y_title else .("Percentage")
            legend_title <- if (nzchar(self$options$legend_title)) self$options$legend_title else private$.varLabel(fill_var)

            p <- p + ggplot2::labs(title = plot_title, x = x_title, y = y_title, fill = legend_title)

            # Apply color palette before chart style so ggtheme never overrides scales
            p <- private$.applyColorPalette(p, df, fill_var, theme = theme)

            # Apply chart style
            p <- private$.applyTheme(p, ggtheme = ggtheme)

            # Restore explicit user titles if bbc_style blanked them out
            # (under coord_flip(), x_title renders on visual y-axis and y_title on visual x-axis)
            if (identical(private$.displayOpt("chart_style"), "bbc_style")) {
                show_x_t <- nzchar(self$options$x_title)
                show_y_t <- nzchar(self$options$y_title) && !identical(self$options$y_title, "Percentage")
                if ((show_x_t && !is_horiz) || (show_y_t && is_horiz)) {
                    p <- p + ggplot2::theme(axis.title.x = ggplot2::element_text(size = 11, face = "bold"))
                }
                if ((show_y_t && !is_horiz) || (show_x_t && is_horiz)) {
                    p <- p + ggplot2::theme(axis.title.y = ggplot2::element_text(size = 11, face = "bold"))
                }
                if (nzchar(self$options$legend_title)) {
                    p <- p + ggplot2::theme(legend.title = ggplot2::element_text(size = 10, face = "bold"))
                }
            }

            # Ensure title is centered and honor user legend_position unconditionally
            p <- p + ggplot2::theme(
                plot.title = ggplot2::element_text(hjust = 0.5),
                legend.position = self$options$legend_position
            )

            # Export-friendly tweaks
            if (isTRUE(self$options$export_ready)) {
                p <- p + ggplot2::theme(
                    plot.background = ggplot2::element_rect(fill = "white", color = NA),
                    panel.background = ggplot2::element_rect(fill = "white", color = NA),
                    legend.background = ggplot2::element_rect(fill = "white", color = NA)
                )
            }

            return(p)
        },

        .plotFlerlage = function(df, image, ggtheme, theme, ...) {
            # Flerlage-style segmented total bar chart using ggsegmentedtotalbar
            # (with native ggplot2 Flerlage geometry when faceting, flipping, custom sorting,
            # fractional values, or small totals would break ggsegmentedtotalbar's ylim/fct_reorder)

            x_var <- self$options$x_var
            fill_var <- self$options$fill_var
            facet_col <- self$options$facet_var
            if (is.null(facet_col) || !nzchar(facet_col) || !facet_col %in% names(df)) {
                facet_col <- NULL
            }
            val_col <- private$.metricName(df, "value")

            # Reuse category ordering already computed by .applySorting() in .processData();
            # only recompute if un-factored data enters .plotFlerlage() directly.
            if (self$options$sort_categories != "none" && !is.factor(df[[x_var]])) {
                df <- private$.applySorting(df, x_var, fill_var, facet_col)
            }

            if (!is.null(facet_col)) {
                plot_data <- df %>%
                    dplyr::group_by(!!rlang::sym(x_var), !!rlang::sym(facet_col)) %>%
                    dplyr::mutate(..total = sum(!!rlang::sym(val_col), na.rm = TRUE)) %>%
                    dplyr::ungroup()
            } else {
                plot_data <- df %>%
                    dplyr::group_by(!!rlang::sym(x_var)) %>%
                    dplyr::mutate(..total = sum(!!rlang::sym(val_col), na.rm = TRUE)) %>%
                    dplyr::ungroup()
            }

            plot_data$..group <- as.factor(plot_data[[x_var]])
            plot_data$..segment <- as.factor(plot_data[[fill_var]])

            vals_num <- plot_data[[val_col]]
            max_tot <- max(plot_data$..total, na.rm = TRUE)
            vals_int <- all(is.finite(vals_num)) && all(abs(vals_num - round(vals_num)) < 1e-8)
            can_use_pkg <- requireNamespace("ggsegmentedtotalbar", quietly = TRUE) &&
                is.null(facet_col) &&
                identical(self$options$orientation, "vertical") &&
                (identical(self$options$sort_categories, "total") || length(levels(plot_data$..group)) <= 1L) &&
                is.finite(max_tot) && max_tot >= 4 &&
                (!isTRUE(self$options$flerlage_show_labels) || vals_int)

            if (can_use_pkg) {
                pkg_df <- data.frame(
                    group = plot_data$..group,
                    segment = plot_data$..segment,
                    value = vals_num,
                    total = plot_data$..total,
                    stringsAsFactors = FALSE
                )
                p <- ggsegmentedtotalbar::ggsegmentedtotalbar(
                    df = pkg_df,
                    group = "group",
                    segment = "segment",
                    value = "value",
                    total = "total",
                    alpha = self$options$flerlage_alpha,
                    color = self$options$flerlage_box_color,
                    label = isTRUE(self$options$flerlage_show_labels),
                    label_size = self$options$flerlage_label_size,
                    label_color = self$options$flerlage_label_color
                )
            } else {
                if (!is.null(facet_col)) {
                    bg_data <- plot_data %>%
                        dplyr::group_by(.data$..group, !!rlang::sym(facet_col)) %>%
                        dplyr::summarise(..total = max(.data$..total, na.rm = TRUE), .groups = "drop")
                } else {
                    bg_data <- plot_data %>%
                        dplyr::group_by(.data$..group) %>%
                        dplyr::summarise(..total = max(.data$..total, na.rm = TRUE), .groups = "drop")
                }

                p <- ggplot2::ggplot(
                    plot_data,
                    ggplot2::aes(x = .data$..group, y = !!rlang::sym(val_col), fill = .data$..segment)
                ) +
                    ggplot2::geom_col(
                        data = bg_data,
                        ggplot2::aes(x = .data$..group, y = .data$..total),
                        fill = self$options$flerlage_box_color,
                        alpha = self$options$flerlage_alpha,
                        width = 0.94,
                        inherit.aes = FALSE
                    ) +
                    ggplot2::geom_col(
                        position = ggplot2::position_dodge(width = 0.9),
                        width = 0.85
                    ) +
                    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.15)))

                if (isTRUE(self$options$flerlage_show_labels)) {
                    plot_data$..val_lbl <- vapply(vals_num, private$.fmtTotal, character(1))
                    bg_data$..tot_lbl <- vapply(bg_data$..total, private$.fmtTotal, character(1))
                    is_horiz <- identical(self$options$orientation, "horizontal")
                    p <- p +
                        ggplot2::geom_text(
                            data = plot_data,
                            ggplot2::aes(
                                x = .data$..group,
                                y = !!rlang::sym(val_col),
                                label = .data$..val_lbl,
                                group = .data$..segment
                            ),
                            position = ggplot2::position_dodge(width = 0.9),
                            vjust = if (is_horiz) 0.5 else -0.3,
                            hjust = if (is_horiz) -0.15 else 0.5,
                            size = self$options$flerlage_label_size,
                            color = self$options$flerlage_label_color,
                            inherit.aes = FALSE
                        ) +
                        ggplot2::geom_text(
                            data = bg_data,
                            ggplot2::aes(
                                x = .data$..group,
                                y = .data$..total,
                                label = .data$..tot_lbl
                            ),
                            vjust = if (is_horiz) 0.5 else -0.5,
                            hjust = if (is_horiz) -0.15 else 0.5,
                            fontface = "bold",
                            size = self$options$flerlage_label_size,
                            color = self$options$flerlage_label_color,
                            inherit.aes = FALSE
                        )
                }

                is_horiz_fl <- identical(self$options$orientation, "horizontal")
                if (!is.null(facet_col)) {
                    p <- p + ggplot2::facet_wrap(
                        ggplot2::vars(!!rlang::sym(facet_col)),
                        scales = "free_x"
                    )
                }
                if (is_horiz_fl) {
                    p <- p + ggplot2::coord_flip()
                }
            }

            fler_y_title <- if (nzchar(self$options$y_title) && !identical(self$options$y_title, "Percentage")) {
                self$options$y_title
            } else {
                .("Total")
            }

            # Add custom titles (falling back to variable labels when custom titles are blank)
            p <- p + ggplot2::labs(
                title = if (nzchar(self$options$plot_title)) self$options$plot_title else .("Segmented Total Bar Chart"),
                x = if (nzchar(self$options$x_title)) self$options$x_title else private$.varLabel(x_var),
                y = fler_y_title,
                fill = if (nzchar(self$options$legend_title)) self$options$legend_title else private$.varLabel(fill_var)
            )

            # Apply color palette before chart style so ggtheme never overrides scales
            p <- private$.applyColorPalette(p, plot_data, "..segment", theme = theme)

            # Apply chart style
            chart_theme <- private$.getChartTheme(private$.displayOpt("chart_style"), ggtheme = ggtheme)
            if (!is.null(chart_theme)) {
                p <- p + chart_theme
            }

            if (identical(private$.displayOpt("chart_style"), "bbc_style")) {
                is_horiz_bbc <- identical(self$options$orientation, "horizontal")
                show_x_t <- nzchar(self$options$x_title)
                show_y_t <- nzchar(self$options$y_title) && !identical(self$options$y_title, "Percentage")
                if ((show_x_t && !is_horiz_bbc) || (show_y_t && is_horiz_bbc)) {
                    p <- p + ggplot2::theme(axis.title.x = ggplot2::element_text(size = 11, face = "bold"))
                }
                if ((show_y_t && !is_horiz_bbc) || (show_x_t && is_horiz_bbc)) {
                    p <- p + ggplot2::theme(axis.title.y = ggplot2::element_text(size = 11, face = "bold"))
                }
                if (nzchar(self$options$legend_title)) {
                    p <- p + ggplot2::theme(legend.title = ggplot2::element_text(size = 10, face = "bold"))
                }
            }

            # Legend position and centered title
            p <- p + ggplot2::theme(
                plot.title = ggplot2::element_text(hjust = 0.5),
                legend.position = self$options$legend_position
            )

            # Export-friendly tweaks
            if (isTRUE(self$options$export_ready)) {
                p <- p + ggplot2::theme(
                    plot.background = ggplot2::element_rect(fill = "white", color = NA),
                    panel.background = ggplot2::element_rect(fill = "white", color = NA),
                    legend.background = ggplot2::element_rect(fill = "white", color = NA)
                )
            }

            return(p)
        },

        .createClinicalSummary = function() {

            data <- private$.processed_data
            composition_data <- private$.composition_data

            if (is.null(data) || is.null(composition_data)) {
                return()
            }

            # Calculate key metrics
            total_obs <- sum(composition_data$count, na.rm = TRUE)
            n_categories <- length(unique(data[[self$options$x_var]]))
            n_segments <- length(unique(data[[self$options$fill_var]]))

            active_comp <- composition_data[composition_data$total_in_category > 0, , drop = FALSE]
            if (nrow(active_comp) == 0L) {
                self$results$clinical_summary$setContent(paste0("<p>",
                    .("All bars have zero totals. Segment percentages are undefined and no comparison is possible."),
                    "</p>"))
                return()
            }

            # htmlEscape user column names + factor-level values before sprintf
            # so downstream setContent rendering is XSS-safe
            x_var_safe <- htmltools::htmlEscape(self$options$x_var)
            y_var_safe <- htmltools::htmlEscape(self$options$y_var)
            fill_var_safe <- htmltools::htmlEscape(self$options$fill_var)

            n_rows_val <- if (is.null(private$.n_rows_analysed)) NA_real_ else private$.n_rows_analysed
            n_rows_safe <- private$.fmtTotal(n_rows_val)
            total_obs_safe <- private$.fmtTotal(total_obs)

            max_p <- max(active_comp$percentage, na.rm = TRUE)
            min_p <- min(active_comp$percentage, na.rm = TRUE)
            within_uniform <- !is.finite(max_p) || (max_p - min_p) <= 1e-9

            # Compute a range for each segment *within* a panel. A difference
            # between sites alone must never be attributed to the categories.
            facet <- self$options$facet_var
            faceted <- !is.null(facet) && nzchar(facet)
            active_comp$panel <- if (faceted) {
                data[[facet]][composition_data$total_in_category > 0]
            } else 1L
            n_active_cats <- length(unique(active_comp$category))
            ranges <- active_comp %>%
                dplyr::group_by(.data$panel, .data$segment) %>%
                dplyr::summarise(n_bars = dplyr::n(),
                                 span = max(.data$percentage) - min(.data$percentage),
                                 .groups = "drop")
            comparable <- ranges$span[ranges$n_bars >= 2L]
            cross_cat_rng <- if (length(comparable)) max(comparable) else 0
            patterns_vary <- is.finite(cross_cat_rng) && cross_cat_rng > 1e-9
            max_p_fmt <- private$.fmtShare(max_p)
            rng_fmt <- if (patterns_vary && round(cross_cat_rng, 1) == 0)
                base::format(cross_cat_rng, digits = 2L, trim = TRUE)
            else sprintf("%.1f", cross_cat_rng)

            # release review 2026-12-21 [LOW]: for case counts N is the number of cases, not the
            # number of aggregated data rows.
            is_cases <- isTRUE(private$.optionOr("y_is_count", FALSE)) && private$.isCountData()
            n_clause <- if (is_cases) {
                .fmt(.("N = {tot} cases from {rows} data rows"), tot = total_obs_safe, rows = n_rows_safe)
            } else {
                .fmt(.("{rows} data rows; total {yvar} = {tot}"), rows = n_rows_safe, yvar = y_var_safe, tot = total_obs_safe)
            }

            # release review 2026-12-21 [MEDIUM]: the copy-ready text used to call any difference
            # "varied", even beside a non-significant test. Quote the test when one was run.
            mt <- private$.mainTest
            test_sentence <- if (isTRUE(mt$panel_only)) {
                .("The stratified test was unavailable. See the statistical tests table for the panel-specific results.")
            } else if (!is.null(mt) && is.finite(mt$p)) {
                p_txt <- if (mt$p < 0.001) "p < 0.001" else {
                    near <- .jjPValueNearCutoff(mt$p, mt$alpha, 3L)
                    paste0("p = ", if (is.null(near)) sprintf("%.3f", mt$p) else near)
                }
                if (isTRUE(mt$low_expected > 0)) {
                    .fmt(.("{test} returned an asymptotic {p}."), test = mt$name, p = p_txt)
                } else if (isTRUE(mt$sig)) {
                    .fmt(.("{test} indicated an association between {xvar} and {fill} ({p})."),
                         test = mt$name, xvar = x_var_safe, fill = fill_var_safe, p = p_txt)
                } else {
                    .fmt(.("{test} did not detect an association between {xvar} and {fill} ({p}); the differences in composition may reflect chance."),
                         test = mt$name, xvar = x_var_safe, fill = fill_var_safe, p = p_txt)
                }
            } else {
                .("These are descriptive proportions; no test of whether the composition differs between categories was run.")
            }
            if (!is.null(mt) && isTRUE(mt$low_expected > 0)) {
                test_sentence <- paste(test_sentence, .fmt(
                    if (isTRUE(mt$stratified))
                        .("The approximation may be unreliable because {low} of {tot} within-panel expected counts are below 5. Fisher's exact tests in individual panels do not provide an exact stratified test.")
                    else .("This p-value is unreliable: {low} of {tot} cells have an expected count below 5. Tick Fisher's exact test for an exact p-value."),
                    low = mt$low_expected, tot = mt$n_cells))
            }
            if (!is.null(mt) && isTRUE(mt$n_excluded > 0)) {
                test_sentence <- paste(test_sentence, .fmt(
                    .("The test leaves out {n} case(s) with a missing category, which are shown as '(Missing)'."),
                    n = private$.fmtTotal(mt$n_excluded)))
            }

            if (within_uniform) {
                cat_names_safe <- paste(
                    htmltools::htmlEscape(unique(as.character(data[[self$options$x_var]]))),
                    collapse = ", "
                )
                cat_clause <- if (n_categories <= 6L && nzchar(cat_names_safe)) {
                    paste0(" (", cat_names_safe, ")")
                } else {
                    ""
                }
                summary_text <- .fmt(
                    .("This analysis examined {rows} rows across {cats} categories of {xvar}{clause}, with data segmented by {fill} into {segs} distinct groups, summing {tot} of {yvar}. Segment proportions were uniform across all categories with positive totals ({pct}% per segment), with no single predominant outcome."),
                    rows = n_rows_safe,
                    cats = n_categories,
                    xvar = x_var_safe,
                    clause = cat_clause,
                    fill = fill_var_safe,
                    segs = n_segments,
                    tot = total_obs_safe,
                    yvar = y_var_safe,
                    pct = max_p_fmt
                )
                report_sentence <- .fmt(
                    .("Segmented total bar chart analysis of {yvar} by {xvar} ({nclause}): segment proportions were uniform across all categories with positive totals ({pct}% each)."),
                    yvar = y_var_safe,
                    xvar = x_var_safe,
                    nclause = n_clause,
                    pct = max_p_fmt
                )
                summary_text <- paste(summary_text, test_sentence)
                report_sentence <- paste(report_sentence, test_sentence)
            } else {
                top_rows <- active_comp[abs(active_comp$percentage - max_p) < 1e-9, , drop = FALSE]
                cat_bal <- active_comp %>%
                    dplyr::group_by(.data$category) %>%
                    dplyr::summarise(
                        cv = dplyr::if_else(
                            dplyr::n() >= 2L & mean(.data$percentage, na.rm = TRUE) > 0,
                            stats::sd(.data$percentage, na.rm = TRUE) / mean(.data$percentage, na.rm = TRUE),
                            0
                        ),
                        .groups = "drop"
                    )
                min_cv <- min(cat_bal$cv, na.rm = TRUE)
                bal_cats <- cat_bal$category[is.finite(cat_bal$cv) & abs(cat_bal$cv - min_cv) < 1e-9]
                balanced_category_safe <- paste(htmltools::htmlEscape(as.character(bal_cats)), collapse = ", ")

                if (nrow(top_rows) == 1L) {
                    largest_segment_safe <- htmltools::htmlEscape(as.character(top_rows$segment[1]))
                    largest_category_safe <- htmltools::htmlEscape(as.character(top_rows$category[1]))
                    prominent_summary <- .fmt(
                        .("The most prominent finding was '{seg}' in the '{cat}' category, representing {pct}% of that group's total."),
                        seg = largest_segment_safe,
                        cat = largest_category_safe,
                        pct = max_p_fmt
                    )
                    prominent_report <- .fmt(
                        .("{seg} was the predominant segment in {cat} ({pct}%)."),
                        seg = largest_segment_safe,
                        cat = largest_category_safe,
                        pct = max_p_fmt
                    )
                } else {
                    in_tpl <- .("{seg} in {cat}")
                    tied_pairs <- function(quote) mapply(
                        function(sg, ct) .fmt(in_tpl, seg = paste0(quote, sg, quote), cat = paste0(quote, ct, quote)),
                        htmltools::htmlEscape(as.character(top_rows$segment)),
                        htmltools::htmlEscape(as.character(top_rows$category)),
                        USE.NAMES = FALSE)
                    tied_summary <- paste(tied_pairs("'"), collapse = ", ")
                    tied_report <- paste(tied_pairs(""), collapse = "; ")
                    prominent_summary <- .fmt(
                        .("The highest segment share ({pct}%) was tied across {ties}."),
                        pct = max_p_fmt,
                        ties = tied_summary
                    )
                    prominent_report <- .fmt(
                        .("The highest segment share ({pct}%) was tied across {ties}."),
                        pct = max_p_fmt,
                        ties = tied_report
                    )
                }

                if (faceted) {
                    balance_summary <- if (!length(comparable)) {
                        .("No panel contained two non-empty categories to compare.")
                    } else if (patterns_vary) {
                        .fmt(.("The largest difference in a segment's share between categories in the same panel was {pp} percentage points."),
                             pp = rng_fmt)
                    } else {
                        .("Segment shares were identical within each panel with at least two non-empty categories.")
                    }
                    balance_report <- balance_summary
                } else if (patterns_vary) {
                    if (length(bal_cats) == nrow(cat_bal) && nrow(cat_bal) > 1L) {
                        balance_summary <- .fmt(
                            .("A segment's share differed between categories by up to {pp} percentage points, although every category was equally balanced across segments."),
                            pp = rng_fmt)
                        balance_report <- balance_summary
                    } else {
                        balance_summary <- .fmt(
                            .("A segment's share differed between categories by up to {pp} percentage points. The '{cat}' category had the most even split across segments (the lowest coefficient of variation of its segment shares)."),
                            pp = rng_fmt,
                            cat = balanced_category_safe
                        )
                        balance_report <- .fmt(
                            .("A segment's share differed between categories by up to {pp} percentage points, and {cat} had the most even composition."),
                            pp = rng_fmt,
                            cat = balanced_category_safe
                        )
                    }
                } else if (n_active_cats < 2L) {
                    balance_summary <- .("Only one non-empty category was analyzed, so between-category variation was not assessed.")
                    balance_report <- .("Only a single category was analyzed.")
                } else {
                    balance_summary <- .("Segment proportions were identical across all categories, indicating no between-category variation.")
                    balance_report <- .("Segment proportions were identical across categories, with no between-group variation.")
                }

                summary_text <- paste(
                    .fmt(
                        .("This analysis examined {rows} rows across {cats} categories of {xvar}, with data segmented by {fill} into {segs} distinct groups, summing {tot} of {yvar}."),
                        rows = n_rows_safe,
                        cats = n_categories,
                        xvar = x_var_safe,
                        fill = fill_var_safe,
                        segs = n_segments,
                        tot = total_obs_safe,
                        yvar = y_var_safe
                    ),
                    prominent_summary,
                    balance_summary,
                    test_sentence
                )

                report_sentence <- paste(
                    .fmt(
                        .("Segmented total bar chart analysis of {yvar} by {xvar} ({nclause}):"),
                        yvar = y_var_safe,
                        xvar = x_var_safe,
                        nclause = n_clause
                    ),
                    prominent_report,
                    balance_report,
                    test_sentence
                )
            }

            # Create clinical summary HTML (theme-safe text colors)
            clinical_summary_html <- paste(
                "<div style='background-color: rgba(33, 152, 255, 0.07); padding: 20px; border-radius: 8px; margin: 15px 0; border-left: 4px solid #1e88e5; color: inherit;'>",
                paste0("<h4 style='color: inherit; margin-top: 0;'>", .("Clinical Summary"), "</h4>"),
                paste0("<p style='margin: 10px 0; line-height: 1.6;'>", summary_text, "</p>"),
                paste0("<div style='background-color: rgba(33, 152, 239, 0.13); padding: 12px; border-radius: 4px; margin: 15px 0; color: inherit;'>"),
                paste0("<h5 style='color: inherit; margin-top: 0;'>", .("Copy-Ready Report Sentence:"), "</h5>"),
                paste0("<p style='margin: 5px 0; font-style: italic; font-size: 14px;'>", report_sentence, "</p>"),
                paste0("</div>"),
                paste0("<div style='margin-top: 15px; font-size: 12px; color: inherit; opacity: 0.85;'>"),
                paste0("<strong>", .("Clinical Application:"), "</strong> ", .("Use this visualization to compare proportional outcomes across treatment groups, patient populations, or time periods. Ideal for showing response rates, demographic compositions, or biomarker distributions in clinical research.")),
                paste0("</div>"),
                "</div>"
            )

            self$results$clinical_summary$setContent(clinical_summary_html)
        },

        .applyPresetConfiguration = function() {

            preset <- self$options$analysis_preset

            if (preset == "custom") {
                # Clear any stale cached config so a prior preset does not leak
                # into a subsequent custom run on a reused R6 instance.
                private$.preset_config <- NULL
                private$.renderPreset <- NULL
                return()
            }

            # Store preset configuration for reference
            preset_configs <- list(
                treatment_response = list(
                    suggested_x_label = .("Treatment Group"),
                    suggested_y_label = .("Response Rate (%)"),
                    suggested_fill_label = .("Response Type"),
                    color_palette = "clinical",
                    chart_style = "clinical",
                    show_percentages = TRUE,
                    percentage_format = "integer",
                    guidance = .("Ideal for comparing treatment efficacy across different patient groups. Each bar shows the proportion of complete, partial, and no response within each treatment arm.")
                ),
                demographics = list(
                    suggested_x_label = .("Disease Stage"),
                    suggested_y_label = .("Patient Distribution (%)"),
                    suggested_fill_label = .("Demographic Category"),
                    color_palette = "colorblind",
                    chart_style = "publication",
                    show_percentages = TRUE,
                    percentage_format = "decimal1",
                    guidance = .("Perfect for showing patient characteristics across disease stages or cross-sectional cohorts. Helps identify demographic patterns and potential confounders.")
                ),
                biomarker = list(
                    suggested_x_label = .("Mutation Status"),
                    suggested_y_label = .("Expression Distribution (%)"),
                    suggested_fill_label = .("Expression Level"),
                    color_palette = "viridis",
                    chart_style = "clinical",
                    show_percentages = TRUE,
                    percentage_format = "decimal1",
                    guidance = .("Excellent for biomarker analysis showing expression patterns across genetic variants. Useful for stratified medicine and precision oncology.")
                ),
                quality = list(
                    suggested_x_label = .("Department/Unit"),
                    suggested_y_label = .("Quality Score Distribution (%)"),
                    suggested_fill_label = .("Performance Rating"),
                    color_palette = "bbc_multi",
                    chart_style = "presentation",
                    show_percentages = TRUE,
                    percentage_format = "integer",
                    guidance = .("Ideal for quality improvement initiatives. Shows performance metrics distribution across departments or audit periods for benchmarking.")
                ),
                temporal = list(
                    suggested_x_label = .("Time Point"),
                    suggested_y_label = .("Patient Status (%)"),
                    suggested_fill_label = .("Outcome Status"),
                    color_palette = "science",
                    chart_style = "clinical",
                    show_percentages = TRUE,
                    percentage_format = "decimal1",
                    guidance = .("Designed for visualizing status proportions across time points. Caution: if the same patients are followed across visits (repeated measures), do not rely on Pearson chi-square or CMH p-values because longitudinal correlation violates independence.")
                )
            )

            if (preset %in% names(preset_configs)) {
                private$.preset_config <- preset_configs[[preset]]
                private$.renderPreset <- private$.preset_config
            } else {
                private$.preset_config <- NULL
                private$.renderPreset <- NULL
            }
        },

        .updatePresetGuidance = function() {

            if (is.null(private$.preset_config)) {
                return()
            }

            config <- private$.preset_config
            preset_name <- htmltools::htmlEscape(
                stringr::str_to_title(gsub("_", " ", self$options$analysis_preset))
            )

            guidance_html <- paste(
                "<div style='background-color: rgba(33, 149, 236, 0.1); padding: 15px; border-radius: 6px; margin: 10px 0; border-left: 4px solid #2196f3; color: inherit;'>",
                paste0("<h4 style='color: inherit; margin-top: 0;'>", .fmt(.("{preset} Template"), preset = preset_name), "</h4>"),
                paste0("<p style='margin: 8px 0; line-height: 1.5;'>", config$guidance, "</p>"),
                "<div style='background-color: rgba(255, 255, 255, 0.06); padding: 10px; border-radius: 4px; margin: 10px 0; color: inherit;'>",
                paste0("<h5 style='color: inherit; margin-top: 0;'>", .("Suggested Variable Labels:"), "</h5>"),
                "<ul style='margin: 5px 0; padding-left: 20px;'>",
                paste0("<li><strong>", .("X-axis:"), "</strong> ", config$suggested_x_label, "</li>"),
                paste0("<li><strong>", .("Y-axis:"), "</strong> ", config$suggested_y_label, "</li>"),
                paste0("<li><strong>", .("Segments:"), "</strong> ", config$suggested_fill_label, "</li>"),
                "</ul>",
                "</div>",
                "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 10px; border-radius: 4px; margin: 10px 0; color: inherit;'>",
                paste0("<h5 style='color: inherit; margin-top: 0;'>", .("What this template changes:"), "</h5>"),
                "<ul style='font-size: 13px; line-height: 1.4; margin: 5px 0; padding-left: 20px;'>",
                paste0("<li>", .("Chart style"), " \u2192 <strong>", htmltools::htmlEscape(config$chart_style), "</strong></li>"),
                paste0("<li>", .("Color palette"), " \u2192 <strong>", htmltools::htmlEscape(config$color_palette), "</strong></li>"),
                paste0("<li>", if (isTRUE(config$show_percentages)) {
                    .fmt(.("Percentage labels \u2192 <strong>on</strong>, formatted as <strong>{fmt}</strong>"), fmt = htmltools::htmlEscape(config$percentage_format))
                } else {
                    .fmt(.("Percentage labels \u2192 <strong>off</strong>, formatted as <strong>{fmt}</strong>"), fmt = htmltools::htmlEscape(config$percentage_format))
                }, "</li>"),
                "</ul>",
                "<p style='font-size: 13px; line-height: 1.4; margin: 5px 0;'>",
                .("Each of these applies only while you leave that control at its default \u2013 change one yourself and your choice is kept (switch Template back to Custom to turn percentage labels off). The template does not change your variables, the axis titles above (those are suggestions to type in), or anything under Statistical Tests."),
                "</p>",
                "</div>",
                "</div>"
            )

            self$results$preset_guidance$setContent(guidance_html)
        },

        # Cramer's V from the uncorrected chi-square; NA when it is undefined.
        .cramersV = function(chi_stat, mat) {
            n_tot <- sum(mat, na.rm = TRUE)
            k_min <- min(nrow(mat), ncol(mat)) - 1L
            if (!is.finite(chi_stat) || !is.finite(n_tot) || n_tot <= 0 || k_min < 1L) {
                return(NA_real_)
            }
            sqrt(as.numeric(chi_stat) / (n_tot * k_min))
        },

        # release review 2026-12-21 [LOW]: the Statistic column holds different quantities.
        .noteStatisticColumn = function(has_fisher, has_resid) {
            txt <- if (has_fisher && has_resid)
                .("In the Statistic column, Fisher rows show the conditional odds ratio (2 \u00d7 2 tables only) and the Standardized Residuals row shows the adjusted residual z.")
            else if (has_fisher)
                .("In the Statistic column, Fisher rows show the conditional odds ratio (2 \u00d7 2 tables only); Fisher's test itself has no test statistic.")
            else if (has_resid)
                .("In the Statistic column, the Standardized Residuals row shows the adjusted residual z, not a test statistic.")
            else NULL
            if (!is.null(txt))
                self$results$statistical_tests$setNote("statistic_col", txt, init = FALSE)
        },

        # One Fisher's exact test as a row for .addTestRow(). A failed test adds a notice and
        # leaves the numeric cells missing.
        .fisherRow = function(mat, alpha_lvl, conf_lvl, panel_lbl = NULL) {
            panel_lbl_safe <- if (is.null(panel_lbl)) NULL else private$.safeLabel(panel_lbl, note = FALSE)
            t_name <- if (is.null(panel_lbl_safe)) {
                .("Fisher's Exact Test")
            } else {
                .fmt(.("Fisher's Exact Test ({panel})"), panel = panel_lbl_safe)
            }
            ft <- tryCatch(
                stats::fisher.test(mat, workspace = 2e7, conf.level = conf_lvl),
                error = function(err) err
            )
            if (inherits(ft, "error")) {
                private$.addNotice(
                    "WARNING",
                    .("Fisher's Exact Workspace Exceeded"),
                    .fmt(
                        .("Exact Fisher network calculation exceeded memory limits ({msg}). Reduce table dimensions or collapse rare levels."),
                        msg = ft$message
                    )
                )
                return(list(
                    test_name = t_name,
                    statistic = NA_real_,
                    df = NA_integer_,
                    p_value = NA_real_,
                    cramers_v = NA_real_,
                    interpretation = private$.safeLabel(.fmt(.("Exact calculation unavailable: {msg}"), msg = ft$message), note = FALSE)
                ))
            }

            f_sig <- is.finite(ft$p.value) && ft$p.value < alpha_lvl
            or_val <- NA_real_
            or_clause <- ""
            if (nrow(mat) == 2L && ncol(mat) == 2L && !is.null(ft$estimate) && length(ft$estimate) == 1L) {
                or_est <- as.numeric(ft$estimate[[1]])
                # release review 2026-12-06 [LOW]: a zero cell sends the conditional OR to 0 or Inf,
                #   which printed "Inf" in the numeric Statistic cell and "OR = Inf (95% CI: 5.33-Inf)".
                #   Leave the cell blank (.addTestRow) and the OR out of the text, as jjbarstats does.
                if (is.finite(or_est) && or_est > 0 &&
                    length(ft$conf.int) == 2L && all(is.finite(ft$conf.int))) {
                    or_val <- or_est
                    # module audit 2026-12-07 [LOW]: round() + %d printed "98% CI" for a
                    # 97.5% interval; format() keeps the level the user chose.
                    ci_pct <- base::format(100 * conf_lvl)
                    # release review 2026-12-21 [MEDIUM]: name the odds the OR compares.
                    # fisher.test() estimates (a*d)/(b*c): the odds of the first segment
                    # (rather than the second) in the first category relative to the second.
                    lv_r <- private$.safeLabel(rownames(mat), note = FALSE)
                    lv_c <- private$.safeLabel(colnames(mat), note = FALSE)
                    or_clause <- paste0("; ", .fmt(
                        .("conditional odds ratio = {or} ({ci}% CI {lo} to {hi}), the odds of '{seg1}' (rather than '{seg2}') in '{cat1}' relative to '{cat2}'"),
                        or = .jjFormatRatio(or_val), ci = ci_pct,
                        lo = .jjFormatRatio(ft$conf.int[1]), hi = .jjFormatRatio(ft$conf.int[2]),
                        seg1 = lv_c[1], seg2 = lv_c[2], cat1 = lv_r[1], cat2 = lv_r[2]
                    ))
                } else {
                    or_clause <- paste0("; ", .("conditional odds ratio not estimable: a zero cell makes it 0 or infinite"))
                }
            }
            prefix_lbl <- if (is.null(panel_lbl_safe)) "" else paste0(.fmt(.("Panel {panel}:"), panel = panel_lbl_safe), " ")
            f_interp <- if (f_sig) {
                paste0(prefix_lbl, .fmt(.("Exact test: significant association (p < {alpha})"), alpha = alpha_lvl), or_clause)
            } else {
                paste0(prefix_lbl, .fmt(.("Exact test: no significant association detected (p >= {alpha})"), alpha = alpha_lvl), or_clause)
            }
            list(
                test_name = t_name,
                statistic = or_val,
                df = NA_integer_,
                p_value = as.numeric(ft$p.value),
                cramers_v = NA_real_,
                interpretation = f_interp
            )
        },

        # The cases and settings every test below shares. `panel` is NULL without a panel variable.
        .testCells = function(data, facet_var) {
            x_var <- self$options$x_var
            fill_var <- self$options$fill_var
            x_var_cell <- private$.safeLabel(x_var, note = FALSE)
            fill_var_cell <- private$.safeLabel(fill_var, note = FALSE)
            conf_lvl <- self$options$confidence_level
            alpha <- round(1 - conf_lvl, 10)
            use_fisher <- isTRUE(private$.optionOr("fisher_exact", FALSE))

            cnt_vec <- private$.metricVec(data, "count")

            # release review 2026-12-21 [MEDIUM]: '(Missing)' is a displayed category only.
            # Drop it from every hypothesis test, and test in the data's own level order so
            # Sort Categories (a display option) cannot invert the Fisher odds ratio.
            miss <- private$.missing_levels
            keep_row <- rep(TRUE, nrow(data))
            if (!is.null(miss$x)) keep_row <- keep_row & as.character(data[[x_var]]) != miss$x
            if (!is.null(miss$fill)) keep_row <- keep_row & as.character(data[[fill_var]]) != miss$fill
            if (!is.null(facet_var) && !is.null(miss$facet))
                keep_row <- keep_row & as.character(data[[facet_var]]) != miss$facet
            n_missing_cases <- sum(cnt_vec[!keep_row], na.rm = TRUE)
            x_lv <- setdiff(if (is.null(private$.x_levels_orig)) levels(factor(data[[x_var]])) else private$.x_levels_orig, miss$x)
            fill_lv <- setdiff(levels(factor(data[[fill_var]])), miss$fill)
            test_r <- factor(as.character(data[[x_var]]), levels = x_lv)[keep_row]
            test_c <- factor(as.character(data[[fill_var]]), levels = fill_lv)[keep_row]
            test_k <- if (!is.null(facet_var) && facet_var %in% names(data)) {
                factor(as.character(data[[facet_var]]),
                       levels = setdiff(levels(factor(data[[facet_var]])), miss$facet))[keep_row]
            } else NULL
            cnt_vec <- cnt_vec[keep_row]
            list(row = test_r, col = test_c, panel = test_k, wt = cnt_vec, n_excluded = n_missing_cases,
                 x_name = x_var_cell, fill_name = fill_var_cell,
                 alpha = alpha, conf_level = conf_lvl, use_fisher = use_fisher)
        },

        # Adds the Cochran-Mantel-Haenszel row, or a notice when it cannot be computed.
        .addCmhRow = function(xt3, cells, facet_var) {
            alpha <- cells$alpha
            facet_var_cell <- private$.safeLabel(facet_var, note = FALSE)
            cmh_test <- tryCatch(
                suppressWarnings(stats::mantelhaen.test(xt3, correct = FALSE)),
                error = function(e) e
            )
            if (inherits(cmh_test, "error") || is.null(cmh_test) || !is.finite(cmh_test$p.value)) {
                cmh_err <- if (inherits(cmh_test, "error")) cmh_test$message else .("non-finite test statistic (e.g. a stratum with n = 1 or zero margins)")
                private$.addNotice(
                    "WARNING",
                    .("Cochran-Mantel-Haenszel Test Unavailable"),
                    .fmt(
                        .("The stratified Cochran-Mantel-Haenszel test could not be computed ({reason}); inspect the individual panel tests below."),
                        reason = cmh_err
                    )
                )
                return(invisible(NULL))
            }
            # Check expectations within informative strata. Pooled margins
            # can obscure sparse cells in every stratum.
            expected <- unlist(lapply(seq_len(dim(xt3)[3L]), function(k) {
                m <- xt3[, , k]
                rows <- rowSums(m)
                cols <- colSums(m)
                if (sum(rows > 0) < 2L || sum(cols > 0) < 2L)
                    return(numeric())
                outer(rows[rows > 0], cols[cols > 0]) / sum(m)
            }), use.names = FALSE)
            cmh_low <- sum(expected < 5)
            cmh_sig <- cmh_test$p.value < alpha
            private$.mainTest <- list(name = .("The Cochran-Mantel-Haenszel test"),
                                      p = as.numeric(cmh_test$p.value), sig = cmh_sig,
                                      alpha = alpha, stratified = TRUE,
                                      low_expected = cmh_low, n_cells = length(expected),
                                      n_excluded = cells$n_excluded)
            cmh_interp <- if (cmh_low > 0) {
                .fmt(.("The asymptotic Cochran-Mantel-Haenszel p-value may be unreliable because {low} of {tot} within-panel expected counts are below 5."),
                     low = cmh_low, tot = length(expected))
            } else if (cmh_sig) {
                .fmt(.("Significant conditional association between {x} and {fill} stratified by {facet} (p < {alpha})"),
                     x = cells$x_name, fill = cells$fill_name, facet = facet_var_cell, alpha = alpha)
            } else {
                .fmt(.("No significant conditional association was detected between {x} and {fill} stratified by {facet} (p >= {alpha}); this does not establish conditional independence"),
                     x = cells$x_name, fill = cells$fill_name, facet = facet_var_cell, alpha = alpha)
            }
            private$.addTestRow(
                rowKey = "cmh",
                values = list(
                    test_name = .("Cochran-Mantel-Haenszel"),
                    statistic = as.numeric(cmh_test$statistic[[1]]),
                    df = as.integer(cmh_test$parameter[[1]]),
                    p_value = as.numeric(cmh_test$p.value),
                    cramers_v = "",
                    interpretation = cmh_interp
                )
            )
            private$.noticeOpposingStrata(xt3)
        },

        # For 2x2xK tables, check for opposing stratum odds-ratio directions
        # (effect modification / qualitative heterogeneity can cancel in CMH)
        .noticeOpposingStrata = function(xt3) {
            if (dim(xt3)[1] != 2L || dim(xt3)[2] != 2L)
                return(invisible(NULL))
            log_ors <- vapply(seq_len(dim(xt3)[3]), function(kk) {
                m_k <- xt3[, , kk]
                if (any(rowSums(m_k) == 0) || any(colSums(m_k) == 0))
                    return(NA_real_)
                # With positive margins, boundary odds ratios of zero or
                # infinity still identify the direction of association.
                sum(log(diag(m_k))) - sum(log(c(m_k[1, 2], m_k[2, 1])))
            }, numeric(1))
            log_ors <- log_ors[!is.na(log_ors)]
            if (length(log_ors) >= 2L && any(log_ors > 0.25) && any(log_ors < -0.25)) {
                private$.addNotice(
                    "WARNING",
                    .("Opposing Stratum Directions (Effect Modification)"),
                    .("Stratum-specific odds ratios point in opposite directions across panels. The Cochran-Mantel-Haenszel test evaluates a common conditional association and can cancel opposing stratum effects; inspect the within-panel tests individually.")
                )
            }
        },

        # Adds the chi-square (and Fisher) row of every panel. Returns the finite chi-square p-values
        # by panel and the within-panel counts of low and of all expected cells.
        .addPanelRows = function(xt3, cells) {
            alpha <- cells$alpha
            total_low_cells <- 0L
            total_checked_cells <- 0L
            single_panel <- dim(xt3)[3] == 1L
            panel_names <- dimnames(xt3)[[3]]
            panel_p <- c()
            for (k in seq_len(dim(xt3)[3])) {
                sub_m <- xt3[, , k, drop = TRUE]
                if (!is.matrix(sub_m)) {
                    sub_m <- matrix(sub_m, nrow = dim(xt3)[1], ncol = dim(xt3)[2],
                                    dimnames = list(dimnames(xt3)[[1]], dimnames(xt3)[[2]]))
                }
                sub_m <- sub_m[rowSums(sub_m) > 0, colSums(sub_m) > 0, drop = FALSE]
                p_lbl <- panel_names[k]
                p_lbl_cell <- private$.safeLabel(p_lbl, note = FALSE)
                if (any(dim(sub_m) < 2)) {
                    private$.addTestRow(
                        rowKey = paste0("chisq:", p_lbl),
                        values = list(
                            test_name = .fmt(.("Pearson's Chi-square ({panel})"), panel = p_lbl_cell),
                            # Untestable panel -> blank cells (""); a double NA prints "NaN" in jamovi.
                            statistic = "",
                            df = NA_integer_,
                            p_value = "",
                            cramers_v = "",
                            interpretation = sprintf(.("Panel '%s' has fewer than two non-empty categories or segments."), p_lbl_cell)
                        )
                    )
                    next
                }

                chi_k <- suppressWarnings(stats::chisq.test(sub_m, correct = FALSE))
                if (is.finite(chi_k$p.value)) panel_p[p_lbl] <- chi_k$p.value
                low_k <- sum(chi_k$expected < 5)
                total_low_cells <- total_low_cells + low_k
                total_checked_cells <- total_checked_cells + length(chi_k$expected)

                sig_k <- is.finite(chi_k$p.value) && chi_k$p.value < alpha
                interp_k <- if (low_k > 0) {
                    .fmt(.("Panel {panel}: Pearson's chi-square approximation may be unreliable because {low} of {tot} expected counts are below 5."),
                         panel = p_lbl_cell, low = low_k, tot = length(chi_k$expected))
                } else if (sig_k) {
                    .fmt(.("Panel {panel}: significant association (p < {alpha})"), panel = p_lbl_cell, alpha = alpha)
                } else {
                    .fmt(.("Panel {panel}: no significant association detected (p >= {alpha})"), panel = p_lbl_cell, alpha = alpha)
                }
                private$.addTestRow(
                    rowKey = paste0("chisq:", p_lbl),
                    values = list(
                        test_name = .fmt(.("Pearson's Chi-square ({panel})"), panel = p_lbl_cell),
                        statistic = as.numeric(chi_k$statistic[[1]]),
                        df = as.integer(chi_k$parameter[[1]]),
                        p_value = as.numeric(chi_k$p.value),
                        cramers_v = private$.cramersV(chi_k$statistic[[1]], sub_m),
                        interpretation = interp_k
                    )
                )

                # audit 2026-12-21 [LOW]: with one non-empty panel there is no CMH test,
                # so this panel's test is the test; the summary must quote it.
                if (single_panel && is.finite(chi_k$p.value))
                    private$.mainTest <- list(name = .("Pearson's chi-square test"),
                                              p = as.numeric(chi_k$p.value), sig = sig_k,
                                              alpha = alpha, stratified = FALSE,
                                              n_excluded = cells$n_excluded,
                                              low_expected = low_k, n_cells = length(chi_k$expected))

                if (cells$use_fisher)
                    private$.addFisherRow(sub_m, cells, paste0("fisher:", p_lbl), panel_lbl = p_lbl, is_main = single_panel)
            }
            list(p = panel_p, low = total_low_cells, checked = total_checked_cells)
        },

        # Adds a Fisher row; `is_main` makes it the test the clinical summary quotes.
        .addFisherRow = function(mat, cells, row_key, panel_lbl = NULL, is_main = TRUE) {
            fisher_row <- private$.fisherRow(mat, cells$alpha, cells$conf_level, panel_lbl = panel_lbl)
            private$.addTestRow(rowKey = row_key, values = fisher_row)
            if (is_main && is.finite(fisher_row$p_value))
                private$.mainTest <- list(name = .("Fisher's exact test"),
                                          p = fisher_row$p_value,
                                          sig = fisher_row$p_value < cells$alpha,
                                          alpha = cells$alpha, stratified = FALSE,
                                          n_excluded = cells$n_excluded)
        },

        # release review 2026-12-21 [LOW]: each panel is tested separately; give the
        # Holm-adjusted panel p-values so a single "significant" panel is read in context.
        .notePanelHolm = function(panel_p, alpha) {
            if (length(panel_p) < 2L)
                return(invisible(NULL))
            p_holm <- stats::p.adjust(panel_p, method = "holm")
            holm_txt <- paste(vapply(seq_along(p_holm), function(i) {
                nm <- names(p_holm)[i]
                pv <- p_holm[[i]]
                near <- .jjPValueNearCutoff(pv, alpha, 3L)
                p_text <- if (pv < 0.001) "p < 0.001" else
                    paste0("p = ", if (is.null(near)) sprintf("%.3f", pv) else near)
                .fmt(.("{panel}: {p}"), panel = private$.safeLabel(nm, note = TRUE),
                     p = p_text)
            }, character(1)), collapse = "; ")
            self$results$statistical_tests$setNote(
                "panel_holm",
                .fmt(.("Per-panel chi-square p-values are not adjusted for testing {n} panels. Holm-adjusted panel p-values: {list}."),
                     n = length(panel_p), list = holm_txt),
                init = FALSE)
        },

        # Panel variable chosen: the stratified test, then one set of tests per panel.
        .runStratifiedTests = function(cells, facet_var) {
            # Stratified contingency analysis across facet_var panels (prevents Simpson's paradox)
            strat_data <- data.frame(
                r = cells$row,
                c = cells$col,
                k = cells$panel,
                wt = cells$wt,
                stringsAsFactors = FALSE
            )
            xt3 <- stats::xtabs(wt ~ r + c + k, data = strat_data)

            # Drop globally empty categories, segments, and panels
            keep_r <- apply(xt3, 1, sum) > 0
            keep_c <- apply(xt3, 2, sum) > 0
            keep_k <- apply(xt3, 3, sum) > 0
            xt3 <- xt3[keep_r, keep_c, keep_k, drop = FALSE]

            if (dim(xt3)[1] < 2 || dim(xt3)[2] < 2 || dim(xt3)[3] < 1) {
                stop(.("At least two nonempty categories and segments are required."))
            }

            self$results$statistical_tests$setNote(
                "count_assumption",
                .fmt(
                    .("Stratified by '{facet}' rather than pooling across split panels (which can induce Simpson's paradox). Cells are the summed Value Variable, treated as independent case frequencies; on a measurement the statistic scales with the unit of measurement and <b>overstates</b> significance."),
                    facet = private$.safeLabel(facet_var, note = TRUE)
                ),
                init = FALSE
            )

            if (dim(xt3)[3] >= 2L)
                private$.addCmhRow(xt3, cells, facet_var)
            else
                private$.emptyTests["cmh"] <- .("Only one panel has observations, so there is no stratified test.")
            for (p in union(levels(self$data[[facet_var]]), levels(cells$panel)))
                private$.emptyTests[paste0(c("chisq:", "fisher:"), p)] <- sprintf(
                    .("Panel '%s' has fewer than two non-empty categories or segments."), private$.safeLabel(p))
            # rows-in-run: statistical_tests the panels of a text variable are found in the data
            panels <- private$.addPanelRows(xt3, cells)

            if (is.null(private$.mainTest) && length(panels$p) > 0L)
                private$.mainTest <- list(panel_only = TRUE, n_excluded = cells$n_excluded)

            private$.notePanelHolm(panels$p, cells$alpha)
            private$.noteStatisticColumn(cells$use_fisher, FALSE)

            if (panels$low > 0L) {
                private$.addNotice("WARNING", .("Low expected counts"),
                    .fmt(
                        .("{low} of {tot} within-panel cells have expected counts below 5, so chi-square approximations may be unreliable in sparse panels."),
                        low = panels$low,
                        tot = panels$checked
                    ))
            }
        },

        # Adds the Pearson row of the unfaceted table. Returns the test and whether it is significant.
        .addChisqRow = function(mat, cells) {
            alpha <- cells$alpha
            chi_test <- suppressWarnings(stats::chisq.test(mat, correct = FALSE))

            self$results$statistical_tests$setNote(
                "count_assumption",
                .("Cells are the summed Value Variable, treated as independent case frequencies. Valid only if that variable counts cases; on a measurement the statistic scales with the unit of measurement and <b>overstates</b> significance."),
                init = FALSE
            )

            # Expected-count check
            low <- sum(chi_test$expected < 5)
            if (low > 0)
                private$.addNotice("WARNING", .("Low expected counts"),
                    .fmt(
                        .("{low} of {tot} cells have expected counts below 5, so the chi-square approximation is unreliable here."),
                        low = low,
                        tot = length(chi_test$expected)
                    ))

            is_significant <- is.finite(chi_test$p.value) && chi_test$p.value < alpha
            # module audit 2026-12-21 [MEDIUM]: on a sparse table the copy-ready summary
            # quoted the Pearson p (0.021) beside a Fisher p of 0.077. Fisher replaces it
            # in .addFisherRow() when it is run; otherwise the summary says the p is unreliable.
            if (is.finite(chi_test$p.value))
                private$.mainTest <- list(name = .("Pearson's chi-square test"),
                                          p = as.numeric(chi_test$p.value), sig = is_significant,
                                          alpha = alpha, stratified = FALSE,
                                          n_excluded = cells$n_excluded,
                                          low_expected = low, n_cells = length(chi_test$expected))

            interpretation <- if (low > 0) {
                .fmt(.("Chi-square approximation unreliable here ({low} of {tot} cells with expected count < 5) - Fisher's exact test is the alternative"),
                     low = low, tot = length(chi_test$expected))
            } else if (is_significant) {
                .fmt(.("Significant association between {x} and {fill} (p < {alpha})"),
                     x = cells$x_name, fill = cells$fill_name, alpha = alpha)
            } else {
                .fmt(.("No significant association was detected between {x} and {fill} (p >= {alpha}); this does not establish that the variables are independent"),
                     x = cells$x_name, fill = cells$fill_name, alpha = alpha)
            }

            test_row <- list(
                test_name = .("Pearson's Chi-square"),
                statistic = chi_test$statistic[[1]],
                df = as.integer(chi_test$parameter[[1]]),
                p_value = chi_test$p.value,
                cramers_v = private$.cramersV(chi_test$statistic[[1]], mat),
                interpretation = interpretation
            )

            private$.addTestRow(rowKey = "chisq", values = test_row)
            list(test = chi_test, significant = is_significant)
        },

        # Adds the row of the largest Haberman (1973) adjusted standardized residual(s).
        # Returns TRUE when a row was added.
        .addResidualRow = function(chi_test, alpha, row_key) {
            residuals <- chi_test$stdres
            max_abs <- max(abs(residuals), na.rm = TRUE)
            max_residual_pos <- which(abs(abs(residuals) - max_abs) < 1e-9, arr.ind = TRUE)

            if (length(max_residual_pos) == 0 || nrow(max_residual_pos) == 0)
                return(FALSE)

            n_cells <- length(residuals)
            z_bonf <- stats::qnorm(1 - alpha / (2 * n_cells))
            exceeds_bonf <- is.finite(max_abs) && max_abs >= z_bonf

            if (nrow(max_residual_pos) == 1L) {
                max_row <- private$.safeLabel(rownames(residuals)[max_residual_pos[1, 1]], note = FALSE)
                max_col <- private$.safeLabel(colnames(residuals)[max_residual_pos[1, 2]], note = FALSE)
                residual_value <- residuals[max_residual_pos[1, 1], max_residual_pos[1, 2]]
                residual_interpretation <- if (exceeds_bonf) {
                    if (residual_value > 0) {
                        .fmt(.("Highest positive association: {r} \u2192 {c}"), r = max_row, c = max_col)
                    } else {
                        .fmt(.("Highest negative association: {r} \u2192 {c}"), r = max_row, c = max_col)
                    }
                } else {
                    sign_str <- if (residual_value > 0) "(+)" else "(-)"
                    .fmt(.("Largest standardized residual (below Bonferroni |z| = {z}): {r} \u2192 {c} {sign}"),
                         z = sprintf("%.2f", z_bonf), r = max_row, c = max_col, sign = sign_str)
                }
            } else {
                # Report all tied maximal cells (e.g. 2xK or Rx2 where +z and -z tie)
                residual_value <- residuals[max_residual_pos[1, 1], max_residual_pos[1, 2]]
                tie_labels <- vapply(seq_len(nrow(max_residual_pos)), function(ii) {
                    rr <- private$.safeLabel(rownames(residuals)[max_residual_pos[ii, 1]], note = FALSE)
                    cc <- private$.safeLabel(colnames(residuals)[max_residual_pos[ii, 2]], note = FALSE)
                    rv <- residuals[max_residual_pos[ii, 1], max_residual_pos[ii, 2]]
                    paste0(rr, " \u2192 ", cc, if (rv > 0) " (+)" else " (-)")
                }, character(1))
                ties_str <- paste(tie_labels, collapse = "; ")
                residual_interpretation <- if (exceeds_bonf) {
                    .fmt(.("Tied largest associations: {ties}"), ties = ties_str)
                } else {
                    .fmt(.("Tied largest residuals (below Bonferroni |z| = {z}): {ties}"),
                         z = sprintf("%.2f", z_bonf), ties = ties_str)
                }
            }

            residual_row <- list(
                test_name = .("Standardized Residuals"),
                statistic = residual_value,
                df = "",
                p_value = "",
                cramers_v = "",
                interpretation = residual_interpretation
            )

            private$.addTestRow(rowKey = row_key, values = residual_row)
            self$results$statistical_tests$setNote(
                "stdres_note",
                .fmt(
                    .("Standardized Residuals reports the largest Haberman (1973) adjusted residual (chisq.test()$stdres), asymptotically N(0, 1) under independence (Bonferroni-adjusted critical |z| = {z} across {n} cells)."),
                    z = sprintf("%.2f", z_bonf),
                    n = n_cells
                ),
                init = FALSE
            )
            TRUE
        },

        # No panel variable: Pearson, optional Fisher, and the residuals of a significant larger table.
        .runUnstratifiedTests = function(cells) {
            contingency_data <- data.frame(
                r = cells$row,
                c = cells$col,
                wt = cells$wt,
                stringsAsFactors = FALSE
            )

            contingency_matrix <- stats::xtabs(wt ~ r + c, data = contingency_data)
            contingency_matrix <- contingency_matrix[rowSums(contingency_matrix) > 0,
                colSums(contingency_matrix) > 0, drop = FALSE]
            if (any(dim(contingency_matrix) < 2))
                stop(.("At least two nonempty categories and segments are required."))
            chi <- private$.addChisqRow(contingency_matrix, cells)

            if (cells$use_fisher)
                private$.addFisherRow(contingency_matrix, cells, "fisher")

            # Post-hoc residuals for any significant table > 2x2
            # rows-in-run: statistical_tests residuals are shown only for a significant table above 2x2
            has_resid_row <- chi$significant &&
                (nrow(contingency_matrix) > 2 || ncol(contingency_matrix) > 2) &&
                private$.addResidualRow(chi$test, cells$alpha, "residuals")
            private$.noteStatisticColumn(cells$use_fisher, has_resid_row)
        },

        # Every test has its own helper above; this only clears the table, picks the layout and turns an error
        # into the "Test failed" row.
        .performStatisticalTests = function(facet_var = NULL) {

            data <- private$.processed_data

            if (is.null(data)) {
                return()
            }

            # Clear existing results and dynamic footnotes
            private$.layoutTests()
            for (key in private$.testNoteKeys)
                self$results$statistical_tests$setNote(key, NULL)
            private$.mainTest <- NULL

            tryCatch({
                cells <- private$.testCells(data, facet_var)
                if (cells$n_excluded > 0) {
                    self$results$statistical_tests$setNote(
                        "missing_excluded",
                        .fmt(.("{n} case(s) with a missing category ('(Missing)') are shown in the chart and the Composition Analysis table but are excluded from every test below."),
                             n = private$.fmtTotal(cells$n_excluded)),
                        init = FALSE)
                }
                if (is.null(cells$panel))
                    private$.runUnstratifiedTests(cells)
                else
                    private$.runStratifiedTests(cells, facet_var)
            }, error = function(e) {
                private$.addNotice(
                    "WARNING",
                    .("Statistical Test Skipped"),
                    .fmt(
                        .("Contingency test could not be computed: {msg}"),
                        msg = e$message
                    )
                )
                # The reason stands in the first test when none has a result, or in a row of its own.
                table <- self$results$statistical_tests
                empty <- private$.emptyTestKeys()
                key <- if (length(empty) > 0L && length(empty) == table$rowCount) empty[1L] else "test_error"
                error_row <- list(
                    test_name = if (key == "test_error") .("Chi-square Test")
                                else table$getCell(rowKey = key, "test_name")$value,
                    statistic = NA_real_,
                    df = NA_integer_,
                    p_value = NA_real_,
                    cramers_v = NA_real_,
                    interpretation = private$.safeLabel(.fmt(.("Test failed: {msg}"), msg = e$message), note = FALSE)
                )

                # module audit 2026-12-07 [LOW]: a fixed key 1 duplicated (and accumulated
                # with) a row already added before the failure.
                private$.addTestRow(rowKey = key, values = error_row)
            })
            # Notices are rendered once at the end of .run() (not here), so they
            # appear whether or not statistical tests are requested.
        }
    )
)
