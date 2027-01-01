#' @title Advanced Raincloud Plot with Longitudinal Support
#' @return Advanced raincloud plots using ggrain package
#'
#' @importFrom R6 R6Class
#' @importFrom jmvcore .
#' @importFrom rlang .data
#' @importFrom ggplot2 ggplot aes labs theme_minimal theme element_text
#' @importFrom ggplot2 scale_fill_manual scale_color_manual
#' @importFrom ggrain geom_rain
#' @importFrom dplyr group_by summarise mutate n arrange transmute slice_tail inner_join ungroup
#' @importFrom stats wilcox.test kruskal.test complete.cases quantile median sd aggregate qnorm setNames
#' @importFrom RColorBrewer brewer.pal
#' @importFrom viridis viridis
advancedraincloudClass <- if (requireNamespace("jmvcore")) {
    R6::R6Class("advancedraincloudClass",
        inherit = advancedraincloudBase,
        private = list(
            # Rows dropped for Inf/-Inf in the dependent variable (see .run).
            .n_nonfinite = 0L,
            .n_missing_excluded = 0L,
            .n_outliers_removed = 0L,
            .n_outliers_winsorized = 0L,
            .log_offset = 0,
            .analysis_data = NULL,
            .comparison_results = NULL,
            .effect_size_summary = list(n = 0L, n_ci = 0L),
            .change_summary = NULL,
            .analysis_notes = NULL,

            .sourcifyOption = function(option) {
                if (!option$name %in% names(formals(advancedraincloud))) {
                    return("")
                }
                value <- option$value
                if (is.list(value) || length(value) > 1L) {
                    return("")
                }
                if (is.character(value) && length(value) == 1L && !is.na(value) && !identical(value, option$default)) {
                    return(paste0(option$name, " = ", encodeString(value, quote = '"')))
                }
                super$.sourcifyOption(option)
            },

            # Decode jamovi labelled factors (preserving attr(x, "values") when present)
            # and numeric-spelled R factors ("0", "10", "20") without collapsing to 1..K rank codes.
            .to_numeric_safe = function(x) {
                if (!is.null(attr(x, "values", exact = TRUE))) {
                    return(suppressWarnings(as.numeric(jmvcore::toNumeric(x))))
                }
                if (is.factor(x)) {
                    num_char <- suppressWarnings(as.numeric(as.character(x)))
                    if (any(!is.na(num_char)) || all(is.na(x))) {
                        return(num_char)
                    }
                    return(suppressWarnings(as.numeric(x)))
                }
                suppressWarnings(as.numeric(x))
            },

            # Constants for maintainability
            .constants = list(
                OUTLIER_PERCENTILES = list(lower = 0.05, upper = 0.95),
                IQR_MULTIPLIER = 1.5,
                CONFIDENCE_LEVEL = 0.95,
                MAX_GROUPS_FOR_PAIRWISE = 10,
                MAX_GROUPS_FOR_DISPLAY = 20,
                PROGRESS_REPORT_INTERVAL = 20
            ),

            # Validation helper functions
            .validate_numeric_range = function(value, name, min, max) {
                if (!is.null(value)) {
                    if (!is.numeric(value) || length(value) != 1L || !is.finite(value) || value < min || value > max) {
                        jmvcore::reject(.fmt(
                            .("{name} must be a numeric value between {min} and {max}."),
                            name = name, min = min, max = max), code = "")
                    }
                }
            },
            .validate_numeric_positive = function(value, name) {
                if (!is.null(value)) {
                    if (!is.numeric(value) || length(value) != 1L || !is.finite(value) || value <= 0) {
                        jmvcore::reject(.fmt(
                            .("{name} must be a positive numeric value."), name = name),
                            code = "")
                    }
                }
            },
            .validate_numeric_type = function(value, name) {
                if (!is.null(value) && (!is.numeric(value) || length(value) != 1L || !is.finite(value))) {
                    jmvcore::reject(.fmt(
                        .("{name} must be a numeric value."), name = name), code = "")
                }
            },

            # Validate all option values. Called from .run() (NOT .init()) so that
            # jmvcore::reject() errors actually surface to the user instead of being
            # swallowed by an init-time error handler.
            .validate_options = function() {
                y_var <- self$options$y_var
                x_var <- self$options$x_var
                fill_var <- self$options$fill_var
                id_var <- self$options$id_var

                role_vars <- Filter(function(v) !is.null(v) && nzchar(v), list(x_var, fill_var, id_var))
                if (!is.null(y_var) && nzchar(y_var) && y_var %in% unlist(role_vars)) {
                    jmvcore::reject(
                        .("The Y-axis outcome variable must be distinct from the grouping, fill, and longitudinal ID variables."),
                        code = ""
                    )
                }
                if (!is.null(id_var) && nzchar(id_var) && !is.null(x_var) && identical(id_var, x_var)) {
                    jmvcore::reject(
                        .("The longitudinal ID variable must be distinct from the X-axis grouping variable."),
                        code = ""
                    )
                }

                private$.validate_numeric_range(self$options$point_alpha, .("Point transparency"), 0, 1)
                private$.validate_numeric_range(self$options$violin_alpha, .("Violin transparency"), 0, 1)
                private$.validate_numeric_range(self$options$point_size, .("Point size"), 0.1, 10)
                private$.validate_numeric_range(self$options$boxplot_width, .("Boxplot width"), 0.01, 1)

                # Validate jitter seed is a 32-bit signed integer
                private$.validate_numeric_type(self$options$jitter_seed, .("Jitter seed"))
                jseed_val <- self$options$jitter_seed
                if (!is.finite(jseed_val) || jseed_val < -2147483647 || jseed_val > 2147483647 || jseed_val != floor(jseed_val)) {
                    jmvcore::reject(.("Jitter seed must be an integer between -2147483647 and 2147483647."))
                }

                # Validate responder threshold only when change scores are enabled
                if (self$options$show_change_scores) {
                    private$.validate_numeric_range(self$options$responder_threshold, .("Responder threshold"), -100, 100)
                }

                # Validate CV bands only when enabled
                if (self$options$show_cv_bands) {
                    private$.validate_numeric_range(self$options$cv_band_1, .("First band (percent of mean)"), 1, 50)
                    private$.validate_numeric_range(self$options$cv_band_2, .("Second band (percent of mean)"), 1, 50)
                }

                # Validate numeric types
                private$.validate_numeric_type(self$options$clinical_cutoff, .("Clinical cutoff"))
                private$.validate_numeric_type(self$options$reference_range_min, .("Reference range minimum"))
                private$.validate_numeric_type(self$options$reference_range_max, .("Reference range maximum"))

                # Validate positive values only when relevant options are enabled
                # release review 2026-12-06 [LOW]: MCID ticked before a value is typed (default 0) skips
                # only the band (the plot guard already needs a non-zero value) instead of rejecting the run
                if (self$options$show_mcid) {
                    if (identical(as.numeric(self$options$mcid_value), 0)) {
                        private$.addAnalysisNote(.("The MCID band was not drawn because the MCID value is 0. Enter a positive MCID value to show it."))
                    } else {
                        private$.validate_numeric_positive(self$options$mcid_value, .("MCID value"))
                    }
                }

                # Validate reference range logic only when show_reference_range is enabled
                if (isTRUE(self$options$show_reference_range) &&
                    !is.null(self$options$reference_range_min) && !is.null(self$options$reference_range_max)) {
                    if (is.numeric(self$options$reference_range_min) && is.numeric(self$options$reference_range_max)) {
                        # release review 2026-12-06 [LOW]: a range not yet typed (default 0-0) skips only the
                        # shading (the plot guard already requires min < max) instead of rejecting the run
                        if (self$options$reference_range_min >= self$options$reference_range_max) {
                            private$.addAnalysisNote(.("Reference range shading was not drawn because the minimum is not less than the maximum. Enter the reference range minimum and maximum to show it."))
                        }
                    }
                }

                # Reject negative clinical thresholds when log(y + 0.01) transformation is active
                if (isTRUE(self$options$log_transform)) {
                    if (isTRUE(self$options$show_clinical_cutoff) &&
                        is.numeric(self$options$clinical_cutoff) &&
                        !is.na(self$options$clinical_cutoff) &&
                        self$options$clinical_cutoff < 0) {
                        jmvcore::reject(.("Clinical cutoff must be non-negative when log transformation is enabled."), code = "")
                    }
                    if (isTRUE(self$options$show_reference_range) &&
                        is.numeric(self$options$reference_range_min) &&
                        !is.na(self$options$reference_range_min) &&
                        self$options$reference_range_min < 0) {
                        jmvcore::reject(.("Reference range minimum must be non-negative when log transformation is enabled."), code = "")
                    }
                }
            },

            # Analysis-note accumulator: operationally important, data-driven conditions
            # detected during .run() are surfaced in an always-visible Html output so they
            # persist in saved results (base warning()/message() do not).
            .addAnalysisNote = function(msg, type = "WARNING") {
                if (is.null(msg)) return(invisible(NULL))
                private$.analysis_notes <- c(private$.analysis_notes,
                    list(list(type = type, content = msg)))
            },
            .zeroLogCutoffNote = function(log_offset) {
                if (isTRUE(self$options$show_clinical_cutoff) && isTRUE(self$options$log_transform) &&
                    isTRUE(self$options$clinical_cutoff == 0) && log_offset == 0) {
                    return(.("A cutoff of 0 has no finite position on the log scale, so the clinical cutoff line was omitted. Use the original scale to display this cutoff."))
                }
                NULL
            },
            # release 1.2.1 (2026-12-21) [MEDIUM]: ggrain's flanking layouts are built for two X
            #   groups (f1x1) or a 2 x 2 design (f, f2x2: two X groups split by a two-level Fill).
            #   With any other design geom_rain only warns and draws violins, boxes and points on
            #   inconsistent sides. Use the left layout instead; .run() says so in a notice.
            .effectiveRainSide = function(data) {
                rs <- self$options$rain_side
                if (!rs %in% c("f", "f1x1", "f2x2")) return(rs)
                x_var <- self$options$x_var
                fill_var <- self$options$fill_var
                n_x <- length(levels(droplevels(as.factor(data[[x_var]]))))
                has_fill <- !is.null(fill_var) && nzchar(fill_var) && !identical(fill_var, x_var) &&
                    fill_var %in% names(data)
                n_fill <- if (has_fill) length(levels(droplevels(as.factor(data[[fill_var]])))) else NA_integer_
                ok <- n_x == 2L && (identical(rs, "f1x1") || (!is.na(n_fill) && n_fill == 2L))
                if (ok) rs else "l"
            },
            # The statistics panels compare Fill levels pooled across X when a Fill
            # variable is set; the plot is drawn by X, so say which grouping was tested.
            .poolingNote = function(x_var, group_var) {
                if (identical(group_var, x_var)) return("")
                paste0("<p style='font-size: 12px; margin: 0 0 10px 0;'><em>",
                    htmltools::htmlEscape(.fmt(
                        .("Groups compared: levels of '{fill}', pooled across all levels of '{x}'. Each observation is treated as an independent unit; if '{x}' is a repeated visit of the same subjects, select the Longitudinal ID (the tests are then withheld) or analyse one visit at a time."),
                        fill = group_var, x = x_var)),
                    "</em></p>")
            },
            .appendPlotNote = function(plot, note) {
                current <- plot$labels$caption
                caption <- if (is.null(current) || !nzchar(current)) {
                    note
                } else {
                    paste(current, note, sep = "\n")
                }
                plot + ggplot2::labs(caption = caption)
            },
            # Emit analysis notes via shared native jmvcore::Notice helper
            .renderAnalysisNotes = function() {
                .renderNativeNotices(self, private$.analysis_notes, default_type = "WARNING")
            },

            # The categories of a factor, used or not. Text has none before the run.
            .groupLevels = function(var) {
                lv <- if (length(var) == 1L && nzchar(var)) levels(self$data[[var]])
                lv[!is.na(lv)]
            },
            # Group pairs of the effect size table. Glass's delta has a row for each reference group.
            .effectPairs = function(groups, type = self$options$effect_size_type) {
                ab <- utils::combn(groups, 2L)
                pairs <- data.frame(a = ab[1, ], b = ab[2, ], ref = "",
                    label = vapply(seq_len(ncol(ab)), function(i)
                        .pasteT(.("{first} vs {second}"), first = ab[1, i], second = ab[2, i]), character(1)),
                    stringsAsFactors = FALSE)
                if (identical(type, "glass_delta")) {
                    pairs <- pairs[rep(seq_len(nrow(pairs)), each = 2L), ]
                    pairs$ref <- ifelse(seq_len(nrow(pairs)) %% 2L == 1L, pairs$a, pairs$b)
                    pairs$label <- vapply(seq_len(nrow(pairs)), function(i)
                        .pasteT(.("{comparison} (ref: {group} SD)"), comparison = pairs$label[i], group = pairs$ref[i]), character(1))
                }
                pairs
            },

            # Row structures that exist before computation. A text grouping variable has no categories
            # before the run, so its group and effect rows are added there.
            # rows-in-run: summaryTable the categories of a text variable are found in the data
            # rows-in-run: effectSizeTable the same, and above 10 groups which ones are compared
            .fixedNativeRows = function() {
                rows <- list(
                    comparisonTable = list(test = list(method = "", statistic = "",
                        df = "", p_value = "", result = "")),
                    # module audit 2026-12-07 [LOW]: placeholder counts are "" (blank); NA_integer_
                    #   travelled as MISSING and showed "." when change analysis could not run.
                    changeSummaryTable = list(change = list(n = "", mean = "",
                        median = "", sd = "")),
                    responseTable = list(
                        responders = list(category = .("Responders"), n = "",
                            denominator = "", percent = ""),
                        increased = list(category = .("Increased from baseline"), n = "",
                            denominator = "", percent = ""),
                        decreased = list(category = .("Decreased from baseline"), n = "",
                            denominator = "", percent = ""),
                        stable = list(category = .("Stable"), n = "",
                            denominator = "", percent = "")))
                if (!is.null(private$.armVar())) {
                    for (name in c("changeSummaryTable", "responseTable"))
                        rows[[name]] <- lapply(rows[[name]], function(r) c(list(arm = .("All")), r))
                    arms <- private$.groupLevels(private$.armVar())
                    if (length(arms) > 40L) arms <- character()
                    for (name in c("changeSummaryTable", "responseTable")) for (arm in arms) {
                        arm_rows <- lapply(rows[[name]][seq_len(if (name == "responseTable") 4L else 1L)],
                                           utils::modifyList, list(arm = .safeCellText(arm)))
                        rows[[name]] <- c(rows[[name]],
                                          stats::setNames(arm_rows, paste0(names(arm_rows), ":", arm)))
                    }
                }
                group_var <- self$options$fill_var
                if (is.null(group_var) || !nzchar(group_var)) group_var <- self$options$x_var
                groups <- private$.groupLevels(group_var)
                if (is.null(self$options$y_var) || is.null(self$options$x_var)) groups <- character()
                numbered <- function(rows) stats::setNames(rows, seq_along(rows))
                if (length(groups) >= 1L && length(groups) <= 200L)
                    rows$summaryTable <- numbered(lapply(groups, function(g) list(group = .safeCellText(g),
                        n = "", mean = "", median = "", sd = "", min = "", max = "")))
                if (length(groups) >= 2L && length(groups) <= private$.constants$MAX_GROUPS_FOR_PAIRWISE)
                    rows$effectSizeTable <- numbered(lapply(private$.effectPairs(groups)$label, function(x) list(
                        comparison = .safeCellText(x), effect_size = "", ci_lower = "", ci_upper = "",
                        interpretation = "")))
                rows
            },
            # release review 2026-12-06 [MEDIUM]: the change-score and response tables pooled every
            #   arm into one row while the plot was split by arm (pooled -6.46; arm A -13.28, arm B
            #   +0.36). With a split variable that is not the time variable, the tables carry an arm
            #   column, the pooled rows are labelled "All" and each arm gets its own rows.
            .armVar = function() {
                v <- self$options$fill_var
                if (is.null(v) || !nzchar(v) || identical(v, self$options$x_var) ||
                    identical(v, self$options$id_var)) return(NULL)
                v
            },
            .initNativeTables = function() {
                arm_var <- private$.armVar()
                if (!is.null(arm_var)) {
                    for (name in c("changeSummaryTable", "responseTable")) {
                        table <- self$results[[name]]
                        if (!"arm" %in% names(table$columns))
                            # module audit 2026-12-07 [LOW]: titles/cells are parsed as HTML ("<LOD" blank)
                            table$addColumn(name = "arm", title = .safeCellText(arm_var), type = "text",
                                            index = 1, combineBelow = TRUE)
                    }
                }
                fixed <- private$.fixedNativeRows()
                for (name in names(fixed)) {
                    table <- self$results[[name]]
                    if (table$rowCount == 0L) {
                        for (key in names(fixed[[name]]))
                            table$addRow(rowKey = key, values = fixed[[name]][[key]])
                    }
                }
                table <- self$results$missingDataTable
                variables <- unique(c(self$options$y_var, self$options$x_var,
                    self$options$fill_var, self$options$id_var, self$options$cov_var))
                variables <- unname(variables[!is.na(variables) & nzchar(variables)])
                if (!identical(unname(as.character(unlist(table$rowKeys))), variables)) {
                    .deleteTableRows(table)
                    for (variable in variables)
                        table$addRow(rowKey = unname(variable), values = list(
                            variable = .safeCellText(variable), n = "", percent = ""))
                }
            },
            # Placeholder percent is "" (blank), not NA_real_ - jamovi prints a double NA as "NaN"; NA_integer_
            # travels as MISSING.
            .resetNativeTable = function(name, clear_notes = FALSE) {
                table <- self$results[[name]]
                if (clear_notes) for (key in names(table$notes)) table$setNote(key, NULL)
                fixed <- private$.fixedNativeRows()[[name]]
                if (!is.null(fixed)) {
                    if (!identical(unlist(table$rowKeys), names(fixed))) {
                        .deleteTableRows(table)
                        for (key in names(fixed)) table$addRow(rowKey = key, values = fixed[[key]])
                    } else {
                        for (key in names(fixed)) table$setRow(rowKey = key, values = fixed[[key]])
                    }
                } else if (name == "missingDataTable") {
                    # Clear every existing row, including a variable just deselected.
                    for (variable in table$rowKeys)
                        table$setRow(rowKey = unname(variable), values = list(
                            variable = .safeCellText(variable), n = "", percent = ""))
                } else if (table$rowCount > 0L) {
                    .deleteTableRows(table)
                }
            },
            # A statistic that is not computed (all values identical, repeated IDs, fewer than two groups) is a
            # blank cell (""), here and in the placeholder rows above - a double NA prints "NaN" in jamovi.
            # module audit 2026-12-07 [LOW]: logical NA (Wilcoxon df, non-estimable effect sizes) and
            #   integer NA rendered "." because only doubles were blanked; blank every non-character NA.
            # `keys` name the laid-out rows. With `absent`, the laid-out rows that got no values keep
            # blank cells and this footnote on their first column.
            .writeNativeRows = function(name, rows, keys = NULL, absent = NULL) {
                rows <- lapply(rows, function(r) lapply(r, function(v)
                    if (length(v) == 1L && !is.character(v) && is.atomic(v) && is.na(v)) "" else v))
                private$.resetNativeTable(name)
                table <- self$results[[name]]
                fixed <- name %in% c(names(private$.fixedNativeRows()), "missingDataTable")
                for (i in seq_along(rows)) {
                    key <- if (is.null(keys)) i else unname(keys[[i]])
                    if (fixed) table$setRow(rowKey = key, values = rows[[i]])
                    else table$addRow(rowKey = key, values = rows[[i]])
                }
                if (fixed && !is.null(absent)) private$.footnoteRows(name, keys, absent)
            },
            .footnoteRows = function(name, filled, note) {
                table <- self$results[[name]]
                for (key in setdiff(unlist(table$rowKeys), filled))
                    table$addFootnote(rowKey = key, col = names(table$columns)[1L], note = .safeNoteText(note))
            },
            # An arm keeps its blank rows when nobody in it has a change score, or when the arm variable
            # changes within subjects (`shown`, the arms with values, is then NULL).
            .footnoteArms = function(arm_var, shown) {
                absent <- if (is.null(shown)) sprintf(
                    .("Change scores are not split by '%s': it changes within subjects, so it is not an arm."), arm_var)
                    else .("This group has no usable values.")
                # rows-in-run: changeSummaryTable the arms of a text variable are found in the data
                # rows-in-run: responseTable the arms of a text variable are found in the data
                for (name in c("changeSummaryTable", "responseTable")) {
                    overall <- names(private$.fixedNativeRows()[[name]])
                    overall <- overall[!grepl(":", overall, fixed = TRUE)]
                    private$.footnoteRows(name, c(overall, outer(overall, shown, paste, sep = ":")), absent)
                }
            },

            # Checkpoint wrapper (silent to keep jamovi engine stdout clean)
            .checkpoint_with_progress = function(message = "", current = 0, total = 1, flush = TRUE) {
                private$.checkpoint(flush = flush)
            },
            .init = function() {
                private$.initNativeTables()
                # Option validation is performed in .run() via private$.validate_options()
                # so that jmvcore::reject() errors surface to the user. Performing it here
                # (inside a swallowing tryCatch) would silently discard those errors.
            },
            .resetRunState = function() {
                # Reset per-run private state and accumulated analysis notes at the top of
                # every run so stale caches never survive early returns or option edits.
                private$.analysis_notes <- list()
                private$.analysis_data <- NULL
                private$.comparison_results <- NULL
                private$.effect_size_summary <- list(n = 0L, n_ci = 0L)
                private$.change_summary <- NULL
                private$.n_nonfinite <- 0L
                private$.n_missing_excluded <- 0L
                private$.n_outliers_removed <- 0L
                private$.n_outliers_winsorized <- 0L
                private$.log_offset <- 0
            },
            # Blank every result before this run writes; called only once nothing can be refused any more.
            .clearResults = function() {
                # The desktop client can skip empty strings. Send explicit blank markup.
                for (name in c("todo", "statistics", "comparisons", "interpretation",
                               "effect_sizes", "change_analysis", "clinical_report", "methods_text"))
                    self$results[[name]]$setContent("<div></div>")
                self$results$plot$setState(NULL)
                private$.initNativeTables()
                for (name in c("summaryTable", "comparisonTable", "effectSizeTable",
                               "changeSummaryTable", "responseTable", "missingDataTable"))
                    private$.resetNativeTable(name, clear_notes = TRUE)
                .renderNativeNotices(self, NULL)
            },
            .welcomeHtml = function() {
                paste0(
                    "<div style='background-color: rgba(33, 152, 239, 0.13); padding: 20px; border-radius: 8px; margin: 20px 0; color: inherit;'>",
                    "<h3 style='color: #1976d2; margin-top: 0;'> ", .("Welcome to Advanced Raincloud Plots!"), "</h3>",
                    "<p><strong>", .("Enhanced distribution visualization with longitudinal connections"), "</strong> ", .("using ggrain"), "</p>",
                    "<p>", .("Complements the existing Raincloud Plot module with advanced features and customization"), "</p>",
                    "<h4 style='color: #1976d2;'>", .("Required Variables:"), "</h4>",
                    "<ol>",
                    "<li><strong>", .("Y-Axis Variable:"), "</strong> ", .("Continuous variable for distribution analysis"), "</li>",
                    "<li><strong>", .("X-Axis Variable:"), "</strong> ", .("Grouping variable for categories"), "</li>",
                    "</ol>",
                    "<h4 style='color: #1976d2;'>", .("Advanced Features:"), "</h4>",
                    "<ul>",
                    "<li><strong>", .("Longitudinal Connections:"), "</strong> ", .("Connect repeated observations with ID variable"), "</li>",
                    "<li><strong>", .("Likert Scale Support:"), "</strong> ", .("Specialized handling for ordinal survey data"), "</li>",
                    "<li><strong>", .("Flexible Positioning:"), "</strong> ", .("Left, right, or flanking raincloud placement"), "</li>",
                    "<li><strong>", .("Covariate Mapping:"), "</strong> ", .("Remap point colors based on additional variables"), "</li>",
                    "<li><strong>", .("Enhanced Customization:"), "</strong> ", .("Advanced styling and appearance options"), "</li>",
                    "</ul>",
                    "<h4 style='color: #1976d2;'>", .("Perfect For:"), "</h4>",
                    "<ul>",
                    "<li><strong>", .("Longitudinal Studies:"), "</strong> ", .("Repeated measures with connected observations"), "</li>",
                    "<li><strong>", .("Survey Analysis:"), "</strong> ", .("Likert scales and ordinal response data"), "</li>",
                    "<li><strong>", .("Clinical Trials:"), "</strong> ", .("Before/after treatment comparisons with connections"), "</li>",
                    "<li><strong>", .("Complex Distributions:"), "</strong> ", .("Multi-group comparisons with covariates"), "</li>",
                    "<li><strong>", .("Publication Graphics:"), "</strong> ", .("Highly customizable professional plots"), "</li>",
                    "</ul>",
                    "<h4 style='color: #1976d2;'>", .("Comparison with Standard Raincloud Plot:"), "</h4>",
                    "<ul>",
                    "<li><strong>", .("Standard Raincloud (ggdist):"), "</strong> ", .("Basic distribution visualization"), "</li>",
                    "<li><strong>", .("Advanced Raincloud (ggrain):"), "</strong> ", .("Longitudinal connections + Likert support"), "</li>",
                    "<li><strong>", .("Use Advanced for:"), "</strong> ", .("Repeated measures, survey data, complex connections"), "</li>",
                    "<li><strong>", .("Use Standard for:"), "</strong> ", .("Simple distribution comparisons"), "</li>",
                    "</ul>",
                    "<p style='font-size: 12px; color: #555; margin-top: 20px;'>",
                    "<em>", .("Advanced raincloud plots for complex research designs and longitudinal data analysis"), "</em>",
                    "</p></div>"
                )
            },
            .runChangeAnalysis = function(prep) {
                y_var <- self$options$y_var
                x_var <- self$options$x_var
                id_var <- self$options$id_var

                if (is.null(id_var) || id_var == "") {
                    private$.addAnalysisNote(.("Please provide an ID variable to compute change scores."))
                } else {
                    # Change scores use the complete-case cohort on the original scale,
                    # before the log transform and outlier handling (release 1.2.1).
                    change_source <- prep$change_source
                    if (all(c(y_var, x_var, id_var) %in% names(change_source))) {
                        change_data <- change_source[, unique(c(y_var, x_var, id_var,
                            intersect(private$.armVar(), names(change_source)))), drop = FALSE]
                    } else {
                        change_data <- as.data.frame(prep$source_data[c(y_var, x_var, id_var)], stringsAsFactors = FALSE)
                        change_data[[y_var]] <- private$.to_numeric_safe(prep$source_data[[y_var]])
                        if (is.character(change_data[[x_var]])) {
                            cx_vals <- change_data[[x_var]]
                            change_data[[x_var]] <- factor(cx_vals, levels = unique(cx_vals[!is.na(cx_vals)]))
                        } else {
                            change_data[[x_var]] <- droplevels(as.factor(change_data[[x_var]]))
                        }
                        change_data[[id_var]] <- as.factor(change_data[[id_var]])
                    }
                    change_res <- private$.generate_change_analysis(
                        change_data, y_var, x_var, id_var,
                        self$options$baseline_group, self$options$responder_threshold,
                        arm_var = private$.armVar()
                    )
                    private$.change_summary <- change_res$summary
                    self$results$change_analysis$setContent(change_res$html)
                }
            },
            # Notes on longitudinal connections and custom labels that the design cannot honour.
            .noteUnusedSettings = function(analysis_data) {
                x_var <- self$options$x_var
                fill_var <- self$options$fill_var
                id_var <- self$options$id_var
                x_levels <- levels(analysis_data[[x_var]])

                if (self$options$show_longitudinal && !is.null(id_var) && id_var != "" &&
                    id_var %in% names(analysis_data)) {
                    id_counts <- table(analysis_data[[id_var]])
                    repeated_ids <- sum(id_counts > 1)
                    if (repeated_ids == 0) {
                        private$.addAnalysisNote(.("Longitudinal connections were requested but no subject has repeated observations, so no connections were drawn."))
                    } else if (repeated_ids < 3) {
                        private$.addAnalysisNote(sprintf(
                            .("Only %d subject(s) have repeated observations, so the longitudinal connections shown may not be meaningful."),
                            repeated_ids))
                    }
                    n_timepoints <- length(x_levels)
                    incomplete_ids <- sum(id_counts < n_timepoints)
                    if (incomplete_ids > 0 && repeated_ids > 0) {
                        private$.addAnalysisNote(sprintf(
                            .("%d subject(s) have missing intermediate or follow-up time points and are partially connected or unconnected without imputation."),
                            incomplete_ids))
                    }
                }

                if (!is.null(self$options$trial_arms) && self$options$trial_arms != "") {
                    arm_labels <- trimws(strsplit(self$options$trial_arms, ",")[[1]])
                    arm_target_levels <- if (!is.null(fill_var) && fill_var != "" && fill_var %in% names(analysis_data))
                        levels(analysis_data[[fill_var]])
                    else x_levels
                    if (length(arm_labels) != length(arm_target_levels)) {
                        private$.addAnalysisNote(.fmt(
                            .("Treatment arm labels were ignored: {nLabels} label(s) were provided for {nGroups} group(s). Provide one comma-separated label per group."),
                            nLabels = length(arm_labels),
                            nGroups = length(arm_target_levels)))
                    }
                }

                if (!is.null(self$options$time_labels) && self$options$time_labels != "") {
                    time_labels <- trimws(strsplit(self$options$time_labels, ",")[[1]])
                    if (length(time_labels) != length(x_levels)) {
                        private$.addAnalysisNote(.fmt(
                            .("Time point labels were ignored: {nLabels} label(s) were provided for {nPoints} time point(s). Provide one comma-separated label per time point."),
                            nLabels = length(time_labels),
                            nPoints = length(x_levels)))
                    }
                }
            },
            # Notes on the size of the data set, the declared population and small groups.
            .noteSampleCautions = function(analysis_data, n_supplied) {
                x_var <- self$options$x_var
                fill_var <- self$options$fill_var

                # Large dataset jitter points performance advisory
                if (nrow(analysis_data) > 20000) {
                    private$.addAnalysisNote(sprintf(
                        .("The dataset contains %d observations. Rendering individual raw jitter points with transparency may increase render times; consider disabling data points or using boxplot/violin mode for faster display."),
                        nrow(analysis_data)))
                }

                # Population declaration advisory and ITT complete-case disclosure
                if (identical(self$options$population_type, "itt") &&
                    !is.null(private$.n_missing_excluded) && private$.n_missing_excluded > 0) {
                    private$.addAnalysisNote(sprintf(
                        .("%d of %d supplied row(s) (%.1f%%) were excluded due to missing or non-finite values. Because Intention-to-Treat retains all randomized participants, these results represent a complete-case analysis rather than strict ITT unless missing outcomes are accounted for separately."),
                        private$.n_missing_excluded, n_supplied,
                        100 * private$.n_missing_excluded / n_supplied
                    ))
                } else if (!is.null(self$options$population_type) && self$options$population_type != "itt" &&
                    self$options$population_type != "all") {
                    pop_decl <- private$.populationLabel(self$options$population_type)
                    private$.addAnalysisNote(sprintf(
                        .("Population is declared as '%s'. This setting applies an analytical label to the study report; adherence and protocol deviations are assumed as specified by the investigator."),
                        pop_decl), type = "INFO")
                }

                # Small-sample non-parametric rank-test and asymptotic CI guard
                if ((isTRUE(self$options$show_comparisons) || isTRUE(self$options$show_effect_size)) &&
                    !private$.hasRepeatedSubjects(analysis_data)) {
                    inf_group_var <- if (!is.null(fill_var) && fill_var != "" && fill_var %in% names(analysis_data)) {
                        fill_var
                    } else {
                        x_var
                    }
                    inf_counts <- table(droplevels(as.factor(analysis_data[[inf_group_var]])))
                    if (length(inf_counts) >= 2 && min(inf_counts) < 5) {
                        min_n <- as.integer(min(inf_counts))
                        if (length(inf_counts) == 2 && max(inf_counts) <= 3) {
                            private$.addAnalysisNote(sprintf(
                                .("Small group sample size detected (minimum group n = %d; both groups have n <= 3). Two-sided Wilcoxon rank-sum exact p-values cannot fall below 0.10 at these sample sizes, and large-sample normal (z) effect-size confidence intervals can substantially undercover."),
                                min_n
                            ))
                        } else {
                            private$.addAnalysisNote(sprintf(
                                .("Small group sample size detected (minimum group n = %d < 5). Non-parametric rank tests have discrete, low-power p-value distributions and large-sample normal (z) effect-size confidence intervals may be overly narrow."),
                                min_n
                            ))
                        }
                    }
                }
            },
            # Notes on what the figure draws differently from the request (bands, crowded groups,
            # skipped raincloud layer) and on rows lost to the covariate.
            .notePlotCautions = function(analysis_data, dataset) {
                y_var <- self$options$y_var
                x_var <- self$options$x_var
                fill_var <- self$options$fill_var
                cov_var <- self$options$cov_var
                x_levels <- levels(analysis_data[[x_var]])

                if (isTRUE(self$options$show_cv_bands) && isTRUE(self$options$log_transform)) {
                    private$.addAnalysisNote(.("Tolerance bands use the back-transformed group mean. Any offset for zeros is removed before applying each percentage in the original units. A zero center gives a band of zero width."), type = "INFO")
                } else if (isTRUE(self$options$show_cv_bands)) {
                    cv_means <- tapply(analysis_data[[y_var]], analysis_data[[x_var]], mean, na.rm = TRUE)
                    if (any(!is.na(cv_means) & cv_means <= 0)) {
                        private$.addAnalysisNote(.("Relative tolerance bands (percent of mean) assume a strictly positive ratio-scale variable (group mean > 0). One or more groups have a non-positive mean, so bands of a percentage of |mean| are not meaningful there."))
                    }
                }

                # Plot-time fallbacks that make the figure differ from what was requested.
                # .plot() cannot write to a results element, so the cheap, data-only
                # conditions are re-detected here and disclosed as notes; the matching
                # warning() calls in .plot() remain as console-only diagnostics.
                n_groups <- length(x_levels)
                if (n_groups > private$.constants$MAX_GROUPS_FOR_DISPLAY) {
                    private$.addAnalysisNote(sprintf(
                        .("'%s' has %d groups, which may crowd the plot and make it hard to read. Consider collapsing categories."),
                        x_var, n_groups))
                }

                n_fill_levels <- if (!is.null(fill_var) && fill_var != "" &&
                                     fill_var %in% names(analysis_data))
                    length(unique(analysis_data[[fill_var]])) else 0L
                if (n_groups > 15 || n_fill_levels > 5) {
                    private$.addAnalysisNote(sprintf(
                        .("This analysis has %d group(s) and %d fill level(s). The raincloud (ggrain) layer is skipped above 15 groups or 5 fill levels to keep the plot readable, in which case standard violin, boxplot and point layers are drawn instead."),
                        n_groups, n_fill_levels))
                }

                if (!is.null(cov_var) && cov_var != "" && cov_var %in% names(dataset)) {
                    # Only rows that would otherwise have been kept: a row missing y or x
                    # is dropped regardless, and blaming the covariate for it overstates
                    # the covariate's cost.
                    other_vars <- Filter(function(v) !is.null(v) && v != "" && v %in% names(dataset),
                                         list(y_var, x_var))
                    kept_otherwise <- if (length(other_vars) > 0)
                        stats::complete.cases(dataset[, unlist(other_vars), drop = FALSE])
                    else rep(TRUE, nrow(dataset))
                    n_cov_missing <- sum(is.na(dataset[[cov_var]]) & kept_otherwise)
                    if (n_cov_missing > 0) {
                        private$.addAnalysisNote(sprintf(
                            .("%d row(s) were excluded because the covariate '%s' was missing; those observations do not appear in the plot or in the statistics."),
                            n_cov_missing, cov_var))
                    }
                }
            },
            # .run() only checks the input, then calls one helper per step; every reject() stays above
            # .clearResults(), the first write.
            .run = function() {
                private$.resetRunState()

                # Get data and variables
                y_var <- self$options$y_var
                x_var <- self$options$x_var
                fill_var <- self$options$fill_var
                id_var <- self$options$id_var

                configured <- length(y_var) && length(x_var) && y_var != "" && x_var != ""
                prep <- NULL
                # Every reject() comes before the first write, so a refused run leaves the previous results for
                # jamovi to grey.
                if (configured) {
                    # Validate option values (rejects surface to the user here, not in .init())
                    private$.validate_options()

                    # Validate dataset
                    if (nrow(self$data) == 0) {
                        jmvcore::reject(.("Error: The provided dataset contains no complete rows. Please check your data and try again."))
                    }

                    if (requireNamespace("ggrain", quietly = TRUE)) {
                        if (self$options$show_longitudinal && (is.null(id_var) || id_var == "")) {
                            private$.addAnalysisNote(.("Longitudinal connections were requested but no ID variable is set; connections were not drawn. Select a Longitudinal ID variable to enable them."))
                        }
                        prep <- private$.prepare_analysis_data(emit_notes = TRUE)
                    }
                }

                private$.clearResults()

                # Check if required variables have been selected
                if (!configured) {
                    self$results$todo$setContent(private$.welcomeHtml())
                    return()
                }

                # prep is NULL only without ggrain. Surface hard-dependency error via native jmvcore::Notice
                # so it is always visible regardless of optional panel toggles.
                if (is.null(prep)) {
                    .renderNativeNotices(self, list(list(
                        type = "ERROR",
                        title = .("ggrain Package Required"),
                        content = .("The ggrain package is required for advanced raincloud plot functionality. Install it using install.packages('ggrain') or use the standard Raincloud Plot analysis.")
                    )))
                    return()
                }

                dataset <- prep$source_data
                analysis_data <- prep$data
                analysis_vars <- prep$analysis_vars

                if (!identical(private$.effectiveRainSide(analysis_data), self$options$rain_side)) {
                    private$.addAnalysisNote(.("The flanking raincloud layouts need exactly two X-axis groups ('Flanking 1x1'), or two X-axis groups split by a Fill variable with exactly two levels ('Flanking' and 'Flanking 2x2'). This design does not match, so the left raincloud layout was drawn instead."))
                }

                # Generate summary statistics and/or missing data report if requested
                if (self$options$show_statistics || self$options$show_missing_info) {
                    private$.checkpoint() # Before statistics generation
                    stats_html <- if (self$options$show_statistics) {
                        private$.generate_statistics(analysis_data, y_var, x_var, fill_var)
                    } else {
                        ""
                    }

                    # Add missing data information if requested
                    if (self$options$show_missing_info) {
                        missing_info_html <- private$.generate_missing_data_info(dataset, analysis_data, analysis_vars)
                        stats_html <- paste0(stats_html, missing_info_html)
                    }

                    self$results$statistics$setContent(stats_html)
                }

                # Generate group comparisons if requested
                if (self$options$show_comparisons) {
                    private$.checkpoint() # Before comparison tests
                    comparison_res <- private$.generate_comparisons(analysis_data, y_var, x_var, fill_var)
                    private$.comparison_results <- comparison_res$stats
                    self$results$comparisons$setContent(comparison_res$html)
                } else {
                    private$.comparison_results <- NULL
                }

                # Generate interpretation guide
                if (self$options$show_interpretation) {
                    interpretation_html <- private$.generate_interpretation_guide(analysis_data, y_var, x_var, id_var)
                    self$results$interpretation$setContent(interpretation_html)
                }

                # Generate effect size analysis if requested
                if (self$options$show_effect_size) {
                    private$.checkpoint() # Before effect size calculations
                    effect_size_html <- private$.generate_effect_sizes(analysis_data, y_var, x_var, self$options$effect_size_type, fill_var)
                    self$results$effect_sizes$setContent(effect_size_html)
                }

                # Generate change analysis if requested
                if (self$options$show_change_scores) {
                    private$.checkpoint() # Before change score analysis
                    private$.runChangeAnalysis(prep)
                } else {
                    private$.change_summary <- NULL
                }

                # Generate clinical report if requested
                if (self$options$generate_report) {
                    private$.checkpoint() # Before clinical report generation
                    report_html <- private$.generate_clinical_report(
                        analysis_data, y_var, x_var,
                        self$options$population_type, fill_var
                    )
                    self$results$clinical_report$setContent(report_html)
                }

                # Generate methods text if requested
                if (self$options$include_methods) {
                    methods_html <- private$.generate_methods_text(self$options, analysis_data)
                    self$results$methods_text$setContent(methods_html)
                }

                # Operationally important, data-driven notes, shown as native notices. They mirror
                # conditions met while plotting: a renderer cannot write to a results element.
                private$.noteUnusedSettings(analysis_data)
                private$.noteSampleCautions(analysis_data, n_supplied = nrow(dataset))
                private$.notePlotCautions(analysis_data, dataset)

                # Render accumulated notes (clears the output when there are none).
                private$.renderAnalysisNotes()

                # Store only readiness flag and small comparison
                # stats summary in image$state (no raw dataset rows); .plot() rebuilds from self$data under requiresData: true.
                tryCatch(
                    self$results$plot$setState(list(
                        ready = TRUE,
                        comparison = private$.comparison_results
                    )),
                    error = function(e) NULL
                )
            },
            .prepare_analysis_data = function(emit_notes = TRUE) {
                dataset <- self$data
                y_var <- self$options$y_var
                x_var <- self$options$x_var
                fill_var <- self$options$fill_var
                id_var <- self$options$id_var
                cov_var <- self$options$cov_var

                analysis_vars <- c(y_var, x_var)
                if (!is.null(fill_var) && fill_var != "") {
                    analysis_vars <- c(analysis_vars, fill_var)
                }
                id_needed <- !is.null(id_var) && id_var != "" &&
                    (isTRUE(self$options$show_longitudinal) || isTRUE(self$options$show_change_scores))
                if (id_needed) {
                    analysis_vars <- c(analysis_vars, id_var)
                }
                if (!is.null(cov_var) && cov_var != "") {
                    analysis_vars <- c(analysis_vars, cov_var)
                }
                analysis_vars <- unique(analysis_vars[!(is.na(analysis_vars) | analysis_vars == "")])

                # Retain a selected ID for missing-data counts and dependence checks even
                # when it is optional for the selected outputs.
                source_vars <- unique(c(analysis_vars, intersect(id_var, names(dataset))))
                source_data <- dataset[source_vars]
                for (variable in source_vars)
                    source_data[[variable]] <- .jjNormalizeFactorNA(source_data[[variable]])

                # Decode y_var before row subsetting so jamovi column attributes (e.g. "values"
                # on labelled ordinal/integer factors) survive intact.
                y_decoded_full <- private$.to_numeric_safe(source_data[[y_var]])
                analysis_data <- as.data.frame(source_data[analysis_vars], stringsAsFactors = FALSE)
                cc_mask <- stats::complete.cases(analysis_data)
                analysis_data <- analysis_data[cc_mask, , drop = FALSE]
                analysis_data[[y_var]] <- y_decoded_full[cc_mask]
                if (!is.null(id_var) && id_var %in% setdiff(source_vars, analysis_vars)) {
                    analysis_data[[id_var]] <- source_data[[id_var]][cc_mask]
                }

                if (nrow(analysis_data) == 0) {
                    jmvcore::reject(.("Error: No complete cases found for the selected variables."))
                }

                # complete.cases() above follows is.na(), which is TRUE for NaN
                # but FALSE for Inf, so an infinite value survives into every
                # mean, SD and axis range. Drop non-finite values and record how
                # many, so the count can be disclosed rather than vanish.
                n_before_finite <- nrow(analysis_data)
                analysis_data <- analysis_data[is.finite(analysis_data[[y_var]]), , drop = FALSE]
                n_nonfinite <- n_before_finite - nrow(analysis_data)
                n_missing_excluded <- nrow(dataset) - nrow(analysis_data)
                if (isTRUE(emit_notes)) {
                    private$.n_nonfinite <- n_nonfinite
                    private$.n_missing_excluded <- n_missing_excluded
                }
                if (nrow(analysis_data) == 0)
                    jmvcore::reject(.("No usable numeric values remain in the dependent variable after removing missing and non-finite entries."))
                if (isTRUE(emit_notes) && n_nonfinite > 0)
                    private$.addAnalysisNote(sprintf(
                        .("%d row(s) were excluded because '%s' held a non-finite value (Inf or -Inf), which usually means a division by zero or an out-of-range entry."),
                        n_nonfinite, y_var))

                if (isTRUE(emit_notes) && length(unique(analysis_data[[y_var]])) == 1L) {
                    zero_var_msg <- .("The Y-axis variable has zero variance (all analyzed values are identical); kernel density shapes and dispersion statistics are degenerate.")
                    private$.addAnalysisNote(zero_var_msg)
                }

                if (is.character(analysis_data[[x_var]])) {
                    x_vals <- analysis_data[[x_var]]
                    analysis_data[[x_var]] <- factor(x_vals, levels = unique(x_vals[!is.na(x_vals)]))
                } else {
                    analysis_data[[x_var]] <- droplevels(as.factor(analysis_data[[x_var]]))
                }

                if (!is.null(fill_var) && fill_var != "" && fill_var %in% names(analysis_data)) {
                    analysis_data[[fill_var]] <- droplevels(as.factor(analysis_data[[fill_var]]))
                }
                if (!is.null(id_var) && id_var != "" && id_var %in% names(analysis_data)) {
                    analysis_data[[id_var]] <- as.factor(analysis_data[[id_var]])
                }
                if (!is.null(cov_var) && cov_var != "" && cov_var %in% names(analysis_data)) {
                    if (!is.numeric(analysis_data[[cov_var]])) {
                        analysis_data[[cov_var]] <- droplevels(as.factor(analysis_data[[cov_var]]))
                    }
                }

                # release 1.2.1 (2026-12-21) [MEDIUM]: change scores and responder rates are
                #   computed from this complete-case cohort on the original scale, BEFORE the
                #   log transform and outlier handling. Pooled-visit Winsorizing clipped single
                #   visits (mean change -7.11 vs -8.64, responders 2 vs 3 of 20), and trimming
                #   broke baseline/follow-up pairs; both are display choices, not change rules.
                change_source <- analysis_data

                # Apply log transformation if requested. Use exact log(y) whenever all
                # values are strictly positive; add a 0.01 offset only when exact zeros exist.
                log_offset <- 0
                if (self$options$log_transform) {
                    if (any(analysis_data[[y_var]] < 0, na.rm = TRUE)) {
                        jmvcore::reject(.("Log transformation cannot be applied: the Y-axis variable contains negative values. Remove the log transform or use a variable with non-negative values."))
                    }
                    has_zeros <- any(analysis_data[[y_var]] == 0, na.rm = TRUE)
                    if (has_zeros) {
                        log_offset <- 0.01
                        if (isTRUE(emit_notes)) {
                            zero_msg <- .("Zero values were detected in the Y-axis variable; a 0.01 offset was added before log transformation (log(y + 0.01)).")
                            private$.addAnalysisNote(zero_msg, type = "INFO")
                        }
                    }
                    # module audit 2026-12-07 [LOW]: no log-scale MCID note when MCID = 0 (band not drawn).
                    if (isTRUE(emit_notes) && isTRUE(self$options$show_mcid) &&
                        !identical(as.numeric(self$options$mcid_value), 0)) {
                        private$.addAnalysisNote(.("The MCID band maps +/- MCID around each group's geometric mean onto the log-transformed scale."), type = "INFO")
                    }
                    analysis_data[[y_var]] <- log(analysis_data[[y_var]] + log_offset)
                }
                private$.log_offset <- log_offset
                if (isTRUE(emit_notes))
                    private$.addAnalysisNote(private$.zeroLogCutoffNote(log_offset))

                # Handle outliers if requested
                if (isTRUE(emit_notes)) {
                    private$.n_outliers_removed <- 0L
                    private$.n_outliers_winsorized <- 0L
                }
                if (self$options$outlier_method != "none") {
                    private$.checkpoint(flush = FALSE)
                    n_before_outliers <- nrow(analysis_data)
                    y_before_outliers <- analysis_data[[y_var]]
                    analysis_data <- private$.handle_outliers(analysis_data, y_var, self$options$outlier_method)
                    n_outliers_removed <- n_before_outliers - nrow(analysis_data)
                    if (isTRUE(emit_notes)) {
                        private$.n_outliers_removed <- n_outliers_removed
                        if (identical(self$options$outlier_method, "winsorize")) {
                            private$.n_outliers_winsorized <- sum(analysis_data[[y_var]] != y_before_outliers, na.rm = TRUE)
                            private$.addAnalysisNote(sprintf(
                                .("Outlier Winsorization clipped %d of %d observation(s) at the 5th/95th percentiles computed across the pooled sample. Pooled thresholds can attenuate large between-group location shifts."),
                                private$.n_outliers_winsorized, n_before_outliers
                            ))
                        } else {
                            method_desc <- if (identical(self$options$outlier_method, "trim")) {
                                .("5th/95th percentile trimming")
                            } else {
                                .("1.5 x IQR filtering")
                            }
                            private$.addAnalysisNote(sprintf(
                                .("Outlier handling (%s) excluded %d of %d observation(s) using thresholds computed across the pooled sample. Pooled thresholds can attenuate large between-group location shifts."),
                                method_desc, private$.n_outliers_removed, n_before_outliers
                            ))
                        }
                    }
                    if (nrow(analysis_data) == 0) {
                        jmvcore::reject(.("No observations remain after outlier exclusion."))
                    }
                    analysis_data[[x_var]] <- droplevels(as.factor(analysis_data[[x_var]]))
                    if (!is.null(fill_var) && fill_var != "" && fill_var %in% names(analysis_data)) {
                        analysis_data[[fill_var]] <- droplevels(as.factor(analysis_data[[fill_var]]))
                    }
                }

                list(data = analysis_data, analysis_vars = analysis_vars, change_source = change_source,
                     source_data = source_data)
            },
            # Data checks, 1: the rows to draw and the stored comparison; NULL when there is nothing to draw.
            .plotSource = function(st) {
                if (is.data.frame(st)) {
                    # Backwards compatibility for legacy .omv files saved before 2026-11-26
                    return(list(data = st, comparison = attr(st, "comparison")))
                }
                if (is.list(st) && !is.null(st$data)) {
                    return(list(data = st$data, comparison = st$comparison))
                }
                if (is.list(st) && isTRUE(st$ready)) {
                    if (is.null(self$data) || nrow(self$data) == 0L) {
                        return(NULL)
                    }
                    prep <- tryCatch(private$.prepare_analysis_data(emit_notes = FALSE), error = function(e) {
                        if (identical(e$code, "restart")) stop(e)
                        NULL
                    })
                    return(list(data = prep$data, comparison = st$comparison))
                }
                NULL
            },
            # Data checks, 2: drop unusable rows and refresh the factor levels; NULL when no row is left.
            .cleanPlotData = function(analysis_data, longitudinal) {
                y_var <- self$options$y_var
                x_var <- self$options$x_var
                fill_var <- self$options$fill_var
                id_var <- self$options$id_var

                # Validate data structure and clean NA rows BEFORE building ggplot()
                # so p$data, factor levels, annotations, and ggrain all share the exact
                # same rows without mutating private$.analysis_data or stripping attributes.
                if (is.null(analysis_data) || nrow(analysis_data) == 0) {
                    warning(.("No data available for plotting"))
                    return(NULL)
                }

                analysis_data <- analysis_data[
                    !is.na(analysis_data[[x_var]]) & is.finite(analysis_data[[y_var]]),
                    ,
                    drop = FALSE
                ]

                if (longitudinal && any(is.na(analysis_data[[id_var]]))) {
                    analysis_data <- analysis_data[!is.na(analysis_data[[id_var]]), , drop = FALSE]
                    if (nrow(analysis_data) == 0) {
                        warning(.("All observations excluded due to missing ID values. Longitudinal connections disabled."))
                        return(NULL)
                    }
                }

                if (nrow(analysis_data) == 0) {
                    warning(.("No data available for plotting"))
                    return(NULL)
                }

                if (is.character(analysis_data[[x_var]])) {
                    px_vals <- analysis_data[[x_var]]
                    analysis_data[[x_var]] <- factor(px_vals, levels = unique(px_vals[!is.na(px_vals)]))
                } else {
                    analysis_data[[x_var]] <- droplevels(as.factor(analysis_data[[x_var]]))
                }
                if (!is.null(fill_var) && fill_var != "" && fill_var %in% names(analysis_data)) {
                    analysis_data[[fill_var]] <- droplevels(as.factor(analysis_data[[fill_var]]))
                }

                n_groups <- length(levels(analysis_data[[x_var]]))
                if (n_groups == 0) {
                    warning(.("No groups found in the data"))
                    return(NULL)
                }

                if (n_groups > private$.constants$MAX_GROUPS_FOR_DISPLAY) {
                    # Console-only; the user-facing note is added in .run().
                    warning(.fmt(
                        .("A large number of groups ({n}) may cause display issues. Consider grouping your data."),
                        n = n_groups))
                }

                analysis_data
            },
            # Longitudinal setup: the ggrain::geom_rain() arguments, with subject lines, Likert mode and covariate.
            .rainArguments = function(analysis_data, rain_side, longitudinal) {
                id_var <- self$options$id_var
                cov_var <- self$options$cov_var

                rain_params <- list(
                    rain.side = rain_side,
                    seed = self$options$jitter_seed, # For consistent jittering
                    point.args = list(
                        size = self$options$point_size,
                        alpha = self$options$point_alpha
                    ),
                    violin.args = list(
                        alpha = self$options$violin_alpha
                    ),
                    boxplot.args = list(outlier.shape = NA),
                    boxplot.args.pos = if (rain_side %in% c("l", "r")) {
                        list(
                            width = self$options$boxplot_width,
                            position = ggplot2::position_nudge(x = 0.1)
                        )
                    } else {
                        list(width = self$options$boxplot_width)
                    }
                )

                # Add longitudinal connections if requested and valid
                if (longitudinal) {
                    id_counts <- table(droplevels(as.factor(analysis_data[[id_var]])))
                    repeated_ids <- sum(id_counts > 1)

                    if (repeated_ids == 0) {
                        # Console-only; the user-facing note is added in .run().
                        warning(.("No repeated IDs found after data cleaning. Longitudinal connections require subjects with multiple observations."))
                    } else if (repeated_ids < 3) {
                        # Console-only; the user-facing note is added in .run().
                        warning(.fmt(
                            .("Very few subjects with repeated measures ({n}) remain after data cleaning. Longitudinal connections may not be meaningful."),
                            n = repeated_ids))
                        rain_params$id.long.var <- id_var
                    } else {
                        # Proper longitudinal structure detected
                        rain_params$id.long.var <- id_var
                    }
                }

                # Add Likert mode if requested
                if (self$options$likert_mode) {
                    rain_params$likert <- TRUE
                }

                # Add covariate mapping if specified and valid
                if (!is.null(cov_var) && cov_var != "" && cov_var %in% names(analysis_data)) {
                    # Ensure covariate variable is properly formatted
                    if (!any(is.na(analysis_data[[cov_var]]))) {
                        rain_params$cov <- cov_var
                    } else {
                        # Console-only; .run() notes the rows dropped for a missing covariate.
                        warning(.("Covariate variable contains NA values. Covariate mapping disabled."))
                    }
                }

                rain_params
            },
            # Geoms: the raincloud layer, or the standard layers when ggrain cannot draw this design.
            .addDistributionLayers = function(p, analysis_data, rain_side, rain_params) {
                x_var <- self$options$x_var
                fill_var <- self$options$fill_var

                # Check for problematic ggrain combinations and use fallback
                use_fallback <- FALSE

                # Known problematic combinations that cause ggrain NA issues
                # Relaxed constraints based on testing - ggrain is more robust than initially thought
                if (length(levels(analysis_data[[x_var]])) > 15 ||
                    (!is.null(fill_var) && fill_var != "" && length(unique(analysis_data[[fill_var]])) > 5)) {
                    use_fallback <- TRUE
                    # Console-only; the user-facing note is added in .run().
                    warning(.("Using standard geom fallback due to high data complexity."))
                }

                # A group with one observation makes geom_rain fail when the plot is
                # drawn (print), after the tryCatch below has returned, so decide here.
                rain_groups <- if (!is.null(fill_var) && fill_var != "" && fill_var %in% names(analysis_data))
                    interaction(analysis_data[[x_var]], analysis_data[[fill_var]], drop = TRUE)
                else droplevels(as.factor(analysis_data[[x_var]]))
                if (!use_fallback && any(table(rain_groups) < 2)) {
                    use_fallback <- TRUE
                    p <- private$.appendPlotNote(p, .("Note: At least one group has a single observation, so standard violin, boxplot and point layers are shown instead of the raincloud layer."))
                }

                # Try ggrain first, with immediate fallback on any error
                if (!use_fallback) {
                    private$.checkpoint(flush = FALSE) # Before expensive ggrain operation
                    # Capture the error instead of setting the flag via `<<-`
                    # inside the handler; set flag/warning after the tryCatch.
                    rain_err <- tryCatch(
                        {
                            # Validate rain.side parameter with all official options
                            valid_sides <- c("l", "r", "f", "f1x1", "f2x2")
                            if (!rain_side %in% valid_sides) {
                                rain_params$rain.side <- "l" # Default fallback
                                # Console-only; the user-facing note is added in .run().
                                warning(.("Invalid rain.side value. Using default 'l' (left)."))
                            }

                            p <- p + do.call(ggrain::geom_rain, rain_params)
                            NULL
                        },
                        error = function(e) e
                    )
                    if (!is.null(rain_err)) {
                        # Set fallback flag for any ggrain error
                        use_fallback <- TRUE
                        # A renderer's warning() never reaches the jamovi user; the caption does.
                        p <- private$.appendPlotNote(p, .fmt(
                            .("Note: The raincloud layer could not be drawn ({error}), so standard violin, boxplot and point layers are shown instead."),
                            error = conditionMessage(rain_err)))
                    }
                }

                # Use fallback geoms if ggrain failed or was skipped
                if (use_fallback) {
                    p <- private$.addStandardGeoms(p, analysis_data, rain_side,
                                                   connect_ids = !is.null(rain_params$id.long.var))
                }
                p
            },
            # Geoms, fallback: violin, boxplot and point layers placed like the requested raincloud side.
            .addStandardGeoms = function(p, analysis_data, rain_side, connect_ids) {
                x_var <- self$options$x_var
                id_var <- self$options$id_var
                cov_var <- self$options$cov_var

                tryCatch(
                    {
                        # Create sophisticated fallback that mimics raincloud appearance
                        # Set consistent jittering with seed for reproducible results
                        withr::local_seed(self$options$jitter_seed)
                        dodge_width <- 0.8
                        jitter_width <- 0.15
                        jitter_height <- if (isTRUE(self$options$likert_mode)) 0.1 else 0
                        pt_mapping <- if (!is.null(cov_var) && cov_var != "" &&
                                          cov_var %in% names(analysis_data) &&
                                          !any(is.na(analysis_data[[cov_var]]))) {
                            ggplot2::aes(colour = .data[[cov_var]])
                        } else {
                            NULL
                        }

                        # Build plot layers based on raincloud position
                        if (rain_side == "l") {
                            # Left-side raincloud: violin on left, points on right
                            p <- p +
                                ggplot2::geom_violin(
                                    alpha = self$options$violin_alpha,
                                    position = ggplot2::position_nudge(x = -0.2),
                                    trim = FALSE
                                ) +
                                ggplot2::geom_boxplot(
                                    width = self$options$boxplot_width,
                                    alpha = 0.7,
                                    position = ggplot2::position_nudge(x = -0.1),
                                    outlier.shape = NA
                                ) +
                                ggplot2::geom_point(
                                    mapping = pt_mapping,
                                    size = self$options$point_size,
                                    alpha = self$options$point_alpha,
                                    position = ggplot2::position_jitter(width = jitter_width, height = jitter_height)
                                )
                        } else if (rain_side == "r") {
                            # Right-side raincloud: points on left, violin on right
                            p <- p +
                                ggplot2::geom_point(
                                    mapping = pt_mapping,
                                    size = self$options$point_size,
                                    alpha = self$options$point_alpha,
                                    position = ggplot2::position_jitter(width = jitter_width, height = jitter_height)
                                ) +
                                ggplot2::geom_boxplot(
                                    width = self$options$boxplot_width,
                                    alpha = 0.7,
                                    position = ggplot2::position_nudge(x = 0.1),
                                    outlier.shape = NA
                                ) +
                                ggplot2::geom_violin(
                                    alpha = self$options$violin_alpha,
                                    position = ggplot2::position_nudge(x = 0.2),
                                    trim = FALSE
                                )
                        } else if (rain_side %in% c("f", "f1x1", "f2x2")) {
                            # Flanking: violin split or centered - handle different flanking types
                            p <- p +
                                ggplot2::geom_violin(
                                    alpha = self$options$violin_alpha,
                                    position = ggplot2::position_dodge(dodge_width),
                                    trim = FALSE
                                ) +
                                ggplot2::geom_boxplot(
                                    width = self$options$boxplot_width,
                                    alpha = 0.7,
                                    position = ggplot2::position_dodge(dodge_width),
                                    outlier.shape = NA
                                ) +
                                ggplot2::geom_point(
                                    mapping = pt_mapping,
                                    size = self$options$point_size,
                                    alpha = self$options$point_alpha,
                                    position = ggplot2::position_jitterdodge(
                                        dodge.width = dodge_width,
                                        jitter.width = jitter_width,
                                        jitter.height = jitter_height
                                    )
                                )
                        }

                        if (connect_ids) {
                            p <- p + ggplot2::geom_line(
                                ggplot2::aes(group = .data[[id_var]]),
                                alpha = 0.35,
                                colour = "grey40",
                                show.legend = FALSE
                            )
                        }

                        # Add a note that fallback was used (avoid duplicating an earlier fallback caption)
                        existing_cap <- if (is.null(p$labels$caption)) "" else as.character(p$labels$caption)
                        if (!grepl("standard violin, boxplot and point layers", existing_cap, fixed = TRUE)) {
                            p <- private$.appendPlotNote(
                                p,
                                .("Note: Standard-geometry fallback used because the requested raincloud layer was incompatible with the data.")
                            )
                        }
                    },
                    error = function(e2) {
                        # Enhanced error context for better debugging
                        data_info <- paste0(
                            "Data: ", nrow(analysis_data), " rows, ",
                            ncol(analysis_data), " cols, ",
                            length(unique(analysis_data[[x_var]])), " groups"
                        )
                        jmvcore::reject(.fmt(
                            .("Both ggrain and fallback plotting failed. Fallback error: {error}. {dataInfo}. Please check your data structure and variable types."),
                            error = conditionMessage(e2),
                            dataInfo = data_info
                        ))
                    }
                )
                p
            },
            # Colour scales: fill palette and legend labels.
            .addFillScale = function(p, analysis_data, fill_mapping, theme) {
                x_var <- self$options$x_var
                fill_var <- self$options$fill_var

                # Apply color palette with error handling (and align legend labels with
                # trial_arms / time_labels whether fill_var is set or defaults to x_var)
                has_fill_var <- !is.null(fill_var) && fill_var != ""
                has_trial_arms <- !is.null(self$options$trial_arms) && self$options$trial_arms != ""
                has_time_labels <- !is.null(self$options$time_labels) && self$options$time_labels != ""
                x_levels <- levels(analysis_data[[x_var]])
                tryCatch(
                    {
                        colors <- private$.get_color_palette(fill_mapping, analysis_data, theme = theme)
                        legend_labels <- NULL
                        if (has_fill_var && has_trial_arms) {
                            fill_levels <- levels(droplevels(as.factor(analysis_data[[fill_var]])))
                            arm_labels <- trimws(strsplit(self$options$trial_arms, ",")[[1]])
                            if (length(arm_labels) == length(fill_levels)) {
                                names(arm_labels) <- fill_levels
                                legend_labels <- arm_labels
                            } else {
                                p <- private$.appendPlotNote(
                                    p,
                                    .fmt(.("The number of trial-arm labels ({nLabels}) does not match the number of groups ({nGroups}), so default labels were used."),
                                         nLabels = length(arm_labels),
                                         nGroups = length(fill_levels)))
                            }
                        } else if (!has_fill_var && has_time_labels) {
                            t_labels <- trimws(strsplit(self$options$time_labels, ",")[[1]])
                            if (length(t_labels) == length(x_levels)) {
                                names(t_labels) <- x_levels
                                legend_labels <- t_labels
                            }
                        } else if (!has_fill_var && has_trial_arms) {
                            a_labels <- trimws(strsplit(self$options$trial_arms, ",")[[1]])
                            if (length(a_labels) == length(x_levels)) {
                                names(a_labels) <- x_levels
                                legend_labels <- a_labels
                            }
                        }
                        if (!is.null(legend_labels)) {
                            p + ggplot2::scale_fill_manual(values = colors, labels = legend_labels)
                        } else {
                            p + ggplot2::scale_fill_manual(values = colors)
                        }
                    },
                    error = function(e) {
                        # Fallback to default ggplot2 colors if palette generation fails
                        warning(.fmt(
                            .("Color palette generation failed, so default colors were used: {error}"),
                            error = conditionMessage(e)))
                        private$.appendPlotNote(
                            p,
                            .("Note: The requested fill palette could not be generated, so default colors were used."))
                    }
                )
            },
            # Colour scales: point colours for the covariate.
            .addCovariateScale = function(p, analysis_data, theme) {
                cov_var <- self$options$cov_var

                # Apply covariate color scale if needed with error handling
                if (!is.null(cov_var) && cov_var != "") {
                    p <- tryCatch(
                        {
                            if (is.numeric(analysis_data[[cov_var]])) {
                                p + ggplot2::scale_color_viridis_c()
                            } else {
                                cov_colors <- private$.get_color_palette(cov_var, analysis_data, theme = theme)
                                p + ggplot2::scale_color_manual(values = cov_colors)
                            }
                        },
                        error = function(e) {
                            warning(.fmt(
                                .("Covariate color-scale generation failed, so defaults were used: {error}"),
                                error = conditionMessage(e)))
                            private$.appendPlotNote(
                                p,
                                .("Note: The requested covariate color scale could not be generated, so default colors were used."))
                        }
                    )
                }
                p
            },
            # Annotations: clinical cutoff line.
            .addClinicalCutoff = function(p, log_offset) {
                # Add clinical cutoff line when show_clinical_cutoff is enabled
                show_cutoff <- tryCatch(
                    !is.null(self$options$show_clinical_cutoff) && isTRUE(self$options$show_clinical_cutoff),
                    error = function(e) FALSE
                )

                if (show_cutoff && !is.null(self$options$clinical_cutoff) &&
                    is.numeric(self$options$clinical_cutoff) && !is.na(self$options$clinical_cutoff)) {
                    cutoff_y <- if (isTRUE(self$options$log_transform)) {
                        if ((self$options$clinical_cutoff + log_offset) > 0)
                            log(self$options$clinical_cutoff + log_offset)
                        else NA_real_
                    } else {
                        self$options$clinical_cutoff
                    }
                    if (is.finite(cutoff_y)) {
                        p <- p + ggplot2::geom_hline(
                            yintercept = cutoff_y,
                            linetype = "dashed",
                            color = "red",
                            linewidth = 1
                        ) +
                            ggplot2::annotate(
                                "text",
                                x = Inf,
                                y = cutoff_y,
                                label = .("Clinical Threshold"),
                                hjust = 1.1,
                                vjust = -0.5,
                                color = "red",
                                size = 3
                            )
                    } else {
                        cutoff_note <- private$.zeroLogCutoffNote(log_offset)
                        if (!is.null(cutoff_note))
                            p <- private$.appendPlotNote(p, cutoff_note)
                    }
                }
                p
            },
            # Annotations: reference range shading.
            .addReferenceRange = function(p, log_offset) {
                # Add reference range shading when show_reference_range is enabled
                show_ref <- tryCatch(
                    !is.null(self$options$show_reference_range) && isTRUE(self$options$show_reference_range),
                    error = function(e) FALSE
                )

                if (show_ref && !is.null(self$options$reference_range_min) && !is.null(self$options$reference_range_max) &&
                    is.numeric(self$options$reference_range_min) && is.numeric(self$options$reference_range_max) &&
                    !is.na(self$options$reference_range_min) && !is.na(self$options$reference_range_max) &&
                    self$options$reference_range_min < self$options$reference_range_max) {
                    ref_min_y <- if (isTRUE(self$options$log_transform)) {
                        if ((self$options$reference_range_min + log_offset) > 0)
                            log(self$options$reference_range_min + log_offset)
                        else -Inf
                    } else {
                        self$options$reference_range_min
                    }
                    ref_max_y <- if (isTRUE(self$options$log_transform)) {
                        if ((self$options$reference_range_max + log_offset) > 0)
                            log(self$options$reference_range_max + log_offset)
                        else NA_real_
                    } else {
                        self$options$reference_range_max
                    }
                    if (is.finite(ref_max_y)) {
                        p <- p + ggplot2::annotate(
                            "rect",
                            xmin = -Inf, xmax = Inf,
                            ymin = ref_min_y,
                            ymax = ref_max_y,
                            alpha = 0.2,
                            fill = "green"
                        ) +
                            ggplot2::annotate(
                                "text",
                                x = -Inf,
                                y = ref_max_y,
                                label = .("Normal Range"),
                                hjust = -0.1,
                                vjust = -0.5,
                                color = "darkgreen",
                                size = 3
                            )
                    }
                }
                p
            },
            # Annotations: +/- MCID around each group's mean; mapped through log on the log scale.
            .addMcidBands = function(p, analysis_data, log_offset) {
                y_var <- self$options$y_var
                x_var <- self$options$x_var

                if (self$options$show_mcid && !is.null(self$options$mcid_value) && is.numeric(self$options$mcid_value) && self$options$mcid_value != 0) {
                    group_means <- stats::aggregate(analysis_data[[y_var]],
                        by = list(analysis_data[[x_var]]),
                        FUN = mean, na.rm = TRUE
                    )
                    mcid_val <- abs(self$options$mcid_value)
                    # release 1.2.1 (2026-12-21) [LOW]: say what the band is; it is a visual scale,
                    #   not a test of clinical importance.
                    p <- private$.appendPlotNote(p, .fmt(
                        .("Blue bands: each group's mean \u00b1 the MCID ({mcid}), shown as a visual scale only; the MCID applies to change or to differences, not to individual values."),
                        mcid = format(mcid_val)))

                    for (i in seq_len(nrow(group_means))) {
                        if (isTRUE(self$options$log_transform)) {
                            mean_orig <- exp(group_means$x[i]) - log_offset
                            lo_orig <- mean_orig - mcid_val
                            hi_orig <- mean_orig + mcid_val
                            mcid_ymin <- if ((lo_orig + log_offset) > 0) log(lo_orig + log_offset) else -Inf
                            mcid_ymax <- log(hi_orig + log_offset)
                        } else {
                            mcid_ymin <- group_means$x[i] - mcid_val
                            mcid_ymax <- group_means$x[i] + mcid_val
                        }
                        p <- p + ggplot2::annotate(
                            "rect",
                            xmin = i - 0.4, xmax = i + 0.4,
                            ymin = mcid_ymin,
                            ymax = mcid_ymax,
                            alpha = 0.15,
                            fill = "blue"
                        )
                    }
                }
                p
            },
            # Annotations: n per group.
            .addSampleSizes = function(p, analysis_data) {
                y_var <- self$options$y_var
                x_var <- self$options$x_var

                # Calculate sample sizes per group
                sample_sizes <- table(analysis_data[[x_var]])

                # Get y-axis range for positioning
                y_range <- range(analysis_data[[y_var]], na.rm = TRUE)
                y_pos <- y_range[1] - diff(y_range) * 0.05

                for (i in seq_along(sample_sizes)) {
                    p <- p + ggplot2::annotate(
                        "text",
                        x = i,
                        y = y_pos,
                        label = paste0("n=", sample_sizes[i]),
                        size = 3,
                        color = "black"
                    )
                }
                p
            },
            # Annotations: percent-of-mean bands for biomarker analysis.
            .addToleranceBands = function(p, analysis_data, log_offset) {
                y_var <- self$options$y_var
                x_var <- self$options$x_var

                # Get configurable CV percentages
                cv_1_pct <- self$options$cv_band_1 / 100 # Convert percentage to decimal
                cv_2_pct <- self$options$cv_band_2 / 100 # Convert percentage to decimal

                # Keep labels inside the panel, even for the last group.
                band_label <- .("\u00b1{pct}% of mean")
                if (isTRUE(self$options$log_transform)) {
                    band_label <- .("\u00b1{pct}%")
                    p <- private$.appendPlotNote(p,
                        .("Bands show percentages of the back-transformed group mean in original units.")
                    )
                }
                group_stats <- stats::aggregate(analysis_data[[y_var]],
                    by = list(analysis_data[[x_var]]),
                    FUN = function(x) c(mean = mean(x), sd = stats::sd(x))
                )

                for (i in seq_len(nrow(group_stats))) {
                    mean_val <- group_stats$x[i, "mean"]
                    if (isTRUE(self$options$log_transform)) {
                        # For m = exp(mean_val) - offset, plot log(m * (1 +/- c) + offset).
                        # Calculate m / (m + offset) without subtracting nearly equal values.
                        fraction <- if (log_offset > 0)
                            max(0, -expm1(log(log_offset) - mean_val)) else 1
                        cv_1_lo <- mean_val + log1p(-cv_1_pct * fraction)
                        cv_1_hi <- mean_val + log1p(cv_1_pct * fraction)
                        cv_2_lo <- mean_val + log1p(-cv_2_pct * fraction)
                        cv_2_hi <- mean_val + log1p(cv_2_pct * fraction)
                    } else {
                        cv_1 <- abs(mean_val) * cv_1_pct
                        cv_2 <- abs(mean_val) * cv_2_pct
                        cv_1_lo <- mean_val - cv_1
                        cv_1_hi <- mean_val + cv_1
                        cv_2_lo <- mean_val - cv_2
                        cv_2_hi <- mean_val + cv_2
                    }

                    # First CV band (typically analytical variability)
                    p <- p + ggplot2::annotate(
                        "rect",
                        xmin = i - 0.3, xmax = i + 0.3,
                        ymin = cv_1_lo,
                        ymax = cv_1_hi,
                        alpha = 0.1,
                        fill = "orange"
                    )

                    # Second CV band (typically biological variability)
                    p <- p + ggplot2::annotate(
                        "rect",
                        xmin = i - 0.3, xmax = i + 0.3,
                        ymin = cv_2_lo,
                        ymax = cv_2_hi,
                        alpha = 0.05,
                        fill = "red"
                    )

                    # Put close or coincident limits on opposite sides of the text anchors.
                    p <- p + ggplot2::annotate(
                        "text",
                        x = i + 0.27,
                        y = cv_1_hi,
                        label = .fmt(band_label, pct = self$options$cv_band_1),
                        size = 2.5,
                        color = "#965000",
                        hjust = 0.5,
                        vjust = if (cv_1_pct <= cv_2_pct) 1.2 else -0.2
                    )

                    p <- p + ggplot2::annotate(
                        "text",
                        x = i + 0.27,
                        y = cv_2_hi,
                        label = .fmt(band_label, pct = self$options$cv_band_2),
                        size = 2.5,
                        color = "#A51C30",
                        hjust = 0.5,
                        vjust = if (cv_1_pct <= cv_2_pct) -0.2 else 1.2
                    )
                }
                p
            },
            # Annotations: custom time point or trial arm labels (on the X-axis only when fill_var is absent).
            .addGroupLabels = function(p, x_levels) {
                fill_var <- self$options$fill_var
                has_fill_var <- !is.null(fill_var) && fill_var != ""
                has_trial_arms <- !is.null(self$options$trial_arms) && self$options$trial_arms != ""
                has_time_labels <- !is.null(self$options$time_labels) && self$options$time_labels != ""

                if (has_time_labels) {
                    time_labels <- trimws(strsplit(self$options$time_labels, ",")[[1]])
                    if (length(time_labels) == length(x_levels)) {
                        names(time_labels) <- x_levels
                        p <- p + ggplot2::scale_x_discrete(labels = time_labels)
                    } else {
                        p <- private$.appendPlotNote(p, .fmt(
                            .("The number of time-point labels ({nLabels}) does not match the number of time points ({nPoints}), so default labels were used."),
                            nLabels = length(time_labels),
                            nPoints = length(x_levels)))
                    }
                } else if (!has_fill_var && has_trial_arms) {
                    arm_labels <- trimws(strsplit(self$options$trial_arms, ",")[[1]])
                    if (length(arm_labels) == length(x_levels)) {
                        names(arm_labels) <- x_levels
                        p <- p + ggplot2::scale_x_discrete(labels = arm_labels)
                    } else {
                        p <- private$.appendPlotNote(p, .fmt(
                            .("The number of trial-arm labels ({nLabels}) does not match the number of groups ({nGroups}), so default labels were used."),
                            nLabels = length(arm_labels),
                            nGroups = length(x_levels)))
                    }
                }
                p
            },
            # Annotations: plot title and axis titles.
            .addTitles = function(p, log_offset) {
                y_var <- self$options$y_var
                x_var <- self$options$x_var

                # Add labels
                x_label <- if (self$options$x_label != "") self$options$x_label else x_var
                y_label <- if (self$options$y_label != "") self$options$y_label else y_var

                # Add log scale label if transformed (name the 0.01 offset only when used)
                if (self$options$log_transform) {
                    y_label <- if (log_offset > 0) {
                        paste0("log(", y_label, " + ", log_offset, ")")
                    } else {
                        paste0("log(", y_label, ")")
                    }
                }

                plot_title <- self$options$plot_title

                # Add population type to title if specified
                if (self$options$population_type != "itt") {
                    plot_title <- .pasteT(.("{title} ({population} Population)"), title = plot_title,
                        population = private$.populationLabel(self$options$population_type))
                }

                p + ggplot2::labs(
                    title = plot_title,
                    x = x_label,
                    y = y_label
                )
            },
            # .plot() only sequences the phases (data checks, longitudinal setup, geoms, colour scales,
            # annotations); each phase is one of the helpers above.
            .plot = function(image, ggtheme, theme, ...) {
                # render-route: data - state holds readiness flag and comparison summary only (no raw rows)
                st <- image$state
                if (is.null(st)) {
                    return(FALSE)
                }

                stored <- private$.plotSource(st)
                if (is.null(stored)) return(FALSE)

                y_var <- self$options$y_var
                x_var <- self$options$x_var
                fill_var <- self$options$fill_var
                id_var <- self$options$id_var

                longitudinal <- isTRUE(self$options$show_longitudinal) &&
                    !is.null(id_var) && id_var != "" && id_var %in% names(stored$data)
                analysis_data <- private$.cleanPlotData(stored$data, longitudinal)
                if (is.null(analysis_data)) return(FALSE)

                # Determine fill mapping
                if (!is.null(fill_var) && fill_var != "") {
                    fill_mapping <- fill_var
                } else {
                    fill_mapping <- x_var
                }

                # Create base plot with error handling
                private$.checkpoint(flush = FALSE) # Before plot creation
                tryCatch(
                    {
                        p <- ggplot2::ggplot(analysis_data, ggplot2::aes(
                            x = .data[[x_var]],
                            y = .data[[y_var]],
                            fill = .data[[fill_mapping]]
                        ))
                    },
                    error = function(e) {
                        jmvcore::reject(.fmt(
                            .("Failed to create the base plot: {error}. Please check your variable selections."),
                            error = conditionMessage(e)))
                    }
                )

                rain_side <- private$.effectiveRainSide(analysis_data)
                rain_params <- private$.rainArguments(analysis_data, rain_side, longitudinal)
                p <- private$.addDistributionLayers(p, analysis_data, rain_side, rain_params)

                p <- private$.addFillScale(p, analysis_data, fill_mapping, theme)
                p <- private$.addCovariateScale(p, analysis_data, theme)

                log_offset <- if (!is.null(private$.log_offset)) private$.log_offset else 0
                p <- private$.addClinicalCutoff(p, log_offset)
                p <- private$.addReferenceRange(p, log_offset)
                p <- private$.addMcidBands(p, analysis_data, log_offset)
                if (self$options$show_sample_size) p <- private$.addSampleSizes(p, analysis_data)
                if (self$options$show_cv_bands) p <- private$.addToleranceBands(p, analysis_data, log_offset)
                p <- private$.addGroupLabels(p, levels(analysis_data[[x_var]]))

                # Apply journal-specific theme (or jamovi's global ggtheme under "default")
                p <- private$.apply_journal_theme(p, self$options$journal_style, ggtheme)

                # Add p-values if requested and comparisons were made
                if (self$options$p_value_position != "none" && self$options$show_comparisons) {
                    p <- private$.add_p_values(p, analysis_data, y_var, x_var,
                                               self$options$p_value_position, stored$comparison)
                }

                p <- private$.addTitles(p, log_offset)

                # The standard layers draw their jitter seed when the plot is built, i.e. inside print().
                withr::with_seed(self$options$jitter_seed, print(p))
                TRUE
            },
            .get_color_palette = function(var_name, data, theme = NULL) {
                palette_name <- self$options$color_palette
                n_colors <- length(levels(as.factor(data[[var_name]])))

                # Handle case when no groups are present
                if (n_colors == 0) {
                    return("#2E86AB") # Return single default color
                }

                if (palette_name == "jamovi") {
                    if (!is.null(theme) && !is.null(theme$palette)) {
                        return(jmvcore::colorPalette(n_colors, theme$palette))
                    }
                    palette_name <- "clinical"
                }

                if (palette_name == "clinical") {
                    base_colors <- c("#2E86AB", "#A23B72", "#F18F01", "#C73E1D", "#593E2C", "#8E6C8A")
                    if (n_colors <= length(base_colors)) {
                        return(base_colors[1:n_colors])
                    } else {
                        # Use colorRampPalette to generate more colors
                        return(grDevices::colorRampPalette(base_colors)(n_colors))
                    }
                } else if (palette_name == "viridis") {
                    # viridisLite::viridis() has no `discrete` argument; passing it errors and
                    # silently falls back to default colors, so the Viridis option never works.
                    return(viridis::viridis(n_colors))
                } else if (palette_name == "pastel") {
                    base_colors <- c("#FFB3BA", "#BAFFC9", "#BAE1FF", "#FFFFBA", "#FFDFBA", "#E0BBE4")
                    if (n_colors <= length(base_colors)) {
                        return(base_colors[1:n_colors])
                    } else {
                        # Use colorRampPalette to generate more colors
                        return(grDevices::colorRampPalette(base_colors)(n_colors))
                    }
                } else if (palette_name %in% c("set1", "set2", "dark2")) {
                    palette_r_name <- switch(palette_name,
                        "set1" = "Set1",
                        "set2" = "Set2",
                        "dark2" = "Dark2"
                    )
                    if (n_colors <= 8) {
                        return(RColorBrewer::brewer.pal(max(3, n_colors), palette_r_name)[1:n_colors])
                    } else {
                        base_colors <- RColorBrewer::brewer.pal(8, palette_r_name)
                        return(grDevices::colorRampPalette(base_colors)(n_colors))
                    }
                } else {
                    # Default clinical colors with fallback for large numbers
                    base_colors <- c("#2E86AB", "#A23B72", "#F18F01", "#C73E1D", "#593E2C", "#8E6C8A")
                    if (n_colors <= length(base_colors)) {
                        return(base_colors[1:n_colors])
                    } else {
                        # Use colorRampPalette to generate more colors
                        return(grDevices::colorRampPalette(base_colors)(n_colors))
                    }
                }
            },
            .generate_statistics = function(data, y_var, x_var, fill_var) {
                group_var <- if (!is.null(fill_var) && fill_var != "") fill_var else x_var

                # Copy into clean fixed-name columns before dplyr::summarise() so user
                # variables named "n", "mean", "median", "sd", "min_val", or "max_val"
                # never shadow summary expressions.
                summary_input <- data.frame(
                    .grp = data[[group_var]],
                    .y = data[[y_var]],
                    stringsAsFactors = FALSE
                )
                stats_summary <- dplyr::summarise(
                    dplyr::group_by(summary_input, .data$.grp),
                    n = dplyr::n(),
                    mean = mean(.data$.y, na.rm = TRUE),
                    median = stats::median(.data$.y, na.rm = TRUE),
                    sd = stats::sd(.data$.y, na.rm = TRUE),
                    min_val = min(.data$.y, na.rm = TRUE),
                    max_val = max(.data$.y, na.rm = TRUE),
                    .groups = "drop"
                )

                # The log transform is applied in .run() BEFORE any statistic is
                # computed, so every number below is on the log scale. The plot's
                # y-axis says so but this table did not, and the Methods panel
                # that mentions it is OFF by default - leaving a clinician reading
                # "Mean 2.31" for a biomarker that is actually about 10 ng/mL.
                # Put the scale in the column headings, where it cannot be missed.
                # Punctuation and spacing OUTSIDE the translation call: a key
                # with a leading space (" [log scale]") makes jmvcore's translator
                # throw 'key must be not be "" or NA', which crashed the whole
                # analysis for anyone with the log transform on.
                unit_suffix <- if (isTRUE(self$options$log_transform))
                    paste0(" [", .("log scale"), "]") else ""
                for (name in c("mean", "median", "sd", "min", "max")) {
                    title <- switch(name, mean = .("Mean"), median = .("Median"),
                        sd = .("SD"), min = .("Minimum"), max = .("Maximum"))
                    self$results$summaryTable$getColumn(name)$setTitle(paste0(title, unit_suffix))
                }
                rows <- lapply(seq_len(nrow(stats_summary)), function(i) list(
                    group = .safeCellText(stats_summary$.grp[i]), n = stats_summary$n[i],
                    mean = stats_summary$mean[i], median = stats_summary$median[i],
                    sd = stats_summary$sd[i], min = stats_summary$min_val[i], max = stats_summary$max_val[i]))
                laid_out <- names(private$.fixedNativeRows()$summaryTable)
                keys <- if (!is.null(laid_out))
                    laid_out[match(as.character(stats_summary$.grp), private$.groupLevels(group_var))]
                private$.writeNativeRows("summaryTable", rows, keys, absent = .("This group has no usable values."))
                stats_html <- ""

                # Add summary note
                stats_html <- paste0(
                    stats_html,
                    "<p style='font-size: 12px; color: #6c757d; margin-top: 15px;'>",
                    "<em>", .("Summary statistics for advanced raincloud plot groups."), "</em>",
                    "</p>"
                )

                return(paste0(private$.poolingNote(x_var, group_var), stats_html))
            },
            .hasRepeatedSubjects = function(data) {
                id <- self$options$id_var
                !is.null(id) && nzchar(id) && id %in% names(data) &&
                    anyDuplicated(data[[id]][!is.na(data[[id]])]) > 0
            },
            .generate_comparisons = function(data, y_var, x_var, fill_var) {
                private$.resetNativeTable("comparisonTable", clear_notes = TRUE)
                if (private$.hasRepeatedSubjects(data)) {
                    self$results$comparisonTable$setNote("withheld",
                        .("Not computed: repeated subject IDs were detected, so independent-group tests are not appropriate. Use jjwithinstats or a repeated-measures model for inference."),
                        init = FALSE)
                    return(list(html = paste0("<p>", .("Repeated subject IDs detected. Independent-group tests are not appropriate. Use jjwithinstats or a repeated-measures model for inference; the descriptive plot and change scores remain available."), "</p>"), stats = NULL))
                }

                group_var <- if (!is.null(fill_var) && fill_var != "") fill_var else x_var
                groups <- levels(droplevels(as.factor(data[[group_var]])))
                n_groups <- length(groups)

                if (n_groups < 2) {
                    self$results$comparisonTable$setNote("withheld",
                        .("Not computed: group comparisons require at least 2 groups."), init = FALSE)
                    return(list(html = "<div></div>", stats = NULL))
                }

                # Every value identical: wilcox.test() returns p = 1 for a test that
                # cannot be run. Report it as not testable instead of a p-value.
                if (length(unique(data[[y_var]][data[[group_var]] %in% groups])) < 2L) {
                    private$.writeNativeRows("comparisonTable", list(list(
                        method = .("Not testable: all values are identical"), statistic = NA_real_,
                        df = NA_real_, p_value = NA_real_, result = .("Not estimable"))), keys = "test")
                    return(list(html = paste0(private$.poolingNote(x_var, group_var),
                        "<p>", .("All analyzed values are identical, so no group comparison can be made."), "</p>"),
                        stats = NULL))
                }

                # Perform appropriate statistical test
                df_value <- NA
                if (n_groups == 2) {
                    group1_data <- data[data[[group_var]] == groups[1], y_var]
                    group2_data <- data[data[[group_var]] == groups[2], y_var]

                    # Use Wilcoxon test for robustness
                    test_result <- stats::wilcox.test(group1_data, group2_data)
                    test_name <- .("Wilcoxon rank-sum test")
                    # release review 2026-12-06 [LOW]: numeric cell gets the unrounded statistic; jamovi's
                    # number formatting rounds it (module audit 2026-12-07 [LOW]: no column format applies)
                    test_stat <- unname(test_result$statistic)
                    raw_p <- test_result$p.value
                    p_value <- private$.format_p_value(raw_p)
                } else {
                    # Multiple groups - use Kruskal-Wallis
                    formula_str <- jmvcore::constructFormula(terms = group_var, dep = y_var)
                    kw_result <- stats::kruskal.test(jmvcore::asFormula(formula_str), data = data)

                    test_name <- .("Kruskal-Wallis test (omnibus only)")
                    test_stat <- unname(kw_result$statistic)
                    raw_p <- kw_result$p.value
                    p_value <- private$.format_p_value(raw_p)
                    df_value <- kw_result$parameter
                }

                # Format results
                significance <- if (!is.finite(raw_p)) .("Not estimable") else if (raw_p < 0.05) .("Evidence against the null at 0.05") else .("No evidence against the null at 0.05")

                # Warnings and refusals are notices or table notes, never a coloured Html box.
                if (n_groups > 2) {
                    self$results$comparisonTable$setNote("omnibus",
                        .("This is an omnibus test only. A significant result indicates at least one group differs, but does NOT identify which specific groups differ. For pairwise comparisons, use post-hoc tests with multiplicity adjustment (e.g., Dunn's test with Holm or Bonferroni correction) in dedicated statistical software."),
                        init = FALSE)
                }

                private$.writeNativeRows("comparisonTable", list(list(method = test_name,
                    statistic = unname(test_stat), df = unname(df_value), p_value = raw_p,
                    result = significance)), keys = "test")
                comparison_html <- paste0(
                    "<p style='font-size: 12px; margin-top: 15px;'>",
                    "<em>", .("Two-sided non-parametric rank test evaluated at alpha = 0.05 (exact or asymptotic p-value reported directly without significance stars)."), "</em>",
                    "</p>"
                )

                stats <- list(
                    method = test_name,
                    statistic = test_stat,
                    df = df_value,
                    p_value = raw_p,
                    label = private$.format_p_value(raw_p)
                )

                return(list(html = paste0(private$.poolingNote(x_var, group_var), comparison_html), stats = stats))
            },
            .generate_interpretation_guide = function(data, y_var, x_var, id_var) {
                n_total <- nrow(data)
                n_groups <- length(levels(as.factor(data[[x_var]])))
                rain_side <- private$.effectiveRainSide(data)
                has_longitudinal <- self$options$show_longitudinal && !is.null(id_var) && id_var != ""
                has_likert <- self$options$likert_mode

                interpretation_html <- paste0(
                    "<div style='background-color: rgba(33, 159, 33, 0.1); padding: 20px; border-radius: 8px; color: inherit;'>",
                    "<h3 style='color: #2e7d32; margin-top: 0;'> ", .("Advanced Raincloud Plot Guide"), "</h3>",
                    "<h4 style='color: #2e7d32;'>", .("Current Configuration:"), "</h4>",
                    "<ul>",
                    "<li><strong>", .("Variable:"), "</strong> ", .fmt(.("{var} distributed across {n} groups"), var = htmltools::htmlEscape(y_var), n = n_groups), "</li>",
                    "<li><strong>", .("Observations:"), "</strong> ", .fmt(.("{n} data points"), n = n_total), "</li>",
                    "<li><strong>", .("Raincloud Position:"), "</strong> ", switch(rain_side,
                        "l" = .("Left side"),
                        "r" = .("Right side"),
                        "f" = .("Flanking (both sides)"),
                        "f1x1" = .("Flanking 1x1 (paired)"),
                        "f2x2" = .("Flanking 2x2 (grouped)"),
                        htmltools::htmlEscape(as.character(rain_side))
                    ), "</li>",
                    if (has_longitudinal) paste0("<li><strong>", .("Longitudinal Connections:"), "</strong> ", .fmt(.("Connected by {id}"), id = htmltools::htmlEscape(id_var)), "</li>") else "",
                    if (has_likert) paste0("<li><strong>", .("Likert Mode:"), "</strong> ", .("Y-axis jittering enabled for ordinal data"), "</li>") else "",
                    "</ul>",
                    "<h4 style='color: #2e7d32;'>", .("Advanced Features in Use:"), "</h4>",
                    "<ul>",
                    if (has_longitudinal) {
                        paste0("<li><strong>", .("Longitudinal Connections:"), "</strong> ", .("Lines connect repeated observations from the same subjects across groups - perfect for before/after or repeated measures designs."), "</li>")
                    } else {
                        paste0("<li><strong>", .("Longitudinal Connections:"), "</strong> ", .("Not enabled. Add an ID variable to connect repeated observations."), "</li>")
                    },
                    if (has_likert) {
                        paste0("<li><strong>", .("Likert Scale Mode:"), "</strong> ", .("Y-axis jittering applied to better visualize discrete ordinal responses."), "</li>")
                    } else {
                        paste0("<li><strong>", .("Likert Scale Mode:"), "</strong> ", .("Not enabled. Enable for survey or ordinal data visualization."), "</li>")
                    },
                    "</ul>",
                    "<h4 style='color: #2e7d32;'>", .("ggrain vs. Standard Raincloud:"), "</h4>",
                    "<ul>",
                    "<li><strong>", .("Standard Raincloud (ggdist):"), "</strong> ", .("Basic three-layer visualization (violin + box + points)"), "</li>",
                    "<li><strong>", .("Advanced Raincloud (ggrain):"), "</strong> ", .("Enhanced with connections, positioning, and specialized data support"), "</li>",
                    "<li><strong>", .("Key Advantages:"), "</strong> ", .("Longitudinal connections, Likert support, flexible positioning, covariate mapping"), "</li>",
                    "</ul>",
                    "<h4 style='color: #2e7d32;'>", .("Clinical Research Applications:"), "</h4>",
                    "<ul>",
                    "<li><strong>", .("Repeated Measures:"), "</strong> ", .("Connect pre/post treatment measurements for same patients"), "</li>",
                    "<li><strong>", .("Survey Analysis:"), "</strong> ", .("Handle Likert scale responses with appropriate jittering"), "</li>",
                    "<li><strong>", .("Longitudinal Studies:"), "</strong> ", .("Track individual participants across multiple time points"), "</li>",
                    "<li><strong>", .("Complex Comparisons:"), "</strong> ", .("Multi-group analysis with covariate mapping"), "</li>",
                    "</ul>",
                    "<h4 style='color: #2e7d32;'>", .("Raincloud Position Options:"), "</h4>",
                    "<ul>",
                    "<li><strong>", .("Left ('l'):"), "</strong> ", .("Traditional raincloud with density on left, data on right"), "</li>",
                    "<li><strong>", .("Right ('r'):"), "</strong> ", .("Mirrored version with density on right, data on left"), "</li>",
                    "<li><strong>", .("Flanking ('f'):"), "</strong> ", .("Density distributions on both sides for comparison"), "</li>",
                    "</ul>",
                    "<p style='font-size: 12px; color: #2e7d32; margin-top: 15px;'>",
                    "<em> ", .("Advanced raincloud plots provide enhanced visualization capabilities for complex research designs"), "</em>",
                    "</p></div>"
                )

                return(interpretation_html)
            },

            # New helper functions for clinical research features

            .handle_outliers = function(data, y_var, method) {
                y_values <- data[[y_var]]

                if (method == "winsorize") {
                    # Winsorize using constants
                    lower <- stats::quantile(y_values, private$.constants$OUTLIER_PERCENTILES$lower, na.rm = TRUE)
                    upper <- stats::quantile(y_values, private$.constants$OUTLIER_PERCENTILES$upper, na.rm = TRUE)
                    data[[y_var]] <- pmax(pmin(y_values, upper), lower)
                } else if (method == "trim") {
                    # Trim using constants
                    lower <- stats::quantile(y_values, private$.constants$OUTLIER_PERCENTILES$lower, na.rm = TRUE)
                    upper <- stats::quantile(y_values, private$.constants$OUTLIER_PERCENTILES$upper, na.rm = TRUE)
                    data <- data[y_values >= lower & y_values <= upper, , drop = FALSE]
                } else if (method == "iqr") {
                    # IQR method using constants
                    Q1 <- stats::quantile(y_values, 0.25, na.rm = TRUE)
                    Q3 <- stats::quantile(y_values, 0.75, na.rm = TRUE)
                    IQR <- Q3 - Q1
                    lower <- Q1 - private$.constants$IQR_MULTIPLIER * IQR
                    upper <- Q3 + private$.constants$IQR_MULTIPLIER * IQR
                    data <- data[y_values >= lower & y_values <= upper, , drop = FALSE]
                }

                return(data)
            },
            .generate_effect_sizes = function(data, y_var, x_var, effect_type, fill_var = NULL) {
                private$.effect_size_summary <- list(n = 0L, n_ci = 0L)
                private$.resetNativeTable("effectSizeTable")
                not_computed <- function(why) {
                    private$.footnoteRows("effectSizeTable", character(), why)
                    paste0("<p>", why, "</p>")
                }
                if (private$.hasRepeatedSubjects(data))
                    return(not_computed(.("Independent-group effect-size intervals are omitted because subject IDs repeat. Use a paired effect-size analysis that accounts for within-subject covariance.")))

                group_var <- if (!is.null(fill_var) && fill_var != "" && fill_var %in% names(data)) fill_var else x_var
                groups <- levels(droplevels(as.factor(data[[group_var]])))
                n_groups <- length(groups)

                if (n_groups < 2) {
                    return(not_computed(.("Effect size calculation requires at least 2 groups.")))
                }

                # Implement performance optimization: limit pairwise comparisons
                if (n_groups > private$.constants$MAX_GROUPS_FOR_PAIRWISE) {
                    # Called from .run(), so the truncation can be disclosed to the user.
                    private$.addAnalysisNote(sprintf(
                        .("Effect sizes were computed for the first %d of %d groups only; pairwise comparisons are limited to keep the analysis responsive."),
                        private$.constants$MAX_GROUPS_FOR_PAIRWISE, n_groups))
                    groups <- groups[1:private$.constants$MAX_GROUPS_FOR_PAIRWISE]
                    n_groups <- length(groups)
                }

                effect_type_label <- switch(effect_type,
                    "cohens_d" = "Cohen's d",
                    "hedges_g" = "Hedges' g",
                    "glass_delta" = "Glass's delta",
                    effect_type
                )

                # .run() log-transforms y before any statistic, so with the log transform on these
                # effect sizes, CIs and Cohen bands describe log(y + offset). The summary table
                # already says so in its headings; this table did not (module audit 2026-12-07).
                es_suffix <- if (isTRUE(self$options$log_transform))
                    paste0(" [", .("log scale"), "]") else ""
                self$results$effectSizeTable$getColumn("effect_size")$setTitle(paste0(effect_type_label, es_suffix))
                self$results$effectSizeTable$getColumn("ci_lower")$setTitle(paste0(.("95% CI Lower"), es_suffix))
                self$results$effectSizeTable$getColumn("ci_upper")$setTitle(paste0(.("95% CI Upper"), es_suffix))
                self$results$effectSizeTable$setNote("scale", if (nzchar(es_suffix))
                    .("Log transform Y-axis is on: effect sizes, their confidence intervals and the magnitude bands are computed on the log-transformed values, not on the original measurement scale.")
                    else NULL, init = FALSE)
                html <- paste0("<p>", .("Effect size type:"), " <strong>", htmltools::htmlEscape(paste0(effect_type_label, es_suffix)), "</strong></p>")
                effect_rows <- list()
                total_comparisons <- (n_groups * (n_groups - 1)) / 2
                comparison_count <- 0
                append_es_row <- function(comp_label, effect_result) {
                    estimable <- is.finite(effect_result$effect_size)
                    if (estimable) {
                        private$.effect_size_summary$n <- private$.effect_size_summary$n + 1L
                        if (all(is.finite(c(effect_result$ci_lower, effect_result$ci_upper))))
                            private$.effect_size_summary$n_ci <- private$.effect_size_summary$n_ci + 1L
                    }
                    interpretation <- if (estimable) private$.interpret_effect_size(abs(effect_result$effect_size))
                        else if (!is.null(effect_result$error)) effect_result$error else .("Unable to calculate")
                    effect_rows[[length(effect_rows) + 1L]] <<- list(comparison = .safeCellText(comp_label),
                        effect_size = effect_result$effect_size, ci_lower = effect_result$ci_lower,
                        ci_upper = effect_result$ci_upper, interpretation = interpretation)
                    ""
                }

                for (i in 1:(n_groups - 1)) {
                    for (j in (i + 1):n_groups) {
                        comparison_count <- comparison_count + 1
                        private$.checkpoint_with_progress(
                            .("Computing effect sizes"),
                            comparison_count,
                            total_comparisons,
                            flush = FALSE
                        )

                        group1_data <- data[data[[group_var]] == groups[i], y_var]
                        group2_data <- data[data[[group_var]] == groups[j], y_var]

                        base_label <- .pasteT(.("{first} vs {second}"), first = groups[i], second = groups[j])
                        if (effect_type == "glass_delta") {
                            res_g1 <- private$.calculate_effect_size(group1_data, group2_data, "glass_delta")
                            res_g2 <- private$.calculate_effect_size(group1_data, group2_data, "glass_delta_g2")
                            html <- paste0(
                                html,
                                append_es_row(.pasteT(.("{comparison} (ref: {group} SD)"), comparison = base_label, group = groups[i]), res_g1),
                                append_es_row(.pasteT(.("{comparison} (ref: {group} SD)"), comparison = base_label, group = groups[j]), res_g2)
                            )
                        } else {
                            effect_result <- private$.calculate_effect_size(
                                group1_data, group2_data, effect_type
                            )
                            html <- paste0(html, append_es_row(base_label, effect_result))
                        }
                    }
                }

                laid_out <- names(private$.fixedNativeRows()$effectSizeTable)
                keys <- if (!is.null(laid_out)) {
                    id <- function(pairs) paste(match(pairs$a, all_groups), match(pairs$b, all_groups), match(pairs$ref, all_groups))
                    all_groups <- private$.groupLevels(group_var)
                    laid_out[match(id(private$.effectPairs(groups)), id(private$.effectPairs(all_groups)))]
                }
                private$.writeNativeRows("effectSizeTable", effect_rows, keys,
                                         absent = .("At least one of these two groups has no usable values."))
                html <- paste0(
                    html,
                    "<p style='font-size: 12px; color: #2e7d32; margin-top: 10px;'>",
                    "<em>", .("Magnitude bands follow Cohen (1988): |d| < 0.20 negligible, 0.20-0.49 small, 0.50-0.79 medium, >= 0.80 large. Confidence intervals use a large-sample normal (z) approximation and may be too narrow for small samples; interpret with caution when group sizes are small."), "</em>",
                    "</p>"
                )
                return(paste0(private$.poolingNote(x_var, group_var), html))
            },
            .calculate_effect_size = function(group1, group2, type) {
                group1 <- group1[is.finite(group1)]
                group2 <- group2[is.finite(group2)]
                n1 <- length(group1)
                n2 <- length(group2)
                if (n1 < 2 || n2 < 2) {
                    return(list(
                        effect_size = NA,
                        ci_lower = NA,
                        ci_upper = NA,
                        error = .("Each group requires at least 2 observations to estimate standard deviation")
                    ))
                }
                mean1 <- mean(group1, na.rm = TRUE)
                mean2 <- mean(group2, na.rm = TRUE)
                sd1 <- stats::sd(group1, na.rm = TRUE)
                sd2 <- stats::sd(group2, na.rm = TRUE)

                # Initialize effect_size and se
                effect_size <- NA
                se <- NA

                if (type == "cohens_d") {
                    # Pooled standard deviation with zero guard
                    pooled_sd <- sqrt(((n1 - 1) * sd1^2 + (n2 - 1) * sd2^2) / (n1 + n2 - 2))

                    if (pooled_sd == 0 || is.na(pooled_sd) || is.infinite(pooled_sd)) {
                        # Return NA if pooled SD is invalid
                        return(list(
                            effect_size = NA,
                            ci_lower = NA,
                            ci_upper = NA,
                            error = .("Zero or invalid pooled standard deviation - groups may have no variation")
                        ))
                    }

                    effect_size <- (mean1 - mean2) / pooled_sd
                    # Standard error for Cohen's d
                    se <- sqrt((n1 + n2) / (n1 * n2) + effect_size^2 / (2 * (n1 + n2)))
                } else if (type == "hedges_g") {
                    # Hedges' g includes small sample correction
                    pooled_sd <- sqrt(((n1 - 1) * sd1^2 + (n2 - 1) * sd2^2) / (n1 + n2 - 2))

                    if (pooled_sd == 0 || is.na(pooled_sd) || is.infinite(pooled_sd)) {
                        return(list(
                            effect_size = NA,
                            ci_lower = NA,
                            ci_upper = NA,
                            error = .("Zero or invalid pooled standard deviation - groups may have no variation")
                        ))
                    }

                    d <- (mean1 - mean2) / pooled_sd
                    # Small sample correction factor
                    J <- 1 - (3 / (4 * (n1 + n2 - 2) - 1))
                    effect_size <- d * J
                    # Scale the entire approximate standard error by the correction J.
                    se <- J * sqrt((n1 + n2) / (n1 * n2) + d^2 / (2 * (n1 + n2)))
                } else if (type == "glass_delta") {
                    # Glass's delta standardized by Group 1 (baseline/control) SD
                    if (sd1 == 0 || is.na(sd1) || is.infinite(sd1)) {
                        return(list(
                            effect_size = NA,
                            ci_lower = NA,
                            ci_upper = NA,
                            error = .("Zero or invalid control group standard deviation - control group may have no variation")
                        ))
                    }

                    effect_size <- (mean1 - mean2) / sd1
                    se <- if (n1 > 1)
                        sqrt(1 / n1 + sd2^2 / (n2 * sd1^2) +
                             effect_size^2 / (2 * (n1 - 1)))
                    else NA_real_
                } else if (type == "glass_delta_g2") {
                    # Glass's delta standardized by Group 2 SD
                    if (sd2 == 0 || is.na(sd2) || is.infinite(sd2)) {
                        return(list(
                            effect_size = NA,
                            ci_lower = NA,
                            ci_upper = NA,
                            error = .("Zero or invalid control group standard deviation - control group may have no variation")
                        ))
                    }

                    effect_size <- (mean1 - mean2) / sd2
                    se <- if (n2 > 1)
                        sqrt(sd1^2 / (n1 * sd2^2) + 1 / n2 +
                             effect_size^2 / (2 * (n2 - 1)))
                    else NA_real_
                }

                # Calculate confidence intervals using constants
                z_value <- stats::qnorm(1 - (1 - private$.constants$CONFIDENCE_LEVEL) / 2) # 1.96 for 95% CI

                if (is.na(se) || is.infinite(se)) {
                    return(list(
                        effect_size = effect_size,
                        ci_lower = NA,
                        ci_upper = NA,
                        error = .("Invalid standard error calculation")
                    ))
                }

                ci_lower <- effect_size - z_value * se
                ci_upper <- effect_size + z_value * se

                return(list(
                    effect_size = effect_size,
                    ci_lower = ci_lower,
                    ci_upper = ci_upper
                ))
            },
            .interpret_effect_size = function(es) {
                # Cohen's bands describe MAGNITUDE, so take the absolute value
                # here rather than relying on every caller to do it. Comparing a
                # SIGNED effect size against 0.2 / 0.5 / 0.8 classifies d = -1.5
                # and d = -0.9 as "Negligible" while +0.9 is "Large" - the sign is
                # only which group was named first. Today the single caller
                # already passes abs(), so this was latent rather than live; the
                # guard is here so a second caller cannot reintroduce it.
                if (is.null(es) || length(es) == 0 || is.na(es) || !is.finite(es))
                    return(.("Not estimable"))
                a <- abs(es)
                if (a < 0.2) {
                    return(.("Negligible"))
                } else if (a < 0.5) {
                    return(.("Small"))
                } else if (a < 0.8) {
                    return(.("Medium"))
                } else {
                    return(.("Large"))
                }
            },
            # A refused change analysis is one notice and blank cells, never an amber Html box; "<div></div>"
            # shows nothing in jamovi.
            .changeNotComputed = function(msg) {
                private$.addAnalysisNote(msg)
                list(html = "<div></div>", summary = NULL)
            },
            .generate_change_analysis = function(data, y_var, x_var, id_var, baseline_group, threshold,
                                                 arm_var = NULL) {
                private$.resetNativeTable("changeSummaryTable", clear_notes = TRUE)
                private$.resetNativeTable("responseTable", clear_notes = TRUE)
                # Change scores keep the original scale (prep$change_source) even with the log transform
                # on, unlike every other table; say which scale (module audit 2026-12-07).
                scale_note <- if (isTRUE(self$options$log_transform) &&
                                  !identical(self$options$outlier_method, "none"))
                    .("Change scores and responder percentages use the original values of every complete case: the log transform and the outlier handling apply to the plot and the other tables, not to change.")
                    else if (isTRUE(self$options$log_transform))
                    .("Log transform Y-axis is on, but change scores and responder percentages use the original (untransformed) values.")
                    else if (!identical(self$options$outlier_method, "none"))
                    .("Change scores and responder percentages use the original values of every complete case: the outlier handling applies to the plot and the other tables, not to change.")
                    else NULL
                self$results$changeSummaryTable$setNote("scale", scale_note, init = FALSE)
                self$results$responseTable$setNote("scale", scale_note, init = FALSE)
                if (is.null(id_var) || id_var == "" || is.null(baseline_group) || baseline_group == "") {
                    return(private$.changeNotComputed(
                        .("Change analysis requires both a longitudinal ID variable and a baseline group specification.")))
                }

                original_n <- nrow(data)
                change_input <- data.frame(.id = data[[id_var]], .visit = data[[x_var]],
                                           .outcome = data[[y_var]])
                arm_levels <- NULL
                if (!is.null(arm_var) && arm_var %in% names(data)) {
                    change_input$.arm <- as.character(data[[arm_var]])
                    arm_levels <- levels(as.factor(data[[arm_var]]))
                }
                valid_rows <- !is.na(as.character(change_input$.id)) &
                    !is.na(as.character(change_input$.visit)) & is.finite(change_input$.outcome)
                complete_data <- change_input[valid_rows, , drop = FALSE]
                excluded_n <- original_n - nrow(complete_data)

                if (excluded_n > 0) {
                    self$results$changeSummaryTable$setNote("excluded", .fmt(
                        .("{excluded} of {total} observations ({pct}%) were excluded because the subject ID, group or outcome value was missing."),
                        excluded = excluded_n, total = original_n,
                        pct = round((excluded_n / original_n) * 100, 1)), init = FALSE)
                }

                if (!baseline_group %in% unique(complete_data$.visit)) {
                    return(private$.changeNotComputed(.fmt(
                        .("Baseline group '{group}' was not found in the complete data. Available groups: {available}."),
                        group = baseline_group,
                        available = paste(unique(complete_data$.visit), collapse = ", "))))
                }

                if (anyDuplicated(complete_data[c(".id", ".visit")]) > 0) {
                    return(private$.changeNotComputed(
                        .("Change scores require one observation per subject and time point. Resolve duplicate subject/time records before analysis.")))
                }

                id_counts <- table(complete_data$.id)
                if (all(id_counts == 1)) {
                    return(private$.changeNotComputed(
                        .("No repeated observations found in complete data. Change analysis requires subjects with multiple measurements.")))
                }

                if (is.character(complete_data$.visit)) {
                    complete_data$.visit <- factor(complete_data$.visit, levels = unique(complete_data$.visit))
                } else {
                    complete_data$.visit <- droplevels(as.factor(complete_data$.visit))
                }
                x_lvls <- levels(complete_data$.visit)
                level_index <- stats::setNames(seq_along(x_lvls), x_lvls)
                baseline_data <- complete_data[complete_data$.visit == baseline_group, , drop = FALSE]
                # For 2-level time factors (e.g. alphabetical "Post"/"Pre" or "After"/"Before"),
                # always treat the non-baseline level as follow-up regardless of factor order.
                if (length(x_lvls) == 2L && baseline_group %in% x_lvls) {
                    followup_data <- complete_data[complete_data$.visit != baseline_group, , drop = FALSE]
                } else {
                    if (baseline_group %in% x_lvls && level_index[[baseline_group]] > 1L) {
                        earlier <- x_lvls[seq_len(level_index[[baseline_group]] - 1L)]
                        private$.addAnalysisNote(sprintf(
                            .("Change score analysis follows factor order for '%s': level(s) preceding '%s' (%s) were not treated as follow-up. Reorder factor levels if chronological order differs."),
                            x_var, baseline_group, paste(earlier, collapse = ", ")
                        ))
                    }
                    followup_data <- complete_data[
                        level_index[as.character(complete_data$.visit)] > level_index[[baseline_group]],
                        , drop = FALSE]
                    # Default (alphabetical) levels put "Week12" before "Week4", so the
                    # "last" follow-up would silently be Week4. Flag non-chronological
                    # numbering among the follow-up levels.
                    later_lvls <- x_lvls[level_index > level_index[[baseline_group]]]
                    later_num <- suppressWarnings(as.numeric(
                        sub("^[^0-9]*([0-9]+(\\.[0-9]+)?).*$", "\\1", later_lvls)))
                    if (length(later_lvls) >= 2L && !anyNA(later_num) && is.unsorted(later_num)) {
                        private$.addAnalysisNote(sprintf(
                            .("The follow-up levels of '%s' are not in numeric order (%s), so the last level in factor order ('%s') was used as follow-up. Reorder the levels chronologically if that is not the final time point."),
                            x_var, paste(later_lvls, collapse = ", "), later_lvls[length(later_lvls)]))
                    }
                }

                if (nrow(baseline_data) == 0 || nrow(followup_data) == 0) {
                    return(private$.changeNotComputed(
                        .("Insufficient baseline or follow-up observations to compute change scores. Check that the baseline group name matches and that follow-up levels follow it in factor order.")))
                }

                baseline_by_id <- dplyr::transmute(baseline_data, .id = .data$.id,
                                                  baseline_value = .data$.outcome)

                followup_scored <- dplyr::mutate(
                    followup_data,
                    .time_index = level_index[as.character(.data$.visit)]
                )
                followup_ordered <- dplyr::arrange(
                    dplyr::group_by(followup_scored, .data$.id),
                    .data$.time_index
                )
                followup_last <- dplyr::ungroup(dplyr::slice_tail(followup_ordered, n = 1))
                followup_by_id <- dplyr::transmute(
                    followup_last,
                    .id = .data$.id,
                    followup_group = as.character(.data$.visit),
                    followup_value = .data$.outcome
                )

                paired_data <- dplyr::inner_join(baseline_by_id, followup_by_id, by = ".id")
                if (nrow(paired_data) == 0) {
                    return(private$.changeNotComputed(
                        .("No paired observations found for change analysis in complete data.")))
                }

                direction_label <- if (threshold >= 0) "increase" else "decrease"
                threshold_fraction <- if (threshold == 0) 0 else (abs(threshold) - 1e-9) / 100

                responders <- dplyr::mutate(
                    paired_data,
                    change_score = .data$followup_value - .data$baseline_value,
                    # Compare in the measurement units to avoid dividing by a tiny baseline.
                    target_change = abs(.data$baseline_value) * threshold_fraction,
                    responder = ifelse(
                        .data$baseline_value == 0,
                        NA,
                        if (threshold >= 0) {
                            .data$change_score >= .data$target_change
                        } else {
                            .data$change_score <= -.data$target_change
                        }
                    ),
                    # Named by DIRECTION, not by benefit. These were
                    # "improver"/"decliner", which assumes higher = better -
                    # false for tumour size, pain scores, LDL, turnaround
                    # time and most biomarkers, where an increase is the
                    # patient getting worse. The counts are identical; only
                    # the claim attached to them changes. The Responders row
                    # above IS direction-aware, because its threshold is
                    # signed.
                    increased = .data$change_score > 0,
                    decreased = .data$change_score < 0,
                    stable = .data$change_score == 0
                )

                n_total <- nrow(responders)
                n_evaluable <- sum(!is.na(responders$responder))
                n_responders <- sum(responders$responder, na.rm = TRUE)
                n_improvers <- sum(responders$increased, na.rm = TRUE)
                n_decliners <- sum(responders$decreased, na.rm = TRUE)
                n_stable <- sum(responders$stable, na.rm = TRUE)

                mean_change <- mean(responders$change_score)
                median_change <- stats::median(responders$change_score)
                sd_change <- stats::sd(responders$change_score)

                threshold_label <- paste0(ifelse(threshold >= 0, ">=", "<="), threshold)

                # One block of rows per subset: all paired subjects, then each arm.
                change_row <- function(r) list(n = nrow(r), mean = mean(r$change_score),
                    median = stats::median(r$change_score), sd = stats::sd(r$change_score))
                response_rows <- function(r) {
                    tot <- nrow(r)
                    ev <- sum(!is.na(r$responder))
                    pct <- function(count, den) if (den > 0) count / den else NA_real_
                    cnt <- c(sum(r$responder, na.rm = TRUE), sum(r$increased), sum(r$decreased), sum(r$stable))
                    list(
                        responders = list(category = paste0(.('Responders'), " (", threshold_label, "% change)"),
                            n = cnt[1], denominator = ev, percent = pct(cnt[1], ev)),
                        increased = list(category = .("Increased from baseline"), n = cnt[2],
                            denominator = tot, percent = pct(cnt[2], tot)),
                        decreased = list(category = .("Decreased from baseline"), n = cnt[3],
                            denominator = tot, percent = pct(cnt[3], tot)),
                        stable = list(category = .("Stable"), n = cnt[4],
                            denominator = tot, percent = pct(cnt[4], tot)))
                }
                arm_label <- if (".arm" %in% names(complete_data)) list(arm = .("All")) else list()

                arm_of_id <- NULL
                if (".arm" %in% names(complete_data)) {
                    paired_arms <- complete_data[as.character(complete_data$.id) %in% as.character(responders$.id), , drop = FALSE]
                    arms_per_id <- tapply(paired_arms$.arm, as.character(paired_arms$.id),
                                          function(a) length(unique(a)))
                    if (any(arms_per_id > 1L)) {
                        private$.addAnalysisNote(sprintf(
                            .("Change scores are not split by '%s': it changes within subjects, so it is not an arm."),
                            arm_var))
                    } else {
                        arm_of_id <- tapply(complete_data$.arm, as.character(complete_data$.id), `[`, 1L)
                    }
                }

                private$.writeNativeRows("changeSummaryTable",
                    list(c(arm_label, change_row(responders))), keys = "change")
                # Name the follow-up level(s) the change was actually computed against.
                fu_used <- table(factor(responders$followup_group, levels = x_lvls))
                fu_used <- fu_used[fu_used > 0]
                fu_text <- paste0(names(fu_used), " (n = ", as.integer(fu_used), ")", collapse = ", ")
                # release review 2026-12-06 [LOW]: the default +20 counts an INCREASE as a response; say so,
                # and how to count decreases (tumour size, most biomarkers). Default kept for saved analyses.
                # module audit 2026-12-07 [LOW]: at threshold 0 an unchanged value counts as a responder;
                #   say so instead of "increased by at least 0%".
                self$results$responseTable$setNote("direction", if (threshold == 0)
                    .("Responder: a value at or above its baseline (threshold 0%), so unchanged values count as responders. Where a decrease is the response, enter a negative threshold such as -30.")
                    else if (threshold > 0) .fmt(
                    .("Responder: a value that increased by at least {t}% of the absolute baseline. Where a decrease is the response (e.g. tumor size, most biomarkers), enter a negative threshold such as -30 to count decreases."),
                    t = threshold) else .fmt(
                    .("Responder: a value that decreased by at least {t}% of the absolute baseline."),
                    t = abs(threshold)), init = FALSE)
                self$results$changeSummaryTable$setNote("followup", sprintf(
                    .("Change = follow-up minus baseline ('%s'). Follow-up level(s) used: %s."),
                    .safeNoteText(baseline_group), .safeNoteText(fu_text)), init = FALSE)
                overall <- response_rows(responders)
                private$.writeNativeRows("responseTable",
                    unname(lapply(overall, function(r) c(arm_label, r))), keys = names(overall))
                if (!is.null(arm_of_id)) {
                    blank <- function(r) lapply(r, function(v)
                        if (length(v) == 1L && !is.character(v) && is.atomic(v) && is.na(v)) "" else v)
                    arm_of <- unname(arm_of_id[as.character(responders$.id)])
                    for (lvl in intersect(arm_levels, arm_of)) {
                        sub <- responders[arm_of == lvl, , drop = FALSE]
                        .fillRow(self$results$changeSummaryTable, paste0("change:", lvl),
                                 blank(c(list(arm = .safeCellText(lvl)), change_row(sub))))
                        rr <- response_rows(sub)
                        for (key in names(rr))
                            .fillRow(self$results$responseTable, paste0(key, ":", lvl),
                                     blank(c(list(arm = .safeCellText(lvl)), rr[[key]])))
                    }
                }
                if (length(arm_label))
                    private$.footnoteArms(arm_var, if (!is.null(arm_of_id)) intersect(arm_levels, arm_of))
                html <- paste0(
                    "<p><strong>", .("Baseline group:"), "</strong> ", htmltools::htmlEscape(baseline_group),
                    "; <strong>", .("Response threshold:"), "</strong> ", threshold_label, "%.</p>",
                    "<p><strong>", .("Follow-up level(s) used:"), "</strong> ", htmltools::htmlEscape(fu_text), "</p>",
                    "<p style='font-size: 12px; margin-top: 15px;'>",
                    "<em>", .("Analysis uses each subject\u2019s last available level after baseline, according to the group factor order. Change = follow-up minus baseline; percent change = 100 \u00d7 change / absolute baseline. Zero baselines are excluded from the response percentage denominator. These thresholds describe change and do not establish clinical benefit."), "</em>",
                    "</p>"
                )

                summary <- list(
                    baseline_group = baseline_group,
                    n_total = n_total,
                    n_responders = n_responders,
                    n_evaluable = n_evaluable,
                    n_improvers = n_improvers,
                    n_decliners = n_decliners,
                    n_stable = n_stable,
                    mean_change = mean_change,
                    median_change = median_change,
                    sd_change = sd_change,
                    direction = direction_label,
                    threshold = threshold
                )

                return(list(html = html, summary = summary))
            },
            .populationLabel = function(pop_type) {
                switch(pop_type,
                    "itt" = .("Intention-to-Treat"),
                    "pp" = .("Per-Protocol"),
                    "mitt" = .("Modified ITT"),
                    "at" = .("As-Treated"),
                    pop_type)
            },
            .generate_clinical_report = function(data, y_var, x_var, pop_type, fill_var = NULL) {
                pop_label <- private$.populationLabel(pop_type)
                group_var <- if (!is.null(fill_var) && fill_var != "" && fill_var %in% names(data)) fill_var else x_var

                # The Analysis Population option selects a LABEL. It performs no
                # filtering and no reclassification - the analysis is whatever
                # rows were supplied, minus every row dropped for missing values
                # (and minus outliers if that option is on).
                #
                # That matters most for the ITT label, because a complete-case
                # analysis is by definition NOT intention-to-treat: ITT keeps all
                # randomised participants, including those with missing outcomes.
                # Stamping "Intention-to-Treat" on a figure whose incomplete rows
                # were silently discarded is a claim the analysis cannot support,
                # so state what was actually analysed; .run() flags the contradiction in a notice.
                n_supplied <- tryCatch(nrow(self$data), error = function(e) NA_integer_)
                n_analysed <- nrow(data)
                n_dropped <- if (is.na(n_supplied)) NA_integer_ else n_supplied - n_analysed

                pop_caveat <- paste0(
                    "<p style='font-size:12px;color:#1565c0;margin-top:4px;'><em>",
                    .("This label is your declaration about the dataset you supplied; the analysis does not construct or verify the population. No rows are added, removed or reassigned by this setting."),
                    "</em></p>")

                mean_sd_label <- if (isTRUE(self$options$log_transform))
                    .("Overall mean (SD) on the log scale:") else .("Overall mean (SD):")

                html <- paste0(
                    "<div style='background-color: rgba(33, 152, 239, 0.13); padding: 20px; border-radius: 8px; margin-bottom: 20px; color: inherit;'>",
                    "<h3 style='color: #1565c0; margin-top: 0;'> ", .("Clinical Analysis Report"), "</h3>",
                    "<h4>", .("Study Population"), "</h4>",
                    "<p>", .("Analysis population as declared:"), " <strong>", pop_label, "</strong>",
                    if (!is.na(n_dropped)) paste0(
                        " - ",
                        sprintf(.("%d of %d supplied rows analyzed"), n_analysed, n_supplied)) else "",
                    "</p>",
                    pop_caveat,
                    "<p>", .("Total N:"), " <strong>", nrow(data), "</strong></p>",
                    "<h4>", .("Primary Outcome"), "</h4>",
                    "<p>", .("Variable:"), " <strong>", htmltools::htmlEscape(y_var), "</strong></p>",
                    "<p>", .("Measurement type: Continuous"), "</p>",
                    "<h4>", .("Statistical Summary"), "</h4>",
                    "<p>", .("Number of groups:"), " <strong>", length(levels(droplevels(as.factor(data[[group_var]])))), "</strong></p>",
                    "<p>", mean_sd_label, " <strong>",
                    .jjMeasurementText(mean(data[[y_var]], na.rm = TRUE), .("not estimable")), " (",
                    .jjMeasurementText(stats::sd(data[[y_var]], na.rm = TRUE), .("not estimable")), ")</strong></p>",
                    "</div>"
                )

                return(html)
            },
            .generate_methods_text = function(options, data = NULL) {
                html <- paste0(
                    "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 20px; border-radius: 8px; margin-bottom: 20px; color: inherit;'>",
                    "<h3 style='color: #495057; margin-top: 0;'> ", .("Methods Section"), "</h3>",
                    "<p style='text-align: justify;'>",
                    .("Data were visualized using advanced raincloud plots, which combine violin plots, boxplots, and individual data points to provide a comprehensive view of data distributions."),
                    " "
                )

                # Add specific methods based on options
                if (options$log_transform) {
                    log_off <- if (!is.null(private$.log_offset)) private$.log_offset else 0
                    if (log_off > 0) {
                        html <- paste0(html, .fmt(.("Values were natural-log transformed prior to analysis using log(y + {offset})."), offset = log_off), " ")
                    } else {
                        html <- paste0(html, .("Values were natural-log transformed prior to analysis using log(y)."), " ")
                    }
                }

                if (options$outlier_method != "none") {
                    outlier_label <- switch(options$outlier_method,
                        "winsorize" = .("5th/95th percentile Winsorization across the pooled sample"),
                        "trim" = .("5th/95th percentile trimming across the pooled sample"),
                        "iqr" = .("1.5 x IQR filtering across the pooled sample"),
                        options$outlier_method
                    )
                    html <- paste0(
                        html, .fmt(.("Outliers were handled using {method}."), method = htmltools::htmlEscape(as.character(outlier_label))), " "
                    )
                }

                omitted_reason <- if (!is.null(data) && private$.hasRepeatedSubjects(data)) {
                    .("subject IDs repeat and independent-group inference is inappropriate")
                } else if (!is.null(data)) {
                    group_var <- if (!is.null(options$fill_var) && nzchar(options$fill_var)) options$fill_var else options$x_var
                    if (length(unique(data[[group_var]])) < 2L) .("fewer than two groups are available") else .("the requested estimate was not estimable")
                } else {
                    .("no completed inferential result is available")
                }
                if (isTRUE(options$show_comparisons)) {
                    comparison <- private$.comparison_results
                    if (!is.null(comparison) && is.finite(comparison$p_value)) {
                        html <- paste0(html, .fmt(.("Between-group comparisons were evaluated using the {method}."), method = htmltools::htmlEscape(comparison$method)), " ")
                    } else {
                        html <- paste0(html, .fmt(.("Between-group comparisons were not computed because {reason}."), reason = omitted_reason), " ")
                    }
                }

                if (isTRUE(options$show_effect_size)) {
                    es_label <- switch(options$effect_size_type,
                        "cohens_d" = "Cohen's d",
                        "hedges_g" = "Hedges' g",
                        "glass_delta" = "Glass's delta",
                        options$effect_size_type
                    )
                    completed <- private$.effect_size_summary
                    if (!is.null(completed) && completed$n > 0L) {
                        es_safe <- htmltools::htmlEscape(as.character(es_label))
                        html <- paste0(html, if (completed$n_ci == completed$n) {
                            .fmt(.("{n} standardized pairwise effect-size estimate(s) were calculated using {method} with large-sample normal 95% confidence intervals."),
                                 n = completed$n, method = es_safe)
                        } else {
                            .fmt(.("{n} standardized pairwise effect-size estimate(s) were calculated using {method}; a large-sample normal 95% confidence interval was estimable for {nCi} estimate(s)."),
                                 n = completed$n, method = es_safe, nCi = completed$n_ci)
                        }, " ")
                    } else {
                        html <- paste0(html, .fmt(.("Independent-group effect sizes were not computed because {reason}."), reason = omitted_reason), " ")
                    }
                }

                html <- paste0(
                    html,
                    .fmt(.("Statistical analyses were performed using R version {major}.{minor} with the jamovi jjstatsplot module."),
                         major = R.version$major, minor = R.version$minor),
                    "</p></div>"
                )

                return(html)
            },
            .apply_journal_theme = function(p, journal_style, ggtheme = NULL) {
                if (journal_style == "nature") {
                    p <- p + ggplot2::theme_minimal() +
                        ggplot2::theme(
                            plot.title = ggplot2::element_text(size = 10, face = "bold"),
                            axis.title = ggplot2::element_text(size = 9),
                            axis.text = ggplot2::element_text(size = 8),
                            legend.title = ggplot2::element_text(size = 9),
                            legend.text = ggplot2::element_text(size = 8),
                            legend.position = "bottom"
                        )
                } else if (journal_style == "nejm") {
                    p <- p + ggplot2::theme_classic() +
                        ggplot2::theme(
                            plot.title = ggplot2::element_text(size = 12, face = "bold"),
                            axis.title = ggplot2::element_text(size = 10),
                            axis.text = ggplot2::element_text(size = 9),
                            legend.position = "right"
                        )
                } else if (journal_style == "lancet") {
                    p <- p + ggplot2::theme_bw() +
                        ggplot2::theme(
                            plot.title = ggplot2::element_text(size = 11, face = "bold"),
                            axis.title = ggplot2::element_text(size = 10),
                            panel.grid.minor = ggplot2::element_blank()
                        )
                } else if (journal_style == "jama") {
                    p <- p + ggplot2::theme_light() +
                        ggplot2::theme(
                            plot.title = ggplot2::element_text(size = 11),
                            axis.title = ggplot2::element_text(size = 10, face = "bold"),
                            panel.border = ggplot2::element_rect(color = "black", linewidth = 1)
                        )
                } else {
                    # Default theme: honor jamovi's theme styling from ggtheme without
                    # applying jmvcore's discrete Scale elements (which would overwrite
                    # trial_arms fill labels or continuous covariate viridis scales).
                    base_theme <- if (inherits(ggtheme, "theme")) {
                        ggtheme
                    } else if (is.list(ggtheme)) {
                        th_parts <- Filter(function(el) inherits(el, "theme"), ggtheme)
                        if (length(th_parts) > 0) th_parts else ggplot2::theme_minimal()
                    } else {
                        ggplot2::theme_minimal()
                    }
                    p <- p + base_theme +
                        ggplot2::theme(
                            plot.title = ggplot2::element_text(size = 14, face = "bold", hjust = 0.5),
                            axis.title = ggplot2::element_text(size = 12),
                            legend.position = "bottom"
                        )
                }

                return(p)
            },
            .generate_missing_data_info = function(original_data, analysis_data, required_vars) {
                n_original <- nrow(original_data)
                n_analysis <- nrow(analysis_data)
                valid_req <- intersect(required_vars, names(original_data))
                n_incomplete <- if (length(valid_req) > 0) {
                    n_original - sum(stats::complete.cases(original_data[valid_req])) + private$.n_nonfinite
                } else {
                    n_original - n_analysis
                }
                n_outliers <- if (!is.null(private$.n_outliers_removed)) private$.n_outliers_removed else 0L

                # Calculate missing data by variable
                missing_info <- list()
                # module audit 2026-12-07 [LOW]: fill every row the table scaffolds (an ID variable the
                #   analysis does not need was left at "."), not only the variables the analysis uses.
                table_vars <- unname(as.character(unlist(self$results$missingDataTable$rowKeys)))
                for (var in unique(c(required_vars, table_vars))) {
                    if (var %in% names(original_data)) {
                        n_missing <- sum(is.na(original_data[[var]]))
                        pct_missing <- n_missing / n_original
                        missing_info[[var]] <- list(n_missing = n_missing, pct_missing = pct_missing)
                    }
                }

                outlier_line <- if (n_outliers > 0) {
                    paste0(
                        "<p><strong>", .("Excluded (outliers):"), "</strong> ", n_outliers, " ", .("observations"), " (",
                        round((n_outliers / n_original) * 100, 1), "%)</p>"
                    )
                } else {
                    ""
                }

                html <- paste0(
                    "<div style='margin-top: 20px;'>",
                    "<h3 style='margin-top: 0;'> ", .("Missing Data Information"), "</h3>",
                    "<h4>", .("Data Exclusions"), "</h4>",
                    "<p><strong>", .("Original dataset:"), "</strong> ", n_original, " ", .("observations"), "</p>",
                    "<p><strong>", .("Analysis dataset:"), "</strong> ", n_analysis, " ", .("observations"), "</p>",
                    "<p><strong>", .("Excluded (incomplete):"), "</strong> ", n_incomplete, " ", .("observations"), " (",
                    round((n_incomplete / n_original) * 100, 1), "%)</p>",
                    outlier_line
                )

                missing_rows <- lapply(names(missing_info), function(variable) {
                    info <- missing_info[[variable]]
                    list(variable = .safeCellText(variable), n = info$n_missing, percent = info$pct_missing)
                })
                private$.writeNativeRows("missingDataTable", missing_rows, keys = names(missing_info))
                unused_vars <- setdiff(names(missing_info), required_vars)
                self$results$missingDataTable$setNote("unused", if (length(unused_vars) > 0L)
                    .fmt(.("Not required by the selected outputs, so its missing values excluded no rows: {vars}."),
                         vars = paste(.safeNoteText(unused_vars), collapse = ", ")) else NULL, init = FALSE)

                html <- paste0(
                    html,
                    "<p style='font-size: 12px; margin-top: 15px;'>",
                    "<em>", .("Complete case analysis performed. Observations with missing values in any required variable were excluded."), "</em>",
                    "</p></div>"
                )

                return(html)
            },
            .add_p_values = function(p, data, y_var, x_var, position, stats = NULL) {
                if (is.null(stats) && !is.null(private$.comparison_results)) {
                    stats <- private$.comparison_results
                }
                if (is.null(stats) || is.null(position) || position == "none") {
                    return(p)
                }

                p_txt <- if (is.null(stats$p_value) || !is.finite(stats$p_value) || identical(stats$label, "NA")) {
                    .("p not estimable")
                } else {
                    paste0("p ", if (startsWith(as.character(stats$label), "<")) "" else "= ", stats$label)
                }
                # release 1.2.1 (2026-12-21) [LOW]: name the test, so an omnibus rank test is not
                #   read as a pairwise or parametric result.
                label <- if (!is.null(stats$method) && nzchar(stats$method))
                    paste0(stats$method, ": ", p_txt) else p_txt
                fill_var <- self$options$fill_var
                if (!is.null(fill_var) && nzchar(fill_var) && !identical(fill_var, x_var))
                    label <- paste0(label, " (", fill_var, ")")
                if (position == "above") {
                    y_max <- max(data[[y_var]], na.rm = TRUE)
                    y_pos <- y_max + diff(range(data[[y_var]], na.rm = TRUE)) * 0.1
                    p <- p + ggplot2::annotate(
                        "text",
                        x = mean(seq_along(levels(droplevels(as.factor(data[[x_var]]))))),
                        y = y_pos,
                        label = label,
                        size = 3,
                        fontface = "italic"
                    )
                } else if (position == "legend") {
                    current_caption <- if (!is.null(p$labels$caption)) p$labels$caption else ""
                    caption_text <- trimws(paste(current_caption, label))
                    p <- p + ggplot2::labs(caption = caption_text)
                } else if (position == "table") {
                    # Already displayed via comparison table, nothing to add to plot
                    return(p)
                }

                return(p)
            },
            .format_p_value = function(p_value) {
                if (is.na(p_value)) {
                    return("NA")
                }
                if (p_value < 0.001) {
                    return("< 0.001")
                }
                near05 <- .jjPValueNearCutoff(p_value, 0.05, 3L)
                if (!is.null(near05)) {
                    return(as.numeric(near05))
                }
                round(p_value, 3)
            }
        )
    )
}
