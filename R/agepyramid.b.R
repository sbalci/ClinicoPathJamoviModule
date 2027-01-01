#' @title Age Pyramid
#' @description Generates an age pyramid plot from the provided data.
#' The function allows customization of bin width (age group granularity) and plot title.
#' It creates a visually appealing plot showing the distribution of age by gender.
#' @importFrom R6 R6Class
#' @import jmvcore
#' @importFrom tidyr complete pivot_wider
#'
#' @seealso [agepyramid()] for the user-facing analysis function and its arguments.
#'
#' @return An \code{R6} class generator object for the \code{agepyramidClass} backend; used internally by the jamovi analysis wrapper and not called directly.

agepyramidClass <- if (requireNamespace("jmvcore")) R6::R6Class(
    "agepyramidClass",
    inherit = agepyramidBase,
    public = list(
        #' @description Validate the R selection before loading columns.
        #' @param noThrow Whether initialization errors are stored in the results.
        init = function(noThrow = FALSE) {
            if (identical(self$status, "none"))
                private$.data <- .descriptivesInput(private$.data, self$options)
            super$init(noThrow = noThrow)
        }
    ),
    private = list(

        # Escape all character options in the jamovi R syntax pane and drop
        # undeclared option names or list payloads (prevents copy-paste syntax
        # injection from crafted strings or .omv files).
        .sourcifyOption = function(option) {
            if (!option$name %in% names(formals(agepyramid)))
                return("")
            if (identical(option$name, "data"))
                return(super$.sourcifyOption(option))
            value <- option$value
            if (is.list(value))
                return("")
            if (is.null(value)) {
                if (option$name %in% c("female", "male"))
                    return(paste0(option$name, " = NULL"))
                return("")
            }
            if (!is.atomic(value) || length(value) != 1L || is.na(value))
                return("")
            if (is.character(value)) {
                if (!is.null(option$default) && identical(value, option$default))
                    return("")
                return(paste0(option$name, " = ", encodeString(value, quote = '"')))
            }
            super$.sourcifyOption(option)
        },

        # Notice collection helpers using shared native jmvcore::Notice rendering
        # (plain text, severity-ordered, deduplicated, hides stale banners on rerun). ====
        .noticeList = list(),
        .checking = FALSE,   # TRUE while .run() validates: a refused run must not show its warnings

        .init = function() {
            if (is.null(self$options$age) || is.null(self$options$gender)) return()
            chosen <- sum(nzchar(c(self$options$female, self$options$male)), na.rm = TRUE)
            # With one gender level chosen, only a variable without other levels is known to be complete.
            single <- chosen == 1L && nlevels(self$data[[self$options$gender]]) == 1L
            if (chosen == 2L || single)
                private$.layoutDataInfo(!is.null(attr(self$data, "jmv-weights", exact = TRUE)), single)
        },

        .addNotice = function(type, title, content) {
            duplicate <- vapply(private$.noticeList, function(notice) {
                identical(notice$type, type) &&
                    identical(notice$title, title) &&
                    identical(notice$content, content)
            }, logical(1))
            if (any(duplicate))
                return()

            private$.noticeList[[length(private$.noticeList) + 1L]] <- list(
                type = type,
                title = title,
                content = content
            )
            if (!private$.checking) private$.renderNotices()
        },

        .renderNotices = function() {
            .renderNativeNotices(self, private$.noticeList)
        },

        # A rejected run shows jamovi's error banner over the previous results; any
        # INFO/WARNING raised before the abort is held back by .checking
        # (e.g. "Some ages could not be used" next to "no valid rows").
        .rejectClean = function(message) jmvcore::reject(message),

        # Show the collected notices and clear the previous results, once a run is
        # accepted or while it waits for a variable or a gender level.
        .startRun = function() {
            private$.checking <- FALSE
            private$.renderNotices()
            private$.clearResults()
        },

        # A run that draws nothing (waiting for a gender level) must not leave
        # the previous run's numbers or narrative on screen.
        # In jamovi clearWith already resets these items when key options change;
        # an analysis object re-run in place gets no clearWith.
        .clearResults = function() {
            .deleteTableRows(self$results$pyramidTable)
            self$results$pyramidTable$setNote("pct", NULL)
            .deleteTableRows(self$results$dataInfo)
            self$results$plot$setState(NULL)
            self$results$plotGGCharts$setState(NULL)
            self$results$summary$setContent(" ")
            self$results$explanations$setContent(" ")
        },

        .renderWelcome = function() {
            esc <- htmltools::htmlEscape
            li <- function(head, body = NULL) {
                paste0("<li><strong>", esc(head), "</strong>",
                       if (is.null(body)) "" else paste0(" ", esc(body)), "</li>")
            }
            self$results$welcome$setContent(paste0(
                "<div style='background-color: rgba(33, 152, 239, 0.13); padding: 20px; border-radius: 8px; border-left: 4px solid #2196F3; color: inherit;'>",
                "<h3 style='color: #4a9eea; margin-top: 0;'>", esc(.("Age Pyramid Analysis")), "</h3>",
                "<p style='font-size: 15px;'>", esc(.("Create demographic visualizations showing age distribution by gender.")), "</p>",
                "<h4 style='color: #4a9eea; margin-bottom: 8px;'>", esc(.("Required Variables:")), "</h4>",
                "<ol style='font-size: 14px; line-height: 1.6;'>",
                li(.("Age:"), .("Continuous numeric variable (e.g., patient age in years)")),
                li(.("Gender:"), .("Categorical variable (typically binary: Male/Female)")),
                li(.("One row per subject:"), .("Each row is counted as one independent individual; deduplicate multiple specimens or visits per patient beforehand.")),
                "</ol>",
                "<h4 style='color: #4a9eea; margin-bottom: 8px;'>", esc(.("Features:")), "</h4>",
                "<ul style='font-size: 14px; line-height: 1.6;'>",
                li(.("Age group presets:"), .("WHO/UN standard five-year groups (0-4, 5-9, ... 85+), WHO abridged with infants separated (<1, 1-4, 5-9, ...), Pediatric (<18), Reproductive (15-49), Geriatric (65+), Life Course, or Custom")),
                li(.("Custom age breaks:"), .("Define your own age boundaries (e.g., 0,18,25,50,65,100)")),
                li(.("Customizable bin width:"), .("Set any fixed width in years for automatic age grouping.")),
                li(.("Empty intermediate age bands:"), .("Optionally retain zero-count bands across age gaps so bimodal distributions keep true spacing.")),
                li(.("Percentages:"), .("Display shares within each gender or of all observations, in both the table and the bars.")),
                li(.("Color palettes:"), .("Standard, jamovi (follow global), Colorblind-friendly, Grayscale, or Custom colors")),
                li(.("Readable age group labels:"), .("Use left-closed demographic bands (e.g., 0-4, 5-9, 85+), so an age on a boundary starts the band named for it.")),
                li(.("Table with counts and percentages")),
                li(.("Gender level selection:"), .("Choose the Female and Male levels explicitly for flexible data structures.")),
                "</ul>",
                "<p style='font-size: 13px; opacity: 0.75; margin-bottom: 0; font-style: italic;'>",
                esc(.("Select your Age and Gender variables to begin.")),
                "</p></div>"
            ))
            # `visible: (!age || !gender)` in the .r.yaml never worked - a
            # leading "!" is not recognized as an expression, so the box stayed
            # on screen (empty) once both variables were chosen. Drive it here.
            self$results$welcome$setVisible(TRUE)
        },

        # Resolve and validate the user-chosen Female / Male gender levels.
        # Returns NULL if an early-return waiting or configuration error was raised.
        .resolveGenderLevels = function(mydata, gender) {
            # Never read from the level NAMES or ORDER: an order fallback reversed
            # the whole pyramid (sides, legend, Female/Male columns) for every
            # c("M", "F") coding. allowNone keeps jamovi from pre-filling both
            # selectors with levels[0]; until they are chosen the levels found are
            # listed and nothing is computed. "" and NA (R callers) count as unset.
            # A vector (R callers) is not one level: it would be recycled in comparisons.
            unset <- function(x) is.null(x) || length(x) != 1L || is.na(x) || !nzchar(x)
            female_level <- if (unset(self$options$female)) NULL else self$options$female
            male_level <- if (unset(self$options$male)) NULL else self$options$male

            # Observed levels only: an unused factor level is not a gender present.
            level_counts <- table(factor(mydata[[gender]], exclude = c(NA, "")))
            level_counts <- level_counts[level_counts > 0L]
            list_levels <- function(counts) {
                if (length(counts) == 0L) return(.("none"))
                shown <- sprintf("%s (n = %d)", names(counts), as.integer(counts))
                if (length(shown) > 10L) shown <- c(shown[1:10], "...")
                paste(shown, collapse = ", ")
            }

            # A chosen level the variable does not have (a stale selection after the
            # variable changed, or a typo) is an error, never a reason to wait or to
            # draw one side empty. Declared-but-unused factor levels are allowed, so a
            # male-only cohort stored with levels F/M can still name both.
            gender_col <- mydata[[gender]]
            declared <- if (is.factor(gender_col)) levels(gender_col) else
                unique(as.character(gender_col[!is.na(gender_col)]))
            for (side in c("female", "male")) {
                chosen <- if (side == "female") female_level else male_level
                if (!is.null(chosen) && !(as.character(chosen) %in% declared)) {
                    msg <- if (side == "female") {
                        .fmt(.("The level '{level}' chosen under 'Female level' is not a level of '{gender}'. Levels available: {levels}."),
                             level = chosen, gender = gender, levels = list_levels(level_counts))
                    } else {
                        .fmt(.("The level '{level}' chosen under 'Male level' is not a level of '{gender}'. Levels available: {levels}."),
                             level = chosen, gender = gender, levels = list_levels(level_counts))
                    }
                    private$.rejectClean(msg)
                }
            }

            # Fail fast when both selectors pick the same level -- BEFORE weight or
            # age filtering so dirty rows cannot stack a Data-Summary warning above
            # this fatal configuration error.
            if (!is.null(female_level) && !is.null(male_level) && identical(as.character(female_level), as.character(male_level))) {
                private$.rejectClean(.fmt(
                    .("The level '{level}' is selected for both sides. Choose two different levels of '{gender}'."),
                    level = female_level, gender = gender))
            }

            if (is.null(female_level) && is.null(male_level)) {
                private$.startRun()
                private$.addNotice(
                    "INFO",
                    .("Choose the Female and Male levels"),
                    paste(c(
                        .fmt(.("Select the level of '{gender}' that identifies female subjects under 'Female level', and the one that identifies male subjects under 'Male level'. They are never read from the level names or their order."), gender = gender),
                        .fmt(.("Levels found: {levels}."), levels = list_levels(level_counts)),
                        if (length(level_counts) == 1L) c(
                            .("For a single-gender cohort, choosing that one level under its own selector is enough."),
                            .("Nothing is drawn until it is chosen."))
                        else .("Nothing is drawn until they are chosen.")), collapse = " "))
                return(NULL)
            }

            if (is.null(female_level) || is.null(male_level)) {
                chosen <- if (is.null(female_level)) male_level else female_level
                others <- level_counts[names(level_counts) != chosen]
                # No other observed level: a single-gender cohort, drawn one-sided below.
                if (length(others) > 0L) {
                    private$.startRun()
                    # One whole sentence per side, so each translates with its own grammar.
                    if (is.null(male_level)) {
                        title <- .("Choose the Male level")
                        ask <- .("'{level}' is set as the female level. Select the level of '{gender}' that identifies male subjects under 'Male level'; it is never filled in from the remaining levels.")
                    } else {
                        title <- .("Choose the Female level")
                        ask <- .("'{level}' is set as the male level. Select the level of '{gender}' that identifies female subjects under 'Female level'; it is never filled in from the remaining levels.")
                    }
                    private$.addNotice(
                        "INFO", title,
                        paste(
                            .fmt(ask, level = chosen, gender = gender),
                            .fmt(.("Other levels found: {levels}."), levels = list_levels(others)),
                            .("Nothing is drawn until it is chosen.")))
                    return(NULL)
                }
            }

            is_single_gender <- is.null(male_level) || is.null(female_level)
            single_gender_label <- if (!is.null(female_level)) female_level else male_level
            list(
                female_level = female_level,
                male_level = male_level,
                is_single_gender = is_single_gender,
                single_gender_label = single_gender_label
            )
        },

        # Extract weights, guard difftime, omit source NAs, filter invalid weights,
        # coerce/filter ages, map standardized Female/Male labels, and reject if 0 rows remain.
        .cleanAndWeightData = function(raw_data, age, gender, female_level, male_level) {
            # Extract native dataset weights BEFORE jmvcore::select(), which drops
            # custom data.frame attributes such as "jmv-weights".
            w_info <- private$.extractWeights(raw_data)
            is_weighted <- isTRUE(w_info$weighted)

            # Refuse difftime columns explicitly: as.numeric(as.character(difftime))
            # strips units such as "days" or "weeks" and would silently bin neonates
            # aged 10-40 days as 10-44 years.
            if (inherits(raw_data[[age]], "difftime")) {
                unit_str <- attr(raw_data[[age]], "units")
                if (is.null(unit_str) || !nzchar(unit_str)) {
                    private$.rejectClean(.fmt(
                        .("'{column}' is a time-difference (difftime) variable with unknown time units, not numeric age in years. Convert it to numeric age in years before running Age Pyramid so time units are not misread as years."),
                        column = age
                    ))
                } else {
                    private$.rejectClean(.fmt(
                        .("'{column}' is a time-difference (difftime) variable in {units}, not numeric age in years. Convert it to numeric age in years before running Age Pyramid so time units are not misread as years."),
                        column = age, units = unit_str
                    ))
                }
            }

            n_initial <- nrow(raw_data)

            # Select and clean the required columns, preserving row indices so
            # source NA omission stays separate from zero/missing weight exclusion.
            mydata <- jmvcore::select(raw_data, c(age, gender))
            # Internal names for the two source columns, so a user column called
            # ".weight" (or "Age", "Gender", "Pop") is never overwritten by a working column.
            names(mydata) <- c(".srcAge", ".srcGender")
            rownames(mydata) <- as.character(seq_len(nrow(mydata)))
            mydata <- jmvcore::naOmit(mydata)
            keep_after_na <- as.integer(rownames(mydata))
            n_source_na <- n_initial - nrow(mydata)
            mydata[[".weight"]] <- w_info$w[keep_after_na]

            # Filter zero or missing weights explicitly when dataset weights are active
            n_invalid_weight <- 0L
            if (is_weighted) {
                keep_w <- !is.na(mydata[[".weight"]]) & mydata[[".weight"]] > 0
                n_invalid_weight <- as.integer(sum(!keep_w))
                mydata <- mydata[keep_w, , drop = FALSE]
                if (n_invalid_weight > 0L) {
                    private$.addNotice(
                        "WARNING",
                        .("Some rows had zero or missing weights"),
                        .fmt(
                            if (n_invalid_weight == 1L) {
                                .("1 observation had a missing or zero weight and was excluded from every count, percentage and bar. The Data Summary lists it under 'Excluded: zero or missing weight'.")
                            } else {
                                .("{n} observations had a missing or zero weight and were excluded from every count, percentage and bar. The Data Summary lists them under 'Excluded: zero or missing weight'.")
                            },
                            n = n_invalid_weight)
                    )
                }
            }

            # Convert age to numeric and gender to factor. Read BOTH source
            # columns before writing the working "Age"/"Gender" columns: a gender
            # variable literally named "Age" was overwritten by the numeric ages
            # before it was read, so every row was then "unrecognized gender".
            age_values <- jmvcore::toNumeric(mydata[[".srcAge"]])
            gender_values <- mydata[[".srcGender"]]
            if (!is.numeric(age_values)) {
                age_values <- suppressWarnings(as.numeric(as.character(age_values)))
            }
            mydata[["Age"]] <- age_values
            mydata[["Gender"]] <- as.factor(gender_values)

            # Filter out invalid ages (created by conversion)
            valid_age <- !is.na(age_values) & is.finite(age_values) & age_values >= 0
            n_invalid_age <- as.integer(sum(!valid_age))
            mydata <- mydata[valid_age, , drop = FALSE]
            if (n_invalid_age > 0L) {
                # Always a data error (a negative age, or text in an age column),
                # so say so even when the share excluded is too small to trip the
                # 20% exclusion warning further down.
                private$.addNotice(
                    "WARNING",
                    .("Some ages could not be used"),
                    .fmt(
                        if (n_invalid_age == 1L) {
                            .("1 observation had an age that is negative, infinite or not a number and was left out of every count, percentage and bar. Check the '{column}' column: a negative age is a data-entry error, and text such as 'n/a' should be a missing value. The Data Summary lists it under '{row}'.")
                        } else {
                            .("{n} observations had an age that is negative, infinite or not a number and were left out of every count, percentage and bar. Check the '{column}' column: a negative age is a data-entry error, and text such as 'n/a' should be a missing value. The Data Summary lists them under '{row}'.")
                        },
                        n = n_invalid_age, column = age,
                        row = .("Excluded: unusable ages (non-numeric, negative or infinite)"))
                )
            }

            # Create standardized gender variable using vectorized base indexing
            # (avoids intermediate dplyr copies on large clinical registries).
            n_rows_pre_gender <- nrow(mydata)
            is_female <- if (!is.null(female_level)) {
                !is.na(mydata[["Gender"]]) & mydata[["Gender"]] == female_level
            } else {
                rep(FALSE, n_rows_pre_gender)
            }
            is_male <- if (!is.null(male_level)) {
                !is.na(mydata[["Gender"]]) & mydata[["Gender"]] == male_level
            } else {
                rep(FALSE, n_rows_pre_gender)
            }
            gender2 <- rep(NA_character_, n_rows_pre_gender)
            gender2[is_female] <- "Female"
            gender2[is_male] <- "Male"
            mydata[["Gender2"]] <- gender2

            # Filter unrecognized genders and track exclusion
            keep_gender <- !is.na(gender2)
            n_missing_gender <- as.integer(sum(!keep_gender))
            mydata <- mydata[keep_gender, , drop = FALSE]

            n_final <- nrow(mydata)
            if (n_final == 0L) {
                # A refused run shows no notices, including the WARNING
                # above that names the age column, so the reject text itself has
                # to say WHY every row went: unusable ages, zero/missing weights,
                # unrecognized gender values, or source NAs removed by naOmit().
                reasons <- c(source = n_source_na, weight = n_invalid_weight,
                             age = n_invalid_age, gender = n_missing_gender)
                max_r <- max(reasons)
                top_names <- names(reasons)[reasons == max_r]
                top <- top_names[1L]
                template <- if (length(top_names) > 1L) {
                    .("No valid rows remain: all {nTotal} rows were excluded across multiple tied exclusion reasons (at most {nReason} per reason). Check the '{age}' and '{gender}' columns, the level selectors, and any active dataset weights.")
                } else if (top == "weight") {
                    .("No valid rows remain: all {nTotal} rows were excluded, and the largest single reason was a zero or missing weight ({nReason} rows). Check the weight variable.")
                } else if (top == "age") {
                    .("No valid rows remain: all {nTotal} rows were excluded, and the largest single reason was an age in '{age}' that is negative, infinite or not a number ({nReason} rows). Check that '{age}' holds ages as numbers, with text such as 'n/a' set to missing.")
                } else if (top == "gender") {
                    .("No valid rows remain: all {nTotal} rows were excluded, and the largest single reason was a value of '{gender}' matching neither the female nor the male level ({nReason} rows). Check the 'Female level' and 'Male level' selectors against the values in '{gender}'.")
                } else {
                    .("No valid rows remain: all {nTotal} rows were excluded, and the largest single reason was a missing age or gender in the source data ({nReason} rows). Check the '{age}' and '{gender}' columns for empty cells.")
                }
                private$.rejectClean(.fmt(
                    template, nTotal = n_initial, nReason = max_r,
                    age = age, gender = gender))
            }

            list(
                mydata = mydata,
                n_initial = n_initial,
                n_source_na = n_source_na,
                n_invalid_weight = n_invalid_weight,
                n_invalid_age = n_invalid_age,
                n_missing_gender = n_missing_gender,
                is_weighted = is_weighted,
                w_info = w_info
            )
        },

        # Resolve age group breaks from preset, custom_breaks, or bin_width; enforce
        # interval-closure rules and the unified 200-band cap. Returns NULL on abort.
        .resolveAgeBreaks = function(age_groups, max_age) {
            using_bin_width_breaks <- FALSE

            if (age_groups == "who") {
                # WHO/UN standard five-year age groups: 0-4, 5-9, ... 80-84, 85+.
                # Matches UN population pyramids and the WHO World Standard Population
                # (Ahmad OB et al., "Age standardization of rates: a new WHO standard",
                # GPE Discussion Paper 31, WHO 2001) with ages 85+ combined into a
                # single terminal band (rather than extending to 100+). Left-closed
                # bands make them exact: [0,5) is "0-4", not "1-5".
                breaks_seq <- c(seq(0, 85, by = 5), Inf)
            } else if (age_groups == "who_infant") {
                # WHO abridged life-table groups, which separate infants from
                # young children: <1, 1-4, 5-9, ... 85+.
                breaks_seq <- c(0, 1, seq(5, 85, by = 5), Inf)
            } else if (age_groups == "pediatric") {
                breaks_seq <- c(0, 1, 2, 5, 10, 15, 18, Inf)
            } else if (age_groups == "reproductive") {
                breaks_seq <- c(0, 15, 20, 25, 30, 35, 40, 45, 50, Inf)
            } else if (age_groups == "geriatric") {
                breaks_seq <- c(0, 65, 70, 75, 80, 85, 90, 95, Inf)
            } else if (age_groups == "lifecourse") {
                breaks_seq <- c(0, 5, 15, 25, 45, 65, 75, 85, Inf)
            } else {
                # Custom: custom_breaks wins over bin_width when it is filled in.
                custom_breaks <- self$options$custom_breaks
                breaks_seq <- NULL
                if (is.character(custom_breaks) && length(custom_breaks) == 1L &&
                    !is.na(custom_breaks) && nchar(trimws(custom_breaks)) > 0L) {
                    breaks_str <- trimws(strsplit(custom_breaks, ",")[[1L]])
                    breaks_str <- breaks_str[nzchar(breaks_str)]
                    # suppressWarnings: an unreadable entry must not reach jamovi's
                    # Analysis Notes panel as an unattached "NAs introduced by
                    # coercion"; it is reported by the notice below instead.
                    breaks_num <- suppressWarnings(as.numeric(breaks_str))
                    bad_mask <- is.na(breaks_num) | !is.finite(breaks_num) | breaks_num < 0
                    bad_entries <- breaks_str[bad_mask]
                    breaks_num <- sort(unique(breaks_num[!bad_mask]))

                    if (length(bad_entries) > 0L) {
                        private$.addNotice(
                            "WARNING",
                            .("Some custom age breaks could not be read"),
                            .fmt(
                                if (length(bad_entries) == 1L) {
                                    .("1 of the {nAll} entries in 'Custom age breaks' is not a valid non-negative finite number and was left out: {entries}. Enter the break points as non-negative numbers separated by commas, for example 0,18,45,65.")
                                } else {
                                    .("{nBad} of the {nAll} entries in 'Custom age breaks' are not valid non-negative finite numbers and were left out: {entries}. Enter the break points as non-negative numbers separated by commas, for example 0,18,45,65.")
                                },
                                nBad = length(bad_entries), nAll = length(breaks_str),
                                entries = paste(bad_entries, collapse = ", "))
                        )
                    }

                    if (length(breaks_num) == 0L) {
                        private$.addNotice(
                            "WARNING",
                            .("The custom age breaks could not be used"),
                            .fmt(
                                .("No entry in 'Custom age breaks' could be read as a number, so the age bands below come from the bin width ({width} years) and not from what you typed. Clear the box to remove this message, or enter the break points as plain numbers separated by commas, for example 0,18,45,65."),
                                width = self$options$bin_width)
                        )
                    } else {
                        breaks_seq <- c(breaks_num, Inf)
                        private$.addNotice(
                            "INFO",
                            .("Custom age breaks are in use"),
                            .fmt(
                                .("The age bands come from the break points you typed ({breaks}, then open-ended). 'Bin width' is ignored while 'Custom age breaks' is filled in; clear that box to go back to bands of a fixed width. Ages below the lowest break are not shown in the pyramid and are counted under '{row}' in the Data Summary."),
                                breaks = paste(base::format(breaks_num, trim = TRUE, scientific = FALSE),
                                               collapse = ", "),
                                row = .("Excluded: outside age-break range"))
                        )
                    }
                }
                if (is.null(breaks_seq)) {
                    breaks_seq <- private$.bin_width_breaks(max_age)
                    using_bin_width_breaks <- TRUE
                }
            }

            # Safeguard: ensure we have at least two unique breaks for cut()
            if (is.null(attr(breaks_seq, "too_many_bands", exact = TRUE)) && length(unique(breaks_seq)) < 2L) {
                breaks_seq <- c(0, max_age + 1)
            }

            # Every named preset is defined by its source as LEFT-closed bands.
            use_right <- identical(self$options$age_interval, "right")
            if (use_right && age_groups != "custom") {
                use_right <- FALSE
                preset_names <- c(who = .("WHO/UN standard"), who_infant = .("WHO abridged"),
                                  pediatric = .("Pediatric"), reproductive = .("Reproductive"),
                                  geriatric = .("Geriatric"), lifecourse = .("Life course"))
                preset_label <- if (age_groups %in% names(preset_names))
                    unname(preset_names[age_groups]) else age_groups
                private$.addNotice(
                    "INFO",
                    .("Right-closed bands do not apply to a preset age grouping"),
                    .fmt(
                        .("'Age band boundaries' is set to right-closed, but the {preset} preset is defined by its source as left-closed bands, so the bands below are the preset's own (for the WHO/UN preset: 0-4, 5-9, ... 85+). Applying right-closure would have moved every boundary by one year and the result could no longer be described as {preset} age groups. The 'Age band boundaries' selector is grayed out while a preset is chosen: set 'Age group preset' back to 'Custom (use bin width)' to use right-closed bands, or to set that selector back to left-closed and remove this note."),
                        preset = preset_label)
                )
            }

            # Guard the number of bands consistently across BOTH bin_width and
            # custom_breaks.
            too_many_n <- attr(breaks_seq, "too_many_bands", exact = TRUE)
            n_bands <- if (!is.null(too_many_n)) too_many_n else (length(breaks_seq) - 1L)
            if (!is.finite(n_bands) || n_bands > 200) {
                msg <- if (is.finite(n_bands)) {
                    .fmt(
                        .("The current settings produce {n} age bands over an age range ending at {maxAge} years. No table or figure was drawn: that many bands need one table row and two bars each, which takes a long time to render and cannot be read. Increase the bin width, type fewer custom breaks, or choose one of the age group presets - about 25 bands or fewer is readable at the size this plot is drawn."),
                        n = base::format(n_bands, trim = TRUE, scientific = FALSE),
                        maxAge = round(max_age, 2))
                } else {
                    .fmt(
                        .("The current settings produce far more than 200 age bands over an age range ending at {maxAge} years. No table or figure was drawn: that many bands need one table row and two bars each, which takes a long time to render and cannot be read. Increase the bin width, type fewer custom breaks, or choose one of the age group presets - about 25 bands or fewer is readable at the size this plot is drawn."),
                        maxAge = round(max_age, 2))
                }
                private$.rejectClean(msg)
            }

            list(
                breaks_seq = breaks_seq,
                use_right = use_right,
                using_bin_width_breaks = using_bin_width_breaks
            )
        },

        # Evaluate post-cut band-width, closure, fractional-age, and narrow-band notices
        # strictly on analyzed in-range rows and occupied/displayed bands.
        .emitPostCutNotices = function(breaks_seq, labels, use_right, using_bin_width_breaks,
                                       age_whole, occupied_idx, n_displayed_bands, n_final) {
            # Unequal band widths: evaluate across OCCUPIED finite bands only so
            # cohorts like 65+ under the geriatric preset are not warned about an
            # absent '0-64' band.
            finite_occ <- occupied_idx[is.finite(breaks_seq[occupied_idx + 1L])]
            occ_widths <- if (length(finite_occ) >= 1L) {
                breaks_seq[finite_occ + 1L] - breaks_seq[finite_occ]
            } else {
                numeric(0)
            }
            unequal_widths <- length(finite_occ) >= 2L && (max(occ_widths) - min(occ_widths)) > 1e-8
            if (unequal_widths) {
                widest_i <- finite_occ[which.max(occ_widths)]
                narrowest_i <- finite_occ[which.min(occ_widths)]
                widest_w <- breaks_seq[widest_i + 1L] - breaks_seq[widest_i]
                narrowest_w <- breaks_seq[narrowest_i + 1L] - breaks_seq[narrowest_i]
                private$.addNotice(
                    "WARNING",
                    .("The age bands cover different numbers of years"),
                    .fmt(
                        .("The bands are not all the same width: in years of age, '{widest}' spans {widestYears} and '{narrowest}' spans {narrowestYears}. The bar lengths and the 'Female (%)' / 'Male (%)' columns are counts per band, not per year of age, so a wider band collects more people simply by covering more years and its bar is longer for that reason alone. Compare bands of equal width with each other, or divide a band's count by its width in years before comparing. Bands of one fixed width come from the 'Custom (use bin width)' preset."),
                        widest = labels[widest_i],
                        widestYears = base::format(widest_w, trim = TRUE, scientific = FALSE),
                        narrowest = labels[narrowest_i],
                        narrowestYears = base::format(narrowest_w, trim = TRUE, scientific = FALSE))
                )
            }

            if (use_right && age_whole && (1L %in% occupied_idx) &&
                length(occupied_idx) >= 2L && is.finite(breaks_seq[2L]) &&
                breaks_seq[1L] == round(breaks_seq[1L]) && breaks_seq[2L] == round(breaks_seq[2L]) &&
                (using_bin_width_breaks || !unequal_widths)) {
                w_val <- breaks_seq[2L] - breaks_seq[1L]
                if (is.finite(w_val) && w_val == round(w_val) && w_val >= 1) {
                    private$.addNotice(
                        "WARNING",
                        .("Right-closed bands widen the youngest age group"),
                        .fmt(
                            .("With right-closed boundaries and whole-year ages, the lowest band '{firstBand}' includes age {minBreak} and spans {firstSpan} single-year ages, whereas equal-width bands above it span {otherSpan}. That inflates the youngest bar relative to the rest of the pyramid. Switch 'Age band boundaries' to 'Left-closed' (the WHO/UN standard) for equal single-year spans."),
                            firstBand = labels[1L],
                            minBreak = base::format(breaks_seq[1L], trim = TRUE, scientific = FALSE),
                            firstSpan = as.integer(round(w_val)) + 1L,
                            otherSpan = as.integer(round(w_val)))
                    )
                }
            }

            if (!age_whole && !use_right) {
                private$.addNotice(
                    "INFO",
                    .("Some ages are not whole years"),
                    .("Not every age is a whole number, so read the band labels as completed years of age (age at last birthday): a band labeled '10-14' holds every age from 10 up to just below 15, so 14.6 years is counted in it, and an age of exactly 15 starts the next band. Counts and percentages are computed from the ages as recorded, not from rounded ages.")
                )
            }

            if (n_displayed_bands > 25L) {
                private$.addNotice(
                    "WARNING",
                    .("Many narrow age bands"),
                    .fmt(
                        .("The current settings display {nBands} age bands for {n} observations, an average of {perBand} observations per band. Bars that thin move by a large fraction of their height when one patient is added or removed, so the outline of the pyramid mostly reflects that variation. A wider bin width or one of the presets gives a more readable figure."),
                        nBands = n_displayed_bands, n = n_final,
                        perBand = round(n_final / n_displayed_bands, 1))
                )
            }
        },

        # Emit single-gender, small-n / sparse-band, > 20% exclusion, < 20% unrecognized
        # gender, and >= 3:1 sex-imbalance notices.
        .emitDataQualityNotices = function(n_initial, n_final, n_invalid_weight, n_invalid_age,
                                           n_missing_gender, n_unbinned, total_female, total_male,
                                           n_occupied_bands, band_totals, gender,
                                           is_single_gender = FALSE) {
            if ((total_female == 0 || total_male == 0) && isTRUE(is_single_gender)) {
                # One level chosen and no other level in the data: the documented
                # single-gender mode, so nothing for the user to check.
                template <- if (n_final == 1L && total_male == 0) {
                    .("The only analyzed observation is in the female group, as set up for a single-gender cohort, so the figure is a one-sided age distribution and the male column of the Population Data table is zero in every band.")
                } else if (n_final == 1L) {
                    .("The only analyzed observation is in the male group, as set up for a single-gender cohort, so the figure is a one-sided age distribution and the female column of the Population Data table is zero in every band.")
                } else if (total_male == 0) {
                    .("All {n} analyzed observations are in the female group, as set up for a single-gender cohort, so the figure is a one-sided age distribution and the male column of the Population Data table is zero in every band.")
                } else {
                    .("All {n} analyzed observations are in the male group, as set up for a single-gender cohort, so the figure is a one-sided age distribution and the female column of the Population Data table is zero in every band.")
                }
                private$.addNotice(
                    "INFO",
                    .("Single-gender cohort"),
                    .fmt(template, n = n_final)
                )
            } else if (total_female == 0 || total_male == 0) {
                template <- if (n_final == 1L && total_male == 0) {
                    .("The only analyzed observation falls in the female group, so the figure is a one-sided age distribution rather than a two-sided pyramid, and the male column of the Population Data table is zero in every band. If the data do contain both groups, check the 'Female level' and 'Male level' selectors and the '{row}' count in the Data Summary.")
                } else if (n_final == 1L) {
                    .("The only analyzed observation falls in the male group, so the figure is a one-sided age distribution rather than a two-sided pyramid, and the female column of the Population Data table is zero in every band. If the data do contain both groups, check the 'Female level' and 'Male level' selectors and the '{row}' count in the Data Summary.")
                } else if (total_male == 0) {
                    .("All {n} analyzed observations fall in the female group, so the figure is a one-sided age distribution rather than a two-sided pyramid, and the male column of the Population Data table is zero in every band. If the data do contain both groups, check the 'Female level' and 'Male level' selectors and the '{row}' count in the Data Summary.")
                } else {
                    .("All {n} analyzed observations fall in the male group, so the figure is a one-sided age distribution rather than a two-sided pyramid, and the female column of the Population Data table is zero in every band. If the data do contain both groups, check the 'Female level' and 'Male level' selectors and the '{row}' count in the Data Summary.")
                }
                private$.addNotice(
                    "STRONG_WARNING",
                    .("Only one gender group is present"),
                    .fmt(template, n = n_final,
                         row = .("Excluded: missing/unrecognized gender"))
                )
            }

            if (n_final < 30L) {
                private$.addNotice(
                    "STRONG_WARNING",
                    .("Few observations behind each band"),
                    .fmt(
                        if (n_final == 1L) {
                            .("The pyramid is built on a single observation. A count this small changes by whole percentage points when a single case is added or removed, so the percentages in the table and the outline of the figure describe this particular case and not a stable estimate of the age distribution it came from.")
                        } else if (n_occupied_bands == 1L) {
                            .("The pyramid is built on {n} observations that all fall in one age band. Counts this small change by whole percentage points when a single case is added or removed, so the percentages in the table and the outline of the figure describe these particular cases and not a stable estimate of the age distribution they came from.")
                        } else {
                            .("The pyramid is built on {n} observations spread over {nBands} age bands. Counts this small change by whole percentage points when a single case is added or removed, so the percentages in the table and the outline of the figure describe these particular cases and not a stable estimate of the age distribution they came from.")
                        },
                        n = n_final, nBands = n_occupied_bands)
                )
            } else {
                n_sparse <- sum(band_totals > 0L & band_totals < 5L)
                if (n_sparse > 0L) {
                    sparse_tpl <- if (n_sparse == 1L) {
                        .("1 of the {nBands} occupied age bands holds fewer than 5 observations. The percentages shown for that band move by a large step per case, so differences between neighboring short bars are not informative. Widening the bin width pools observations into steadier bands.")
                    } else {
                        .("{nSparse} of the {nBands} occupied age bands hold fewer than 5 observations. The percentages shown for those bands move by a large step per case, so differences between neighboring short bars are not informative. Widening the bin width pools them into steadier bands.")
                    }
                    private$.addNotice(
                        "WARNING",
                        .("Some age bands hold very few observations"),
                        .fmt(sparse_tpl, nSparse = n_sparse, nBands = n_occupied_bands)
                    )
                }
            }

            n_excluded_total <- n_initial - n_final
            large_exclusion <- n_initial > 0L && n_excluded_total > 0L &&
                (n_excluded_total / n_initial) > 0.20
            if (large_exclusion) {
                exclusion_counts <- c(
                    source = max(0L, as.integer(n_excluded_total - n_invalid_weight - n_invalid_age - n_missing_gender - n_unbinned)),
                    weight = as.integer(n_invalid_weight),
                    age = as.integer(n_invalid_age),
                    gender = as.integer(n_missing_gender),
                    unbinned = as.integer(n_unbinned)
                )
                max_excl <- max(exclusion_counts)
                top_causes <- names(exclusion_counts)[exclusion_counts == max_excl]
                excl_tpl <- if (length(top_causes) > 1L) {
                    .("{nExcluded} of the {nTotal} rows ({pct}%) are not in this pyramid, with multiple tied leading causes (at most {nReason} each). Every count and percentage shown describes only the {nFinal} rows that remained, so the figure is representative of the whole dataset only if the excluded rows have the same age and gender make-up as the kept ones. The full breakdown is in the Data Summary.")
                } else if (top_causes == "weight") {
                    .("{nExcluded} of the {nTotal} rows ({pct}%) are not in this pyramid. The largest single reason was zero or missing dataset weights ({nReason} rows). Every count and percentage shown describes only the {nFinal} rows that remained, so the figure is representative of the whole dataset only if the excluded rows have the same age and gender make-up as the kept ones. The full breakdown is in the Data Summary.")
                } else if (top_causes == "age") {
                    .("{nExcluded} of the {nTotal} rows ({pct}%) are not in this pyramid. The largest single reason was ages that are not usable numbers (non-numeric, negative or infinite) ({nReason} rows). Every count and percentage shown describes only the {nFinal} rows that remained, so the figure is representative of the whole dataset only if the excluded rows have the same age and gender make-up as the kept ones. The full breakdown is in the Data Summary.")
                } else if (top_causes == "gender") {
                    .("{nExcluded} of the {nTotal} rows ({pct}%) are not in this pyramid. The largest single reason was gender values matching neither the female nor the male level ({nReason} rows). Every count and percentage shown describes only the {nFinal} rows that remained, so the figure is representative of the whole dataset only if the excluded rows have the same age and gender make-up as the kept ones. The full breakdown is in the Data Summary.")
                } else if (top_causes == "unbinned") {
                    .("{nExcluded} of the {nTotal} rows ({pct}%) are not in this pyramid. The largest single reason was ages outside the age-break range ({nReason} rows). Every count and percentage shown describes only the {nFinal} rows that remained, so the figure is representative of the whole dataset only if the excluded rows have the same age and gender make-up as the kept ones. The full breakdown is in the Data Summary.")
                } else {
                    .("{nExcluded} of the {nTotal} rows ({pct}%) are not in this pyramid. The largest single reason was missing age or gender in the source data ({nReason} rows). Every count and percentage shown describes only the {nFinal} rows that remained, so the figure is representative of the whole dataset only if the excluded rows have the same age and gender make-up as the kept ones. The full breakdown is in the Data Summary.")
                }
                private$.addNotice(
                    "STRONG_WARNING",
                    .("A large share of the rows was excluded"),
                    .fmt(
                        excl_tpl,
                        nExcluded = n_excluded_total, nTotal = n_initial,
                        pct = round(n_excluded_total / n_initial * 100, 1),
                        nReason = max_excl,
                        nFinal = n_final)
                )
            }

            if (n_missing_gender > 0L && !large_exclusion) {
                private$.addNotice(
                    "INFO",
                    .("Some gender values were excluded"),
                    .fmt(
                        if (n_missing_gender == 1L) {
                            .("1 observation had a value in '{gender}' matching neither the selected female nor male level and was excluded (for example, an additional or non-binary gender category). See the Data Summary for the full exclusion breakdown.")
                        } else {
                            .("{n} observations had a value in '{gender}' matching neither the selected female nor male level and were excluded (for example, additional or non-binary gender categories). See the Data Summary for the full exclusion breakdown.")
                        },
                        n = n_missing_gender, gender = gender)
                )
            }

            if (total_female > 0 && total_male > 0 &&
                (max(total_female, total_male) / min(total_female, total_male)) >= 3 &&
                identical(self$options$plot_values, "count")) {
                ratio_val <- round(max(total_female, total_male) / min(total_female, total_male), 1)
                private$.addNotice(
                    "INFO",
                    .("Large sex imbalance on count bars"),
                    .fmt(
                        .("One gender group is {ratio} times larger than the other, so count bars compress the smaller side. Switch 'Bar values' to 'Percentages (using the percentage base)' with 'Within each gender' to compare the two age shapes on the same scale."),
                        ratio = ratio_val)
                )
            }
        },

        # Inform the user when custom hex/named color inputs are invalid rather
        # than silently reverting inside the plot renderers.
        .validateCustomColors = function() {
            if (identical(self$options$color_palette, "custom")) {
                bad_f <- !private$.is_valid_color(self$options$female_color)
                bad_m <- !private$.is_valid_color(self$options$male_color)
                if (bad_f && bad_m) {
                    private$.addNotice(
                        "INFO",
                        .("Invalid custom colors replaced with defaults"),
                        .("Neither 'Female color' nor 'Male color' is a recognized R color name or #RRGGBB hex code, so the default pink and blue colors (#E91E63 and #2196F3) were used instead.")
                    )
                } else if (bad_f) {
                    private$.addNotice(
                        "INFO",
                        .("Invalid custom color replaced with default"),
                        .fmt(
                            .("The value '{val}' in 'Female color' is not a recognized R color name or #RRGGBB hex code, so the default female color (#E91E63) was used instead."),
                            val = as.character(self$options$female_color))
                    )
                } else if (bad_m) {
                    private$.addNotice(
                        "INFO",
                        .("Invalid custom color replaced with default"),
                        .fmt(
                            .("The value '{val}' in 'Male color' is not a recognized R color name or #RRGGBB hex code, so the default male color (#2196F3) was used instead."),
                            val = as.character(self$options$male_color))
                    )
                }
            }

            if (isTRUE(self$options$enableGGCharts) && identical(self$options$ggcharts_colors, "custom")) {
                bad_c1 <- !private$.is_valid_color(self$options$ggcharts_color1)
                bad_c2 <- !private$.is_valid_color(self$options$ggcharts_color2)
                if (bad_c1 && bad_c2) {
                    private$.addNotice(
                        "INFO",
                        .("Invalid split-panel custom colors replaced with defaults"),
                        .("Neither 'First group color' nor 'Second group color' is a recognized R color name or #RRGGBB hex code, so the default split-panel colors (#1F77B4 and #FF7F0E) were used instead.")
                    )
                } else if (bad_c1) {
                    private$.addNotice(
                        "INFO",
                        .("Invalid split-panel custom color replaced with default"),
                        .fmt(
                            .("The value '{val}' in 'First group color' is not a recognized R color name or #RRGGBB hex code, so the default color (#1F77B4) was used instead."),
                            val = as.character(self$options$ggcharts_color1))
                    )
                } else if (bad_c2) {
                    private$.addNotice(
                        "INFO",
                        .("Invalid split-panel custom color replaced with default"),
                        .fmt(
                            .("The value '{val}' in 'Second group color' is not a recognized R color name or #RRGGBB hex code, so the default color (#FF7F0E) was used instead."),
                            val = as.character(self$options$ggcharts_color2))
                    )
                }
            }
        },

        # A positive weight must remain distinguishable from a zero count.
        .formatNumber = function(v, digits = 1L) {
            rounded <- round(v, digits)
            if (is.finite(v) && v != 0 && rounded == 0)
                return(base::format(v, digits = 4L, trim = TRUE, scientific = TRUE))
            base::format(rounded, trim = TRUE, scientific = FALSE)
        },

        # Compute percentages, append Total row, populate pyramidTable, and set
        # the data-dependent pct footnote (with init = FALSE for protobuf restore).
        .populatePyramidTable = function(plotData2, total_female, total_male,
                                         pct_base, is_weighted, total_weight, n_final) {
            # NOT ifelse(): it is vectorized over its CONDITION, and
            # `total_female > 0` is length 1, so ifelse() returned only the FIRST
            # element of the percentage vector and recycled it down every row.
            total_denom <- total_female + total_male
            female_base <- if (pct_base == "total") total_denom else total_female
            male_base <- if (pct_base == "total") total_denom else total_male
            # Unrounded proportions (0-1): the table columns are `format: pc`, so
            # jamovi does the rounding. A value rounded here was printed with extra
            # decimals ("0.800" for 0.778).
            pct_of <- function(x, base) {
                if (base > 0) x / base else rep(0, length(x))
            }
            plotData2$Female_Pct <- pct_of(plotData2$Female, female_base)
            plotData2$Male_Pct <- pct_of(plotData2$Male, male_base)

            summary_row <- data.frame(
                Pop = .("Total"),
                Female = total_female,
                Male = total_male,
                Female_Pct = pct_of(total_female, female_base),
                Male_Pct = pct_of(total_male, male_base),
                stringsAsFactors = FALSE
            )
            plotData2 <- rbind(plotData2, summary_row)
            # Whole counts go to the table as integers (the absent side's 0, whole-number
            # weights): jamovi prints a double count cell to 3 significant figures ("3.00").
            for (k in c("Female", "Male")) {
                v <- plotData2[[k]]
                if (is.double(v) && all(is.finite(v)) && all(v == round(v)) &&
                        all(abs(v) <= .Machine$integer.max))
                    plotData2[[k]] <- as.integer(round(v))
            }

            pyramidTable <- self$results$pyramidTable
            # addRow() does not check for an existing rowKey, and the table is
            # only cleared by its clearWith options: a change to plot_title or
            # a color re-runs .run() with the rows still in place, so clear first.
            .deleteTableRows(pyramidTable)
            for (i in seq_len(nrow(plotData2))) {
                # rows-in-run: pyramidTable which age bands hold observations depends on the ages
                pyramidTable$addRow(rowKey = i, values = plotData2[i, ])
            }

            w_str <- private$.formatNumber(total_weight, 4L)
            pct_note <- if (pct_base == "total") {
                if (is_weighted) {
                    .fmt(
                        .("Percentages are weighted shares of the total weight ({wTotal} across {n} analyzed observations; the Female and Male columns together sum to 100%; the Total row shows each gender's share). Rounded per-bin percentages may not total exactly 100."),
                        wTotal = w_str, n = n_final)
                } else {
                    .fmt(
                        .("Percentages are of all {n} analyzed observations (the Female and Male columns together sum to 100%; the Total row shows each gender's share). Rounded per-bin percentages may not total exactly 100."),
                        n = n_final)
                }
            } else if (total_male == 0) {
                if (is_weighted) {
                    .("Percentages are weighted column percentages within the female group (the Female column sums to 100%; no male observations are present, so the Male column is 0). Rounded per-bin percentages may not total exactly 100.")
                } else {
                    .("Percentages are column percentages within the female group (the Female column sums to 100%; no male observations are present, so the Male column is 0). Rounded per-bin percentages may not total exactly 100.")
                }
            } else if (total_female == 0) {
                if (is_weighted) {
                    .("Percentages are weighted column percentages within the male group (the Male column sums to 100%; no female observations are present, so the Female column is 0). Rounded per-bin percentages may not total exactly 100.")
                } else {
                    .("Percentages are column percentages within the male group (the Male column sums to 100%; no female observations are present, so the Female column is 0). Rounded per-bin percentages may not total exactly 100.")
                }
            } else {
                if (is_weighted) {
                    .("Percentages are weighted column percentages within each gender (Female and Male each sum to 100%). Rounded per-bin percentages may not total exactly 100.")
                } else {
                    .("Percentages are column percentages within each gender (Female and Male each sum to 100%). Rounded per-bin percentages may not total exactly 100.")
                }
            }
            # init = FALSE: this note is set in .run() and depends on pct_base / cohort data;
            # Table$fromProtoBuf() skips restoring notes whose init flag is TRUE.
            pyramidTable$setNote("pct", pct_note, init = FALSE)
            invisible(plotData2)
        },

        # Weighted (or unweighted) quantiles using exact symmetric weighted inverse
        # CDF (type 2) on unique sorted values, guaranteeing row-split invariance,
        # scale invariance, wq(-x, w) == -wq(x, w), and exact median agreement with
        # frequency-expanded integer weights.
        .weightedQuantiles = function(x, w, probs = c(0.25, 0.5, 0.75)) {
            if (length(x) == 0L)
                return(rep(NA_real_, length(probs)))
            if (all(w == w[1L])) {
                return(as.numeric(stats::quantile(x, probs = probs, na.rm = TRUE, names = FALSE)))
            }
            ord <- order(x)
            x_ord <- x[ord]
            w_ord <- w[ord]
            u_x <- unique(x_ord)
            if (length(u_x) == 1L)
                return(rep(u_x, length(probs)))
            u_w <- as.numeric(tapply(w_ord, match(x_ord, u_x), sum))
            cw <- cumsum(u_w) / sum(u_w)
            vapply(probs, function(p) {
                if (p <= 0) return(u_x[1L])
                if (p >= 1) return(u_x[length(u_x)])
                idx <- which(cw >= p - 1e-12)[1L]
                if (is.na(idx)) return(u_x[length(u_x)])
                if (abs(cw[idx] - p) <= 1e-12 && idx < length(u_x)) {
                    0.5 * (u_x[idx] + u_x[idx + 1L])
                } else {
                    u_x[idx]
                }
            }, numeric(1))
        },

        # Copy-ready natural-language summary panel (rendered ONLY when showSummary is TRUE).
        .populateSummary = function(mydata, plotData2_bands, total_female, total_male,
                                    is_weighted, total_weight, n_final, n_initial,
                                    pct_base, n_displayed_bands) {
            if (!isTRUE(self$options$showSummary)) {
                return(invisible(NULL))
            }
            esc <- htmltools::htmlEscape
            fmt_num <- private$.formatNumber

            ages <- mydata[["Age"]]
            wts <- mydata[[".weight"]]
            qs <- private$.weightedQuantiles(ages, wts, probs = c(0.25, 0.5, 0.75))
            age_min <- min(ages, na.rm = TRUE)
            age_max <- max(ages, na.rm = TRUE)

            total_denom <- total_female + total_male
            f_share <- .descriptivesPct(total_female / total_denom * 100)
            m_share <- .descriptivesPct(total_male / total_denom * 100)

            # Identify modal age band(s) from combined Female + Male band totals
            band_sums <- plotData2_bands$Female + plotData2_bands$Male
            max_band_val <- max(band_sums, na.rm = TRUE)
            band_tol <- if (is.finite(max_band_val) && max_band_val > 0) 1e-12 * abs(max_band_val) else 0
            modal_bands <- plotData2_bands$Pop[abs(band_sums - max_band_val) <= band_tol]
            modal_label <- if (length(modal_bands) > 2L) {
                paste0(paste(modal_bands[1:2], collapse = ", "), ", ...")
            } else {
                paste(modal_bands, collapse = ", ")
            }
            modal_pct <- .descriptivesPct(max_band_val / total_denom * 100)

            lead_sent <- if (n_final == 1L && is_weighted) {
                .fmt(
                    .("The analyzed cohort included a single observation aged {minAge} years (total weight {wTotal}, {nInit} initial rows)."),
                    minAge = fmt_num(age_min, 1L), wTotal = fmt_num(total_weight, 2L), nInit = n_initial)
            } else if (n_final == 1L) {
                .fmt(
                    .("The analyzed cohort included a single observation aged {minAge} years (initial rows: {nInit})."),
                    minAge = fmt_num(age_min, 1L), nInit = n_initial)
            } else if (is_weighted) {
                .fmt(
                    .("The analyzed cohort included {n} observations (total weight {wTotal}; {nInit} initial rows) spanning ages {minAge} to {maxAge} years (weighted median {med} years, IQR {q1}-{q3})."),
                    n = n_final, wTotal = fmt_num(total_weight, 2L), nInit = n_initial,
                    minAge = fmt_num(age_min, 1L), maxAge = fmt_num(age_max, 1L),
                    med = fmt_num(qs[2L], 1L), q1 = fmt_num(qs[1L], 1L), q3 = fmt_num(qs[3L], 1L))
            } else {
                .fmt(
                    .("The analyzed cohort included {n} observations ({nInit} initial rows) spanning ages {minAge} to {maxAge} years (median {med} years, IQR {q1}-{q3})."),
                    n = n_final, nInit = n_initial,
                    minAge = fmt_num(age_min, 1L), maxAge = fmt_num(age_max, 1L),
                    med = fmt_num(qs[2L], 1L), q1 = fmt_num(qs[1L], 1L), q3 = fmt_num(qs[3L], 1L))
            }

            sex_sent <- if (is_weighted) {
                .fmt(
                    .("The female group contributed {fCount} ({fPct}%) and the male group contributed {mCount} ({mPct}%) of the total weight."),
                    fCount = fmt_num(total_female, 2L), fPct = f_share,
                    mCount = fmt_num(total_male, 2L), mPct = m_share)
            } else if (total_male == 0) {
                .fmt(
                    .("All analyzed cases were female ({fCount}, 100% of analyzed observations)."),
                    fCount = fmt_num(total_female, 0L))
            } else if (total_female == 0) {
                .fmt(
                    .("All analyzed cases were male ({mCount}, 100% of analyzed observations)."),
                    mCount = fmt_num(total_male, 0L))
            } else {
                .fmt(
                    .("Females accounted for {fCount} ({fPct}%) and males accounted for {mCount} ({mPct}%) of the analyzed cohort."),
                    fCount = fmt_num(total_female, 0L),
                    fPct = f_share,
                    mCount = fmt_num(total_male, 0L),
                    mPct = m_share)
            }

            modal_sent <- if (is_weighted) {
                .fmt(
                    if (length(modal_bands) == 1L) {
                        .("The age band with the greatest weight was {band} ({bandCount}, {bandPct}% of the total weight).")
                    } else {
                        .("The age bands {band} were tied for the greatest weight ({bandCount} each, {bandPct}% of the total weight per band).")
                    },
                    band = modal_label, bandCount = fmt_num(max_band_val, 2L), bandPct = modal_pct)
            } else if (length(modal_bands) == 1L) {
                .fmt(
                    if (n_displayed_bands == 1L) {
                        .("Only one age band is displayed, {band} ({bandCount}, {bandPct}% of the cohort).")
                    } else {
                        .("Across {nBands} displayed age bands, the largest group was {band} ({bandCount}, {bandPct}% of the cohort).")
                    },
                    nBands = n_displayed_bands, band = modal_label,
                    bandCount = fmt_num(max_band_val, 0L),
                    bandPct = modal_pct)
            } else {
                .fmt(
                    .("Across {nBands} displayed age bands, the largest groups were tied at {band} ({bandCount} each, {bandPct}% of the cohort per band)."),
                    nBands = n_displayed_bands, band = modal_label,
                    bandCount = fmt_num(max_band_val, 0L),
                    bandPct = modal_pct)
            }

            pct_sent <- if (is_weighted && pct_base == "total") {
                .("Table percentages use the total weight of all analyzed observations.")
            } else if (is_weighted) {
                .("Table percentages use the total weight within each gender. A column with zero total weight displays zeros.")
            } else if (pct_base == "total") {
                .("Table percentages represent shares of all analyzed observations (Female and Male columns together sum to 100%).")
            } else if (total_male == 0) {
                .("Table percentages represent column shares within the female group (the Female column sums to 100%; no male observations are present, so the Male column is 0).")
            } else if (total_female == 0) {
                .("Table percentages represent column shares within the male group (the Male column sums to 100%; no female observations are present, so the Female column is 0).")
            } else {
                .("Table percentages represent column shares within each gender (Female and Male columns each sum to 100%).")
            }

            method_sent <- if (all(wts == wts[1L])) {
                .("Equal weights use linear interpolation (type 7) for age quartiles.")
            } else {
                .("Unequal weights use the first age reaching each quartile of cumulative weight. At an exact boundary the two adjacent distinct ages are averaged.")
            }
            paragraph <- paste(lead_sent, sex_sent, modal_sent, pct_sent, method_sent)
            self$results$summary$setContent(paste0(
                "<div style='background-color: rgba(33, 152, 239, 0.10); padding: 14px 16px; border-radius: 6px; border-left: 4px solid #2196F3; color: inherit;'>",
                "<p style='margin: 0; line-height: 1.6;'>", esc(paragraph), "</p>",
                "</div>"
            ))
            invisible(NULL)
        },

        # Educational notes, assumptions, caveats, and brief glossary (rendered ONLY when showExplanations is TRUE).
        .populateExplanations = function(use_right, pct_base, is_weighted, show_empty_bands,
                                         single_gender = FALSE) {
            if (!isTRUE(self$options$showExplanations)) {
                return(invisible(NULL))
            }
            esc <- htmltools::htmlEscape
            li <- function(head, body) {
                paste0("<li><strong>", esc(head), "</strong> ", esc(body), "</li>")
            }

            boundary_note <- if (use_right) {
                .("Right-closed intervals (lower, upper] are active for custom grouping: an age on a boundary closes the band below it, and the lowest band includes both its lower and upper endpoints. Switch to left-closed [lower, upper) to match WHO/UN conventions.")
            } else {
                .("Left-closed intervals [lower, upper) are active (WHO/UN standard): an age on a boundary starts the band named for it (for example, age 65 enters 65-69, not 60-64).")
            }

            pct_note <- if (pct_base == "total") {
                .("Percentages divide every band by the total analyzed cohort so bar lengths reflect both age structure and overall sex ratio.")
            } else if (isTRUE(single_gender)) {
                .("Percentages divide each band by the total of the one gender present, so that side sums to 100%. The other side is empty because no observations of that gender were analyzed.")
            } else {
                .("Percentages divide each band by that gender's own total so both sides sum to 100%, isolating age-shape differences even when one sex is much larger.")
            }

            empty_note <- if (show_empty_bands) {
                .("Empty intermediate age bands between the youngest and oldest populated groups are displayed with zero counts to preserve true visual spacing across gaps.")
            } else {
                .("Empty age bands are omitted by default. Enable 'Empty intermediate age bands' when viewing bimodal cohorts or outliers so gaps on the age axis remain visible.")
            }

            weight_note <- if (is_weighted) {
                .("Dataset weights are active: counts and percentages sum exact positive row weights. Weighting adjusts descriptive point estimates only and does not compute survey design variance or confidence intervals.")
            } else {
                .("Unweighted case counts are shown; native jamovi dataset weights are supported automatically when attached to the dataset.")
            }

            self$results$explanations$setContent(paste0(
                "<div style='background-color: rgba(128, 128, 128, 0.08); padding: 14px 16px; border-radius: 6px; border-left: 4px solid #607D8B; color: inherit;'>",
                "<h4 style='margin-top: 0; margin-bottom: 8px;'>", esc(.("About Age Pyramids")), "</h4>",
                "<p style='margin-top: 0; line-height: 1.5;'>",
                esc(.("An age pyramid displays the joint age and sex distribution of a cohort with females on the left and males on the right. It is purely descriptive and does not compute hypothesis tests or confidence intervals.")),
                "</p>",
                "<h4 style='margin-bottom: 6px;'>", esc(.("Current Configuration & Interpretation")), "</h4>",
                "<ul style='margin-top: 0; line-height: 1.5;'>",
                li(.("Age band boundaries:"), boundary_note),
                li(.("Percentage base:"), pct_note),
                li(.("Empty bands:"), empty_note),
                li(.("Weighting:"), weight_note),
                "</ul>",
                "<h4 style='margin-bottom: 6px;'>", esc(.("Key Assumptions & Caveats")), "</h4>",
                "<ul style='margin-top: 0; line-height: 1.5;'>",
                li(.("Independent subjects:"), .("Each row is treated as one individual. Deduplicate multiple biopsies, specimens, or longitudinal visits per patient before plotting patient-level demographics.")),
                li(.("Band width comparability:"), .("Counts per band scale with band width in years. When using unequal-width presets or custom breaks, compare equal-width bands or divide counts by width in years.")),
                li(.("Binary pyramid layout:"), .("Only the two selected gender levels are plotted; observations with other gender categories are excluded and tracked in the Data Summary.")),
                "</ul>",
                "<h4 style='margin-bottom: 6px;'>", esc(.("Glossary")), "</h4>",
                "<ul style='margin-top: 0; margin-bottom: 0; line-height: 1.5;'>",
                li(.("Left-closed [a, b):"), .("Includes ages greater than or equal to a and strictly less than b (completed years of age, WHO/UN convention).")),
                li(.("WHO/UN 5-year standard:"), .("Standard 5-year demographic bands (0-4, 5-9, ..., 80-84, 85+) used for international age comparisons and the WHO World Standard Population (Ahmad et al., 2001).")),
                li(.("Within-gender vs. total %:"), .("Within-gender percentages compare age shapes independently of sex ratio; total percentages show each age-sex cell's share of the whole cohort.")),
                "</ul></div>"
            ))
            invisible(NULL)
        },

        # Resolve Female/Male bar colors for .plot() and .plotGGCharts(), supporting
        # jamovi's global plot palette via jmvcore::colorPalette(2, theme$palette).
        .resolvePaletteColors = function(palette, theme, is_ggcharts = FALSE) {
            if (!is.character(palette) || length(palette) != 1L || is.na(palette)) {
                palette <- if (is_ggcharts) "default" else "standard"
            }

            if (palette == "jamovi") {
                pal_name <- if (is.list(theme) && !is.null(theme$palette) &&
                                length(theme$palette) == 1L && nzchar(as.character(theme$palette))) {
                    as.character(theme$palette)
                } else {
                    "jmv"
                }
                cols <- tryCatch(
                    jmvcore::colorPalette(2L, pal_name, "fill"),
                    error = function(e) jmvcore::colorPalette(2L, "jmv", "fill")
                )
                return(c(Female = cols[1L], Male = cols[2L]))
            }
            if (palette == "colorblind") {
                return(c(Female = "#E69F00", Male = "#0072B2"))
            }
            if (palette == "grayscale") {
                return(c(Female = "#666666", Male = "#CCCCCC"))
            }
            if (palette == "custom") {
                if (is_ggcharts) {
                    c1 <- self$options$ggcharts_color1
                    c2 <- self$options$ggcharts_color2
                    # .is_valid_color() tests the trimmed string, so draw the trimmed one:
                    # " #FF0000" passes validation and would fail inside ggplot.
                    c1 <- if (private$.is_valid_color(c1)) trimws(c1) else "#1F77B4"
                    c2 <- if (private$.is_valid_color(c2)) trimws(c2) else "#FF7F0E"
                    return(c(Female = c1, Male = c2))
                }
                cf <- self$options$female_color
                cm <- self$options$male_color
                cf <- if (private$.is_valid_color(cf)) trimws(cf) else "#E91E63"
                cm <- if (private$.is_valid_color(cm)) trimws(cm) else "#2196F3"
                return(c(Female = cf, Male = cm))
            }
            if (palette == "default" && is_ggcharts) {
                return(c(Female = "#1F77B4", Male = "#FF7F0E"))
            }
            c(Female = "#E91E63", Male = "#2196F3")
        },

        # Ages above 120 among the analyzed observations: say how many and where they are drawn.
        .noteImplausibleAges = function(age, raw_bin, show_empty_bands) {
            n_implausible_age <- sum(age > 120)
            if (n_implausible_age > 0L) {
                max_analyzed_age <- max(age, na.rm = TRUE)
                # Presets end in one open band, so every age above 120 shares it; bin-width
                # and custom bands can spread distinct outliers (130, 999) over several bands.
                outlier_bins <- unique(raw_bin[age > 120])
                one_top_band <- length(outlier_bins) == 1L && outlier_bins == max(raw_bin)
                outlier_tpl <- if (!one_top_band) {
                    .("Number of observations with an age above 120 years: {n} (highest age {maxAge}). Values that large are usually a missing-value code such as 999, or an age recorded in months rather than years. Nothing was removed: each such observation is counted in the age band that contains its value, at the top of the pyramid. Check the age column before reading the figure.")
                } else if (show_empty_bands) {
                    .("Number of observations with an age above 120 years: {n} (highest age {maxAge}). Values that large are usually a missing-value code such as 999, or an age recorded in months rather than years. Nothing was removed: every such observation is counted in the highest age band of the pyramid with empty intermediate bands displayed across the gap. Check the age column before reading the figure.")
                } else {
                    .("Number of observations with an age above 120 years: {n} (highest age {maxAge}). Values that large are usually a missing-value code such as 999, or an age recorded in months rather than years. Nothing was removed: every such observation is counted in the highest age band of the pyramid, and because empty intermediate bands are omitted, that outlier band is drawn directly above the highest populated age group without a visible gap. Check the age column before reading the figure.")
                }
                private$.addNotice(
                    "STRONG_WARNING",
                    .("Some ages are above 120 years"),
                    .fmt(outlier_tpl, n = n_implausible_age, maxAge = round(max_analyzed_age, 2))
                )
            }
        },

        .noteGapBands = function(labels, occupied_idx, show_empty_bands) {
            # Occupied bands that are not contiguous: the default drops the empty
            # bands between them from the table and the axis, so say how many.
            n_gap_bands <- if (!show_empty_bands && length(occupied_idx) >= 2L) {
                max(occupied_idx) - min(occupied_idx) + 1L - length(occupied_idx)
            } else {
                0L
            }
            if (n_gap_bands > 0L) {
                gap_tpl <- if (n_gap_bands == 1L) {
                    .("1 age band between '{first}' and '{last}' holds no observations and is left out of the Population Data table and the figure, so the bands on either side of that gap are drawn next to each other. Tick 'Empty intermediate age bands' to show it with zero counts.")
                } else {
                    .("{k} age bands between '{first}' and '{last}' hold no observations and are left out of the Population Data table and the figure, so the bands on either side of a gap are drawn next to each other. Tick 'Empty intermediate age bands' to show them with zero counts.")
                }
                private$.addNotice(
                    "INFO",
                    .("Empty age bands are not drawn"),
                    .fmt(gap_tpl, k = n_gap_bands,
                         first = labels[min(occupied_idx)], last = labels[max(occupied_idx)])
                )
            }
        },

        # Counts, or exact sums of the row weights, per gender and age band.
        .countBands = function(mydata, is_weighted, show_empty_bands, labels, occupied_idx) {
            if (is_weighted) {
                plotData <- mydata %>%
                    dplyr::select(Gender = Gender2, Pop, .weight) %>%
                    dplyr::group_by(Gender, Pop) %>%
                    dplyr::summarise(n = sum(.weight), .groups = "drop") %>%
                    dplyr::arrange(Pop) %>%
                    as.data.frame()
            } else {
                plotData <- mydata %>%
                    dplyr::select(Gender = Gender2, Pop) %>%
                    dplyr::group_by(Gender, Pop) %>%
                    dplyr::count() %>%
                    dplyr::ungroup() %>%
                    dplyr::arrange(Pop) %>%
                    as.data.frame()
            }

            # Optionally expand empty intermediate bands strictly between the
            # youngest and oldest occupied bands so gaps remain visible.
            if (show_empty_bands && length(occupied_idx) >= 2L) {
                span_labels <- labels[seq.int(min(occupied_idx), max(occupied_idx))]
                present_genders <- intersect(c("Female", "Male"), unique(as.character(plotData$Gender)))
                plotData <- plotData %>%
                    dplyr::mutate(
                        Gender = as.character(Gender),
                        Pop = factor(as.character(Pop), levels = span_labels)
                    ) %>%
                    tidyr::complete(
                        Gender = present_genders,
                        Pop = factor(span_labels, levels = span_labels),
                        fill = list(n = 0)
                    ) %>%
                    dplyr::arrange(Pop, Gender) %>%
                    as.data.frame()
            }
            plotData
        },

        .noteWeights = function(w_info, total_weight, n_final) {
            w_str <- private$.formatNumber(total_weight, 4L)
            w_msg <- if (!is.null(w_info$name) && nzchar(w_info$name)) {
                .fmt(.("Dataset weights ('{name}') are applied: counts and percentages sum exact row weights (total weight {wTotal} across {n} analyzed observations) without rounding. Weighting adjusts point estimates only and does not model complex-survey variance."),
                     name = w_info$name, wTotal = w_str, n = n_final)
            } else {
                .fmt(.("Dataset weights are applied: counts and percentages sum exact row weights (total weight {wTotal} across {n} analyzed observations) without rounding. Weighting adjusts point estimates only and does not model complex-survey variance."),
                     wTotal = w_str, n = n_final)
            }
            private$.addNotice("INFO", .("Dataset weights are applied"), w_msg)
        },

        # What the two plots draw: the counts and the percentage of each band.
        .setPlotStates = function(plotData, pct_base) {
            plotState <- plotData
            gender_totals <- tapply(plotData$n, as.character(plotData$Gender), sum)
            plotState$pct <- if (pct_base == "total") {
                plotData$n / sum(plotData$n) * 100
            } else {
                denom <- as.numeric(gender_totals[as.character(plotData$Gender)])
                ifelse(denom > 0, plotData$n / denom * 100, 0)
            }

            self$results$plot$setState(plotState)

            if (isTRUE(self$options$enableGGCharts)) {
                if (!requireNamespace("ggcharts", quietly = TRUE)) {
                    private$.addNotice(
                        "WARNING",
                        .("The ggcharts pyramid cannot be drawn"),
                        .("The R package 'ggcharts' is not installed, so the second pyramid (the 'Age Pyramid (Split-Panel)' plot) is empty. The main Age Pyramid plot and the Population Data table above are complete and unaffected. To get the split-panel version, install the package with install.packages(\"ggcharts\") and re-run; otherwise clear the 'Split-panel pyramid' checkbox to hide the empty plot.")
                    )
                }
                self$results$plotGGCharts$setState(plotState)
            } else {
                self$results$plotGGCharts$setState(NULL)
            }
        },

        .run = function() {
            private$.noticeList <- list()

            # Check if required options (age and gender) are provided
            if (is.null(self$options$age) || is.null(self$options$gender)) {
                private$.startRun()
                private$.renderWelcome()
                if (!is.null(self$options$age))
                    private$.addNotice("INFO", .("Choose Gender"),
                        .("Select a categorical gender variable to split the age distribution."))
                if (!is.null(self$options$gender))
                    private$.addNotice("INFO", .("Choose Age"),
                        .("Select a numeric age variable to define the age bands."))
                return()
            }
            self$results$welcome$setVisible(FALSE)

            # Every reject() comes before the first write, so a refused run leaves the previous results for
            # jamovi to grey.
            private$.checking <- TRUE
            if (nrow(self$data) == 0L)
                private$.rejectClean(.("Data contains no (complete) rows"))

            age <- self$options$age
            gender <- self$options$gender

            if (identical(age, gender)) {
                private$.rejectClean(.fmt(
                    .("The variable '{column}' is selected for both Age and Gender. Choose a numeric age column for Age and a separate categorical column for Gender."),
                    column = age))
            }

            # Validate and resolve Female / Male levels BEFORE data cleaning
            lvl <- private$.resolveGenderLevels(self$data, gender)
            if (is.null(lvl))
                return()

            # Clean data, extract weights, filter invalid ages and unrecognized genders
            cleaned <- private$.cleanAndWeightData(
                raw_data = self$data,
                age = age,
                gender = gender,
                female_level = lvl$female_level,
                male_level = lvl$male_level
            )
            mydata <- cleaned$mydata
            n_initial <- cleaned$n_initial
            n_invalid_weight <- cleaned$n_invalid_weight
            n_invalid_age <- cleaned$n_invalid_age
            n_missing_gender <- cleaned$n_missing_gender
            is_weighted <- cleaned$is_weighted
            w_info <- cleaned$w_info

            raw_ag <- self$options$age_groups
            age_groups <- if (is.character(raw_ag) && length(raw_ag) == 1L && !is.na(raw_ag)) raw_ag else "custom"
            show_empty_bands <- isTRUE(self$options$show_empty_bands)
            max_age <- max(mydata[["Age"]], na.rm = TRUE)

            # Resolve age breaks, closure convention, and 200-band cap BEFORE
            # emitting post-binning notices (so an abort on > 200 bands does not
            # stack an Age > 120 notice claiming rows were plotted in a pyramid).
            brk <- private$.resolveAgeBreaks(age_groups, max_age)
            if (is.null(brk))
                return()
            breaks_seq <- brk$breaks_seq
            use_right <- brk$use_right
            using_bin_width_breaks <- brk$using_bin_width_breaks

            # Bin ages FIRST so out-of-range rows are excluded before computing
            # age_whole, labels, Age > 120, or band-width notices.
            raw_bin <- cut(mydata[["Age"]],
                           include.lowest = TRUE,
                           right = use_right,
                           breaks = breaks_seq,
                           labels = FALSE)
            n_unbinned <- as.integer(sum(is.na(raw_bin)))
            if (n_unbinned > 0L) {
                keep_binned <- !is.na(raw_bin)
                mydata <- mydata[keep_binned, , drop = FALSE]
                raw_bin <- raw_bin[keep_binned]
            }
            n_final <- nrow(mydata)
            if (n_final == 0L) {
                private$.rejectClean(.("No observations fall within the specified age break range. Adjust the custom age breaks or bin width so they cover the data."))
            }

            private$.noteImplausibleAges(mydata[["Age"]], raw_bin, show_empty_bands)

            # Exact integer equality guarantees consistency with cut()'s strict inequality
            age_whole <- all(mydata[["Age"]] == round(mydata[["Age"]]))
            labels <- private$.create_age_labels(
                breaks_seq,
                right = use_right,
                include_lowest = TRUE,
                whole_ages = age_whole,
                last_width = if (using_bin_width_breaks) self$options$bin_width else NULL
            )
            # Repeated display labels become a single factor level and would merge bins.
            finite_breaks <- breaks_seq[is.finite(breaks_seq)]
            if (anyDuplicated(labels) || anyDuplicated(as.character(finite_breaks))) {
                private$.rejectClean(.("Age boundaries are too close to distinguish in the table. Use more widely spaced breaks."))
            }
            mydata[["Pop"]] <- factor(raw_bin, levels = seq_along(labels), labels = labels)

            band_totals <- as.integer(table(mydata[["Pop"]]))
            occupied_idx <- which(band_totals > 0L)
            n_occupied_bands <- length(occupied_idx)
            n_displayed_bands <- if (show_empty_bands && n_occupied_bands >= 2L) {
                max(occupied_idx) - min(occupied_idx) + 1L
            } else {
                n_occupied_bands
            }

            private$.noteGapBands(labels, occupied_idx, show_empty_bands)

            private$.emitPostCutNotices(
                breaks_seq = breaks_seq,
                labels = labels,
                use_right = use_right,
                using_bin_width_breaks = using_bin_width_breaks,
                age_whole = age_whole,
                occupied_idx = occupied_idx,
                n_displayed_bands = n_displayed_bands,
                n_final = n_final
            )

            # Aggregate counts or exact row weights per (Gender, Pop) ----
            private$.checkpoint()
            plotData <- private$.countBands(mydata, is_weighted, show_empty_bands, labels, occupied_idx)

            total_weight <- sum(plotData$n, na.rm = TRUE)
            if (!is.finite(total_weight))
                private$.rejectClean(.("The total weight is too large. Rescale all weights by the same factor and try again."))
            private$.startRun()
            if (is_weighted) private$.noteWeights(w_info, total_weight, n_final)

            raw_pb <- self$options$pct_base
            pct_base <- if (is.character(raw_pb) && length(raw_pb) == 1L && !is.na(raw_pb)) raw_pb else "within_gender"

            private$.setPlotStates(plotData, pct_base)

            # Validate custom color inputs so invalid strings surface an INFO notice
            private$.validateCustomColors()

            # Pivot data for Population Data table (descending age order)
            plotData2 <- plotData %>%
                tidyr::pivot_wider(names_from = Gender,
                                   values_from = n,
                                   values_fill = list(n = 0)) %>%
                dplyr::arrange(dplyr::desc(Pop)) %>%
                dplyr::filter(!is.na(Pop)) %>%
                dplyr::mutate(Pop = as.character(Pop)) %>%
                as.data.frame()
            if (!("Female" %in% names(plotData2))) plotData2$Female <- 0
            if (!("Male" %in% names(plotData2))) plotData2$Male <- 0
            total_female <- sum(plotData2$Female, na.rm = TRUE)
            total_male <- sum(plotData2$Male, na.rm = TRUE)

            private$.emitDataQualityNotices(
                n_initial = n_initial,
                n_final = n_final,
                n_invalid_weight = n_invalid_weight,
                n_invalid_age = n_invalid_age,
                n_missing_gender = n_missing_gender,
                n_unbinned = n_unbinned,
                total_female = total_female,
                total_male = total_male,
                n_occupied_bands = n_occupied_bands,
                band_totals = band_totals,
                gender = gender,
                is_single_gender = lvl$is_single_gender
            )

            private$.populatePyramidTable(
                plotData2 = plotData2,
                total_female = total_female,
                total_male = total_male,
                pct_base = pct_base,
                is_weighted = is_weighted,
                total_weight = total_weight,
                n_final = n_final
            )

            private$.populateDataSummary(
                n_initial = n_initial,
                n_final = n_final,
                is_single_gender = lvl$is_single_gender,
                female_level = lvl$female_level,
                male_level = lvl$male_level,
                single_gender_label = lvl$single_gender_label,
                n_invalid_weight = n_invalid_weight,
                n_invalid_age = n_invalid_age,
                n_missing_gender = n_missing_gender,
                n_unbinned = n_unbinned,
                is_weighted = is_weighted,
                total_weight = total_weight
            )

            private$.populateSummary(
                mydata = mydata,
                plotData2_bands = plotData2,
                total_female = total_female,
                total_male = total_male,
                is_weighted = is_weighted,
                total_weight = total_weight,
                n_final = n_final,
                n_initial = n_initial,
                pct_base = pct_base,
                n_displayed_bands = n_displayed_bands
            )

            private$.populateExplanations(
                use_right = use_right,
                pct_base = pct_base,
                is_weighted = is_weighted,
                show_empty_bands = show_empty_bands,
                single_gender = total_female == 0 || total_male == 0
            )
        },

        .plot = function(image, ggtheme, theme, ...) {
            if (is.null(self$options$age) || is.null(self$options$gender))
                return()

            # No self$data read here on purpose (requiresData: false): image$state
            # holds the compact aggregated frame and guards empty/error runs.
            plotData <- image$state
            if (is.null(plotData))
                return(FALSE)

            plotData$Pop <- factor(as.character(plotData$Pop), levels = unique(as.character(plotData$Pop)))

            use_pct <- identical(self$options$plot_values, "percent") && !is.null(plotData$pct)
            plotData$v <- if (use_pct) plotData$pct else plotData$n
            y_label <- if (!use_pct) {
                .("Population Count")
            } else if (identical(self$options$pct_base, "total")) {
                .("Percent of all observations")
            } else {
                .("Percent within gender")
            }
            y_max <- max(plotData$v, na.rm = TRUE)

            raw_title <- self$options$plot_title
            plot_title <- if (is.character(raw_title) && length(raw_title) == 1L && !is.na(raw_title)) raw_title else .("Age Pyramid")

            pal_cols <- private$.resolvePaletteColors(self$options$color_palette, theme, is_ggcharts = FALSE)

            border_col <- if (!self$options$originaltheme && is.list(theme) &&
                !is.null(theme$color) && length(theme$color) >= 1L && !is.na(theme$color[1L])) {
                theme$color[1L]
            } else {
                "black"
            }
            plot <- ggplot2::ggplot(data = plotData,
                                    mapping = ggplot2::aes(
                                        x = Pop,
                                        y = ifelse(Gender == "Female", -v, v),
                                        fill = Gender
                                    )) +
                ggplot2::geom_col(width = 0.7, color = border_col, show.legend = TRUE) +
                ggplot2::coord_flip() +
                ggplot2::scale_y_continuous(labels = if (use_pct) function(x) paste0(abs(x), "%") else abs,
                                            limits = c(-y_max, y_max)
                ) +
                ggplot2::labs(x = .("Age Group"),
                              y = y_label,
                              title = plot_title,
                              fill = .("Gender"))

            # Apply theme BEFORE scale_fill_manual(): jmvcore's ggtheme is a list
            # containing both the theme and ggPalette() (an unnamed discrete fill
            # scale), which otherwise silently overwrites the chosen palette.
            if (!self$options$originaltheme) {
                theme_no_fill <- if (is.list(ggtheme) && !inherits(ggtheme, "theme")) {
                    Filter(function(el) !(inherits(el, "Scale") && "fill" %in% el$aesthetics), ggtheme)
                } else {
                    ggtheme
                }
                plot <- plot + theme_no_fill
            } else {
                plot <- plot +
                    ggplot2::theme_minimal() +
                    ggplot2::theme(
                        plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
                        axis.text = ggplot2::element_text(size = 10),
                        axis.title = ggplot2::element_text(size = 12),
                        legend.position = "bottom"
                    )
            }

            plot <- plot +
                ggplot2::scale_fill_manual(values = pal_cols,
                                           labels = c("Female" = .("Female"), "Male" = .("Male")))

            print(plot)
            return(TRUE)
        },

        .plotGGCharts = function(image, ggtheme, theme, ...) {
            if (!self$options$enableGGCharts)
                return(FALSE)

            if (is.null(self$options$age) || is.null(self$options$gender))
                return(FALSE)

            plotData <- image$state
            if (is.null(plotData))
                return(FALSE)

            use_pct <- identical(self$options$plot_values, "percent") && !is.null(plotData$pct)
            raw_counts <- plotData[, c("Pop", "n"), drop = FALSE]
            if (use_pct) {
                plotData$n <- plotData$pct
            }
            plotData$pct <- NULL

            # ggcharts::pyramid_chart() assigns sides and colors from the first
            # appearance order of `group`. Use a completed Female/Male grid so
            # side assignment and age-bin alignment are deterministic.
            plotData <- private$.prepare_ggcharts_data(plotData)
            if (nrow(plotData) == 0L)
                return(FALSE)
            plotData$Gender <- unname(c(Female = .("Female"), Male = .("Male"))[plotData$Gender])

            raw_sort <- self$options$ggcharts_sort
            sort_option <- if (is.character(raw_sort) && length(raw_sort) == 1L && !is.na(raw_sort) &&
                               raw_sort %in% c("no", "ascending", "descending")) {
                raw_sort
            } else {
                "no"
            }

            # In percent mode, pre-order Pop by true population count and pass
            # sort = "no" so sorting always reflects population count.
            ggcharts_sort_arg <- sort_option
            if (use_pct && sort_option != "no") {
                pop_lvls <- levels(plotData$Pop)
                tot_by_pop <- vapply(pop_lvls, function(lvl) {
                    sum(raw_counts$n[as.character(raw_counts$Pop) == lvl], na.rm = TRUE)
                }, numeric(1))
                ord <- order(tot_by_pop, decreasing = identical(sort_option, "ascending"))
                ordered_lvls <- pop_lvls[ord]
                plotData$Pop <- factor(as.character(plotData$Pop), levels = ordered_lvls)
                plotData <- plotData[order(match(plotData$Gender, c(.("Female"), .("Male"))),
                                           as.integer(plotData$Pop)), , drop = FALSE]
                ggcharts_sort_arg <- "no"
            }

            bar_colors <- unname(private$.resolvePaletteColors(self$options$ggcharts_colors, theme, is_ggcharts = TRUE))

            raw_gtitle <- self$options$ggcharts_title
            plot_title <- if (is.character(raw_gtitle) && length(raw_gtitle) == 1L && !is.na(raw_gtitle)) {
                raw_gtitle
            } else {
                .("Age Pyramid (Split-Panel)")
            }

            raw_xlab <- self$options$ggcharts_xlab
            xlab_text <- if (is.character(raw_xlab) && length(raw_xlab) == 1L && !is.na(raw_xlab)) {
                raw_xlab
            } else {
                .("Population")
            }
            if (use_pct && (identical(trimws(xlab_text), "Population") ||
                            identical(trimws(xlab_text), .("Population")))) {
                xlab_text <- if (identical(self$options$pct_base, "total")) {
                    .("Percent of all observations")
                } else {
                    .("Percent within gender")
                }
            }

            fg_theme <- if (is.list(theme) && !is.null(theme$color) &&
                            length(theme$color) >= 1L && !is.na(theme$color[1L])) {
                theme$color[1L]
            } else {
                NULL
            }

            # ggcharts 0.2.1 internally calls ggplot2::expand_scale() (deprecated in
            # ggplot2 3.3.0); muffle only that specific upstream deprecation warning
            # so genuine ggplot2/ggcharts warnings still surface.
            tryCatch({
                plot <- withCallingHandlers(
                    ggcharts::pyramid_chart(
                        data = plotData,
                        x = Pop,
                        y = n,
                        group = Gender,
                        bar_colors = bar_colors,
                        sort = ggcharts_sort_arg,
                        xlab = xlab_text,
                        title = plot_title
                    ),
                    warning = function(w) {
                        if (grepl("expand_scale", conditionMessage(w), fixed = TRUE)) {
                            invokeRestart("muffleWarning")
                        }
                    }
                )

                if (use_pct) {
                    limit <- max(abs(plotData$n), na.rm = TRUE)
                    pct_lab <- function(x) paste0(abs(x), "%")
                    plot[[1L]] <- suppressMessages(
                        plot[[1L]] + ggplot2::scale_y_reverse(
                            limits = c(limit, 0),
                            expand = ggplot2::expansion(mult = c(0.05, 0)),
                            labels = pct_lab
                        )
                    )
                    plot[[2L]] <- suppressMessages(
                        plot[[2L]] + ggplot2::scale_y_continuous(
                            limits = c(0, limit),
                            expand = ggplot2::expansion(mult = c(0, 0.05)),
                            labels = pct_lab
                        )
                    )
                }

                # Adapt ggcharts' hard-coded light theme to jamovi's Light/Dark colors
                if (!is.null(fg_theme)) {
                    theme_adapt <- ggplot2::theme(
                        text = ggplot2::element_text(color = fg_theme),
                        axis.text.x = ggplot2::element_text(color = fg_theme),
                        plot.title = ggplot2::element_text(color = fg_theme),
                        panel.background = ggplot2::element_rect(fill = "transparent", color = NA),
                        plot.background = ggplot2::element_rect(fill = "transparent", color = NA)
                    )
                    plot[[1L]] <- plot[[1L]] + theme_adapt
                    plot[[2L]] <- plot[[2L]] + theme_adapt +
                        ggplot2::theme(axis.text.y = ggplot2::element_text(
                            hjust = 0.5, color = fg_theme, margin = ggplot2::margin(l = 10, r = 10)
                        ))
                    plot <- plot + patchwork::plot_annotation(
                        theme = ggplot2::theme(
                            plot.background = ggplot2::element_rect(fill = "transparent", color = NA),
                            plot.title = ggplot2::element_text(color = fg_theme),
                            plot.caption = ggplot2::element_text(hjust = 0.5, size = 13, color = fg_theme)
                        )
                    )
                }

                print(plot)
                return(TRUE)
            }, error = function(e) {
                n_groups <- length(unique(as.character(plotData$Pop)))
                wrap <- function(x) paste(strwrap(x, width = 62), collapse = "\n")
                fg_fallback <- if (!is.null(fg_theme)) fg_theme else "black"
                fallback <- ggplot2::ggplot() +
                    ggplot2::annotate(
                        "text", x = 0, y = 0, hjust = 0.5, vjust = 0.5, size = 3.5,
                        color = fg_fallback,
                        label = paste(
                            wrap(.("The split-panel pyramid could not be drawn.")),
                            wrap(.fmt(.("(Rows received: {nRows}; age groups they cover: {nGroups}.)"),
                                      nRows = nrow(plotData), nGroups = n_groups)),
                            "",
                            wrap(.("The main Age Pyramid plot and the Population Data table above are complete and unaffected - only this second, optional plot is missing.")),
                            "",
                            wrap(.("What to try next: widen the age bin width (or choose a preset) so more than one age group is produced, and check that any custom bar colors are valid color names or #RRGGBB codes. If you do not need this view, clear the 'Split-panel pyramid' checkbox to hide it.")),
                            "",
                            wrap(.fmt(.("Technical detail: {message}"), message = e$message)),
                            sep = "\n"
                        )
                    ) +
                    ggplot2::theme_void() +
                    ggplot2::theme(
                        panel.background = ggplot2::element_rect(fill = "transparent", color = NA),
                        plot.background = ggplot2::element_rect(fill = "transparent", color = NA)
                    )
                print(fallback)
                return(TRUE)
            })
        },

        .prepare_ggcharts_data = function(plotData) {
            if (is.null(plotData) || nrow(plotData) == 0L)
                return(plotData)

            observed_pop <- unique(as.character(plotData$Pop[!is.na(plotData$Pop)]))
            pop_levels <- if (is.factor(plotData$Pop)) {
                levels(plotData$Pop)[levels(plotData$Pop) %in% observed_pop]
            } else {
                observed_pop
            }

            if (length(pop_levels) == 0L)
                return(plotData[0, , drop = FALSE])

            plotData %>%
                dplyr::filter(!is.na(Pop)) %>%
                dplyr::mutate(
                    Gender = factor(as.character(Gender), levels = c("Female", "Male")),
                    Pop = factor(as.character(Pop), levels = pop_levels)
                ) %>%
                dplyr::filter(!is.na(Gender), !is.na(Pop)) %>%
                tidyr::complete(
                    Gender = factor(c("Female", "Male"), levels = c("Female", "Male")),
                    Pop = factor(pop_levels, levels = pop_levels),
                    fill = list(n = 0)
                ) %>%
                dplyr::arrange(Gender, Pop) %>%
                dplyr::mutate(Gender = as.character(Gender)) %>%
                as.data.frame()
        },

        .is_valid_color = function(x) {
            if (is.null(x) || length(x) != 1L || is.na(x))
                return(FALSE)
            x <- trimws(x)
            if (nchar(x) == 0L)
                return(FALSE)
            tryCatch({
                grDevices::col2rgb(x)
                TRUE
            }, error = function(e) FALSE)
        },

        # Extract and validate jamovi row weights (integer or fractional).
        .extractWeights = function(data) {
            raw_w <- attr(data, "jmv-weights", exact = TRUE)
            if (is.null(raw_w)) {
                return(list(
                    weighted = FALSE,
                    w = rep(1, nrow(data)),
                    name = NULL
                ))
            }
            if (!is.numeric(raw_w) || length(raw_w) != nrow(data)) {
                private$.rejectClean(
                    .("The weight variable is invalid or does not match the number of dataset rows.")
                )
            }
            if (any(is.nan(raw_w)) || any(!is.na(raw_w) & (!is.finite(raw_w) | raw_w < 0))) {
                private$.rejectClean(
                    .("Weights must be finite and non-negative. Check the weight variable for negative, infinite, or NaN values.")
                )
            }
            list(
                weighted = TRUE,
                w = as.numeric(raw_w),
                name = attr(data, "jmv-weights-name", exact = TRUE)
            )
        },

        .bin_width_breaks = function(max_age) {
            bin_width <- if (!is.null(self$options$bin_width)) self$options$bin_width else 5
            if (!is.numeric(bin_width) || length(bin_width) != 1L ||
                is.na(bin_width) || !is.finite(bin_width) || bin_width <= 0) {
                private$.rejectClean(.("Bin width must be a positive number"))
            }
            upper_bound <- max(max_age, bin_width)
            n_steps <- floor(upper_bound / bin_width + 1e-12)
            n_bands <- n_steps + 1
            if (!is.finite(n_bands) || n_bands > 200) {
                return(structure(numeric(0), too_many_bands = n_bands))
            }
            finite_breaks <- unique(as.numeric(sprintf("%.12g", seq.int(0, n_steps) * bin_width)))
            c(finite_breaks, Inf)
        },

        .create_age_labels = function(breaks, right = FALSE, include_lowest = TRUE,
                                      whole_ages = TRUE, last_width = NULL) {
            if (length(breaks) < 2L) return(c())

            whole <- function(z) is.finite(z) && z == round(z)
            n_bands <- length(breaks) - 1L

            labels <- character(n_bands)
            for (i in seq_len(n_bands)) {
                lower <- breaks[i]
                upper <- breaks[i + 1L]
                is_first <- i == 1L
                is_last <- i == n_bands

                if (right) {
                    closed_below <- is_first && include_lowest
                    if (is.infinite(upper)) {
                        if (!is.null(last_width) && is.finite(last_width) && last_width > 0) {
                            top_upper <- as.numeric(sprintf("%.12g", lower + last_width))
                            if (closed_below) {
                                labels[i] <- paste(lower, top_upper, sep = "-")
                            } else if (whole(lower) && whole(top_upper) && whole_ages) {
                                labels[i] <- if ((lower + 1) == top_upper) as.character(top_upper)
                                             else paste(lower + 1, top_upper, sep = "-")
                            } else {
                                labels[i] <- paste0(">", lower, "-", top_upper)
                            }
                        } else if (closed_below) {
                            labels[i] <- paste0(lower, "+")
                        } else if (whole(lower) && whole_ages) {
                            labels[i] <- paste0(lower + 1, "+")
                        } else {
                            labels[i] <- paste0(">", lower)
                        }
                    } else if (closed_below) {
                        labels[i] <- paste(lower, upper, sep = "-")
                    } else if (whole(lower) && whole(upper) && whole_ages) {
                        labels[i] <- if ((lower + 1) == upper) as.character(upper)
                                     else paste(lower + 1, upper, sep = "-")
                    } else {
                        labels[i] <- paste0(">", lower, "-", upper)
                    }
                } else {
                    if (is.infinite(upper)) {
                        if (!is.null(last_width) && is.finite(last_width) && last_width > 0) {
                            if (whole(lower) && whole(last_width)) {
                                if (last_width == 1 && lower == 0) {
                                    labels[i] <- "<1"
                                } else if (last_width == 1) {
                                    labels[i] <- as.character(lower)
                                } else {
                                    labels[i] <- paste(lower, lower + last_width - 1, sep = "-")
                                }
                            } else {
                                top_upper <- as.numeric(sprintf("%.12g", lower + last_width))
                                labels[i] <- paste0(lower, "-<", top_upper)
                            }
                        } else {
                            labels[i] <- paste0(lower, "+")
                        }
                    } else if (is_last && include_lowest) {
                        labels[i] <- paste(lower, upper, sep = "-")
                    } else if (whole(lower) && whole(upper) && (upper - lower) == 1 && lower == 0) {
                        labels[i] <- "<1"
                    } else if (whole(lower) && whole(upper) && (upper - lower) == 1) {
                        labels[i] <- as.character(lower)
                    } else if (whole(lower) && whole(upper) && (upper - lower) >= 1) {
                        labels[i] <- paste(lower, upper - 1, sep = "-")
                    } else {
                        labels[i] <- paste0(lower, "-<", upper)
                    }
                }
            }
            return(labels)
        },

        # Rows of the Data Summary table. `excluded` names the exclusions this run found.
        # rows-in-run: dataInfo an exclusion has a row only when the data hold such observations
        .layoutDataInfo = function(weighted, single_gender, excluded = character()) {
            metrics <- c(
                initial = .("Initial observations"),
                final = .("Final observations"),
                total_weight = if (weighted) .("Total weight"),
                c(excluded = .("Excluded"),
                  source_na = .("Excluded: missing age/gender (source NA)"),
                  invalid_weight = .("Excluded: zero or missing weight"),
                  invalid_age = .("Excluded: unusable ages (non-numeric, negative or infinite)"),
                  missing_gender = .("Excluded: missing/unrecognized gender"),
                  unbinned = .("Excluded: outside age-break range"))[excluded],
                if (single_gender) c(cohort_type = .("Cohort type"))
                else c(female_level = .("Female level"), male_level = .("Male level")))
            .layoutRows(self$results$dataInfo, names(metrics), lapply(unname(metrics), function(x) list(metric = x)))
        },

        .populateDataSummary = function(n_initial, n_final, is_single_gender,
                                        female_level, male_level, single_gender_label,
                                        n_invalid_weight = 0L, n_invalid_age = 0L,
                                        n_missing_gender = 0L, n_unbinned = 0L,
                                        is_weighted = FALSE, total_weight = NA_real_) {
            tbl <- self$results$dataInfo
            n_excluded <- n_initial - n_final
            weighted <- is_weighted && is.finite(total_weight)
            excluded <- c(excluded = n_excluded,
                source_na = n_excluded - n_invalid_weight - n_invalid_age - n_missing_gender - n_unbinned,
                invalid_weight = n_invalid_weight, invalid_age = n_invalid_age,
                missing_gender = n_missing_gender, unbinned = n_unbinned)
            excluded <- if (n_excluded > 0L) excluded[excluded > 0]
            private$.layoutDataInfo(weighted, is_single_gender, names(excluded))
            fill <- function(key, count = "", pct = "", details = "") {
                tbl$setRow(rowKey = key, values = list(count = count, pct = pct,
                                                       details = .descriptivesCellText(details)))
            }

            fill("initial", as.integer(n_initial))
            fill("final", as.integer(n_final))
            if (weighted)
                fill("total_weight", details = private$.formatNumber(total_weight, 4L))
            for (key in names(excluded))
                fill(key, as.integer(excluded[[key]]),
                     if (key == "excluded") n_excluded / n_initial else "")
            if (is_single_gender) {
                fill("cohort_type", details = .fmt(.("Single-gender ({level})"), level = single_gender_label))
            } else {
                fill("female_level", details = as.character(female_level))
                fill("male_level", details = as.character(male_level))
            }
            invisible(NULL)
        }
    )
)
