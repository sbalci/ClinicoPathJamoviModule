#' @title Summary of Categorical Variables
#' @return Category frequencies, visual summaries and explanatory text.
#'
#' @importFrom R6 R6Class
#' @import jmvcore
#'
# Improved version of reportcatClass with enhanced messages and formatting
reportcatClass <- if (requireNamespace("jmvcore")) R6::R6Class(
    "reportcatClass",
    inherit = reportcatBase,
    public = list(
        #' @description
        #' Create a new \code{reportcatClass} analysis instance.
        #' @param options A \code{reportcatOptions} object specifying analysis options.
        #' @param data Optional data frame containing the variables to summarize.
        #' @param ... Additional arguments passed to \code{super$initialize()}.
        initialize = function(options, data = NULL, ...) {
            data <- .descriptivesInput(data, options)
            super$initialize(options = options, data = data, ...)
            # Handle integer and fractional jamovi weights directly in .run()
            # instead of letting jmvcore:::expandWeights() round weights < 0.5
            # to zero and distort fractional survey/IPTW proportions.
            private$.weightsSupport <- "full"
        }
    ),
    private = list(
        .sourcifyOption = function(option) {
            if (!option$name %in% names(formals(reportcat))) return("")
            if (option$name == "data") return("data = data")
            value <- option$value
            if (is.list(value)) return("")
            if (is.character(value)) {
                if (length(value) == 0L || any(is.na(value)) || identical(value, option$default))
                    return("")
                quoted <- encodeString(value, quote = '"')
                rhs <- if (length(quoted) == 1L) quoted else paste0("c(", paste(quoted, collapse = ", "), ")")
                return(paste0(option$name, " = ", rhs))
            }
            if (option$name == "vars") return("")
            super$.sourcifyOption(option)
        },

        .run = function() {

            # aboutAnalysis is declared visible: true, so it must be populated
            # before any early return - otherwise the very first screen shows an
            # empty "About This Analysis" heading whose text tells the user to
            # select variables.
            self$results$aboutAnalysis$setContent(private$.generateAboutContent())

            # Check if any variables have been selected.
            # Enhanced welcome message with HTML formatting for a more user-friendly experience.
            if (length(self$options$vars) == 0) {
                private$.showWelcome()
                return()
            } else {

                # library-audit 2026-12-29 meddecide [MEDIUM] DONE: jamovi restores the previous text but
                #   not that it was shown, so show it again; a refused run then has it to grey.
                for (item in c("text", "text1", "clinicalSummary", "reportSentences", "assumptions"))
                    if (nzchar(gsub("<[^>]*>|\\s", "", self$results[[item]]$content)))
                        self$results[[item]]$setVisible(TRUE)
                if (self$results$frequencies$rowCount > 0L)
                    self$results$frequencies$setVisible(TRUE)

                # Fatal validation goes through jmvcore::reject(): jamovi greys
                # the pane and shows the message with the previous results left
                # in place while the user edits, instead of collapsing them to a
                # lone error panel. reject() text is rendered as plain text by
                # jamovi, so variable names are NOT html-escaped here.
                mydata <- self$data
                # Raw, unquoted, deduplicated variable names: every downstream
                # use is mydata[[myvar]], which needs the raw name. Deduplicating
                # prevents data.frame subsetting (`mydata[myvars]`) from
                # fabricating ".1" suffixes when an R caller repeats a name.
                myvars <- unique(unlist(self$options$vars))
                if (!is.character(myvars) || any(is.na(myvars))) {
                    jmvcore::reject(
                        .("Selected variable names must be non-missing character strings."),
                        code = "invalid_vars"
                    )
                }
                missing_cols <- setdiff(myvars, names(mydata))
                if (length(missing_cols) > 0L) {
                    jmvcore::reject(
                        .fmt(
                            .("Selected variables were not found in the dataset: {vars}."),
                            vars = paste(missing_cols, collapse = ", ")
                        ),
                        code = "missing_vars"
                    )
                }

                if (nrow(self$data) == 0) {
                    jmvcore::reject(
                        .("The dataset has no rows. Check whether a row filter is excluding every case."),
                        code = "no_rows")
                }

                wt <- private$.computeWeights(mydata)

                # Validate that selected variables are actually categorical
                # (unreachable from the GUI - permitted: [factor] - and from the
                # wrapper, which coerces with as.factor; kept as defence).
                non_categorical <- myvars[!sapply(mydata[myvars], function(x) is.factor(x) || is.character(x))]
                if (length(non_categorical) > 0) {
                    jmvcore::reject(
                        .fmt(
                            .("Non-categorical variables detected: {vars}. Please select only categorical (factor or character) variables."),
                            vars = paste(non_categorical, collapse = ", ")),
                        code = "not_categorical")
                }

                # Normalize genuine NA factor levels and blank/whitespace-only
                # strings ("", common on R CSV imports) to missing values while
                # preserving literal "NA" labels, ordered class, and jamovi
                # values metadata. Matches .rocOutcomeCoding() in R/utils.R.
                blank_recoded_vars <- character(0)
                for (var in myvars) {
                    x <- mydata[[var]]
                    if (is.factor(x)) {
                        old_levels <- levels(x)
                        non_na_blank <- !is.na(old_levels) & private$.blankLabel(old_levels)
                        blank_mask <- is.na(old_levels) | non_na_blank
                        if (any(blank_mask)) {
                            if (any(non_na_blank) &&
                                any(as.character(x) %in% old_levels[non_na_blank], na.rm = TRUE)) {
                                blank_recoded_vars <- c(blank_recoded_vars, var)
                            }
                            values <- attr(x, "values", exact = TRUE)
                            new_levels <- old_levels
                            new_levels[blank_mask] <- NA_character_
                            levels(x) <- new_levels
                            if (!is.null(values) && length(values) == length(old_levels))
                                attr(x, "values") <- values[!blank_mask]
                            mydata[[var]] <- x
                        }
                    } else if (is.character(x)) {
                        is_blank_char <- !is.na(x) & private$.blankLabel(x)
                        if (any(is_blank_char)) {
                            blank_recoded_vars <- c(blank_recoded_vars, var)
                            x[is_blank_char] <- NA_character_
                            mydata[[var]] <- x
                        }
                    }
                }

                # Catch numeric vectors with NaN or -Inf that the generated R
                # wrapper silently coerced via as.factor() (which turns numeric
                # NaN into the observed level "NaN"). Only inspect OBSERVED
                # levels without jamovi values metadata, and do not reject
                # "Inf" alone (which can be a legitimate clinical abbreviation
                # such as "Inferior" or "Infiltrating" - instead warn below if
                # "Inf" appears alongside numeric-only observed levels).
                non_finite_numeric <- character(0)
                inf_numeric_advisory <- character(0)
                for (var in myvars) {
                    x <- mydata[[var]]
                    if (!is.factor(x) || !is.null(attr(x, "values", exact = TRUE))) next
                    obs_tbl <- table(x, useNA = "no")
                    obs_lvs <- names(obs_tbl)[as.integer(obs_tbl) > 0L]
                    if (length(obs_lvs) == 0L) next
                    all_num_like <- all(obs_lvs %in% c("NaN", "Inf", "-Inf") |
                                            !is.na(suppressWarnings(as.numeric(obs_lvs))))
                    if (!all_num_like) next
                    if (any(obs_lvs %in% c("NaN", "-Inf"))) {
                        non_finite_numeric <- c(non_finite_numeric, var)
                    } else if ("Inf" %in% obs_lvs && length(setdiff(obs_lvs, "Inf")) > 0L) {
                        inf_numeric_advisory <- c(inf_numeric_advisory, var)
                    }
                }
                if (length(non_finite_numeric) > 0) {
                    jmvcore::reject(
                        .fmt(
                            .("Non-finite numeric values (NaN or -Inf) were detected in {vars}. Select only categorical (factor or character) variables, or recode non-finite numeric values to NA before summarizing."),
                            vars = paste(non_finite_numeric, collapse = ", ")),
                        code = "non_finite_numeric")
                }

                # Check for empty factor levels, all-NA, or zero-valid-weight variables
                empty_vars <- myvars[sapply(mydata[myvars], function(x) {
                    if (is.factor(x)) {
                        length(levels(x)) == 0 || sum(wt$w[!is.na(x)]) <= 0
                    } else {
                        sum(wt$w[!is.na(x)]) <= 0 || length(unique(x[!is.na(x)])) == 0
                    }
                })]

                if (length(empty_vars) == length(myvars)) {
                    if (wt$weighted)
                        jmvcore::reject(
                            .("Every selected variable is empty or all-missing among rows with positive weight. Check the weights and selected variables."),
                            code = "all_empty")
                    jmvcore::reject(
                        .fmt(
                            .("Every selected variable was empty or all-missing, so there is nothing to summarize: {vars}. Select at least one variable that has observed categories."),
                            vars = paste(empty_vars, collapse = ", ")),
                        code = "all_empty")
                }

                # Validation passed: reset and hide everything written by the
                # previous run. Runs AFTER fatal checks so a reject() leaves
                # previous results in place in jamovi.
                private$.resetOutputs()

                # Excluded, blank-recoded and 'Inf'-level variables are reported as
                # native banners by .buildNotices(); the Html panel that repeated
                # them (dataWarnings) was removed on 2026-12-19.
                myvars <- myvars[!myvars %in% empty_vars]
                kept_blank_vars <- intersect(blank_recoded_vars, myvars)
                kept_inf_vars <- intersect(inf_numeric_advisory, myvars)

                tab <- self$results$frequencies
                tab$getColumn("weight")$setVisible(wt$weighted)
                tab$setNote("base", if (wt$weighted)
                    .("Rows count observations with positive weight. Percentages use valid weight or total weight, as indicated. Missing values have no valid percentage.")
                else
                    .("Valid percentages exclude missing values. Total percentages use all rows. Missing values have no valid percentage."), init = FALSE)

                # Generate variable-by-variable text summaries
                # lapply(), not purrr::map(): purrr re-wraps an error from the
                # mapped function and drops its code, so a checkpoint restart
                # inside .summarizeVariable() would surface as a failure.
                summaries <- lapply(myvars, function(v) private$.summarizeVariable(v, mydata, wt))
                summary_text <- paste(summaries, collapse = "<br><br>")
                self$results$text$setContent(summary_text)
                self$results$text$setVisible(TRUE)
                tab$setVisible(TRUE)

                # The gt render below is the heavier HTML step; let jamovi poll
                # for option/data changes before committing to it.
                private$.checkpoint()

                # Build visual summary table with pure functional fallback capture (no super-assignment)
                table_res <- private$.buildSummaryTableWithFallback(mydata, myvars, wt)
                self$results$text1$setContent(table_res$html)
                self$results$text1$setVisible(TRUE)

                # Add clinical interpretation (disclosing any excluded all-missing variables)
                clinical_interpretation <- private$.generateClinicalInterpretation(
                    myvars, mydata, excluded_vars = empty_vars, wt = wt
                )
                self$results$clinicalSummary$setContent(clinical_interpretation)
                self$results$clinicalSummary$setVisible(TRUE)

                # Add copy-ready report sentences
                report_sentences <- private$.generateReportSentences(myvars, mydata, wt = wt)
                self$results$reportSentences$setContent(report_sentences)
                self$results$reportSentences$setVisible(TRUE)

                # Add assumptions and data quality guidance
                assumptions_content <- private$.generateAssumptionsContent(weighted = isTRUE(wt$weighted))

                # Add misuse detection
                misuse <- private$.detectMisusePatterns(mydata, myvars, wt = wt)
                if (length(misuse$warnings) > 0) {
                    warning_content <- glue::glue(
                        "<div style='padding: 15px; background-color: rgba(255, 202, 33, 0.23); border: 1px solid #ffeaa7; border-radius: 4px; color: inherit; margin-top: 10px;'>
                        <strong>{title}:</strong><br>{warnings}</div>",
                        title = .("Statistical Guidance"),
                        warnings = paste(misuse$warnings, collapse = "<br>")
                    )
                    assumptions_content <- paste(assumptions_content, warning_content, sep = "<br>")
                }

                self$results$assumptions$setContent(assumptions_content)
                self$results$assumptions$setVisible(TRUE)

                # Publish concise single-line native jmvcore::Notice banners at
                # the top of results in priority order (STRONG_WARNING ->
                # WARNING -> INFO).
                notices <- private$.buildNotices(
                    empty_vars = empty_vars,
                    kept_blank_vars = kept_blank_vars,
                    kept_inf_vars = kept_inf_vars,
                    misuse = misuse,
                    fallback_reason = table_res$fallback_reason,
                    wt = wt,
                    raw_n = nrow(mydata)
                )
                private$.publishNotices(notices)
            }
        },

        .showWelcome = function() {
            private$.resetOutputs()
            todo <- glue::glue("
        <div style='font-family: Arial, sans-serif;'>
          <h2>{welcome_title}</h2>
          <p>{tool_description}</p>
          <p><strong>{instructions_label}:</strong> {instructions_text}
          {variable_types_note}</p>
          <hr>
        </div>",
        welcome_title = .("Welcome to ClinicoPath"),
        tool_description = .("This tool generates a summary of your selected categorical variables."),
        instructions_label = .("Instructions"),
        instructions_text = .("Please select the Variables you wish to analyze."),
        variable_types_note = .("Only Nominal, Ordinal, or Categorical variables (factors) are allowed.")
        )
            self$results$todo$setContent(todo)
            self$results$todo$setVisible(TRUE)
        },

        # Summarize a single categorical variable as formatted HTML lines
        # PCRE horizontal and vertical whitespace include nonbreaking spaces.
        # Keep internal spaces and nonblank labels exactly as recorded.
        .blankLabel = function(x) !nzchar(trimws(x, whitespace = "[\\h\\v]")),

        .summarizeVariable = function(myvar, mydata, wt) {
            x <- mydata[[myvar]]
            total_obs <- wt$total
            missing_obs <- sum(wt$w[is.na(x)])
            valid_obs <- sum(wt$w[!is.na(x)])

            tbl_w <- private$.weightedTable(x, wt$w)
            summar <- data.frame(
                level = names(tbl_w),
                n = as.numeric(tbl_w),
                stringsAsFactors = FALSE
            )
            # Only NOMINAL variables are re-ordered by descending count
            # (stable on ties by declared level order). Ordered factors
            # preserve their declared clinical scale order.
            if (!is.ordered(x) && nrow(summar) > 1L) {
                summar <- summar[order(-summar$n, seq_len(nrow(summar))), , drop = FALSE]
                rownames(summar) <- NULL
            }
            summar$validtotal <- valid_obs

            # Reuse the same ordering and denominators as the visual report.
            tab <- self$results$frequencies
            support <- private$.weightedTable(x, as.numeric(wt$w > 0))
            add_category <- function(label, rows, count, valid_pct) {
                tab$addRow(rowKey = tab$rowCount + 1L, values = list(
                    variable = .descriptivesCellText(myvar), level = .descriptivesCellText(label),
                    rows = as.integer(rows), weight = count, validPercent = valid_pct,
                    totalPercent = count / total_obs))
            }
            # Table$addRow() costs time in proportion to the rows already in
            # the table, so an identifier column of a few thousand levels took
            # many minutes. List the first 100 levels and say how many were left out.
            max_listed <- 100L
            n_omitted <- max(0L, nrow(summar) - max_listed)
            for (i in seq_len(nrow(summar) - n_omitted)) {
                if (i %% 100L == 0L) private$.checkpoint(flush = FALSE)
                add_category(summar$level[i], support[[summar$level[i]]],
                             summar$n[i], summar$n[i] / valid_obs)
            }
            if (missing_obs > 0) {
                label <- .("Missing")
                if (label %in% summar$level)
                    label <- utils::tail(make.unique(c(summar$level, .("Missing (NA)"))), 1L)
                add_category(label, sum(is.na(x) & wt$w > 0), missing_obs, "")
            }
            if (n_omitted > 0L)
                tab$setNote(paste0("omitted:", myvar), sub("\001", .descriptivesCellText(myvar), .fmt(
                    .("{variable}: only the first {shown} of {total} categories are listed."),
                    variable = "\001", shown = max_listed, total = nrow(summar)), fixed = TRUE), init = FALSE)

            count_formatted <- vapply(
                summar$n,
                function(val) private$.formatCount(val, is_int = wt$is_int),
                character(1)
            )
            pct_formatted <- vapply(
                summar$n / summar$validtotal,
                function(p) private$.formatProp(p, html = TRUE),
                character(1)
            )
            description <- glue::glue(
                .("{level}: n = {n}, {percent} of valid cases."),
                level = htmltools::htmlEscape(summar$level),
                n = count_formatted,
                percent = pct_formatted
            )

            if (n_omitted > 0L) {
                description <- c(description[seq_len(max_listed)], if (n_omitted == 1L) {
                    .("1 further category is not listed.")
                } else {
                    .fmt(.("{n} further categories are not listed."), n = n_omitted)
                })
            }

            n_listed <- nrow(summar)
            n_empty <- sum(summar$n <= 0)
            esc_var <- htmltools::htmlEscape(myvar)
            lv_str <- private$.formatCount(n_listed, is_int = TRUE)

            if (!wt$weighted) {
                row_str <- private$.formatCount(total_obs, is_int = TRUE)
                one_row <- (round(total_obs) == 1)
                sentence1 <- if (one_row && n_listed == 1L) {
                    glue::glue(.("<strong>{var}</strong> has 1 row and 1 level."), var = esc_var)
                } else if (one_row) {
                    glue::glue(.("<strong>{var}</strong> has 1 row and {levels} levels."), var = esc_var, levels = lv_str)
                } else if (n_listed == 1L) {
                    glue::glue(.("<strong>{var}</strong> has {rows} rows and 1 level."), var = esc_var, rows = row_str)
                } else {
                    glue::glue(.("<strong>{var}</strong> has {rows} rows and {levels} levels."), var = esc_var, rows = row_str, levels = lv_str)
                }
            } else {
                raw_n <- nrow(mydata)
                raw_str <- private$.formatCount(raw_n, is_int = TRUE)
                wt_str <- private$.formatCount(total_obs, is_int = wt$is_int)
                sentence1 <- if (raw_n == 1L && n_listed == 1L) {
                    glue::glue(.("<strong>{var}</strong> has 1 row (weighted total {wt_total}) and 1 level."), var = esc_var, wt_total = wt_str)
                } else if (raw_n == 1L) {
                    glue::glue(.("<strong>{var}</strong> has 1 row (weighted total {wt_total}) and {levels} levels."), var = esc_var, wt_total = wt_str, levels = lv_str)
                } else if (n_listed == 1L) {
                    glue::glue(.("<strong>{var}</strong> has {rows} rows (weighted total {wt_total}) and 1 level."), var = esc_var, rows = raw_str, wt_total = wt_str)
                } else {
                    glue::glue(.("<strong>{var}</strong> has {rows} rows (weighted total {wt_total}) and {levels} levels."), var = esc_var, rows = raw_str, wt_total = wt_str, levels = lv_str)
                }
            }

            if (n_empty > 0L) {
                empty_phrase <- if (n_empty == 1L) {
                    .("1 of these levels has no observations.")
                } else {
                    glue::glue(
                        .("{count} of these levels have no observations."),
                        count = private$.formatCount(n_empty, is_int = TRUE)
                    )
                }
                sentence1 <- paste0(sentence1, " ", empty_phrase)
            }

            if (!wt$weighted) {
                miss_str <- private$.formatCount(missing_obs, is_int = TRUE)
                sentence2 <- if (round(valid_obs) == 1) {
                    glue::glue(
                        .("Missing values: {count}. Percentages above are of 1 valid case."),
                        count = miss_str
                    )
                } else {
                    glue::glue(
                        .("Missing values: {count}. Percentages above are of {valid} valid cases."),
                        count = miss_str,
                        valid = private$.formatCount(valid_obs, is_int = TRUE)
                    )
                }
            } else {
                sentence2 <- glue::glue(
                    .("Missing values: {count} (weighted). Percentages above are of {valid} weighted valid cases."),
                    count = private$.formatCount(missing_obs, is_int = wt$is_int),
                    valid = private$.formatCount(valid_obs, is_int = wt$is_int)
                )
            }

            paste(c(sentence1, description, sentence2), collapse = "<br>")
        },

        # Build the visual categorical summary table with 2-tier fallback cascade
        # and pure return of any fallback reason (no super-assignment).
        .buildSummaryTableWithFallback = function(mydata, myvars, wt) {
            tryCatch({
                list(
                    html = private$.buildCategoricalSummaryTable(mydata, myvars, wt = wt),
                    fallback_reason = NULL
                )
            }, error = function(e) {
                if (!is.null(e$code)) stop(e)
                reason <- conditionMessage(e)
                html <- tryCatch({
                    private$.gtExtras_style_fallback_cat(mydata, myvars, reason, wt = wt)
                }, error = function(e2) {
                    if (!is.null(e2$code)) stop(e2)
                    tryCatch({
                        private$.create_simple_cat_summary_table(mydata, myvars, reason, wt = wt)
                    }, error = function(e3) {
                        if (!is.null(e3$code)) stop(e3)
                        htmltools::HTML(glue::glue(
                            "<div style='padding: 15px; background-color: rgba(255, 202, 33, 0.23); border: 1px solid #ffeaa7; border-radius: 4px; color: inherit;'><strong>{label}:</strong> {msg}</div>",
                            label = .("Summary table unavailable"),
                            msg = glue::glue(
                                .("The summary table could not be produced ({detail}). The variable summaries above are unaffected."),
                                detail = htmltools::htmlEscape(conditionMessage(e3))
                            )
                        ))
                    })
                })
                list(html = html, fallback_reason = reason)
            })
        },

        # Assemble priority-ordered single-line plain-text native Notices
        # (STRONG_WARNING -> WARNING -> INFO).
        .buildNotices = function(empty_vars, kept_blank_vars, kept_inf_vars,
                                 misuse, fallback_reason, wt, raw_n) {
            notices <- list()
            if (length(empty_vars) > 0L) {
                excl_msg <- if (wt$weighted) {
                    .fmt(.("Excluded {vars} because no category was recorded among rows with positive weight."),
                         vars = paste(empty_vars, collapse = ", "))
                } else if (length(empty_vars) == 1L) {
                    .fmt(
                        .("1 selected variable was empty or all-missing and was excluded: {vars}."),
                        vars = empty_vars
                    )
                } else {
                    .fmt(
                        .("{n} selected variables were empty or all-missing and were excluded: {vars}."),
                        n = length(empty_vars),
                        vars = paste(empty_vars, collapse = ", ")
                    )
                }
                notices[[length(notices) + 1L]] <- list(
                    name = "excludedVars",
                    type = jmvcore::NoticeType$STRONG_WARNING,
                    content = excl_msg
                )
            }
            if (length(misuse$decimal_vars) > 0L) {
                dec_msg <- if (length(misuse$decimal_vars) == 1L) {
                    .fmt(
                        .("Variable '{vars}' contains numeric decimal values that appear continuous; consider continuous summary statistics instead."),
                        vars = misuse$decimal_vars
                    )
                } else {
                    .fmt(
                        .("Variables ({vars}) contain numeric decimal values that appear continuous; consider continuous summary statistics instead."),
                        vars = paste(misuse$decimal_vars, collapse = ", ")
                    )
                }
                notices[[length(notices) + 1L]] <- list(
                    name = "continuousDecimals",
                    type = jmvcore::NoticeType$STRONG_WARNING,
                    content = dec_msg
                )
            }
            if (length(kept_inf_vars) > 0L) {
                notices[[length(notices) + 1L]] <- list(
                    name = "infAdvisory",
                    type = jmvcore::NoticeType$WARNING,
                    content = .fmt(
                        .("Observed level 'Inf' appeared alongside numeric-only levels in {vars}; verify whether non-finite numeric values need recoding."),
                        vars = paste(kept_inf_vars, collapse = ", ")
                    )
                )
            }
            if (length(misuse$high_missing_vars) > 0L) {
                max_rate_plain <- private$.formatThresholdRate(
                    misuse$max_missing_rate, threshold = 0.2, html = FALSE
                )
                hm_msg <- if (length(misuse$high_missing_vars) == 1L) {
                    .fmt(
                        .("Variable '{vars}' has {rate} missing data (above the 20% rule-of-thumb threshold); review Data Quality & Assumptions."),
                        vars = misuse$high_missing_vars,
                        rate = max_rate_plain
                    )
                } else {
                    .fmt(
                        .("{n} variables exceed 20% missing data (up to {rate}: {vars}); review Data Quality & Assumptions."),
                        n = length(misuse$high_missing_vars),
                        rate = max_rate_plain,
                        vars = paste(misuse$high_missing_vars, collapse = ", ")
                    )
                }
                notices[[length(notices) + 1L]] <- list(
                    name = "highMissing",
                    type = jmvcore::NoticeType$WARNING,
                    content = hm_msg
                )
            }
            if (length(misuse$sparse_vars) > 0L) {
                sp_msg <- .fmt(
                    .("Fewer than 5 contributing rows in at least one category of {vars}. Smallest category size in rows = {minimum}. This check counts unweighted rows with positive weight."),
                    vars = paste(misuse$sparse_vars, collapse = ", "),
                    minimum = misuse$min_support)
                notices[[length(notices) + 1L]] <- list(
                    name = "sparseCategories",
                    type = jmvcore::NoticeType$WARNING,
                    content = sp_msg
                )
            }
            if (!is.null(fallback_reason)) {
                notices[[length(notices) + 1L]] <- list(
                    name = "summaryTableFallback",
                    type = jmvcore::NoticeType$WARNING,
                    content = .fmt(
                        .("The visual summary table could not be produced ({reason}); a simplified counts table is shown below."),
                        reason = gsub("[[:space:]]+", " ", trimws(fallback_reason))
                    )
                )
            }
            if (isTRUE(wt$weighted)) {
                raw_str <- private$.formatCount(raw_n, is_int = TRUE)
                wt_str <- private$.formatCount(wt$total, is_int = wt$is_int)
                has_wname <- !is.null(wt$name) && nzchar(wt$name)
                wt_msg <- if (has_wname && raw_n == 1L) {
                    .fmt(
                        .("Counts and percentages are weighted by '{name}' (1 row; total weight {total})."),
                        name = wt$name, total = wt_str
                    )
                } else if (has_wname) {
                    .fmt(
                        .("Counts and percentages are weighted by '{name}' ({rows} rows; total weight {total})."),
                        name = wt$name, rows = raw_str, total = wt_str
                    )
                } else if (raw_n == 1L) {
                    .fmt(
                        .("Counts and percentages are weighted (1 row; total weight {total})."),
                        total = wt_str
                    )
                } else {
                    .fmt(
                        .("Counts and percentages are weighted ({rows} rows; total weight {total})."),
                        rows = raw_str, total = wt_str
                    )
                }
                notices[[length(notices) + 1L]] <- list(
                    name = ".weights",
                    type = jmvcore::NoticeType$INFO,
                    content = wt_msg
                )
                if (isTRUE(wt$n_na > 0L)) {
                    notices[[length(notices) + 1L]] <- list(
                        name = ".weightsMissing",
                        type = jmvcore::NoticeType$WARNING,
                        content = .fmt(
                            .("Rows with a missing weight: {n}. They were given weight 0 and do not contribute to any count or percentage."),
                            n = wt$n_na
                        )
                    )
                }
            }
            if (length(kept_blank_vars) > 0L) {
                notices[[length(notices) + 1L]] <- list(
                    name = "blankRecoded",
                    type = jmvcore::NoticeType$INFO,
                    content = .fmt(
                        .("Blank or whitespace-only strings were treated as missing values (NA) in: {vars}."),
                        vars = paste(kept_blank_vars, collapse = ", ")
                    )
                )
            }
            notices
        },

        # Extract and validate jamovi row weights (integer or fractional).
        .computeWeights = function(data) {
            raw_w <- attr(data, "jmv-weights", exact = TRUE)
            if (is.null(raw_w)) {
                return(list(
                    weighted = FALSE,
                    w = rep(1, nrow(data)),
                    is_int = TRUE,
                    total = as.numeric(nrow(data)),
                    n_na = 0L,
                    name = NULL
                ))
            }
            if (!is.numeric(raw_w) || length(raw_w) != nrow(data)) {
                jmvcore::reject(
                    .("The weight variable is invalid or does not match the number of dataset rows."),
                    code = "invalid_weights"
                )
            }
            if (any(!is.na(raw_w) & (!is.finite(raw_w) | raw_w < 0))) {
                jmvcore::reject(
                    .("Weights must be finite and non-negative. Check the weight variable for negative or infinite values."),
                    code = "invalid_weights"
                )
            }
            w <- ifelse(is.na(raw_w), 0, as.numeric(raw_w))
            total <- sum(w)
            if (!is.finite(total) || total <= 0) {
                jmvcore::reject(
                    .("The total weight is zero (all weights are zero or missing). Check the weight variable."),
                    code = "zero_weights"
                )
            }
            is_int <- all(w == round(w))
            list(
                weighted = TRUE,
                w = w,
                is_int = is_int,
                total = total,
                n_na = sum(is.na(raw_w)),
                name = attr(data, "jmv-weights-name", exact = TRUE)
            )
        },

        # Compute (weighted) counts over all declared levels in declared order.
        .weightedTable = function(x, w) {
            x_fac <- if (is.factor(x)) x else as.factor(x)
            lvs <- levels(x_fac)
            counts <- numeric(length(lvs))
            names(counts) <- lvs
            if (length(lvs) == 0L) return(counts)
            obs <- !is.na(x_fac)
            if (any(obs)) {
                sums <- tapply(w[obs], x_fac[obs], sum)
                sums[is.na(sums)] <- 0
                counts[names(sums)] <- as.numeric(sums)
            }
            counts
        },

        # Format counts without scientific notation (e.g., 100000 never "1e+05").
        # Significant digits preserve small positive weights and denominators.
        # Four of them: a fractional weighted count is an estimate, and fifteen
        # digits in a sentence meant to be pasted into a report read as noise.
        .formatCount = function(x, is_int = TRUE) {
            if (!is.finite(x)) return("NA")
            if (is_int) {
                sprintf("%.0f", round(x))
            } else {
                base::format(x, digits = 4L, scientific = FALSE, trim = TRUE)
            }
        },

        # Scale the tie tolerance down for small weights, never up for large counts.
        .modalLevels = function(counts, maximum) {
            delta <- abs(counts - maximum) / min(1, maximum)
            names(counts)[delta < 1e-12]
        },

        # Preserve caller RNG state around gt rendering (gt draws random IDs /
        # internal tokens that would otherwise advance .Random.seed).
        .withPreservedSeed = function(expr) {
            has_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
            if (has_seed) {
                old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
            }
            on.exit({
                if (has_seed) {
                    assign(".Random.seed", old_seed, envir = .GlobalEnv)
                } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
                    rm(".Random.seed", envir = .GlobalEnv)
                }
            }, add = TRUE)
            force(expr)
        },

        # Unified proportion-to-percentage formatter across every panel.
        # Input p is a proportion in [0, 1]. Always prints 1 decimal place
        # (with "%") so Variable Summaries, Summary Table, Clinical Interpretation,
        # Copy-Ready Sentences, and Statistical Guidance never disagree:
        #   - exact 0 -> "0.0%"
        #   - 0 < p < 0.001 -> "&lt;0.1%" (HTML) or "<0.1%" (plain)
        #   - 0.999 < p < 1 -> "&gt;99.9%" (HTML) or ">99.9%" (plain)
        #   - exact 1 -> "100.0%"
        #   - otherwise -> sprintf("%.1f%%", round(p * 100, 1))
        .formatProp = function(p, html = TRUE) {
            if (!is.finite(p)) return("NA")
            if (p <= 0) return("0.0%")
            if (p >= 1) return("100.0%")
            if (p < 0.001) return(if (html) "&lt;0.1%" else "<0.1%")
            if (p > 0.999) return(if (html) "&gt;99.9%" else ">99.9%")
            # The Summary Table cell is printed by the jamovi client, which
            # takes an exact tie upward (7/112 = 6.25% shows as 6.3); round()
            # takes it to the even digit. A tie at one decimal is a fractional
            # part of exactly .25 (at .75 both rules give .8).
            pct <- p * 100
            if ((pct * 4) %% 4 == 1) pct <- pct + 0.01
            sprintf("%.1f%%", round(pct, 1))
        },

        # Format a proportion strictly exceeding a guard threshold (e.g. > 0.20)
        # so values like 2001/10000 = 20.01% never round down to "20.0%" beside
        # an "over 20%" rule.
        .formatThresholdRate = function(p, threshold = 0.2, html = TRUE) {
            if (!is.finite(p)) return("NA")
            if (p > threshold && round(p * 100, 1) <= threshold * 100) {
                pct2 <- sprintf("%.2f%%", p * 100)
                if (as.numeric(sub("%$", "", pct2)) <= threshold * 100) {
                    gt_sym <- if (html) "&gt;" else ">"
                    return(sprintf("%s%.1f%%", gt_sym, threshold * 100))
                }
                return(pct2)
            }
            private$.formatProp(p, html = html)
        },

        # Deterministic HTML table ID derived from variable names (avoids both
        # RNG calls and duplicate fixed IDs across analyses with distinct vars).
        .tableDomId = function(prefix, var_list) {
            codes <- utf8ToInt(paste(var_list, collapse = "|"))
            sig <- if (length(codes) > 0L) sum(codes * seq_along(codes)) %% 999983L else 0L
            sprintf("%s-%d-%d", prefix, length(var_list), sig)
        },

        # Build an inline SVG stacked horizontal distribution bar for one variable.
        # Ordered factors preserve their natural declared level order left to right;
        # nominal factors are ordered by descending count (stable on ties).
        .buildCategorySvg = function(obs_levels, obs_counts, n_declared, is_ord, is_int = TRUE) {
            k_obs <- length(obs_counts)
            valid_total <- sum(obs_counts)
            props <- obs_counts / valid_total

            bar_x0 <- 1.00
            bar_total_w <- 139.74
            widths <- bar_total_w * props
            xs <- bar_x0 + c(0, utils::head(cumsum(widths), -1L))

            pal <- scales::seq_gradient_pal(low = "#3181bd", high = "#ddeaf7", space = "Lab")
            fills <- if (k_obs == 1L) pal(0) else pal(seq(0, 1, length.out = k_obs))

            pcts_plain <- vapply(props, function(p) private$.formatProp(p, html = FALSE), character(1))
            cnts_plain <- vapply(obs_counts, function(v) private$.formatCount(v, is_int = is_int), character(1))
            rects <- vapply(seq_len(k_obs), function(i) {
                tip <- htmltools::htmlEscape(sprintf("%s: n = %s (%s)", obs_levels[i], cnts_plain[i], pcts_plain[i]))
                sprintf(
                    "<rect x='%.2f' y='3.93' width='%.2f' height='18.75' style='stroke: none; fill: %s;'><title>%s</title></rect>",
                    xs[i], widths[i], fills[i], tip
                )
            }, character(1))

            # Reconcile observed vs declared counts explicitly in the SVG caption
            caption <- if (k_obs < n_declared) {
                if (is_ord) {
                    as.character(glue::glue(.("{obs} of {decl} levels observed, ordered"), obs = k_obs, decl = n_declared))
                } else {
                    as.character(glue::glue(.("{obs} of {decl} levels observed"), obs = k_obs, decl = n_declared))
                }
            } else if (k_obs == 1L) {
                if (is_ord) .("1 category, ordered") else .("1 category")
            } else {
                if (is_ord) {
                    as.character(glue::glue(.("{k} categories, ordered"), k = k_obs))
                } else {
                    as.character(glue::glue(.("{k} categories"), k = k_obs))
                }
            }

            paste0(
                "<svg xmlns='http://www.w3.org/2000/svg' width='141.73pt' height='34.02pt' viewBox='0 0 141.73 34.02'>",
                paste(rects, collapse = ""),
                sprintf(
                    "<text x='1.00' y='30.18' style='font-size: 8.00px; font-family: Arial, sans-serif; fill: currentColor;'>%s</text>",
                    htmltools::htmlEscape(caption)
                ),
                "</svg>"
            )
        },

        # Primary Summary Table rendered directly with gt + pure-R SVG bars.
        .buildCategoricalSummaryTable = function(dataset, var_list, wt = NULL) {
            if (is.null(wt)) wt <- private$.computeWeights(dataset)
            list_icon <- "<svg aria-hidden='true' role='img' viewBox='0 0 512 512' style='height:18px;width:18px;vertical-align:-0.125em;fill:#4e79a7;'><path d='M40 48C26.7 48 16 58.7 16 72v48c0 13.3 10.7 24 24 24H88c13.3 0 24-10.7 24-24V72c0-13.3-10.7-24-24-24H40zM192 64c-17.7 0-32 14.3-32 32s14.3 32 32 32H480c17.7 0 32-14.3 32-32s-14.3-32-32-32H192zm0 160c-17.7 0-32 14.3-32 32s14.3 32 32 32H480c17.7 0 32-14.3 32-32s-14.3-32-32-32H192zm0 160c-17.7 0-32 14.3-32 32s14.3 32 32 32H480c17.7 0 32-14.3 32-32s-14.3-32-32-32H192zM16 232v48c0 13.3 10.7 24 24 24H88c13.3 0 24-10.7 24-24V232c0-13.3-10.7-24-24-24H40c-13.3 0-24 10.7-24 24zM40 368c-13.3 0-24 10.7-24 24v48c0 13.3 10.7 24 24 24H88c13.3 0 24-10.7 24-24V392c0-13.3-10.7-24-24-24H40z'/></svg>"

            n_vars <- length(var_list)
            type_col <- rep(list_icon, n_vars)
            name_col <- character(n_vars)
            val_col <- character(n_vars)
            miss_col <- character(n_vars)

            for (i in seq_len(n_vars)) {
                var <- var_list[i]
                x <- dataset[[var]]
                is_ord <- is.ordered(x)
                x_fac <- if (is.factor(x)) x else as.factor(x)

                n_miss <- sum(wt$w[is.na(x_fac)])
                n_declared <- nlevels(x_fac)

                tbl_w <- private$.weightedTable(x_fac, wt$w)
                obs_idx <- which(tbl_w > 0)
                obs_levels <- names(tbl_w)[obs_idx]
                obs_counts <- as.numeric(tbl_w)[obs_idx]

                # Nominal variables sort by descending count (stable on ties);
                # ordered factors strictly preserve their declared level order.
                if (!is_ord && length(obs_counts) > 1L) {
                    ord_i <- order(-obs_counts, seq_along(obs_counts))
                    obs_levels <- obs_levels[ord_i]
                    obs_counts <- obs_counts[ord_i]
                }

                escaped_var <- htmltools::htmlEscape(var)
                escaped_levels <- htmltools::htmlEscape(obs_levels)
                k_lvs <- length(escaped_levels)
                joined_levels <- if (k_lvs == 0L) {
                    ""
                } else if (k_lvs == 1L) {
                    escaped_levels[1L]
                } else {
                    as.character(glue::glue(
                        .("{items} and {last}"),
                        items = paste(escaped_levels[-k_lvs], collapse = ", "),
                        last = escaped_levels[k_lvs]
                    ))
                }

                name_col[i] <- paste0(
                    "<div style='max-width: 180px;'>",
                    "<details style='font-weight: normal !important;'>",
                    "<summary style='font-weight: bold !important;'>", escaped_var, "</summary>",
                    joined_levels,
                    "</details></div>"
                )
                val_col[i] <- private$.buildCategorySvg(
                    obs_levels, obs_counts, n_declared, is_ord, is_int = wt$is_int
                )
                miss_col[i] <- private$.formatProp(n_miss / wt$total, html = TRUE)
            }

            sum_df <- data.frame(
                type = type_col,
                name = name_col,
                value = val_col,
                n_missing = miss_col,
                stringsAsFactors = FALSE
            )

            dom_id <- private$.tableDomId("reportcat-summary", var_list)
            html_output <- private$.withPreservedSeed({
                gt_table <- sum_df |>
                    gt::gt(id = dom_id) |>
                    gt::fmt_passthrough(
                        columns = c("type", "name", "value", "n_missing"),
                        escape = FALSE
                    ) |>
                    gt::cols_label(
                        type = "",
                        name = .("Column"),
                        value = .("Plot Overview"),
                        n_missing = .("Missing")
                    ) |>
                    gt::cols_align(align = "left", columns = c("type", "name")) |>
                    gt::cols_align(align = "center", columns = "value") |>
                    gt::cols_align(align = "right", columns = "n_missing") |>
                    gtExtras::gt_theme_espn() |>
                    gt::tab_header(
                        title = gt::md(glue::glue("**{title}**", title = .("Categorical Variables Summary"))),
                        subtitle = .("Distribution and missing value analysis")
                    ) |>
                    gt::tab_source_note(
                        if (wt$weighted)
                            .("Bars show weighted frequencies among valid cases. Missing is the percentage of total weight. Ordinal categories follow their declared order. Nominal categories are ordered by descending weighted frequency.")
                        else
                            .("Distribution bars reflect non-missing (valid) cases; Missing is the percentage of all rows. Ordinal variables follow their declared level order left to right; nominal variables are ordered by descending frequency.")
                    ) |>
                    gt::tab_options(
                        table.font.size = 12,
                        heading.title.font.size = 14,
                        heading.subtitle.font.size = 11,
                        table.width = gt::pct(100)
                    )

                gt::as_raw_html(gt_table)
            })

            htmltools::HTML(html_output)
        },

        # Clear and hide every managed panel and any previously inserted dynamic
        # notices (for reused R6 instances). Emptying content before hiding
        # prevents stale text from persisting in memory, while setVisible(FALSE)
        # prevents stray empty headings in jamovi.
        .resetOutputs = function() {
            .deleteTableRows(self$results$frequencies)
            self$results$frequencies$setNote("base", NULL)
            keys <- names(self$results$frequencies$notes)
            for (key in grep("^omitted:", keys, value = TRUE))
                self$results$frequencies$setNote(key, NULL)
            self$results$frequencies$setVisible(FALSE)
            for (item in c("todo", "text", "text1", "clinicalSummary",
                           "reportSentences", "assumptions")) {
                self$results[[item]]$setContent("<div></div>")
                self$results[[item]]$setVisible(FALSE)
            }
            existing_names <- names(self$results)
            for (nm in c("excludedVars", "continuousDecimals", "infAdvisory",
                         "highMissing", "sparseCategories", "summaryTableFallback",
                         ".weights", ".weightsMissing", "blankRecoded")) {
                if (nm %in% existing_names) {
                    n_item <- self$results$get(nm)
                    n_item$setContent("")
                    n_item$setVisible(FALSE)
                }
            }
        },

        # Insert concise single-line native jmvcore::Notice banners at bounded
        # top positions (1, 2, ...) in priority order. Reused R6 instances
        # update existing notice items in place to avoid duplicate names.
        .publishNotices = function(notices) {
            if (length(notices) == 0L) return(invisible(NULL))
            pos <- 1L
            for (spec in notices) {
                if (spec$name %in% names(self$results)) {
                    existing <- self$results$get(spec$name)
                    existing$setContent(.noticeText(spec$content))
                    existing$setVisible(TRUE)
                } else {
                    notice <- jmvcore::Notice$new(
                        options = self$options,
                        name = spec$name,
                        type = spec$type
                    )
                    notice$setContent(.noticeText(spec$content))
                    self$results$insert(pos, notice)
                    pos <- pos + 1L
                }
            }
            invisible(NULL)
        },

        # Prefix for both fallback tables: they carry the same title as the
        # primary output but different columns and no distribution plots, so
        # say plainly that this is the reduced version - and why.
        .fallbackNotice = function(reason = NULL) {
            msg <- .("The visual distribution summary could not be produced; counts only are shown below.")
            if (!is.null(reason) && nzchar(reason))
                msg <- paste(msg, glue::glue(.("Reason: {detail}"),
                                             detail = htmltools::htmlEscape(reason)))
            glue::glue("<p style='margin: 0 0 8px 0;'><em>{msg}</em></p>", msg = msg)
        },

        # Simple categorical summary list without resource-intensive gt rendering
        .create_simple_cat_summary_table = function(dataset, var_list, reason = NULL, wt = NULL) {
            if (is.null(wt)) wt <- private$.computeWeights(dataset)
            cat_vars <- var_list[sapply(dataset[var_list], function(x) is.factor(x) || is.character(x))]

            if (length(cat_vars) == 0) {
                return(htmltools::HTML(glue::glue("<p>{msg}</p>",
                    msg = .("No categorical variables available for summary table."))))
            }

            rows <- character(length(cat_vars))
            for (i in seq_along(cat_vars)) {
                var <- cat_vars[i]
                data_col <- dataset[[var]]
                var_type <- if (is.ordered(data_col)) .("ordinal") else .("nominal")
                if (is.character(data_col)) {
                    data_col <- factor(data_col)
                }

                tbl_w <- private$.weightedTable(data_col, wt$w)
                n_decl <- length(levels(data_col))
                n_obs <- sum(tbl_w > 0)
                levels_str <- if (n_obs < n_decl) sprintf("%d / %d", n_obs, n_decl) else as.character(n_decl)
                n_valid <- sum(wt$w[!is.na(data_col)])
                n_missing <- sum(wt$w[is.na(data_col)])
                miss_str <- sprintf(
                    "%s (%s)",
                    private$.formatCount(n_missing, is_int = wt$is_int),
                    private$.formatProp(n_missing / wt$total, html = TRUE)
                )

                rows[i] <- paste0(
                    "<li style='padding: 6px 0; border-bottom: 1px solid rgba(138, 155, 172, 0.25);'>",
                    "<strong>", htmltools::htmlEscape(var), "</strong>",
                    " (", var_type, ") - ",
                    .("Levels (Obs / Decl)"), ": ", levels_str, "; ",
                    .("Valid N"), ": ", private$.formatCount(n_valid, is_int = wt$is_int), "; ",
                    .("Missing"), ": ", miss_str,
                    "</li>"
                )
            }

            html <- paste0(
                private$.fallbackNotice(reason),
                if (wt$weighted) .("Counts are weighted. Missing is the percentage of total weight."),
                "<div style='padding: 12px 16px; background-color: rgba(138, 155, 172, 0.06); border: 1px solid rgba(138, 155, 172, 0.25); border-radius: 4px; color: inherit; margin: 10px 0;'>",
                "<ul style='list-style: none; margin: 0; padding: 0;'>",
                paste(rows, collapse = ""),
                "</ul></div>"
            )
            return(htmltools::HTML(html))
        },

        # Generate clinical interpretation content
        .generateClinicalInterpretation = function(variables, data, excluded_vars = character(0), wt = NULL) {
            if (is.null(wt)) wt <- private$.computeWeights(data)
            n_vars <- length(variables)
            n_patients <- wt$total
            n_excluded <- length(excluded_vars)

            # Data completeness over analyzed variables (proportions in [0, 1]).
            # Report the WORST variable alongside range and mean so averaging
            # never hides a heavily missing column.
            missing_props <- sapply(data[variables], function(x) sum(wt$w[is.na(x)]) / wt$total)
            raw_max <- max(missing_props)
            avg_missing <- private$.formatProp(mean(missing_props), html = TRUE)
            min_missing <- private$.formatProp(min(missing_props), html = TRUE)
            # Same formatter as the missing-data notice and guidance, so a rate
            # they call "above the 20% threshold" is never printed here as 20.0%.
            max_missing <- private$.formatThresholdRate(raw_max, threshold = 0.2, html = TRUE)
            worst_var <- paste(htmltools::htmlEscape(
                names(missing_props)[missing_props == raw_max]),
                collapse = ", ")

            if (!wt$weighted) {
                one_case <- (round(n_patients) == 1)
                pat_str <- private$.formatCount(n_patients, is_int = TRUE)
                base_desc <- if (n_vars == 1L && one_case) {
                    .("Analysis of 1 categorical variable from 1 case.")
                } else if (n_vars == 1L) {
                    glue::glue(.("Analysis of 1 categorical variable from {patients} cases."), patients = pat_str)
                } else if (one_case) {
                    glue::glue(.("Analysis of {n} categorical variables from 1 case."), n = n_vars)
                } else {
                    glue::glue(.("Analysis of {n} categorical variables from {patients} cases."), n = n_vars, patients = pat_str)
                }
            } else {
                raw_n <- nrow(data)
                raw_str <- private$.formatCount(raw_n, is_int = TRUE)
                wt_str <- private$.formatCount(n_patients, is_int = wt$is_int)
                base_desc <- if (n_vars == 1L && raw_n == 1L) {
                    glue::glue(.("Analysis of 1 categorical variable from 1 row (weighted total {wt_total})."), wt_total = wt_str)
                } else if (n_vars == 1L) {
                    glue::glue(.("Analysis of 1 categorical variable from {raw_n} rows (weighted total {wt_total})."), raw_n = raw_str, wt_total = wt_str)
                } else if (raw_n == 1L) {
                    glue::glue(.("Analysis of {n} categorical variables from 1 row (weighted total {wt_total})."), n = n_vars, wt_total = wt_str)
                } else {
                    glue::glue(.("Analysis of {n} categorical variables from {raw_n} rows (weighted total {wt_total})."), n = n_vars, raw_n = raw_str, wt_total = wt_str)
                }
            }
            if (n_excluded > 0L) {
                excl_phrase <- if (wt$weighted) {
                    glue::glue(.("Excluded {vars} because no category was recorded among rows with positive weight."),
                               vars = paste(htmltools::htmlEscape(excluded_vars), collapse = ", "))
                } else if (n_excluded == 1L) {
                    glue::glue(.("1 selected variable was excluded as empty or all-missing: {vars}."),
                               vars = htmltools::htmlEscape(excluded_vars))
                } else {
                    glue::glue(.("{n} selected variables were excluded as empty or all-missing: {vars}."),
                               n = n_excluded,
                               vars = paste(htmltools::htmlEscape(excluded_vars), collapse = ", "))
                }
                base_desc <- paste(base_desc, excl_phrase)
            }

            quality_desc <- if (wt$weighted) {
                selected <- unique(c(variables, excluded_vars))
                incomplete <- sum(!stats::complete.cases(data[selected]))
                source_desc <- glue::glue(
                    .("At least one selected value is missing in {incomplete} of {rows} source rows."),
                    incomplete = private$.formatCount(incomplete, is_int = TRUE), rows = raw_str)
                weight_desc <- if (raw_max == 0) {
                    .("All analyzed variables are complete among rows with positive weight.")
                } else if (identical(min_missing, max_missing)) {
                    glue::glue(.("For each analyzed variable, missing values account for {rate} of total weight."),
                               rate = max_missing)
                } else {
                    glue::glue(
                        .("The percentage of total weight with missing values ranges from {min} to {max} across analyzed variables (mean {avg}). The highest percentage occurs in {var}."),
                        min = min_missing, max = max_missing, avg = avg_missing, var = worst_var)
                }
                paste(source_desc, weight_desc)
            } else if (raw_max == 0 && n_excluded == 0L) {
                .("No missing values in any of the selected variables.")
            } else if (raw_max == 0 && n_excluded > 0L) {
                if (n_excluded == 1L) {
                    .("No missing values in the analyzed data; however, 1 selected variable was 100.0% missing and was excluded.")
                } else {
                    glue::glue(
                        .("No missing values in the analyzed data; however, {n} selected variables were 100.0% missing and were excluded."),
                        n = n_excluded
                    )
                }
            } else if (n_vars == 1L) {
                base_q <- glue::glue(.("Missing values: {rate} of cases."), rate = max_missing)
                if (n_excluded > 0L) {
                    excl_note <- if (n_excluded == 1L) {
                        .("1 additional selected variable was 100.0% missing and excluded.")
                    } else {
                        glue::glue(.("{n} additional selected variables were 100.0% missing and excluded."), n = n_excluded)
                    }
                    paste(base_q, excl_note)
                } else {
                    base_q
                }
            } else {
                base_q <- if (identical(min_missing, max_missing)) {
                    glue::glue(.("Missing values: {rate} in each of the analyzed variables."), rate = max_missing)
                } else {
                    glue::glue(
                        .("Missing values range from {min} to {max} across the analyzed variables (mean {avg}); highest: {var}."),
                        min = min_missing, max = max_missing, avg = avg_missing,
                        var = worst_var)
                }
                if (n_excluded > 0L) {
                    excl_note <- if (n_excluded == 1L) {
                        .("1 additional selected variable was 100.0% missing and excluded.")
                    } else {
                        glue::glue(.("{n} additional selected variables were 100.0% missing and excluded."), n = n_excluded)
                    }
                    paste(base_q, excl_note)
                } else {
                    base_q
                }
            }

            interpretation <- glue::glue(
                "<div style='padding: 20px; background-color: rgba(33, 159, 33, 0.1); border-left: 4px solid #28a745; margin: 10px 0; color: inherit;'>
                <h4 style='margin-top: 0;'>{title}</h4>
                <p><strong>{summary}:</strong> {desc}</p>
                <p><strong>{quality}:</strong> {quality_desc}</p>
                <p><strong>{clinical_use}:</strong> {use_desc}</p>
                </div>",
                title = .("Clinical Summary"),
                summary = .("Dataset Overview"),
                desc = base_desc,
                quality = .("Data Completeness"),
                quality_desc = quality_desc,
                clinical_use = .("Clinical Applications"),
                use_desc = if (wt$weighted)
                    .("Weighted percentages describe rows with positive weight. For uncertainty intervals, account for how the weights were defined and how observations were sampled.")
                else
                    .("After reviewing any warnings in this output, these descriptive summaries can be used for baseline characteristics tables, data quality assessment, and exploratory reporting in clinical research (point counts and percentages only; compute Wilson or exact confidence intervals separately where precision bounds are required).")
            )

            return(interpretation)
        },

        # Generate copy-ready clinical report sentences
        .generateReportSentences = function(variables, data, wt = NULL) {
            if (is.null(wt)) wt <- private$.computeWeights(data)
            sentences <- c()

            for (var in variables) {
                var_data <- data[[var]]
                n_total <- wt$total
                n_missing <- sum(wt$w[is.na(var_data)])
                n_valid <- sum(wt$w[!is.na(var_data)])

                if (n_valid > 0) {
                    freq_table <- private$.weightedTable(var_data, wt$w)
                    obs_freq <- freq_table[freq_table > 0]
                    most_common_n <- max(obs_freq)
                    most_common <- private$.modalLevels(obs_freq, most_common_n)
                    most_common_pct <- private$.formatProp(most_common_n / n_valid, html = TRUE)
                    n_str <- private$.formatCount(most_common_n, is_int = wt$is_int)
                    valid_str <- private$.formatCount(n_valid, is_int = wt$is_int)
                    esc_var <- htmltools::htmlEscape(var)
                    one_valid <- !wt$weighted && (round(n_valid) == 1)

                    sentence <- if (length(obs_freq) == 1L) {
                        esc_cat <- htmltools::htmlEscape(most_common)
                        if (one_valid) {
                            glue::glue(
                                .("For {variable}, all observed cases fell in '{category}' (n = {n} of 1 valid case, {percent})."),
                                variable = esc_var, category = esc_cat, n = n_str, percent = most_common_pct
                            )
                        } else if (wt$weighted) {
                            glue::glue(
                                .("For {variable}, all recorded values among rows with positive weight fell in '{category}' ({n} of {valid} total valid weight, {percent})."),
                                variable = esc_var, category = esc_cat, n = n_str, valid = valid_str, percent = most_common_pct
                            )
                        } else {
                            glue::glue(
                                .("For {variable}, all observed cases fell in '{category}' (n = {n} of {valid} valid cases, {percent})."),
                                variable = esc_var, category = esc_cat, n = n_str, valid = valid_str, percent = most_common_pct
                            )
                        }
                    } else if (length(most_common) > 5L) {
                        # An identifier-like variable ties on every level; name five.
                        esc_cats <- paste0("'", htmltools::htmlEscape(most_common[1:5]), "'", collapse = ", ")
                        if (wt$weighted) {
                            glue::glue(
                                .("For {variable}, {k} categories tied for the largest share of valid weight ({n} of {valid} each, {percent} each). The first five are {categories}."),
                                variable = esc_var, k = length(most_common), categories = esc_cats, n = n_str, valid = valid_str, percent = most_common_pct
                            )
                        } else {
                            glue::glue(
                                .("For {variable}, {k} categories were equally the most frequent (n = {n} of {valid} valid cases each, {percent} each); the first 5 are {categories}."),
                                variable = esc_var, k = length(most_common), categories = esc_cats, n = n_str, valid = valid_str, percent = most_common_pct
                            )
                        }
                    } else if (length(most_common) > 1L) {
                        esc_cats <- paste0("'", htmltools::htmlEscape(most_common), "'", collapse = ", ")
                        if (one_valid) {
                            glue::glue(
                                .("For {variable}, {categories} were equally the most frequent categories (n = {n} of 1 valid case each, {percent} each)."),
                                variable = esc_var, categories = esc_cats, n = n_str, percent = most_common_pct
                            )
                        } else if (wt$weighted) {
                            glue::glue(
                                .("For {variable}, {categories} tied for the largest share of valid weight ({n} of {valid} each, {percent} each)."),
                                variable = esc_var, categories = esc_cats, n = n_str, valid = valid_str, percent = most_common_pct
                            )
                        } else {
                            glue::glue(
                                .("For {variable}, {categories} were equally the most frequent categories (n = {n} of {valid} valid cases each, {percent} each)."),
                                variable = esc_var, categories = esc_cats, n = n_str, valid = valid_str, percent = most_common_pct
                            )
                        }
                    } else {
                        esc_cat <- htmltools::htmlEscape(most_common)
                        if (one_valid) {
                            glue::glue(
                                .("For {variable}, the most common category was '{category}' (n = {n} of 1 valid case, {percent})."),
                                variable = esc_var, category = esc_cat, n = n_str, percent = most_common_pct
                            )
                        } else if (wt$weighted) {
                            glue::glue(
                                .("For {variable}, '{category}' accounted for the largest share of valid weight ({n} of {valid}, {percent})."),
                                variable = esc_var, category = esc_cat, n = n_str, valid = valid_str, percent = most_common_pct
                            )
                        } else {
                            glue::glue(
                                .("For {variable}, the most common category was '{category}' (n = {n} of {valid} valid cases, {percent})."),
                                variable = esc_var, category = esc_cat, n = n_str, valid = valid_str, percent = most_common_pct
                            )
                        }
                    }

                    if (n_missing > 0) {
                        missing_pct <- private$.formatProp(n_missing / n_total, html = TRUE)
                        miss_str <- private$.formatCount(n_missing, is_int = wt$is_int)
                        total_str <- private$.formatCount(n_total, is_int = wt$is_int)
                        miss_sentence <- if (!wt$weighted && round(n_total) == 1) {
                            glue::glue(
                                .("Missing data: {n} of 1 case ({percent})."),
                                n = miss_str, percent = missing_pct
                            )
                        } else if (wt$weighted) {
                            glue::glue(
                                .("Missing values accounted for {n} of {total} total weight ({percent})."),
                                n = miss_str, total = total_str, percent = missing_pct
                            )
                        } else {
                            glue::glue(
                                .("Missing data: {n} of {total} cases ({percent})."),
                                n = miss_str, total = total_str, percent = missing_pct
                            )
                        }
                        sentence <- paste(sentence, miss_sentence)
                    }

                    sentences <- c(sentences, sentence)
                }
            }

            if (length(sentences) > 0) {
                report_content <- glue::glue(
                    "<div style='padding: 15px; background-color: rgba(138, 155, 172, 0.06); border: 1px solid #dee2e6; border-radius: 4px; color: inherit;'>
                    <h5 style='margin-top: 0;'>{title}</h5>
                    <div style='font-family: Georgia, serif; line-height: 1.6;'>
                    {content}
                    </div>
                    <small style='margin-top: 10px; display: block; opacity: 0.8;'>{note}</small>
                    </div>",
                    title = .("Copy-Ready Clinical Summary"),
                    content = paste(sentences, collapse = "<br><br>"),
                    note = .("Copy these sentences directly into clinical reports or manuscripts. Point proportions are shown without confidence intervals.")
                )
            } else {
                report_content <- glue::glue(
                    "<div style='padding: 15px; background-color: rgba(138, 155, 172, 0.06); border: 1px solid #dee2e6; border-radius: 4px; color: inherit;'>
                    <p>{msg}</p>
                    </div>",
                    msg = .("No valid categorical data available for report generation.")
                )
            }

            return(report_content)
        },

        # Generate about content explaining the analysis
        .generateAboutContent = function() {
            about_content <- glue::glue(
                "<div style='padding: 20px; background-color: rgba(33, 152, 239, 0.13); border-left: 4px solid #2196f3; margin: 10px 0; color: inherit;'>
                <h4 style='margin-top: 0;'>{title}</h4>

                <h5>{what_title}</h5>
                <p>{what_desc}</p>

                <h5>{when_title}</h5>
                <ul>
                <li>{when_1}</li>
                <li>{when_2}</li>
                <li>{when_3}</li>
                <li>{when_4}</li>
                </ul>

                <h5>{how_title}</h5>
                <ol>
                <li>{how_1}</li>
                <li>{how_2}</li>
                <li>{how_3}</li>
                </ol>

                <h5>{output_title}</h5>
                <p>{output_desc}</p>
                </div>",
                title = .("About Categorical Variable Analysis"),
                what_title = .("What This Analysis Does"),
                what_desc = .("This tool generates descriptive frequency distributions for categorical (nominal and ordinal) variables, including counts, valid-case percentages, missing value counts and rates, and data quality checks. It reports point counts and percentages without confidence intervals."),
                when_title = .("When to Use This Analysis"),
                when_1 = .("Creating baseline characteristics tables for research papers"),
                when_2 = .("Assessing data quality and completeness before main analysis"),
                when_3 = .("Exploring categorical variable distributions in clinical datasets"),
                when_4 = .("Generating descriptive statistics for pathology or clinical reports"),
                how_title = .("How to Use"),
                how_1 = .("Select categorical variables (factors or text variables) from your dataset"),
                how_2 = .("Review the variable summaries and data quality metrics"),
                how_3 = .("Use the copy-ready sentences for clinical reports if needed"),
                output_title = .("Outputs Provided"),
                output_desc = .("The analysis provides counts and valid-case percentages, a visual summary table, clinical interpretation, data quality guidance and report sentences. Calculate uncertainty intervals separately using a method appropriate for the sampling design and any weights.")
            )

            return(about_content)
        },

        # Generate assumptions and data quality content
        # (static guidance; dynamic checks live in .detectMisusePatterns)
        .generateAssumptionsContent = function(weighted = FALSE) {
            assumptions_content <- glue::glue(
                "<div style='padding: 20px; background-color: rgba(255, 169, 33, 0.14); border-left: 4px solid #ff9800; margin: 10px 0; color: inherit;'>
                <h4 style='margin-top: 0;'>{title}</h4>

                <h5>{data_title}</h5>
                <ul>
                <li>{data_1}</li>
                <li>{data_2}</li>
                <li>{data_3}</li>
                <li>{data_4}</li>
                </ul>

                <h5>{consider_title}</h5>
                <ul>
                <li>{consider_1}</li>
                <li>{consider_2}</li>
                <li>{consider_3}</li>
                <li>{consider_4}</li>
                </ul>
                </div>",
                title = .("Data Quality & Statistical Considerations"),
                data_title = .("Data Requirements"),
                data_1 = .("Variables should be truly categorical (nominal or ordinal)"),
                data_2 = if (weighted) {
                    .("Each row is counted by its weight; if the dataset contains multiple biopsies, blocks, slides, or lesions per patient, aggregate to the patient level before reporting patient prevalence")
                } else {
                    .("Each row is counted as one independent case; if the dataset contains multiple biopsies, blocks, slides, or lesions per patient, aggregate to the patient level before reporting patient prevalence")
                },
                data_3 = .("Each category should have sufficient sample size for reliable percentages (report exact counts alongside percentages, and consider confidence intervals for small cohorts)"),
                data_4 = .("Missing data patterns should be examined for potential selection or reporting bias"),
                consider_title = .("Important Considerations (Rule-of-Thumb Conventions)"),
                consider_1 = .("As a convention, variables with more than 20 observed categories may benefit from recoding or grouping for readable summary tables"),
                consider_2 = .("Observed categories with fewer than 5 cases are flagged as a rule of thumb; downstream chi-square validity depends on expected contingency cell counts (Cochran, 1954), and exact tests or penalized models are alternatives to collapsing biologically distinct categories"),
                consider_3 = .("Missing data rates above 20% are flagged as a conventional threshold requiring careful interpretation of missingness mechanisms"),
                consider_4 = .("Ordinal variables should maintain their natural ordering (preserved in both Variable Summaries and the Summary Table)")
            )

            return(assumptions_content)
        },

        # Detect common misuse / data-quality patterns (returns HTML warnings
        # plus structured variable lists for top-level jmvcore::Notice banners)
        .detectMisusePatterns = function(data, variables, wt = NULL) {
            if (is.null(wt)) wt <- private$.computeWeights(data)
            warnings <- character(0)
            decimal_vars <- character(0)
            high_missing_vars <- character(0)
            max_missing_rate <- 0
            sparse_vars <- character(0)
            min_support <- Inf

            for (var in variables) {
                var_data <- data[[var]]
                pos_mask <- wt$w > 0
                obs_data <- var_data[pos_mask & !is.na(var_data)]
                n_valid_unwt <- length(obs_data)
                n_valid_wt <- sum(wt$w[!is.na(var_data)])
                n_levels <- length(unique(obs_data))

                # Detect decimal numeric values coerced to factor via R wrapper.
                # A few repeated decimal codes (dose levels 0.5, 1, 2) are a
                # categorical scale; a measurement has many or mostly distinct values.
                if (is.factor(var_data) && !is.ordered(var_data) &&
                    is.null(attr(var_data, "values", exact = TRUE)) && n_levels > 1L &&
                    (n_levels > 10L || n_levels > n_valid_unwt / 2)) {
                    obs_lvs <- unique(as.character(obs_data))
                    parsed_num <- suppressWarnings(as.numeric(obs_lvs))
                    if (all(!is.na(parsed_num) & is.finite(parsed_num)) &&
                        any(grepl("\\.", obs_lvs))) {
                        decimal_vars <- c(decimal_vars, var)
                        warnings <- c(warnings, glue::glue(
                            .("Variable '{var}' contains numeric decimal values that appear continuous. Categorical summaries treat each distinct number as a separate category; for continuous measurements, use continuous summary statistics instead."),
                            var = htmltools::htmlEscape(var)
                        ))
                    }
                }

                # Check for too many levels (> 20 observed categories convention)
                if (n_levels > 20L) {
                    warnings <- c(warnings, glue::glue(
                        .("Variable '{var}' has {n} observed categories. As a convention, variables with more than 20 categories are usually easier to interpret after recoding."),
                        var = htmltools::htmlEscape(var), n = n_levels
                    ))
                }

                # Check for constant / zero-variance variable (only 1 observed category)
                if (n_levels == 1L) {
                    esc_var <- htmltools::htmlEscape(var)
                    unwt_str <- private$.formatCount(n_valid_unwt, is_int = TRUE)
                    const_msg <- if (isTRUE(wt$weighted)) {
                        wt_n_str <- private$.formatCount(n_valid_wt, is_int = wt$is_int)
                        if (n_valid_unwt == 1L) {
                            glue::glue(
                                .("Variable '{var}' has only 1 observed category among rows with positive weight (1 unweighted valid row; weighted total {wt_n}). It cannot distinguish groups within these rows."),
                                var = esc_var, wt_n = wt_n_str
                            )
                        } else {
                            glue::glue(
                                .("Variable '{var}' has only 1 observed category among rows with positive weight ({n} unweighted valid rows; weighted total {wt_n}). It cannot distinguish groups within these rows."),
                                var = esc_var, n = unwt_str, wt_n = wt_n_str
                            )
                        }
                    } else if (n_valid_unwt == 1L) {
                        glue::glue(
                            .("Variable '{var}' has only 1 observed category (1 valid case). A constant (zero-variance) variable cannot stratify or serve as a predictor in downstream analyses."),
                            var = esc_var
                        )
                    } else {
                        glue::glue(
                            .("Variable '{var}' has only 1 observed category ({n} valid cases). A constant (zero-variance) variable cannot stratify or serve as a predictor in downstream analyses."),
                            var = esc_var, n = unwt_str
                        )
                    }
                    warnings <- c(warnings, const_msg)
                }

                # Check for sparse observed categories (< 5 unweighted cases rule of thumb)
                if (n_levels > 1L) {
                    freq_table <- table(obs_data, useNA = "no")
                    observed <- freq_table[freq_table > 0]
                    sparse_categories <- sum(observed < 5)
                    if (sparse_categories > 0L) {
                        sparse_vars <- c(sparse_vars, var)
                        min_support <- min(min_support, observed)
                        warnings <- c(warnings, glue::glue(
                            .("Variable '{var}' has {n} of {total} observed categories with fewer than 5 contributing rows (unweighted, positive weight only). Sparse cells can lead to low expected cell counts in downstream chi-square tests (Cochran, 1954) or unstable regression estimates; consider exact tests, penalized models, or combining rare categories where clinically appropriate."),
                            var = htmltools::htmlEscape(var),
                            n = sparse_categories,
                            total = length(observed)
                        ))
                    }
                }

                # Check missing data rate (> 20% rule-of-thumb threshold)
                missing_rate <- sum(wt$w[is.na(var_data)]) / wt$total
                if (missing_rate > 0.2) {
                    high_missing_vars <- c(high_missing_vars, var)
                    if (missing_rate > max_missing_rate) max_missing_rate <- missing_rate
                    warnings <- c(warnings, glue::glue(
                        .("Variable '{var}' has {rate} missing data (above the 20% rule-of-thumb threshold). High missing rates may indicate data quality issues or selection bias."),
                        var = htmltools::htmlEscape(var),
                        rate = private$.formatThresholdRate(missing_rate, threshold = 0.2, html = TRUE)
                    ))
                }
            }

            list(
                warnings = warnings,
                decimal_vars = decimal_vars,
                high_missing_vars = high_missing_vars,
                max_missing_rate = max_missing_rate,
                sparse_vars = sparse_vars, min_support = min_support
            )
        },


        # Fallback with gt-styled appearance for categorical data
        .gtExtras_style_fallback_cat = function(dataset, var_list, reason = NULL, wt = NULL) {
            if (is.null(wt)) wt <- private$.computeWeights(dataset)
            cat_vars <- var_list[sapply(dataset[var_list], function(x) is.factor(x) || is.character(x))]

            if (length(cat_vars) == 0) {
                return(htmltools::HTML(glue::glue("<p>{msg}</p>",
                    msg = .("No categorical variables available for summary table."))))
            }

            n_v <- length(cat_vars)
            type_vec <- character(n_v)
            valid_vec <- character(n_v)
            miss_vec <- character(n_v)
            levels_vec <- character(n_v)
            mode_vec <- character(n_v)
            mode_n_vec <- character(n_v)

            for (i in seq_len(n_v)) {
                x <- dataset[[cat_vars[i]]]
                type_vec[i] <- if (is.ordered(x)) .("ordinal") else .("nominal")
                x_fac <- if (is.factor(x)) x else as.factor(x)
                tbl_w <- private$.weightedTable(x_fac, wt$w)

                n_valid <- sum(wt$w[!is.na(x_fac)])
                n_miss <- sum(wt$w[is.na(x_fac)])
                n_decl <- nlevels(x_fac)
                n_obs <- sum(tbl_w > 0)

                valid_vec[i] <- private$.formatCount(n_valid, is_int = wt$is_int)
                miss_vec[i] <- sprintf(
                    "%s (%s)",
                    private$.formatCount(n_miss, is_int = wt$is_int),
                    private$.formatProp(n_miss / wt$total, html = TRUE)
                )
                levels_vec[i] <- if (n_obs < n_decl) sprintf("%d / %d", n_obs, n_decl) else as.character(n_decl)

                if (length(tbl_w) == 0L || max(tbl_w) <= 0) {
                    mode_vec[i] <- ""
                    mode_n_vec[i] <- "0"
                } else {
                    mx <- max(tbl_w)
                    mode_vec[i] <- paste(
                        htmltools::htmlEscape(private$.modalLevels(tbl_w, mx)),
                        collapse = ", "
                    )
                    mode_n_vec[i] <- private$.formatCount(mx, is_int = wt$is_int)
                }
            }

            summary_stats <- data.frame(
                Variable = htmltools::htmlEscape(cat_vars),
                Type = type_vec,
                N = valid_vec,
                Missing = miss_vec,
                Levels = levels_vec,
                Most_Common = mode_vec,
                Most_Common_N = mode_n_vec,
                stringsAsFactors = FALSE
            )

            dom_id <- private$.tableDomId("reportcat-fallback", cat_vars)
            html_raw <- private$.withPreservedSeed({
                gt_table <- summary_stats |>
                    gt::gt(id = dom_id) |>
                    gt::fmt_passthrough(columns = c("Variable", "Missing", "Most_Common"), escape = FALSE) |>
                    gt::tab_header(
                        title = gt::md(glue::glue("**{title}**", title = .("Categorical Variables Summary"))),
                        subtitle = gt::md(glue::glue("*{subtitle}*", subtitle = .("Comprehensive statistics for categorical variables")))
                    ) |>
                    gt::cols_label(
                        Variable = .("Variable"),
                        Type = .("Type"),
                        N = .("Valid N"),
                        Missing = .("Missing"),
                        Levels = .("Levels (Obs / Decl)"),
                        Most_Common = .("Most Common"),
                        Most_Common_N = .("Count")
                    ) |>
                    gt::tab_source_note(
                        if (wt$weighted)
                            .("Counts are weighted. Missing is the percentage of total weight.")
                        else
                            .("Valid N counts non-missing cases; Missing shows count and percentage of all rows. Levels reports observed / declared levels when unobserved levels are present.")
                    ) |>
                    gt::opt_stylize(style = 6, color = "blue") |>
                    gt::tab_style(
                        style = gt::cell_text(weight = "bold"),
                        locations = gt::cells_column_labels()
                    ) |>
                    gt::tab_options(
                        table.font.size = 12,
                        heading.title.font.size = 16,
                        heading.subtitle.font.size = 12
                    )
                gt::as_raw_html(gt_table)
            })

            return(htmltools::HTML(paste0(private$.fallbackNotice(reason), html_raw)))
        }
    )
)
