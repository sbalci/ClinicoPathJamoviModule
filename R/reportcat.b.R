#' @title Summary of Categorical Variables
#' @return A results object containing HTML summaries of the selected categorical variables.
#'
#' @importFrom R6 R6Class
#' @import jmvcore
#' @importFrom magrittr %>%
#'
# Improved version of reportcatClass with enhanced messages and formatting
reportcatClass <- if (requireNamespace('jmvcore')) R6::R6Class(
    "reportcatClass",
    inherit = reportcatBase,
    private = list(
        .run = function() {

            # aboutAnalysis is declared visible: true, so it must be populated
            # before any early return - otherwise the very first screen shows an
            # empty "About This Analysis" heading whose text tells the user to
            # select variables.
            self$results$aboutAnalysis$setContent(private$.generateAboutContent())

            # Check if any variables have been selected.
            # Enhanced welcome message with HTML formatting for a more user-friendly experience.
            if (length(self$options$vars) == 0) {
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
                return()
            } else {

                # Fatal validation goes through jmvcore::reject(): jamovi greys
                # the pane and shows the message with the previous results left
                # in place while the user edits, instead of collapsing them to a
                # lone error panel. reject() text is rendered as plain text by
                # jamovi, so variable names are NOT html-escaped here.
                if (nrow(self$data) == 0) {
                    jmvcore::reject(
                        .("The dataset has no rows. Check whether a row filter is excluding every case."),
                        code = "no_rows")
                }

                mydata <- self$data

                # Raw, unquoted, deduplicated variable names: every downstream
                # use is mydata[[myvar]], which needs the raw name. Deduplicating
                # prevents data.frame subsetting (`mydata[myvars]`) from
                # fabricating ".1" suffixes when an R caller repeats a name.
                myvars <- unique(unlist(self$options$vars))

                # A genuine NA factor level is missing data, even when is.na(x)
                # sees its stored integer code as observed. Normalize the local
                # copy before validation and every summary; keep literal "NA".
                for (var in myvars) {
                    x <- mydata[[var]]
                    if (is.factor(x) && anyNA(levels(x))) {
                        old_levels <- levels(x)
                        values <- attr(x, "values", exact = TRUE)
                        levels(x) <- old_levels
                        if (!is.null(values) && length(values) == length(old_levels))
                            attr(x, "values") <- values[!is.na(old_levels)]
                        mydata[[var]] <- x
                    }
                }

                # No not-in-data check here: jmvcore rejects unknown variable
                # names by name before .run() is entered (wrapper and GUI alike),
                # so such a branch is unreachable - see the "handles missing
                # variable names gracefully" regression test.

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

                # Catch numeric vectors with NaN / Inf / -Inf that the generated
                # R wrapper silently coerced via as.factor() (which turns numeric
                # NaN into the observed character level "NaN" instead of NA).
                # Only trigger when every level parses as numeric or non-finite,
                # so genuine text categories are unaffected.
                non_finite_numeric <- myvars[sapply(mydata[myvars], function(x) {
                    if (!is.factor(x)) return(FALSE)
                    lvs <- levels(x)
                    if (length(lvs) == 0 || !any(lvs %in% c("NaN", "Inf", "-Inf"))) return(FALSE)
                    all(lvs %in% c("NaN", "Inf", "-Inf") | !is.na(suppressWarnings(as.numeric(lvs))))
                })]
                if (length(non_finite_numeric) > 0) {
                    jmvcore::reject(
                        .fmt(
                            .("Non-finite numeric values (NaN, Inf, or -Inf) were detected in {vars}. Select only categorical (factor or character) variables, or recode non-finite numeric values to NA before summarizing."),
                            vars = paste(non_finite_numeric, collapse = ", ")),
                        code = "non_finite_numeric")
                }

                # Check for empty factor levels or all-NA variables
                empty_vars <- myvars[sapply(mydata[myvars], function(x) {
                    if (is.factor(x)) {
                        length(levels(x)) == 0 || all(is.na(x))
                    } else {
                        all(is.na(x)) || length(unique(x[!is.na(x)])) == 0
                    }
                })]

                if (length(empty_vars) == length(myvars)) {
                    jmvcore::reject(
                        .fmt(
                            .("Every selected variable was empty or all-missing, so there is nothing to summarize: {vars}. Select at least one variable that has observed categories."),
                            vars = paste(empty_vars, collapse = ", ")),
                        code = "all_empty")
                }

                # Validation passed: hide everything written by the previous run.
                # clearWith only reacts to OPTIONS, and `vars` is the only option
                # here, so a change in the DATA (row filter, edited cells) does
                # not clear anything. Hiding (not setContent("")) is the reset
                # mechanism, so a panel that is not repopulated never renders a
                # stray empty heading. This runs AFTER the fatal checks so that a
                # reject() leaves the previous results in place.
                private$.resetOutputs()

                if (length(empty_vars) > 0) {
                    # This is an advisory, not a failure: the analysis still runs
                    # on whatever is left. It goes to its own panel so it is not
                    # captioned "Error".
                    self$results$dataWarnings$setContent(glue::glue("<div style='padding: 15px; background-color: rgba(255, 202, 33, 0.23); border: 1px solid #ffeaa7; border-radius: 4px; color: inherit;'><strong>{warning_label}:</strong> {warning_msg}: {vars}. {action}</div>",
                        warning_label = .("Warning"),
                        warning_msg = .("Variables with no valid levels or all missing values"),
                        vars = paste(htmltools::htmlEscape(empty_vars), collapse = ", "),
                        action = .("These will be excluded from analysis.")))
                    self$results$dataWarnings$setVisible(TRUE)

                    # Remove empty variables from analysis
                    myvars <- myvars[!myvars %in% empty_vars]
                }

                # Function to generate a summary for a single categorical variable.
                catsummary <- function(myvar) {
                    # Calculate total observations, missing values, and valid (non-missing) count.
                    total_obs <- length(mydata[[myvar]])
                    missing_obs <- sum(is.na(mydata[[myvar]]))
                    valid_obs <- total_obs - missing_obs

                    # Count levels with table(useNA = "no"), which structurally
                    # cannot produce a missing-value row and preserves declared
                    # unobserved levels.
                    tbl <- table(as.factor(mydata[[myvar]]), useNA = "no")
                    summar <- data.frame(
                        level = names(tbl),
                        n = as.numeric(tbl),
                        stringsAsFactors = FALSE
                    )
                    # Only NOMINAL variables are re-ordered by descending count.
                    # jamovi delivers an Ordinal column as an ordered factor
                    # (jmvcore::columnType maps `ordered` -> "ordinal"), and its
                    # level order is the clinical scale itself - grade, pT/pN,
                    # stage, ISUP.
                    if (!is.ordered(mydata[[myvar]]))
                        summar <- dplyr::arrange(summar, dplyr::desc(n))
                    summar$validtotal <- valid_obs

                    # Build a description for each level showing count and percentage.
                    # Uses the unified .formatProp() helper so every panel formats
                    # extreme rates (<0.1%, >99.9%) and rounding identically.
                    pct_formatted <- vapply(
                        summar$n / summar$validtotal,
                        function(p) private$.formatProp(p, html = TRUE),
                        character(1)
                    )
                    description <- glue::glue(
                        .("{level}: n = {n}, {percent} of valid cases."),
                        level = htmltools::htmlEscape(summar$level),
                        n = summar$n,
                        percent = pct_formatted
                    )

                    # Create overall summary sentences with HTML tags for styling.
                    n_listed <- nrow(summar)
                    n_empty <- sum(summar$n == 0)
                    rows_phrase <- if (total_obs == 1) .("1 row") else
                        glue::glue(.("{n} rows"), n = total_obs)
                    levels_phrase <- if (n_listed == 1) .("1 level") else
                        glue::glue(.("{n} levels"), n = n_listed)
                    sentence1 <- glue::glue(.("<strong>{var}</strong> has {rows} and {levels}."),
                        var = htmltools::htmlEscape(myvar),
                        rows = rows_phrase,
                        levels = levels_phrase)
                    if (n_empty > 0) {
                        empty_phrase <- if (n_empty == 1)
                            .("1 of these levels has no observations.") else
                            glue::glue(.("{count} of these levels have no observations."),
                                count = n_empty)
                        sentence1 <- paste0(sentence1, " ", empty_phrase)
                    }
                    valid_phrase <- if (valid_obs == 1) .("1 valid case") else
                        glue::glue(.("{valid} valid cases"), valid = valid_obs)
                    sentence2 <- glue::glue(
                        .("Missing values: {count}. Percentages above are of {valid_phrase}."),
                        count = missing_obs,
                        valid_phrase = valid_phrase
                    )
                    full_description <- paste(c(sentence1, description, sentence2), collapse = "<br>")
                    return(full_description)
                }

                # Generate summaries for all selected variables and combine them.
                summaries <- purrr::map(.x = myvars, .f = catsummary)
                summary_text <- paste(summaries, collapse = "<br><br>")
                self$results$text$setContent(summary_text)
                self$results$text$setVisible(TRUE)

                # The gt render below is the heavier HTML step; let jamovi poll
                # for option/data changes before committing to it.
                private$.checkpoint()

                # Build the categorical visual summary table directly with gt
                # and pure-R inline SVG bars so ordinal order is preserved,
                # blank numeric columns (Mean/Median/SD) are omitted, >=99%
                # missing variables still render their valid-case bar, missing
                # percentages match all other panels, and .Random.seed is untouched.
                plot_dataset <- tryCatch({
                    private$.buildCategoricalSummaryTable(mydata, myvars)
                }, error = function(e) {
                    # The primary error is the reason the visual summary was
                    # replaced; both fallbacks print it in their prefix.
                    reason <- conditionMessage(e)
                    tryCatch({
                        private$.gtExtras_style_fallback_cat(mydata, myvars, reason)
                    }, error = function(e2) {
                        # Final fallback to simple table. It is wrapped too: this
                        # handler runs OUTSIDE the tryCatch above, so an error
                        # raised here would escape .run() as a raw R error.
                        tryCatch({
                            private$.create_simple_cat_summary_table(mydata, myvars, reason)
                        }, error = function(e3) {
                            htmltools::HTML(glue::glue(
                                "<div style='padding: 15px; background-color: rgba(255, 202, 33, 0.23); border: 1px solid #ffeaa7; border-radius: 4px; color: inherit;'><strong>{label}:</strong> {msg} ({detail})</div>",
                                label = .("Summary table unavailable"),
                                msg = .("The summary table could not be produced. The variable summaries above are unaffected."),
                                detail = htmltools::htmlEscape(conditionMessage(e3))))
                        })
                    })
                })

                self$results$text1$setContent(plot_dataset)
                self$results$text1$setVisible(TRUE)

                # Add clinical interpretation (disclosing any excluded all-missing variables)
                clinical_interpretation <- private$.generateClinicalInterpretation(
                    myvars, mydata, excluded_vars = empty_vars
                )
                self$results$clinicalSummary$setContent(clinical_interpretation)
                self$results$clinicalSummary$setVisible(TRUE)

                # Add copy-ready report sentences
                report_sentences <- private$.generateReportSentences(myvars, mydata)
                self$results$reportSentences$setContent(report_sentences)
                self$results$reportSentences$setVisible(TRUE)

                # (aboutAnalysis is populated at the top of .run(), before the
                # early-return branches, because it is declared visible: true.)

                # Add assumptions and data quality guidance
                assumptions_content <- private$.generateAssumptionsContent()

                # Add misuse detection
                misuse_warnings <- private$.detectMisusePatterns(mydata, myvars)
                if (length(misuse_warnings) > 0) {
                    warning_content <- glue::glue(
                        "<div style='padding: 15px; background-color: rgba(255, 202, 33, 0.23); border: 1px solid #ffeaa7; border-radius: 4px; color: inherit; margin-top: 10px;'>
                        <strong>{title}:</strong><br>{warnings}</div>",
                        title = .("Statistical Guidance"),
                        warnings = paste(misuse_warnings, collapse = "<br>")
                    )
                    assumptions_content <- paste(assumptions_content, warning_content, sep = "<br>")
                }

                self$results$assumptions$setContent(assumptions_content)
                self$results$assumptions$setVisible(TRUE)
            }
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
            sprintf("%.1f%%", round(p * 100, 1))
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

        # Legacy 0-100 scale wrapper retained for any internal caller
        .fmtPercent = function(x) {
            sub("%$", "", private$.formatProp(x / 100, html = TRUE))
        },

        # Build an inline SVG stacked horizontal distribution bar for one variable.
        # Ordered factors preserve their natural declared level order left to right;
        # nominal factors are ordered by descending count (stable on ties).
        .buildCategorySvg = function(obs_levels, obs_counts, n_declared, is_ord) {
            k_obs <- length(obs_counts)
            valid_total <- sum(obs_counts)
            props <- obs_counts / valid_total

            bar_x0 <- 1.00
            bar_total_w <- 139.74
            widths <- bar_total_w * props
            xs <- bar_x0 + c(0, head(cumsum(widths), -1))

            pal <- scales::seq_gradient_pal(low = "#3181bd", high = "#ddeaf7", space = "Lab")
            fills <- if (k_obs == 1L) pal(0) else pal(seq(0, 1, length.out = k_obs))

            pcts_plain <- vapply(props, function(p) private$.formatProp(p, html = FALSE), character(1))
            rects <- vapply(seq_len(k_obs), function(i) {
                tip <- htmltools::htmlEscape(sprintf("%s: n = %d (%s)", obs_levels[i], obs_counts[i], pcts_plain[i]))
                sprintf(
                    "<rect x='%.2f' y='3.93' width='%.2f' height='18.75' style='stroke: none; fill: %s;'><title>%s</title></rect>",
                    xs[i], widths[i], fills[i], tip
                )
            }, character(1))

            # Reconcile observed vs declared counts explicitly in the SVG caption
            base_cap <- if (k_obs < n_declared) {
                glue::glue(.("{obs} of {decl} levels observed"), obs = k_obs, decl = n_declared)
            } else if (k_obs == 1L) {
                .("1 category")
            } else {
                glue::glue(.("{k} categories"), k = k_obs)
            }
            caption <- if (is_ord) paste0(base_cap, ", ", .("ordered")) else as.character(base_cap)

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
        .buildCategoricalSummaryTable = function(dataset, var_list) {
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

                n_total <- length(x_fac)
                n_miss <- sum(is.na(x_fac))
                n_declared <- nlevels(x_fac)

                tbl <- table(x_fac, useNA = "no")
                obs_idx <- which(as.numeric(tbl) > 0)
                obs_levels <- names(tbl)[obs_idx]
                obs_counts <- as.numeric(tbl)[obs_idx]

                # Nominal variables sort by descending count (stable on ties);
                # ordered factors strictly preserve their declared level order.
                if (!is_ord && length(obs_counts) > 1L) {
                    ord_i <- order(-obs_counts, seq_along(obs_counts))
                    obs_levels <- obs_levels[ord_i]
                    obs_counts <- obs_counts[ord_i]
                }

                escaped_var <- htmltools::htmlEscape(var)
                escaped_levels <- htmltools::htmlEscape(obs_levels)
                joined_levels <- as.character(glue::glue_collapse(
                    escaped_levels, ", ", last = paste0(" ", .("and"), " ")
                ))

                name_col[i] <- paste0(
                    "<div style='max-width: 180px;'>",
                    "<details style='font-weight: normal !important;'>",
                    "<summary style='font-weight: bold !important;'>", escaped_var, "</summary>",
                    joined_levels,
                    "</details></div>"
                )
                val_col[i] <- private$.buildCategorySvg(obs_levels, obs_counts, n_declared, is_ord)
                miss_col[i] <- private$.formatProp(n_miss / n_total, html = TRUE)
            }

            sum_df <- data.frame(
                type = type_col,
                name = name_col,
                value = val_col,
                n_missing = miss_col,
                stringsAsFactors = FALSE
            )

            html_output <- private$.withPreservedSeed({
                gt_table <- sum_df %>%
                    gt::gt(id = "reportcat-summary-table") %>%
                    gt::fmt_passthrough(
                        columns = c("type", "name", "value", "n_missing"),
                        escape = FALSE
                    ) %>%
                    gt::cols_label(
                        type = "",
                        name = .("Column"),
                        value = .("Plot Overview"),
                        n_missing = .("Missing")
                    ) %>%
                    gt::cols_align(align = "left", columns = c("type", "name")) %>%
                    gt::cols_align(align = "center", columns = "value") %>%
                    gt::cols_align(align = "right", columns = "n_missing") %>%
                    gtExtras::gt_theme_espn() %>%
                    gt::tab_header(
                        title = gt::md(glue::glue("**{title}**", title = .("Categorical Variables Summary"))),
                        subtitle = .("Distribution and missing value analysis")
                    ) %>%
                    gt::tab_source_note(
                        .("Distribution bars reflect non-missing (valid) cases; Missing is the percentage of all rows. Ordinal variables follow their declared level order left to right; nominal variables are ordered by descending frequency.")
                    ) %>%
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

        # Hide every managed panel. Result items are only auto-cleared by
        # clearWith, which watches OPTIONS - and `vars` is the only option this
        # analysis has. Without an explicit reset, editing the data or applying
        # a row filter leaves the previous run's summaries on screen.
        # Visibility is the whole mechanism: every panel is declared
        # `visible: false` in the .r.yaml, is hidden here, and is shown only by
        # a populate path that has just called setContent() with fresh content
        # - so nothing stale and no stray empty heading can ever render.
        # Called from the welcome branch and after the fatal validation passes;
        # fatal conditions use jmvcore::reject() and leave the pane as it was.
        # (`visible: (!vars)` is not an option: a leading `!` fails jmvcore's
        # visible-expression routing and the item becomes ALWAYS visible.)
        .resetOutputs = function() {
            for (item in c("todo", "text", "text1", "clinicalSummary",
                           "reportSentences", "assumptions", "dataWarnings")) {
                self$results[[item]]$setVisible(FALSE)
            }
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

        # Simple categorical summary table without resource-intensive operations
        .create_simple_cat_summary_table = function(dataset, var_list, reason = NULL) {
            # Filter to categorical/factor variables only
            cat_vars <- var_list[sapply(dataset[var_list], function(x) is.factor(x) || is.character(x))]

            if (length(cat_vars) == 0) {
                return(htmltools::HTML(glue::glue("<p>{msg}</p>",
                    msg = .("No categorical variables available for summary table."))))
            }

            # Create simple HTML table.
            html <- private$.fallbackNotice(reason)
            html <- paste0(html, "<table style='border-collapse: collapse; margin: 10px 0; width: 100%;'>")
            html <- paste0(html, "<tr style='background-color: rgba(138, 155, 172, 0.06); color: inherit;'>")
            html <- paste0(html, "<th style='border: 1px solid #ccc; padding: 8px;'>", .("Variable"), "</th>")
            html <- paste0(html, "<th style='border: 1px solid #ccc; padding: 8px;'>", .("Levels"), "</th>")
            html <- paste0(html, "<th style='border: 1px solid #ccc; padding: 8px;'>", .("N"), "</th>")
            html <- paste0(html, "<th style='border: 1px solid #ccc; padding: 8px;'>", .("Missing"), "</th>")
            html <- paste0(html, "</tr>")

            for (var in cat_vars) {
                data_col <- dataset[[var]]

                # Convert to factor if character
                if (is.character(data_col)) {
                    data_col <- factor(data_col)
                }

                levels_count <- length(levels(data_col))
                n_valid <- sum(!is.na(data_col))
                n_missing <- sum(is.na(data_col))

                html <- paste0(html, "<tr>")
                html <- paste0(html, "<td style='border: 1px solid #ccc; padding: 8px; font-weight: bold;'>", htmltools::htmlEscape(var), "</td>")
                html <- paste0(html, "<td style='border: 1px solid #ccc; padding: 8px; text-align: center;'>", levels_count, "</td>")
                html <- paste0(html, "<td style='border: 1px solid #ccc; padding: 8px; text-align: center;'>", n_valid, "</td>")
                html <- paste0(html, "<td style='border: 1px solid #ccc; padding: 8px; text-align: center;'>", n_missing, "</td>")
                html <- paste0(html, "</tr>")
            }

            html <- paste0(html, "</table>")
            return(htmltools::HTML(html))
        },

        # Generate clinical interpretation content
        .generateClinicalInterpretation = function(variables, data, excluded_vars = character(0)) {
            n_vars <- length(variables)
            n_patients <- nrow(data)
            n_excluded <- length(excluded_vars)

            # Data completeness over analyzed variables (proportions in [0, 1]).
            # Report the WORST variable alongside range and mean so averaging
            # never hides a heavily missing column.
            missing_props <- sapply(data[variables], function(x) sum(is.na(x)) / length(x))
            raw_max <- max(missing_props)
            avg_missing <- private$.formatProp(mean(missing_props), html = TRUE)
            min_missing <- private$.formatProp(min(missing_props), html = TRUE)
            max_missing <- private$.formatProp(raw_max, html = TRUE)
            worst_var <- paste(htmltools::htmlEscape(
                names(missing_props)[missing_props == raw_max]),
                collapse = ", ")

            cases_phrase <- if (n_patients == 1) .("1 case") else
                glue::glue(.("{patients} cases"), patients = n_patients)
            base_desc <- if (n_vars == 1) {
                glue::glue(.("Analysis of 1 categorical variable from {cases}."), cases = cases_phrase)
            } else {
                glue::glue(.("Analysis of {n} categorical variables from {cases}."),
                           n = n_vars, cases = cases_phrase)
            }
            if (n_excluded > 0) {
                excl_phrase <- if (n_excluded == 1) {
                    glue::glue(.("1 selected variable was excluded as empty or all-missing: {vars}."),
                               vars = htmltools::htmlEscape(excluded_vars))
                } else {
                    glue::glue(.("{n} selected variables were excluded as empty or all-missing: {vars}."),
                               n = n_excluded,
                               vars = paste(htmltools::htmlEscape(excluded_vars), collapse = ", "))
                }
                base_desc <- paste(base_desc, excl_phrase)
            }

            quality_desc <- if (raw_max == 0 && n_excluded == 0) {
                .("No missing values in any of the selected variables.")
            } else if (raw_max == 0 && n_excluded > 0) {
                if (n_excluded == 1) {
                    .("No missing values in the analyzed variable(s); however, 1 selected variable was 100.0% missing and was excluded (see Data Warnings).")
                } else {
                    glue::glue(
                        .("No missing values in the analyzed variable(s); however, {n} selected variables were 100.0% missing and were excluded (see Data Warnings)."),
                        n = n_excluded
                    )
                }
            } else if (n_vars == 1) {
                base_q <- glue::glue(.("Missing values: {rate} of cases."), rate = max_missing)
                if (n_excluded > 0) {
                    excl_note <- if (n_excluded == 1) {
                        .("1 additional selected variable was 100.0% missing and excluded (see Data Warnings).")
                    } else {
                        glue::glue(.("{n} additional selected variables were 100.0% missing and excluded (see Data Warnings)."), n = n_excluded)
                    }
                    paste(base_q, excl_note)
                } else {
                    base_q
                }
            } else {
                base_q <- glue::glue(
                    .("Missing values range from {min} to {max} across the analyzed variables (mean {avg}); highest: {var}."),
                    min = min_missing, max = max_missing, avg = avg_missing,
                    var = worst_var)
                if (n_excluded > 0) {
                    excl_note <- if (n_excluded == 1) {
                        .("1 additional selected variable was 100.0% missing and excluded (see Data Warnings).")
                    } else {
                        glue::glue(.("{n} additional selected variables were 100.0% missing and excluded (see Data Warnings)."), n = n_excluded)
                    }
                    paste(base_q, excl_note)
                } else {
                    base_q
                }
            }

            # High-level clinical interpretation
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
                use_desc = .("These descriptive summaries are suitable for baseline characteristics tables, data quality assessment, and exploratory reporting in clinical research (point counts and percentages only; compute Wilson or exact confidence intervals separately where precision bounds are required).")
            )

            return(interpretation)
        },

        # Generate copy-ready clinical report sentences
        .generateReportSentences = function(variables, data) {
            sentences <- c()

            for (var in variables) {
                var_data <- data[[var]]
                n_total <- length(var_data)
                n_missing <- sum(is.na(var_data))
                n_valid <- n_total - n_missing

                if (n_valid > 0) {
                    # Get frequency distribution.
                    freq_table <- table(var_data, useNA = "no")
                    obs_freq <- freq_table[freq_table > 0]
                    most_common_n <- max(obs_freq)
                    most_common <- names(obs_freq)[obs_freq == most_common_n]
                    most_common_pct <- private$.formatProp(most_common_n / n_valid, html = TRUE)
                    valid_phrase <- if (n_valid == 1) .("1 valid case") else
                        glue::glue(.("{valid} valid cases"), valid = n_valid)

                    sentence <- if (length(obs_freq) == 1) {
                        glue::glue(
                            .("For {variable}, all observed cases fell in '{category}' (n = {n} of {valid_phrase}, {percent})."),
                            variable = htmltools::htmlEscape(var),
                            category = htmltools::htmlEscape(most_common),
                            n = most_common_n,
                            valid_phrase = valid_phrase,
                            percent = most_common_pct
                        )
                    } else if (length(most_common) > 1) {
                        glue::glue(
                            .("For {variable}, {categories} were equally the most frequent categories (n = {n} of {valid_phrase} each, {percent} each)."),
                            variable = htmltools::htmlEscape(var),
                            categories = paste0("'", htmltools::htmlEscape(most_common), "'", collapse = ", "),
                            n = most_common_n,
                            valid_phrase = valid_phrase,
                            percent = most_common_pct
                        )
                    } else {
                        glue::glue(
                            .("For {variable}, the most common category was '{category}' (n = {n} of {valid_phrase}, {percent})."),
                            variable = htmltools::htmlEscape(var),
                            category = htmltools::htmlEscape(most_common),
                            n = most_common_n,
                            valid_phrase = valid_phrase,
                            percent = most_common_pct
                        )
                    }

                    if (n_missing > 0) {
                        missing_pct <- private$.formatProp(n_missing / n_total, html = TRUE)
                        total_phrase <- if (n_total == 1) .("1 case") else
                            glue::glue(.("{total} cases"), total = n_total)
                        sentence <- paste(sentence,
                                        glue::glue(.("Missing data: {n} of {total_phrase} ({percent})."),
                                                 n = n_missing, total_phrase = total_phrase, percent = missing_pct))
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
                output_desc = .("Variable-by-variable summaries with counts and valid-case percentages, visual summary table, clinical interpretation, data quality guidance, and copy-ready report sentences (for uncertainty intervals on proportions, compute Wilson or exact binomial CIs separately).")
            )

            return(about_content)
        },

        # Generate assumptions and data quality content
        # (static guidance; dynamic checks live in .detectMisusePatterns)
        .generateAssumptionsContent = function() {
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
                data_2 = .("Each row is counted as one independent case; if the dataset contains multiple biopsies, blocks, slides, or lesions per patient, aggregate to the patient level before reporting patient prevalence"),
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

        # Detect common misuse / data-quality patterns
        .detectMisusePatterns = function(data, variables) {
            warnings <- c()

            for (var in variables) {
                var_data <- data[[var]]
                n_valid <- sum(!is.na(var_data))

                # Check for too many levels (> 20 observed categories convention)
                n_levels <- length(unique(var_data[!is.na(var_data)]))
                if (n_levels > 20) {
                    warnings <- c(warnings, glue::glue(
                        .("Variable '{var}' has {n} observed categories. As a convention, variables with more than 20 categories are usually easier to interpret after recoding."),
                        var = htmltools::htmlEscape(var), n = n_levels
                    ))
                }

                # Check for constant / zero-variance variable (only 1 observed category)
                if (n_levels == 1) {
                    case_word <- if (n_valid == 1) .("case") else .("cases")
                    warnings <- c(warnings, glue::glue(
                        .("Variable '{var}' has only 1 observed category ({n} valid {case_word}). A constant (zero-variance) variable cannot stratify or serve as a predictor in downstream analyses."),
                        var = htmltools::htmlEscape(var),
                        n = n_valid,
                        case_word = case_word
                    ))
                }

                # Check for sparse observed categories (< 5 cases rule of thumb)
                if (n_levels > 1) {
                    freq_table <- table(var_data, useNA = "no")
                    observed <- freq_table[freq_table > 0]
                    sparse_categories <- sum(observed < 5)
                    if (sparse_categories > 0) {
                        warnings <- c(warnings, glue::glue(
                            .("Variable '{var}' has {n} of {total} observed categories with fewer than 5 cases. Sparse cells can lead to low expected cell counts in downstream chi-square tests (Cochran, 1954) or unstable regression estimates; consider exact tests, penalized models, or combining rare categories where clinically appropriate."),
                            var = htmltools::htmlEscape(var),
                            n = sparse_categories,
                            total = length(observed)
                        ))
                    }
                }

                # Check missing data rate (> 20% rule-of-thumb threshold)
                missing_rate <- sum(is.na(var_data)) / length(var_data)
                if (missing_rate > 0.2) {
                    warnings <- c(warnings, glue::glue(
                        .("Variable '{var}' has {rate} missing data (above the 20% rule-of-thumb threshold). High missing rates may indicate data quality issues or selection bias."),
                        var = htmltools::htmlEscape(var),
                        rate = private$.formatThresholdRate(missing_rate, threshold = 0.2, html = TRUE)
                    ))
                }
            }

            return(warnings)
        },


        # Fallback with gt-styled appearance for categorical data
        .gtExtras_style_fallback_cat = function(dataset, var_list, reason = NULL) {
            # Get categorical variables only
            cat_vars <- var_list[sapply(dataset[var_list], function(x) is.factor(x) || is.character(x))]

            if (length(cat_vars) == 0) {
                return(htmltools::HTML(glue::glue("<p>{msg}</p>",
                    msg = .("No categorical variables available for summary table."))))
            }

            # Calculate comprehensive summary statistics for categorical data.
            # Variable names and level labels are html-escaped here, and the
            # two columns are passed through gt with escape = FALSE below, so
            # the escaping is this module's own (not gt's version-dependent
            # body-cell behaviour) and is never applied twice.
            summary_stats <- data.frame(
                Variable = htmltools::htmlEscape(cat_vars),
                Type = rep(.("categorical"), length(cat_vars)),
                N = sapply(dataset[cat_vars], function(x) sum(!is.na(x))),
                Missing = sapply(dataset[cat_vars], function(x) sum(is.na(x))),
                Levels = sapply(dataset[cat_vars], function(x) nlevels(as.factor(x))),
                Most_Common = sapply(dataset[cat_vars], function(x) {
                    tbl <- table(x, useNA = "no")
                    if (length(tbl) == 0) return("")
                    paste(htmltools::htmlEscape(names(tbl)[tbl == max(tbl)]), collapse = ", ")
                }),
                Most_Common_N = sapply(dataset[cat_vars], function(x) {
                    tbl <- table(x, useNA = "no")
                    if (length(tbl) > 0) max(tbl) else 0
                }),
                stringsAsFactors = FALSE
            )

            html_raw <- private$.withPreservedSeed({
                gt_table <- summary_stats %>%
                    gt::gt(id = "reportcat-fallback-table") %>%
                    gt::fmt_passthrough(columns = c("Variable", "Most_Common"), escape = FALSE) %>%
                    gt::tab_header(
                        title = gt::md(glue::glue("**{title}**", title = .("Categorical Variables Summary"))),
                        subtitle = gt::md(glue::glue("*{subtitle}*", subtitle = .("Comprehensive statistics for categorical variables")))
                    ) %>%
                    gt::cols_label(
                        Variable = .("Variable"),
                        Type = .("Type"),
                        N = .("N"),
                        Missing = .("Missing"),
                        Levels = .("Levels"),
                        Most_Common = .("Most Common"),
                        Most_Common_N = .("Count")
                    ) %>%
                    gt::tab_style(
                        style = gt::cell_fill(color = "#f8f9fa"),
                        locations = gt::cells_column_labels()
                    ) %>%
                    gt::tab_style(
                        style = gt::cell_text(weight = "bold"),
                        locations = gt::cells_column_labels()
                    ) %>%
                    gt::opt_stylize(style = 6, color = "blue") %>%
                    gt::tab_options(
                        table.font.size = 12,
                        heading.title.font.size = 16,
                        heading.subtitle.font.size = 12
                    )
                gt::as_raw_html(gt_table)
            })

            # Convert to HTML using the documented gt API, prefixed with the fallback notice.
            return(htmltools::HTML(paste0(private$.fallbackNotice(reason), html_raw)))
        }
    )
)
