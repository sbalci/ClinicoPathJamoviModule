#' @title Cross Table for Clinicopathological Comparisons
#'
#' @description
#' This function generates cross tables comparing a dependent variable (rows)
#' with a grouping variable (columns) and automatically selects hypothesis tests
#' appropriate for clinical research. The output tables are rendered in various
#' styles (e.g., arsenal, finalfit, gtsummary, NEJM, Lancet, hmisc) and are intended
#' for pathologists and oncologists.
#'
#' @details
#' The function cleans variable names and applies original labels. It then builds
#' a formula based on the cleaned data and performs the appropriate statistical
#' test (e.g. chi-square or Fisher's exact test). Detailed user guidance is provided
#' via HTML messages.
#'
#' Currently implemented features:
#' \itemize{
#'   \item Multiple table styles (arsenal, finalfit, gtsummary, NEJM, Lancet, hmisc)
#'   \item Test selection (chi-square, Fisher's exact, ANOVA, Kruskal-Wallis; which one
#'         applies depends on the table style and on whether means or medians are shown)
#'   \item Multiple testing correction (Bonferroni, Holm, BH, BY)
#'   \item Standardized mean differences (SMD) balance table for two-group cohorts
#'   \item Plain-language summary sentence naming tests applied and significant variables
#'   \item Variable name safety (handles spaces, special characters, and R reserved words)
#'   \item Data quality validation warnings (sample size, expected counts, skewness, unequal variances)
#'   \item Unweighted per-row analysis assuming independent observations (\code{weightsSupport: none})
#' }
#'
#' Note: Pairwise post-hoc comparisons, residual analysis, correspondence analysis,
#' and mosaic plots are not currently implemented.
#'
#' @param data A data frame containing the study data.
#' @param vars A set of variables used as the dependent variables (rows).
#' @param group A variable (factor) used as the grouping variable (columns).
#' @param sty A string indicating the desired table style.
#'            Options include: "arsenal", "finalfit", "gtsummary", "nejm", "lancet", "hmisc".
#' @param excl Logical. If TRUE, rows with missing values will be excluded.
#' @param cont A string ("mean" or "median") giving the summary shown for continuous
#'            variables. In the arsenal and finalfit styles this also selects the test
#'            (ANOVA for "mean", Kruskal-Wallis for "median"); in the gtsummary style it
#'            changes only the displayed statistic, since gtsummary always tests
#'            continuous variables with a rank-based test.
#' @param pcat A string ("chisq" or "fisher") giving the test for categorical variables.
#'            Applied by the arsenal, finalfit and gtsummary styles; the NEJM, Lancet and
#'            hmisc styles use their own built-in tests.
#' @param p_adjust A string naming the multiple-testing correction applied across
#'            variables ("none", "bonferroni", "holm", "BH", "BY"). Available in the
#'            gtsummary style only.
#' @param showSMD Logical. If TRUE, adds an unweighted standardized mean difference
#'            table quantifying between-group balance. Requires exactly two groups.
#' @param showSummary Logical. If TRUE, adds a copy-ready plain-language paragraph
#'            below the table: sample size, groups, the tests the chosen style applied,
#'            and the variables that differed at p < 0.05 (adjusted p < 0.05 for
#'            Bonferroni/Holm or q < 0.05 for BH/BY under a gtsummary p-value adjustment).
#'
#' @return The function produces an HTML table output in the selected style.
#'
#' @import jmvcore
#' @importFrom gtsummary tbl_summary modify_header add_n add_overall bold_labels add_p add_q all_continuous all_categorical all_stat_cols
#' @importFrom magrittr %>%
#' @noRd
NULL

# Helper function to escape variable names with special characters.
# Defensive only: the sole caller passes names that janitor::clean_names() has
# already reduced to [a-z0-9_] in .labelData(), so nothing matches the pattern
# below in practice and the formula never carries a backticked term. Kept so a
# future change to the name-cleaning step cannot silently produce an invalid
# formula. Use it ONLY when building formula text - never as a data[[]] key,
# where the backticks would turn the lookup into NULL.
.crosstableEscapeVariableNames <- function(var_names) {
    # Check if variable names contain special characters that need escaping
    need_escaping <- grepl("[^a-zA-Z0-9._]", var_names)
    var_names[need_escaping] <- paste0("`", var_names[need_escaping], "`")
    return(var_names)
}

# The display-table variable-typing rule.
# A numeric column with 6 or fewer distinct non-missing values is almost always
# an encoded category (grade 1/2/3, stage codes) rather than a measurement, and
# a mean or an ANOVA on those codes is not a meaningful summary. The data-quality
# checks, the coded-variable note and the gtsummary table all call this one
# function so they cannot drift apart. The SMD table is the deliberate exception:
# it keeps numeric codes on the continuous SMD (see .populateSMD for why) and
# labels such rows "continuous (numeric codes)" so the two never contradict.
.crosstableIsCategorical <- function(v) {
    is.factor(v) || is.character(v) || is.logical(v) ||
        (is.numeric(v) && length(unique(stats::na.omit(v))) <= 6)
}

# Style-specific categorical-test routing: returns TRUE iff `sty` actually
# summarizes and tests `v` as categorical (chi-square / Fisher), so assumption
# warnings and 2x2 continuity-correction notes never fire on numeric columns
# that the active style tests with ANOVA, Kruskal-Wallis, or rank-F.
.crosstableUsesCatTest <- function(v, sty) {
    if (is.factor(v) || is.character(v) || is.logical(v)) return(TRUE)
    if (!is.numeric(v)) return(FALSE)
    if (identical(sty, "gtsummary")) return(length(unique(stats::na.omit(v))) <= 6)
    if (identical(sty, "finalfit")) return(dplyr::n_distinct(v) < 5)
    FALSE
}

# Helper function to get display name from mapping
.crosstableDisplayName <- function(cleaned_name, name_mapping) {
    # Guard before `[[`: name_mapping is a named character vector, where `[[` on
    # a missing key throws "subscript out of bounds" instead of returning NULL.
    if (is.null(name_mapping) || !(cleaned_name %in% names(name_mapping))) {
        return(unname(cleaned_name))
    }
    original_name <- name_mapping[[cleaned_name]]
    if (is.null(original_name) || is.na(original_name)) {
        return(unname(cleaned_name))
    }
    # unname() is load-bearing: the mapping can carry names through, and
    # jmvcore's Table$setRow() matches rowKeys with identical(), which is
    # type-strict -- c(num = "num") is NOT identical to "num", so a named
    # result makes setRow() fail with "rowKey '<name>' not found".
    return(unname(original_name))
}

# Helper function to validate variable names. janitor::clean_names() already
# de-duplicates, so the duplicate check is defensive. Names with spaces or
# punctuation round-trip correctly through the label mapping and are NOT
# reported: a warning the user cannot act on is noise.
.validateCrosstableVariableNames <- function(original_names, cleaned_names) {
    issues <- list()

    # Check for duplicate names after cleaning
    duplicated_cleaned <- duplicated(cleaned_names) | duplicated(cleaned_names, fromLast = TRUE)
    if (any(duplicated_cleaned)) {
        duplicate_originals <- original_names[duplicated_cleaned]
        duplicate_cleaned <- unique(cleaned_names[duplicated_cleaned])

        issues <- append(issues, paste0(
            "Duplicate variable names after cleaning: ",
            paste(duplicate_originals, collapse = ", "),
            " \u2192 ", paste(duplicate_cleaned, collapse = ", ")
        ))
    }

    return(list(issues = issues))
}

#' @title Cross Tables Analysis Class
#'
#' @description R6 class for generating cross tables for clinicopathological comparisons.
#' @name crosstableClass
#' @return An \code{R6} class generator object for the \code{crosstableClass} backend; used internally by the jamovi analysis wrapper and not called directly.
crosstableClass <- if (requireNamespace("jmvcore"))
    R6::R6Class(
        "crosstableClass",
        inherit = crosstableBase,
        private = list(

            # Notice collection helpers. Every error and warning is a native
            # jmvcore::Notice banner (.renderNativeNotices()); INFO methodology
            # notes go to the `notes` Preformatted item below the tables. There is
            # no HTML notice panel: the former errorNotice and dataQualityNotice
            # items were a second presentation of the same messages. ====
            .noticeList = list(),

            .addNotice = function(type, title, content) {
                duplicate <- vapply(private$.noticeList, function(notice) {
                    identical(notice$type, type) &&
                        identical(notice$title, title) &&
                        identical(notice$content, content)
                }, logical(1))
                if (any(duplicate))
                    return()

                private$.noticeList[[length(private$.noticeList) + 1]] <- list(
                    type = type,
                    title = title,
                    content = content
                )
                # Render immediately so early-return validation aborts still display the notice
                private$.renderNotices()
            },

            .renderNotices = function() {
                # Errors and warnings go to native jmvcore::Notice banners at
                # the top of results; INFO methodology notes stay in `notes`
                # below the tables so a long methodology note never pushes the
                # table off the first screen.
                is_info <- vapply(private$.noticeList, function(n) identical(n$type, "INFO"), logical(1))
                top_list <- private$.noticeList[!is_info]
                bot_list <- private$.noticeList[is_info]

                .renderNativeNotices(self, top_list)

                if (length(bot_list) == 0) {
                    self$results$notes$setContent(" ")
                    self$results$notes$setVisible(FALSE)
                } else {
                    blocks <- vapply(bot_list, function(notice) {
                        paste0(notice$title, "\n", notice$content)
                    }, character(1))
                    self$results$notes$setContent(paste(blocks, collapse = "\n\n"))
                    self$results$notes$setVisible(TRUE)
                }
            },

            .htmlSafeTableData = function(data) {
                escape <- function(value) {
                    as.character(htmltools::htmlEscape(as.character(value)))
                }

                for (i in seq_along(data)) {
                    value <- data[[i]]
                    if (is.factor(value)) {
                        levels(value) <- escape(levels(value))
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

            # .reportTableError ----
            # Route a table-builder failure to an ERROR banner instead of
            # surfacing a raw R error. The banner is plain text, so the engine's
            # message cannot inject markup.
            .reportTableError = function(e) {
                private$.addNotice("ERROR", "",
                    .fmt(.("Table generation failed: {err}"), err = conditionMessage(e)))
            },

            # .validateAnalysisAssumptions ----
            # Validate sample size, expected counts, variance equality, and missingness.
            # Kept inside the R6 class so user-facing warnings use .() for i18n.
            .validateAnalysisAssumptions = function(mydata, myvars, mygroup, name_mapping = NULL,
                                                    full_data = mydata, sty = "gtsummary",
                                                    pcat = "chisq", cont = "mean") {
                acc <- new.env(parent = emptyenv())
                acc$messages <- list()
                add <- function(type, text) acc$messages[[length(acc$messages) + 1]] <- list(type = type, text = text)
                group_sizes <- integer(0)
                sparse_pearson <- character()

                .display <- function(name) {
                    if (!is.null(name_mapping) && name %in% names(name_mapping) && !is.na(name_mapping[[name]]))
                        return(unname(name_mapping[[name]]))
                    unname(name)
                }

                # Check overall sample size
                n_total <- nrow(mydata)
                if (n_total < 20) {
                    add(if (n_total < 10) "STRONG_WARNING" else "WARNING",
                        sprintf(.("Very small sample size (n = %d). Results may be unreliable."), n_total))
                }

                # Check group sizes and variable-specific assumptions
                if (!is.null(mygroup) && mygroup %in% names(mydata)) {
                    group_sizes <- table(mydata[[mygroup]])
                    group_sizes <- group_sizes[group_sizes > 0]
                    min_group_size <- if (length(group_sizes) > 0) min(group_sizes) else 0L

                    if (length(group_sizes) > 0 && min_group_size < 5) {
                        add("STRONG_WARNING",
                            sprintf(.("Small group detected (n = %d). Consider combining categories or using exact tests."), min_group_size))
                    }

                    for (var in myvars) {
                        if (var %in% names(mydata)) {
                            if (.crosstableUsesCatTest(mydata[[var]], sty)) {
                                cont_table <- table(mydata[[var]], mydata[[mygroup]])
                                nz <- cont_table[rowSums(cont_table) > 0, colSums(cont_table) > 0, drop = FALSE]
                                if (all(dim(nz) >= 2) && any(nz == 0)) {
                                    add("WARNING", sprintf(
                                        .("Empty cells detected in %s \u00D7 %s table. Results may be unstable."),
                                        .display(var), .display(mygroup)
                                    ))
                                }

                                # Cochran's condition (Cochran, 1954): expected counts >= 5.
                                if (all(dim(nz) >= 2)) {
                                    expected <- tryCatch(
                                        suppressWarnings(stats::chisq.test(nz)$expected),
                                        error = function(e) NULL
                                    )
                                    fisher_selected <- sty %in% c("arsenal", "finalfit") && identical(pcat, "fisher")
                                    if (!is.null(expected) && all(is.finite(expected)) && any(expected < 5) && !fisher_selected) {
                                        min_exp_txt <- format(round(min(expected), 2), nsmall = 2)
                                        if (!identical(sty, "gtsummary"))
                                            sparse_pearson <- c(sparse_pearson, .display(var))
                                        if (identical(sty, "gtsummary")) {
                                            if (identical(pcat, "fisher")) {
                                                add("WARNING", sprintf(
                                                    .("Low expected counts in %s \u00D7 %s table (smallest expected count %s; Cochran, 1954). Fisher's exact test is selected, so its p-value is exact (or seeded Monte Carlo if exact workspace is exceeded); the sparse cells still make its percentages imprecise."),
                                                    .display(var), .display(mygroup), min_exp_txt
                                                ))
                                            } else {
                                                add("WARNING", sprintf(
                                                    .("Low expected counts in %s \u00D7 %s table (smallest expected count %s; Cochran, 1954). The gtsummary style switches this variable to Fisher's exact test automatically, so its p-value is exact (or seeded Monte Carlo if exact workspace is exceeded); the sparse cells still make its percentages imprecise."),
                                                    .display(var), .display(mygroup), min_exp_txt
                                                ))
                                            }
                                        } else if (sty %in% c("nejm", "lancet", "hmisc")) {
                                            add("STRONG_WARNING", sprintf(
                                                .("Low expected counts in %s \u00D7 %s table (smallest expected count %s; Cochran, 1954). The chi-square approximation is unreliable here, and the NEJM, Lancet and Hmisc styles always apply an uncorrected Pearson chi-square and never switch to an exact test, so this variable's p-value should not be relied on. Choose the gtsummary style, which switches to Fisher's exact test automatically, or arsenal or finalfit with Fisher's exact test selected."),
                                                .display(var), .display(mygroup), min_exp_txt
                                            ))
                                        } else {
                                            add("STRONG_WARNING", sprintf(
                                                .("Low expected counts in %s \u00D7 %s table (smallest expected count %s; Cochran, 1954). The chi-square approximation is unreliable here, so this variable's chi-square p-value should not be relied on. Select Fisher's exact test in Options."),
                                                .display(var), .display(mygroup), min_exp_txt
                                            ))
                                        }
                                    }
                                }
                            } else if (sty %in% c("arsenal", "finalfit") && identical(cont, "mean") &&
                                       is.numeric(mydata[[var]])) {
                                x <- mydata[[var]]
                                g <- mydata[[mygroup]]
                                ok <- is.finite(x) & !is.na(g)
                                if (any(ok)) {
                                    g_ok <- droplevels(as.factor(g[ok]))
                                    x_ok <- x[ok]
                                    g_ns <- as.numeric(table(g_ok))
                                    g_sds <- as.numeric(tapply(x_ok, g_ok, stats::sd))
                                    valid_g <- g_ns >= 2 & is.finite(g_sds)
                                    if (sum(valid_g) >= 2 && min(g_sds[valid_g]) == 0 && max(g_sds[valid_g]) > 0) {
                                        add("STRONG_WARNING", sprintf(
                                            .("Unequal group variances in %s (one group has zero variance while another varies). The %s style uses pooled-variance ANOVA when Mean (SD) is selected, which assumes equal variances and can inflate false-positive rates; consider switching to Median (Q1, Q3) (Kruskal-Wallis) or using gtsummary."),
                                            .display(var), sty
                                        ))
                                    } else if (sum(valid_g) >= 2 && min(g_sds[valid_g]) > 0) {
                                        sds_v <- g_sds[valid_g]
                                        ns_v  <- g_ns[valid_g]
                                        sd_ratio <- max(sds_v) / min(sds_v)
                                        if (sd_ratio > 2) {
                                            n_ratio <- max(ns_v) / min(ns_v)
                                            smaller_more_var <- (ns_v[which.max(sds_v)] < ns_v[which.min(sds_v)])
                                            if (n_ratio > 1.5 && smaller_more_var) {
                                                add("STRONG_WARNING", sprintf(
                                                    .("Unequal group variances in %s (SD ratio = %.1f). The %s style uses pooled-variance ANOVA when Mean (SD) is selected, which assumes equal variances and can inflate false-positive rates substantially when the smaller group has larger variance; consider switching to Median (Q1, Q3) (Kruskal-Wallis) or using gtsummary."),
                                                    .display(var), sd_ratio, sty
                                                ))
                                            } else {
                                                add("WARNING", sprintf(
                                                    .("Unequal group variances in %s (SD ratio = %.1f). The %s style uses pooled-variance ANOVA when Mean (SD) is selected, which assumes equal variances and can inflate false-positive rates; consider switching to Median (Q1, Q3) (Kruskal-Wallis) or using gtsummary."),
                                                    .display(var), sd_ratio, sty
                                                ))
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }

                # Check for excessive missing data before any missing-value exclusion
                for (var in c(myvars, mygroup)) {
                    if (var %in% names(full_data)) {
                        missing_pct <- mean(is.na(full_data[[var]])) * 100
                        if (missing_pct > 20) {
                            add("WARNING", sprintf(
                                .("High missing data in %s (%s%%). Consider imputation or sensitivity analysis."),
                                .display(var), format(round(missing_pct, 1), trim = TRUE)
                            ))
                        }
                    }
                }

                return(list(
                    messages = acc$messages,
                    sparse_pearson = sparse_pearson,
                    group_sizes = group_sizes
                ))
            },

            # .labelData ----
            # Prepare data by cleaning names and setting original labels with robust handling.
            .labelData = function() {
                mydata <- self$data
                # A genuine NA factor level has a nonmissing integer code. Normalize it
                # before missing-data checks and engines; retain literal "NA" and metadata.
                for (name in names(mydata)) {
                    if (is.factor(mydata[[name]]) && anyNA(levels(mydata[[name]])))
                        levels(mydata[[name]]) <- levels(mydata[[name]])
                }
                original_names <- names(mydata)

                # Clean variable names using janitor
                mydata <- mydata %>% janitor::clean_names()

                # Guard against R reserved words (e.g., "Repeat" -> "repeat",
                # "Function" -> "function", "In" -> "in"), which cause arsenal
                # formula parsing and finalfit joins to fail (parity with oddsratio).
                r_reserved <- c("if", "else", "repeat", "while", "function", "for",
                                "in", "next", "break", "TRUE", "FALSE", "NULL",
                                "Inf", "NaN", "NA", "NA_integer_", "NA_real_",
                                "NA_complex_", "NA_character_")
                nm_clean <- names(mydata)
                bad_res <- nm_clean %in% r_reserved
                if (any(bad_res)) {
                    nm_clean[bad_res] <- paste0(nm_clean[bad_res], "_var")
                    nm_clean <- make.unique(nm_clean, sep = "_")
                    names(mydata) <- nm_clean
                }

                cleaned_names <- names(mydata)

                # Validate variable names and report issues
                validation_results <- .validateCrosstableVariableNames(original_names, cleaned_names)

                # Report any critical issues
                if (length(validation_results$issues) > 0) {
                    jmvcore::reject(.("Variable name issues detected: {}"),
                                    code = NULL,
                                    paste(validation_results$issues, collapse = "; "))
                }

                # Mapping cleaned_name -> original_name, used to label every
                # user-facing name in the results.
                original_names_mapping <- stats::setNames(original_names, cleaned_names)

                # Apply labels to preserve original names
                mydata <- labelled::set_variable_labels(
                    .data = mydata,
                    .labels = original_names_mapping
                )

                # Retrieve all variable labels
                all_labels <- labelled::var_label(mydata)

                # Robust variable matching with error handling
                tryCatch({
                    # Match user-specified variables to cleaned names
                    user_vars <- unique(self$options$vars)
                    if (length(user_vars) > 0) {
                        matched_indices <- match(user_vars, all_labels)
                        if (any(is.na(matched_indices))) {
                            missing_vars <- user_vars[is.na(matched_indices)]
                            private$.addNotice(
                                "WARNING",
                                .("Some selected variables were left out of the table"),
                                .fmt(
                                    .("These variables could not be matched to a column in the data: {vars} - so no rows are shown for them and they are not included in any test. This usually happens when a column was renamed, removed or re-typed after it was selected. Re-select them in the Variables box, or drop them from the selection to clear this message."),
                                    vars = paste(missing_vars, collapse = ", ")
                                )
                            )
                        }
                        myvars <- names(all_labels)[matched_indices[!is.na(matched_indices)]]
                    } else {
                        myvars <- character(0)
                    }

                    # Match grouping variable
                    if (!is.null(self$options$group) && self$options$group != "") {
                        group_match <- which(all_labels == self$options$group)
                        if (length(group_match) > 0) {
                            mygroup <- names(all_labels)[group_match[1]]  # Take first match
                        } else {
                            mygroup <- character(0)
                        }
                    } else {
                        mygroup <- character(0)
                    }

                }, error = function(e) {
                    jmvcore::reject(
                        .fmt(
                            .("The selected variables could not be matched to the columns in the data, so no cross table could be built. Re-select the variables and grouping variable, or check that the data still contains those columns. Technical detail: {err}"),
                            err = conditionMessage(e)
                        ),
                        code = NULL
                    )
                })

                # If any user-specified variable could not be matched, block analysis.
                # Reported here rather than inside the tryCatch() above, whose error handler
                # would otherwise swallow the message and replace it with a generic one.
                if (length(mygroup) == 0) {
                    jmvcore::reject(
                        .fmt(
                            .("The grouping variable '{group}' could not be matched to a column in the data, so there are no groups to compare across and no table can be built. This usually happens when the column was renamed, removed or re-typed after it was selected. Re-select the grouping variable in the Group box."),
                            group = self$options$group
                        ),
                        code = NULL
                    )
                }
                if (length(myvars) == 0) {
                    jmvcore::reject(
                        .("None of the selected variables could be matched to a column in the data, so the table would have no rows. This usually happens when the columns were renamed or removed after they were selected. Re-select the variables in the Variables box.")
                    )
                }

                return(list(
                    "mydata" = mydata,
                    "myvars" = myvars,
                    "mygroup" = mygroup,
                    "original_names_mapping" = original_names_mapping
                ))
            },


            # .showTestInformation ----
            .showTestInformation = function(method_type = "FDR") {
                # Generate method-specific test information (complete sentences wrapped in .() for i18n)
                if (method_type == "FWER") {
                    test_info <- paste0(
                        "<div style='background-color: rgba(33, 149, 236, 0.1); padding: 15px; margin: 10px 0; border-radius: 5px; border-left: 4px solid #2196F3; color: inherit;'>",
                        "<h4 style='margin-top: 0; color: #1976D2;'>", .("Adjusted P-values and FWER Control"), "</h4>",
                        "<p><strong>", .("What are Adjusted P-values?"), "</strong><br>",
                        .("Adjusted p-values control the Family-Wise Error Rate (FWER) - the probability of making at least one false positive across all tests in the table."), "</p>",
                        "<p><strong>", .("Why use FWER control?"), "</strong><br>",
                        .("When comparing multiple variables across groups, the chance of finding at least one false positive increases. FWER methods (Bonferroni/Holm) provide strong control - ensuring the probability of ANY false positive stays below \u03B1 (typically 0.05)."), "</p>",
                        "<p><strong>", .("Conventional Thresholds (context-dependent, not universal rules):"), "</strong></p>",
                        "<ul>",
                        "<li>", .("Adjusted p < 0.05: Meets the conventional \u03B1 = 0.05 FWER threshold (Bonferroni; Holm, 1979)."), "</li>",
                        "<li>", .("Adjusted p \u2265 0.05: Does not reach the \u03B1 = 0.05 threshold after FWER correction."), "</li>",
                        "<li>", .("Note: Adjusted p-values are greater than or equal to raw p-values (capped at 1)."), "</li>",
                        "</ul>",
                        "<p><strong>", .("When to use FWER control:"), "</strong></p>",
                        "<ul>",
                        "<li>", .("Confirmatory studies where even one false positive is unacceptable."), "</li>",
                        "<li>", .("Clinical trials with regulatory requirements."), "</li>",
                        "<li>", .("When you have strong prior hypotheses to test."), "</li>",
                        "</ul>",
                        "<p><em>", .("FWER methods are conservative - you may miss true effects to avoid false positives. Consider FDR methods (BH/BY) for exploratory research."), "</em></p>",
                        "</div>"
                    )
                } else {
                    test_info <- paste0(
                        "<div style='background-color: rgba(33, 149, 236, 0.1); padding: 15px; margin: 10px 0; border-radius: 5px; border-left: 4px solid #2196F3; color: inherit;'>",
                        "<h4 style='margin-top: 0; color: #1976D2;'>", .("Q-values and FDR Control"), "</h4>",
                        "<p><strong>", .("What are Q-values?"), "</strong><br>",
                        .("Q-values represent the False Discovery Rate (FDR) - the expected proportion of false positives among discoveries when testing multiple variables simultaneously."), "</p>",
                        "<p><strong>", .("Why use FDR control?"), "</strong><br>",
                        .("When comparing multiple variables across groups (as in this cross-table), the chance of false positives increases. Q-values (FDR control) limit the expected false discovery proportion, which is less conservative than FWER control (Bonferroni/Holm) that controls for ANY false positive."), "</p>",
                        "<p><strong>", .("Conventional Screening Thresholds (exploratory conventions, not universal rules; Benjamini & Hochberg, 1995; Benjamini & Yekutieli, 2001):"), "</strong></p>",
                        "<ul>",
                        "<li>", .("Q < 0.05: Stricter convention - under the method's assumptions, the expected false-discovery proportion is at most 5% over repeated samples."), "</li>",
                        "<li>", .("Q < 0.10: Common exploratory convention - target FDR at most 10% over repeated samples."), "</li>",
                        "<li>", .("Q < 0.20: Permissive screening convention - target FDR at most 20% over repeated samples in hypothesis-generating studies."), "</li>",
                        "</ul>",
                        "<p><strong>", .("When to use FDR control:"), "</strong></p>",
                        "<ul>",
                        "<li>", .("Exploratory analyses with many comparisons."), "</li>",
                        "<li>", .("Genomic/proteomic studies with thousands of tests."), "</li>",
                        "<li>", .("Hypothesis-generating research where you can tolerate some false positives."), "</li>",
                        "</ul>",
                        "<p><em>", .("FDR and FWER control different error criteria. Neither guarantees a particular false-positive proportion in this table; BY can be more conservative than Bonferroni or Holm."), "</em></p>",
                        "</div>"
                    )
                }

                self$results$testInformation$setContent(test_info)
            },

            # .init ----
            .init = function() {
                # The SMD table carries one row per selected variable, which is
                # fully determined by the options. Build that structure here so the
                # table does not appear empty and then restructure on every run;
                # .populateSMD() fills the computed cells with setRow().
                # Row keys are the ORIGINAL variable names, which is what
                # .crosstableDisplayName() resolves the cleaned names back to.
                tab <- self$results$smdTable
                tab$deleteRows()
                if (isTRUE(self$options$showSMD)) {
                    for (v in unique(self$options$vars)) {
                        key <- unname(as.character(v))
                        tab$addRow(rowKey = key, values = list(variable = private$.cellText(key)))
                    }
                }
                private$.initFinalfitColumns()
            },

            # A user's level label reaches a table cell or column title as HTML:
            # break a "<" that would open a tag instead of escaping it.
            .cellText = function(x) gsub("<(?=[A-Za-z/!?])", "< ", as.character(x), perl = TRUE),

            # The finalfit table has one column per level of the grouping variable,
            # between the two label columns and Total. The levels are known from the
            # data header, so the columns are laid down here and the table does not
            # restructure when the run finishes. .fillFinalfitTable() hides the column
            # of a level that has no rows left (empty group levels are dropped in .run()).
            .initFinalfitColumns = function() {
                group <- self$options$group
                if (is.null(group) || !identical(self$options$sty, "finalfit") ||
                    !group %in% names(self$data))
                    return()
                private$.finalfitGroupColumns(levels(self$data[[group]]))
            },

            # Returns the column name of each level, adding the columns that are missing.
            .finalfitGroupColumns = function(level_names) {
                table <- self$results$finalfitTable
                titles <- private$.cellText(level_names)
                is_group <- grepl("^g[0-9]+$", names(table$columns))
                existing <- vapply(table$columns[is_group], function(col) col$title, character(1))
                out <- character(length(titles))
                for (i in seq_along(titles)) {
                    free <- setdiff(names(existing)[existing == titles[i]], out)
                    if (length(free) > 0) {
                        out[i] <- free[1]
                    } else {
                        out[i] <- paste0("g", length(existing) + 1L)
                        table$addColumn(name = out[i], index = 2L + length(existing) + 1L,
                                        title = titles[i], type = "text",
                                        superTitle = private$.cellText(self$options$group))
                        existing[out[i]] <- titles[i]
                    }
                }
                out
            },

            # Use finalfit for the descriptive grid. The table and the copied
            # summary share one full-precision test result per variable.
            .fillFinalfitTable = function(df, pvalues, mydata, myvars, mygroup) {
                table <- self$results$finalfitTable
                .deleteTableRows(table)
                level_idx <- setdiff(seq_len(ncol(df)), c(1L, 2L, ncol(df)))
                groups <- names(df)[level_idx]
                group_cols <- private$.finalfitGroupColumns(groups)
                for (name in grep("^g[0-9]+$", names(table$columns), value = TRUE))
                    table$getColumn(name)$setVisible(name %in% group_cols)

                # Each variable starts on its labelled row after Total N (%).
                var_rows <- setdiff(which(nzchar(df[[1]])), 1L)
                if (length(var_rows) != length(myvars))
                    jmvcore::reject(.("Could not align test results with the variable labels in the table."))
                valid_label <- .("{estimate} (n = {n})")
                cat_missing_notes <- character(0)
                for (i in seq_len(nrow(df))) {
                    values <- list(label = private$.cellText(df[[1]][i]),
                                   levels = private$.cellText(df[[2]][i]),
                                   total = df[[ncol(df)]][i], p = "")
                    for (j in seq_along(level_idx))
                        values[[group_cols[j]]] <- df[[level_idx[j]]][i]
                    k <- match(i, var_rows)
                    if (!is.na(k)) {
                        p <- pvalues$p[k]
                        if (is.finite(p)) values$p <- p
                        valid <- !is.na(mydata[[myvars[k]]])
                        if (!all(valid)) {
                            g <- as.character(mydata[[mygroup]])
                            if (!.crosstableUsesCatTest(mydata[[myvars[k]]], "finalfit")) {
                                values$total <- .fmt(valid_label, estimate = values$total, n = sum(valid))
                                for (j in seq_along(groups)) {
                                    col <- group_cols[j]
                                    values[[col]] <- .fmt(valid_label, estimate = values[[col]],
                                                          n = sum(valid & g == groups[j]))
                                }
                            } else {
                                grp_n <- vapply(groups, function(glv) sum(valid & g == glv), integer(1))
                                var_lbl <- attr(mydata[[myvars[k]]], "label", exact = TRUE)
                                if (is.null(var_lbl) || !nzchar(var_lbl)) var_lbl <- myvars[k]
                                var_lbl <- .rocLabel(var_lbl, note = TRUE)
                                grp_parts <- paste(paste0(.rocLabel(groups, note = TRUE), ": ", grp_n), collapse = ", ")
                                cat_missing_notes <- c(cat_missing_notes, .fmt(
                                    .("{var} (n = {total} non-missing; {groups})"),
                                    var = var_lbl, total = sum(valid), groups = grp_parts
                                ))
                            }
                        }
                    }
                    table$addRow(rowKey = i, values = values)
                    if (!is.na(k) && !is.finite(pvalues$p[k]))
                        table$addFootnote(rowKey = i, col = "p",
                            .("The requested test could not be computed for this variable."))
                }
                if (length(cat_missing_notes) > 0L) {
                    table$setNote("missing_n", .fmt(
                        .("Categorical percentages use non-missing observations: {details}."),
                        details = paste(cat_missing_notes, collapse = "; ")
                    ), init = FALSE)
                } else {
                    table$setNote("missing_n", NULL)
                }
            },

            .clearComputedResults = function(clear_method_note = TRUE) {
                for (name in c("tablestyle1", "tablestyle3", "tablestyle4",
                               "summary", "qvalueExplanation", "testInformation"))
                    self$results$get(name)$setContent(" ")
                .deleteTableRows(self$results$finalfitTable)
                self$results$finalfitTable$setNote("missing_n", NULL)
                # A partial selection or failed engine must not show empty table headings.
                for (name in c("tablestyle1", "tablestyle3", "tablestyle4",
                               "summary", "finalfitTable", "smdTable"))
                    self$results$get(name)$setVisible(FALSE)
                if (clear_method_note) {
                    self$results$todo2$setContent(" ")
                    self$results$todo2$setVisible(FALSE)
                }
                self$results$qvalueExplanation$setVisible(FALSE)
                self$results$testInformation$setVisible(FALSE)
                tab <- self$results$smdTable
                for (key in unique(self$options$vars)) {
                    if (isTRUE(self$options$showSMD))
                        tab$setRow(rowKey = unname(as.character(key)), values = list(
                            vtype = NULL, smd = NULL, absSMD = NULL, balance = NULL))
                }
                tab$setNote("smd", NULL)
            },

            # Restored options can bypass their UI types before syntax is serialized.
            .sourcifyOption = function(option) {
                if (!option$name %in% names(formals(crosstable))) return("")
                value <- option$value
                if (is.list(value)) return("")
                if (is.character(value)) {
                    if (length(value) != 1L || is.na(value)) return("")
                    val <- unname(value)
                    if (identical(val, option$default)) return("")
                    return(paste0(option$name, " = ", encodeString(val, quote = '"')))
                }
                super$.sourcifyOption(option)
            },

            # .run ----
            .run = function() {
                # Reset notices so the same message is not appended once per run cycle
                private$.noticeList <- list()
                private$.renderNotices()

                sty <- self$options$sty
                if (!is.character(sty) || length(sty) != 1L ||
                    !(sty %in% c("arsenal", "finalfit", "gtsummary", "nejm", "lancet", "hmisc")))
                    jmvcore::reject(.("Invalid table style selected."))
                if (!is.character(self$options$cont) || length(self$options$cont) != 1L ||
                    !(self$options$cont %in% c("mean", "median")))
                    jmvcore::reject(.("Invalid continuous summary option selected."))
                if (!is.character(self$options$pcat) || length(self$options$pcat) != 1L ||
                    !(self$options$pcat %in% c("chisq", "fisher")))
                    jmvcore::reject(.("Invalid categorical test option selected."))
                if (!is.character(self$options$p_adjust) || length(self$options$p_adjust) != 1L ||
                    !(self$options$p_adjust %in% c("none", "bonferroni", "holm", "BH", "BY")))
                    jmvcore::reject(.("Invalid p-value adjustment method selected."))
                # If required options are missing, show a welcome message with instructions.
                if (length(self$options$vars) == 0 || length(self$options$group) == 0) {
                    private$.clearComputedResults()
                    self$results$subtitle$setContent(" ")
                    # Reserve the welcome-only state for an untouched analysis.
                    if (length(self$options$vars) || length(self$options$group)) {
                        prompt <- if (length(self$options$vars))
                            .("Select a Grouping Variable to compare the selected variables.")
                        else .("Add at least one variable to Dependent Variables.")
                        .renderNativeNotices(self, list(list(type = "INFO", content = prompt)))
                    }
                    todo <- paste0(
                        "<div style='background-color: rgba(138, 155, 172, 0.06); padding: 20px; margin: 15px 0; border-radius: 8px; border-left: 5px solid #007bff; color: inherit;'>",
                        "<h3 style='margin-top: 0; color: #007bff;'>", .("Welcome to Cross Table Analysis"), "</h3>",
                        "<p>", .("Purpose: Compare distributions of clinical variables across groups with automatic test selection."), "</p>",
                        "<h4 style='margin-top: 15px;'>", .("Quick Start:"), "</h4>",
                        "<ol style='margin-left: 20px;'>",
                        "<li>", .("Select dependent variables (rows) - continuous or categorical measures."), "</li>",
                        "<li>", .("Select grouping variable (columns) - treatment groups, disease stages, etc."), "</li>",
                        "<li>", .("Choose table style from Options (gtsummary by default; NEJM, Lancet, finalfit, arsenal and Hmisc are also available)."), "</li>",
                        "</ol>",
                        "<h4 style='margin-top: 15px;'>", .("Test Selection:"), "</h4>",
                        "<ul style='margin-left: 20px;'>",
                        "<li>", .("Categorical variables: Chi-square or Fisher's exact test, as chosen in Options (the gtsummary style switches to Fisher automatically when an expected cell count is below 5)."), "</li>",
                        "<li>", .("Continuous variables: ANOVA or Kruskal-Wallis, depending on the style and on whether means or medians are displayed; the gtsummary style always uses a rank-based test."), "</li>",
                        "<li>", .("Multiple testing correction: Benjamini-Hochberg (FDR) recommended for exploratory analysis."), "</li>",
                        "</ul>",
                        "<h4 style='margin-top: 15px;'>", .("Table Styles Available:"), "</h4>",
                        "<ul style='margin-left: 20px;'>",
                        "<li>", .("gtsummary: Modern, publication-ready with optional adjusted p-values / q-values (recommended)."), "</li>",
                        "<li>", .("NEJM / Lancet: Journal-specific formatting."), "</li>",
                        "<li>", .("finalfit: Clinical research standard."), "</li>",
                        "<li>", .("arsenal: Comprehensive tables with many options."), "</li>",
                        "</ul>",
                        "<p style='margin-top: 15px;'><em>", .("Tip: Use gtsummary style and enable P-value adjustment under Advanced to add FWER-adjusted p-values or FDR q-values."), "</em></p>",
                        "</div>"
                    )
                    self$results$todo$setContent(todo)
                    self$results$todo$setVisible(TRUE)
                    return()
                } else {
                    # Hide welcome message when analysis is running
                    self$results$todo$setContent(" ")
                    self$results$todo$setVisible(FALSE)
                }

                # Set subtitle with grouping variable
                group_display <- if (!is.null(self$options$group) && self$options$group != "") {
                    self$options$group
                } else {
                    .("No group selected")
                }
                # `subtitle` is a Preformatted item, which renders its content
                # literally - it is not an HTML sink, so escaping here would print
                # "Ki-67 &gt;20%" instead of the column name the user chose.
                self$results$subtitle$setContent(.fmt(.("Cross Table Analysis - Grouped by {group}"), group = group_display))

                # Provide additional information when using 'finalfit' style.
                if (sty == "finalfit") {
                    # p_cont_para is hard-coded to "aov" in the summary_factorlist()
                    # call below, so Welch's t-test is never run. Verified against
                    # finalfit 1.1.0 on two groups of n = 30 with SD 1 vs SD 4:
                    # finalfit p = 0.581 = aov = pooled t-test; Welch = 0.583.
                    # library-audit 2026-09-16 ClinicoPathDescriptives [LOW]: one sentence block with no layout in
                    #   the msgid; the <br> and line breaks were translated along with the text.
                    todo2 <- paste0("<br>", .("<b>finalfit</b> style compares continuous variables with <em>aov</em> (one-way analysis of variance) when Mean (SD) is displayed. For two groups this is the pooled-variance t-test, so it assumes equal variances in the groups; that assumption is not checked here. When Median (IQR) is displayed, Kruskal-Wallis is used instead (equivalent to the Mann-Whitney U / Wilcoxon rank sum test in two-group settings). Categorical variables use the chi-square or Fisher's exact test selected in Options, and numeric variables with fewer than 5 distinct values, counting missing as one of them, are summarized as categories rather than as measurements. See full documentation <a href='https://finalfit.org/reference/summary_factorlist.html'>here</a>."))
                    self$results$todo2$setVisible(TRUE)
                } else {
                    todo2 <- " "
                    self$results$todo2$setVisible(FALSE)
                }
                self$results$todo2$setContent(todo2)

                # Check if data has complete rows.
                if (nrow(self$data) == 0) {
                    private$.clearComputedResults()
                    private$.addNotice("ERROR", "",
                        .('Dataset contains no complete rows. Please check your data and filters.'))
                    return()
                }

                # Performance safeguards for large datasets
                n_rows <- nrow(self$data)
                n_vars <- length(self$options$vars)
                # na.omit(): unique() keeps NA as a value, which would inflate the
                # level count reported back to the user in the notice below and trip
                # the combination threshold one selection early.
                n_group_levels <- length(unique(stats::na.omit(self$data[[self$options$group]])))
                n_combinations <- n_vars * n_group_levels

                if (n_rows > 50000) {
                    private$.addNotice(
                        "INFO",
                        .("Large dataset - the table may take a while to appear"),
                        sprintf(
                            .("The data has %s rows, well above the 50,000-row point where building this table starts to feel slow. Nothing is wrong with the results - every row is used - but the table can take a while to appear and is rebuilt each time you change an option. If you are still exploring, apply a row filter while you settle on the options and remove it for the final table."),
                            base::format(n_rows, big.mark = ",", scientific = FALSE, trim = TRUE)
                        )
                    )
                }

                if (n_combinations > 100) {
                    private$.addNotice(
                        "INFO",
                        .("Many variable-by-group combinations"),
                        sprintf(
                            .("This selection produces %d variable-by-group combinations (%d variables x %d group levels). Each variable adds rows and one more significance test, so the table becomes long to read and the multiple-testing correction gets more conservative - genuine differences are harder to detect. Consider splitting the variables over two or three separate Cross Table analyses, or grouping rare levels of the grouping variable together."),
                            n_combinations, n_vars, n_group_levels
                        )
                    )
                }

                # Read and label data with robust variable name handling.
                cleaneddata <- private$.labelData()
                mydata <- cleaneddata$mydata
                myvars <- cleaneddata$myvars
                mygroup <- cleaneddata$mygroup
                original_names_mapping <- cleaneddata$original_names_mapping

                # Warn explicitly if jamovi dataset weights are attached: crosstable
                # runs unweighted per row (weightsSupport: none) so fractional IPTW or
                # survey weights are never silently rounded or row-duplicated.
                if (!is.null(attr(self$data, "jmv-weights", exact = TRUE))) {
                    private$.addNotice(
                        "WARNING",
                        .("Dataset weights are not applied"),
                        .("This analysis runs unweighted per row (weightsSupport: none); active dataset weights are ignored rather than rounded or row-duplicated. Weighted or propensity-weighted cohorts require dedicated survey/weighted estimators.")
                    )
                }

                # Refuse when the grouping variable is also selected in dependent variables.
                if (mygroup %in% myvars) {
                    private$.clearComputedResults()
                    group_label <- .crosstableDisplayName(mygroup, original_names_mapping)
                    private$.addNotice(
                        "ERROR",
                        .("Grouping variable also selected as a dependent variable"),
                        sprintf(
                            .("The grouping variable '%s' is also included in Dependent variables, so it cannot be compared against itself. Remove '%s' from Dependent variables or choose a different Grouping variable."),
                            group_label, group_label
                        )
                    )
                    return()
                }

                # Build formula using escaped variable names for safety.
                escaped_myvars <- .crosstableEscapeVariableNames(myvars)
                escaped_mygroup <- .crosstableEscapeVariableNames(mygroup)
                formula <- jmvcore::constructFormula(terms = escaped_myvars, dep = escaped_mygroup)
                formula <- jmvcore::asFormula(formula)

                # Exclude missing data if requested, and say how much went. A
                # Table One that silently drops a quarter of the cohort is not
                # something a clinician can report; the pre-exclusion data is kept
                # so the missing-percentage check below still sees what was there.
                # When excl = TRUE, drop variables that are completely missing
                # (within non-missing group rows) BEFORE listwise deletion so one
                # empty column does not wipe out the entire cohort.
                data_before_exclusion <- mydata
                n_dropped <- 0L
                n_missing_group <- 0L
                all_missing_pre <- character(0)
                if (self$options$excl) {
                    non_na_grp <- !is.na(mydata[[mygroup]])
                    n_distinct_pre <- vapply(myvars, function(v) {
                        length(unique(stats::na.omit(mydata[[v]][non_na_grp])))
                    }, integer(1))
                    all_missing_pre <- myvars[n_distinct_pre == 0L]
                    if (length(all_missing_pre) > 0L) {
                        private$.addNotice(
                            "WARNING",
                            .("Variables with no values were left out"),
                            sprintf(
                                .("These variables have no non-missing values among the rows being analyzed, so nothing can be tabulated for them and they were left out of the table: %s."),
                                paste(vapply(all_missing_pre, function(v) .crosstableDisplayName(v, original_names_mapping), character(1)), collapse = ", ")
                            )
                        )
                        myvars <- setdiff(myvars, all_missing_pre)
                        if (length(myvars) == 0L) {
                            private$.clearComputedResults()
                            private$.addNotice(
                                "ERROR",
                                .("Nothing left to tabulate"),
                                .("Every selected variable was left out for the reasons above, so there is no table to build. Select at least one variable that has values in the rows being analyzed.")
                            )
                            return()
                        }
                        mydata <- mydata[, c(myvars, mygroup), drop = FALSE]
                        for (nm in names(mydata)) {
                            lbl <- attr(data_before_exclusion[[nm]], "label", exact = TRUE)
                            if (!is.null(lbl)) attr(mydata[[nm]], "label") <- lbl
                        }
                        formula <- jmvcore::asFormula(jmvcore::constructFormula(
                            terms = .crosstableEscapeVariableNames(myvars),
                            dep = .crosstableEscapeVariableNames(mygroup)))
                    }
                    mydata <- jmvcore::naOmit(mydata)
                    n_dropped <- nrow(data_before_exclusion) - nrow(mydata)
                    if (n_dropped > 0) {
                        pct_dropped <- 100 * n_dropped / nrow(data_before_exclusion)
                        private$.addNotice(
                            if (pct_dropped > 20) "WARNING" else "INFO",
                            .("Rows excluded for missing values"),
                            sprintf(
                                .("Missing-value exclusion removed %d of %d rows (%s%%) that had a missing value in at least one of the selected variables. Every statistic below is computed on the remaining %d rows."),
                                n_dropped, nrow(data_before_exclusion),
                                format(round(pct_dropped, 1), nsmall = 1), nrow(mydata)
                            )
                        )
                    }
                } else if (anyNA(mydata[[mygroup]])) {
                    # Even without listwise exclusion, rows missing the grouping
                    # variable cannot belong to any group column or test. Drop them
                    # here so tangram's N column, summary N, and small-sample guards
                    # agree with gtsummary, arsenal, and finalfit.
                    n_missing_group <- sum(is.na(mydata[[mygroup]]))
                    pct_mg <- 100 * n_missing_group / nrow(data_before_exclusion)
                    mydata <- mydata[!is.na(mydata[[mygroup]]), , drop = FALSE]
                    for (nm in names(mydata)) {
                        lbl <- attr(data_before_exclusion[[nm]], "label", exact = TRUE)
                        if (!is.null(lbl)) attr(mydata[[nm]], "label") <- lbl
                    }
                    private$.addNotice(
                        if (pct_mg > 20) "WARNING" else "INFO",
                        .("Rows excluded for missing grouping variable"),
                        sprintf(
                            .("%d of %d rows (%s%%) had a missing value in '%s' and were excluded from all group columns and hypothesis tests. Every statistic below is computed on the remaining %d rows."),
                            n_missing_group, nrow(data_before_exclusion),
                            format(round(pct_mg, 1), nsmall = 1),
                            .crosstableDisplayName(mygroup, original_names_mapping),
                            nrow(mydata)
                        )
                    )
                }
                
                # Empty levels of the grouping variable would appear as an all-zero
                # column in gtsummary, finalfit and the tangram layouts, and a
                # chi-square on such a table is NaN. Drop them here. Row variables
                # keep their empty levels: a "Grade 4: 0 (0%)" row is legitimate
                # Table One content.
                if (is.factor(mydata[[mygroup]])) {
                    # droplevels() returns a fresh factor and silently discards
                    # the variable label set in .labelData(); without it finalfit
                    # prints the cleaned column name as its dependent label.
                    group_label_attr <- attr(mydata[[mygroup]], "label", exact = TRUE)
                    mydata[[mygroup]] <- droplevels(mydata[[mygroup]])
                    attr(mydata[[mygroup]], "label") <- group_label_attr
                }

                # Variables no engine can tabulate. An all-missing column makes
                # arsenal and finalfit fail with an internal contrasts/dplyr error;
                # a single-valued or single-arm column makes finalfit fail the same
                # way while the other engines show it without a p-value. Say so, and
                # leave them out of the engines that cannot take them, instead of
                # surfacing the engine's error as the whole table.
                n_distinct <- vapply(myvars, function(v) length(unique(stats::na.omit(mydata[[v]]))), integer(1))
                n_groups_present <- vapply(myvars, function(v) {
                    ok <- !is.na(mydata[[v]]) & !is.na(mydata[[mygroup]])
                    length(unique(mydata[[mygroup]][ok]))
                }, integer(1))
                all_missing <- myvars[n_distinct == 0]
                constant <- myvars[n_distinct == 1]
                n_total_groups <- length(unique(stats::na.omit(mydata[[mygroup]])))
                one_arm_only <- if (n_total_groups >= 2) myvars[n_distinct > 1 & n_groups_present < 2] else character(0)
                smd_vars <- myvars
                dropped_vars <- all_missing
                if (identical(sty, "finalfit")) dropped_vars <- unique(c(dropped_vars, constant, one_arm_only))
                if (length(all_missing) > 0) {
                    private$.addNotice(
                        "WARNING",
                        .("Variables with no values were left out"),
                        sprintf(
                            .("These variables have no non-missing values among the rows being analyzed, so nothing can be tabulated for them and they were left out of the table: %s."),
                            paste(vapply(all_missing, function(v) .crosstableDisplayName(v, original_names_mapping), character(1)), collapse = ", ")
                        )
                    )
                }
                if (length(constant) > 0) {
                    constant_labels <- paste(vapply(constant, function(v) .crosstableDisplayName(v, original_names_mapping), character(1)), collapse = ", ")
                    private$.addNotice(
                        "WARNING",
                        .("Single-valued variables cannot be compared"),
                        if (identical(sty, "finalfit"))
                            sprintf(.("These variables take a single value in the rows being analyzed, so no comparison between the groups is possible for them: %s. The finalfit style cannot build a table that contains them, so they were left out; choose another style to see their row."), constant_labels)
                        else
                            sprintf(.("These variables take a single value in the rows being analyzed, so no comparison between the groups is possible for them and their p-value is blank: %s."), constant_labels)
                    )
                }
                if (length(one_arm_only) > 0) {
                    one_arm_labels <- paste(vapply(one_arm_only, function(v) .crosstableDisplayName(v, original_names_mapping), character(1)), collapse = ", ")
                    private$.addNotice(
                        "WARNING",
                        .("Variables present in only one group cannot be compared"),
                        if (identical(sty, "finalfit"))
                            sprintf(.("These variables have non-missing values in only one group, so no between-group test can be computed: %s. The finalfit style cannot build a table that contains them, so they were left out; choose another style to see their summaries."), one_arm_labels)
                        else
                            sprintf(.("These variables have non-missing values in only one group, so no between-group test can be computed and their p-value is blank: %s."), one_arm_labels)
                    )
                }
                if (length(dropped_vars) > 0) {
                    myvars <- setdiff(myvars, dropped_vars)
                    if (length(myvars) == 0) {
                        private$.clearComputedResults()
                        private$.addNotice(
                            "ERROR",
                            .("Nothing left to tabulate"),
                            .("Every selected variable was left out for the reasons above, so there is no table to build. Select at least one variable that has values in the rows being analyzed.")
                        )
                        return()
                    }
                    formula <- jmvcore::asFormula(jmvcore::constructFormula(
                        terms = .crosstableEscapeVariableNames(myvars),
                        dep = .crosstableEscapeVariableNames(mygroup)))
                }

                # Validate analysis assumptions and data quality. The validator
                # returns typed messages; severity is carried as data, not parsed
                # back out of the wording.
                validation_results <- private$.validateAnalysisAssumptions(
                    mydata,
                    myvars,
                    mygroup,
                    name_mapping = original_names_mapping,
                    full_data = data_before_exclusion,
                    sty = sty,
                    pcat = self$options$pcat,
                    cont = self$options$cont
                )
                # Each data-quality message is one banner of its own severity.
                for (m in validation_results$messages)
                    private$.addNotice(m$type, "", m$text)

                # A grouping variable with fewer than two non-empty levels produces
                # a table with no p-values at all; arsenal and tangram both return
                # successfully after only a bare R warning, so without this the user
                # sees a complete-looking table containing no comparison.
                group_sizes <- validation_results$group_sizes
                if (length(group_sizes) < 2) {
                    private$.clearComputedResults()
                    group_label <- .crosstableDisplayName(mygroup, original_names_mapping)
                    present <- if (length(group_sizes) == 1)
                        sprintf(
                            .("Only the level '%s' is left, holding all %d rows."),
                            names(group_sizes)[1], as.integer(group_sizes)[1]
                        )
                    else
                        .("No level of it has any rows left.")
                    private$.addNotice(
                        "ERROR",
                        .("Only one group - nothing to compare"),
                        sprintf(
                            .("The grouping variable '%s' has fewer than two groups among the rows being analyzed, so there is nothing to compare across and no significance test can be computed. %s Rows dropped by a row filter or by the missing-value setting are not counted here. Widen or remove the row filter, switch off missing-value exclusion, or choose a grouping variable that has at least two levels present in the data."),
                            group_label, present
                        )
                    )
                    return()
                }

                # Emit style-specific methodology INFO notes (coded categories,
                # skewness, Hyndman-Fan quantile type, 2x2 Yates correction).
                private$.emitStyleNotes(mydata, myvars, mygroup, original_names_mapping, sty)

                # Generate table based on selected style. Each engine lives in its
                # own method and returns the rendered HTML plus the per-variable
                # p-values it displayed, or NULL after reporting its error. The
                # finalfit engine fills its native Table itself and returns no HTML.
                private$.clearComputedResults(clear_method_note = FALSE)
                built <- switch(sty,
                    arsenal   = private$.tableArsenal(mydata, myvars, mygroup, original_names_mapping),
                    finalfit  = private$.tableFinalfit(mydata, myvars, mygroup, original_names_mapping),
                    gtsummary = private$.tableGtsummary(mydata, myvars, mygroup, original_names_mapping),
                    private$.tableTangram(mydata, formula, myvars, mygroup, original_names_mapping)
                )
                if (is.null(built)) return()
                if (!identical(sty, "finalfit")) {
                    table_item <- switch(sty, arsenal = "tablestyle1",
                                         gtsummary = "tablestyle3", "tablestyle4")
                    self$results$get(table_item)$setContent(built$html)
                    self$results$get(table_item)$setVisible(TRUE)
                } else {
                    self$results$finalfitTable$setVisible(TRUE)
                }

                # Completion note (INFO, rendered below the tables with the other notes)
                n_vars <- length(myvars)
                group_display <- self$options$group
                style_display <- switch(self$options$sty,
                    "arsenal" = "arsenal",
                    "finalfit" = "finalfit",
                    "gtsummary" = "gtsummary",
                    "nejm" = "NEJM",
                    "lancet" = "Lancet",
                    "hmisc" = "Hmisc",
                    self$options$sty
                )

                private$.checkIgnoredOptions(style_display)

                private$.addNotice(
                    "INFO",
                    .("Analysis completed"),
                    sprintf(
                        .("%d variable(s) compared across the levels of %s using the %s style. All hypothesis tests and SMDs are unweighted and assume independent observations (one row per subject); clustered pathology data such as multiple biopsy cores, blocks, or slides per patient require patient-level aggregation or clustered/mixed-effects models."),
                        n_vars, group_display, style_display
                    )
                )

                self$results$smdTable$setVisible(isTRUE(self$options$showSMD))
                self$results$summary$setVisible(isTRUE(self$options$showSummary))
                # Standardized mean differences (balance diagnostic, style-independent)
                if (isTRUE(self$options$showSMD))
                    private$.populateSMD(
                        data = mydata,
                        vars = smd_vars,
                        group = mygroup,
                        name_mapping = original_names_mapping
                    )

                # Copy-ready plain-language summary
                if (isTRUE(self$options$showSummary)) {
                    self$results$summary$setContent(private$.summarySentence(
                        mydata, myvars, mygroup, original_names_mapping,
                        group_sizes = validation_results$group_sizes,
                        sparse_pearson = validation_results$sparse_pearson,
                        n_dropped = n_dropped,
                        n_missing_group = n_missing_group,
                        style_display = style_display,
                        pvalues = built$pvalues,
                        method_note = built$method_note
                    ))
                }

            },

            # ----------------------------------------------------------------
            # Style-specific methodology notes and ignored-options guard
            # ----------------------------------------------------------------
            .emitStyleNotes = function(mydata, myvars, mygroup, original_names_mapping, sty) {
                # Numeric columns that look like coded categories
                numeric_as_cat <- myvars[vapply(
                    mydata[myvars],
                    function(v) is.numeric(v) && .crosstableIsCategorical(v),
                    logical(1)
                )]
                if (length(numeric_as_cat) > 0) {
                    numeric_as_cat_labels <- vapply(
                        numeric_as_cat,
                        function(v) .crosstableDisplayName(v, original_names_mapping),
                        character(1)
                    )
                    private$.addNotice(
                        "INFO",
                        .("Numeric variables that look like coded categories"),
                        sprintf(
                            .("These variables are stored as numbers but take 6 or fewer distinct values, so they are most likely encoded categories such as grade 1, 2, 3 rather than measurements: %s. The table styles do not agree on how to handle them: gtsummary summarizes them as counts and percentages and tests them with a chi-square or Fisher's exact test, finalfit does the same only when the column has fewer than 5 distinct values counting missing as one of them, so a four-value score with any missing data is treated as continuous there, and arsenal, NEJM, Lancet and Hmisc treat any numeric column as continuous and test the codes with ANOVA or Kruskal-Wallis. The p-value for these variables can therefore change when you switch style, with nothing else changed. To get the same handling in every style, set their measure type to Nominal or Ordinal in the data; leave them Continuous if they really are measurements."),
                            paste(numeric_as_cat_labels, collapse = ", ")
                        )
                    )
                }

                # Skewness > 1 warning when Mean (SD) is shown (Bulmer, 1979)
                if (identical(self$options$cont, "mean") && sty %in% c("arsenal", "finalfit", "gtsummary")) {
                    skewed <- myvars[vapply(myvars, function(v) {
                        x <- mydata[[v]]
                        if (!is.numeric(x) || .crosstableUsesCatTest(x, sty)) return(FALSE)
                        x <- x[is.finite(x)]
                        if (length(x) < 10) return(FALSE)
                        mx <- mean(x)
                        m2 <- mean((x - mx)^2)
                        m3 <- mean((x - mx)^3)
                        is.finite(m2) && m2 > 0 && abs(m3 / (m2^(3 / 2))) > 1
                    }, logical(1))]
                    if (length(skewed) > 0) {
                        skewed_labels <- vapply(skewed, function(v) .crosstableDisplayName(v, original_names_mapping), character(1))
                        private$.addNotice(
                            "INFO",
                            .("Skewed continuous variables shown as Mean (SD)"),
                            sprintf(
                                .("These continuous variables look markedly skewed, with a long tail on one side (skewness coefficient above 1): %s. Mean (SD) can misrepresent such distributions (Bulmer, 1979); consider switching the statistic to Median (Q1, Q3) in Options."),
                                paste(skewed_labels, collapse = ", ")
                            )
                        )
                    }
                }

                # Disclose Hyndman-Fan quantile type whenever quartiles are displayed
                shows_quartiles <- (sty %in% c("nejm", "lancet", "hmisc")) ||
                    (sty %in% c("arsenal", "finalfit", "gtsummary") && identical(self$options$cont, "median"))
                has_cont_display <- any(vapply(myvars, function(v) {
                    is.numeric(mydata[[v]]) && !.crosstableUsesCatTest(mydata[[v]], sty)
                }, logical(1)))
                if (shows_quartiles && has_cont_display) {
                    q_note <- if (identical(sty, "gtsummary")) {
                        .("Quartiles (Q1, Q3) in the gtsummary style use Hyndman-Fan quantile type 2 (SAS default), which can differ slightly at small n from R's default type 7 used by arsenal and finalfit or type 8 used by NEJM, Lancet and Hmisc (Hyndman & Fan, 1996).")
                    } else if (sty %in% c("arsenal", "finalfit")) {
                        sprintf(.("Quartiles (Q1, Q3) in the %s style use Hyndman-Fan quantile type 7 (R default; Hyndman & Fan, 1996), which can differ slightly at small n from type 2 in gtsummary or type 8 in NEJM, Lancet and Hmisc."), sty)
                    } else {
                        .("Quartiles in the NEJM, Lancet and Hmisc styles use Hyndman-Fan quantile type 8 (Hmisc default; Hyndman & Fan, 1996), which can differ slightly at small n from type 2 in gtsummary or type 7 in arsenal and finalfit.")
                    }
                    private$.addNotice("INFO", .("Quartile definition (quantile type)"), q_note)
                }

                # Yates' continuity correction on 2x2 tables
                if (identical(self$options$pcat, "chisq") &&
                    sty %in% c("arsenal", "finalfit", "gtsummary")) {
                    two_by_two <- myvars[vapply(myvars, function(v) {
                        if (!.crosstableUsesCatTest(mydata[[v]], sty)) return(FALSE)
                        tab <- table(mydata[[v]], mydata[[mygroup]])
                        tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
                        if (!all(dim(tab) == 2)) return(FALSE)
                        if (identical(sty, "gtsummary")) {
                            exp_c <- tryCatch(suppressWarnings(stats::chisq.test(tab)$expected), error = function(e) NULL)
                            if (!is.null(exp_c) && any(exp_c < 5)) return(FALSE)
                        }
                        TRUE
                    }, logical(1))]
                    if (length(two_by_two) > 0) {
                        two_by_two_labels <- vapply(
                            two_by_two,
                            function(v) .crosstableDisplayName(v, original_names_mapping),
                            character(1)
                        )
                        private$.addNotice(
                            "INFO",
                            .("Chi-square on 2x2 tables is not the same test in every style"),
                            sprintf(
                                .("These variables form a two-by-two table with the grouping variable: %s. With Chi-square selected, the finalfit style applies Yates' continuity correction to them while the arsenal and gtsummary styles report the uncorrected Pearson chi-square. The corrected p-value is never the smaller of the two, so a two-by-two p-value can move to the other side of 0.05 when nothing but the style is changed. Fisher's exact test does not involve this choice."),
                                paste(two_by_two_labels, collapse = ", ")
                            )
                        )
                    }
                }
            },

            .checkIgnoredOptions = function(style_display) {
                sty_now <- self$options$sty
                honours <- list(
                    arsenal   = c("pcat", "cont"),
                    finalfit  = c("pcat", "cont"),
                    gtsummary = c("pcat", "cont", "p_adjust"),
                    nejm      = character(0),
                    lancet    = character(0),
                    hmisc     = character(0)
                )
                supported <- honours[[sty_now]]
                if (is.null(supported)) supported <- character(0)

                requested <- character(0)
                if (!identical(self$options$pcat, "chisq"))
                    requested <- c(requested, pcat = .("Test for categorical variables"))
                if (!identical(self$options$cont, "mean"))
                    requested <- c(requested, cont = .("Statistic for continuous variables"))
                if (!identical(self$options$p_adjust, "none"))
                    requested <- c(requested, p_adjust = .("P-value adjustment"))

                ignored <- requested[!(names(requested) %in% supported)]
                if (length(ignored) > 0) {
                    ignored_text <- if (sty_now %in% c("nejm", "lancet", "hmisc")) {
                        sprintf(
                            .("The %s style does not apply the following setting(s), so the table below is unchanged by them: %s. These styles use their own built-in tests. Choose arsenal, finalfit or gtsummary to control the test; p-value adjustment is available in gtsummary only."),
                            style_display, paste(unname(ignored), collapse = "; ")
                        )
                    } else {
                        sprintf(
                            .("The %s style does not apply the following setting(s), so the table below is unchanged by them: %s. P-value adjustment is available in the gtsummary style only."),
                            style_display, paste(unname(ignored), collapse = "; ")
                        )
                    }
                    private$.addNotice("WARNING", "", ignored_text)
                }
            },

            # ----------------------------------------------------------------
            # Table engines. Each returns list(html, pvalues), or NULL after the
            # engine's error has been reported through .reportTableError().
            # pvalues is data.frame(display, p, p_text, q): the per-variable
            # p-values the rendered table shows, consumed by .summarySentence().
            # ----------------------------------------------------------------
            .tableArsenal = function(mydata, myvars, mygroup, name_mapping) {
                private$.checkpoint()
                cat_test_choice <- if (self$options$pcat == "fisher") "fe" else "chisq"
                arsenal_control <- arsenal::tableby.control(
                    test = TRUE,
                    total = TRUE,
                    numeric.test = if (self$options$cont == "mean") "anova" else "kwt",
                    cat.test = cat_test_choice,
                    # Override arsenal's default ordered.test = "trend" so jamovi
                    # Ordinal (ordered factor) variables honour the selected pcat test
                    # and agree with the summary sentence and other styles.
                    ordered.test = cat_test_choice,
                    # Allow tests on categorical variables that retain unused row
                    # factor levels (e.g. "Grade 4: 0 (0%)"); untestable single-valued
                    # or single-arm variables are wrapped in notest() below.
                    test.always = TRUE,
                    numeric.stats = if (self$options$cont == "mean") c("Nmiss", "meansd") else c("Nmiss", "median", "q1q3"),
                    stats.labels = list(meansd = "Mean (SD)", median = "Median", q1q3 = "Q1, Q3")
                )

                escaped_group <- .crosstableEscapeVariableNames(mygroup)
                ars_terms <- vapply(myvars, function(v) {
                    ev <- .crosstableEscapeVariableNames(v)
                    ok <- !is.na(mydata[[v]]) & !is.na(mydata[[mygroup]])
                    n_dist <- length(unique(mydata[[v]][ok]))
                    n_grp  <- length(unique(mydata[[mygroup]][ok]))
                    if (n_dist < 2L || n_grp < 2L) paste0("notest(", ev, ")") else ev
                }, character(1))
                ars_formula <- jmvcore::asFormula(
                    paste(escaped_group, "~", paste(ars_terms, collapse = " + ")),
                    additional_allowed_functions = c("notest")
                )

                arsenal_data <- private$.htmlSafeTableData(mydata)
                fexact <- new.env(parent = emptyenv())
                fexact$failed <- FALSE
                tablearsenal <- tryCatch(arsenal::tableby(
                    formula = ars_formula,
                    data = arsenal_data,
                    control = arsenal_control,
                    digits = 1,
                    digits.count = 0
                ), error = function(e) {
                    if (identical(cat_test_choice, "fe") && grepl("FEXACT", conditionMessage(e), fixed = TRUE)) {
                        fexact$failed <- TRUE
                        return(NULL)
                    }
                    private$.reportTableError(e)
                    NULL
                })
                if (is.null(tablearsenal) && fexact$failed) {
                    # Deterministic seeded Monte Carlo fallback with isolated RNG state
                    mc_seed <- 20260101L
                    arsenal_control$simulate.p.value <- TRUE
                    arsenal_control$B <- 10000L
                    tablearsenal <- tryCatch(
                        withr::with_seed(mc_seed, arsenal::tableby(
                            formula = ars_formula,
                            data = arsenal_data,
                            control = arsenal_control,
                            digits = 1,
                            digits.count = 0
                        )),
                        error = function(e) { private$.reportTableError(e); NULL }
                    )
                    if (!is.null(tablearsenal)) {
                        private$.addNotice(
                            "INFO",
                            .("Monte Carlo Fisher's exact test used"),
                            .("Exact Fisher's exact test exceeded memory workspace on a large contingency table in the arsenal style, so a deterministic seeded Monte Carlo Fisher p-value (B = 10,000) was computed instead.")
                        )
                    }
                }
                if (is.null(tablearsenal)) return(NULL)
                # Per-variable p-values as arsenal computed them, read before
                # the object is rendered away below.
                pvalues <- private$.pvaluesFromArsenal(tablearsenal, name_mapping)
                # Render Arsenal's own markup after escaping every data-derived
                # label and value on a render-only copy.
                tablearsenal <- summary(
                    tablearsenal,
                    text = "html",
                    pfootnote = "html"
                )
                tablearsenal <- paste(
                    capture.output(tablearsenal),
                    collapse = "\n"
                )
                list(html = tablearsenal, pvalues = pvalues,
                     method_note = if (fexact$failed)
                         .("Fisher p-values were estimated by seeded Monte Carlo simulation with 10,000 draws.") else NULL)
            },

            .tableFinalfit = function(mydata, myvars, mygroup, name_mapping) {
                myvars_term <- myvars
                private$.checkpoint()
                # Asking the engine for p-values aborts the entire grid on
                # one FEXACT error. Isolate each test in .pvaluesFromFinalfit().
                tablefinalfit <- tryCatch(mydata %>%
                    finalfit::summary_factorlist(
                        .data = .,
                        dependent = mygroup,
                        explanatory = myvars_term,
                        total_col = TRUE,
                        p = FALSE,
                        add_dependent_label = TRUE,
                        na_include = FALSE,
                        na_to_p = FALSE,
                        cont = self$options$cont,
                        cont_nonpara = NULL,
                        # cont_cut = 5 is finalfit's default and is KEPT DELIBERATELY here.
                        # Do not "sweep" it to 0.
                        #
                        # finalfit runs, on its own copy of the data,
                        #   cont_distinct = select(explanatory) %>% summarise_if(is.numeric, n_distinct) %>% keep(~ .x < cont_cut)
                        #   .data = mutate_at(.data, cont_distinct, as.factor)
                        # so a numeric explanatory with fewer than 5 distinct values (n_distinct
                        # counts NA) is summarised as a category and its p-value comes from
                        # p_cat (chisq/fisher) instead of p_cont_para (aov). Verified against
                        # finalfit 1.1.0: explanatory_type is read AFTER that mutate, so it is
                        # what picks the test branch.
                        #
                        # In multisurvival/survivalcont/oddsratio the same rewrite is a BUG and is
                        # disabled with cont_cut = 0, because those analyses also fit the same
                        # column with coxph/glm/lrm, which do not apply the rule -- one selection,
                        # two different models. This analysis fits NO model. It is a purely
                        # descriptive Table One, so there is nothing to disagree with, and the
                        # conversion is what a clinician wants: on the bundled histopathology data
                        # the columns it touches are Grade, Anti-X/Anti-Y intensity (1/2/3) and the
                        # 0/1 markers -- categorical variables stored as numbers. At cont_cut = 5
                        # Grade prints 25 (31.2) / 27 (33.8) / 28 (35.0), chisq p = 0.529; at
                        # cont_cut = 0 it collapses to a meaningless "Mean (SD) 2.1 (0.8)", aov
                        # p = 0.409. Genuine factors and numerics with >= 5 distinct values (Age,
                        # OverallTime, TStage) are byte-identical either way.
                        cont_cut = 5,
                        cont_range = TRUE,
                        p_cont_para = "aov",
                        p_cat = self$options$pcat,
                        dependent_label_prefix = "Dependent: ",
                        dependent_label_suffix = "",
                        row_totals_colname = "Total N",
                        row_missing_colname = "Missing N",
                        column = TRUE,
                        orderbytotal = FALSE,
                        digits = c(1, 1, 3, 1, 0),
                        na_include_dependent = FALSE,
                        na_complete_cases = FALSE,
                        fit_id = FALSE,
                        na_to_prop = TRUE,
                        add_col_totals = TRUE,
                        include_col_totals_percent = TRUE,
                        col_totals_rowname = NULL,
                        col_totals_prefix = "",
                        add_row_totals = FALSE,
                        include_row_totals_percent = TRUE,
                        include_row_missing_col = TRUE,
                        catTest = NULL,
                        weights = NULL
                    ), error = function(e) { private$.reportTableError(e); NULL })
                if (is.null(tablefinalfit)) return(NULL)
                pvalues <- private$.pvaluesFromFinalfit(mydata, myvars, mygroup, name_mapping)
                private$.fillFinalfitTable(tablefinalfit, pvalues, mydata, myvars, mygroup)
                unavailable <- which(!is.finite(pvalues$p))
                note <- NULL
                if (length(unavailable)) {
                    failed <- pvalues$display[unavailable]
                    note <- .fmt(.("The requested p-value was unavailable for {variables}. These estimates are descriptive only."),
                                 variables = paste(failed, collapse = ", "))
                    fisher <- identical(self$options$pcat, "fisher") &&
                        any(vapply(mydata[myvars[unavailable]], .crosstableUsesCatTest,
                                   logical(1), sty = "finalfit"))
                    if (fisher) {
                        note <- paste(note, .("Fisher's exact test could not be completed. No substitute test was used."))
                    }
                    private$.addNotice("WARNING", .("Some tests could not be computed"), note)
                }
                list(html = NULL, pvalues = pvalues, method_note = note)
            },

            .tableGtsummary = function(mydata, myvars, mygroup, name_mapping) {
                private$.checkpoint()



                # http://www.danieldsjoberg.com/gtsummary/articles/gallery.html


                # Select only the analysis variables and grouping variable
                analysis_vars <- c(myvars, mygroup)
                mydata_subset <- mydata[, analysis_vars, drop = FALSE]

                # Ensure grouping variable is a factor with labelled levels, preserving label
                if (!is.factor(mydata_subset[[mygroup]])) {
                    grp_lbl <- attr(mydata_subset[[mygroup]], "label", exact = TRUE)
                    mydata_subset[[mygroup]] <- factor(mydata_subset[[mygroup]])
                    if (!is.null(grp_lbl)) attr(mydata_subset[[mygroup]], "label") <- grp_lbl
                }

                # Heuristic: treat numeric variables with few unique values as categorical to avoid t/ANOVA on encoded factors
                # Exclude grouping variable from type specification (it's used in 'by' argument)
                all_cat_vars <- names(mydata_subset)[vapply(mydata_subset, .crosstableIsCategorical, logical(1))]
                cat_vars <- setdiff(all_cat_vars, mygroup)  # Remove grouping variable
                cont_vars <- setdiff(myvars, all_cat_vars)  # Continuous = myvars minus all categoricals

                mydata_subset[cat_vars] <- lapply(mydata_subset[cat_vars], function(v) {
                    if (is.factor(v)) return(v)
                    lbl <- attr(v, "label", exact = TRUE)
                    out <- factor(v)
                    if (!is.null(lbl)) attr(out, "label") <- lbl
                    out
                })

                # Get p-value adjustment method
                p_adjust_method <- self$options$p_adjust

                # Map option names to gtsummary method names
                method_mapping <- c(
                    "none" = "none",
                    "bonferroni" = "bonferroni",
                    "holm" = "holm",
                    "BH" = "fdr",  # Benjamini-Hochberg = FDR
                    "BY" = "BY"    # Benjamini-Yekutieli
                )

                gtsummary_method <- method_mapping[p_adjust_method]

                # Map user options to gtsummary syntax
                stats_cont <- if (self$options$cont == "mean") "{mean} ({sd})" else "{median} ({p25}, {p75})"

                # Safe Fisher's exact test wrapper for gtsummary:
                # 1. Drops unused zero-sum rows/columns before calling fisher.test().
                # 2. Uses workspace = 2e7 so large 4x4 sparse tables compute exact p-values
                #    instead of silently blanking out on FEXACT error 6.
                # 3. If exact workspace is still exceeded on huge tables, falls back to
                #    deterministic seeded Monte Carlo Fisher (B = 10,000), restores
                #    .Random.seed, and records the variable for an explicit INFO notice.
                mc_fisher_vars <- new.env(parent = emptyenv())
                mc_fisher_vars$vars <- character(0)
                safe_fisher <- function(data, variable, by, ...) {
                    tab <- table(data[[variable]], data[[by]])
                    tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
                    if (!all(dim(tab) >= 2L)) {
                        return(dplyr::tibble(p.value = NA_real_, method = "Fisher's exact test"))
                    }
                    res <- tryCatch(stats::fisher.test(tab, workspace = 2e7), error = function(e) NULL)
                    if (!is.null(res)) {
                        return(dplyr::tibble(p.value = res$p.value, method = "Fisher's exact test"))
                    }
                    mc_seed <- 20260101L
                    res_sim <- withr::with_seed(
                        mc_seed,
                        stats::fisher.test(tab, simulate.p.value = TRUE, B = 10000L)
                    )
                    mc_fisher_vars$vars <- unique(c(mc_fisher_vars$vars, variable))
                    dplyr::tibble(p.value = res_sim$p.value, method = "Fisher's exact test (Monte Carlo, B = 10,000)")
                }

                # Assign categorical tests per variable using ACTIVE (non-zero) rows and
                # columns so retained unused factor levels ("Grade 4: 0 (0%)") do not
                # trigger a false switch from Pearson chi-square to Fisher's exact test
                # when all observed cells have expected count >= 5.
                gts_test <- if (length(cat_vars) > 0) {
                    stats::setNames(lapply(cat_vars, function(v) {
                        use_fisher <- identical(self$options$pcat, "fisher")
                        if (!use_fisher) {
                            tab <- table(mydata_subset[[v]], mydata_subset[[mygroup]])
                            nz <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
                            if (all(dim(nz) >= 2L)) {
                                exp_c <- tryCatch(suppressWarnings(stats::chisq.test(nz)$expected), error = function(e) NULL)
                                if (!is.null(exp_c) && any(exp_c < 5)) use_fisher <- TRUE
                            }
                        }
                        if (use_fisher) safe_fisher else "chisq.test.no.correct"
                    }), cat_vars)
                } else {
                    NULL
                }

                # Displayed statistic and test are coupled in arsenal and finalfit
                # but not here: asking for means does not switch gtsummary off its
                # rank-based default.
                if (identical(self$options$cont, "mean") && length(cont_vars) > 0) {
                    private$.addNotice(
                        "INFO",
                        .("Continuous p-values are rank-based in the gtsummary style"),
                        .("Continuous variables are displayed as Mean (SD), but the gtsummary style tests them with a rank-based test - Wilcoxon rank-sum for two groups, Kruskal-Wallis for three or more - so the p-value compares the distributions rather than the means. The two do not have to agree. Choose the arsenal or finalfit style if you need the test to match the statistic on display: both run ANOVA (for two groups, the pooled-variance t-test, which assumes equal variances) when means are shown and Kruskal-Wallis when medians are shown.")
                    )
                }

                tablegtsummary <- tryCatch(
                  mydata_subset %>%
                  tbl_summary(
                    by = dplyr::all_of(mygroup),
                    statistic = list(
                      all_continuous()  ~ stats_cont,
                      all_categorical() ~ "{n}/{N} ({p}%)"
                    ),
                    digits       = all_continuous() ~ 2,
                    missing_text = "(Missing)",
                    type = list(
                        dplyr::all_of(cat_vars) ~ "categorical",
                        dplyr::all_of(cont_vars) ~ "continuous"
                    )
                  ) %>%
                  add_n() %>%
                  add_overall() %>%
                  add_p(test = gts_test,
                        pvalue_fun = ~ gtsummary::style_pvalue(.x, digits = 3)),
                  error = function(e) { private$.reportTableError(e); NULL })
                if (is.null(tablegtsummary)) return(NULL)
                if (length(mc_fisher_vars$vars) > 0) {
                    mc_labels <- vapply(mc_fisher_vars$vars, function(v) .crosstableDisplayName(v, name_mapping), character(1))
                    private$.addNotice(
                        "INFO",
                        .("Monte Carlo Fisher's exact test used"),
                        sprintf(
                            .("Exact Fisher's exact test exceeded memory workspace for %s, so a deterministic seeded Monte Carlo Fisher p-value (B = 10,000) was computed instead."),
                            paste(mc_labels, collapse = ", ")
                        )
                    )
                }

                # Add adjusted p-values/q-values only if adjustment method is not "none"
                if (p_adjust_method != "none") {
                    # Adjusting with only one variable is a no-op; say so below
                    # the table rather than in the warnings panel above it.
                    if (length(myvars) == 1) {
                        private$.addNotice(
                            "INFO",
                            .("P-value adjustment with one variable has no effect"),
                            .("The adjusted p-value equals the original p-value: a multiple-testing correction only changes anything when several variables are tested at once.")
                        )
                    }

                    # Determine if this is FWER or FDR method
                    is_fdr <- p_adjust_method %in% c("BH", "BY")

                    # Set column header based on method type
                    adjusted_col_header <- if (is_fdr) "**q-value**" else "**adjusted p**"

                    tablegtsummary <- tablegtsummary %>%
                      add_q(
                        method = gtsummary_method,
                        pvalue_fun = ~ gtsummary::style_pvalue(.x, digits = 3)
                      ) %>%
                      modify_header(
                        all_stat_cols() ~ "**{level}**\nN = {n} ({style_percent(p)}%)",
                        p.value      ~ "**p-value**",
                        q.value      ~ adjusted_col_header
                      )
                } else {
                    tablegtsummary <- tablegtsummary %>%
                      modify_header(
                        all_stat_cols() ~ "**{level}**\nN = {n} ({style_percent(p)}%)",
                        p.value      ~ "**p-value**"
                      )
                }

                tablegtsummary <- tablegtsummary %>%
                  bold_labels()

                pvalues <- private$.pvaluesFromGtsummary(tablegtsummary, name_mapping)
                # Guard against gtsummary silently swallowing a per-variable add_p() failure
                if (!is.null(pvalues) && nrow(pvalues) > 0) {
                    tb_lab <- tryCatch(tablegtsummary$table_body[tablegtsummary$table_body$row_type == "label", , drop = FALSE],
                                       error = function(e) NULL)
                    if (!is.null(tb_lab) && nrow(tb_lab) > 0) {
                        unexpected_na <- vapply(seq_len(nrow(tb_lab)), function(i) {
                            if (!is.na(tb_lab$p.value[i])) return(FALSE)
                            v <- as.character(tb_lab$variable[i])
                            if (!(v %in% names(mydata_subset))) return(FALSE)
                            ok <- !is.na(mydata_subset[[v]]) & !is.na(mydata_subset[[mygroup]])
                            length(unique(mydata_subset[[v]][ok])) >= 2L &&
                                length(unique(mydata_subset[[mygroup]][ok])) >= 2L
                        }, logical(1))
                        if (any(unexpected_na)) {
                            na_labels <- vapply(as.character(tb_lab$variable[unexpected_na]),
                                                function(v) .crosstableDisplayName(v, name_mapping), character(1))
                            private$.addNotice(
                                "WARNING",
                                .("Some hypothesis tests could not be computed"),
                                sprintf(
                                    .("The gtsummary engine returned a blank p-value for: %s. Inspect cell counts or try an alternative test option."),
                                    paste(na_labels, collapse = ", ")
                                )
                            )
                        }
                    }
                }
                # gtsummary only Suggests kableExtra and jamovi installs Imports alone,
                # so the dependency is declared here, where it is used. If the package
                # is missing, as_kable_extra() stops with gtsummary's own message.
                requireNamespace("kableExtra", quietly = TRUE)
                table_html <- gtsummary::as_kable_extra(tablegtsummary)
                # kableExtra 1.4.1 pastes a missing style attribute into its footnote CSS.
                # Limit the repair to the opening tag and keep the kable attributes.
                table_html[] <- sub(
                    '^(<[^>]+ style=")NAborder-bottom: 0;"',
                    '\\1border-bottom: 0;"', table_html
                )

                # Add adjustment explanation (only if adjustment is applied)
                if (p_adjust_method != "none") {
                    # Determine method type
                    is_fdr <- p_adjust_method %in% c("BH", "BY")
                    method_type <- if (is_fdr) "FDR" else "FWER"

                    method_names <- list(
                        "bonferroni" = .("Bonferroni"),
                        "holm" = .("Holm"),
                        "BH" = .("Benjamini-Hochberg (FDR)"),
                        "BY" = .("Benjamini-Yekutieli (FDR)")
                    )

                    method_descriptions <- list(
                        "bonferroni" = .("Conservative Family-Wise Error Rate (FWER) control. Multiplies each p-value by the number of tests. Controls probability of ANY false positive."),
                        "holm" = .("Step-down Family-Wise Error Rate (FWER) control. Less conservative than Bonferroni while maintaining strong control against ANY false positive."),
                        "BH" = .("False Discovery Rate (FDR) control. Controls the expected PROPORTION of false positives among discoveries. Less conservative than FWER methods."),
                        "BY" = .("False Discovery Rate (FDR) control with additional correction for dependent tests. More conservative than Benjamini-Hochberg but still controls FDR not FWER.")
                    )

                    q_vs_fwer_bullet <- if (identical(p_adjust_method, "BY")) {
                        paste0("<li>", .("Q-values are larger than raw p-values. Benjamini-Yekutieli corrects for arbitrary dependence between the tests, and with a small number of variables its q-values can be larger than Bonferroni- or Holm-adjusted p-values."), "</li>")
                    } else {
                        paste0("<li>", .("Q-values are larger than raw p-values and generally smaller than Bonferroni- or Holm-adjusted p-values."), "</li>")
                    }

                    # Generate method-specific explanation
                    if (is_fdr) {
                        qvalue_explanation <- paste0(
                            "<div style='background-color: rgba(33, 152, 255, 0.07); padding: 15px; margin-top: 20px; border-radius: 5px; border: 1px solid #4682b4; color: inherit;'>",
                            "<h4 style='margin-top: 0;'>", .fmt(.("Multiple Testing Correction: {method}"), method = method_names[[p_adjust_method]]), "</h4>",
                            "<p>", .fmt(.("Method: {desc}"), desc = method_descriptions[[p_adjust_method]]), "</p>",
                            "<p><strong>", .("What are Q-values?"), "</strong><br>",
                            .("Q-values represent the False Discovery Rate (FDR) - the expected proportion of false positives among your discoveries. Unlike FWER methods that control the probability of ANY false positive, FDR methods allow a controlled proportion of false discoveries."), "</p>",
                            "<p><strong>", .("How to interpret:"), "</strong></p>",
                            "<ul>",
                            "<li>", .("Q-value = 0.05: At a 0.05 threshold, the expected false-discovery proportion is at most 5% over repeated samples under the method's assumptions."), "</li>",
                            "<li>", .("Q-value = 0.10: Target FDR at most 10% over repeated samples (an exploratory convention)."), "</li>",
                            q_vs_fwer_bullet,
                            "</ul>",
                            "<p><strong>", .("When to use FDR control:"), "</strong></p>",
                            "<ul>",
                            "<li>", .("Exploratory analyses where discovering patterns is the goal."), "</li>",
                            "<li>", .("Genomic/proteomic studies with hundreds or thousands of tests."), "</li>",
                            "<li>", .("Screening studies to generate hypotheses for follow-up."), "</li>",
                            "<li>", .("When you can tolerate a small proportion of false positives."), "</li>",
                            "</ul>",
                            "<p><strong>", .("Important considerations:"), "</strong></p>",
                            "<ul>",
                            "<li>", .("BH requires independence or suitable positive dependence; BY controls FDR under arbitrary dependence between tests."), "</li>",
                            "<li>", .("FDR and FWER are different error criteria; BY can be more conservative than Bonferroni/Holm."), "</li>",
                            "<li>", .("Should not replace careful hypothesis planning and validation."), "</li>",
                            "</ul>",
                            "<p><small><em>", .fmt(.("Correction applied using {method} method via gtsummary::add_q()."), method = method_names[[p_adjust_method]]), "</em></small></p>",
                            "</div>"
                        )
                    } else {
                        qvalue_explanation <- paste0(
                            "<div style='background-color: rgba(33, 152, 255, 0.07); padding: 15px; margin-top: 20px; border-radius: 5px; border: 1px solid #4682b4; color: inherit;'>",
                            "<h4 style='margin-top: 0;'>", .fmt(.("Multiple Testing Correction: {method}"), method = method_names[[p_adjust_method]]), "</h4>",
                            "<p>", .fmt(.("Method: {desc}"), desc = method_descriptions[[p_adjust_method]]), "</p>",
                            "<p><strong>", .("What are Adjusted P-values?"), "</strong><br>",
                            .("Adjusted p-values control the Family-Wise Error Rate (FWER) - the probability of making at least one false positive across all tests. FWER methods (Bonferroni; Holm, 1979) provide strong control against any false positive across the tested variables."), "</p>",
                            "<p><strong>", .("How to interpret:"), "</strong></p>",
                            "<ul>",
                            "<li>", .("Adjusted p < 0.05: Meets the conventional \u03B1 = 0.05 FWER threshold across the tested variables."), "</li>",
                            "<li>", .("Adjusted p \u2265 0.05: Does not reach the \u03B1 = 0.05 threshold after correction."), "</li>",
                            "<li>", .("Adjusted p-values are greater than or equal to raw p-values (capped at 1; Holm is uniformly at least as powerful as Bonferroni, while Benjamini-Yekutieli FDR can exceed Bonferroni/Holm for small numbers of tests)."), "</li>",
                            "</ul>",
                            "<p><strong>", .("When to use FWER control:"), "</strong></p>",
                            "<ul>",
                            "<li>", .("Confirmatory studies where false positives are costly."), "</li>",
                            "<li>", .("Clinical trials with regulatory requirements."), "</li>",
                            "<li>", .("When testing pre-specified hypotheses."), "</li>",
                            "<li>", .("When even a single false positive is unacceptable."), "</li>",
                            "</ul>",
                            "<p><strong>", .("Important considerations:"), "</strong></p>",
                            "<ul>",
                            "<li>", .("Very conservative - may miss true effects (reduced power)."), "</li>",
                            "<li>", .("With many tests (>10), corrections can be extremely stringent."), "</li>",
                            "<li>", .("Consider FDR methods (BH/BY) for exploratory research with many tests."), "</li>",
                            "</ul>",
                            "<p><small><em>", .fmt(.("Correction applied using {method} method via gtsummary::add_q()."), method = method_names[[p_adjust_method]]), "</em></small></p>",
                            "</div>"
                        )
                    }

                    self$results$qvalueExplanation$setContent(qvalue_explanation)
                    self$results$qvalueExplanation$setVisible(TRUE)

                    # Show method-specific test information
                    private$.showTestInformation(method_type)
                    self$results$testInformation$setVisible(TRUE)
                } else {
                    # No adjustment - hide both explanations
                    self$results$qvalueExplanation$setContent(" ")
                    self$results$qvalueExplanation$setVisible(FALSE)
                    self$results$testInformation$setContent(" ")
                    self$results$testInformation$setVisible(FALSE)
                }

                list(html = table_html, pvalues = pvalues,
                     method_note = if (length(mc_fisher_vars$vars))
                         .fmt(.("Fisher p-values for {variables} were estimated by seeded Monte Carlo simulation with 10,000 draws."),
                              variables = paste(mc_labels, collapse = ", ")) else NULL)
            },

            .tableTangram = function(mydata, formula, myvars, mygroup, name_mapping) {
                private$.checkpoint()
                sty_term <- jmvcore::composeTerm(components = self$options$sty)
                # No .htmlSafeTableData() here: tangram::html5() escapes the
                # labels and factor levels it emits itself (verified - a raw
                # level "<img src=x onerror=alert(1)>" and a raw label
                # "<script>alert(2)</script>" both come out fully escaped), so
                # pre-escaping produced "Ki-67 &amp;gt;20%", which the user reads
                # as "Ki-67 &gt;20%". The caption below IS escaped by hand
                # because tangram does not escape that argument. The arsenal
                # branch keeps its pre-escaping - arsenal emits raw HTML.
                tabletangram <- tryCatch(tangram::html5(
                    tangram::tangram(
                        paste(deparse(formula), collapse = " "),
                        mydata,
                        transform = tangram::hmisc,
                        id = "tbl3",
                        test = TRUE,
                        digits = 1,
                        include_p = TRUE
                    ),
                    fragment = TRUE,
                    style = sty_term,
                    caption = .fmt(
                        .("Cross Table for Dependent {group}"),
                        group = htmltools::htmlEscape(
                            .crosstableDisplayName(mygroup, name_mapping)
                        )
                    ),
                    id = "tbl3"
                ), error = function(e) { private$.reportTableError(e); NULL })
                if (is.null(tabletangram)) return(NULL)
                list(html = tabletangram,
                     pvalues = private$.pvaluesRecomputed(mydata, myvars, mygroup, name_mapping))
            },

            # ----------------------------------------------------------------
            # Per-variable p-values, read back from each engine's own object so
            # the summary sentence can never disagree with the table.
            # ----------------------------------------------------------------
            .pvaluesFrame = function(display, p, p_text = NULL, q = NA_real_) {
                if (is.null(p_text)) p_text <- private$.formatP(p)
                data.frame(display = unname(display), p = as.numeric(p), p_text = p_text,
                           q = as.numeric(q), stringsAsFactors = FALSE)
            },

            # "= 0.028", "< 0.001" or "n/a"; the caller supplies the "p"/"q".
            .formatP = function(p) {
                ifelse(is.na(p), "n/a",
                       ifelse(p < 0.001, "< 0.001", paste0("= ", formatC(p, format = "f", digits = 3))))
            },

            .pvaluesFromArsenal = function(tab, name_mapping) {
                df <- tryCatch(unique(as.data.frame(tab)[, c("variable", "p.value")]), error = function(e) NULL)
                if (is.null(df) || nrow(df) == 0) return(NULL)
                private$.pvaluesFrame(
                    display = vapply(as.character(df$variable), function(v) .crosstableDisplayName(v, name_mapping), character(1)),
                    p = df$p.value)
            },

            .pvaluesFromFinalfit = function(mydata, myvars, mygroup, name_mapping) {
                # Preserve finalfit's test choices, including its low-cardinality
                # numeric rule and the continuity correction for 2 x 2 tables.
                g <- mydata[[mygroup]]
                p_num <- vapply(myvars, function(v) {
                    private$.checkpoint()
                    x <- mydata[[v]]
                    ok <- !is.na(x) & !is.na(g)
                    tryCatch({
                        gg <- droplevels(factor(g[ok]))
                        if (nlevels(gg) < 2L) return(NA_real_)
                        is_cat <- .crosstableUsesCatTest(x, "finalfit")
                        if (is_cat) {
                            tab <- table(droplevels(factor(x[ok])), gg)
                            tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
                            if (!all(dim(tab) >= 2L)) return(NA_real_)
                            if (identical(self$options$pcat, "fisher")) {
                                stats::fisher.test(tab)$p.value
                            } else {
                                suppressWarnings(stats::chisq.test(tab, correct = TRUE)$p.value)
                            }
                        } else if (identical(self$options$cont, "mean")) {
                            stats::anova(stats::lm(x[ok] ~ gg))[["Pr(>F)"]][1]
                        } else {
                            stats::kruskal.test(x[ok] ~ gg)$p.value
                        }
                    }, error = function(e) NA_real_)
                }, numeric(1))
                disp <- vapply(myvars, function(v) .crosstableDisplayName(v, name_mapping), character(1))
                private$.pvaluesFrame(display = disp, p = p_num)
            },

            .pvaluesFromGtsummary = function(tbl, name_mapping) {
                tb <- tryCatch(tbl$table_body, error = function(e) NULL)
                if (is.null(tb) || !all(c("variable", "row_type", "p.value") %in% names(tb))) return(NULL)
                lab <- tb[tb$row_type == "label", , drop = FALSE]
                if (nrow(lab) == 0) return(NULL)
                private$.pvaluesFrame(
                    display = vapply(as.character(lab$variable), function(v) .crosstableDisplayName(v, name_mapping), character(1)),
                    p = lab$p.value,
                    q = if ("q.value" %in% names(lab)) lab$q.value else NA_real_)
            },

            .pvaluesRecomputed = function(mydata, myvars, mygroup, name_mapping) {
                # tangram does not expose its test results, so they are recomputed
                # with the tests its table actually prints: Pearson's chi-square
                # without continuity correction for factors, and for numeric
                # columns the Hmisc-style F approximation to the Wilcoxon /
                # Kruskal-Wallis test, i.e. an ANOVA on the ranks (verified: the
                # NEJM table prints "F 1,118 = 4.68, P = 0.03" and this reproduces
                # F = 4.6814, P = 0.0325; kruskal.test() would give 0.0331). The
                # test suite checks both against the rendered table.
                g <- mydata[[mygroup]]
                p <- vapply(myvars, function(v) {
                    x <- mydata[[v]]
                    ok <- !is.na(x) & !is.na(g)
                    tryCatch({
                        gg <- droplevels(factor(g[ok]))
                        if (nlevels(gg) < 2L || length(unique(x[ok])) < 2L) return(NA_real_)
                        if (is.numeric(x)) {
                            stats::anova(stats::lm(rank(x[ok]) ~ gg))[["Pr(>F)"]][1]
                        } else {
                            tab <- table(droplevels(factor(x[ok])), gg)
                            tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
                            if (!all(dim(tab) >= 2L)) return(NA_real_)
                            suppressWarnings(stats::chisq.test(tab, correct = FALSE))$p.value
                        }
                    }, error = function(e) NA_real_)
                }, numeric(1))
                private$.pvaluesFrame(
                    display = vapply(myvars, function(v) .crosstableDisplayName(v, name_mapping), character(1)),
                    p = p)
            },

            # ----------------------------------------------------------------
            # Copy-ready plain-language summary (shown when showSummary is on)
            # ----------------------------------------------------------------
            .summarySentence = function(mydata, myvars, mygroup, name_mapping, group_sizes,
                                        n_dropped, style_display, pvalues, n_missing_group = 0L,
                                        sparse_pearson = character(), method_note = NULL) {
                # Assembled as plain text and HTML-escaped ONCE at the end: that
                # covers the user's variable names and the "<" in "p < 0.05"
                # alike, with no double escaping.
                sty <- self$options$sty
                cont <- self$options$cont
                pcat <- self$options$pcat
                p_adjust <- self$options$p_adjust
                n_groups <- length(group_sizes)

                var_labels <- vapply(myvars, function(v) .crosstableDisplayName(v, name_mapping), character(1))
                group_label <- .crosstableDisplayName(mygroup, name_mapping)
                group_sizes_txt <- paste(
                    sprintf("%s n = %d", names(group_sizes), as.integer(group_sizes)),
                    collapse = "; ")

                # The tests each style actually runs (see the notices for why they
                # differ); wording is kept in step with those notices.
                cat_test <- switch(sty,
                    arsenal   = if (identical(pcat, "fisher")) .("Fisher's exact test") else .("Pearson's chi-square test without continuity correction"),
                    finalfit  = if (identical(pcat, "fisher")) .("Fisher's exact test") else .("the chi-square test with Yates' continuity correction on 2x2 tables"),
                    gtsummary = if (identical(pcat, "fisher")) .("Fisher's exact test") else .("the chi-square test, switching to Fisher's exact test where an expected count was below 5"),
                    .("Pearson's chi-square test"))
                cont_test <- if (sty %in% c("arsenal", "finalfit")) {
                    if (identical(cont, "mean")) {
                        if (n_groups == 2) .("one-way ANOVA, which for two groups is the pooled-variance t-test") else .("one-way ANOVA")
                    } else {
                        .("the Kruskal-Wallis test")
                    }
                } else if (identical(sty, "gtsummary")) {
                    if (n_groups == 2) .("the Wilcoxon rank-sum test") else .("the Kruskal-Wallis test")
                } else {
                    if (n_groups == 2) .("the Wilcoxon rank-sum test, through the F approximation the NEJM, Lancet and Hmisc layouts use") else .("the Kruskal-Wallis test, through the F approximation the NEJM, Lancet and Hmisc layouts use")
                }

                parts <- sprintf(
                    .("Cross table of %d rows comparing %d variable(s) (%s) across %s (%s) using the %s style."),
                    nrow(mydata), length(myvars), paste(var_labels, collapse = ", "),
                    group_label, group_sizes_txt, style_display)
                if (n_dropped > 0) {
                    n_all <- nrow(mydata) + n_dropped
                    parts <- c(parts, sprintf(
                        .("%d of %d rows (%s%%) were excluded for missing values in the selected variables."),
                        n_dropped, n_all, format(round(100 * n_dropped / n_all, 1), nsmall = 1)))
                } else if (n_missing_group > 0) {
                    n_all <- nrow(mydata) + n_missing_group
                    parts <- c(parts, sprintf(
                        .("%d of %d rows (%s%%) were excluded for missing values in %s."),
                        n_missing_group, n_all, format(round(100 * n_missing_group / n_all, 1), nsmall = 1),
                        group_label))
                }
                parts <- c(parts, sprintf(
                    .("Categorical variables were compared with %s and continuous variables with %s."),
                    cat_test, cont_test))
                parts <- c(parts, method_note)

                if (is.null(pvalues) || nrow(pvalues) == 0 || all(is.na(pvalues$p))) {
                    parts <- c(parts, .("Per-variable p-values could not be read from the table, so no significance summary is given."))
                } else {
                    use_q <- identical(sty, "gtsummary") && !identical(p_adjust, "none") && any(!is.na(pvalues$q))
                    if (use_q) {
                        method <- c(bonferroni = "Bonferroni", holm = "Holm",
                                    BH = "Benjamini-Hochberg", BY = "Benjamini-Yekutieli")[[p_adjust]]
                        is_fdr <- p_adjust %in% c("BH", "BY")
                        adj_sym <- if (is_fdr) "q" else .("Adjusted p-value")
                        n_adj <- sum(!is.na(pvalues$q))
                        sig <- pvalues[!is.na(pvalues$q) & pvalues$q < 0.05, , drop = FALSE]
                        listing <- paste(sprintf("%s (p %s, %s %s)", sig$display, sig$p_text, adj_sym, private$.formatP(sig$q)), collapse = ", ")
                        parts <- c(parts, if (nrow(sig) > 0)
                            sprintf(.("After %s adjustment across the %d variables, %d differed between the groups at %s < 0.05: %s."),
                                    method, n_adj, nrow(sig), adj_sym, listing)
                        else
                            sprintf(.("After %s adjustment across the %d variables, none differed between the groups at %s < 0.05."),
                                    method, n_adj, adj_sym))
                    } else {
                        # Keep the reported p-values, but carry the reliability
                        # warning into the summary when it is copied on its own.
                        sparse <- pvalues$display %in% sparse_pearson & !is.na(pvalues$p)
                        if (any(sparse)) {
                            listing <- sprintf("%s (p %s)", pvalues$display[sparse],
                                               pvalues$p_text[sparse])
                            parts <- c(parts, sprintf(
                                .("The chi-square approximation is unreliable for %s because of low expected counts. Check these comparisons with an exact test before drawing conclusions."),
                                paste(listing, collapse = ", ")))
                            pvalues <- pvalues[!sparse, , drop = FALSE]
                        }
                        n_tested <- sum(!is.na(pvalues$p))
                        sig <- pvalues[!is.na(pvalues$p) & pvalues$p < 0.05, , drop = FALSE]
                        listing <- paste(sprintf("%s (p %s)", sig$display, sig$p_text), collapse = ", ")
                        if (n_tested > 0) parts <- c(parts, if (nrow(sig) > 0)
                            sprintf(.("At p < 0.05, %d of %d variables differed between the groups: %s."),
                                    nrow(sig), n_tested, listing)
                        else
                            if (any(sparse))
                                .("No other variable differed between the groups at p < 0.05.")
                            else .("No variable differed between the groups at p < 0.05."))
                    }
                }
                paste0("<p style='color: inherit;'>",
                       htmltools::htmlEscape(paste(parts, collapse = " ")),
                       "</p>")
            },

            # ----------------------------------------------------------------
            # Standardized mean differences (balance diagnostic for two groups)
            # ----------------------------------------------------------------
            .populateSMD = function(data, vars, group, name_mapping = NULL) {
                tab <- self$results$smdTable
                if (length(vars) == 0 || length(group) == 0) return()

                g <- data[[group]]
                if (!is.factor(g)) g <- as.factor(g)
                g <- droplevels(g)
                if (nlevels(g) != 2) {
                    tab$setNote("smd", sprintf(
                        .("Standardized mean differences require exactly two groups; cells are left empty because the grouping variable has %d levels."),
                        nlevels(g)), init = FALSE)
                    return()
                }
                levs <- levels(g)
                i1 <- !is.na(g) & g == levs[1]
                i2 <- !is.na(g) & g == levs[2]
                any_undefined <- FALSE

                for (v in vars) {
                    private$.checkpoint()
                    x <- data[[v]]
                    isNum <- is.numeric(x) && !is.factor(x)
                    smd <- NA_real_; vtype <- .("categorical")
                    if (isNum) {
                        # Label numeric codes so this row cannot contradict the
                        # coded-variable note above the table. Keep an all-missing
                        # numeric column plain (0 distinct values is not coded categories).
                        vtype <- if (any(!is.na(x)) && .crosstableIsCategorical(x))
                            .("continuous (numeric codes)") else .("continuous")
                        x1 <- x[i1]; x2 <- x[i2]
                        smd <- private$.smdContinuous(x1, x2)
                    } else {
                        parent_lv <- if (is.factor(x)) levels(x) else NULL
                        smd <- private$.smdCategorical(x[i1], x[i2], parent_levels = parent_lv)
                    }
                    if (is.na(smd)) any_undefined <- TRUE
                    a <- abs(smd)
                    bal <- if (is.na(a)) "-"
                           else if (a < 0.1) .("negligible (< 0.1)")
                           else if (a < 0.2) .("small (0.1-0.2)")
                           else .("notable (>= 0.2)")
                    display_name <- .crosstableDisplayName(v, name_mapping)
                    tab$setRow(rowKey = display_name, values = list(
                        variable = private$.cellText(display_name), vtype = vtype,
                        smd = if (is.na(smd)) "" else smd,
                        absSMD = if (is.na(a)) "" else a, balance = bal))
                }
                base_note <- sprintf(
                    .("Unweighted SMD between '%s' and '%s'. Continuous: (m1 - m2) / sqrt((s1^2 + s2^2)/2); numeric columns with 6 or fewer distinct values are labeled 'continuous (numeric codes)' and assume an ordered interval scale (not suitable for unordered nominal codes). Categorical: multinomial SMD (Yang & Dalton, 2012). |SMD| < 0.1 conventionally indicates negligible imbalance (Austin, 2009); in small samples, |SMD| frequently exceeds 0.1 by sampling variation alone."),
                    .rocLabel(levs[1], note = TRUE), .rocLabel(levs[2], note = TRUE))
                if (any_undefined) {
                    base_note <- paste(
                        base_note,
                        .("Blank SMD cells and a dash in Balance indicate an undefined SMD. Possible causes include zero within-group variance, complete separation or too few observations in a group.")
                    )
                }
                tab$setNote("smd", base_note, init = FALSE)
            },

            .smdContinuous = function(x1, x2) {
                x1 <- x1[!is.na(x1)]; x2 <- x2[!is.na(x2)]
                if (length(x1) < 2 || length(x2) < 2) return(NA_real_)
                s1 <- stats::var(x1); s2 <- stats::var(x2)
                denom <- sqrt((s1 + s2) / 2)
                if (!is.finite(denom) || denom == 0) return(NA_real_)
                (mean(x1) - mean(x2)) / denom
            },

            .smdCategorical = function(x1, x2, parent_levels = NULL) {
                x1 <- x1[!is.na(x1)]; x2 <- x2[!is.na(x2)]
                obs_lv <- union(levels(factor(x1)), levels(factor(x2)))
                # Preserve parent factor level ordering so a level absent from group 1
                # does not silently reorder lv and flip the sign of a binary SMD.
                lv <- if (!is.null(parent_levels)) {
                    c(intersect(parent_levels, obs_lv), setdiff(obs_lv, parent_levels))
                } else {
                    obs_lv
                }
                k <- length(lv)
                if (k < 2 || length(x1) < 1 || length(x2) < 1) return(NA_real_)
                p1 <- as.numeric(prop.table(table(factor(x1, levels = lv))))
                p2 <- as.numeric(prop.table(table(factor(x2, levels = lv))))
                if (k == 2) {
                    # binary reduces to the two-proportion SMD
                    a <- p1[1]; b <- p2[1]
                    denom <- sqrt((a * (1 - a) + b * (1 - b)) / 2)
                    if (!is.finite(denom) || denom == 0) return(NA_real_)
                    return((a - b) / denom)
                }
                # multinomial SMD (Yang & Dalton 2012): drop last (reference) level
                P1 <- p1[-k]; P2 <- p2[-k]
                Tm <- P1 - P2
                covm <- function(P) { M <- -outer(P, P); diag(M) <- P * (1 - P); M }
                S <- (covm(P1) + covm(P2)) / 2
                Sinv <- tryCatch(MASS::ginv(S), error = function(e) NULL)
                if (is.null(Sinv)) return(NA_real_)
                if (qr(S)$rank < (k - 1)) return(NA_real_)
                val <- as.numeric(t(Tm) %*% Sinv %*% Tm)
                if (!is.finite(val) || val < 0) return(NA_real_)
                sqrt(val)
            }
        ), # End of private list
        public = list(
            #' @description Validate the R selection before loading columns.
            #' @param noThrow Whether initialization errors are stored in the results.
            init = function(noThrow = FALSE) {
                private$.data <- .descriptivesInput(private$.data, self$options)
                super$init(noThrow = noThrow)
            },
            #' @description
            #' Generate R source code for Cross Table analysis
            #' @return Character string with R syntax for reproducible analysis
            asSource = function() {
                vars <- self$options$vars
                group <- self$options$group

                if (!is.character(vars) || length(vars) == 0 || anyNA(vars) ||
                    !is.character(group) || length(group) != 1 || is.na(group))
                    return('')

                # `encodeString(unname(...), quote = '"')` strips any vector names
                # and produces safely escaped R string literals (handles spaces,
                # internal quotes, backslashes, and newlines).
                vars_lit  <- encodeString(unname(vars), quote = '"')
                vars_arg  <- if (length(vars_lit) == 1L) paste0("vars = ", vars_lit) else
                    paste0("vars = c(", paste(vars_lit, collapse = ", "), ")")
                group_arg <- paste0("group = ", encodeString(unname(group), quote = '"'))

                # Get other arguments using base helper (if available).
                # .asArgs re-emits every option, so strip vars/group to avoid
                # duplicating the manually-built (correctly backtick-quoted) versions.
                args <- ''
                if (!is.null(private$.asArgs)) {
                    args <- private$.asArgs(incData = FALSE)
                }
                if (args != '') {
                    args_lines <- strsplit(args, ",\\s*\\n\\s*")[[1]]
                    args_lines <- args_lines[!grepl("^\\s*(vars|group)\\s*=", args_lines)]
                    args <- if (length(args_lines) > 0) paste(args_lines, collapse = ',\n    ') else ''
                }
                if (args != '')
                    args <- paste0(',\n    ', args)

                # Get package name dynamically
                pkg_name <- utils::packageName()
                if (is.null(pkg_name)) pkg_name <- "ClinicoPath"  # fallback

                # Build complete function call
                paste0(pkg_name, '::crosstable(\n    data = data,\n    ',
                       vars_arg, ',\n    ', group_arg, args, ')')
            }
        ) # End of public list
    )
